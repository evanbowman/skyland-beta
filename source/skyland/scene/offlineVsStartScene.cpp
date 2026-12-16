////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "offlineVsStartScene.hpp"
#include "platform/flash_filesystem.hpp"
#include "script/lisp.hpp"
#include "skyland/entity/character/character.hpp"
#include "fadeInScene.hpp"
#include "offlineVsSettingsScene.hpp"
#include "readyScene.hpp"
#include "skyland/player/opponent/enemyAI.hpp"
#include "skyland/player/opponent/procgenEnemyAI.hpp"
#include "skyland/room_metatable.hpp"
#include "skyland/sharedVariable.hpp"
#include "skyland/skyland.hpp"
#include <iterator>



namespace skyland
{



static SharedVariable offline_vs_island_percent("offline_vs_island_percent",
                                                90);



// Typical island value at each generator size. Just a hint for which sizes to
// try first.
static constexpr Coins typical_value[] = {7200,
                                          8500,
                                          9500,
                                          15900,
                                          17700,
                                          18200,
                                          18800,
                                          19500,
                                          19900,
                                          27300,
                                          27300,
                                          28400,
                                          28000,
                                          40800,
                                          41500,
                                          41000};
static constexpr int generator_sizes = std::size(typical_value);
static constexpr int max_tries = 4;



void set_island_positions(Island& left_island, Island& right_island);



static Coins island_value(Island& isle)
{
    Coins value = 0;
    for (auto& room : isle.rooms()) {
        value += (*room->metaclass())->cost();
    }
    return value;
}



static Coins generate_island(u32 seed, int size)
{
    auto& o = APP.swap_opponent<ProcgenEnemyAI>(seed, 1);
    o.set_levelgen_count(size);
    o.generate_level();
    APP.swap_opponent<EnemyAI>();
    return island_value(*APP.opponent_island());
}



void OfflineVsStartScene::enter(Scene& prev)
{
    WorldScene::enter(prev);

    globals().multiplayer_prep_text_.reset();

    if (match_start_) {
        PLATFORM.screen().fade(1.f, ColorConstant::rich_black, {}, true, false);
    }

    const auto msg = SYSTR(loading);
    text_.emplace(msg->c_str(),
                  OverlayCoord{(u8)centered_text_margins(
                                   utf8::len(msg->c_str())),
                               u8(match_start_ ? 9 : 4)});

    search_.begin(rng::get(rng::critical_state),
                  OfflineVsSettingsScene::opponent_coins());
}



void OfflineVsOpponentSearch::begin(u32 seed, Coins coins)
{
    seed_ = seed;
    target_ = coins * offline_vs_island_percent.get() / 100;
    cap_ = coins;

    for (int i = 0; i < generator_sizes; ++i) {
        order_[i] = i + 1;
    }
    auto miss = [&](u8 size) {
        return abs(typical_value[size - 1] - target_);
    };
    for (int i = 1; i < generator_sizes; ++i) {
        for (int k = i; k > 0 and miss(order_[k]) < miss(order_[k - 1]); --k) {
            std::swap(order_[k], order_[k - 1]);
        }
    }
}



void OfflineVsStartScene::exit(Scene& next)
{
    WorldScene::exit(next);
    text_.reset();
}



bool OfflineVsOpponentSearch::step()
{
    if (not searched_) {
        const u8 size = order_[tries_++];
        const auto value = generate_island(seed_, size);
        last_ = size;
        if (not cheapest_ or value < cheapest_value_) {
            cheapest_ = size;
            cheapest_value_ = value;
        }
        const Coins miss = abs(value - target_);
        if (value <= cap_ and (not best_ or miss < best_miss_)) {
            best_ = size;
            best_value_ = value;
            best_miss_ = miss;
        }
        if (tries_ == max_tries or (best_ and best_miss_ <= target_ / 12)) {
            searched_ = true;
            if (not best_) {
                best_ = cheapest_;
                best_value_ = cheapest_value_;
            }
        }
        return false;
    }

    if (last_ not_eq best_) {
        // same seed, same island
        generate_island(seed_, best_);
        last_ = best_;
        return false;
    }

    return true;
}



Coins offline_vs_generate_opponent(u32 seed, Coins coins)
{
    OfflineVsOpponentSearch search;
    search.begin(seed, coins);
    while (not search.step()) {
        // ...
    }
    EnemyAI::set_next_build_budget(std::max(coins - search.value(), Coins(0)));
    return search.value();
}



ScenePtr OfflineVsStartScene::update(Time delta)
{
    if (not search_.step()) {
        return null_scene();
    }

    finish();

    if (match_start_) {
        return make_scene<FadeInScene>();
    }
    return make_scene<ReadyScene>();
}



void OfflineVsStartScene::finish()
{
    const Coins coins = OfflineVsSettingsScene::opponent_coins();
    EnemyAI::set_next_build_budget(
        std::max(coins - search_.value(), Coins(0)));
    EnemyAI::set_next_build_pace(
        std::max(OfflineVsSettingsScene::difficulty_level() - 1, 0));

    APP.opponent_island()->set_float_timer(std::numeric_limits<Time>::max() /
                                           2);

    set_island_positions(APP.player_island(), *APP.opponent_island());

    if (match_start_) {
        auto& cursor = globals().near_cursor_loc_;
        cursor.x = 0;
        cursor.y = 14;
        show_island_exterior(&APP.player_island());
        APP.player_island().repaint();
    }

    show_island_exterior(APP.opponent_island());
    APP.opponent_island()->repaint();

    PLATFORM.delta_clock().reset();
}



void OfflineVsStartScene::display()
{
    WorldScene::display();
}



// Kept in a lisp databuffer so that it survives scene changes. Layout: terrain
// size, room count, crew count, rooms as (metaclass, x, y), crew as (x, y).
static const char* castle_var = "offline-vs-castle";
static constexpr int castle_max_rooms = 250;
static constexpr int castle_max_crew = 40;
static_assert(3 + castle_max_rooms * 3 + castle_max_crew * 2 <=
              SCRATCH_BUFFER_SIZE);
static constexpr int castle_files = 3;

static Coins castle_peak;
static Time castle_timer;
static u16 castle_peak_seconds;



void offline_vs_castle_reset()
{
    lisp::set_var(castle_var, L_NIL);
    castle_peak = 0;
    castle_timer = 0;
    castle_peak_seconds = 0;
}



static void castle_snapshot()
{
    auto buf = lisp::get_var(castle_var);
    if (buf->type() not_eq lisp::Value::Type::databuffer) {
        buf = lisp::make_databuffer("offline-vs-castle");
        if (buf->type() not_eq lisp::Value::Type::databuffer) {
            return;
        }
        lisp::push_op(buf);
        lisp::set_var(castle_var, buf);
        lisp::pop_op();
    }

    auto data = (u8*)buf->databuffer().data();
    u8* rooms = data + 3;
    u8* crew = rooms + castle_max_rooms * 3;
    int room_count = 0;
    int crew_count = 0;

    auto& isle = APP.player_island();
    for (auto& room : isle.rooms()) {
        if (room_count < castle_max_rooms) {
            rooms[room_count * 3] = room->metaclass_index();
            rooms[room_count * 3 + 1] = room->position().x;
            rooms[room_count * 3 + 2] = room->position().y;
            ++room_count;
        }
        for (auto& chr : room->characters()) {
            if (chr->owner() == &APP.player() and
                crew_count < castle_max_crew) {
                crew[crew_count * 2] = chr->grid_position().x;
                crew[crew_count * 2 + 1] = chr->grid_position().y;
                ++crew_count;
            }
        }
    }

    // Sorted, so that an unchanged island saves the same text and the save can
    // be skipped.
    auto sort = [](u8* items, int count, int width) {
        for (int i = 1; i < count; ++i) {
            for (int j = i; j > 0; --j) {
                u8* a = items + (j - 1) * width;
                u8* b = items + j * width;
                if (memcmp(a + width - 2, b + width - 2, 2) <= 0) {
                    break;
                }
                for (int k = 0; k < width; ++k) {
                    std::swap(a[k], b[k]);
                }
            }
        }
    };
    sort(rooms, room_count, 3);
    sort(crew, crew_count, 2);

    data[0] = isle.terrain().size();
    data[1] = room_count;
    data[2] = crew_count;
}



void offline_vs_castle_update(Time delta)
{
    castle_timer += delta;
    if (castle_timer < seconds(1)) {
        return;
    }
    castle_timer = 0;

    if (APP.player_island().is_destroyed()) {
        return;
    }

    const auto value = island_value(APP.player_island());
    if (value > castle_peak) {
        castle_peak = value;
        castle_peak_seconds = APP.level_timer().whole_seconds();
        castle_snapshot();
    }
}



static void put(Vector<char>& out, const char* str)
{
    while (*str) {
        out.push_back(*str++);
    }
}



static void put_field(Vector<char>& out, const char* name, int value)
{
    put(out, " (");
    put(out, name);
    put(out, " . ");
    put(out, stringify(value).c_str());
    put(out, ")\n");
}



const char* offline_vs_last_match_file()
{
    return "/save/vs_last.lisp";
}



void offline_vs_castle_save(const char* result)
{
    auto buf = lisp::get_var(castle_var);
    if (buf->type() not_eq lisp::Value::Type::databuffer) {
        return;
    }

    auto data = (u8*)buf->databuffer().data();
    const u8* rooms = data + 3;
    const u8* crew = rooms + castle_max_rooms * 3;

    Vector<char> out;
    put(out, "((result . ");
    put(out, result);
    put(out, ")\n");
    put_field(out, "seconds", APP.level_timer().whole_seconds());
    put_field(out, "peak-seconds", castle_peak_seconds);
    put_field(out, "peak-value", castle_peak);
    put_field(out, "coins", OfflineVsSettingsScene::match_coins());
    put_field(out, "opponent-coins", OfflineVsSettingsScene::opponent_coins());
    const u32 island_start = out.size();
    put_field(out, "faction", (int)APP.faction());
    put_field(out, "terrain", data[0]);

    put(out, " (crew");
    for (int i = 0; i < data[2]; ++i) {
        put(out, " (");
        put(out, stringify(crew[i * 2]).c_str());
        put(out, " ");
        put(out, stringify(crew[i * 2 + 1]).c_str());
        put(out, ")");
    }
    put(out, ")\n (rooms");
    for (int i = 0; i < data[1]; ++i) {
        auto mt = load_metaclass((MetaclassIndex)rooms[i * 3]);
        put(out, "\n  (");
        put(out, (*mt)->name());
        put(out, " ");
        put(out, stringify(rooms[i * 3 + 1]).c_str());
        put(out, " ");
        put(out, stringify(rooms[i * 3 + 2]).c_str());
        put(out, ")");
    }
    put(out, "))\n");
    out.push_back('\0');

    // Only the island matters to the next match, so leave the file alone
    // unless the island changed.
    bool changed = true;
    Vector<char> prev;
    if (flash_filesystem::read_file_data_text(offline_vs_last_match_file(),
                                              prev)) {
        static const char marker[] = " (faction";
        const u32 marker_len = sizeof marker - 1;
        for (u32 i = 0; i + marker_len <= prev.size(); ++i) {
            bool match = true;
            for (u32 k = 0; k < marker_len; ++k) {
                if (prev[i + k] not_eq marker[k]) {
                    match = false;
                    break;
                }
            }
            if (match) {
                changed = prev.size() - i not_eq out.size() - island_start;
                for (u32 k = 0; not changed and i + k < prev.size(); ++k) {
                    changed = prev[i + k] not_eq out[island_start + k];
                }
                break;
            }
        }
    }
    if (changed) {
        flash_filesystem::store_file_data_text(offline_vs_last_match_file(),
                                               out);
    }

    if (not APP.is_developer_mode() or str_eq(result, "quit")) {
        offline_vs_castle_reset();
        return;
    }

    const char* counter_path = "/vs/next.txt";
    int next = 0;
    Vector<char> counter;
    if (flash_filesystem::read_file_data_text(counter_path, counter)) {
        for (char c : counter) {
            if (c >= '0' and c <= '9') {
                next = next * 10 + (c - '0');
            }
        }
    }
    next %= castle_files;

    StringBuffer<32> path("/vs/castle_");
    path += stringify(next).c_str();
    path += ".lisp";
    flash_filesystem::store_file_data_text(path.c_str(), out);

    auto next_str = stringify((next + 1) % castle_files);
    flash_filesystem::store_file_data(
        counter_path, next_str.c_str(), next_str.length());

    info(format("offline vs: saved castle to %", path.c_str()));

    offline_vs_castle_reset();
}



} // namespace skyland
