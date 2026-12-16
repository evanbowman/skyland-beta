////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "offlineVsSettingsScene.hpp"
#include "fadeInScene.hpp"
#include "multiplayerModeScene.hpp"
#include "offlineVsLog.hpp"
#include "offlineVsStartScene.hpp"
#include "platform/flash_filesystem.hpp"
#include "saveSandboxScene.hpp"
#include "skyland/alloc_entity.hpp"
#include "skyland/entity/character/character.hpp"
#include "skyland/player/opponent/enemyAI.hpp"
#include "skyland/player/playerP1.hpp"
#include "skyland/room_metatable.hpp"
#include "skyland/skyland.hpp"
#include "skyland/weather/environment.hpp"
#include <iterator>



namespace skyland
{



bool has_completed_adv_mode();



// Each of these sits just above a jump in generated island values, so that the
// opponent ends up with an island worth around 90% of it.
static const SystemString size_labels[] = {SystemString::mt_size_small,
                                           SystemString::mt_size_medium,
                                           SystemString::mt_size_large,
                                           SystemString::mt_size_huge};
static const int size_coins[] = {11000, 22000, 32000, 45000};
static constexpr int size_count = std::size(size_coins);

// Opponent coins, percent of the player's.
static const SystemString difficulty_labels[] = {SystemString::sf_casual,
                                                 SystemString::sf_normal,
                                                 SystemString::sf_hard,
                                                 SystemString::sf_annihilation};
static const int difficulty_percent[] = {75, 100, 140, 200};

static const int prep_seconds[] = {0, 30, 60, 90, 120, 180};

static const SystemString faction_labels[] = {SystemString::faction_human,
                                              SystemString::faction_goblin,
                                              SystemString::faction_sylph,
                                              SystemString::faction_random};
static const int faction_values[] = {(int)Faction::human,
                                     (int)Faction::goblin,
                                     (int)Faction::sylph,
                                     (int)Faction::random};

// same numbering as environment_init()
static const SystemString weather_labels[] = {SystemString::weather_clear,
                                              SystemString::weather_overcast,
                                              SystemString::weather_rain,
                                              SystemString::weather_snow,
                                              SystemString::weather_storm,
                                              SystemString::weather_dust,
                                              SystemString::weather_night,
                                              SystemString::weather_solar_storm};
static const int weather_values[] = {1, 2, 3, 4, 5, 6, 7, 8};



const OfflineVsSettingsScene::ParameterInfo
    OfflineVsSettingsScene::param_info_[Param::count] = {
        {SystemString::mt_island_size, size_labels, size_coins, 4, 1},
        {SystemString::sf_difficulty,
         difficulty_labels,
         difficulty_percent,
         4,
         1},
        {SystemString::mt_start_layout, nullptr, nullptr, 0, 0},
        {SystemString::mt_prep_seconds, nullptr, prep_seconds, 6, 2},
        {SystemString::faction_setting, faction_labels, faction_values, 4, 0},
        {SystemString::sandbox_weather, weather_labels, weather_values, 8, 0},
};

int OfflineVsSettingsScene::params_[Param::count];
bool OfflineVsSettingsScene::params_init_;



int OfflineVsSettingsScene::value(u8 param) const
{
    return param_info_[param].values_[params_[param]];
}



int OfflineVsSettingsScene::option_count(u8 param)
{
    if (param == Param::layout) {
        return islands_.size();
    }
    return param_info_[param].option_count_;
}



lisp::Value* OfflineVsSettingsScene::layout_entry(int index)
{
    return lisp::get_list(layouts_, index);
}



static lisp::Value* lookup(lisp::Value* alist, const char* key)
{
    lisp::Value* found = L_NIL;
    lisp::l_foreach(alist, [&](lisp::Value* v) {
        if (v->type() == lisp::Value::Type::cons and
            v->cons().car()->type() == lisp::Value::Type::symbol and
            str_eq(v->cons().car()->symbol().name(), key)) {
            found = v->cons().cdr();
        }
    });
    return found;
}



static StringBuffer<32> sandbox_file(int slot)
{
    StringBuffer<32> result("/save/sb");
    result += stringify(slot).c_str();
    result += ".lisp";
    return result;
}



// Calls f(rooms, terrain, crew, faction) with an island's rooms as
// (name x y ...) and crew as (x y ...). crew is nil for a built-in layout, and
// faction is -1 unless the island was saved with one.
template <typename F>
static void visit_island(const OfflineVsSettingsScene::StartIsland& isle,
                         lisp::Value* layouts,
                         F&& f)
{
    using Kind = OfflineVsSettingsScene::StartIsland::Kind;

    if (isle.kind_ == Kind::layout) {
        f(lisp::get_list(layouts, isle.index_)->cons().cdr(), 4, L_NIL, -1);
        return;
    }

    Vector<char> data;
    const auto path = isle.kind_ == Kind::sandbox
                          ? sandbox_file(isle.index_)
                          : StringBuffer<32>(offline_vs_last_match_file());
    if (flash_filesystem::read_file_data_text(path.c_str(), data) == 0) {
        return;
    }

    lisp::VectorCharSequence seq(data);
    lisp::read(seq);

    if (isle.kind_ == Kind::last_match) {
        auto save = lisp::get_op0();
        auto terrain = lookup(save, "terrain");
        auto faction = lookup(save, "faction");
        if (terrain->type() == lisp::Value::Type::integer) {
            f(lookup(save, "rooms"),
              terrain->integer().value_,
              lookup(save, "crew"),
              faction->type() == lisp::Value::Type::integer
                  ? faction->integer().value_
                  : -1);
        }
        lisp::pop_op();
        return;
    }

    // A sandbox save is code, which builds the data when evaluated.
    lisp::eval(lisp::get_op0());
    auto save = lisp::get_op0();
    auto protocol = lookup(save, "save-protocol");
    auto rooms = lookup(save, "rooms");
    auto terrain = lookup(save, "terrain");
    auto crew = lookup(save, "chrs");
    if (protocol->type() == lisp::Value::Type::integer and
        protocol->integer().value_ > 2 and
        rooms->type() == lisp::Value::Type::cons and
        terrain->type() == lisp::Value::Type::cons and
        terrain->cons().car()->type() == lisp::Value::Type::integer and
        crew->type() == lisp::Value::Type::cons) {
        f(rooms->cons().car(),
          terrain->cons().car()->integer().value_,
          crew->cons().car(),
          -1);
    }
    lisp::pop_op();
    lisp::pop_op();
}



Coins room_cost_with_workshops(const RoomMeta& meta, int workshops);



// What the rooms cost, not counting one power core, which comes free. Priced
// as if built with the island's workshops already in place, the workshops
// themselves each with the ones before it.
static Coins rooms_cost(lisp::Value* rooms)
{
    auto is_workshop = [](const RoomMeta& mt) {
        return str_eq(mt->name(), "workshop") or
               str_eq(mt->name(), "manufactory");
    };

    int workshops = 0;
    lisp::l_foreach(rooms, [&](lisp::Value* room) {
        auto mt = load_metaclass(lisp::get_list(room, 0)->symbol().name());
        if (mt and is_workshop(*mt)) {
            ++workshops;
        }
    });

    Coins cost = 0;
    bool free_core = false;
    int workshops_built = 0;
    lisp::l_foreach(rooms, [&](lisp::Value* room) {
        auto mt = load_metaclass(lisp::get_list(room, 0)->symbol().name());
        if (not mt) {
            return;
        }
        if (not free_core and str_eq((*mt)->name(), "power-core")) {
            free_core = true;
            return;
        }
        if (is_workshop(*mt)) {
            cost += room_cost_with_workshops(*mt, workshops_built++);
        } else {
            cost += room_cost_with_workshops(*mt, workshops);
        }
    });
    return cost;
}



void OfflineVsSettingsScene::find_start_islands()
{
    islands_.clear();

    using Kind = StartIsland::Kind;

    auto add = [&](Kind kind, int index) {
        StartIsland isle{kind, (u8)index, 0};
        bool found = false;
        visit_island(isle,
                     layouts_,
                     [&](lisp::Value* rooms, int, lisp::Value*, int faction) {
                         isle.cost_ = rooms_cost(rooms);
                         isle.faction_ = faction;
                         found = true;
                     });
        if (found) {
            islands_.push_back(isle);
        }
    };

    const int layouts = lisp::length(layouts_);
    for (int i = 0; i < layouts and not islands_.full(); ++i) {
        add(Kind::layout, i);
    }

    if (flash_filesystem::file_exists(offline_vs_last_match_file())) {
        add(Kind::last_match, 0);
    }

    for (int i = 0; i < 3 and not islands_.full(); ++i) {
        if (flash_filesystem::file_exists(sandbox_file(i).c_str())) {
            add(Kind::sandbox, i);
        }
    }
}



// An island saved with a faction may hold blocks only that faction can build.
bool OfflineVsSettingsScene::lock_saved_faction()
{
    const auto faction = islands_[params_[Param::layout]].faction_;
    if (faction < 0) {
        return false;
    }
    for (int i = 0; i < param_info_[Param::faction].option_count_; ++i) {
        if (param_info_[Param::faction].values_[i] == faction) {
            params_[Param::faction] = i;
        }
    }
    return true;
}



// The smallest size that leaves at least a quarter of the coins to spend.
int OfflineVsSettingsScene::min_size() const
{
    const auto cost = islands_[params_[Param::layout]].cost_;
    for (int i = 0; i < size_count; ++i) {
        if (cost * 4 <= size_coins[i] * 3) {
            return i;
        }
    }
    return size_count - 1;
}



Coins OfflineVsSettingsScene::match_coins()
{
    return param_info_[Param::size].values_[params_[Param::size]];
}



int OfflineVsSettingsScene::difficulty_level()
{
    return params_[Param::difficulty];
}



Coins OfflineVsSettingsScene::opponent_coins()
{
    return match_coins() *
           param_info_[Param::difficulty].values_[params_[Param::difficulty]] /
           100;
}



// As in the sandbox settings: shows the sky and plays the ambience of the
// chosen weather.
void OfflineVsSettingsScene::preview_weather()
{
    environment_init(value(Param::weather));
    // Leaving the dust storm restores the clouds, which turns vertical parallax
    // back on.
    PLATFORM_EXTENSION(vertical_parallax_enable, false);
    PLATFORM.screen().set_shader(APP.environment().shader());
    PLATFORM.screen().set_shader_argument(0);

    auto ambiance = APP.environment().ambiance();
    if (not PLATFORM.speaker().is_music_playing(ambiance->c_str())) {
        PLATFORM.speaker().stream_music(ambiance->c_str(), 0);
    }
}



void OfflineVsSettingsScene::enter(Scene& prev)
{
    layouts_ = APP.invoke_script("/scripts/offline_vs/layouts.lisp");

    if (not params_init_) {
        for (int i = 0; i < Param::count; ++i) {
            params_[i] = param_info_[i].default_;
        }
        params_init_ = true;
    }

    find_start_islands();

    if (params_[Param::layout] >= option_count(Param::layout)) {
        params_[Param::layout] = 0;
    }
    params_[Param::size] = std::max(params_[Param::size], min_size());
    lock_saved_faction();

    PLATFORM.screen().set_view({});
    preview_weather();
    PLATFORM.load_overlay_texture("overlay_challenges");

    const auto title = SYSTR(mt_offline_title);
    title_.emplace(
        title->c_str(),
        OverlayCoord{(u8)centered_text_margins(utf8::len(title->c_str())), 1});

    const auto hint = SYSTR(mt_hint);
    hint_.emplace(
        hint->c_str(),
        OverlayCoord{(u8)centered_text_margins(utf8::len(hint->c_str())), 18});

    for (int i = 0; i < Param::count; ++i) {
        lines_.emplace_back(OverlayCoord{2, u8(4 + i * 2)});
        show_parameter(i);
    }

    PLATFORM.screen().fade(1.f, ColorConstant::rich_black, {}, false, false);
    PLATFORM_EXTENSION(vertical_parallax_enable, false);
}



void OfflineVsSettingsScene::exit(Scene& next)
{
    PLATFORM.screen().fade(1.f, ColorConstant::rich_black, {}, true, true);

    title_.reset();
    hint_.reset();
    lines_.clear();

    PLATFORM.load_overlay_texture("overlay");
    PLATFORM_EXTENSION(vertical_parallax_enable, true);
}



void OfflineVsSettingsScene::show_parameter(u8 line)
{
    auto& info = param_info_[line];

    StringBuffer<48> text;
    text += loadstr(info.name_)->c_str();
    text += " ";

    StringBuffer<32> shown;
    if (line == Param::layout) {
        auto& isle = islands_[params_[line]];
        switch (isle.kind_) {
        case StartIsland::Kind::layout:
            shown = layout_entry(isle.index_)->cons().car()->string().value();
            break;

        case StartIsland::Kind::last_match:
            shown = SYSTR(mt_last_match)->c_str();
            break;

        case StartIsland::Kind::sandbox: {
            // sandbox names can be longer than the space left on the line
            const auto name = load_sandbox_names()[isle.index_];
            const u32 room = 28 - 2 - utf8::len(text.c_str());
            u32 n = 0;
            for (const char* c = name.c_str(); *c; ++c) {
                if ((*c & 0xc0) not_eq 0x80 and n++ == room) {
                    break;
                }
                shown.push_back(*c);
            }
            break;
        }
        }
    } else if (info.labels_) {
        shown = loadstr(info.labels_[params_[line]])->c_str();
    } else {
        shown = stringify(info.values_[params_[line]]).c_str();
    }

    for (u32 i = text.length(); i < 28 - utf8::len(shown.c_str()) - 2; ++i) {
        text.push_back(i % 2 == 0 ? '.' : ' ');
    }

    // Tint a saved island along with the settings it fixes, so it's clear why
    // they won't change.
    const bool locked = (line == Param::layout or line == Param::faction or
                         line == Param::size) and
                        islands_[params_[Param::layout]].faction_ >= 0;

    lines_[line].assign(text.c_str());
    if (locked) {
        static const auto tint = Text::OptColors{
            {custom_color(0xf2c14e), ColorConstant::rich_black}};
        lines_[line].append(shown.c_str(), tint);
    } else {
        lines_[line].append(shown.c_str());
    }
}



ScenePtr OfflineVsSettingsScene::update(Time delta)
{
    APP.update_parallax(delta);

    static constexpr auto fade_duration = milliseconds(500);
    if (fade_in_timer_ < fade_duration) {
        fade_in_timer_ += delta;
        const auto amount =
            1.f - 0.4f * smoothstep(0.f, fade_duration, fade_in_timer_);
        PLATFORM.screen().schedule_fade(
            fade_in_timer_ < fade_duration ? amount : 0.6f,
            {ColorConstant::rich_black, false, false});
    }

    auto& p = APP.player();

    if (p.button_down(Button::start)) {
        return begin_match();
    }

    if (p.button_down(Button::action_2)) {
        exit_ = true;
        APP.swap_environment<weather::ClearSkies>();
        PLATFORM.screen().set_shader(passthrough_shader);
        if (not PLATFORM.speaker().is_music_playing("unaccompanied_wind.raw")) {
            PLATFORM.speaker().stream_music("unaccompanied_wind.raw", 0);
        }
        return make_scene<MultiplayerModeScene>();
    }

    const int options = option_count(cursor_);
    auto& index = params_[cursor_];

    const bool right = p.button_down(Button::right);
    if ((right or p.button_down(Button::left)) and
        not(cursor_ == Param::faction and lock_saved_faction())) {
        index = (index + (right ? 1 : options - 1)) % options;
        if (cursor_ == Param::faction and
            value(Param::faction) == (int)Faction::sylph and
            not has_completed_adv_mode()) {
            index = (index + (right ? 1 : options - 1)) % options;
        }
        if (cursor_ == Param::size and index < min_size()) {
            index = right ? min_size() : options - 1;
        }
        show_parameter(cursor_);
        if (cursor_ == Param::weather) {
            preview_weather();
            PLATFORM.screen().schedule_fade(
                0.7f, {ColorConstant::rich_black, false, false});
            PLATFORM.screen().schedule_fade(
                0.6f, {ColorConstant::rich_black, false, false});
        }
        if (cursor_ == Param::layout) {
            params_[Param::size] = std::max(params_[Param::size], min_size());
            show_parameter(Param::size);
        }
        if (cursor_ == Param::layout) {
            lock_saved_faction();
            show_parameter(Param::faction);
        }
    } else if (p.button_down(Button::down) and cursor_ < Param::count - 1) {
        ++cursor_;
    } else if (p.button_down(Button::up) and cursor_ > 0) {
        --cursor_;
    }

    return null_scene();
}



void OfflineVsSettingsScene::display()
{
    Scene::display();

    if (exit_) {
        return;
    }

    Sprite spr;
    spr.set_size(Sprite::Size::w16_h32);
    spr.set_priority(0);
    spr.set_texture_index(59);
    spr.set_position(
        {2.0_fixed, 31.0_fixed + Fixnum::from_integer(cursor_ * 16)});
    PLATFORM.screen().draw(spr);
}



ScenePtr OfflineVsSettingsScene::begin_match()
{
    exit_ = true;

    APP.game_mode() = App::GameMode::offline_vs;

    APP.invoke_script("/scripts/multi_init.lisp");

    APP.swap_player<PlayerP1>();

    Character::__reset_ids();

    auto faction = (Faction)value(Param::faction);
    if (faction == Faction::random) {
        faction = (Faction)(has_completed_adv_mode()
                                ? rng::choice<3>(rng::critical_state)
                                : rng::choice<2>(rng::critical_state));
    }
    APP.faction() = faction;

    environment_init(value(Param::weather));
    PLATFORM.screen().set_shader(APP.environment().shader());
    PLATFORM.speaker().stream_music(APP.environment().music()->c_str(), 0);

    const auto& isle = islands_[params_[Param::layout]];

    // The last opponent is still drawn there, and there's no new one until
    // prep ends.
    for (int x = 0; x < 16; ++x) {
        for (int y = 0; y < 16; ++y) {
            PLATFORM.set_tile(Layer::map_1_ext, x, y, 0);
        }
    }

    APP.player_island().clear_rooms();
    offline_vs_castle_reset();
    offline_vs_log_begin(match_coins(),
                         opponent_coins(),
                         value(Param::difficulty),
                         params_[Param::layout],
                         value(Param::prep),
                         value(Param::faction),
                         value(Param::weather));

    const auto race = faction == Faction::goblin  ? Character::Race::goblin
                      : faction == Faction::sylph ? Character::Race::sylph
                                                  : Character::Race::default_race;

    u8 crew_count = 0;
    auto add_crew = [&](int x, int y) {
        auto chr = alloc_entity<Character>(&APP.player_island(),
                                           &APP.player(),
                                           RoomCoord{(u8)x, (u8)y},
                                           false);
        if (chr) {
            chr->__assign_id(++crew_count);
            chr->set_race(race);
            APP.player_island().add_character(std::move(chr));
        }
    };

    visit_island(
        isle,
        layouts_,
        [&](lisp::Value* rooms, int terrain, lisp::Value* crew, int) {
            APP.player_island().init_terrain(std::clamp(terrain, 4, 16));

            Optional<RoomCoord> core;
            lisp::l_foreach(rooms, [&](lisp::Value* room) {
                auto mt =
                    load_metaclass(lisp::get_list(room, 0)->symbol().name());
                const RoomCoord pos{
                    (u8)lisp::get_list(room, 1)->integer().value_,
                    (u8)lisp::get_list(room, 2)->integer().value_};
                if (not mt) {
                    return;
                }
                (*mt)->create(&APP.player_island(), pos);
                if (not core and (*mt)->category() == Room::Category::power) {
                    core = pos;
                }
            });

            lisp::l_foreach(crew, [&](lisp::Value* c) {
                add_crew(lisp::get_list(c, 0)->integer().value_,
                         lisp::get_list(c, 1)->integer().value_);
            });

            if (crew_count == 0 and core) {
                add_crew(core->x, core->y + 1);
                add_crew(core->x + 1, core->y + 1);
            }
        });

    if (APP.player_island().terrain().size() == 0) {
        APP.player_island().init_terrain(4);
    }

    APP.set_coins(std::max(match_coins() - isle.cost_, Coins(0)));

    auto& g = globals();
    g.multiplayer_prep_seconds_ = value(Param::prep);
    g.multiplayer_prep_timer_ = 0;

    if (g.multiplayer_prep_seconds_) {
        // No opponent until prep ends.
        APP.reset_opponent_island();
        APP.swap_opponent<EnemyAI>();

        globals().near_cursor_loc_.x = 0;
        globals().near_cursor_loc_.y = 14;
        APP.player_island().set_position(
            {Fixnum::from_integer(10), Fixnum::from_integer(374)});
        show_island_exterior(&APP.player_island());
        APP.player_island().repaint();
        PLATFORM.delta_clock().reset();

        return make_scene<FadeInScene>();
    }

    return make_scene<OfflineVsStartScene>(true);
}



} // namespace skyland
