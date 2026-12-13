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
        return lisp::length(layouts_);
    }
    return param_info_[param].option_count_;
}



lisp::Value* OfflineVsSettingsScene::layout_entry(int index)
{
    return lisp::get_list(layouts_, index);
}



Coins OfflineVsSettingsScene::match_coins()
{
    return param_info_[Param::size].values_[params_[Param::size]];
}



Coins OfflineVsSettingsScene::opponent_coins()
{
    return match_coins() *
           param_info_[Param::difficulty].values_[params_[Param::difficulty]] /
           100;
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

    if (params_[Param::layout] >= option_count(Param::layout)) {
        params_[Param::layout] = 0;
    }

    PLATFORM.screen().set_view({});
    PLATFORM.screen().set_shader(passthrough_shader);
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
        shown = layout_entry(params_[line])->cons().car()->string().value();
    } else if (info.labels_) {
        shown = loadstr(info.labels_[params_[line]])->c_str();
    } else {
        shown = stringify(info.values_[params_[line]]).c_str();
    }

    for (u32 i = text.length(); i < 28 - utf8::len(shown.c_str()) - 2; ++i) {
        text.push_back(i % 2 == 0 ? '.' : ' ');
    }
    text += shown;

    lines_[line].assign(text.c_str());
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
        return make_scene<MultiplayerModeScene>();
    }

    const int options = option_count(cursor_);
    auto& index = params_[cursor_];

    const bool right = p.button_down(Button::right);
    if (right or p.button_down(Button::left)) {
        index = (index + (right ? 1 : options - 1)) % options;
        if (cursor_ == Param::faction and
            value(Param::faction) == (int)Faction::sylph and
            not has_completed_adv_mode()) {
            index = (index + (right ? 1 : options - 1)) % options;
        }
        show_parameter(cursor_);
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

    APP.player_island().init_terrain(4);
    APP.player_island().clear_rooms();
    offline_vs_castle_reset();
    offline_vs_log_begin(match_coins(),
                         opponent_coins(),
                         value(Param::difficulty),
                         params_[Param::layout],
                         value(Param::prep),
                         value(Param::faction),
                         value(Param::weather));

    // (name x y), the first one is the core
    Coins layout_cost = 0;
    RoomCoord start{0, 13};
    bool first = true;
    lisp::l_foreach(layout_entry(params_[Param::layout])->cons().cdr(),
                    [&](lisp::Value* room) {
                        auto mt = load_metaclass(
                            lisp::get_list(room, 0)->symbol().name());
                        const RoomCoord pos{
                            (u8)lisp::get_list(room, 1)->integer().value_,
                            (u8)lisp::get_list(room, 2)->integer().value_};
                        if (not mt) {
                            return;
                        }
                        (*mt)->create(&APP.player_island(), pos);
                        if (first) {
                            start = pos;
                            first = false;
                        } else {
                            layout_cost += (*mt)->cost();
                        }
                    });
    APP.set_coins(std::max(match_coins() - layout_cost, Coins(0)));

    const auto race = faction == Faction::goblin  ? Character::Race::goblin
                      : faction == Faction::sylph ? Character::Race::sylph
                                                  : Character::Race::default_race;

    for (u8 i = 0; i < 2; ++i) {
        auto chr = alloc_entity<Character>(&APP.player_island(),
                                           &APP.player(),
                                           RoomCoord{u8(start.x + i), u8(start.y + 1)},
                                           false);
        chr->__assign_id(i + 1);
        chr->set_race(race);
        APP.player_island().add_character(std::move(chr));
    }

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
