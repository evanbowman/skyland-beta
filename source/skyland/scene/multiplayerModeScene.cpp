////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "multiplayerModeScene.hpp"
#include "multiplayerConnectScene.hpp"
#include "offlineVsSettingsScene.hpp"
#include "skyland/skyland.hpp"
#include "titleScreenScene.hpp"



namespace skyland
{



void MultiplayerModeScene::enter(Scene& prev)
{
    PLATFORM.screen().set_view({});
    PLATFORM.screen().set_shader(passthrough_shader);
    PLATFORM.load_overlay_texture("overlay_challenges");

    const auto title = SYSTR(menu_text_multiplayer);
    title_.emplace(
        title->c_str(),
        OverlayCoord{(u8)centered_text_margins(utf8::len(title->c_str())), 1});

    options_.emplace_back(SYSTR(mt_link_cable)->c_str(), OverlayCoord{4, 5});
    options_.emplace_back(SYSTR(mt_offline_vs)->c_str(), OverlayCoord{4, 7});

    for (u8 x = 0; x < 28; ++x) {
        PLATFORM.set_tile(Layer::overlay, 1 + x, 10, 95);
    }

    show_description();

    PLATFORM.screen().fade(1.f, ColorConstant::rich_black, {}, false, false);
}



void MultiplayerModeScene::show_description()
{
    const auto text = cursor_ == 0 ? SYSTR(mt_link_cable_desc)
                                   : SYSTR(mt_offline_vs_desc);
    if (not description_) {
        description_.emplace();
    }
    description_->assign(
        text->c_str(),
        {1, 12},
        {28, 7},
        0,
        Text::OptColors{
            {custom_color(0xb6b6e3), ColorConstant::rich_black}});
}



void MultiplayerModeScene::exit(Scene& next)
{
    // Black out before the next scene swaps textures, which would otherwise
    // show mid-frame.
    PLATFORM.screen().fade(1.f, ColorConstant::rich_black, {}, true, true);

    PLATFORM.fill_overlay(0);

    title_.reset();
    options_.clear();
    description_.reset();

    if (to_link_) {
        PLATFORM.load_overlay_texture("overlay");
    }
}



ScenePtr MultiplayerModeScene::update(Time delta)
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

    if (p.button_down(Button::up) or p.button_down(Button::down)) {
        cursor_ = not cursor_;
        PLATFORM.speaker().play_sound("cursor_tick", 0);
        show_description();
    }

    if (p.button_down(Button::action_1) or p.button_down(Button::start)) {
        exit_ = true;
        if (cursor_ == 0) {
            to_link_ = true;
            APP.game_mode() = App::GameMode::multiplayer;
            return MultiplayerConnectScene::setup();
        }
        return make_scene<OfflineVsSettingsScene>();
    }

    if (p.button_down(Button::action_2)) {
        exit_ = true;
        return make_scene<TitleScreenScene>(5);
    }

    return null_scene();
}



void MultiplayerModeScene::display()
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
        {18.0_fixed, 39.0_fixed + Fixnum::from_integer(cursor_ * 16)});
    PLATFORM.screen().draw(spr);
}



} // namespace skyland
