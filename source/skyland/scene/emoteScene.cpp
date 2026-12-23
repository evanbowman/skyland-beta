////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "emoteScene.hpp"
#include "globals.hpp"
#include "inspectP2Scene.hpp"
#include "readyScene.hpp"
#include "skyland/network.hpp"
#include "skyland/scene_pool.hpp"
#include "skyland/skyland.hpp"



namespace skyland
{



void EmoteScene::enter(Scene& prev)
{
    ActiveWorldScene::enter(prev);

    if (auto ws = prev.cast_world_scene()) {
        if (ws->is_far_camera()) {
            far_camera();
        }
    }

    const auto st = calc_screen_tiles();
    PLATFORM.set_overlay_tile(st.x / 2 - 4, st.y / 2 - 1, 173);
    PLATFORM.set_overlay_tile(st.x / 2 + 3, st.y / 2 - 1, 172);

    select(globals().last_emote_);
}



void EmoteScene::exit(Scene& next)
{
    ActiveWorldScene::exit(next);

    const auto st = calc_screen_tiles();
    PLATFORM.set_overlay_tile(st.x / 2 - 4, st.y / 2 - 1, 0);
    PLATFORM.set_overlay_tile(st.x / 2 + 3, st.y / 2 - 1, 0);
}



void EmoteScene::select(int emote)
{
    globals().last_emote_ = emote;
    anim_timer_ = 0;
    frame_ = 0;

    if (not preview_) {
        preview_ = PLATFORM.make_dynamic_texture();
    }

    if (preview_) {
        (*preview_)->remap(emote_info((EmoteId)emote).frames_[0] * 2);
    }
}



ScenePtr EmoteScene::update(Time delta)
{
    if (auto scene = ActiveWorldScene::update(delta)) {
        return scene;
    }

    auto resume = [this]() -> ScenePtr {
        if (is_far_camera() and APP.opponent_island()) {
            return make_scene<InspectP2Scene>();
        }
        return make_scene<ReadyScene>();
    };

    if (APP.exit_condition() not_eq App::ExitCondition::none) {
        return resume();
    }

    anim_timer_ += delta;
    if (anim_timer_ > emote_frame_time) {
        anim_timer_ = 0;
        frame_ = not frame_;
        if (preview_) {
            const auto& info = emote_info((EmoteId)globals().last_emote_);
            (*preview_)->remap(info.frames_[frame_] * 2);
        } else {
            select(globals().last_emote_);
        }
    }

    auto test_button = [&](Button k) {
        return APP.player().test_button(
            k, milliseconds(500), milliseconds(100));
    };

    APP.player().button_held_distribute();

    static constexpr const int count = (int)EmoteId::count;
    const u8 selection = globals().last_emote_;

    if (test_button(Button::right)) {
        PLATFORM.speaker().play_sound("cursor_tick", 0);
        select((selection + 1) % count);
    } else if (test_button(Button::left)) {
        PLATFORM.speaker().play_sound("cursor_tick", 0);
        select((selection + count - 1) % count);
    }

    if (APP.player().button_down(Button::action_1)) {
        preview_.reset();

        show_emote((EmoteId)selection, true);

        network::packet::EmoteSent p;
        p.emote_ = selection;
        network::transmit(p);

        return resume();
    }

    if (APP.player().button_down(Button::action_2) or
        APP.player().button_down(Button::start)) {
        return resume();
    }

    return null_scene();
}



void EmoteScene::display()
{
    if (preview_) {
        const auto view = PLATFORM.screen().get_view().int_center();
        const auto screen = PLATFORM.screen().size().cast<s32>();

        Sprite spr;
        spr.set_texture_index((*preview_)->mapping_index());
        spr.set_origin({16, 16});
        spr.set_position({Fixnum::from_integer(view.x + screen.x / 2),
                          Fixnum::from_integer(view.y + screen.y / 2)});
        PLATFORM.screen().draw(spr);
    }

    ActiveWorldScene::display();
}



} // namespace skyland
