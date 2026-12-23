////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "emote.hpp"
#include "globals.hpp"
#include "skyland/island.hpp"
#include "skyland/skyland.hpp"



namespace skyland
{



static const EmoteInfo emote_table[(int)EmoteId::count] = {
    {{89, 90}, "click_digital_1"},          // laugh
    {{93, 94}, "click_digital_1"},          // cry
    {{91, 92}, "click_digital_1"},          // rage
    // {{84, 85}, "click_digital_1"},          // shock (TODO)
    {{95, 96}, "click_digital_1"},          // smug
    {{97, 98}, "click_digital_1"},          // white_flag
    {{99, 100}, "click_digital_1"},         // skull
    // {{84, 85}, "click_digital_1"},          // good_game (TODO)
};



const EmoteInfo& emote_info(EmoteId id)
{
    return emote_table[(int)id];
}



static constexpr const Time emote_fly_time = milliseconds(800);
static constexpr const Time emote_rest_time = milliseconds(2900);



Emote::Emote(Platform::DynamicTexturePtr dt, EmoteId id, bool near)
    : Entity({{}, {}}), dt_(dt), id_(id), near_(near)
{
    sprite_.set_texture_index(dt_->mapping_index());
    sprite_.set_origin({16, 16});

    // Drawn by display_emotes() instead, on top of the islands.
    sprite_.set_alpha(Sprite::Alpha::transparent);

    restart(id);
}



void Emote::restart(EmoteId id)
{
    id_ = id;
    last_time_ = APP.stat_timer().total();
    timer_ = 0;
    anim_timer_ = 0;
    frame_ = 0;

    dt_->remap(emote_info(id_).frames_[0] * 2);

    update_position();
}



void Emote::update(Time)
{
    // The delta passed to entities is zero during a timeout, when players are
    // most likely to use emotes. The stat timer keeps running.
    const auto now = APP.stat_timer().total();
    const Time delta = now - last_time_;
    last_time_ = now;

    timer_ += delta;
    if (timer_ > emote_fly_time + emote_rest_time) {
        kill();
        return;
    }

    anim_timer_ += delta;
    if (anim_timer_ > emote_frame_time) {
        anim_timer_ = 0;
        frame_ = not frame_;
        dt_->remap(emote_info(id_).frames_[frame_] * 2);
    }

    update_position();
}



void Emote::rewind(Time)
{
    kill();
}



void Emote::update_position()
{
    const auto view = PLATFORM.screen().get_view().int_center();
    const auto screen = PLATFORM.screen().size().cast<s32>();

    // Fits above the timeout text, in the fifth row of the overlay. Each player
    // has their own side, so that two emotes don't overlap.
    const Vec2<s32> goal{screen.x / 2 + (near_ ? -20 : 20), 16};

    Vec2<s32> pos = goal;

    auto isle = near_ ? &APP.player_island() : APP.opponent_island();

    if (isle and timer_ < emote_fly_time) {
        const auto origin = isle->visual_origin();

        // Don't give away the height of the opponent's castle before the match
        // starts.
        const bool hidden = not near_ and
                            globals().multiplayer_prep_seconds_ and
                            not globals().unhide_multiplayer_prep_;

        const int top_row = hidden ? 13 : isle->min_y();

        Vec2<s32> start;
        start.x =
            origin.x.as_integer() + (int)isle->terrain().size() * 8 - view.x;
        start.y = origin.y.as_integer() + (top_row + 15) * 8 - view.y;

        // Islands sit one 512 pixel tilemap height below the spot where they
        // appear onscreen.
        start.y = ((start.y + 256) & 511) - 256;

        // If the island is offscreen, enter from the nearest edge of the
        // screen, rather than spending most of the flight out of view.
        start.x = clamp(start.x, (s32)-16, screen.x + 16);
        start.y = clamp(start.y, (s32)-16, screen.y + 16);

        const auto t = smoothstep(0.f, (Float)emote_fly_time, (Float)timer_);

        pos.x = start.x + (goal.x - start.x) * t;
        pos.y = start.y + (goal.y - start.y) * t;
    }

    sprite_.set_position({Fixnum::from_integer(pos.x + view.x),
                          Fixnum::from_integer(pos.y + view.y)});
}



void Emote::display() const
{
    auto spr = sprite_;
    spr.set_alpha(Sprite::Alpha::opaque);
    PLATFORM.screen().draw(spr);
}



Emote* find_emote(bool near)
{
    for (auto& effect : APP.effects()) {
        if (auto emote = effect->cast_emote()) {
            if (emote->is_near() == near and emote->alive()) {
                return emote;
            }
        }
    }
    return nullptr;
}



void show_emote(EmoteId id, bool near)
{
    PLATFORM.speaker().play_sound(emote_info(id).sound_, 2);

    if (auto prev = find_emote(near)) {
        prev->restart(id);
        return;
    }

    // Fire and large explosions use dynamic textures too, so there may not be
    // one available.
    if (auto dt = PLATFORM.make_dynamic_texture()) {
        if (auto e = APP.alloc_entity<Emote>(*dt, id, near)) {
            APP.effects().push(std::move(e));
        }
    }
}



void display_emotes()
{
    for (auto& effect : APP.effects()) {
        if (effect->sprite().get_alpha() == Sprite::Alpha::transparent) {
            if (auto emote = effect->cast_emote()) {
                emote->display();
            }
        }
    }
}



} // namespace skyland
