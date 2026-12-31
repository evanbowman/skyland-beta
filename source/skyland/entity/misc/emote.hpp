////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#pragma once


#include "platform/platform.hpp"
#include "skyland/entity.hpp"



namespace skyland
{



// NOTE: sent over the network, so append new emotes to the end.
enum class EmoteId : u8 {
    laugh,
    rage,
    cry,
    // shock,
    smug,
    white_flag,
    skull,
    // good_game,
    count,
};



struct EmoteInfo
{
    // Two animation frames, as 32x32 slots in spritesheet.png.
    u8 frames_[2];
    const char* sound_;
};



const EmoteInfo& emote_info(EmoteId id);



static constexpr const Time emote_frame_time = milliseconds(250);



// Flies out of the sender's island, then rests at the top of the screen.
class Emote : public Entity
{
public:
    Emote(Platform::DynamicTexturePtr dt, EmoteId id, bool near);


    void update(Time delta) override;


    void rewind(Time delta) override;


    void display() const;


    // Start over from the sender's island, as a different emote.
    void restart(EmoteId id);


    bool entity_oom_deletable() const override
    {
        return false;
    }


    Emote* cast_emote() override
    {
        return this;
    }


    // Sent by the player, rather than by the opponent.
    bool is_near() const
    {
        return near_;
    }


private:
    void update_position();

    Platform::DynamicTexturePtr dt_;
    u64 last_time_;
    Time timer_ = 0;
    Time anim_timer_ = 0;
    EmoteId id_;
    bool near_;
    u8 frame_ = 0;
};



// The emote that a player currently has onscreen, if any.
Emote* find_emote(bool near);



// Replaces any emote that the same player already has onscreen.
void show_emote(EmoteId id, bool near);



void display_emotes();



} // namespace skyland
