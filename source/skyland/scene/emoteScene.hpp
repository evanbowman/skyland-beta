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


#include "skyland/entity/misc/emote.hpp"
#include "worldScene.hpp"



namespace skyland
{



// Pick an emote to send to the other player. Versus mode only.
class EmoteScene final : public ActiveWorldScene
{
public:
    void enter(Scene& prev) override;


    void exit(Scene& next) override;


    ScenePtr update(Time delta) override;


    void display() override;


private:
    void select(int emote);

    Optional<Platform::DynamicTexturePtr> preview_;
    Time anim_timer_ = 0;
    u8 frame_ = 0;
};



} // namespace skyland
