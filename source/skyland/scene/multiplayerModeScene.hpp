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


#include "graphics/overlay.hpp"
#include "skyland/scene.hpp"



namespace skyland
{



class MultiplayerModeScene : public Scene
{
public:
    void enter(Scene& prev) override;
    void exit(Scene& next) override;

    ScenePtr update(Time delta) override;
    void display() override;

private:
    void show_description();

    Optional<Text> title_;
    Buffer<Text, 2> options_;
    Optional<TextView> description_;
    Time fade_in_timer_ = 0;
    u8 cursor_ = 0;
    bool to_link_ = false;
    bool exit_ = false;
};



} // namespace skyland
