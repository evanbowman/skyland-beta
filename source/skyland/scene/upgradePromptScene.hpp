////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2023 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#pragma once

#include "skyland/types.hpp"
#include "worldScene.hpp"



namespace skyland
{



class UpgradePromptScene : public ActiveWorldScene
{
public:
    UpgradePromptScene(const Vec2<u8>& coord,
                       MetaclassIndex upgrade_from,
                       const Room::UpgradeList& upgrade_to);


    void enter(Scene& prev) override;


    void exit(Scene& next) override;


    ScenePtr update(Time delta) override;


    void display() override;


    void repaint();


    void jump_selection(u8 opt);


private:
    MetaclassIndex upgrade_from_;
    Room::UpgradeList upgrade_to_;
    Vec2<u8> target_coord_;

    Optional<Text> text_;
    Optional<Text> yes_text_;
    Optional<Text> no_text_;

    Time flicker_timer_ = 0;
    bool flicker_on_ = false;
    u8 upgrade_index_ = 0;
};



// Replay, on the opponent's island, an upgrade performed by the other player in
// a versus match. The opponent's island is a mirror image of the one where the
// upgrade happened, so blocks displaced to the right there go left here.
// room_coord may be any coordinate inside the room, in our own coordinates, and
// new_x is the left edge of the upgraded room.
// Returns false, with nothing changed, if the upgrade doesn't fit.
bool mirror_room_upgrade(Island& island,
                         const RoomCoord& room_coord,
                         int new_x,
                         MetaclassIndex upgrade_to);



} // namespace skyland
