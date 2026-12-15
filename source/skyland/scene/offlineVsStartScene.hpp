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
#include "skyland/types.hpp"
#include "worldScene.hpp"



namespace skyland
{



// Tries generating islands until one is close to the coin target. One per
// step(), since generating an island is slow on GBA.
class OfflineVsOpponentSearch
{
public:
    void begin(u32 seed, Coins coins);
    bool step();

    Coins value() const
    {
        return best_value_;
    }

private:
    u32 seed_ = 0;
    Coins target_ = 0;
    Coins cap_ = 0;
    u8 order_[16];
    u8 tries_ = 0;
    u8 last_ = 0;
    u8 best_ = 0;
    Coins best_value_ = 0;
    Coins best_miss_ = 0;
    u8 cheapest_ = 0;
    Coins cheapest_value_ = 0;
    bool searched_ = false;
};



// For the match harness. Returns the island's value.
Coins offline_vs_generate_opponent(u32 seed, Coins coins);



// Keeps the player's castle as it was at its most valuable, and saves it when
// the match ends, so that the next match can start from it. In dev mode, also
// keeps the last few in /vs/castle_<n>.lisp, for tools/ai_match.py --castle.
void offline_vs_castle_reset();
void offline_vs_castle_update(Time delta);
void offline_vs_castle_save(const char* result); // win, loss or quit

const char* offline_vs_last_match_file();



// Generates the opponent after prep, so that procgen can react to what the
// player built.
class OfflineVsStartScene : public WorldScene
{
public:
    OfflineVsStartScene(bool match_start) : match_start_(match_start)
    {
    }


    void enter(Scene& prev) override;
    void exit(Scene& next) override;

    ScenePtr update(Time delta) override;
    void display() override;

private:
    void finish();

    OfflineVsOpponentSearch search_;
    bool match_start_;

    Optional<Text> text_;
};



} // namespace skyland
