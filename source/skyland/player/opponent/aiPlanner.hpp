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


#include "allocator.hpp"
#include "number/numeric.hpp"
#include "skyland/types.hpp"



// Decides what an AI island should build, rebuild, or salvage. Each option gets
// scored by how much it improves (their time to kill us) / (our time to kill
// them), per coin, using battleEstimate.
//
// The search is spread out over many frames, a little at a time, because it's
// far too slow on the GBA to do all at once.



namespace skyland
{



class Island;



struct Intent
{
    enum class Kind : u8 { none, build, salvage };

    Kind kind_ = Kind::none;
    u8 metaclass_ = 0;
    u8 x_ = 0;
    u8 y_ = 0;
};



struct PlannerMine;
struct PlannerTheirs;
struct PlannerArms;



// Lives in a scratch buffer, and grabs three more while a search runs.
struct PlannerState
{
    // The starting layout, for rebuilding.
    struct BlueprintEntry
    {
        u8 metaclass_;
        u8 x_;
        u8 y_;
    };
    BlueprintEntry blueprint_[92];
    u8 blueprint_count_;

    struct Candidate
    {
        Intent intent_;
        s32 gain_;
        Coins coins_;
    };

    u32 cursor_;
    u8 stage_;

    // Candidates that change either side's weapons get scored over three
    // frames.
    struct Scoring
    {
        Intent intent_;
        u8 phase_;
        u8 index_;
        Coins refund_;
        s32 my_ttk_;
    };
    Scoring scoring_;

    // How much more an arc gun is worth than its damage, against this enemy.
    // In 16ths.
    u8 arc_;

    // Set by the AI while its power drain exceeds supply: only build power.
    bool power_needed_;

    // A radiator against boarders, or a room to clear for one. Takes priority.
    Intent counter_;
    RoomCoord cleared_; // where we last cleared for one

    // From the last search, with some slack so it doesn't flicker.
    bool behind_;

    // Builds the AI keeps losing; the planner won't pick them.
    Intent blocked_[4];
    u8 blocked_count_;

    Candidate best_affordable_;
    Candidate best_fundable_; // if we sold something first
    Candidate best_salvage_;
    Coins max_refund_;

    struct Memory
    {
        DynamicMemory<PlannerMine> mine_;
        DynamicMemory<PlannerTheirs> theirs_;
        DynamicMemory<PlannerArms> arms_;
    };
    Optional<Memory> memory_;
};



void planner_snapshot(PlannerState& s, Island& self);


void planner_begin(PlannerState& s);


// Returns true when the search is finished.
bool planner_step(PlannerState& s,
                  Island& self,
                  Island& enemy,
                  Coins available,
                  int work);


Intent planner_decide(const PlannerState& s, Coins available);


// Rechecks an intent before carrying it out, since things change while the
// cursor is on its way. Returns true once valid is set.
bool planner_check_step(PlannerState& s,
                        const Intent& intent,
                        Island& self,
                        Island& enemy,
                        Coins available,
                        bool& valid);


// Returns the change in coins. Island::repaint is expensive on GBA, so
// defer_repaint leaves it for the caller to schedule.
Coins planner_execute(const Intent& intent,
                      Island& self,
                      bool defer_repaint = false);



} // namespace skyland
