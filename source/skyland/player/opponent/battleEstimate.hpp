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


#include "number/numeric.hpp"
#include "optional.hpp"
#include "skyland/coord.hpp"
#include "skyland/room_metatable.hpp"



namespace skyland
{



class Island;



// Roughly how long (in milliseconds) the attacker would take to destroy all of
// the defender's power rooms, assuming nobody builds anything.
//
// Horizontal weapons hit the first block in a row, vertical ones the top block
// in a column, so the attacker has to chew through whatever is in front of a
// power room along the cheapest row and column. The defender digs toward the
// attacker's weapons in the same way, and a weapon stops counting once it
// would have been reached. Ion cannons only hurt ion-sensitive blocks and pass
// through the rest. Crew, fire, drones, repairs, splash and arc chains are all
// ignored. Damage rates are in thousandths of a point per second, everything is
// integer math.
Optional<s32> estimate_time_to_kill(Island& attacker, Island& defender);



// The block to shoot next to get at whichever weapon or power room is easiest
// to reach.
Optional<RoomCoord> focus_target(Island& defender, bool vertical);



struct Firepower
{
    s32 horizontal_ = 0;
    s32 vertical_ = 0;
    s32 ion_ = 0;
};


enum class Lane : u8 { horizontal, vertical, ion };


Lane weapon_lane(RoomMeta& mt);


// Zero for anything that isn't a weapon, as far as the estimate is concerned.
s32 rated_dps(RoomMeta& mt);


struct DefenseModel
{
    static constexpr int capacity = 96;

    u8 grid_[16][16]; // room index + 1

    Health hp_[capacity];
    u8 x_[capacity];
    u8 y_[capacity];
    u8 w_[capacity];
    u8 h_[capacity];
    bool power_[capacity];
    bool alive_[capacity];
    u8 ion_[capacity]; // 0, ion_sensitive, ion_cancels, or ion_reactive
    u8 roof_[capacity]; // missile resistance, see roof_kind
    u8 count_;

    bool from_right_;
};


static constexpr u8 room_trait_solar = 1;
static constexpr u8 room_trait_tech = 2; // workshop or manufactory
static constexpr u8 room_trait_arc = 16;
u8 room_traits(RoomMeta& mt);




void model_island(Island& island, DefenseModel& out);


bool model_push(DefenseModel& m, RoomMeta& mt, const RoomCoord& pos);
void model_pop(DefenseModel& m);

// Models room r as a fresh room of another type, the same size.
void model_retype(DefenseModel& m, int r, RoomMeta& mt);


struct Arsenal
{
    static constexpr int capacity = 32;

    struct Weapon
    {
        s32 dps_;
        s32 survives_;
        s32 row_cost_; // health in front of it, from the side
        s32 col_cost_; // and from above
        u16 row_ion_;
        u8 room_;
        u8 lane_ : 2;
        u8 ion_kills_ : 1;
    };

    Weapon weapons_[capacity];
    u8 count_;
};


// Arsenals need to fit in the planner's scratch buffers.
static_assert(sizeof(Arsenal::Weapon) == 20);


void arsenal(Island& island, const DefenseModel& own, Arsenal& out);


void arsenal_push(Arsenal& a, const DefenseModel& own, int room, s32 dps,
                  Lane lane);


// Returns true if any weapon's path cost changed.
bool arsenal_update_paths(Arsenal& a, const DefenseModel& own, int room);


// Works out how long each side's weapons survive. ai_attrition is the percent
// of fire each side spends on the other's weapons.
void arsenal_duel(Arsenal& a, Arsenal& b);



Optional<s32> time_to_kill(const Arsenal& a, const DefenseModel& m);


// time_to_kill's first round of path costs, worked out once for a model that
// then only changes a room at a time.
struct KillSeed
{
    static constexpr int targets = 8;
    static constexpr int lines = 4;

    struct Target
    {
        u8 room_;
        u8 stale_rows_;
        u8 stale_cols_;
        bool row_k_[lines];
        s32 row_c_[lines];
        s32 row_i_[lines];
        s32 col_c_[lines];
    };

    Target targets_[targets];
    u8 count_;
};


void kill_seed(const DefenseModel& m, KillSeed& out);


// For m as it was seeded, apart from room changed (added, removed or altered),
// if any. The same result as without the seed.
Optional<s32> time_to_kill(const Arsenal& a,
                           const DefenseModel& m,
                           const KillSeed& seed,
                           int changed = -1);


s32 reload_ms(RoomMeta& mt);


// How long the enemy would take to destroy w if everything they have fired at it.
s32 time_to_reach(const Arsenal::Weapon& w, const Arsenal& enemy);
s32 time_to_reach(const DefenseModel& own, int room, const Arsenal& enemy);



// Logs estimates every ten seconds if battle_estimate_log is set. See
// tools/battle_estimate_report.py.
void battle_estimate_log_update();



} // namespace skyland
