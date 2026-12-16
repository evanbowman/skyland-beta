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


#include "aiPlanner.hpp"
#include "allocator.hpp"
#include "opponent.hpp"
#include "skyland/island.hpp"
#include "skyland/types.hpp"



namespace skyland
{



class Drone;
class Cannon;
class ArcGun;
class BeamGun;
class FlakGun;
class Ballista;
class DroneBay;
class ClumpBomb;
class IonCannon;
class FireCharge;
class RocketSilo;
class MissileSilo;
class Character;



class EnemyAI : public Opponent
{
public:
    EnemyAI()
    {
        ai_island_ = nullptr;
        target_island_ = nullptr;
    }


    EnemyAI(Island* ai_island, Island* target_island)
    {
        ai_island_ = ai_island;
        target_island_ = target_island;
    }


    ~EnemyAI()
    {
        release_build();
    }

    EnemyAI(const EnemyAI&) = delete;
    EnemyAI& operator=(const EnemyAI&) = delete;


    void update(Time delta) override;


    void on_room_damaged(Room&) override;
    void on_splash_damage(Room&, RoomCoord origin, Health damage) override;


    static void assign_boarded_character(Character& character,
                                         Player* owner,
                                         Island* ai_island,
                                         Island* target_island);


    static void assign_local_character(Character& character,
                                       Player* owner,
                                       Island* ai_island,
                                       bool repair_priority = false);


    using RoomsView = Island::RoomsView;


    static void update_room(Room& room,
                            RoomsView rooms,
                            Player* owner,
                            Island* ai_island,
                            Island* target_island);


    static void drone_set_target(RoomsView rooms,
                                 Drone& drone,
                                 Island* ai_island,
                                 Island* target_island);


private:
    void update_drone_ai();
    void update_local_chr_ai();
    void update_boarded_chr_ai();
    void update_weapon_ai();


    static void set_target(RoomsView rooms,
                           Room& generic_gun,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);

    static void set_target(RoomsView rooms,
                           ArcGun& generic_gun,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);

    static void set_target(RoomsView rooms,
                           FireCharge& fire_charge,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);

    static void set_target(RoomsView rooms,
                           MissileSilo& silo,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);

    static void set_target_rocketsilo(RoomsView rooms,
                                      Room& silo,
                                      Player* owner,
                                      Island* ai_island,
                                      Island* target_island);

    static void set_target(RoomsView rooms,
                           ClumpBomb& silo,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);

    static void set_target(RoomsView rooms,
                           IonCannon& cannon,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);


    static void set_target(RoomsView rooms,
                           BeamGun& gun,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);


    static void set_target(RoomsView rooms,
                           FlakGun& gun,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);


    static void set_target(RoomsView rooms,
                           Ballista& ballista,
                           Player* owner,
                           Island* ai_island,
                           Island* target_island);


    static void combat_drone_set_target(RoomsView rooms,
                                        Drone& drone,
                                        Island* ai_island,
                                        Island* target_island);


    static void offensive_drone_set_target(RoomsView rooms,
                                           Drone& drone,
                                           Island* ai_island,
                                           Island* target_island);


    static void update_drone_bay(RoomsView rooms,
                                 DroneBay& db,
                                 Island* ai_island,
                                 Island* target_island);


    void resolve_insufficient_power();


    static void assign_weapon_target(Room& weapon,
                                     const RoomCoord& target,
                                     Island* ai_island);


    Island* ai_island_;
    Island* target_island_;


    static const auto next_action_timeout = seconds(1);
    static const auto insufficent_power_resolve_timeout = (milliseconds(100));
    static const auto character_reassign_timeout = milliseconds(6000);
    static const auto drone_update_timeout_ = seconds(1);


    Time next_action_timer_ = next_action_timeout;

    Time character_reassign_timer_ =
        character_reassign_timeout + milliseconds(500);
    Time local_character_reassign_timer_ = character_reassign_timeout;


    Time insufficent_power_resolve_timer_ = 0;

    Time drone_update_timer_ = 0;

    u32 room_update_index_ = 0;


    // Building/rebuilding, when ai_build is on. Too big to fit in EnemyAI itself,
    // which has to fit in the Boxed storage for the opponent.
    struct BuildState
    {
        PlannerState planner_;

        // unused on the player island, which spends the player's coins
        Coins budget_;

        Time timer_;
        bool searching_;

        Intent pending_;
        RoomCoord cursor_;
        Time cursor_timer_;
        Time cursor_anim_timer_;
        bool cursor_anim_frame_;
        bool repaint_next_;

        Time power_sell_timer_;
        bool search_for_power_;

        int rooms_lost_seen_;
        u8 pace_;

        // Our recent builds, to catch ones we keep losing.
        struct Recent
        {
            Intent intent_;
            Time when_;
        };
        Recent recent_[8];
        u8 recent_next_;
        Time clock_;

        // Splash damage to our power rooms, by the tile the blast started on.
        u8 splash_heat_[16][16];
        Time splash_decay_;
    };

    Time build_interval();
    int build_pace();

    void update_build(Time delta);
    void resolve_power_shortfall(Time delta);
    void carry_out(const Intent& intent);
    BuildState& build_state();
    void release_build();

    // Not DynamicMemory, which doesn't fit in the spectator's Boxed storage.
    Optional<ScratchBufferPtr> build_;

public:
    void on_level_start() override;

    bool build_cursor(Island*& island, RoomCoord& pos, u16& icon) override;

    Optional<Coins> build_coins() override;

    // Overrides ai_build_budget for the next EnemyAI to start building.
    static void set_next_build_budget(Coins budget);

    // 0 normal, 1 fast, 2 very fast: how quickly the next building EnemyAI
    // moves its cursor.
    static void set_next_build_pace(int pace);
};



bool ai_build_enabled(bool on_player_island);



} // namespace skyland
