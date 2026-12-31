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


#include "opponent.hpp"
#include "skyland/network.hpp"



namespace skyland
{



class MultiplayerPeer : public Opponent, public network::Listener
{
public:
    MultiplayerPeer();


    void update(Time delta) override;


    void receive(const network::packet::RoomConstructed& packet) override;


    void receive(const network::packet::RoomSalvaged& packet) override;


    void receive(const network::packet::WeaponSetTarget& packet) override;


    void receive(const network::packet::DroneSetTarget& packet) override;


    void receive(const network::packet::RoomDestroyed& packet) override;


    void receive(const network::packet::ChrSetTargetV2& packet) override;


    void receive(const network::packet::ChrBoardedV2& packet) override;


    void receive(const network::packet::ChrDisembarkV2& packet) override;


    void receive(const network::packet::ChrDiedV2& packet) override;


    void receive(const network::packet::ReplicantCreated& packet) override;


    void receive(const network::packet::DroneSpawn& packet) override;


    void receive(const network::packet::DroneDestroyed& packet) override;


    void
    receive(const network::packet::OpponentBulkheadChanged& packet) override;


    void receive(const network::packet::ProgramVersion& packet) override;


    void receive(const network::packet::Ping& packet) override;


    void receive(const network::packet::Echo& packet) override;


    void receive(const network::packet::DynamiteActivated& packet) override;


    void receive(const network::packet::PlayMusic& packet) override;


    void receive(const network::packet::RoomHealthSync& packet) override;


    void receive(const network::packet::ChrHealthSync& packet) override;


    void receive(const network::packet::FireSync& packet) override;


    void receive(const network::packet::FlagSync& packet) override;


    void receive(const network::packet::EmoteSent& packet) override;


    void receive(const network::packet::RoomUpgraded& packet) override;


    const FlagPixels* custom_flag() const override;


private:
    void update_health_sync(Time delta);

    struct HealthSync
    {
        // Health last reported for the room whose top-left corner is at
        // [x][y], or -1 if nothing has been reported there.
        Health rooms_[16][16];
        // Fire grid columns last reported, bit n = row n.
        u16 fire_cols_[16] = {};
        // The fire grid as of the last scan that found nothing to report, so
        // that an unchanged grid costs one memcmp per frame.
        Bitmatrix<16, 16> fire_clean_;
        u32 room_index_ = 0;
        u32 chr_index_ = 0;
        u8 fire_index_ = 0;
        u8 trickle_phase_ = 0;
        Time trickle_timer_ = 0;

        // The opponent's flag, and a bitmask of the chunks received so far.
        FlagPixels flag_ = {};
        u32 flag_received_ = 0;
        Time flag_send_wait_ = 0;
        u8 flag_send_chunk_ = 0;
        u8 flag_send_passes_ = 0;
    };

    DynamicMemory<HealthSync> health_sync_;

    u64 ping_send_time_ = 0;
    Time heartbeat_interval_ = seconds(5);
    Time heartbeat_send_counter_ = 0;
    Time heartbeat_recv_counter_ = 0;
    u16 ping_id_ = 0;
};



// Upgrading a block may move other blocks, along with any characters inside,
// and cancels their movement. Each console calls this after an upgrade, to
// resend the destinations (or resting positions) of its own characters.
void transmit_crew_targets(Island& island);



} // namespace skyland
