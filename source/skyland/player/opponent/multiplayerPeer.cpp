////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2023 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "multiplayerPeer.hpp"
#include "skyland/alloc_entity.hpp"
#include "skyland/minimap.hpp"
#include "skyland/entity/drones/droneMeta.hpp"
#include "skyland/entity/misc/emote.hpp"
#include "skyland/room_metatable.hpp"
#include "skyland/rooms/bulkhead.hpp"
#include "skyland/rooms/droneBay.hpp"
#include "skyland/rooms/tnt.hpp"
#include "skyland/rooms/transporter.hpp"
#include "skyland/scene/upgradePromptScene.hpp"
#include "skyland/skyland.hpp"
#include "version.hpp"



namespace skyland
{



MultiplayerPeer::MultiplayerPeer()
    : health_sync_(allocate<HealthSync>("mp-health-sync"))
{
    for (auto& col : health_sync_->rooms_) {
        for (auto& h : col) {
            h = -1;
        }
    }

    if (PLATFORM.network_peer().interface() ==
        Platform::NetworkPeer::Interface::internet) {
        heartbeat_interval_ = seconds(1);
    }
}



void MultiplayerPeer::update(Time delta)
{
    if (PLATFORM.network_peer().is_connected()) {
        network::poll_messages(*this);
    } else {
        PLATFORM.fatal("connection interrupted");
    }

    update_health_sync(delta);

    heartbeat_send_counter_ += delta;
    heartbeat_recv_counter_ += delta;

    if (heartbeat_send_counter_ > heartbeat_interval_) {
        heartbeat_send_counter_ = 0;

        network::packet::Ping heartbeat;
        heartbeat.id_.set(ping_id_++);
        ping_send_time_ = APP.level_timer().total();
        network::transmit(heartbeat);
    }

    if (heartbeat_recv_counter_ > heartbeat_interval_ * 2) {
        PLATFORM.fatal("connection interrupted");
    }
}



// The engine always puts the player on the left side of the map, and the enemy
// on the right side of the map. So we need to flip all x coordinates to
// transform the other console's coordinate system to our own coordinate system.
static u8 invert_axis(u8 x_coord)
{
    // NOTE: Terrain should be guaranteed to be the same size for each
    // multiplayer peer. Our multiplayer setup code syncs the configured terrain
    // size between games, and players are not allowed to build terrain in
    // multiplayer mode.
    return (APP.player_island().terrain().size() - 1) - x_coord;
}



static constexpr const int flag_pixel_count =
    FlagPixels::width * FlagPixels::height;
static constexpr const int flag_chunk_pixels = 8;
static constexpr const int flag_chunk_count =
    (flag_pixel_count + flag_chunk_pixels - 1) / flag_chunk_pixels;



static void transmit_flag_chunk(int chunk)
{
    const auto& flag = APP.custom_flag_image_;
    const int start = chunk * flag_chunk_pixels;

    u32 pixels = 0;
    for (int i = 0; i < flag_chunk_pixels; ++i) {
        const int px = start + i;
        if (px < flag_pixel_count) {
            const u32 val = flag.pixels[px / FlagPixels::height]
                                       [px % FlagPixels::height];
            pixels |= (val & 0xf) << (i * 4);
        }
    }

    network::packet::FlagSync p;
    p.start_pixel_ = start;
    p.pixels_.set(pixels);
    network::transmit(p);
}



// See network::versus_authority(). We report the health of our own rooms and
// characters, and our island's fire grid, so that the other console can correct
// its predictions. The link
// spends most of its time idle, so this costs almost nothing, but stay out of
// the way of gameplay packets.
void MultiplayerPeer::update_health_sync(Time delta)
{
    if (not network::versus_authority() or not APP.opponent_island()) {
        return;
    }

    auto& peer = PLATFORM.network_peer();
    if (peer.send_queue_size() > 1) {
        return;
    }

    auto& hs = *health_sync_;

    auto send_room = [&](Room& room) {
        const auto pos = room.position();
        network::packet::RoomHealthSync p;
        p.x_ = pos.x;
        p.y_ = pos.y;
        p.metaclass_index_.set(room.metaclass_index());
        p.health_.set(room.health());
        network::transmit(p);
        hs.rooms_[pos.x][pos.y] = room.health();
    };

    auto& isle = APP.player_island();

    auto fire_column = [&](u8 x) {
        u16 col = 0;
        for (u8 y = 0; y < 16; ++y) {
            if (isle.fire_position(x, y)) {
                col |= 1 << y;
            }
        }
        return col;
    };

    auto send_fire = [&](u8 x) {
        network::packet::FireSync p;
        p.x_ = x;
        const auto c0 = fire_column(x);
        const auto c1 = fire_column(x + 1);
        p.col0_.set(c0);
        p.col1_.set(c1);
        network::transmit(p);
        hs.fire_cols_[x] = c0;
        hs.fire_cols_[x + 1] = c1;
    };

    // Changes first, at most one per frame. Fire changes are rare, and would
    // starve behind room health in a heavy exchange, so check them first.
    const auto& fire = isle.fire_positions();
    if (memcmp(&fire, &hs.fire_clean_, sizeof fire)) {
        for (u8 x = 0; x < 16; x += 2) {
            if (fire_column(x) not_eq hs.fire_cols_[x] or
                fire_column(x + 1) not_eq hs.fire_cols_[x + 1]) {
                send_fire(x);
                return;
            }
        }
        hs.fire_clean_ = fire;
    }

    auto& rooms = isle.rooms();

    for (auto& room : rooms) {
        const auto pos = room->position();
        if (room->health() > 0 and pos.x < 16 and pos.y < 16 and
            hs.rooms_[pos.x][pos.y] not_eq room->health()) {
            send_room(*room);
            return;
        }
    }

    // Our flag never changes during a match. Send it a few times, spread out, in
    // case the other console misses part of it.
    if (hs.flag_send_passes_ < 3) {
        if (hs.flag_send_wait_ > 0) {
            hs.flag_send_wait_ -= delta;
        } else {
            transmit_flag_chunk(hs.flag_send_chunk_);
            if (++hs.flag_send_chunk_ == flag_chunk_count) {
                hs.flag_send_chunk_ = 0;
                ++hs.flag_send_passes_;
                hs.flag_send_wait_ = seconds(3);
            }
            return;
        }
    }

    // Then a slow sweep over everything, which repairs whatever the other
    // console predicted wrong after our last report.
    hs.trickle_timer_ += delta;
    if (hs.trickle_timer_ < milliseconds(50)) {
        return;
    }
    hs.trickle_timer_ = 0;

    const auto phase = hs.trickle_phase_;
    hs.trickle_phase_ = (phase + 1) % 3;

    if (phase == 2) {
        send_fire(hs.fire_index_);
        hs.fire_index_ = (hs.fire_index_ + 2) % 16;
        return;
    }

    if (phase == 0) {
        if (rooms.size() == 0) {
            return;
        }
        if (hs.room_index_ >= rooms.size()) {
            hs.room_index_ = 0;
        }
        auto& room = *rooms[hs.room_index_++];
        const auto pos = room.position();
        if (room.health() > 0 and pos.x < 16 and pos.y < 16) {
            send_room(room);
        }
        return;
    }

    u32 index = 0;
    Character* found = nullptr;
    bool found_near = false;

    auto visit = [&](Island& isle, Character& chr) {
        if (found or chr.owner() not_eq &APP.player() or chr.health() == 0) {
            return;
        }
        if (index++ == hs.chr_index_) {
            found = &chr;
            found_near = &isle not_eq &APP.player_island();
        }
    };

    auto visit_island = [&](Island& isle) {
        for (auto& room : isle.rooms()) {
            for (auto& chr : room->characters()) {
                visit(isle, *chr);
            }
        }
        for (auto& chr : isle.outdoor_characters()) {
            visit(isle, *chr);
        }
    };

    visit_island(APP.player_island());
    visit_island(*APP.opponent_island());

    if (not found) {
        hs.chr_index_ = 0;
        return;
    }
    ++hs.chr_index_;

    network::packet::ChrHealthSync p;
    p.chr_id_.set(found->id());
    p.health_ = found->health();
    p.near_island_ = found_near;
    network::transmit(p);
}



void MultiplayerPeer::receive(const network::packet::RoomHealthSync& packet)
{
    if (not APP.opponent_island()) {
        return;
    }

    auto room = APP.opponent_island()->get_room(
        {invert_axis(packet.x_), packet.y_});

    // A health of zero means the room is already on its way out here, e.g.
    // from the owner's RoomDestroyed or a local plunder. Don't revive it.
    if (room and room->health() > 0 and
        room->metaclass_index() == packet.metaclass_index_.get()) {
        room->__set_health(packet.health_.get());
        room->update_description();
    }
}



void MultiplayerPeer::receive(const network::packet::FireSync& packet)
{
    auto isle = APP.opponent_island();
    if (not isle or packet.x_ > 14) {
        return;
    }

    const auto terrain = (u8)APP.player_island().terrain().size();

    bool changed = false;

    auto apply = [&](u8 x, u16 col) {
        // Fire can briefly sit past the edge of the terrain (e.g. a particle
        // lance lights the whole row), where there's no mirrored column.
        if (x >= terrain) {
            return;
        }
        const u8 lx = invert_axis(x);
        for (u8 y = 0; y < 16; ++y) {
            const bool burning = col & (1 << y);
            if (burning not_eq isle->fire_position(lx, y)) {
                if (burning) {
                    isle->fire_create({lx, y});
                } else {
                    isle->fire_extinguish({lx, y});
                }
                changed = true;
            }
        }
    };

    apply(packet.x_, packet.col0_.get());
    apply(packet.x_ + 1, packet.col1_.get());

    if (changed and not APP.player_island().fire_texture()) {
        minimap::schedule_repaint();
    }
}



void MultiplayerPeer::receive(const network::packet::EmoteSent& packet)
{
    if (packet.emote_ < (u8)EmoteId::count) {
        show_emote((EmoteId)packet.emote_, false);
    }
}



void MultiplayerPeer::receive(const network::packet::ChrHealthSync& packet)
{
    Island* island = packet.near_island_ ? &player_island() : opponent_island();
    if (not island) {
        return;
    }

    auto chr = island->find_character_by_id(packet.chr_id_.get()).first;
    if (chr and chr->owner() not_eq &APP.player() and chr->health() > 0 and
        packet.health_ > 0) {
        chr->__set_health(packet.health_);
    }
}



void MultiplayerPeer::receive(const network::packet::RoomConstructed& packet)
{
    auto metac = load_metaclass(packet.metaclass_index_.get());
    if (not metac) {
        return;
    }

    if (APP.opponent_island()) {
        const auto size = (*metac)->constructed_size();
        RoomCoord pos{packet.x_, packet.y_};

        pos.x = ((APP.opponent_island()->terrain().size() - 1) - pos.x) -
                (size.x - 1);

        (*metac)->create(APP.opponent_island(), pos);
    }
}



void transmit_crew_targets(Island& island)
{
    if (not network::versus_authority()) {
        return;
    }

    for (auto& room : island.rooms()) {
        for (auto& chr : room->characters()) {
            if (chr->owner() not_eq &APP.player() or not chr->alive()) {
                continue;
            }

            auto target = chr->grid_position();
            if (auto dest = chr->destination()) {
                target = *dest;
            }

            network::packet::ChrSetTargetV2 packet;
            packet.chr_id_.set(chr->id());
            packet.near_island_ = &island not_eq &APP.player_island();
            packet.target_x_ = target.x;
            packet.target_y_ = target.y;
            network::transmit(packet);
        }
    }
}



const FlagPixels* MultiplayerPeer::custom_flag() const
{
    if (health_sync_->flag_received_ == (1u << flag_chunk_count) - 1) {
        return &health_sync_->flag_;
    }
    return nullptr;
}



void MultiplayerPeer::receive(const network::packet::FlagSync& packet)
{
    const int start = packet.start_pixel_;
    if (start % flag_chunk_pixels or start >= flag_pixel_count) {
        return;
    }

    auto& hs = *health_sync_;

    const u32 bit = 1u << (start / flag_chunk_pixels);
    bool changed = not(hs.flag_received_ & bit);
    hs.flag_received_ |= bit;

    const u32 pixels = packet.pixels_.get();
    for (int i = 0; i < flag_chunk_pixels; ++i) {
        const int px = start + i;
        if (px < flag_pixel_count) {
            auto& dst = hs.flag_.pixels[px / FlagPixels::height]
                                       [px % FlagPixels::height];
            const u8 val = (pixels >> (i * 4)) & 0xf;
            changed |= dst not_eq val;
            dst = val;
        }
    }

    auto isle = APP.opponent_island();
    if (changed and custom_flag() and isle) {
        vram_write_flag(hs.flag_, isle->layer());
        isle->show_flag(true);
        isle->schedule_repaint();
    }
}



void MultiplayerPeer::receive(const network::packet::RoomUpgraded& packet)
{
    auto island = APP.opponent_island();
    auto metac = load_metaclass(packet.metaclass_index_.get());

    if (not island or not metac) {
        return;
    }

    const int new_x = (int)invert_axis(packet.new_x_) -
                      ((*metac)->constructed_size().x - 1);

    if (not mirror_room_upgrade(*island,
                                {invert_axis(packet.x_), packet.y_},
                                new_x,
                                packet.metaclass_index_.get())) {
        warning("failed to mirror room upgrade");
    }

    transmit_crew_targets(*island);
}



void MultiplayerPeer::receive(const network::packet::RoomSalvaged& packet)
{
    if (APP.opponent_island()) {
        APP.opponent_island()->destroy_room(
            {invert_axis(packet.x_), packet.y_});
    }
}



void MultiplayerPeer::receive(const network::packet::WeaponSetTarget& packet)
{
    if (APP.opponent_island()) {
        if (auto room = APP.opponent_island()->get_room(
                {invert_axis(packet.weapon_x_), packet.weapon_y_})) {

            room->set_target({invert_axis(packet.target_x_), packet.target_y_},
                             true);
        }
    }
}



void MultiplayerPeer::receive(const network::packet::DroneSetTarget& packet)
{
    if (not APP.opponent_island()) {
        return;
    }

    Island* island = nullptr;

    if (packet.drone_near_) {
        island = APP.opponent_island();
    } else {
        island = &APP.player_island();
    }

    const auto drone_x = invert_axis(packet.drone_x_);
    if (auto drone = island->get_drone({drone_x, packet.drone_y_})) {
        (*drone)->set_target({invert_axis(packet.target_x_), packet.target_y_},
                             false,
                             not packet.target_near_);
    }
}



void MultiplayerPeer::receive(const network::packet::RoomDestroyed& packet)
{
    Island* island = nullptr;

    if (packet.near_island_) {
        // We're authoritative for our own island; see
        // network::versus_authority().
        return;
    } else {
        if (APP.opponent_island()) {
            island = APP.opponent_island();
        }
    }

    if (island) {
        // Ok, so if the game's clocks are sufficently in sync, then the room
        // should already have been destroyed on both consoles by the time this
        // message is received. We're only sending this message in the first
        // place in case stuff gets out of sync.
        if (auto room = island->get_room(
                {invert_axis(packet.room_x_), packet.room_y_})) {
            // We want to at least make sure that the destroyed room is an
            // instance of the same class as the room at the target
            // coordinates. This clears up a few edge-cases.
            auto mt = load_metaclass(packet.metaclass_index_.get());
            if (mt and str_cmp((*room->metaclass())->name(), (*mt)->name()) ==
                           0) {
                room->apply_damage(Room::health_upper_limit(),
                                   {.bypass_remote_authority_ = true});
            }
        }
    }
}



void MultiplayerPeer::receive(const network::packet::ChrSetTargetV2& packet)
{
    Island* island = nullptr;

    if (packet.near_island_) {
        island = &player_island();
    } else {
        island = opponent_island();
    }

    if (island) {
        const RoomCoord dst_coord{invert_axis(packet.target_x_),
                                  packet.target_y_};

        auto info = island->find_character_by_id(packet.chr_id_.get());

        if (info.first) {
            if (info.first->grid_position() == dst_coord and
                not info.first->has_movement_path()) {
                return;
            }
            auto path = find_path(
                island, info.first, info.first->grid_position(), dst_coord);
            if (path and *path) {
                info.first->set_movement_path(std::move(*path));
                return;
            }
        } else {
            // The character may have died here while the message was in transit,
            // even if the opponent has since recalled it to their own island.
            // They'll drop it when our ChrDiedV2 arrives.
            warning(format("chr id % not found!", packet.chr_id_.get()));
        }
    }
}



void MultiplayerPeer::receive(const network::packet::ChrBoardedV2& packet)
{
    if (not opponent_island()) {
        return;
    }

    const auto dst = RoomCoord{invert_axis(packet.dst_x_), packet.dst_y_};

    auto source_island = resolve_island(not packet.transporter_near_);

    if (auto room = source_island->get_room(
            {invert_axis(packet.transporter_x_), packet.transporter_y_})) {
        if (auto t = room->cast<Transporter>()) {
            t->begin_recharge();
            if (t->parent()->interior_visible()) {
                t->parent()->schedule_repaint();
            }
        }
    }

    auto dest_island = resolve_island(packet.transporter_near_);

    if (dest_island == &player_island() and not dest_island->get_room(dst)) {
        // We destroyed the destination room while the message was in transit, so
        // the character is about to be lost. Tell its owner.
        network::packet::ChrDiedV2 died;
        died.chr_id_.set(packet.chr_id_.get());
        died.near_island_ = false;
        network::transmit(died);
    }

    transport_character_impl(
        source_island, dest_island, packet.chr_id_.get(), dst);
}



void MultiplayerPeer::receive(const network::packet::ChrDisembarkV2& packet)
{
    if (not opponent_island()) {
        return;
    }

    const auto dst = RoomCoord{invert_axis(packet.dst_x_), packet.dst_y_};

    auto dest_island = resolve_island(not packet.transporter_near_);

    if (auto room = dest_island->get_room(
            {invert_axis(packet.transporter_x_), packet.transporter_y_})) {
        if (auto t = room->cast<Transporter>()) {
            t->begin_recharge();
            if (t->parent()->interior_visible()) {
                t->parent()->schedule_repaint();
            }
        }
    }

    auto source_island = resolve_island(packet.transporter_near_);

    transport_character_impl(
        source_island, dest_island, packet.chr_id_.get(), dst);
}



void MultiplayerPeer::receive(const network::packet::ChrDiedV2& packet)
{
    Island* island = nullptr;

    if (packet.near_island_) {
        island = &player_island();
    } else {
        island = opponent_island();
    }

    if (island) {

        auto found = island->find_character_by_id(packet.chr_id_.get());

        if (not found.first and opponent_island()) {
            // It may have been transported while the message was in transit.
            island = packet.near_island_ ? opponent_island() : &player_island();
            found = island->find_character_by_id(packet.chr_id_.get());
        }

        if (found.first) {
            // Not apply_damage(): that would stop at 1 health for the
            // opponent's characters. See network::versus_authority().
            found.first->__set_health(0);
        }
    }
}


void MultiplayerPeer::receive(const network::packet::ReplicantCreated& packet)
{
    if (not APP.opponent_island()) {
        return;
    }

    const RoomCoord loc = {invert_axis(packet.src_x_), packet.src_y_};

    auto chr = APP.alloc_entity<Character>(
        APP.opponent_island(), &APP.opponent(), loc, true);

    chr->__assign_id(packet.chr_id_.get());

    if (chr) {
        chr->apply_damage(255 - packet.health_);
        chr->transported();
        APP.opponent_island()->add_character(std::move(chr));
    }
}



void MultiplayerPeer::receive(const network::packet::DroneSpawn& packet)
{
    if (not APP.opponent_island()) {
        return;
    }

    Island* island = nullptr;
    if (packet.destination_near_) {
        island = APP.opponent_island();
    } else {
        island = &APP.player_island();
    }

    const auto x_origin = invert_axis(packet.origin_x_);

    auto [dt, ds] = drone_metatable();
    if (packet.drone_class_ >= ds) {
        StringBuffer<32> err("invalid index! ");
        err += stringify(packet.drone_class_);
        PLATFORM.fatal(err.c_str());
    }
    auto drone_meta = &dt[packet.drone_class_];
    if (auto drone = (*drone_meta)
                         ->create(APP.opponent_island(),
                                  island,
                                  RoomCoord{x_origin, packet.origin_y_})) {

        const RoomCoord drone_bay_pos = {x_origin, u8(packet.origin_y_ + 1)};

        if (auto room = APP.opponent_island()->get_room(drone_bay_pos)) {

            if (room->attach_drone(*drone)) {
                island->drones().push(*drone);
            }

            (*drone)->set_movement_target(
                RoomCoord{invert_axis(packet.deploy_x_), packet.deploy_y_});
        }
    }
}



void MultiplayerPeer::receive(const network::packet::DroneDestroyed& packet)
{
    Island* island = nullptr;
    if (packet.destination_near_) {
        island = APP.opponent_island();
    } else {
        island = &APP.player_island();
    }

    RoomCoord pos;
    pos.x = invert_axis(packet.drone_x_);
    pos.y = packet.drone_y_;

    if (auto drone = island->get_drone(pos)) {
        if (drone) {
            (*drone)->kill();
        }
    }
}



void MultiplayerPeer::receive(


    const network::packet::OpponentBulkheadChanged& packet)
{
    if (not APP.opponent_island()) {
        return;
    }

    const RoomCoord loc = {invert_axis(packet.room_x_), packet.room_y_};

    if (auto room = APP.opponent_island()->get_room(loc)) {
        if (auto bulkhead = room->cast<Bulkhead>()) {
            bulkhead->set_open(packet.open_);
        }
    }
}



void MultiplayerPeer::receive(const network::packet::ProgramVersion& packet)
{
    if (packet.major_.get() not_eq PROGRAM_MAJOR_VERSION or
        packet.minor_ not_eq PROGRAM_MINOR_VERSION or
        packet.subminor_ not_eq PROGRAM_SUBMINOR_VERSION or
        packet.revision_ not_eq PROGRAM_VERSION_REVISION) {

        StringBuffer<48> err;
        err += "got incompatible program version ";
        err += stringify(packet.major_.get());
        err += ".";
        err += stringify(packet.minor_);
        err += ".";
        err += stringify(packet.subminor_);
        err += ".";
        err += stringify(packet.revision_);

        PLATFORM.fatal(err.c_str());
    }
}


void MultiplayerPeer::receive(const network::packet::Ping& packet)
{
    heartbeat_recv_counter_ = 0;

    network::packet::Echo echo;
    echo.id_.set(packet.id_.get());
    network::transmit(echo);
}



void MultiplayerPeer::receive(const network::packet::Echo& packet)
{
    auto id = packet.id_.get();
    if (id not_eq ping_id_ - 1) {
        warning("lost ping!");
    } else {
        auto current_time = APP.level_timer().total();
        auto ping = current_time - ping_send_time_;
        APP.record_ping(ping);
    }
}



void MultiplayerPeer::receive(const network::packet::DynamiteActivated& packet)
{
    if (APP.opponent_island()) {
        RoomCoord pos{invert_axis(packet.x_), packet.y_};

        if (auto room = APP.opponent_island()->get_room(pos)) {
            // We technically don't really need to do a cast here, as we don't
            // need anything from the Explosive class. Just a sanity check, as
            // we shouldn't simply blindly trust whatever the linked game tells
            // us.
            if (room->cast<Explosive>() or room->cast<TNT>()) {
                // Selecting an explosive starts off a countdown by applying one
                // damage point. We want to do the same thing here.
                room->apply_damage(1);
            } else {
                // TODO: fatal error?
            }
        }
    }
}



void MultiplayerPeer::receive(const network::packet::PlayMusic& packet)
{
    PLATFORM.speaker().stream_music("life_in_silco", 0);
}



} // namespace skyland
