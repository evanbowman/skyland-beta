////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "aiPlanner.hpp"
#include "allocator.hpp"
#include "battleEstimate.hpp"
#include "skyland/island.hpp"
#include "skyland/room_metatable.hpp"
#include "skyland/rooms/droneBay.hpp"
#include "skyland/rooms/solarCell.hpp"
#include "skyland/rooms/tnt.hpp"
#include "skyland/scene/constructionScene.hpp"
#include "skyland/skyland.hpp"
#include "skyland/timeStreamEvent.hpp"



namespace skyland
{



Coins get_room_cost(Island* island, const RoomMeta& meta);
Coins salvage_value(Room& room);



// Times in this file are in tenths of a second.
static constexpr s32 never = 100000;

static constexpr s32 one = 1 << 16;
static constexpr s32 max_gain = 1 << 30;
static constexpr s32 min_gain = one / 50; // 2%

static constexpr int blueprint_slots = 92;

// Extra values for occupied_. Our shots pass through forcefields (see_through),
// and the lanes are empty tiles that need to stay that way. Ion bursts are the
// odd one out: they hit our own forcefields.
static constexpr u8 see_through = 0xff;
static constexpr u8 fire_lane = 0xfe;
static constexpr u8 ion_lane = 0xfd;
static constexpr int salvage_slots = 92;



static s32 capped(Optional<s32> ms)
{
    return ms ? std::clamp(s32(*ms / 100), s32(1), never) : never;
}



// Split in three to fit the 2k scratch buffers.
struct PlannerMine
{
    DefenseModel model_;
    u8 occupied_[16][16];
    bool supported_[16][16];
    Optional<RoomCoord> enemy_core_;
    s32 my_ttk_;
    s32 their_ttk_;
};

struct PlannerTheirs
{
    DefenseModel model_;
    Arsenal my_arms_;
};

struct PlannerArms
{
    Arsenal their_arms_;
    Arsenal scratch_;
    Arsenal their_scratch_;
};

struct PlannerSeeds
{
    KillSeed mine_;   // for their attack on us
    KillSeed theirs_; // for ours on them
};

// The GBA's scratch buffers are 2k.
static_assert(sizeof(PlannerSeeds) <= 2048);
static_assert(sizeof(PlannerMine) <= 2048);
static_assert(sizeof(PlannerTheirs) <= 2048);
static_assert(sizeof(PlannerArms) <= 2048);



namespace
{
struct Context
{
    Island& self_;
    DefenseModel& mine_;
    DefenseModel& theirs_;
    Island& enemy_;
    Arsenal& my_arms_;
    Arsenal& their_arms_;
    Arsenal& scratch_;
    Arsenal& their_scratch_;
    Optional<RoomCoord>& enemy_core_;
    s32& my_ttk_;
    s32& their_ttk_;
    Coins available_;
    u8 (&occupied_)[16][16];
    bool (&supported_)[16][16];
    KillSeed& my_seed_;
    KillSeed& their_seed_;
    s16 tech_ = -1; // workshops and manufactories, counted when first needed
    s16 manufactories_ = -1;
};
} // namespace



static s32 arc_dps(const PlannerState& s, RoomMeta& mt, s32 dps)
{
    if (room_traits(mt) & room_trait_arc) {
        return (s64(dps) * s.arc_) >> 4;
    }
    return dps;
}



// Costs for the per-frame work budget, roughly in units of 30us on the GBA.
static constexpr int site_work = 1;
static constexpr int score_work = 45;
static constexpr int duel_work = 110;
static constexpr int phase_work = 75;
static constexpr int prepare_work = 60;



static bool can_power(Context& c, RoomMeta& mt)
{
    const auto pwr = mt->consumes_power();
    return pwr <= 0 or
           c.self_.power_supply() - c.self_.power_drain() >= pwr;
}



static bool has_prerequisites(Context& c, RoomMeta& mt)
{
    const auto props = mt->properties();
    if (props & (RoomProperties::workshop_required |
                 RoomProperties::manufactory_required) and
        c.manufactories_ < 0) {
        c.manufactories_ = c.self_.manufactory_count();
        c.tech_ = c.manufactories_ + c.self_.workshop_count();
    }
    if (props & RoomProperties::workshop_required and c.tech_ == 0) {
        return false;
    }
    if (props & RoomProperties::manufactory_required and
        c.manufactories_ == 0) {
        return false;
    }
    // Only one per island: a second one destroys one of the two.
    static const auto backup = metaclass_index("backup-core");
    if (&mt == load_metaclass(backup)) {
        for (auto& room : c.self_.rooms()) {
            if (room->metaclass() == &mt) {
                return false;
            }
        }
    }
    // Solar cells at night.
    if (room_traits(mt) & room_trait_solar and
        SolarCell::factor_power(10) == 0) {
        return false;
    }
    return not c.self_.rooms().full() and can_power(c, mt);
}



static bool restores_power(Context& c, RoomMeta& mt)
{
    // A backup core makes no power while any other power room stands.
    static const auto backup = metaclass_index("backup-core");
    return mt->consumes_power() < 0 and &mt not_eq load_metaclass(backup);
}



static const RoomMeta* amplifier_meta()
{
    static const auto index = metaclass_index("amplifier");
    return load_metaclass(index);
}



// An amplifier speeds up everything touching the 3x3 square around it.
static bool amplifies(int ax, int ay, int x, int y, int w, int h)
{
    return x <= ax + 1 and x + w - 1 >= ax - 1 and y <= ay + 1 and
           y + h - 1 >= ay - 1;
}



static bool amplified(const PlannerState& s, int x, int y, int w, int h)
{
    for (int i = 0; i < s.amp_count_; ++i) {
        if (amplifies(s.amp_x_[i], s.amp_y_[i], x, y, w, h)) {
            return true;
        }
    }
    return false;
}



static s32 amplify(s32 dps)
{
    return dps * 8 / 5;
}



static bool worth_building(Context& c, RoomMeta& mt)
{
    const auto props = mt->properties();
    if (props &
        (RoomProperties::not_constructible | RoomProperties::fluid |
         RoomProperties::plugin | RoomProperties::only_constructible_in_sandbox |
         RoomProperties::singleton)) {
        return false;
    }

    switch (mt->category()) {
    case Room::Category::weapon:
        if (rated_dps(mt) <= 0) {
            return false;
        }
        break;

    case Room::Category::wall:
    case Room::Category::power:
        break;

    default:
        if (&mt not_eq amplifier_meta()) {
            return false;
        }
    }

    if (props & RoomProperties::cancels_ion_damage) {
        // Flimsy as a wall, only worth it against ion fire.
        bool ion = false;
        for (int i = 0; i < c.their_arms_.count_; ++i) {
            ion |= c.their_arms_.weapons_[i].lane_ == (u8)Lane::ion;
        }
        if (not ion) {
            return false;
        }
    }

    return has_prerequisites(c, mt);
}



static bool blocks(Context& c, int x, int y)
{
    const auto v = c.occupied_[x][y];
    return v and v not_eq see_through and v not_eq fire_lane and
           v not_eq ion_lane;
}



static Vec2<int> local_pixel(Context& c, Island& isle, RoomCoord tile)
{
    const auto o = isle.origin();
    const auto so = c.self_.origin();
    return {(o.x - so.x).as_integer() + tile.x * 16 + 8,
            (o.y - so.y).as_integer() + tile.y * 16 + 8};
}



// Should match Cannon::fire. Shots fly straight at the target, so usually at an
// angle.
static void shot_path(Context& c,
                      int x,
                      int y,
                      RoomCoord sz,
                      Optional<RoomCoord> target,
                      Vec2<int>& from,
                      Vec2<int>& to)
{
    const bool fire_left = not is_player_island(&c.self_);

    from = {x * 16 + sz.x * 8 + (fire_left ? -6 : 6), y * 16 + sz.y * 8};

    if (not target) {
        target = c.enemy_core_;
    }
    if (target) {
        to = local_pixel(c, c.enemy_, *target);
    } else {
        to = {fire_left ? -1000 : 1256, from.y};
    }
}



// Cannonballs don't collide with rooms in the firing weapon's own columns.
template <typename F>
static void trace_shot(Vec2<int> from,
                       Vec2<int> to,
                       int col_begin,
                       int col_end,
                       F&& visit)
{
    static constexpr int half = 5; // half a cannonball's hitbox
    static constexpr int step = 4;

    const int dx = to.x - from.x;
    const int dy = to.y - from.y;
    const int dist = std::max(abs(dx), abs(dy));
    if (dist == 0) {
        return;
    }

    auto tile = [](int px) { return (px + 256) / 16 - 16; };

    for (int i = 0; i <= dist; i += step) {
        const int px = from.x + dx * i / dist;
        const int py = from.y + dy * i / dist;

        if (px < -half or px >= 256 + half or py < -half or py >= 256 + half) {
            return;
        }

        for (int tx = tile(px - half); tx <= tile(px + half); ++tx) {
            for (int ty = tile(py - half); ty <= tile(py + half); ++ty) {
                if (tx < 0 or tx > 15 or ty < 0 or ty > 15 or
                    (tx >= col_begin and tx < col_end)) {
                    continue;
                }
                if (not visit(tx, ty)) {
                    return;
                }
            }
        }
    }
}



static void mark_fire_lanes(Context& c, Room& weapon)
{
    const auto p = weapon.position();
    const auto sz = weapon.size();

    // Don't stop at rooms in the way, our shots will clear them eventually.
    const u8 lane = weapon_lane(*weapon.metaclass()) == Lane::ion ? ion_lane
                                                                   : fire_lane;
    auto mark = [&](int x, int y) {
        auto& v = c.occupied_[x][y];
        // Ion lanes are the stricter: forcefields may sit in a cannon's lane.
        if (v == 0 or (lane == ion_lane and v == fire_lane)) {
            v = lane;
        }
        return true;
    };

    switch ((*weapon.metaclass())->weapon_orientation()) {
    case Room::WeaponOrientation::horizontal: {
        Vec2<int> from, to;
        shot_path(c, p.x, p.y, sz, weapon.get_target(), from, to);
        trace_shot(from, to, p.x, p.x + sz.x, mark);
        if (lane == ion_lane) {
            // Ion cannons choose their own targets, anywhere on the enemy
            // island, and a burst stops at our own forcefields. Keep clear
            // the spread of shots across its rows, not just this one.
            int top = 16;
            int bottom = -1;
            for (int x = 0; x < 16; ++x) {
                for (int y = 0; y < 16; ++y) {
                    if (c.theirs_.grid_[x][y]) {
                        top = std::min(top, y);
                        bottom = std::max(bottom, y);
                    }
                }
            }
            const u8 tx = c.enemy_core_ ? c.enemy_core_->x : 0;
            if (bottom >= 0) {
                for (int row : {top, (top + bottom) / 2, bottom}) {
                    shot_path(
                        c, p.x, p.y, sz, RoomCoord{tx, (u8)row}, from, to);
                    trace_shot(from, to, p.x, p.x + sz.x, mark);
                }
            }
        }
        break;
    }

    case Room::WeaponOrientation::vertical:
        for (int x = p.x; x < p.x + sz.x; ++x) {
            for (int y = p.y - 1; y >= 0; --y) {
                mark(x, y);
            }
        }
        break;

    case Room::WeaponOrientation::none:
        break;
    }
}



static bool site_ok(Context& c, RoomMeta& mt, int x, int y, bool check_fire)
{
    const auto sz = mt->constructed_size();

    if (x + sz.x > (int)c.self_.terrain().size() or
        y < construction_zone_min_y or y + sz.y > 15) {
        return false;
    }

    // Rules out most sites, so check it first.
    if (not c.supported_[x][y + sz.y - 1]) {
        return false;
    }

    const bool forcefield = is_forcefield(&mt);
    const bool ion_sensitive =
        mt->properties() & RoomProperties::accepts_ion_damage;
    for (int xx = x; xx < x + sz.x; ++xx) {
        for (int yy = y; yy < y + sz.y; ++yy) {
            const auto v = c.occupied_[xx][yy];
            if (v == ion_lane) {
                if (ion_sensitive) {
                    return false;
                }
                continue;
            }
            if (v and not(v == fire_lane and forcefield)) {
                return false;
            }
        }
    }

    for (auto& dr : c.self_.drones()) {
        auto p = dr->position();
        if (p.x >= x and p.x < x + sz.x and p.y >= y and p.y < y + sz.y) {
            return false;
        }
    }

    if (mt->category() == Room::Category::weapon) {
        switch (mt->weapon_orientation()) {
        case Room::WeaponOrientation::horizontal: {
            if (not check_fire) {
                break;
            }
            Vec2<int> from, to;
            shot_path(c, x, y, sz, {}, from, to);
            const bool ion = weapon_lane(mt) == Lane::ion;
            bool clear = true;
            trace_shot(from, to, x, x + sz.x, [&](int tx, int ty) {
                if (ion) {
                    auto r = c.self_.get_room({(u8)tx, (u8)ty});
                    clear = not r or not((*r->metaclass())->properties() &
                                         RoomProperties::accepts_ion_damage);
                } else {
                    clear = not blocks(c, tx, ty);
                }
                return clear;
            });
            if (not clear) {
                return false;
            }
            break;
        }

        case Room::WeaponOrientation::vertical:
            for (int yy = 0; yy < y; ++yy) {
                if (blocks(c, x, yy)) {
                    return false;
                }
            }
            break;

        case Room::WeaponOrientation::none:
            break;
        }
    }

    return true;
}



static void copy_arsenal(Arsenal& dst, const Arsenal& src)
{
    dst.count_ = src.count_;
    for (int i = 0; i < src.count_; ++i) {
        dst.weapons_[i] = src.weapons_[i];
    }
}



static s32 relative_gain(Context& c, s32 their_ttk, s32 my_ttk)
{
    const s64 gain = s64(their_ttk) * c.my_ttk_ * one /
                         (s64(my_ttk) * c.their_ttk_) -
                     one;
    return std::min(gain, s64(max_gain));
}



static bool better(const PlannerState::Candidate& lhs,
                   const PlannerState::Candidate& rhs)
{
    if (rhs.intent_.kind_ == Intent::Kind::none) {
        return true;
    }
    return s64(lhs.gain_) * rhs.coins_ > s64(rhs.gain_) * lhs.coins_;
}



// The estimate can't see splash, but the AI has seen where it comes from:
// reactive armour there keeps it from spreading.
static s32 splash_bonus(const PlannerState& s, const Intent& intent)
{
    if (intent.kind_ not_eq Intent::Kind::upgrade or
        not((*load_metaclass(intent.metaclass_))->properties() &
            RoomProperties::reactive)) {
        return 0;
    }
    for (int i = 0; i < s.splash_count_; ++i) {
        if (s.splash_x_[i] == intent.x_ and s.splash_y_[i] == intent.y_) {
            return min_gain * 4;
        }
    }
    return 0;
}



static void offer_build(PlannerState& s,
                        Context& c,
                        const Intent& intent,
                        s32 my_ttk,
                        s32 their_ttk,
                        Coins cost = -1)
{
    auto gain = relative_gain(c, their_ttk, my_ttk) + splash_bonus(s, intent);
    if (s.power_needed_) {
        gain = std::max(gain, min_gain);
    }
    if (gain < min_gain) {
        return;
    }
    for (int i = 0; i < s.blocked_count_; ++i) {
        auto& b = s.blocked_[i];
        if (b.metaclass_ == intent.metaclass_ and b.x_ == intent.x_ and
            b.y_ == intent.y_) {
            return;
        }
    }

    PlannerState::Candidate cand;
    cand.intent_ = intent;
    cand.gain_ = gain;
    if (cost < 0) {
        cost = get_room_cost(&c.self_, *load_metaclass(intent.metaclass_));
    }
    cand.coins_ = std::max(cost, Coins(1));

    if (cand.coins_ <= c.available_ + s.max_refund_ and
        better(cand, s.best_fundable_)) {
        s.best_fundable_ = cand;
    }
    if (cand.coins_ <= c.available_ and better(cand, s.best_affordable_)) {
        s.best_affordable_ = cand;
    }
}



static void offer_salvage(PlannerState& s,
                          Context& c,
                          const Intent& intent,
                          Coins refund,
                          s32 my_ttk,
                          s32 their_ttk)
{
    PlannerState::Candidate cand;
    cand.intent_ = intent;
    cand.gain_ = relative_gain(c, their_ttk, my_ttk);
    cand.coins_ = refund;

    // Least advantage lost per coin recovered.
    auto& best = s.best_salvage_;
    if (best.intent_.kind_ == Intent::Kind::none or
        s64(cand.gain_) * best.coins_ > s64(best.gain_) * cand.coins_) {
        best = cand;
    }
}



static bool continue_scoring(PlannerState& s, Context& c)
{
    auto& sc = s.scoring_;
    if (sc.phase_ == 1) {
        sc.my_ttk_ = capped(time_to_kill(c.scratch_, c.theirs_, c.their_seed_));
        sc.phase_ = 2;
        return false;
    }

    const int changed = sc.intent_.kind_ == Intent::Kind::build
                            ? c.mine_.count_ - 1
                            : sc.index_;
    const auto their_ttk =
        capped(time_to_kill(c.their_scratch_, c.mine_, c.my_seed_, changed));
    if (sc.intent_.kind_ == Intent::Kind::build) {
        model_pop(c.mine_);
        offer_build(s, c, sc.intent_, sc.my_ttk_, their_ttk);
    } else if (sc.intent_.kind_ == Intent::Kind::upgrade) {
        c.mine_.hp_[sc.index_] = sc.hp_;
        c.mine_.ion_[sc.index_] = sc.ion_;
        c.mine_.roof_[sc.index_] = sc.roof_;
        offer_build(s, c, sc.intent_, sc.my_ttk_, their_ttk, sc.refund_);
    } else {
        c.mine_.alive_[sc.index_] = true;
        offer_salvage(s, c, sc.intent_, sc.refund_, sc.my_ttk_, their_ttk);
    }
    sc = {};
    return true;
}



static void start_duel(PlannerState& s, Context& c, const Intent& intent)
{
    copy_arsenal(c.their_scratch_, c.their_arms_);
    arsenal_duel(c.scratch_, c.their_scratch_);
    s.scoring_.intent_ = intent;
    s.scoring_.phase_ = 1;
}



// Whether a room here would be in the way of a shot at one of our power rooms,
// from the side or from above. If not, it can't change their time to kill us.
static bool guards_power(const DefenseModel& m, int x, int y, Vec2<u8> sz)
{
    for (int t = 0; t < m.count_; ++t) {
        if (not m.power_[t] or not m.alive_[t]) {
            continue;
        }
        const int tx = m.x_[t];
        const int ty = m.y_[t];
        const bool rows = y < ty + m.h_[t] and ty < y + sz.y;
        const bool cols = x < tx + m.w_[t] and tx < x + sz.x;
        if (rows and (m.from_right_ ? x >= tx + m.w_[t] : x + sz.x <= tx)) {
            return true;
        }
        if (cols and y + sz.y <= ty) {
            return true;
        }
    }
    return false;
}


// Power rooms on the roof or the front face go first, even if the enemy can't
// shoot them yet.
static bool exposed(Context& c, int x, int y, Vec2<u8> sz)
{
    const bool enemy_right = is_player_island(&c.self_);
    for (int cx = x; cx < x + sz.x; ++cx) {
        bool covered = false;
        for (int cy = 0; cy < y and not covered; ++cy) {
            covered = c.self_.get_room({(u8)cx, (u8)cy});
        }
        if (not covered) {
            return true;
        }
    }
    for (int cy = y; cy < y + sz.y; ++cy) {
        bool covered = false;
        if (enemy_right) {
            for (int cx = x + sz.x; cx < 16 and not covered; ++cx) {
                covered = c.self_.get_room({(u8)cx, (u8)cy});
            }
        } else {
            for (int cx = 0; cx < x and not covered; ++cx) {
                covered = c.self_.get_room({(u8)cx, (u8)cy});
            }
        }
        if (not covered) {
            return true;
        }
    }
    return false;
}



// Returns the work done, or -1 if this one needs a frame to itself.
static int consider_build(PlannerState& s,
                          Context& c,
                          RoomMeta& mt,
                          u8 metaclass,
                          int x,
                          int y,
                          bool fresh)
{
    const RoomCoord pos{(u8)x, (u8)y};

    const auto sz = mt->constructed_size();
    const bool amp = &mt == amplifier_meta();
    if ((mt->category() == Room::Category::power or amp) and
        exposed(c, x, y, sz)) {
        return site_work;
    }

    auto dps = arc_dps(s, mt, rated_dps(mt));
    if (dps > 0 and amplified(s, x, y, sz.x, sz.y)) {
        dps = amplify(dps);
    }
    const bool counts = mt->category() == Room::Category::power or
                        guards_power(c.mine_, x, y, mt->constructed_size());

    if (not model_push(c.mine_, mt, pos)) {
        return site_work;
    }
    const int k = c.mine_.count_ - 1;

    copy_arsenal(c.scratch_, c.my_arms_);
    bool shields = arsenal_update_paths(c.scratch_, c.mine_, k);
    if (shields) {
        // Armour for weapons that already last the whole fight changes nothing.
        const s64 end = s64(std::min(c.my_ttk_, c.their_ttk_)) * 100;
        shields = false;
        for (int i = 0; i < c.my_arms_.count_; ++i) {
            auto& before = c.my_arms_.weapons_[i];
            auto& after = c.scratch_.weapons_[i];
            if ((before.row_cost_ not_eq after.row_cost_ or
                 before.col_cost_ not_eq after.col_cost_ or
                 before.row_ion_ not_eq after.row_ion_) and
                before.survives_ < end) {
                shields = true;
                break;
            }
        }
    }
    if (dps > 0) {
        arsenal_push(c.scratch_, c.mine_, k, dps, weapon_lane(mt));
    }

    bool boosts = false;
    if (amp) {
        for (int i = 0; i < c.scratch_.count_; ++i) {
            auto& w = c.scratch_.weapons_[i];
            const auto& m = c.mine_;
            const int r = w.room_;
            if (amplifies(x, y, m.x_[r], m.y_[r], m.w_[r], m.h_[r]) and
                not amplified(s, m.x_[r], m.y_[r], m.w_[r], m.h_[r])) {
                w.dps_ = amplify(w.dps_);
                boosts = true;
            }
        }
        if (not boosts) {
            model_pop(c.mine_);
            return site_work;
        }
    }

    // A power room they can shoot out at once just wastes the coins.
    static constexpr s32 min_power_life = 10000; // ms
    if (mt->category() == Room::Category::power and
        time_to_reach(c.mine_, k, c.their_arms_) < min_power_life) {
        model_pop(c.mine_);
        return score_work;
    }

    Intent intent;
    intent.kind_ = Intent::Kind::build;
    intent.metaclass_ = metaclass;
    intent.x_ = x;
    intent.y_ = y;

    if (shields or dps > 0 or boosts) {
        if (not fresh) {
            model_pop(c.mine_);
            return -1;
        }
        start_duel(s, c, intent);
        return duel_work;
    }

    if (not counts) {
        model_pop(c.mine_);
        return site_work;
    }

    const auto their_ttk =
        capped(time_to_kill(c.their_arms_, c.mine_, c.my_seed_, k));
    model_pop(c.mine_);
    offer_build(s, c, intent, c.my_ttk_, their_ttk);
    return score_work;
}



static const RoomMeta* radiator_meta()
{
    static const auto index = metaclass_index("radiator");
    return load_metaclass(index);
}



static Room* salvageable(Context& c, int index)
{
    const RoomCoord pos{c.mine_.x_[index], c.mine_.y_[index]};
    auto room = c.self_.get_room(pos);
    if (not room or room->position() not_eq pos) {
        return nullptr;
    }
    auto& mt = *room->metaclass();

    // Workshops don't show up in the estimate, but we need them to build
    // anything good.
    if (mt->category() == Room::Category::power or
        &mt == radiator_meta() or &mt == amplifier_meta() or
        room_traits(mt) & room_trait_tech or
        mt->properties() & RoomProperties::salvage_disallowed or
        length(room->characters()) not_eq 0) {
        return nullptr;
    }
    return room;
}



static int consider_salvage(PlannerState& s, Context& c, int index, bool fresh)
{
    auto found = salvageable(c, index);
    if (not found) {
        return site_work;
    }
    auto& room = *found;
    const RoomCoord pos = room.position();

    const Coins refund = salvage_value(room);
    // Only worth selling if it covers what the best build is short by.
    if (refund <= 0 or
        refund < s.best_fundable_.coins_ - c.available_) {
        return site_work;
    }

    c.mine_.alive_[index] = false;

    c.scratch_.count_ = 0;
    bool lost = false;
    for (int i = 0; i < c.my_arms_.count_; ++i) {
        auto& w = c.my_arms_.weapons_[i];
        if (w.room_ == index) {
            lost = true;
        } else {
            c.scratch_.weapons_[c.scratch_.count_++] = w;
        }
    }
    const bool exposes = arsenal_update_paths(c.scratch_, c.mine_, index);

    Intent intent;
    intent.kind_ = Intent::Kind::salvage;
    intent.x_ = pos.x;
    intent.y_ = pos.y;

    if (lost or exposes) {
        if (not fresh) {
            c.mine_.alive_[index] = true;
            return -1;
        }
        start_duel(s, c, intent);
        s.scoring_.index_ = index;
        s.scoring_.refund_ = refund;
        return duel_work;
    }

    if (not guards_power(c.mine_, pos.x, pos.y, room.size())) {
        c.mine_.alive_[index] = true;
        offer_salvage(s, c, intent, refund, c.my_ttk_, c.their_ttk_);
        return site_work;
    }

    const auto their_ttk =
        capped(time_to_kill(c.their_arms_, c.mine_, c.my_seed_, index));
    c.mine_.alive_[index] = true;
    offer_salvage(s, c, intent, refund, c.my_ttk_, their_ttk);
    return score_work;
}



// What room r can become, if anything worth a look.
static Optional<MetaclassIndex>
upgrade_option(Context& c, int r, int option, Room*& room)
{
    const RoomCoord pos{c.mine_.x_[r], c.mine_.y_[r]};
    room = c.self_.get_room(pos);
    if (not room or room->position() not_eq pos or not c.mine_.alive_[r] or
        (*room->metaclass())->category() not_eq Room::Category::wall) {
        return nullopt();
    }
    auto list = room->upgrade_mt_list();
    if (not list or option >= (int)list->size()) {
        return nullopt();
    }
    return (*list)[option];
}



static int consider_upgrade(PlannerState& s,
                            Context& c,
                            int r,
                            MetaclassIndex to,
                            Room& room,
                            bool fresh)
{
    auto& mt = *load_metaclass(to);
    const auto sz = mt->constructed_size();
    if (sz.x not_eq room.size().x or sz.y not_eq room.size().y or
        not worth_building(c, mt) or not has_prerequisites(c, mt)) {
        return site_work;
    }

    Intent intent;
    intent.kind_ = Intent::Kind::upgrade;
    intent.metaclass_ = to;
    intent.x_ = room.position().x;
    intent.y_ = room.position().y;

    // Only reactive armour, where blasts keep reaching our power. Other
    // upgrades didn't help in testing.
    if (not splash_bonus(s, intent)) {
        return site_work;
    }
    const auto added = mt->consumes_power() - room.power_usage();
    if (added > 0 and
        c.self_.power_supply() - c.self_.power_drain() < added) {
        return site_work;
    }
    const Coins cost =
        get_room_cost(&c.self_, mt) - get_room_cost(&c.self_, *room.metaclass());
    if (cost <= 0 or cost > c.available_ + s.max_refund_) {
        return site_work;
    }

    auto& m = c.mine_;
    const auto hp = m.hp_[r];
    const auto ion = m.ion_[r];
    const auto roof = m.roof_[r];
    auto restore = [&] {
        m.hp_[r] = hp;
        m.ion_[r] = ion;
        m.roof_[r] = roof;
    };
    model_retype(m, r, mt);

    copy_arsenal(c.scratch_, c.my_arms_);
    bool shields = arsenal_update_paths(c.scratch_, m, r);
    if (shields) {
        const s64 end = s64(std::min(c.my_ttk_, c.their_ttk_)) * 100;
        shields = false;
        for (int i = 0; i < c.my_arms_.count_; ++i) {
            auto& before = c.my_arms_.weapons_[i];
            auto& after = c.scratch_.weapons_[i];
            if ((before.row_cost_ not_eq after.row_cost_ or
                 before.col_cost_ not_eq after.col_cost_ or
                 before.row_ion_ not_eq after.row_ion_) and
                before.survives_ < end) {
                shields = true;
                break;
            }
        }
    }

    if (shields) {
        if (not fresh) {
            restore();
            return -1;
        }
        start_duel(s, c, intent);
        s.scoring_.index_ = r;
        s.scoring_.refund_ = cost;
        s.scoring_.hp_ = hp;
        s.scoring_.ion_ = ion;
        s.scoring_.roof_ = roof;
        return duel_work;
    }

    if (not guards_power(m, intent.x_, intent.y_, sz) and
        not splash_bonus(s, intent)) {
        restore();
        return site_work;
    }

    const auto their_ttk =
        capped(time_to_kill(c.their_arms_, m, c.my_seed_, r));
    restore();
    offer_build(s, c, intent, c.my_ttk_, their_ttk, cost);
    return score_work;
}



void planner_snapshot(PlannerState& s, Island& self)
{
    s.blueprint_count_ = 0;
    for (auto& room : self.rooms()) {
        auto& mt = *room->metaclass();
        // Rebuilt dynamite just gets blown up again.
        if (mt->properties() &
                (RoomProperties::not_constructible | RoomProperties::fluid) or
            mt->category() == Room::Category::decoration or
            room->cast<Explosive>()) {
            continue;
        }
        if (s.blueprint_count_ == blueprint_slots) {
            break;
        }
        s.blueprint_[s.blueprint_count_++] = {(u8)room->metaclass_index(),
                                              room->position().x,
                                              room->position().y};
    }
}



void planner_begin(PlannerState& s)
{
    s.memory_.reset();
    s.stage_ = 0;
    s.cursor_ = 0;
    memset(s.type_known_, 0, sizeof s.type_known_);
    s.best_affordable_ = {};
    s.best_fundable_ = {};
    s.best_salvage_ = {};
    s.max_refund_ = 0;
    s.scoring_ = {};
    s.counter_ = {};
}



static void find_enemy_core(Context& c)
{
    c.enemy_core_.reset();
    for (auto& room : c.enemy_.rooms()) {
        if ((*room->metaclass())->category() == Room::Category::power) {
            c.enemy_core_ = room->position();
            break;
        }
    }
}



static PlannerState::Memory allocate_memory()
{
    return {allocate_fast<PlannerMine>("ai-plan-mine"),
            allocate_fast<PlannerTheirs>("ai-plan-theirs"),
            allocate_fast<PlannerArms>("ai-plan-arms"),
            allocate_fast<PlannerSeeds>("ai-plan-seeds")};
}



static Context
context(PlannerState::Memory& mem, Island& self, Island& enemy, Coins available)
{
    return {self,
            mem.mine_->model_,
            mem.theirs_->model_,
            enemy,
            mem.theirs_->my_arms_,
            mem.arms_->their_arms_,
            mem.arms_->scratch_,
            mem.arms_->their_scratch_,
            mem.mine_->enemy_core_,
            mem.mine_->my_ttk_,
            mem.mine_->their_ttk_,
            available,
            mem.mine_->occupied_,
            mem.mine_->supported_,
            mem.seeds_->mine_,
            mem.seeds_->theirs_};
}



static constexpr u8 occupancy_stage = 7;



// One step per call, returns true when done.
// Same-type rooms touching the start room, which an arc bolt would chain
// through.
static int room_group(const DefenseModel& t, const u8* type, int start, u8* seen)
{
    u8 queue[DefenseModel::capacity];
    int count = 0;
    queue[count++] = start;
    seen[start] = 1;
    for (int q = 0; q < count; ++q) {
        const int r = queue[q];
        const int x0 = t.x_[r];
        const int y0 = t.y_[r];
        const int w = t.w_[r];
        const int h = t.h_[r];
        auto visit = [&](int x, int y) {
            if (x < 0 or x > 15 or y < 0 or y > 15) {
                return;
            }
            const int n = t.grid_[x][y] - 1;
            if (n >= 0 and not seen[n] and type[n] == type[start]) {
                seen[n] = 1;
                queue[count++] = n;
            }
        };
        for (int x = x0; x < x0 + w; ++x) {
            visit(x, y0 - 1);
            visit(x, y0 + h);
        }
        for (int y = y0; y < y0 + h; ++y) {
            visit(x0 - 1, y);
            visit(x0 + w, y);
        }
    }
    return count;
}



// An arc bolt hits every room in a same-type group, and a group of their
// weapons is worth knocking out together.
static void scan_arc_targets(PlannerState& s, Context& c)
{
    auto& t = c.theirs_;
    u8 type[DefenseModel::capacity];
    u8 weapon[DefenseModel::capacity];
    u8 decoration[DefenseModel::capacity];
    u8 seen[DefenseModel::capacity] = {};
    int i = 0;
    for (auto& room : c.enemy_.rooms()) {
        if (i == t.count_) {
            break;
        }
        auto& mt = *room->metaclass();
        type[i] = room->metaclass_index();
        weapon[i] = mt->category() == Room::Category::weapon;
        decoration[i] =
            room->is_decoration() and not str_eq(mt->name(), "masonry");
        ++i;
    }

    // Arc bolts stop at the first room in the row.
    int group = 0;
    for (int y = 0; y < 16; ++y) {
        int first = -1;
        for (int k = 0; k < 16 and first < 0; ++k) {
            const int n = t.grid_[t.from_right_ ? 15 - k : k][y] - 1;
            if (n >= 0 and not decoration[n]) {
                first = n;
            }
        }
        if (first >= 0 and weapon[first] and not seen[first]) {
            group = std::max(group, room_group(t, type, first, seen));
        }
    }

    s.arc_ = group >= 2 ? std::min(group, 4) * 16 : 16;
}



static void scan_amplifiers(PlannerState& s, Context& c)
{
    s.amp_count_ = 0;
    for (auto& room : c.self_.rooms()) {
        if (room->metaclass() == amplifier_meta() and
            not room->is_powered_down() and s.amp_count_ < 4) {
            s.amp_x_[s.amp_count_] = room->position().x;
            s.amp_y_[s.amp_count_] = room->position().y;
            ++s.amp_count_;
        }
    }
}



static void scale_arc_guns(PlannerState& s, Context& c)
{
    int i = 0;
    int j = 0;
    auto& a = c.my_arms_;
    for (auto& room : c.self_.rooms()) {
        if (i == c.mine_.count_ or j == a.count_) {
            break;
        }
        if (a.weapons_[j].room_ == i) {
            auto& w = a.weapons_[j++];
            w.dps_ = arc_dps(s, *room->metaclass(), w.dps_);
        }
        ++i;
    }
}



static bool prepare(PlannerState& s, Context& c, u8& stage)
{
    switch (stage) {
    case 0:
        model_island(c.self_, c.mine_);
        break;

    case 1:
        model_island(c.enemy_, c.theirs_);
        break;

    case 2:
        arsenal(c.self_, c.mine_, c.my_arms_);
        break;

    case 3:
        arsenal(c.enemy_, c.theirs_, c.their_arms_);
        scan_arc_targets(s, c);
        scale_arc_guns(s, c);
        scan_amplifiers(s, c);
        break;

    case 4:
        arsenal_duel(c.my_arms_, c.their_arms_);
        break;

    case 5:
        kill_seed(c.theirs_, c.their_seed_);
        c.my_ttk_ = capped(time_to_kill(c.my_arms_, c.theirs_, c.their_seed_));
        break;

    case 6:
        kill_seed(c.mine_, c.my_seed_);
        c.their_ttk_ = capped(time_to_kill(c.their_arms_, c.mine_, c.my_seed_));
        break;

    case occupancy_stage:
        c.self_.plot_rooms(c.occupied_);
        for (auto& room : c.self_.rooms()) {
            if (is_forcefield(room->metaclass())) {
                auto p = room->position();
                auto sz = room->size();
                for (int x = p.x; x < p.x + sz.x; ++x) {
                    for (int y = p.y; y < p.y + sz.y; ++y) {
                        c.occupied_[x][y] = see_through;
                    }
                }
            }
        }
        break;

    case occupancy_stage + 1:
        find_enemy_core(c);
        for (auto& room : c.self_.rooms()) {
            if ((*room->metaclass())->category() == Room::Category::weapon) {
                mark_fire_lanes(c, *room);
            } else if (room->cast<DroneBay>()) {
                // drones launch from the row above the bay
                const auto p = room->position();
                for (int x = p.x; x < p.x + room->size().x and p.y > 0; ++x) {
                    if (c.occupied_[x][p.y - 1] == 0) {
                        c.occupied_[x][p.y - 1] = fire_lane;
                    }
                }
            }
        }
        break;

    case occupancy_stage + 2:
        c.self_.plot_construction_zones(c.supported_);
        break;

    default:
        return true;
    }

    ++stage;
    return false;
}



// Things we'd give up to make room for a radiator.
static bool clearable(Room& room)
{
    auto& mt = *room.metaclass();
    if (length(room.characters()) or
        mt->properties() & RoomProperties::salvage_disallowed) {
        return false;
    }
    if (mt->category() == Room::Category::decoration) {
        return true;
    }
    const char* n = mt->name();
    return str_eq(n, "masonry") or str_eq(n, "plundered-room") or
           str_eq(n, "stairwell") or str_eq(n, "stairwell+") or
           str_eq(n, "stairwell++") or str_eq(n, "ladder") or
           str_eq(n, "ladder+");
}



// Radiators hurt everyone nearby, so only where boarders outnumber our crew.
static void counter_boarding(PlannerState& s, Context& c)
{
    if (s.power_needed_) {
        return;
    }

    struct Pos
    {
        u8 x_;
        u8 y_;
    };
    Pos hostile[24];
    Pos own[24];
    int hn = 0;
    int on = 0;
    auto owner = &c.self_.owner();
    int radiators = 0;
    for (auto& room : c.self_.rooms()) {
        if (room->metaclass() == radiator_meta()) {
            ++radiators;
        }
        for (auto& chr : room->characters()) {
            const auto p = chr->grid_position();
            if (chr->owner() == owner) {
                if (on < 24) {
                    own[on++] = {p.x, p.y};
                }
            } else if (hn < 24) {
                hostile[hn++] = {p.x, p.y};
            }
        }
    }
    if (hn < 2 or hn < on or radiators >= 2) {
        return;
    }

    auto& mt = *const_cast<RoomMeta*>(radiator_meta());
    if (not has_prerequisites(c, mt) or
        get_room_cost(&c.self_, mt) > c.available_) {
        return;
    }

    auto near = [](Pos* list, int n, int x, int y) {
        int count = 0;
        for (int i = 0; i < n; ++i) {
            count += abs(list[i].x_ - x) <= 2 and abs(list[i].y_ - y) <= 2;
        }
        return count;
    };

    int best = 0;
    RoomCoord site{};
    const int width = c.self_.terrain().size();
    for (int x = 0; x < width; ++x) {
        for (int y = construction_zone_min_y; y < 15; ++y) {
            const int h = near(hostile, hn, x, y);
            if (h < 2) {
                continue;
            }
            const int o = near(own, on, x, y);
            if (o >= h) {
                continue;
            }

            Room* clear = c.self_.get_room({(u8)x, (u8)y});
            bool ok;
            if (not clear) {
                ok = site_ok(c, mt, x, y, false);
            } else {
                const auto p = clear->position();
                const auto sz = clear->size();
                if (not clearable(*clear) or sz.x not_eq 1 or
                    p.y + sz.y - 1 not_eq y) {
                    continue;
                }
                u8 saved[4];
                for (int i = 0; i < sz.y and i < 4; ++i) {
                    saved[i] = c.occupied_[x][p.y + i];
                    c.occupied_[x][p.y + i] = 0;
                }
                const bool was = c.supported_[x][y];
                auto below = c.self_.get_room({(u8)x, (u8)(y + 1)});
                c.supported_[x][y] = y == 14 or below;
                ok = sz.y <= 4 and site_ok(c, mt, x, y, false);
                c.supported_[x][y] = was;
                for (int i = 0; i < sz.y and i < 4; ++i) {
                    c.occupied_[x][p.y + i] = saved[i];
                }
            }
            if (not ok) {
                continue;
            }

            // Boarders wander: finish the site we cleared, unless it's
            // well out of their way by now.
            const bool ours = x == s.cleared_.x and y == s.cleared_.y;
            const int score = 4 * h - 3 * o - (clear ? 1 : 0) + (ours ? 5 : 0);
            if (score > best) {
                best = score;
                if (clear) {
                    s.counter_.kind_ = Intent::Kind::salvage;
                    s.counter_.x_ = clear->position().x;
                    s.counter_.y_ = clear->position().y;
                    site = {(u8)x, (u8)y};
                } else {
                    s.counter_.kind_ = Intent::Kind::build;
                    s.counter_.metaclass_ = metaclass_index("radiator");
                    s.counter_.x_ = x;
                    s.counter_.y_ = y;
                }
            }
        }
    }
    if (s.counter_.kind_ == Intent::Kind::salvage) {
        s.cleared_ = site;
    }
}



static bool worth_trying(PlannerState& s, Context& c, RoomMeta& mt, int t)
{
    auto check = [&] {
        return worth_building(c, mt) and
               (not s.power_needed_ or restores_power(c, mt));
    };
    if (t >= 128) {
        return check();
    }
    const u32 bit = 1u << (t % 32);
    if (not(s.type_known_[t / 32] & bit)) {
        s.type_known_[t / 32] |= bit;
        if (check()) {
            s.type_ok_[t / 32] |= bit;
        } else {
            s.type_ok_[t / 32] &= ~bit;
        }
    }
    return s.type_ok_[t / 32] & bit;
}



bool planner_step(PlannerState& s,
                  Island& self,
                  Island& enemy,
                  Coins available,
                  int work)
{
    auto [metatable, metatable_count] = room_metatable();

    // Rebuilds, then every room type at every site, then salvages if we
    // need the coins.
    const u32 rebuilds_end = blueprint_slots;
    const u32 upgrades_end = rebuilds_end + DefenseModel::capacity * 4;
    const u32 builds_end = upgrades_end + metatable_count * 256;
    const u32 salvages_end = builds_end + salvage_slots;

    if (not s.memory_) {
        s.memory_.emplace(allocate_memory());
        s.stage_ = 0;
    }

    auto c = context(*s.memory_, self, enemy, available);

    while (not prepare(s, c, s.stage_)) {
        work -= prepare_work;
        if (work <= 0) {
            return false;
        }
    }

    bool scored = false;

    auto spend = [&](int w) {
        if (w < 0) {
            --s.cursor_;
            work = 0;
            return;
        }
        work -= w;
        scored = true;
    };

NEXT:
    if (s.scoring_.phase_) {
        const bool finished = continue_scoring(s, c);
        work -= phase_work;
        scored = true;
        if (not finished) {
            if (work <= 0) {
                return false;
            }
            goto NEXT;
        }
    }

    if (s.cursor_ == 0 and not s.scoring_.phase_) {
        for (int r = 0; r < c.mine_.count_; ++r) {
            if (auto room = salvageable(c, r)) {
                s.max_refund_ = std::max(s.max_refund_, salvage_value(*room));
            }
        }
    }

    auto fresh = [&] { return not scored or work >= duel_work; };

    const int terrain = c.self_.terrain().size();
    int sized = -1;
    Vec2<u8> sz;

    while (s.cursor_ < salvages_end and work > 0 and not s.scoring_.phase_) {
        const u32 i = s.cursor_++;

        if (i >= builds_end) {
            const int r = i - builds_end;
            if (r >= c.mine_.count_ or
                s.best_fundable_.intent_.kind_ == Intent::Kind::none or
                s.best_fundable_.coins_ <= c.available_) {
                s.cursor_ = salvages_end;
                continue;
            }
            spend(consider_salvage(s, c, r, fresh()));
        } else if (i < rebuilds_end) {
            const int b = i;
            if (b >= s.blueprint_count_) {
                s.cursor_ = rebuilds_end;
                continue;
            }
            auto& e = s.blueprint_[b];
            auto& mt = *load_metaclass(e.metaclass_);
            work -= site_work;
            if ((not s.power_needed_ or restores_power(c, mt)) and
                has_prerequisites(c, mt) and
                site_ok(c, mt, e.x_, e.y_, false)) {
                spend(consider_build(
                    s, c, mt, e.metaclass_, e.x_, e.y_, fresh()));
            }
        } else if (i < upgrades_end) {
            const int r = (i - rebuilds_end) / 4;
            if (r >= c.mine_.count_ or s.power_needed_ or
                not s.splash_count_) {
                s.cursor_ = upgrades_end;
                continue;
            }
            Room* room;
            auto to = upgrade_option(c, r, (i - rebuilds_end) % 4, room);
            if (not to) {
                s.cursor_ = rebuilds_end + (r + 1) * 4;
                continue;
            }
            work -= site_work;
            spend(consider_upgrade(s, c, r, *to, *room, fresh()));
        } else {
            const int j = i - upgrades_end;
            const int t = j / 256;
            auto& mt = metatable[t];
            if (not worth_trying(s, c, mt, t)) {
                s.cursor_ = upgrades_end + (t + 1) * 256;
                continue;
            }
            const int x = (j % 256) / 16;
            const int y = j % 16;
            // Skip sites that can't fit, without charging for them.
            if (t not_eq sized) {
                sized = t;
                sz = mt->constructed_size();
            }
            const auto type_start = upgrades_end + t * 256;
            if (x + sz.x > terrain) {
                s.cursor_ = type_start + 256;
                continue;
            }
            if (y < construction_zone_min_y) {
                s.cursor_ = type_start + x * 16 + construction_zone_min_y;
                continue;
            }
            if (y + sz.y > 15) {
                s.cursor_ = type_start + (x + 1) * 16;
                continue;
            }
            work -= site_work;
            if (c.supported_[x][y + sz.y - 1] and site_ok(c, mt, x, y, true)) {
                spend(consider_build(s, c, mt, t, x, y, fresh()));
            }
        }
    }

    if (s.scoring_.phase_) {
        if (work <= 0) {
            return false;
        }
        goto NEXT;
    }
    if (s.cursor_ < salvages_end) {
        return false;
    }
    counter_boarding(s, c);
    if (s.behind_) {
        s.behind_ = c.my_ttk_ > c.their_ttk_;
    } else {
        s.behind_ = s64(c.my_ttk_) * 4 > s64(c.their_ttk_) * 5;
    }
    s.memory_.reset();
    return true;
}



Intent planner_decide(const PlannerState& s, Coins available)
{
    if (s.counter_.kind_ not_eq Intent::Kind::none) {
        return s.counter_;
    }

    const auto& a = s.best_affordable_;
    const auto& b = s.best_fundable_;
    const auto& sv = s.best_salvage_;

    const bool have_a = a.intent_.kind_ not_eq Intent::Kind::none;
    const bool have_b = b.intent_.kind_ not_eq Intent::Kind::none;
    const bool have_sv = sv.intent_.kind_ not_eq Intent::Kind::none;

    // Sell something if it pays for a much better build.
    if (have_b and b.coins_ > available and
        (not have_a or
         2 * s64(b.gain_) * a.coins_ > 3 * s64(a.gain_) * b.coins_) and
        have_sv and available + sv.coins_ >= b.coins_ and
        s64(one + b.gain_) * (one + sv.gain_) >
            s64(have_a ? one + a.gain_ : one) * (one + min_gain)) {
        return sv.intent_;
    }

    if (have_a) {
        return a.intent_;
    }

    return {};
}



// Too much if the upgrade no longer applies.
static Coins upgrade_cost(const Intent& intent, Island& self)
{
    static constexpr Coins too_much = 1000000;
    auto room = self.get_room({intent.x_, intent.y_});
    if (not room or room->position().x not_eq intent.x_ or
        room->position().y not_eq intent.y_) {
        return too_much;
    }
    auto list = room->upgrade_mt_list();
    bool listed = false;
    for (int i = 0; list and i < (int)list->size(); ++i) {
        listed |= (*list)[i] == intent.metaclass_;
    }
    if (not listed) {
        return too_much;
    }
    auto& to = *load_metaclass(intent.metaclass_);
    const auto added = to->consumes_power() - room->power_usage();
    if (added > 0 and self.power_supply() - self.power_drain() < added) {
        return too_much;
    }
    return get_room_cost(&self, to) - get_room_cost(&self, *room->metaclass());
}



bool planner_check_step(PlannerState& s,
                        const Intent& intent,
                        Island& self,
                        Island& enemy,
                        Coins available,
                        bool& valid)
{
    switch (intent.kind_) {
    case Intent::Kind::none:
        valid = false;
        return true;

    case Intent::Kind::build: {
        if (not s.memory_) {
            s.memory_.emplace(allocate_memory());
            s.stage_ = occupancy_stage;
        }
        auto c = context(*s.memory_, self, enemy, available);
        if (not prepare(s, c, s.stage_)) {
            return false;
        }

        auto& mt = *load_metaclass(intent.metaclass_);
        valid = get_room_cost(&self, mt) <= available and
                has_prerequisites(c, mt) and
                site_ok(c, mt, intent.x_, intent.y_, false);
        s.memory_.reset();
        return true;
    }

    case Intent::Kind::salvage: {
        auto room = self.get_room({intent.x_, intent.y_});
        valid = room and length(room->characters()) == 0;
        return true;
    }

    case Intent::Kind::upgrade:
        valid = upgrade_cost(intent, self) <= available;
        return true;
    }

    valid = false;
    return true;
}



Coins planner_execute(const Intent& intent, Island& self, bool defer_repaint)
{
    const RoomCoord pos{intent.x_, intent.y_};
    const bool player = is_player_island(&self);

    switch (intent.kind_) {
    case Intent::Kind::none:
        return 0;

    case Intent::Kind::build: {
        auto mt = load_metaclass(intent.metaclass_);
        const auto sz = (*mt)->constructed_size();
        for (int x = pos.x; x < pos.x + sz.x; ++x) {
            for (int y = pos.y; y < pos.y + sz.y; ++y) {
                if (self.get_room({(u8)x, (u8)y})) {
                    return 0;
                }
            }
        }

        const auto cost = get_room_cost(&self, *mt);
        auto conf = Island::InsertRoomConf::create();
        conf.do_repaint_ = not defer_repaint;
        (*mt)->create(&self, pos, conf);

        if (auto room = self.get_room(pos)) {
            room->init_ai_awareness();
            make_construction_effect(room->visual_center());
        }

        if (not PLATFORM.speaker().is_sound_playing("build0")) {
            PLATFORM.speaker().play_sound("build0", 4);
        }

        if (player) {
            time_stream::event::PlayerRoomCreated p;
            p.x_ = pos.x;
            p.y_ = pos.y;
            APP.push_time_stream(p);
        } else {
            time_stream::event::OpponentRoomCreated p;
            p.x_ = pos.x;
            p.y_ = pos.y;
            APP.push_time_stream(p);
        }

        return -cost;
    }

    case Intent::Kind::salvage: {
        auto room = self.get_room(pos);
        if (room == nullptr or length(room->characters()) not_eq 0) {
            return 0;
        }

        const Coins refund = salvage_value(*room);

        auto setup = [&](time_stream::event::RoomSalvaged& e) {
            e.x_ = room->position().x;
            e.y_ = room->position().y;
            e.type_ = room->metaclass_index();
            e.group_ = (u8)room->group();
            e.health_.set(room->health());
        };

        if (player) {
            time_stream::event::PlayerRoomSalvaged e;
            setup(e);
            APP.push_time_stream(e);
        } else {
            time_stream::event::OpponentRoomSalvaged e;
            setup(e);
            APP.push_time_stream(e);
        }

        room->on_salvage();
        self.destroy_room(pos);

        PLATFORM.speaker().play_sound("coin", 2);

        return refund;
    }

    case Intent::Kind::upgrade: {
        const auto cost = upgrade_cost(intent, self);
        auto room = self.get_room(pos);
        if (not room or cost >= 1000000) {
            return 0;
        }
        room->__unsafe__transmute(intent.metaclass_);
        self.rooms().reindex(true);
        self.recalculate_power_usage();
        if (auto r = self.get_room(pos)) {
            r->init_ai_awareness();
            make_construction_effect(r->visual_center());
        }
        PLATFORM.speaker().play_sound("build0", 4);
        return -cost;
    }
    }

    return 0;
}



} // namespace skyland
