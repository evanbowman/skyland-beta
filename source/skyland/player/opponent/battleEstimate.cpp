////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "battleEstimate.hpp"
#include "allocator.hpp"
#include "ext_workram_data.hpp"
#include "skyland/island.hpp"
#include "skyland/sharedVariable.hpp"
#include "skyland/skyland.hpp"


#ifdef __GBA__
// Thumb has no 32x32->64 multiply, so each 64 bit multiply in thumb code is a
// library call. The duel is full of them and runs a third faster as ARM code,
// even from ROM. kill_time is mostly table walks and got slower as ARM.
#define ARM_CODE __attribute__((target("arm")))
#else
#define ARM_CODE
#endif



namespace skyland
{



namespace
{
struct WeaponStats
{
    const char* room_;
    const char* damage_var_;
    const char* reload_var_;
    SharedVariable* damage_;
    SharedVariable* reload_;
};
} // namespace



static WeaponStats weapon_tab[] = {
    {"cannon", "cannonball_damage", "cannon_reload_ms", nullptr, nullptr},
    {"sylph-cannon",
     "cannonball_damage",
     "sylph_cannon_reload_ms",
     nullptr,
     nullptr},
    {"arc-gun", "arcbolt_damage", "arc_gun_reload_ms", nullptr, nullptr},
    {"ballista", "ballista_damage", "ballista_reload_ms", nullptr, nullptr},
    {"beam-gun", "beam_damage", "beam_reload_ms", nullptr, nullptr},
    {"decimator",
     "decimator_burst_damage",
     "decimator_reload_ms",
     nullptr,
     nullptr},
    {"fire-charge", "firebolt_damage", "fire_charge_reload_ms", nullptr, nullptr},
    {"flak-gun", "flak_r1_damage", "flak_gun_reload_ms", nullptr, nullptr},
    {"incinerator",
     "incinerator_impact_damage",
     "incinerator_reload_ms",
     nullptr,
     nullptr},
    {"nemesis", "nemesis_blast_damage", "nemesis_reload_ms", nullptr, nullptr},
    {"missile-silo",
     "missile_damage",
     "missile_silo_reload_ms",
     nullptr,
     nullptr},
    {"rocket-bomb", "rocket_bomb_impact_damage", nullptr, nullptr, nullptr},
    {"ion-cannon",
     "ion_burst_damage",
     "ion_cannon_reload_ms",
     nullptr,
     nullptr},
};






static constexpr u8 roof_hull = 1;
static constexpr u8 roof_stacked = 2;



namespace
{
// What the estimate needs to know about a room type, looked up once so that
// the hot paths never compare names.
struct Traits
{
    s8 weapon_; // index into weapon_tab, or -1
    u8 roof_;
    u8 flags_;
};
} // namespace

static constexpr u8 trait_ion_cannon = 4;
static constexpr u8 trait_nemesis = 8;
static constexpr u8 trait_decimator = 32;
static constexpr u8 trait_known = 0x80;

static EXT_WORKRAM_DATA Traits trait_tab[128];



static Traits find_traits(RoomMeta& mt)
{
    const char* name = mt->name();
    Traits t{-1, 0, trait_known};
    for (int i = 0; i < (int)(sizeof weapon_tab / sizeof *weapon_tab); ++i) {
        if (str_eq(weapon_tab[i].room_, name)) {
            t.weapon_ = i;
            break;
        }
    }
    // Missiles do 90% damage to hull and a quarter to stacked hull.
    if (str_eq(name, "stacked-hull")) {
        t.roof_ = roof_stacked;
    } else if (str_eq(name, "hull")) {
        t.roof_ = roof_hull;
    }
    if (str_eq(name, "ion-cannon")) {
        t.flags_ |= trait_ion_cannon;
    }
    if (str_eq(name, "nemesis")) {
        t.flags_ |= trait_nemesis;
    }
    if (str_eq(name, "decimator")) {
        t.flags_ |= trait_decimator;
    }
    if (str_eq(name, "arc-gun")) {
        t.flags_ |= room_trait_arc;
    }


    if (str_eq(name, "solar-cell")) {
        t.flags_ |= room_trait_solar;
    }
    if (str_eq(name, "workshop") or str_eq(name, "manufactory")) {
        t.flags_ |= room_trait_tech;
    }
    return t;
}



static Traits traits(RoomMeta& mt)
{
    const auto i = &mt - room_metatable().first;
    if (i < 0 or i >= (int)(sizeof trait_tab / sizeof *trait_tab)) {
        return find_traits(mt);
    }
    auto& t = trait_tab[i];
    if (not(t.flags_ & trait_known)) {
        t = find_traits(mt);
    }
    return t;
}



u8 room_traits(RoomMeta& mt)
{
    return traits(mt).flags_ &
           (room_trait_solar | room_trait_tech | room_trait_arc);
}



static WeaponStats* weapon_stats(RoomMeta& mt)
{
    const auto w = traits(mt).weapon_;
    if (w < 0) {
        return nullptr;
    }
    auto& e = weapon_tab[w];
    if (e.damage_var_ and not e.damage_) {
        e.damage_ = SharedVariable::load(e.damage_var_);
    }
    if (e.reload_var_ and not e.reload_) {
        e.reload_ = SharedVariable::load(e.reload_var_);
    }
    return &e;
}



static Health shot_damage(RoomMeta& mt)
{
    if (auto s = weapon_stats(mt)) {
        return s->damage_ ? s->damage_->get() : 0;
    }

    static SharedVariable* fallback;
    if (fallback == nullptr) {
        fallback = SharedVariable::load("cannonball_damage");
    }
    return fallback ? fallback->get() : 0;
}



static bool is_ion_cannon(RoomMeta& mt)
{
    return traits(mt).flags_ & trait_ion_cannon;
}



Lane weapon_lane(RoomMeta& mt)
{
    if (is_ion_cannon(mt)) {
        return Lane::ion;
    }
    return mt->weapon_orientation() == Room::WeaponOrientation::vertical
               ? Lane::vertical
               : Lane::horizontal;
}



static constexpr u8 ion_sensitive = 1;
static constexpr u8 ion_cancels = 2;
static constexpr u8 ion_reactive = 3; // takes a third more from ion bursts



static u8 roof_kind(RoomMeta& mt)
{
    return traits(mt).roof_;
}



static u8 ion_kind(RoomMeta& mt)
{
    const auto props = mt->properties();
    if (props & RoomProperties::cancels_ion_damage) {
        return ion_cancels;
    }
    if (props & RoomProperties::accepts_ion_damage) {
        return props & RoomProperties::reactive ? ion_reactive : ion_sensitive;
    }
    return 0;
}



static bool takes_ion(u8 kind)
{
    return kind == ion_sensitive or kind == ion_reactive;
}



// Health as ion fire sees it.
static int ion_hp(const DefenseModel& m, int r)
{
    return m.ion_[r] == ion_reactive ? m.hp_[r] * 3 / 4 : m.hp_[r];
}



s32 reload_ms(RoomMeta& mt)
{
    auto s = weapon_stats(mt);
    if (s == nullptr or s->reload_ == nullptr) {
        return 0;
    }
    return s->reload_->get();
}



s32 rated_dps(RoomMeta& mt)
{
    if (mt->category() not_eq Room::Category::weapon or
        // Useless without crew to fly it, which the AI won't arrange.
        traits(mt).flags_ & trait_decimator) {
        return 0;
    }
    auto s = weapon_stats(mt);
    if (s == nullptr or s->damage_ == nullptr or s->reload_ == nullptr or
        s->reload_->get() <= 0) {
        return 0;
    }
    auto dmg = s64(s->damage_->get());
    if (traits(mt).flags_ & trait_nemesis) {
        // It hits harder as it takes damage: half its life at full strength,
        // then a quarter each at double and quadruple.
        dmg *= 2;
    }
    return dmg * 1000000 / s->reload_->get();
}



// Zero for a room that isn't a working weapon.
static s32 room_dps(Room& room, Lane& lane)
{
    auto mt = room.metaclass();
    if ((*mt)->category() not_eq Room::Category::weapon or
        room.is_powered_down()) {
        return 0;
    }

    if (traits(*mt).flags_ & trait_decimator) {
        // Seven bursts, 200ms apart, then the full reload. It only charges
        // with one of its own crew aboard.
        bool pilot = false;
        for (auto& chr : room.characters()) {
            if (chr->owner() == &room.parent()->owner()) {
                pilot = true;
            }
        }
        const auto reload = reload_ms(*mt);
        if (not pilot or reload <= 0) {
            return 0;
        }
        lane = Lane::horizontal;
        return s64(shot_damage(*mt)) * 7 * 1000000 / (reload + 6 * 200);
    }

    auto reload = room.reload_interval();
    if (reload <= 1) {
        // Room's default, for rooms that don't track a reload of their own.
        reload = Time(reload_ms(*mt)) * 1000;
    }
    if (reload <= 0) {
        return 0;
    }

    if ((*mt)->weapon_orientation() == Room::WeaponOrientation::none) {
        return 0;
    }
    lane = weapon_lane(*mt);

    auto dmg = s64(shot_damage(*mt));
    if (traits(*mt).flags_ & trait_nemesis) {
        if (room.health() < room.max_health() / 4) {
            dmg *= 4;
        } else if (room.health() < room.max_health() / 2) {
            dmg *= 2;
        }
    }

    return dmg * 1000 * seconds(1) / reload;
}



static void model_fill(DefenseModel& m, int i, const RoomCoord& pos, u8 w, u8 h)
{
    for (int x = pos.x; x < pos.x + w and x < 16; ++x) {
        for (int y = pos.y; y < pos.y + h and y < 16; ++y) {
            m.grid_[x][y] = i + 1;
        }
    }
}



void model_island(Island& island, DefenseModel& m)
{
    memset(&m, 0, sizeof m);

    for (auto& room : island.rooms()) {
        if (m.count_ == DefenseModel::capacity) {
            break;
        }
        const int i = m.count_++;
        const auto pos = room->position();
        const auto sz = room->size();
        m.hp_[i] = room->health();
        m.x_[i] = pos.x;
        m.y_[i] = pos.y;
        m.w_[i] = sz.x;
        m.h_[i] = sz.y;
        m.power_[i] = (*room->metaclass())->category() == Room::Category::power;
        m.alive_[i] = true;
        m.ion_[i] = ion_kind(*room->metaclass());
        m.roof_[i] = roof_kind(*room->metaclass());
        model_fill(m, i, pos, sz.x, sz.y);
    }

    m.from_right_ = &island == &player_island();
}



bool model_push(DefenseModel& m, RoomMeta& mt, const RoomCoord& pos)
{
    if (m.count_ == DefenseModel::capacity) {
        return false;
    }
    const auto sz = mt->constructed_size();
    // The model is built a few frames before the planner's occupancy grid, so
    // a site can be free on the island but still filled here.
    for (int x = pos.x; x < pos.x + sz.x and x < 16; ++x) {
        for (int y = pos.y; y < pos.y + sz.y and y < 16; ++y) {
            if (m.grid_[x][y]) {
                return false;
            }
        }
    }
    const int i = m.count_++;
    m.hp_[i] = mt->full_health();
    m.x_[i] = pos.x;
    m.y_[i] = pos.y;
    m.w_[i] = sz.x;
    m.h_[i] = sz.y;
    m.power_[i] = mt->category() == Room::Category::power;
    m.alive_[i] = true;
    m.ion_[i] = ion_kind(mt);
    m.roof_[i] = roof_kind(mt);
    model_fill(m, i, pos, sz.x, sz.y);
    return true;
}



void model_retype(DefenseModel& m, int r, RoomMeta& mt)
{
    m.hp_[r] = mt->full_health();
    m.ion_[r] = ion_kind(mt);
    m.roof_[r] = roof_kind(mt);
}



void model_pop(DefenseModel& m)
{
    const int i = --m.count_;
    for (int x = m.x_[i]; x < m.x_[i] + m.w_[i] and x < 16; ++x) {
        for (int y = m.y_[i]; y < m.y_[i] + m.h_[i] and y < 16; ++y) {
            m.grid_[x][y] = 0;
        }
    }
}



// Bitmasks of rows and columns where something has been destroyed.
struct Dirty
{
    u16 rows_ = 0;
    u16 cols_ = 0;
};


static void kill(const DefenseModel& m, bool* alive, int r, Dirty* dirty)
{
    alive[r] = false;
    if (dirty) {
        dirty->rows_ |= ((1 << m.h_[r]) - 1) << m.y_[r];
        dirty->cols_ |= ((1 << m.w_[r]) - 1) << m.x_[r];
    }
}


// Total health from the edge of the island up to and including room t. ion gets
// the share of that an ion cannon could hit (it stops at a fizzler).
static int row_cost(const DefenseModel& m,
                    bool* alive,
                    int t,
                    int y,
                    bool mark,
                    s32* ion = nullptr,
                    bool* ion_kills = nullptr,
                    Dirty* dirty = nullptr)
{
    int cost = 0;
    int ion_cost = 0;
    bool fizzled = false;
    int last = -1;
    for (int i = 0; i < 16; ++i) {
        const int x = m.from_right_ ? 15 - i : i;
        const int r = m.grid_[x][y] - 1;
        if (r < 0 or r == last or not alive[r]) {
            continue;
        }
        if (r == t) {
            break;
        }
        cost += m.hp_[r];
        if (m.ion_[r] == ion_cancels) {
            fizzled = true;
        } else if (takes_ion(m.ion_[r]) and not fizzled) {
            ion_cost += ion_hp(m, r);
        }
        last = r;
        if (mark) {
            kill(m, alive, r, dirty);
        }
    }
    const bool kills = takes_ion(m.ion_[t]) and not fizzled;
    if (ion) {
        *ion = ion_cost + (kills ? ion_hp(m, t) : 0);
    }
    if (ion_kills) {
        *ion_kills = kills;
    }
    return cost + m.hp_[t];
}



static void mark_ion_row(const DefenseModel& m,
                         bool* alive,
                         int t,
                         int y,
                         Dirty* dirty)
{
    for (int i = 0; i < 16; ++i) {
        const int x = m.from_right_ ? 15 - i : i;
        const int r = m.grid_[x][y] - 1;
        if (r < 0 or not alive[r]) {
            continue;
        }
        if (r == t or m.ion_[r] == ion_cancels) {
            break;
        }
        if (takes_ion(m.ion_[r])) {
            kill(m, alive, r, dirty);
        }
    }
}



static int roof_hp(const DefenseModel& m, int r)
{
    switch (m.roof_[r]) {
    case roof_stacked:
        return m.hp_[r] * 4;
    case roof_hull:
        // hp * 10 / 9 for any hp >= 0, without a divide (thumb has none).
        if (m.hp_[r] >= 0) {
            return (u32(m.hp_[r]) * 36409) >> 15;
        }
        return m.hp_[r] * 10 / 9;
    }
    return m.hp_[r];
}


static int column_cost(const DefenseModel& m,
                       bool* alive,
                       int t,
                       int x,
                       bool mark,
                       Dirty* dirty = nullptr)
{
    int cost = 0;
    int last = -1;
    for (int y = 0; y < 16; ++y) {
        const int r = m.grid_[x][y] - 1;
        if (r < 0 or r == last or not alive[r]) {
            continue;
        }
        if (r == t) {
            break;
        }
        cost += roof_hp(m, r);
        last = r;
        if (mark) {
            kill(m, alive, r, dirty);
        }
    }
    return cost + roof_hp(m, t);
}



// Percent of fire aimed at the other side's weapons. 0 means weapons never die.
static SharedVariable ai_attrition("ai_attrition", 50);

static constexpr s32 forever = 1000000000;



static void measure_paths(Arsenal::Weapon& w, const DefenseModel& own)
{
    const int t = w.room_;
    bool alive[DefenseModel::capacity];
    memcpy(alive, own.alive_, sizeof alive);

    w.row_cost_ = 0;
    w.row_ion_ = 0;
    w.ion_kills_ = false;
    for (int y = own.y_[t]; y < own.y_[t] + own.h_[t] and y < 16; ++y) {
        s32 ion;
        bool kills;
        const s32 c = row_cost(own, alive, t, y, false, &ion, &kills);
        if (w.row_cost_ == 0 or c < w.row_cost_) {
            w.row_cost_ = c;
            w.row_ion_ = std::min(ion, s32(0xffff));
            w.ion_kills_ = kills;
        }
    }
    w.col_cost_ = 0;
    for (int x = own.x_[t]; x < own.x_[t] + own.w_[t] and x < 16; ++x) {
        const s32 c = column_cost(own, alive, t, x, false);
        if (w.col_cost_ == 0 or c < w.col_cost_) {
            w.col_cost_ = c;
        }
    }
}



void arsenal(Island& island, const DefenseModel& own, Arsenal& out)
{
    out.count_ = 0;
    int i = 0;
    for (auto& room : island.rooms()) {
        if (i == own.count_ or out.count_ == Arsenal::capacity) {
            break;
        }
        Lane lane = Lane::horizontal;
        if (auto dps = room_dps(*room, lane); dps > 0) {
            arsenal_push(out, own, i, dps, lane);
        }
        ++i;
    }
}



void arsenal_push(Arsenal& a,
                  const DefenseModel& own,
                  int room,
                  s32 dps,
                  Lane lane)
{
    if (a.count_ == Arsenal::capacity) {
        return;
    }
    auto& w = a.weapons_[a.count_++];
    w.dps_ = dps;
    w.survives_ = forever;
    w.room_ = room;
    w.lane_ = (u8)lane;
    measure_paths(w, own);
}



bool arsenal_update_paths(Arsenal& a, const DefenseModel& own, int room)
{
    bool changed = false;
    const int x0 = own.x_[room];
    const int x1 = x0 + own.w_[room];
    const int y0 = own.y_[room];
    const int y1 = y0 + own.h_[room];

    for (int i = 0; i < a.count_; ++i) {
        auto& w = a.weapons_[i];
        const int t = w.room_;
        const bool rows = own.y_[t] < y1 and y0 < own.y_[t] + own.h_[t];
        const bool cols = own.x_[t] < x1 and x0 < own.x_[t] + own.w_[t];
        if (rows or cols) {
            const auto row_c = w.row_cost_;
            const auto row_i = w.row_ion_;
            const auto row_k = w.ion_kills_;
            const auto col_c = w.col_cost_;
            measure_paths(w, own);
            changed |= row_c not_eq w.row_cost_ or col_c not_eq w.col_cost_ or
                       row_i not_eq w.row_ion_ or row_k not_eq w.ion_kills_;
        }
    }
    return changed;
}



static s32& lane_dps(Firepower& fp, Lane lane)
{
    switch (lane) {
    case Lane::vertical:
        return fp.vertical_;
    case Lane::ion:
        return fp.ion_;
    case Lane::horizontal:
        break;
    }
    return fp.horizontal_;
}



static Firepower total_firepower(const Arsenal& a)
{
    Firepower fp;
    for (int i = 0; i < a.count_; ++i) {
        auto& w = a.weapons_[i];
        lane_dps(fp, (Lane)w.lane_) += w.dps_;
    }
    return fp;
}



// Digging along a row and a column at the same time, with rates H and V against
// health r and c, gets H / r + V / c of the way there per second. These two
// keep that as an integer ratio, dig_speed per ms out of dig_work.
static s64 dig_work(s32 row_c, s32 col_c)
{
    return s64(1000000) * row_c * col_c;
}


// (hi:lo) / v, for hi < v. Hacker's Delight's divlu.
static u32 div_64_32(u32 hi, u32 lo, u32 v)
{
    static constexpr u32 b = 1 << 16;
    const int s = __builtin_clz(v);
    v <<= s;
    const u32 vn1 = v >> 16;
    const u32 vn0 = v & 0xffff;
    const u32 un32 = (hi << s) | (s ? lo >> (32 - s) : 0);
    const u32 un10 = lo << s;
    const u32 un1 = un10 >> 16;
    const u32 un0 = un10 & 0xffff;

    u32 q1 = un32 / vn1;
    u32 rhat = un32 - q1 * vn1;
    while (q1 >= b or q1 * vn0 > b * rhat + un1) {
        --q1;
        rhat += vn1;
        if (rhat >= b) {
            break;
        }
    }

    const u32 un21 = un32 * b + un1 - q1 * v;
    u32 q0 = un21 / vn1;
    rhat = un21 - q0 * vn1;
    while (q0 >= b or q0 * vn0 > b * rhat + un0) {
        --q0;
        rhat += vn1;
        if (rhat >= b) {
            break;
        }
    }
    return q1 * b + q0;
}


// libgcc's 64 bit divide takes around a thousand cycles on the GBA, but ours
// nearly always fit in 32 bits, or at least divide by something that does.
static s64 divide(s64 n, s64 d)
{
    if (n < 0 or d <= 0) {
        return n / d;
    }
    if (u64(n) >> 32 == 0) {
        return u64(d) >> 32 ? 0 : u32(n) / u32(d);
    }
    if (u64(d) >> 32 == 0 and u32(u64(n) >> 32) < u32(d)) {
        return div_64_32(u64(n) >> 32, u32(n), u32(d));
    }
    return n / d;
}


// Horizontal plus ion fire against a row, converted to the equivalent plain
// horizontal dps. Ion only helps until it runs out of things it can hit, unless
// it can kill the target itself.
static s64 row_dps(const Firepower& fp, s32 row_c, s32 ion_c, bool ion_kills)
{
    const s64 h = fp.horizontal_;
    const s64 i = fp.ion_;
    if (i <= 0 or ion_c <= 0) {
        return h;
    }
    if (ion_kills) {
        return std::max(divide(s64(row_c) * i, ion_c), h + i);
    }
    if (i * row_c <= s64(ion_c) * (h + i)) {
        return h + i;
    }
    return divide(h * row_c, row_c - ion_c);
}


static s64
dig_speed(const Firepower& fp, s32 row_c, s32 ion_c, bool ion_kills, s32 col_c)
{
    return row_dps(fp, row_c, ion_c, ion_kills) * col_c +
           s64(fp.vertical_) * row_c;
}


static s64 ceil_div(s64 n, s64 d)
{
    return divide(n + d - 1, d);
}


// No hardware divide on the GBA, and s64 division in particular is really slow,
// so avoid it in loops where we can.
static bool covers(s64 speed, s64 dt, s64 work)
{
    if (speed < (s64(1) << 32) and dt >= 0 and dt < (s64(1) << 31)) {
        return speed * dt >= work;
    }
    return dt >= ceil_div(work, speed);
}


static s64 weapon_dig_work(const Arsenal::Weapon& w)
{
    return dig_work(w.row_cost_, w.col_cost_) * 100;
}


static s64 weapon_dig_speed(const Arsenal::Weapon& w, const Firepower& enemy)
{
    return dig_speed(enemy, w.row_cost_, w.row_ion_, w.ion_kills_, w.col_cost_) *
           ai_attrition.get();
}



static int loss_order(const Arsenal& a, const Arsenal::Weapon** order)
{
    int n = 0;
    for (int i = 0; i < a.count_; ++i) {
        const auto* w = &a.weapons_[i];
        int j = n++;
        for (; j > 0 and order[j - 1]->survives_ > w->survives_; --j) {
            order[j] = order[j - 1];
        }
        order[j] = w;
    }
    return n;
}



static void lose(Firepower& fp, const Arsenal::Weapon& w)
{
    lane_dps(fp, (Lane)w.lane_) -= w.dps_;
}



ARM_CODE static void survive_dwindling_fire(const Arsenal& mine,
                                   const Arsenal& enemy,
                                   s32* out)
{
    const Arsenal::Weapon* order[Arsenal::capacity];
    const int n = loss_order(enemy, order);
    const auto all = total_firepower(enemy);

    for (int i = 0; i < mine.count_; ++i) {
        auto& w = mine.weapons_[i];
        auto fp = all;
        s64 now = 0;
        s64 remaining = weapon_dig_work(w);
        out[i] = forever;
        for (int k = 0;; ++k) {
            const s64 speed = weapon_dig_speed(w, fp);
            if (speed <= 0) {
                break;
            }
            const s64 until = k < n ? order[k]->survives_ : forever;
            if (until >= forever or covers(speed, until - now, remaining)) {
                out[i] = std::min(now + ceil_div(remaining, speed),
                                  s64(forever));
                break;
            }
            remaining -= speed * (until - now);
            now = until;
            lose(fp, *order[k]);
        }
    }
}



ARM_CODE void arsenal_duel(Arsenal& a, Arsenal& b)
{
    // Two passes. The first one pretends nobody loses weapons.
    const auto fa = total_firepower(a);
    const auto fb = total_firepower(b);
    auto first_guess = [](Arsenal& mine, const Firepower& enemy) {
        for (int i = 0; i < mine.count_; ++i) {
            auto& w = mine.weapons_[i];
            const auto speed = weapon_dig_speed(w, enemy);
            w.survives_ =
                speed > 0
                    ? std::min(ceil_div(weapon_dig_work(w), speed),
                               s64(forever))
                    : forever;
        }
    };
    first_guess(a, fb);
    first_guess(b, fa);

    s32 sa[Arsenal::capacity];
    s32 sb[Arsenal::capacity];
    survive_dwindling_fire(a, b, sa);
    survive_dwindling_fire(b, a, sb);
    for (int i = 0; i < a.count_; ++i) {
        a.weapons_[i].survives_ = sa[i];
    }
    for (int i = 0; i < b.count_; ++i) {
        b.weapons_[i].survives_ = sb[i];
    }
}



s32 time_to_reach(const Arsenal::Weapon& w, const Arsenal& enemy)
{
    const s64 speed = dig_speed(total_firepower(enemy),
                                w.row_cost_,
                                w.row_ion_,
                                w.ion_kills_,
                                w.col_cost_) *
                      100;
    if (speed <= 0) {
        return forever;
    }
    return std::min(ceil_div(weapon_dig_work(w), speed), s64(forever));
}



s32 time_to_reach(const DefenseModel& own, int room, const Arsenal& enemy)
{
    Arsenal::Weapon w{};
    w.room_ = room;
    measure_paths(w, own);
    return time_to_reach(w, enemy);
}



static Optional<s32>
kill_time(const Arsenal& a, const DefenseModel& m, KillSeed& seed);



Optional<s32> time_to_kill(const Arsenal& a, const DefenseModel& m)
{
    KillSeed seed;
    seed.count_ = 0;
    for (int t = 0; t < m.count_ and seed.count_ < KillSeed::targets; ++t) {
        if (m.power_[t] and m.alive_[t]) {
            auto& e = seed.targets_[seed.count_++];
            e.room_ = t;
            e.stale_rows_ = 0xff;
            e.stale_cols_ = 0xff;
        }
    }
    return kill_time(a, m, seed);
}



void kill_seed(const DefenseModel& m, KillSeed& out)
{
    bool alive[DefenseModel::capacity];
    memcpy(alive, m.alive_, sizeof alive);
    out.count_ = 0;
    for (int t = 0; t < m.count_ and out.count_ < KillSeed::targets; ++t) {
        if (not m.power_[t] or not m.alive_[t]) {
            continue;
        }
        auto& e = out.targets_[out.count_++];
        e.room_ = t;
        e.stale_rows_ = 0xff;
        e.stale_cols_ = 0xff;
        for (int dy = 0; dy < KillSeed::lines and dy < m.h_[t] and
                         m.y_[t] + dy < 16;
             ++dy) {
            s32 ion;
            bool kills;
            e.row_c_[dy] =
                row_cost(m, alive, t, m.y_[t] + dy, false, &ion, &kills);
            e.row_i_[dy] = ion;
            e.row_k_[dy] = kills;
            e.stale_rows_ &= ~(1 << dy);
        }
        for (int dx = 0; dx < KillSeed::lines and dx < m.w_[t] and
                         m.x_[t] + dx < 16;
             ++dx) {
            e.col_c_[dx] = column_cost(m, alive, t, m.x_[t] + dx, false);
            e.stale_cols_ &= ~(1 << dx);
        }
    }
}



Optional<s32> time_to_kill(const Arsenal& a,
                           const DefenseModel& m,
                           const KillSeed& seed,
                           int changed)
{
    KillSeed s = seed;
    if (changed >= 0) {
        // Any path through the changed room's rows or columns.
        const int cy = m.y_[changed];
        const int ch = m.h_[changed];
        const int cx = m.x_[changed];
        const int cw = m.w_[changed];
        for (int i = 0; i < s.count_; ++i) {
            auto& e = s.targets_[i];
            for (int d = 0; d < KillSeed::lines; ++d) {
                const int y = m.y_[e.room_] + d;
                if (y >= cy and y < cy + ch) {
                    e.stale_rows_ |= 1 << d;
                }
                const int x = m.x_[e.room_] + d;
                if (x >= cx and x < cx + cw) {
                    e.stale_cols_ |= 1 << d;
                }
            }
        }
    }
    return kill_time(a, m, s);
}



static Optional<s32>
kill_time(const Arsenal& a, const DefenseModel& m, KillSeed& seed)
{
    const Arsenal::Weapon* order[Arsenal::capacity];
    const int n = loss_order(a, order);

    Firepower fp = total_firepower(a);
    if (fp.horizontal_ <= 0 and fp.vertical_ <= 0 and fp.ion_ <= 0) {
        return {};
    }

    bool alive[DefenseModel::capacity];
    memcpy(alive, m.alive_, sizeof alive);

    s64 now = 0;
    int next_loss = 0;

    int cores = 0;
    int cores_done = 0;
    for (int t = 0; t < m.count_; ++t) {
        cores += m.power_[t] and m.alive_[t];
    }

    // The attacker ran out of weapons before finishing. Call it a few times
    // slower than the pace so far, so that getting further still counts.
    auto out_of_weapons = [&](s64 remaining, s64 work) -> Optional<s32> {
        static constexpr s64 slowdown = 3;
        static constexpr s64 one = 1 << 16;
        const s64 core_done = (work - remaining) / std::max(work / one, s64(1));
        const s64 done = (cores_done * one + core_done) / cores;
        if (done <= 0) {
            return {};
        }
        return (s32)std::min(now + slowdown * now * (one - done) / done,
                             s64(forever));
    };

    // Rescanning paths was most of the cost on GBA, so cache them per row and
    // column and only redo the ones where something got destroyed.
    static constexpr int cached_lines = KillSeed::lines;
    auto* cache = seed.targets_;
    const int cached = seed.count_;
    auto slot_of = [&](int t) {
        for (int i = 0; i < cached; ++i) {
            if (cache[i].room_ == t) {
                return i;
            }
        }
        return -1;
    };
    Dirty dirty;

    // Take out power rooms one at a time, cheapest first.
    while (true) {
        int best = -1;
        s64 best_time = 0;
        int best_row = 0;
        int best_col = 0;
        bool remain = false;
        s32 best_row_c = 0;
        s32 best_row_i = 0;
        bool best_row_k = false;
        s32 best_col_c = 0;

        for (int t = 0; t < m.count_; ++t) {
            if (not m.power_[t] or not alive[t]) {
                continue;
            }
            remain = true;
            const int slot = slot_of(t);

            s32 row_c = 0;
            s32 row_i = 0;
            bool row_k = false;
            s64 row_d = 0;
            int row = -1;
            for (int y = m.y_[t]; y < m.y_[t] + m.h_[t] and y < 16; ++y) {
                s32 ion;
                bool kills;
                s32 c;
                const int dy = y - m.y_[t];
                if (slot >= 0 and dy < cached_lines) {
                    auto& e = cache[slot];
                    if (e.stale_rows_ & (1 << dy)) {
                        e.row_c_[dy] =
                            row_cost(m, alive, t, y, false, &ion, &kills);
                        e.row_i_[dy] = ion;
                        e.row_k_[dy] = kills;
                        e.stale_rows_ &= ~(1 << dy);
                    }
                    c = e.row_c_[dy];
                    ion = e.row_i_[dy];
                    kills = e.row_k_[dy];
                } else {
                    c = row_cost(m, alive, t, y, false, &ion, &kills);
                }
                // Without ion fire every row digs at the same rate.
                s64 d = 0;
                bool sooner;
                if (fp.ion_ > 0) {
                    d = row_dps(fp, c, ion, kills);
                    sooner = row == -1 or s64(c) * row_d < s64(row_c) * d;
                } else {
                    sooner = row == -1 or c < row_c;
                }
                if (sooner) {
                    row_d = d;
                    row_c = c;
                    row_i = ion;
                    row_k = kills;
                    row = y;
                }
            }

            s32 col_c = 0;
            int col = -1;
            for (int x = m.x_[t]; x < m.x_[t] + m.w_[t] and x < 16; ++x) {
                s32 c;
                const int dx = x - m.x_[t];
                if (slot >= 0 and dx < cached_lines) {
                    auto& e = cache[slot];
                    if (e.stale_cols_ & (1 << dx)) {
                        e.col_c_[dx] = column_cost(m, alive, t, x, false);
                        e.stale_cols_ &= ~(1 << dx);
                    }
                    c = e.col_c_[dx];
                } else {
                    c = column_cost(m, alive, t, x, false);
                }
                if (col == -1 or c < col_c) {
                    col_c = c;
                    col = x;
                }
            }

            const s64 speed = dig_speed(fp, row_c, row_i, row_k, col_c);
            if (speed <= 0) {
                continue;
            }
            const s64 time = ceil_div(dig_work(row_c, col_c), speed);

            if (best == -1 or time < best_time) {
                best = t;
                best_time = time;
                best_row = row;
                best_col = col;
                best_row_c = row_c;
                best_row_i = row_i;
                best_row_k = row_k;
                best_col_c = col_c;
            }
        }

        if (best == -1) {
            if (remain) {
                return out_of_weapons(1, 1);
            }
            break;
        }

        const bool horizontal = fp.horizontal_ > 0;
        const bool ion = fp.ion_ > 0;
        const bool vertical = fp.vertical_ > 0;

        const s64 work = dig_work(best_row_c, best_col_c);
        s64 remaining = work;
        while (true) {
            const s64 speed =
                dig_speed(fp, best_row_c, best_row_i, best_row_k, best_col_c);
            if (speed <= 0) {
                return out_of_weapons(remaining, work);
            }
            const s64 until =
                next_loss < n ? order[next_loss]->survives_ : forever;
            if (until >= forever or covers(speed, until - now, remaining)) {
                now += ceil_div(remaining, speed);
                break;
            }
            remaining -= speed * (until - now);
            now = until;
            lose(fp, *order[next_loss++]);
        }

        if (now >= forever) {
            return forever;
        }

        if (horizontal) {
            row_cost(m, alive, best, best_row, true, nullptr, nullptr, &dirty);
        } else if (ion) {
            mark_ion_row(m, alive, best, best_row, &dirty);
        }
        if (vertical) {
            column_cost(m, alive, best, best_col, true, &dirty);
        }
        kill(m, alive, best, &dirty);
        ++cores_done;

        for (int i = 0; i < cached; ++i) {
            auto& e = cache[i];
            e.stale_rows_ |= dirty.rows_ >> m.y_[e.room_];
            e.stale_cols_ |= dirty.cols_ >> m.x_[e.room_];
        }
        dirty = {};
    }

    return (s32)now;
}



Optional<RoomCoord>
focus_target(Island& defender, bool vertical)
{
    auto m = allocate_fast<DefenseModel>("focus-model");
    model_island(defender, *m);

    bool target[DefenseModel::capacity];
    int i = 0;
    for (auto& room : defender.rooms()) {
        if (i == m->count_) {
            break;
        }
        target[i] = m->power_[i] or
                    (*room->metaclass())->category() == Room::Category::weapon;
        ++i;
    }

    bool alive[DefenseModel::capacity];
    memcpy(alive, m->alive_, sizeof alive);

    int best_cost = 0;
    int best_line = -1;
    int best_t = -1;
    for (int t = 0; t < m->count_; ++t) {
        if (not target[t]) {
            continue;
        }
        const int begin = vertical ? m->x_[t] : m->y_[t];
        const int end = begin + (vertical ? m->w_[t] : m->h_[t]);
        for (int line = begin; line < end and line < 16; ++line) {
            const int c = vertical ? column_cost(*m, alive, t, line, false)
                                   : row_cost(*m, alive, t, line, false);
            if (best_t == -1 or c < best_cost) {
                best_cost = c;
                best_line = line;
                best_t = t;
            }
        }
    }

    if (best_t == -1) {
        return {};
    }

    for (int i = 0; i < 16; ++i) {
        const int x = vertical ? best_line : (m->from_right_ ? 15 - i : i);
        const int y = vertical ? i : best_line;
        if (m->grid_[x][y]) {
            return RoomCoord{(u8)x, (u8)y};
        }
    }
    return RoomCoord{m->x_[best_t], m->y_[best_t]};
}



Optional<s32> estimate_time_to_kill(Island& attacker, Island& defender)
{
    auto atk_model = allocate_fast<DefenseModel>("battle-estimate-atk");
    auto def_model = allocate_fast<DefenseModel>("battle-estimate-def");
    auto atk = allocate_fast<Arsenal>("battle-estimate-atk-weapons");
    auto def = allocate_fast<Arsenal>("battle-estimate-def-weapons");

    model_island(attacker, *atk_model);
    model_island(defender, *def_model);
    arsenal(attacker, *atk_model, *atk);
    arsenal(defender, *def_model, *def);
    arsenal_duel(*atk, *def);

    return time_to_kill(*atk, *def_model);
}



static SharedVariable battle_estimate_log("battle_estimate_log", 0);



void battle_estimate_log_update()
{
    static u32 next_sample;
    static bool outcome_logged;

    auto opponent = APP.opponent_island();

    if (not battle_estimate_log.get() or opponent == nullptr or
        APP.opponent().is_friendly()) {
        return;
    }

    const auto now = APP.level_timer().whole_seconds();

    const bool player_lost = APP.player_island().is_destroyed();
    const bool opponent_lost = opponent->is_destroyed();

    if (player_lost or opponent_lost) {
        if (not outcome_logged) {
            info(format("battle-est-end,%,%,%",
                        (int)APP.game_mode(),
                        now,
                        opponent_lost ? "player" : "opponent"));
            outcome_logged = true;
        }
        return;
    }

    // new level, or rewind
    if (outcome_logged or now + 10 < next_sample) {
        outcome_logged = false;
        next_sample = now;
    }

    if (now < next_sample) {
        return;
    }
    next_sample = now + 10;

    auto seconds_or_never = [](Optional<s32> t) {
        return t ? (*t + 500) / 1000 : -1;
    };

    info(format(
        "battle-est,%,%,%,%",
        (int)APP.game_mode(),
        now,
        seconds_or_never(estimate_time_to_kill(APP.player_island(), *opponent)),
        seconds_or_never(
            estimate_time_to_kill(*opponent, APP.player_island()))));
}



} // namespace skyland
