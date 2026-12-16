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

#include "island.hpp"
#include "room_metatable.hpp"
#include <algorithm>



namespace skyland
{



// Reactive blocks soak up blasts: a hit on one throws nothing onto its
// neighbours, and a blast nearby stops at it, never reaching the tiles behind.
inline bool absorbs_splash(Room& room)
{
    return (*room.metaclass())->properties() & RoomProperties::reactive;
}



// Where the blast that's going off right now started, so that rooms it
// damages can say so.
struct BlastSource
{
    Island* island_ = nullptr;
    RoomCoord origin_;
};

inline BlastSource& current_blast()
{
    static BlastSource source;
    return source;
}



// The tiles a blast reaches, out to a radius from the tiles it starts on.
// Reactive blocks are reached, but the blast goes no further through them.
class SplashReach
{
public:
    // blast: false when only asking where a blast would reach.
    SplashReach(Island& isle,
                RoomCoord origin,
                int radius,
                Vec2<u8> size = {1, 1},
                bool blast = true)
        : x0_(origin.x), y0_(origin.y), x1_(origin.x + size.x - 1),
          y1_(origin.y + size.y - 1), blast_(blast)
    {
        if (blast_) {
            current_blast() = {&isle, origin};
        }

        for (int y = 0; y < 16; ++y) {
            reached_[y] = 0;
            passes_[y] = 0;
        }

        for (int x = x0_; x <= x1_; ++x) {
            for (int y = y0_; y <= y1_; ++y) {
                if (x <= 15 and y <= 15) {
                    reached_[y] |= (1 << x);
                    passes_[y] |= (1 << x);
                }
            }
        }

        // Outward by distance, so a tile is reached if a neighbour closer to
        // the start was. A tile ox columns and oy rows outside the start sits
        // at distance ox + oy.
        for (int d = 1; d <= radius * 2; ++d) {
            for (int ox = std::max(0, d - radius); ox <= std::min(d, radius);
                 ++ox) {
                const int oy = d - ox;
                visit_ring(isle, ox, oy);
            }
        }
    }


    SplashReach(const SplashReach&) = delete;


    ~SplashReach()
    {
        if (blast_) {
            current_blast() = {};
        }
    }


    bool reaches(int x, int y) const
    {
        if (x < 0 or x > 15 or y < 0 or y > 15) {
            return false;
        }
        return reached_[y] & (1 << x);
    }


private:
    // Which way is one step closer to where the blast started.
    int step_x(int x) const
    {
        return x < x0_ ? 1 : (x > x1_ ? -1 : 0);
    }


    int step_y(int y) const
    {
        return y < y0_ ? 1 : (y > y1_ ? -1 : 0);
    }


    bool passes(int x, int y) const
    {
        if (x < 0 or x > 15 or y < 0 or y > 15) {
            return false;
        }
        return passes_[y] & (1 << x);
    }


    // Every tile ox columns and oy rows outside the start.
    void visit_ring(Island& isle, int ox, int oy)
    {
        const int xs[2] = {x0_ - ox, x1_ + ox};
        const int ys[2] = {y0_ - oy, y1_ + oy};

        if (ox == 0) {
            for (int x = x0_; x <= x1_; ++x) {
                visit(isle, x, ys[0]);
                visit(isle, x, ys[1]);
            }
        } else if (oy == 0) {
            for (int y = y0_; y <= y1_; ++y) {
                visit(isle, xs[0], y);
                visit(isle, xs[1], y);
            }
        } else {
            for (int x : xs) {
                for (int y : ys) {
                    visit(isle, x, y);
                }
            }
        }
    }


    void visit(Island& isle, int x, int y)
    {
        if (x < 0 or x > 15 or y < 0 or y > 15) {
            return;
        }

        const int sx = step_x(x);
        const int sy = step_y(y);
        if (not((sx and passes(x + sx, y)) or (sy and passes(x, y + sy)))) {
            return;
        }

        reached_[y] |= (1 << x);

        if (auto room = isle.get_room({u8(x), u8(y)})) {
            if (absorbs_splash(*room)) {
                return;
            }
        }
        passes_[y] |= (1 << x);
    }

    int x0_;
    int y0_;
    int x1_;
    int y1_;
    bool blast_;
    u16 reached_[16];
    u16 passes_[16];
};



} // namespace skyland
