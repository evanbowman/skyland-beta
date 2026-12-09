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

#include "faction.hpp"
#include "number/int.h"



namespace skyland
{



// Origins are script-defined variants of a faction (see
// scripts/origins/index.lisp). This class only tracks which origin ids the
// player has unlocked, and which origin was last selected for each faction. Id
// zero is each faction's standard origin, and is always unlocked.
class OriginLibrary
{
public:
    static constexpr int max_id = 63;

    OriginLibrary();

    bool is_unlocked(int id) const;

    void unlock(int id);

    u8 last_selected(Faction f) const;

    void set_last_selected(Faction f, u8 id);

    void store();

private:
    u64 unlocked_ = 0;
    u8 last_selected_[(int)Faction::random] = {};
};



} // namespace skyland
