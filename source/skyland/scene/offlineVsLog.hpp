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



namespace skyland
{



// Desktop only. Writes a log of each offline vs match to ~/skyland_vs_logs, for
// tools/vs_log_report.py.
void offline_vs_log_begin(int size_coins,
                          int opponent_coins,
                          int difficulty_percent,
                          int layout,
                          int prep_seconds,
                          int faction,
                          int weather);
void offline_vs_log_update(Time delta);
void offline_vs_log_end(bool player_won);



} // namespace skyland
