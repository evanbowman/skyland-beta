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

#include "graphics/overlay.hpp"
#include "script/lisp.hpp"
#include "skyland/originLibrary.hpp"
#include "skyland/scene.hpp"



namespace skyland
{



class AdventureModeSettingsScene : public Scene
{
public:
    AdventureModeSettingsScene(bool newgame = false) : newgame_(newgame)
    {
    }

    void enter(Scene& prev) override;


    void exit(Scene& prev) override;


    ScenePtr update(Time delta) override;


    void render_line(int linenum,
                     SystemString text,
                     SystemString desc,
                     bool selected);

    void render_line(int linenum,
                     const char* text,
                     const char* desc,
                     bool selected,
                     bool locked = false);

    void update_field(bool inc);

private:
    void repaint_difficulty(int difficulty, bool selected);
    void repaint_permadeath(bool on, bool selected);
    void repaint_faction(Faction faction, bool selected);
    void repaint_origin(bool selected);
    void select_last_origin();

    lisp::Value* find_origin(u8 id);
    Buffer<u8, 16> faction_origins(Faction faction, bool unlocked_only);
    bool origin_row_visible();
    int sel_max();

    void repaint();

    Optional<Text> title_;
    Buffer<Text, 4> lines_;

    int sel_ = 0;

    Optional<TextView> desc_;
    bool newgame_;
    u8 original_;
    Bitvector<64> stateflags_cached_;
    Faction prev_faction_;
    Optional<lisp::Protected> origins_;
    Optional<OriginLibrary> origin_lib_;
    u8 origin_ = 0;
    bool init_ = true;
};



} // namespace skyland
