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


#include "graphics/overlay.hpp"
#include "script/lisp.hpp"
#include "skyland/scene.hpp"
#include "skyland/systemString.hpp"
#include "skyland/types.hpp"



namespace skyland
{



class OfflineVsSettingsScene : public Scene
{
public:
    void enter(Scene& prev) override;
    void exit(Scene& next) override;

    ScenePtr update(Time delta) override;
    void display() override;

    static Coins match_coins();

    static Coins opponent_coins();

    // 0 casual, 1 normal, 2 hard, 3 annihilation
    static int difficulty_level();

    struct StartIsland
    {
        enum class Kind : u8 { layout, last_match, sandbox };
        Kind kind_;
        u8 index_;
        Coins cost_;
        s8 faction_ = -1; // the faction it was built with, if known
    };

    // The starting layout options come from layouts.lisp instead.
    struct ParameterInfo
    {
        SystemString name_;
        const SystemString* labels_;
        const int* values_;
        u8 option_count_;
        u8 default_;
    };

private:
    void show_parameter(u8 line);
    bool lock_saved_faction();
    ScenePtr begin_match();
    int value(u8 param) const;
    int option_count(u8 param);
    lisp::Value* layout_entry(int index);
    void find_start_islands();
    void preview_weather();
    int min_size() const;

    enum Param : u8 {
        size,
        difficulty,
        layout,
        prep,
        faction,
        weather,
        count,
    };

    static const ParameterInfo param_info_[Param::count];

    // static, so that a rematch keeps the same settings
    static int params_[Param::count];
    static bool params_init_;

    Time fade_in_timer_ = 0;
    Optional<Text> title_;
    Optional<Text> hint_;
    Buffer<Text, Param::count> lines_;

    u8 cursor_ = 0;
    bool exit_ = false;

    // (name . rooms) from layouts.lisp
    lisp::Protected layouts_{L_NIL};

    // The built-in layouts, then the last match and any saved sandboxes.
    Buffer<StartIsland, 16> islands_;
};



} // namespace skyland
