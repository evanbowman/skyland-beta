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



namespace skyland
{



// Names whatever is dealing damage while in scope: a block, by class name, or
// one of the names below. Names get written to save files, so don't rename them.
class DamageSource
{
public:
    static constexpr const char* fire = "fire";
    static constexpr const char* human = "human";
    static constexpr const char* goblin = "goblin";
    static constexpr const char* sylph = "sylph";
    static constexpr const char* dog = "dog";
    static constexpr const char* dust_storm = "dust-storm";
    static constexpr const char* radiation = "radiation";
    static constexpr const char* left_behind = "left-behind";


    DamageSource(const char* name) : prev_(current_)
    {
        current_ = name;
    }


    DamageSource(const DamageSource&) = delete;


    ~DamageSource()
    {
        current_ = prev_;
    }


    // nullptr if unknown.
    static const char* current()
    {
        return current_;
    }


private:
    static const char* current_;

    const char* prev_;
};



} // namespace skyland
