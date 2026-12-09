////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "originLibrary.hpp"
#include "containers/vector.hpp"
#include "platform/flash_filesystem.hpp"
#include "platform/platform.hpp"



namespace skyland
{



static const char* const save_path = "/save/origins.dat";



// File layout: u64 unlock mask (little endian), then one u8 per faction for the
// last selected origin. Shorter files are valid, missing fields read as zero.
OriginLibrary::OriginLibrary()
{
    Vector<char> data;
    const auto len = flash_filesystem::read_file_data_binary(save_path, data);

    for (u32 i = 0; i < std::min((u32)len, (u32)sizeof unlocked_); ++i) {
        unlocked_ |= ((u64)(u8)data[i]) << (i * 8);
    }

    for (u32 i = 0; i < sizeof last_selected_; ++i) {
        if (sizeof unlocked_ + i < (u32)len) {
            last_selected_[i] = data[sizeof unlocked_ + i];
        }
    }
}



bool OriginLibrary::is_unlocked(int id) const
{
    if (id == 0) {
        return true;
    }
    if (id < 0 or id > max_id) {
        return false;
    }
    return unlocked_ & (1ull << id);
}



void OriginLibrary::unlock(int id)
{
    if (id <= 0 or id > max_id) {
        Platform::fatal("origin id out of range!");
    }

    if (is_unlocked(id)) {
        return;
    }

    unlocked_ |= 1ull << id;
    store();
}



u8 OriginLibrary::last_selected(Faction f) const
{
    if ((int)f >= (int)Faction::random) {
        return 0;
    }
    return last_selected_[(int)f];
}



void OriginLibrary::set_last_selected(Faction f, u8 id)
{
    if ((int)f < (int)Faction::random) {
        last_selected_[(int)f] = id;
    }
}



void OriginLibrary::store()
{
    Vector<char> data;
    for (u32 i = 0; i < sizeof unlocked_; ++i) {
        data.push_back((unlocked_ >> (i * 8)) & 0xff);
    }
    for (u32 i = 0; i < sizeof last_selected_; ++i) {
        data.push_back(last_selected_[i]);
    }
    flash_filesystem::store_file_data_binary(save_path, data);
}



} // namespace skyland
