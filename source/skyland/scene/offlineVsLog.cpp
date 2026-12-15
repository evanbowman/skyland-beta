////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "offlineVsLog.hpp"



#ifdef __GBA__



namespace skyland
{
void offline_vs_log_begin(int, int, int, int, int, int, int)
{
}
void offline_vs_log_update(Time)
{
}
void offline_vs_log_end(bool)
{
}
} // namespace skyland



#else



#include "platform/platform.hpp"
#include "skyland/island.hpp"
#include "skyland/player/opponent/battleEstimate.hpp"
#include "skyland/room_metatable.hpp"
#include "skyland/skyland.hpp"
#include <cstdlib>
#include <ctime>
#include <map>
#include <string>
#include <tuple>



namespace skyland
{



namespace
{
struct Seen
{
    int hp_;
    int max_hp_;
    int w_;
    int h_;
    int target_x_;
    int target_y_;
};

using Rooms = std::map<std::tuple<int, int, std::string>, Seen>;

struct Side
{
    bool seen_ = false;
    int terrain_ = 0;
    Rooms rooms_;
};

struct Log
{
    bool active_ = false;
    std::string path_;
    std::string text_;
    Time timer_ = 0;
    Time flush_timer_ = 0;
    // the level timer doesn't run during prep
    Time prep_time_ = 0;
    bool fighting_ = false;
    int last_second_ = 0;
    int estimate_second_ = -1;
    Side player_;
    Side opponent_;
};
} // namespace



static Log vs_log;



static void line(const std::string& text)
{
    if (vs_log.fighting_) {
        vs_log.text_ += "t " + std::to_string(vs_log.last_second_);
    } else {
        vs_log.text_ += "p " + std::to_string(vs_log.prep_time_ / seconds(1));
    }
    vs_log.text_ += " " + text + "\n";
}



static void flush()
{
    auto write = PLATFORM.get_extensions().write_external_file;
    if (not write or vs_log.path_.empty()) {
        return;
    }
    Vector<char> out;
    for (char c : vs_log.text_) {
        out.push_back(c);
    }
    write(vs_log.path_.c_str(), out);
}



static Rooms snapshot(Island& isle)
{
    Rooms result;
    for (auto& room : isle.rooms()) {
        Seen s{room->health(),
               room->max_health(),
               room->size().x,
               room->size().y,
               -1,
               -1};
        if (auto t = room->get_target()) {
            s.target_x_ = t->x;
            s.target_y_ = t->y;
        }
        result[{room->position().x,
                room->position().y,
                (*room->metaclass())->name()}] = s;
    }
    return result;
}



static std::string describe(const Rooms& rooms)
{
    std::string out;
    for (auto& [key, s] : rooms) {
        out += " (" + std::get<2>(key) + " " + std::to_string(std::get<0>(key)) +
               " " + std::to_string(std::get<1>(key)) + ")";
    }
    return out;
}



static std::string room_at(const Rooms& rooms, int x, int y)
{
    for (auto& [key, s] : rooms) {
        const int rx = std::get<0>(key);
        const int ry = std::get<1>(key);
        if (x >= rx and x < rx + s.w_ and y >= ry and y < ry + s.h_) {
            return std::get<2>(key);
        }
    }
    return "-";
}



static void compare(Side& side, Island* isle, const char* who, Side& other)
{
    if (not isle) {
        return;
    }

    auto now = snapshot(*isle);
    const int terrain = isle->terrain().size();

    if (not side.seen_ or terrain not_eq side.terrain_) {
        line(std::string("terrain ") + who + " " + std::to_string(terrain));
        line(std::string("rooms ") + who + describe(now));
        side.seen_ = true;
        side.terrain_ = terrain;
        side.rooms_ = now;
        return;
    }

    for (auto& [key, s] : side.rooms_) {
        if (not now.count(key)) {
            line(std::string("gone ") + who + " " + std::get<2>(key) + " " +
                 std::to_string(std::get<0>(key)) + " " +
                 std::to_string(std::get<1>(key)) + " hp " +
                 std::to_string(s.hp_) + "/" + std::to_string(s.max_hp_));
        }
    }

    for (auto& [key, s] : now) {
        auto prev = side.rooms_.find(key);
        const auto& name = std::get<2>(key);
        const auto pos = std::to_string(std::get<0>(key)) + " " +
                         std::to_string(std::get<1>(key));
        if (prev == side.rooms_.end()) {
            line(std::string("built ") + who + " " + name + " " + pos);
        } else if (s.target_x_ not_eq prev->second.target_x_ or
                   s.target_y_ not_eq prev->second.target_y_) {
            if (s.target_x_ >= 0) {
                line(std::string("aim ") + who + " " + name + " " + pos + " " +
                     std::to_string(s.target_x_) + " " +
                     std::to_string(s.target_y_) + " " +
                     room_at(other.rooms_, s.target_x_, s.target_y_));
            }
        }
    }

    side.rooms_ = now;
}



static std::string seconds_text(Optional<s32> ms)
{
    if (not ms) {
        return "never";
    }
    return std::to_string(*ms / 1000) + "." + std::to_string(*ms % 1000 / 100);
}



void offline_vs_log_begin(int size_coins,
                          int opponent_coins,
                          int difficulty_percent,
                          int layout,
                          int prep_seconds,
                          int faction,
                          int weather)
{
    if (not PLATFORM.get_extensions().write_external_file) {
        return;
    }

    vs_log = Log{};
    vs_log.active_ = true;

    const char* home = getenv("HOME");
    std::string dir = home ? std::string(home) + "/skyland_vs_logs/"
                           : std::string("skyland_vs_logs/");
    char stamp[32];
    const auto now = std::time(nullptr);
    std::strftime(stamp, sizeof stamp, "%Y%m%d_%H%M%S", std::localtime(&now));
    vs_log.path_ = dir + "match_" + stamp + ".txt";

    vs_log.text_ = "offline-vs-log 1\n";
    vs_log.text_ += "settings coins " + std::to_string(size_coins) +
                    " opponent-coins " + std::to_string(opponent_coins) +
                    " difficulty " + std::to_string(difficulty_percent) +
                    " layout " + std::to_string(layout) + " prep " +
                    std::to_string(prep_seconds) + " faction " +
                    std::to_string(faction) + " weather " +
                    std::to_string(weather) + "\n";
    flush();
}



void offline_vs_log_update(Time delta)
{
    if (not vs_log.active_) {
        return;
    }

    vs_log.timer_ += delta;
    vs_log.flush_timer_ += delta;
    if (not vs_log.fighting_) {
        vs_log.prep_time_ += delta;
    }
    if (vs_log.timer_ < seconds(1)) {
        return;
    }
    vs_log.timer_ = 0;

    const int sec = APP.level_timer().whole_seconds();
    if (not vs_log.fighting_ and APP.opponent_island()) {
        vs_log.fighting_ = true;
        vs_log.last_second_ = sec;
        line("fight");
    }
    if (sec < vs_log.last_second_) {
        vs_log.last_second_ = sec;
        line("rewind");
    }
    vs_log.last_second_ = sec;

    compare(vs_log.player_, &APP.player_island(), "player", vs_log.opponent_);
    compare(vs_log.opponent_, APP.opponent_island(), "opponent", vs_log.player_);

    if (APP.opponent_island() and sec / 5 not_eq vs_log.estimate_second_) {
        vs_log.estimate_second_ = sec / 5;
        line("estimate player-kills-in " +
             seconds_text(estimate_time_to_kill(APP.player_island(),
                                                *APP.opponent_island())) +
             " opponent-kills-in " +
             seconds_text(estimate_time_to_kill(*APP.opponent_island(),
                                                APP.player_island())) +
             " coins " + std::to_string(APP.coins()) + " opponent-coins " +
             (APP.opponent().build_coins()
                  ? std::to_string(*APP.opponent().build_coins())
                  : std::string("-")));
    }

    if (vs_log.flush_timer_ >= seconds(5)) {
        vs_log.flush_timer_ = 0;
        flush();
    }
}



void offline_vs_log_end(bool player_won)
{
    if (not vs_log.active_) {
        return;
    }
    offline_vs_log_update(seconds(1));
    line(std::string("result ") + (player_won ? "win" : "loss"));
    flush();
    vs_log.active_ = false;
}



} // namespace skyland



#endif
