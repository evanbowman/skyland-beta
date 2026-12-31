////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2024 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////

#include "crewStatsScene.hpp"
#include "inspectP2Scene.hpp"
#include "readyScene.hpp"
#include "script/lisp.hpp"
#include "skyland/damageSource.hpp"
#include "skyland/room_metatable.hpp"
#include "skyland/skyland.hpp"



namespace skyland
{



static const auto bold_colors =
    FontColors{custom_color(0xf7f7ef), custom_color(0x0e0984)};



CrewStatsScene::CrewStatsScene(CharacterId selected_chr)
{
    auto collect_chrs = [this](auto& isle) {
        for (auto& room : isle.rooms()) {
            for (auto& chr : room->characters()) {
                if (chr->owner() == &APP.player()) {
                    chrs_.push_back(chr->id());
                }
            }
        }
    };

    collect_chrs(APP.player_island());
    APP.with_opponent_island(collect_chrs);

    if (APP.game_mode() == App::GameMode::adventure) {
        lost_count_ = lisp::length(lisp::get_var("crew-lost"));
    }

    for (u32 i = 0; i < chrs_.size(); ++i) {
        if (chrs_[i] == selected_chr) {
            page_index_ = i;
        }
    }
}



struct LostCrewmember
{
    u8 icon_ = 0;
    bool away_ = false;
    int id_ = 0;
    Character::Race race_ = Character::Race::default_race;
    StringBuffer<32> cause_;
    StringBuffer<32> doing_;
    StringBuffer<32> room_;


    bool left_behind() const
    {
        return str_eq(cause_.c_str(), DamageSource::left_behind);
    }


    // Nobody wants to leave the dog behind.
    bool adopted() const
    {
        return race_ == Character::Race::dog and left_behind();
    }
};



// See Character::record_loss()
static LostCrewmember load_lost_crewmember(int index)
{
    LostCrewmember result;

    auto info = lisp::get_list(lisp::get_var("crew-lost"), index);

    lisp::l_foreach(info, [&](lisp::Value* kvp) {
        auto key = kvp->cons().car()->symbol().name();
        auto val = kvp->cons().cdr();
        if (str_eq(key, "icon")) {
            result.icon_ = lisp::to_integer(val);
        } else if (str_eq(key, "id")) {
            result.id_ = lisp::to_integer(val);
        } else if (str_eq(key, "race")) {
            result.race_ = (Character::Race)lisp::to_integer(val);
        } else if (str_eq(key, "cause")) {
            result.cause_ = val->symbol().name();
        } else if (str_eq(key, "doing")) {
            result.doing_ = val->symbol().name();
        } else if (str_eq(key, "room")) {
            result.room_ = val->symbol().name();
        } else if (str_eq(key, "away")) {
            result.away_ = true;
        }
    });

    return result;
}



static ColorConstant
lost_crew_shader(ShaderPalette p, ColorConstant k, int arg, int index)
{
    if (p == ShaderPalette::character_art) {
        // Index zero is the transparent color.
        return index == 0 ? k : grayscale_shader(p, k, 255, index);
    }
    return APP.environment().shader()(
        std::move(p), std::move(k), std::move(arg), std::move(index));
}



static StringBuffer<32> cause_of_death_label(const char* cause)
{
    if (str_eq(cause, DamageSource::fire)) {
        return SYS_CSTR(crew_lost_fire);
    } else if (str_eq(cause, DamageSource::human)) {
        return SYS_CSTR(faction_human);
    } else if (str_eq(cause, DamageSource::goblin)) {
        return SYS_CSTR(faction_goblin);
    } else if (str_eq(cause, DamageSource::sylph)) {
        return SYS_CSTR(faction_sylph);
    } else if (str_eq(cause, DamageSource::dog)) {
        return SYS_CSTR(crew_lost_dog);
    } else if (str_eq(cause, DamageSource::dust_storm)) {
        return SYS_CSTR(weather_dust);
    } else if (str_eq(cause, DamageSource::radiation)) {
        return SYS_CSTR(crew_lost_radiation);
    } else if (auto mt = load_metaclass(cause)) {
        return (*mt)->ui_name()->c_str();
    }
    return "";
}



static StringBuffer<32> activity_label(const char* doing)
{
    static constexpr SystemString labels[] = {
        SystemString::crew_lost_idle,
        SystemString::crew_lost_walk,
        SystemString::crew_lost_heal,
        SystemString::crew_lost_fight,
        SystemString::crew_lost_plunder,
        SystemString::crew_lost_repair,
        SystemString::crew_lost_extinguish,
    };

    static_assert(sizeof labels / sizeof labels[0] == (int)Activity::count);

    for (int i = 0; i < (int)Activity::count; ++i) {
        if (str_eq(doing, Character::activity_name((Activity)i))) {
            return loadstr(labels[i])->c_str();
        }
    }
    return "";
}



static StringBuffer<32> remark(const LostCrewmember& lost)
{
    static constexpr SystemString remarks[][2] = {
        {SystemString::crew_lost_remark_idle_1,
         SystemString::crew_lost_remark_idle_2},
        {SystemString::crew_lost_remark_walk_1,
         SystemString::crew_lost_remark_walk_2},
        {SystemString::crew_lost_remark_heal_1,
         SystemString::crew_lost_remark_heal_2},
        {SystemString::crew_lost_remark_fight_1,
         SystemString::crew_lost_remark_fight_2},
        {SystemString::crew_lost_remark_plunder_1,
         SystemString::crew_lost_remark_plunder_2},
        {SystemString::crew_lost_remark_repair_1,
         SystemString::crew_lost_remark_repair_2},
        {SystemString::crew_lost_remark_extinguish_1,
         SystemString::crew_lost_remark_extinguish_2},
    };

    static_assert(sizeof remarks / sizeof remarks[0] == (int)Activity::count);

    // Chosen by id, so that a card always shows the same remark.
    const int variant = lost.id_ % 2;

    if (lost.race_ == Character::Race::dog) {
        return SYS_CSTR(crew_lost_remark_dog);
    }

    if (lost.left_behind()) {
        return variant ? SYS_CSTR(crew_lost_remark_left_behind_2)
                       : SYS_CSTR(crew_lost_remark_left_behind_1);
    }

    for (int i = 0; i < (int)Activity::count; ++i) {
        if (str_eq(lost.doing_.c_str(),
                   Character::activity_name((Activity)i))) {
            return loadstr(remarks[i][variant])->c_str();
        }
    }
    return "";
}



static constexpr int stat_line_width = 22;



void CrewStatsScene::show_lost()
{
    const auto colors =
        FontColors{custom_color(0x7b7b7b), custom_color(0xe1e6da)};

    const auto lost = load_lost_crewmember(page_index_ - chrs_.size());

    // Looks like a rubber stamp.
    StringBuffer<32> title(" ");
    if (lost.adopted()) {
        title += SYS_CSTR(crew_lost_dog_title);
    } else if (lost.left_behind()) {
        title += SYS_CSTR(crew_lost_missing_title);
    } else {
        title += SYS_CSTR(crew_lost_title);
    }
    title += " ";
    Text::print(title.c_str(),
                {8, 3},
                FontColors{custom_color(0xf0f3d8), custom_color(0xc87858)});

    u8 y = 7;

    auto print_row = [&](const char* label, const char* value) {
        Text::print(label, {4, y}, colors);
        const int label_len = utf8::len(label);
        const int value_len = utf8::len(value);
        if (value_len) {
            if (label_len + value_len >= stat_line_width) {
                y += 2;
            }
            Text::print(
                value, {(u8)(4 + stat_line_width - value_len), y}, colors);
        }
        y += 2;
    };

    const auto cause = cause_of_death_label(lost.cause_.c_str());

    if (lost.adopted()) {
        print_row(SYS_CSTR(crew_lost_dog_adopted), "");
    } else if (lost.left_behind()) {
        print_row(SYS_CSTR(crew_lost_left_behind), "");
    } else if (cause.empty()) {
        print_row(SYS_CSTR(crew_lost_unknown), "");
    } else {
        print_row(SYS_CSTR(crew_lost_killed_by), cause.c_str());
    }

    const auto doing = activity_label(lost.doing_.c_str());
    if (not doing.empty()) {
        print_row(SYS_CSTR(crew_lost_while), doing.c_str());
    }

    if (not lost.room_.empty()) {
        if (auto mt = load_metaclass(lost.room_.c_str())) {
            print_row(SYS_CSTR(crew_lost_in), (*mt)->ui_name()->c_str());
        }
    }

    if (lost.away_ and not lost.left_behind()) {
        print_row(SYS_CSTR(crew_lost_away), "");
    }

    static constexpr u8 remark_y = 17;

    if (y <= remark_y) {
        Text::print(remark(lost).c_str(),
                    {4, remark_y},
                    FontColors{custom_color(0x495ac5), custom_color(0xe1e6da)});
    }
}



void CrewStatsScene::show_page()
{
    if (page_index_ >= page_count()) {
        return;
    }

    Character* chr = nullptr;
    u8 chr_icon = 0;
    bool grayscale = false;

    if (showing_lost()) {
        const auto lost = load_lost_crewmember(page_index_ - chrs_.size());
        chr_icon = lost.icon_;
        grayscale = not lost.adopted();
    } else {
        chr = Character::find_by_id(chrs_[page_index_]).first;
        if (not chr) {
            return;
        }
        chr_icon = chr->get_icon();
    }

    PLATFORM.screen().set_shader(grayscale ? lost_crew_shader
                                           : APP.environment().shader());

    if (not chr_icon) {
        // Two question marks: 31 also prompts the player to choose an icon.
        chr_icon = showing_lost() ? 19 : 31;
    }

    for (int x = 2; x < 28; ++x) {
        for (int y = 1; y < 20; ++y) {
            PLATFORM.set_overlay_tile(x, y, 90);
        }
    }

    for (int x = 2; x < 28; ++x) {
        PLATFORM.set_overlay_tile(x, 0, 185);
    }

    PLATFORM.set_overlay_tile(2, 5, 141);
    for (int x = 7; x < 26; ++x) {
        // Squiggly band effect
        PLATFORM.set_overlay_tile(x, 5, 142);
    }

    const int offset = (chr_icon - 1) * 16;
    PLATFORM.load_overlay_chunk(274, offset, 16, "character_art");

    Text::print(loadstr(title_)->c_str(), {2, 1});

    int tile = 274;
    for (int y = 0; y < 4; ++y) {
        for (int x = 0; x < 4; ++x) {
            PLATFORM.set_tile(Layer::overlay, x + 3, y + 2, tile++, 10);
        }
    }

    for (int x = 3; x < 27; ++x) {
        for (int y = 7; y < 19; ++y) {
            PLATFORM.set_overlay_tile(x, y, 138);
        }
    }

    for (int y = 7; y < 18; ++y) {
        PLATFORM.set_overlay_tile(2, y, 151);
        PLATFORM.set_overlay_tile(27, y, 152);
    }

    for (int x = 3; x < 27; ++x) {
        PLATFORM.set_overlay_tile(x, 6, 149);
        PLATFORM.set_overlay_tile(x, 18, 150);
    }

    for (int y = 0; y < 4; ++y) {
        PLATFORM.set_overlay_tile(27, 1 + y, 181 + y);
    }

    for (int y = 8; y < 18; y += 2) {
        for (int x = 3; x < 25; ++x) {
            PLATFORM.set_overlay_tile(x, y, 180);
        }
    }

    if (chr) {
        show_stats(*chr);
    } else {
        show_lost();
    }

    PLATFORM.set_overlay_tile(2, 19, 155);

    draw_image(156, 20, 2, 5, 4, Layer::overlay);

    if (page_index_ > 0) {
        PLATFORM.set_overlay_tile(0, 9, 178);
    } else {
        PLATFORM.set_overlay_tile(0, 9, 0);
    }

    if (page_index_ < page_count() - 1) {
        PLATFORM.set_overlay_tile(29, 9, 179);
    } else {
        PLATFORM.set_overlay_tile(29, 9, 0);
    }
}



void CrewStatsScene::show_stats(Character& chr)
{
    PLATFORM.set_overlay_tile(8, 3, 140);
    StringBuffer<32> health_text;
    health_text += stringify(chr.health() / 10);
    health_text += "/";
    health_text += stringify(chr.get_max_health() / 10);
    Text::print(health_text.c_str(), {9, 3});

    const auto stat_colors =
        FontColors{custom_color(0x495ac5), custom_color(0xe1e6da)};

    auto st = chr.stats();

    StringBuffer<96> temp;

    auto append_str = [&](const char* val) {
        auto tl = utf8::len(val);
        while (utf8::len(temp.c_str()) + tl < 20) {
            temp.push_back(' ');
        }
        temp += val;
    };

    auto append_stat = [&](int val) { append_str(stringify(val).c_str()); };

    PLATFORM.set_overlay_tile(25, 7, 139);
    temp = SYS_CSTR(crewmember_stats_battles);
    append_stat(st.info_.battles_fought_);
    Text::print(temp.c_str(), {4, 7}, stat_colors);

    PLATFORM.set_overlay_tile(25, 8, 144);
    PLATFORM.set_overlay_tile(25, 9, 143);
    PLATFORM.set_overlay_tile(25, 10, 145);
    temp = SYS_CSTR(crewmember_stats_vanquished);
    append_stat(st.info_.enemies_vanquished_);
    Text::print(temp.c_str(), {4, 9}, stat_colors);

    PLATFORM.set_overlay_tile(25, 11, 147);
    PLATFORM.set_overlay_tile(26, 11, 148);
    temp = SYS_CSTR(crewmember_stats_repaired);
    append_stat(st.info_.damage_repaired_.get());
    Text::print(temp.c_str(), {4, 11}, stat_colors);

    PLATFORM.set_overlay_tile(25, 13, 154);
    temp = SYS_CSTR(crewmember_stats_fires);
    append_stat(st.info_.fires_extinguished_);
    Text::print(temp.c_str(), {4, 13}, stat_colors);

    PLATFORM.set_overlay_tile(25, 15, 153);
    temp = SYS_CSTR(crewmember_stats_steps);
    append_stat(st.info_.steps_taken_.get());
    Text::print(temp.c_str(), {4, 15}, stat_colors);

    auto append_fav = [&](const char* val) {
        if (utf8::len(val) < 16) {
            temp = SYS_CSTR(crewmember_stats_fav);
        } else {
            temp = SYS_CSTR(crewmember_stats_fave_abbrev);
        }

        auto tl = utf8::len(val);
        while (utf8::len(temp.c_str()) + tl < stat_line_width) {
            temp.push_back(' ');
        }
        temp += val;
    };

    append_fav((*load_metaclass(st.info_.favorite_room_))->ui_name()->c_str());
    Text::print(temp.c_str(), {4, 17}, stat_colors);

    temp = "id:";
    temp += stringify(chr.id());
    Text::print(temp.c_str(), {(u8)(28 - temp.length()), 19});

    if (chr.is_replicant()) {
        Text::print(SYSTR(character_label_replicant)->c_str(), {8, 4});
    }
}



void CrewStatsScene::enter(Scene& prev)
{
    PLATFORM.load_overlay_texture("overlay_adventurelog");
    show_page();
    PLATFORM.screen().schedule_fade(bkg_fade_amount_);
    PLATFORM.set_overlay_origin(0, 4);
}



void CrewStatsScene::exit(Scene& next)
{
    PLATFORM.screen().set_shader(APP.environment().shader());
    PLATFORM.load_overlay_texture("overlay");
    PLATFORM.screen().schedule_fade(exit_fade_);
    PLATFORM.set_overlay_origin(0, 0);
}



static constexpr u8 human_icons[] = {5,  1,  6,  7,  8,  9,  10, 11, 12, 14,
                                     15, 16, 17, 20, 22, 23, 19, 26, 27, 28};


static constexpr u8 goblin_icons[] =
    {18, 35, 36, 37, 38, 39, 41, 42, 43, 19, 45};



static constexpr u8 sylph_icons[] = {48, 49, 21, 26, 46, 47, 51, 53, 54};



std::pair<u8*, u32> CrewStatsScene::icons()
{
    auto found_chr = Character::find_by_id(chrs_[page_index_]);
    if (not found_chr.first) {
        return {(u8*)human_icons, (u32)sizeof(human_icons)};
    } else {
        switch (found_chr.first->get_race()) {
        default:
        case Character::Race::default_race:
            return {(u8*)human_icons, (u32)sizeof(human_icons)};

        case Character::Race::goblin:
            return {(u8*)goblin_icons, (u32)sizeof(goblin_icons)};

        case Character::Race::sylph:
            return {(u8*)sylph_icons, (u32)sizeof(sylph_icons)};
        }
    }
}



ScenePtr CrewStatsScene::update(Time delta)
{
    APP.player().update(delta);

    auto show_icon = [this]() {
        int offset = (icons().first[icon_sel_] - 1) * 16;
        PLATFORM.load_overlay_chunk(274, offset, 16, "character_art");
    };

    auto test_button = [&](Button k) {
        return APP.player().test_button(
            k, milliseconds(500), milliseconds(100));
    };

    switch (state_) {
    case State::regular: {
        if (APP.player().button_down(Button::action_2) or
            APP.player().button_down(Button::action_1)) {
            exit_ = true;
            PLATFORM.fill_overlay(0);
            return null_scene();
        }

        if (APP.player().button_down(Button::right)) {
            if (page_index_ < page_count() - 1) {
                ++page_index_;
                show_page();
                PLATFORM.speaker().play_sound("cursor_tick", 0);
            }
        }

        if (APP.player().button_down(Button::left)) {
            if (page_index_ > 0) {
                --page_index_;
                show_page();
                PLATFORM.speaker().play_sound("cursor_tick", 0);
            }
        }

        if (APP.player().button_down(Button::start) and not showing_lost()) {
            state_ = State::icon_select;
            PLATFORM.set_overlay_tile(2, 4, 176);
            PLATFORM.set_overlay_tile(2, 5, 177);
            PLATFORM.speaker().play_sound("button_wooden", 3);
            Text::print("choose icon", {2, 6}, bold_colors);

            auto found = Character::find_by_id(chrs_[page_index_]);
            if (found.first) {
                auto icon = found.first->get_icon();
                for (u32 i = 0; i < icons().second; ++i) {
                    if (icon == icons().first[i]) {
                        icon_sel_ = i;
                        break;
                    }
                }
            }
            show_icon();
            break;
        }

        if (exit_) {
            if (next_) {
                return (*next_)();
            }
            if (showing_lost()) {
                return make_scene<ReadyScene>();
            }
            auto found = Character::find_by_id(chrs_[page_index_]);
            if (found.first) {
                if (found.second->parent() == APP.opponent_island()) {
                    globals().far_cursor_loc_ = found.first->grid_position();
                    return make_scene<InspectP2Scene>();
                } else {
                    globals().near_cursor_loc_ = found.first->grid_position();
                    return make_scene<ReadyScene>();
                }
            } else {
                return make_scene<ReadyScene>();
            }
        }
        break;
    }

    case State::icon_select: {
        if (APP.player().button_down(Button::action_2)) {
            state_ = State::regular;
            show_page();
        }

        if (APP.player().button_down(Button::action_1)) {
            if (icons().first[icon_sel_] == 19) {
                state_ = State::regular;
                show_page();
                break;
            }
            PLATFORM.speaker().play_sound("button_wooden", 3);
            auto found = Character::find_by_id(chrs_[page_index_]);
            if (found.first) {
                found.first->set_icon(icons().first[icon_sel_]);
            }
            state_ = State::regular;
            show_page();
        }

        if (test_button(Button::down)) {
            if (icon_sel_ < (int)icons().second - 1) {
                ++icon_sel_;
            } else {
                icon_sel_ = 0;
            }
            PLATFORM.speaker().play_sound("cursor_tick", 0);
            show_icon();
        }

        if (test_button(Button::up)) {
            if (icon_sel_ == 0) {
                icon_sel_ = icons().second - 1;
            } else {
                --icon_sel_;
            }
            PLATFORM.speaker().play_sound("cursor_tick", 0);
            show_icon();
        }

        break;
    }
    }

    return null_scene();
}



} // namespace skyland
