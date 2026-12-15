////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2026 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#include "aiMatchScene.hpp"
#include "number/numeric.hpp"
#include "script/lisp.hpp"
#include "skyland/island.hpp"
#include "skyland/player/sandboxSpectatorPlayer.hpp"
#include "skyland/sharedVariable.hpp"
#include "skyland/skyland.hpp"
#include "skyland/weather/environment.hpp"
#include "spectatorScene.hpp"
#include <string.h>



namespace skyland
{



void prep_level();
void show_phase();



static SharedVariable ai_match_time_limit_s("ai_match_time_limit_s", 600);



static const char* startup_opt(const char* name)
{
    if (auto match = PLATFORM.get_extensions().has_startup_opt) {
        return match(name);
    }
    return nullptr;
}



bool ai_match_active()
{
    return startup_opt("--ai-match");
}



static u32 match_seed()
{
    auto s = startup_opt("--ai-match");
    if (s == nullptr or *s < '0' or *s > '9') {
        return 1;
    }
    return parse_int(s, strlen(s));
}



static Coins island_value(Island& island)
{
    Coins value = 0;
    for (auto& room : island.rooms()) {
        value += (*room->metaclass())->cost();
    }
    return value;
}



static void fatal_on_error(lisp::Value& err)
{
    lisp::DefaultPrinter p;
    lisp::format(&err, p);
    PLATFORM.fatal(p.data_.c_str());
}



ScenePtr AiMatchScene::update(Time delta)
{
    const auto seed = match_seed();

    APP.set_coins(0);
    APP.game_mode() = App::GameMode::sandbox;
    APP.player_island().projectiles().clear();
    APP.effects().clear();

    // Same as regression mode: no debugger, skip dialogs.
    state_bit_store(StateBit::regression, true);

    rng::critical_state = seed;
    lisp::set_var("match-seed", lisp::make_integer(seed));

    if (auto expr = startup_opt("--match-eval")) {
        lisp::BasicCharSequence seq(expr);
        lisp::dostring(seq, fatal_on_error);
    }

    if (auto script = PLATFORM.load_file_contents("scripts",
                                                  "test/ai-match.lisp")) {
        lisp::BasicCharSequence seq(script);
        seq.set_src_path("/scripts/test/ai-match.lisp");
        lisp::dostring(seq, fatal_on_error);
    } else {
        PLATFORM.fatal("missing test/ai-match.lisp");
    }

    if (not APP.opponent_island()) {
        PLATFORM.fatal("ai-match.lisp created no opponent");
    }

    APP.swap_player<SandboxSpectatorPlayer>();
    prep_level();

    rng::critical_state = seed;

    info(format("ai-match-start,%,%,%,%,%",
                seed,
                APP.player_island().rooms().size(),
                island_value(APP.player_island()),
                APP.opponent_island()->rooms().size(),
                island_value(*APP.opponent_island())));

    // the title screen normally does this
    PLATFORM.load_tile0_texture(APP.environment().player_island_texture());
    PLATFORM.load_tile1_texture(APP.environment().opponent_island_texture());
    PLATFORM.load_sprite_texture(APP.environment().sprite_texture());
    PLATFORM.load_background_texture(APP.environment().background_texture());
    PLATFORM.load_overlay_texture("overlay");
    write_custom_graphics();
    environment_apply();

    APP.player_island().render_exterior();
    APP.opponent_island()->render_exterior();
    show_island(&APP.player_island());
    show_island(APP.opponent_island());
    PLATFORM.screen().set_shader(APP.environment().shader());
    PLATFORM.screen().schedule_fade(0.f);
    show_phase();

    APP.reset_time_stream();

    return make_scene<SpectatorScene>();
}



static int player_self_hits;
static int opponent_self_hits;



void ai_match_note_self_hit(Island* source)
{
    if (source == &APP.player_island()) {
        ++player_self_hits;
    } else {
        ++opponent_self_hits;
    }
}



void ai_match_update()
{
    static bool reported = false;

    if (reported or not ai_match_active()) {
        return;
    }

    const bool player_lost = APP.player_island().is_destroyed();
    const bool opponent_lost =
        APP.opponent_island() and APP.opponent_island()->is_destroyed();
    const auto t = APP.level_timer().whole_seconds();

    const char* winner = nullptr;
    if (player_lost and opponent_lost) {
        winner = "draw";
    } else if (player_lost) {
        winner = "opponent";
    } else if (opponent_lost) {
        winner = "player";
    } else if ((int)t >= ai_match_time_limit_s.get()) {
        winner = "timeout";
    } else {
        return;
    }

    reported = true;

    info(format("ai-match-end,%,%,%,%,%,%,%",
                match_seed(),
                winner,
                t,
                APP.player_island().rooms().size(),
                APP.opponent_island() ? APP.opponent_island()->rooms().size()
                                      : 0,
                player_self_hits,
                opponent_self_hits));

    if (not startup_opt("--watch")) {
        ::exit(EXIT_SUCCESS);
    }
}



} // namespace skyland
