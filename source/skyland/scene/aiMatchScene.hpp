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

#include "skyland/scene.hpp"



// --ai-match=<seed>, see tools/ai_match.py and scripts/test/ai-match.lisp.



namespace skyland
{



class AiMatchScene : public Scene
{
public:
    ScenePtr update(Time delta) override;
};



bool ai_match_active();



class Island;



void ai_match_note_self_hit(Island* source);



void ai_match_update();



} // namespace skyland
