
/******************************************************************************
* MODULE     : tau_core.hpp
* DESCRIPTION: What the files of src/Tau share
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The core of Tau has no GUI (docs/tau-design.md). What stands in its place:
*
*   tau_loop.cpp       the turn: the editors, the drawing, what Scheme says
*   tau_input.cpp      the input of the page: places, keys, pointer, wheel
*   tau_call.cpp       the other messages of the page, given to Scheme
*   tau_hooks.cpp      what the core tells the interface, through Scheme
*   tau_clipboard.cpp  the selections
*   tau_stubs.cpp      the widgets, which are nothing, and gui.hpp
*   tau_glue.cpp       the primitives of Scheme which only Tau has
*   tau_widget.cpp     a view: its place, its pixels
*   tau_host_web.cpp   the host in a worker; tau_native.cpp, in a process
*
* What is decided rather than done is Scheme's: kernel/gui/tau-turn.scm
* and kernel/gui/menu-serial.scm.
******************************************************************************/

#ifndef TAU_CORE_H
#define TAU_CORE_H

#include "Tau/tau_widget.hpp"
#include "Tau/tau_host.hpp"
#include "scheme.hpp"
#include "hashmap.hpp"

// the functions which the host calls by name (Emscripten keeps them)
#ifdef __EMSCRIPTEN__
#include <emscripten.h>
#else
#define EMSCRIPTEN_KEEPALIVE
#endif

// A turn of the core (tau_loop.cpp): the editors are given their sizes
// and run what is pending, the views which changed are drawn and sent, and
// what Scheme has to say is said
void tau_turn ();

// A message which is JSON, to the host
void tau_post_json (const char* kind, string part, string json);

// The views are said as commands rather than pixels (tau_record)
extern bool tau_record_all;

// What was dropped on a view, by ticket (edit_mouse.cpp reads it)
extern hashmap<int,tree> payloads;

// A message of the page which is not input, with its arguments, for
// Scheme (tau-call in kernel/gui/tau-turn.scm), followed by a turn
void tau_call_with (string name, object args);

// What the page pastes: it replaces the primary selection, unless it is
// what the core gave the page (tau_clipboard.cpp)
void tau_paste_text (string text, string html);

// The documents which are not saved, saved aside when the other side of
// the core is gone (tau_hooks.cpp, for tau_native.cpp)
void tau_native_rescue ();

#endif // TAU_CORE_H
