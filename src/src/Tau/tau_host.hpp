
/******************************************************************************
* MODULE     : tau_host.hpp
* DESCRIPTION: What runs the core of Tau, and what the core says to it
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The core is run by a host: a Web Worker of the page (tau_host_web.cpp,
* with Emscripten, also under node) or another process of the machine
* (tau_native.cpp, over pipes). Exactly one of them is linked; the rest of
* src/Tau does not know which (docs/tau-design.md, "The protocol").
******************************************************************************/

#ifndef TAU_HOST_H
#define TAU_HOST_H

// A view was shown at a place, or hidden ("shown", "hidden")
void tau_host_view (int view, int window, const char* what);

// The pixels of a rectangle (x1, y1)-(x2, y2) of a view of w x h pixels,
// with the extents (ew, eh) and the scroll position (sx, sy) of its
// document, the cursor (cx, cy), and how far the pixels which were sent
// before are moved first (dx, dy: a scroll); counter is that of the place
// which the page gave last (the page drops what was drawn for an older one)
void tau_host_paint (int view, int counter, int w, int h,
                     const unsigned char* pixels,
                     int x1, int y1, int x2, int y2,
                     int ew, int eh, int sx, int sy, int cx, int cy,
                     int dx, int dy);

// The same rectangle as the commands which draw it (mupdf_record in
// mupdf_renderer.cpp), with the glyphs and the pictures which they name
// for the first time
void tau_host_dlist (int view, int counter, int w, int h,
                     const int* ops, int nops,
                     const unsigned char* gl, int ngl,
                     const unsigned char* im, int nim,
                     int x1, int y1, int x2, int y2,
                     int ew, int eh, int sx, int sy, int cx, int cy,
                     int dx, int dy);

// A message which is JSON: its kind, its part, and the object
void tau_host_json (const char* kind, const char* part, const char* json);

// Whether a view is said as commands when they are asked for (in the
// worker with ?direct, only the views which it draws itself)
bool tau_host_records (int view);

// The views which changed in a turn were all sent
void tau_host_turn_done ();

// A view is gone: what was kept to draw it is forgotten
void tau_host_forget (int view);

// The loop: turn is called for each message and at regular intervals.
// In a worker it gives control back and never returns.
void tau_host_loop (void (*turn) (void));

// No more turns (the files under the core were replaced: tau_freeze)
void tau_host_freeze ();

// A time in milliseconds, for the profiles
double tau_host_now ();

#endif // TAU_HOST_H
