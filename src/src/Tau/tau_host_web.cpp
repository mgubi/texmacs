
/******************************************************************************
* MODULE     : tau_host_web.cpp
* DESCRIPTION: The core of Tau in a Web Worker (and under node)
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The host of the core (tau_host.hpp) when it is built with Emscripten
* (misc/tau/Makefile). The program is given a function tauPost (message,
* transferables) when it is started in a worker (misc/tau/web/tau-worker.js);
* without it (under node) nothing is sent. The messages are those of
* docs/tau-design.md, "The protocol".
******************************************************************************/

#include <emscripten.h>
#include "Tau/tau_host.hpp"

EM_JS (void, tau_js_view, (int view, int window, const char* what), {
  if (Module.tauPost) Module.tauPost ({ t: "view", view: view, window: window,
                                        what: UTF8ToString (what) });
});

EM_JS (void, tau_js_paint, (int view, int counter, int w, int h,
                            const unsigned char* pixels,
                            int x1, int y1, int x2, int y2,
                            int ew, int eh, int sx, int sy,
                            int cx, int cy, int dx, int dy), {
  if (!Module.tauPost) return;
  // a copy of the pixels which changed (a rectangle of the canvas), which
  // is transferred to the page
  var dw= x2 - x1, dh= y2 - y1, data;
  if (dw == w && dh == h) data= HEAPU8.slice (pixels, pixels + 4 * w * h);
  else {
    data= new Uint8Array (4 * dw * dh);
    for (var row= 0; row < dh; row++) {
      var from= pixels + 4 * ((y1 + row) * w + x1);
      data.set (HEAPU8.subarray (from, from + 4 * dw), 4 * row * dw);
    }
  }
  Module.tauPost ({ t: "paint", view: view, place: counter,
                    width: w, height: h, pixels: data.buffer,
                    x: x1, y: y1, w: dw, h: dh, shift: { x: dx, y: dy },
                    extents: { width: ew, height: eh },
                    scroll: { x: sx, y: sy },
                    caret: { x: cx, y: cy } }, [data.buffer]);
});

void
tau_host_view (int view, int window, const char* what) {
  tau_js_view (view, window, what);
}

void
tau_host_paint (int view, int counter, int w, int h,
                const unsigned char* pixels,
                int x1, int y1, int x2, int y2,
                int ew, int eh, int sx, int sy, int cx, int cy,
                int dx, int dy) {
  tau_js_paint (view, counter, w, h, pixels, x1, y1, x2, y2,
                ew, eh, sx, sy, cx, cy, dx, dy);
}

// (the web core built with the GPU renderer, tau_gpu.cpp: the commands
// drawn in the worker, when they are shown or timed; else not linked)
extern "C" void tau_gpu_frame (int view, int w, int h, const int* ops, int nops,
                               const unsigned char* gl, int ngl,
                               const unsigned char* im, int nim,
                               int x1, int y1, int x2, int y2, int dx, int dy)
  __attribute__ ((weak));
// (whether a view is said as commands: with ?direct, only those which
// the worker draws on the canvas behind the panes; when a turn is drawn)
extern "C" int tau_gpu_records (int view) __attribute__ ((weak));
extern "C" void tau_gpu_turn_done () __attribute__ ((weak));
// (the target where the worker draws a view)
extern "C" void tau_gpu_forget (int view) __attribute__ ((weak));

EM_JS (void, tau_js_dlist, (int view, int counter, int w, int h,
                            const int* ops, int nops,
                            const unsigned char* gl, int ngl,
                            const unsigned char* im, int nim,
                            int x1, int y1, int x2, int y2,
                            int ew, int eh, int sx, int sy,
                            int cx, int cy, int dx, int dy), {
  if (!Module.tauPost) return;
  // (the worker drew the rectangle, tau_gpu.cpp: as an ImageBitmap, in
  // place of the commands, which the page does not need; or on the canvas
  // behind the panes, ?direct: nothing to give)
  var b= Module.tauFrame;
  Module.tauFrame= null;
  if (b && (b.width != x2 - x1 || b.height != y2 - y1)) { b.close (); b= null; }
  var none= b || (Module.tauDirectViews && Module.tauDirectViews.has (view));
  var o= none ? new Int32Array (0) : HEAP32.slice (ops >> 2, (ops >> 2) + nops);
  var g= none ? new Uint8Array (0) : HEAPU8.slice (gl, gl + ngl);
  var i= none ? new Uint8Array (0) : HEAPU8.slice (im, im + nim);
  var m= { t: "dlist", view: view, place: counter,
           width: w, height: h, ops: o.buffer, glyphs: g.buffer,
           images: i.buffer, shift: { x: dx, y: dy },
           x: x1, y: y1, w: x2 - x1, h: y2 - y1,
           extents: { width: ew, height: eh },
           scroll: { x: sx, y: sy },
           caret: { x: cx, y: cy } };
  var transfer= [o.buffer, g.buffer, i.buffer];
  if (b) { m.bitmap= b; transfer.push (b); }
  Module.tauPost (m, transfer);
});

void
tau_host_dlist (int view, int counter, int w, int h,
                const int* ops, int nops,
                const unsigned char* gl, int ngl,
                const unsigned char* im, int nim,
                int x1, int y1, int x2, int y2,
                int ew, int eh, int sx, int sy, int cx, int cy,
                int dx, int dy) {
  if (tau_gpu_frame)
    tau_gpu_frame (view, w, h, ops, nops, gl, ngl, im, nim,
                   x1, y1, x2, y2, dx, dy);
  tau_js_dlist (view, counter, w, h, ops, nops, gl, ngl, im, nim,
                x1, y1, x2, y2, ew, eh, sx, sy, cx, cy, dx, dy);
}

bool
tau_host_records (int view) {
  return !tau_gpu_records || tau_gpu_records (view);
}

void
tau_host_turn_done () {
  if (tau_gpu_turn_done) tau_gpu_turn_done ();
}

void
tau_host_forget (int view) {
  if (tau_gpu_forget) tau_gpu_forget (view);
}

EM_JS (void, tau_js_json, (const char* kind, const char* part,
                           const char* json), {
  if (!Module.tauPost) return;
  // (a description which is not JSON is said, not thrown: thrown in a
  // turn of the loop, it stopped the loop for good)
  var m;
  try { m= JSON.parse (UTF8ToString (json)); }
  catch (e) { console.error ("tau: not JSON (" + UTF8ToString (kind) + "): " + e); return; }
  m.t= UTF8ToString (kind);
  m.part= UTF8ToString (part);
  Module.tauPost (m);
});

void
tau_host_json (const char* kind, const char* part, const char* json) {
  tau_js_json (kind, part, json);
}

// In a worker the program gives control back: the messages of the page
// call the functions of tau_input.cpp and tau_call.cpp, and a turn is made
// at regular intervals for the delayed commands. Control does not come
// back: the stack is unwound (the server of TeXmacs_main is not on it).
void
tau_host_loop (void (*turn) (void)) {
  emscripten_set_main_loop (turn, 20, true);
}

void
tau_host_freeze () {
  emscripten_cancel_main_loop ();
}

double
tau_host_now () {
  return emscripten_get_now ();
}
