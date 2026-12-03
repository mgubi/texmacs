/******************************************************************************
 * Editable TeXmacs handwriting strokes on the native document surface.
 * Distributed under the GNU General Public License, version 3 or later.
 ******************************************************************************/
#include "winui_widget.hpp"
#include "winui_layout.hpp"
#include "poly_line.hpp"
#include "renderer.hpp"
#include "scheme.hpp"

namespace {
class ink_rep : public winui_widget_rep {
  command callback;
  contours strokes;
  bool dragging = false;

  void submit () {
    if (is_nil (callback))
      return;
    object result = null_object ();
    for (int i = N (strokes) - 1; i >= 0; --i) {
      object points = null_object ();
      for (int j = N (strokes[i]) - 1; j >= 0; --j) {
        auto p = strokes[i][j];
        points = cons (list_object (object (p[0]), object (p[1])), points);
      }
      result = cons (points, result);
    }
    callback (list_object (result));
  }

public:
  explicit ink_rep (command cb) : winui_widget_rep (winui_kind::ink), callback (cb) {
    pref_w = 600 * PIXEL;
    pref_h = 400 * PIXEL;
    stretch_x = true;
  }
  void paint (renderer r, SI x1, SI y1, SI x2, SI y2) override {
    auto clip = winui_intersection (widget_bounds, {x1, y2, x2 - x1, y2 - y1});
    if (clip.w <= 0 || clip.h <= 0)
      return;
    r->clip (clip.x, clip.y - clip.h, clip.x + clip.w, clip.y);
    // Strokes represent black ink on paper, including inside a dark dialog.
    r->set_pencil (pencil (white));
    r->fill (clip.x, clip.y - clip.h, clip.x + clip.w, clip.y);
    r->set_pencil (pencil (black, 2 * PIXEL));
    for (int i = 0; i < N (strokes); ++i) {
      auto stroke = strokes[i];
      array<SI> xs, ys;
      for (int j = 0; j < N (stroke); ++j) {
        auto p = stroke[j];
        xs << widget_bounds.x + SI (p[0] * PIXEL);
        ys << widget_bounds.y - widget_bounds.h + SI (p[1] * PIXEL);
      }
      if (N (xs) == 1)
        r->fill (xs[0] - PIXEL, ys[0] - PIXEL, xs[0] + PIXEL, ys[0] + PIXEL);
      else if (N (xs) > 1)
        r->lines (xs, ys);
    }
    r->unclip ();
  }
  void cancel_mouse_grab () override {
    if (dragging) {
      dragging = false;
      submit ();
    }
  }
  void send (slot s, blackbox v) override {
    if (s != SLOT_MOUSE) {
      winui_widget_rep::send (s, v);
      return;
    }
    auto m = open_box<quintuple<string, SI, SI, int, time_t>> (v);
    point p (double (m.x2 - widget_bounds.x) / PIXEL,
             double (m.x3 - widget_bounds.y + widget_bounds.h) / PIXEL);
    if (m.x4 & 4) {
      contours remaining;
      for (int i = 0; i < N (strokes); ++i)
        if (!nearby (p, strokes[i]))
          remaining << strokes[i];
      if (N (remaining) != N (strokes)) {
        strokes = remaining;
        changed ();
        submit ();
      }
    } else if (m.x1 == "press-left") {
      poly_line stroke;
      stroke << p;
      strokes << stroke;
      dragging = true;
      send_mouse_grab (this, true);
      changed ();
    } else if (m.x1 == "leave" && (p[0] < 0 || m.x2 >= widget_bounds.x + widget_bounds.w)) {
      dragging = false;
      strokes = contours ();
      send_mouse_grab (this, false);
      changed ();
      if (p[0] < 0)
        submit ();
      else if (!is_nil (callback))
        callback (list_object (object (true)));
    } else if (dragging && N (strokes) && (m.x1 == "move" || m.x1 == "release-left" || m.x1 == "leave")) {
      auto &last = strokes[N (strokes) - 1];
      if (last[N (last) - 1] != p)
        last << p;
      if (m.x1 != "move") {
        dragging = false;
        send_mouse_grab (this, false);
        submit ();
      }
      changed ();
    }
  }
};
} // namespace

widget ink_widget (command cb) {
  return tm_new<ink_rep> (cb);
}
