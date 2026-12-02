
/******************************************************************************
* MODULE     : tau_shell_view.cpp
* DESCRIPTION: A view of the core of Tau in the desktop shell: a canvas of
*              Vue which shows its pixels or its commands
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* A view of the core is a canvas of Vue (tau_view_rep) which draws the
* pixels the core sends (PANT) or the commands which draw them (DLST, on
* the GPU), and sends the core the keys, the pointer, the wheel and the
* scroll bars. What comes faster than the core answers (the wheel, the
* moves of the pointer, the sizes of a pane being dragged) is held, one
* request with the core at a time. This is the part of the shell which is
* fast; the rest of its interface is Scheme's (TeXmacs/progs/tau-shell).
******************************************************************************/

#ifdef TAU_SHELL

#include "hashset.hpp"
#include "hashmap.hpp"
#include "Tau/tau_shell.hpp"
#include "Vue/vue_widget.hpp"
#include "Vue/vue_gui.hpp"
#include "Vue/vue_gpu.hpp"
#include "MuPDF/mupdf_picture.hpp"
#include "hashmap.hpp"
#include "tree.hpp"
#include "message.hpp"
#include "gui.hpp"
#include "converter.hpp"
#include "renderer.hpp"
#include "url.hpp"
#include "file.hpp"
#include "analyze.hpp"
#include "pencil.hpp"
#include <mupdf/fitz.h>
#include <string.h>
#include <map>
#include <algorithm>

static std::string
std_of (string s) {
  c_string c (s);
  return std::string ((char*) c);
}

#define escaped core_escaped
class tau_view_rep;
// The canvases of the views of the core, by their numbers. A view may have
// more than one for a while (a dialog shown again makes its canvas anew
// before the old one goes): the last one made is the one the core draws
// for (it has one size for a view), and when it goes the one before it
// takes the view again.
static std::map<int, std::vector<tau_view_rep*> > views;
static tau_view_rep* view_canvas (int view);
static void view_add (int view, tau_view_rep* v);
static void view_remove (int view, tau_view_rep* v);

static int serials= 0;

class tau_view_rep: public vue_simple_widget_rep {
public:
  int     serial;      // one for each canvas (Scheme knows it by it)
  int     view;        // the number of the view in the core, or 0
  int     place;       // the number of its last place
  int     pw, ph;      // the size of the place, in pixels
  picture frame;       // the pixels which the core sent for this place
  fz_pixmap* pix;      // (the pixels themselves: see paint)
  // the view drawn here on the GPU from the commands of the core (see
  // commands); the glyphs and the pictures which they name are those of
  // all the views (the core names them once, whichever view draws them)
  picture gframe;
  static std::map<int, std::pair<int,int> > glyph_size;
  static std::map<int, std::string> glyph_cov;
  static std::map<int, picture> pictures;
  int     fw, fh;
  int     doc_w;       // the width of the document, in pixels
  bool    centred;     // the frame has the same margin at both sides
  color   side_color, below_color; // what the frame has at its edges
  bool    embedded;    // in a dialog, with a size of its own
  bool    input;       // it takes the keyboard
  SI      hint_w, hint_h;
  // Where the view is in its document. The core scrolls it and says where
  // it is with each paint (ax, ay: the top left corner of the frame, in
  // the coordinates of this canvas, whose extents are those of the
  // document); the canvas of Vue then shows its scroll bars. When they are
  // dragged, Vue moves the canvas and the core is asked to follow.
  SI      ax, ay;
  bool    asked;       // the core was asked to scroll, and has not yet
  bool    wanted;      // a place which a scroll bar asked for waits
  SI      want_x, want_y;
  // The wheel and the moves of the pointer come faster than the core
  // answers (a step of the wheel is a whole view to draw and to send): one
  // of each is with the core at a time, which says when it is done with it
  // (a ping after it comes back); what comes meanwhile is added up (the
  // wheel) or replaces what waited (the pointer). Without this the steps
  // waited in the pipe and were done long after the fingers had stopped.
  double  wheel_x, wheel_y;  // what the wheel asked and was not sent yet
  int     wheel_px, wheel_py;
  bool    wheel_sent;        // a step is with the core
  std::string move_held;     // the last move, which waits
  bool    move_sent;
  bool    place_sent, place_held; // a place is with the core; another waits

  tau_view_rep (int v= 0, bool emb= false, bool inp= true, SI hw= 0, SI hh= 0):
    serial (++serials), view (0), place (0), pw (0), ph (0), pix (NULL), fw (0), fh (0), doc_w (0),
    centred (false), side_color (white), below_color (white),
    embedded (emb), input (inp), hint_w (hw), hint_h (hh),
    ax (0), ay (0), asked (false), wanted (false), want_x (0), want_y (0),
    wheel_x (0), wheel_y (0), wheel_px (0), wheel_py (0), wheel_sent (false),
    move_sent (false), place_sent (false), place_held (false) { set_view (v); }
  ~tau_view_rep () {
    if (view) view_remove (view, this);
    if (pix != NULL) fz_drop_pixmap (mupdf_context (), pix); }
  bool is_editor_widget () { return true; }
  bool is_embedded_widget () { return embedded; }
  void handle_get_size_hint (SI& w, SI& h) { w= hint_w; h= hint_h; }

  double density () { return win != NULL && win->density > 0? win->density: 1.0; }
  void say_place () {
    if (!view || pw <= 0 || ph <= 0) return;
    core_say ("place " + std::to_string (view) + " " + std::to_string (pw) + " " +
              std::to_string (ph) + " " + std::to_string (density ()) + " " +
              std::to_string (++place));
  }
  void set_view (int v) {
    if (v == view) return;
    if (view) view_remove (view, this);
    view= v;
    if (view) view_add (view, this);
    // (what was asked of the view before is answered to no one)
    wheel_sent= move_sent= asked= place_sent= place_held= false;
    move_held= "";
    say_place ();
  }

  // The size of the canvas changes at each step when the line between
  // two panes is dragged, and each size is a new place for which the core
  // draws all of the view: one at a time, as for the wheel. (Each place
  // which is told is then answered, and its frame is shown: told at every
  // step, none was ever the last one, and the view flickered between an
  // old frame and nothing.)
  void handle_notify_resize (SI w, SI h) {
    if (ren == NULL) return;
    int nw= (int) (w / ren->pixel), nh= (int) (h / ren->pixel);
    if (nw == pw && nh == ph) return;
    pw= nw; ph= nh;
    if (place_sent) { place_held= true; return; }
    send_place ();
  }
  void send_place () {
    if (!view) return;
    place_sent= true; place_held= false;
    say_place ();
    core_say ("ping place " + std::to_string (view));
  }
  void handle_keypress (string key, time_t t) {
    (void) t;
    if (!view || !input) return;
    // (Escape with the menu of the view open closes the menu)
    if (key == "escape" && shell_close_context_menu ()) return;
    // (the key which pastes, as in the page: Command-V on a Mac, Control-V
    // elsewhere, and Shift-Insert)
#ifdef __APPLE__
    bool paste= (key == "M-v" || key == "S-insert");
#else
    bool paste= (key == "C-v" || key == "S-insert");
#endif
    if (paste) {
      // what the system has to paste, if it has a text: the core has its
      // own clipboard only
      std::string text= shell_clipboard_text ();
      if (text != "") {
        core_say ("paste " + std::to_string (view) + " " + escaped (text));
        return;
      }
    }
    core_say ("key " + std::to_string (view) + " " + escaped (std_of (cork_to_utf8 (key))));
  }
  void handle_keyboard_focus (bool has_focus, time_t t) {
    (void) t;
    if (view) core_say ("focus " + std::to_string (view) + (has_focus? " 1": " 0"));
    if (has_focus && !embedded) shell_view_focused (this);
  }
  void handle_mouse (string kind, SI x, SI y, int mods, time_t t,
                     array<double> data) {
    (void) t;
    if (!view || ren == NULL) return;
    int px= (int) ((x - backing_pos.x1) / ren->pixel);
    int py= (int) ((backing_pos.x2 - y) / ren->pixel);
    if (kind == "drop") {
      // What was dropped on the view (the items which Vue made of it,
      // under a ticket): the images are inserted where they fell, the
      // other files are opened, a text is pasted
      extern hashmap<int,tree> payloads;
      tree doc= payloads [mods];
      payloads->reset (mods);
      std::string images, text;
      for (int i= 0; i < N(doc); i++)
        if (is_func (doc[i], IMAGE) && is_atomic (doc[i][0]))
          images += (images == ""? "": "\n") + std_of (cork_to_utf8 (doc[i][0]->label));
        else if (is_atomic (doc[i])) {
          // (the path of the system, in UTF-8 as the core takes it)
          url u= url_system (cork_to_utf8 (doc[i]->label));
          if (is_rooted (u) && exists (u))
            core_say ("chosen 0 " + escaped (std_of (cork_to_utf8 (doc[i]->label))));
          else text += std_of (cork_to_utf8 (doc[i]->label));
        }
      if (images != "")
        core_say ("drop " + std::to_string (view) + " " + std::to_string (px) + " " +
                  std::to_string (py) + " " + escaped (images));
      if (text != "") core_say ("paste " + std::to_string (view) + " " + escaped (text));
      return;
    }
    if (kind == "wheel") {
      // (the displacement in points, y up: for the core pixels, y down)
      if (N(data) != 2) return;
      double d= density ();
      wheel_x -= data[0] * d; wheel_y -= data[1] * d;
      wheel_px= px; wheel_py= py;
      if (!wheel_sent) send_wheel ();
      return;
    }
    std::string line= "mouse " + std::to_string (view) + " " + std_of (kind) + " " +
      std::to_string (px) + " " + std::to_string (py) + " " + std::to_string (mods) + " 0";
    if (kind == "move") {
      if (move_sent) { move_held= line; return; }
      move_sent= true;
      core_say (line);
      core_say ("ping move " + std::to_string (view));
      return;
    }
    // (a press or a release: after the move which waits, not before it)
    if (move_held != "") { core_say (move_held); move_held= ""; }
    if (kind == "press-right" || kind == "press-left") shell_pointer_pressed ();
    core_say (line);
  }
  void send_wheel () {
    int dx= (int) wheel_x, dy= (int) wheel_y;
    if (dx == 0 && dy == 0) return;
    wheel_x -= dx; wheel_y -= dy;
    wheel_sent= true;
    core_say ("scroll " + std::to_string (view) + " " + std::to_string (dx) + " " +
              std::to_string (dy) + " " + std::to_string (wheel_px) + " " +
              std::to_string (wheel_py));
    core_say ("ping wheel " + std::to_string (view));
  }
  // the core is done with a step of the wheel, or with a move
  void done (std::string what) {
    if (what == "wheel") { wheel_sent= false; send_wheel (); }
    else if (what == "bar") { asked= false; send_bar (); }
    else if (what == "place") { place_sent= false; if (place_held) send_place (); }
    else if (what == "move") {
      move_sent= false;
      if (move_held != "") {
        move_sent= true;
        core_say (move_held);
        move_held= "";
        core_say ("ping move " + std::to_string (view));
      }
    }
  }
  void handle_repaint (renderer win, SI x1, SI y1, SI x2, SI y2) {
    if (getenv ("TAU_SHELL_DEBUG") != NULL && !strcmp (getenv ("TAU_SHELL_DEBUG"), "2"))
      fprintf (stderr, "tau_shell] repaint view %d\n", view);
    if (is_nil (frame)) {
      win->set_background (white);
      win->clear (x1, y1, x2, y2);
      return;
    }
    // While the canvas has not the size of the frame (the line between two
    // panes is dragged, and the frame of the new size is on its way), what
    // the frame does not cover is filled with what it has at its edges
    // (the grey around a page, or the white of a page which is cut), and
    // a page which is in the middle of its view stays in the middle: the
    // core will draw it there. Filled with one color and drawn from the
    // left, the edges flashed and the page jumped at each step.
    SI px= win->pixel;
    SI shift= (centred && pw > 0 && pw != fw)? ((SI) (pw - fw) / 2) * px: 0;
    SI bottom= ay - fh * px;
    win->set_background (side_color);
    win->clear (x1, y1, x2, y2);
    if (y1 < bottom) {
      win->set_background (below_color);
      win->clear (x1, y1, x2, min (y2, bottom));
    }
    win->draw_picture (frame, ax + shift, bottom);
  }
  // A scroll bar of Vue is dragged: Vue asks the canvas to go elsewhere.
  // The canvas stays where the frame is (it has no other pixels to show:
  // moved at once, it showed white where the document had not come yet),
  // and the core is asked to scroll there; the canvas follows with the
  // paint which answers. One request at a time, as for the wheel.
  void do_layout () {
    vue_simple_widget_rep::do_layout ();
    if (embedded || !view || ren == NULL) return;
    if (scroll_pending && !absolute_scroll &&
        (scroll_pos.x1 != ax || scroll_pos.x2 != ay)) {
      want_x= scroll_pos.x1; want_y= scroll_pos.x2;
      wanted= true;
      scroll_pos= coord2 (ax, ay);
      send_bar ();
    }
  }
  void send_bar () {
    if (asked || !wanted) return;
    wanted= false;
    // (where the bar was dragged to, in pixels of the document: not a
    // displacement from the last paint, which a step of the wheel on its
    // way made wrong; and never a wheel for the editor, as "scroll" is
    // when the graphics take the wheel)
    int x= (int) (want_x / ren->pixel), y= (int) (-want_y / ren->pixel);
    if (want_x == ax && want_y == ay) return;
    asked= true;
    core_say ("bar " + std::to_string (view) + " " + std::to_string (x) + " " +
              std::to_string (y));
    core_say ("ping bar " + std::to_string (view));
  }

  // a paint of the core: the rectangle which changed
  // (bytes: how many pixels came with the numbers. The numbers are checked
  // against them and against the picture which could be made: a picture
  // which could not is one pixel, whatever was asked)
  void paint (const int32_t* n, const unsigned char* px, size_t bytes) {
    if (n[0] != view || n[1] != place) return; // for another place
    int w= n[2], h= n[3], x= n[4], y= n[5], dw= n[6], dh= n[7];
    if (w < 1 || h < 1 || w > 16384 || h > 16384 || dw < 1 || dh < 1 ||
        dw > w || dh > h || bytes < (size_t) 4 * dw * dh) return;
    fz_context* ctx= mupdf_context ();
    if (pix == NULL || w != fw || h != fh) {
      if (pix != NULL) fz_drop_pixmap (ctx, pix);
      pix= mupdf_new_pixmap (w, h);
      fz_clear_pixmap_with_value (ctx, pix, 0xff);
      fw= fz_pixmap_width (ctx, pix); fh= fz_pixmap_height (ctx, pix);
    }
    // (in 64 bits: x + dw could wrap in an int and pass)
    if (pix == NULL || x < 0 || y < 0 ||
        (int64_t) x + dw > fw || (int64_t) y + dh > fh) return;
    unsigned char* dst= fz_pixmap_samples (ctx, pix);
    ptrdiff_t stride= fz_pixmap_stride (ctx, pix);
    // a scroll: the pixels which were there are moved first, and the
    // paint has only what came into the view (tau_widget.cpp)
    int sx= n[14], sy= n[15];
    if ((sx != 0 || sy != 0) && 2 * abs (sx) < fw && 2 * abs (sy) < fh) {
      int mw= fw - abs (sx), from= std::max (0, -sx), to= std::max (0, sx);
      if (sy > 0)
        for (int row= fh - 1; row >= sy; row--)
          memmove (dst + (ptrdiff_t) row * stride + 4 * to,
                   dst + (ptrdiff_t) (row - sy) * stride + 4 * from, (size_t) 4 * mw);
      else
        for (int row= 0; row < fh + sy; row++)
          memmove (dst + (ptrdiff_t) row * stride + 4 * to,
                   dst + (ptrdiff_t) (row - sy) * stride + 4 * from, (size_t) 4 * mw);
    }
    for (int row= 0; row < dh; row++)
      memcpy (dst + (ptrdiff_t) (y + row) * stride + (ptrdiff_t) 4 * x,
              px + (size_t) 4 * row * dw, (size_t) 4 * dw);
    // A new picture on the same pixels at each paint: the renderers know a
    // picture by its number (the GPU one keeps a texture of it, and Vue
    // does not present a frame which draws what the last one drew), so a
    // picture whose pixels changed under it went on being shown as it
    // was: a selection which was dragged showed when the button came up
    frame= mupdf_picture (pix, 0, 0);
    ((mupdf_picture_rep*) frame->get_handle ())->opaque= true;
    if (dw == fw && dh == fh && fw > 8 && fh > 8) {
      // (a whole frame: what it has at its edges, for handle_repaint; the
      // margins in the row of the middle are as wide at both sides when
      // the page is in the middle of the view)
      const unsigned char* row= dst + (ptrdiff_t) (fh / 2) * stride;
      const unsigned char* last= row + 4 * (fw - 1);
      int lead= 0, trail= 0;
      while (lead < fw && !memcmp (row + 4 * lead, row, 3)) lead++;
      while (trail < fw && !memcmp (last - 4 * trail, last, 3)) trail++;
      centred= !memcmp (row, last, 3) && lead < fw && lead > 2 &&
               lead - trail <= 2 && trail - lead <= 2;
      side_color= rgb_color (last[0], last[1], last[2]);
      const unsigned char* low= dst + (ptrdiff_t) (fh - 1) * stride + 4 * (fw / 2);
      below_color= rgb_color (low[0], low[1], low[2]);
    }
    placed (n, w, h);
  }

  // after a paint: where the view is in the document, and the cursor
  void placed (const int32_t* n, int w, int h) {
    if (!embedded && ren != NULL) {
      // the extents of the document and where the view is in it
      // (the numbers of the core within what SI holds: some 2^20 pixels)
      auto fit= [] (int32_t v) { return v < -(1 << 20)? -(1 << 20): v > (1 << 20)? (1 << 20): v; };
      SI px= ren->pixel;
      SI nx= (SI) fit (n[10]) * px, ny= -(SI) fit (n[11]) * px;
      extents= rectangle (0, -(SI) max (fit (n[9]), h) * px, (SI) max (fit (n[8]), w) * px, 0);
      doc_w= fit (n[8]);
      ax= nx; ay= ny;
      // where the cursor is, for the input methods of the system, which
      // put their candidates there (update_text_input_area)
      cursor_pos= coord2 (ax + (SI) fit (n[12]) * px, ay - (SI) fit (n[13]) * px);
      cursor_moved= true;
      if (backing_pos.x1 != ax || backing_pos.x2 != ay) {
        // the core scrolled: the canvas goes where the frame is
        scroll_pos= coord2 (ax, ay);
        absolute_scroll= false;
        scroll_pending= true;
      }
    }
    invalidate_all ();
    needs_update ();
  }

  // The commands which draw a rectangle of the view (DLST, after "gpu 1":
  // see tau_host_dlist in tau_native.cpp and mupdf_record in mupdf_renderer.cpp), drawn on
  // the GPU into a texture of the view (vue_gpu.cpp), instead of pixels:
  // nothing is drawn by the core, and little goes through the pipe
  void commands (const int32_t* n, const unsigned char* body, size_t bytes) {
    if (n[0] != view || n[1] != place) return; // for another place
    int w= n[2], h= n[3], x= n[4], y= n[5], dw= n[6], dh= n[7];
    int nops= n[16], ngl= n[17], nim= n[18];
    if (w < 1 || h < 1 || w > 16384 || h > 16384 || dw < 0 || dh < 0 ||
        nops < 0 || ngl < 0 || nim < 0 ||
        (size_t) 4 * nops + ngl + nim != bytes) return;
    if (is_nil (gframe) || w != fw || h != fh) {
      gframe= gpu_backing_picture (w, h);
      fw= w; fh= h;
    }
    if (is_nil (gframe)) return;
    int sx= n[14], sy= n[15];
    if (sx != 0 || sy != 0) gpu_translate_picture (gframe, sx, sy);
    const int32_t* o= (const int32_t*) body;
    // the commands, in the pixels of the view (y down)
    renderer r= gpu_picture_renderer (gframe, std_shrinkf);
    if (r == NULL) return;
    SI P= r->pixel;
    auto col= [] (int v) { unsigned u= (unsigned) v;
      return rgb_color ((int) (u >> 24), (int) ((u >> 16) & 255), (int) ((u >> 8) & 255), (int) (u & 255)); };
    // (the clip of the region, and within it the clip which the commands
    // say: where the core's renderer was clipped, absolutely)
    int rx1= x, ry1= y, rx2= x + dw, ry2= y + dh;
    auto clip= [&] (int x1, int y1, int x2, int y2) {
      x1= std::max (x1, rx1); y1= std::max (y1, ry1);
      x2= std::max (x1, std::min (x2, rx2)); y2= std::max (y1, std::min (y2, ry2));
      r->set_clipping (x1 * P, -y2 * P, x2 * P, -y1 * P); };
    clip (rx1, ry1, rx2, ry2);
    // (the glyphs first, all in the atlas before the frame is drawn: see
    // gpu_place_coverage)
    for (int i= 0, k; i < nops; i += k) {
      int op= o[i];
      k= op == 3 ? 4 + 2 * o[i+1] : op == 4 ? 3 + 2 * o[i+1] :
         op == 1 ? 6 : op == 2 || op == 6 || op == 7 || op == 8 ? 5 :
         op == 5 ? 10 : op == 9 ? 7 : op == 10 ? 1 : 0;
      if (k <= 0 || i + k > nops) break;
      if (op == 2) {
        auto gs= glyph_size.find (o[i+1]);
        if (gs != glyph_size.end () && gs->second.first > 0)
          gpu_place_coverage (o[i+1], gs->second.first, gs->second.second,
                              (const unsigned char*) glyph_cov[o[i+1]].data ());
      }
    }
    for (int i= 0; i < nops;) {
      int op= o[i];
      if (op == 1 && i + 6 <= nops) {
        r->set_pencil (pencil (col (o[i+5])));
        r->fill (o[i+1] * P, -o[i+4] * P, o[i+3] * P, -o[i+2] * P);
        i += 6;
      }
      else if (op == 2 && i + 5 <= nops) {
        auto gs= glyph_size.find (o[i+1]);
        if (gs != glyph_size.end () && gs->second.first > 0)
          gpu_draw_coverage (r, o[i+1], gs->second.first, gs->second.second,
                             (const unsigned char*) glyph_cov[o[i+1]].data (),
                             o[i+2], o[i+3], col (o[i+4]));
        i += 5;
      }
      else if ((op == 3 || op == 4) && i + 3 <= nops) {
        bool line= (op == 3);
        int k= o[i+1], at= i + (line? 4: 3);
        if (k < 0 || at + 2 * k > nops) break;
        array<SI> xs (k), ys (k);
        for (int j= 0; j < k; j++) { xs[j]= o[at + 2*j] * P; ys[j]= -o[at + 2*j + 1] * P; }
        if (line) {
          r->set_pencil (pencil (col (o[i+3]), (o[i+2] * P) / 16));
          if (k == 2) r->line (xs[0], ys[0], xs[1], ys[1]);
          else r->lines (xs, ys);
        }
        else {
          r->set_pencil (pencil (col (o[i+2])));
          r->set_brush (brush (col (o[i+2])));
          r->polygon (xs, ys);
        }
        i= at + 2 * k;
      }
      else if (op == 5 && i + 10 <= nops) {
        r->set_pencil (pencil (col (o[i+8]), (o[i+7] * P) / 16));
        r->set_brush (brush (col (o[i+8])));
        SI ax1= o[i+1] * P, ay1= -o[i+4] * P, ax2= o[i+3] * P, ay2= -o[i+2] * P;
        if (o[i+9]) r->fill_arc (ax1, ay1, ax2, ay2, o[i+5], o[i+6]);
        else r->arc (ax1, ay1, ax2, ay2, o[i+5], o[i+6]);
        i += 10;
      }
      else if (op == 6 && i + 5 <= nops) {
        clip (o[i+1], o[i+2], o[i+3], o[i+4]);
        i += 5;
      }
      else if (op == 7 && i + 5 <= nops) {
        r->set_pencil (pencil (rgb_color (216, 216, 216)));
        r->fill (o[i+1] * P, -o[i+4] * P, o[i+3] * P, -o[i+2] * P);
        i += 5;
      }
      else if (op == 9 && i + 7 <= nops) {
        double m[6];
        for (int k= 0; k < 6; k++) { float v; memcpy (&v, &o[i+1+k], 4); m[k]= v; }
        gpu_push_matrix (r, m);
        i += 7;
      }
      else if (op == 10) {
        gpu_pop_matrix (r);
        i += 1;
      }
      else if (op == 8 && i + 5 <= nops) {
        auto pc= pictures.find (o[i+1]);
        if (pc != pictures.end ())
          r->draw_picture (pc->second, o[i+2] * P,
                           -(o[i+3] + pc->second->get_height ()) * P, o[i+4]);
        i += 5;
      }
      else break;
    }
    delete_renderer (r);
    frame= gframe;
    placed (n, w, h);
  }
};

// TAU_SHELL_EVAL: a command of Scheme for the core, once it draws (for
// the tests: a dialog to open); its pixels or its commands
static void
first_drawn () {
  static bool evaluated= false;
  if (evaluated) return;
  evaluated= true;
  if (getenv ("TAU_SHELL_EVAL") != NULL)
    core_say ("scheme " + escaped (getenv ("TAU_SHELL_EVAL")));
}

std::map<int, std::pair<int,int> > tau_view_rep::glyph_size;
std::map<int, std::string> tau_view_rep::glyph_cov;
std::map<int, picture> tau_view_rep::pictures;

// The glyphs and the pictures which a frame of commands names for the first
// time: kept whichever view it is for, even one which is not shown or a
// place which went (the core sends each once)
static void
learn_definitions (const int32_t* n, const unsigned char* body, size_t bytes) {
  int nops= n[16], ngl= n[17], nim= n[18];
  if (nops < 0 || ngl < 0 || nim < 0 || (size_t) 4 * nops + ngl + nim != bytes) return;
  std::map<int, std::pair<int,int> >& glyph_size= tau_view_rep::glyph_size;
  std::map<int, std::string>& glyph_cov= tau_view_rep::glyph_cov;
  std::map<int, picture>& pictures= tau_view_rep::pictures;
  const unsigned char* gl= body + (size_t) 4 * nops;
  const unsigned char* im= gl + ngl;
  auto get= [] (const unsigned char* p) { int32_t v; memcpy (&v, p, 4); return (int) v; };
  // the glyphs and the pictures which come for the first time
  for (size_t p= 0; p + 12 <= (size_t) ngl;) {
    int id= get (gl + p), gw= get (gl + p + 4), gh= get (gl + p + 8);
    p += 12;
    if (gw < 0 || gh < 0 || p + (size_t) gw * gh > (size_t) ngl) break;
    glyph_size[id]= std::make_pair (gw, gh);
    glyph_cov[id]= std::string ((const char*) gl + p, (size_t) gw * gh);
    p += (size_t) gw * gh;
  }
  fz_context* ctx= mupdf_context ();
  for (size_t p= 0; p + 12 <= (size_t) nim;) {
    int id= get (im + p), pw2= get (im + p + 4), ph2= get (im + p + 8);
    p += 12;
    if (pw2 <= 0 || ph2 <= 0 || p + (size_t) 4 * pw2 * ph2 > (size_t) nim) break;
    fz_pixmap* pm= mupdf_new_pixmap (pw2, ph2);
    if (pm != NULL) {
      unsigned char* d= fz_pixmap_samples (ctx, pm);
      ptrdiff_t st= fz_pixmap_stride (ctx, pm);
      const unsigned char* src= im + p;
      for (int j= 0; j < ph2; j++)
        for (int i= 0; i < pw2; i++) {
          const unsigned char* q= src + 4 * ((size_t) j * pw2 + i);
          unsigned char* t= d + (ptrdiff_t) j * st + 4 * i;
          int a= q[3]; // (premultiplied, as MuPDF keeps them)
          t[0]= (unsigned char) (q[0] * a / 255); t[1]= (unsigned char) (q[1] * a / 255);
          t[2]= (unsigned char) (q[2] * a / 255); t[3]= (unsigned char) a;
        }
      pictures[id]= mupdf_picture (pm, 0, 0);
      fz_drop_pixmap (ctx, pm);
    }
    p += (size_t) 4 * pw2 * ph2;
  }
}

static tau_view_rep*
view_canvas (int view) {
  auto it= views.find (view);
  return it == views.end () || it->second.empty ()? NULL: it->second.back ();
}

static void
view_add (int view, tau_view_rep* v) {
  views[view].push_back (v);
}

static void
view_remove (int view, tau_view_rep* v) {
  auto it= views.find (view);
  if (it == views.end ()) return;
  std::vector<tau_view_rep*>& l= it->second;
  bool last= !l.empty () && l.back () == v;
  l.erase (std::remove (l.begin (), l.end (), v), l.end ());
  if (l.empty ()) { views.erase (it); return; }
  // (the canvas before it has the view again: the core is told its size)
  if (last) l.back ()->say_place ();
}

/******************************************************************************
* The views for the rest of the shell
******************************************************************************/

widget
shell_view_new (int view, bool embedded, bool input, SI hw, SI hh) {
  return widget (tm_new<tau_view_rep> (view, embedded, input, hw, hh));
}

tau_view_rep*
shell_view_of (widget w) {
  if (is_nil (w)) return NULL;
  return dynamic_cast<tau_view_rep*> (w.rep);
}

int shell_view_serial (tau_view_rep* v) { return v->serial; }
int shell_view_number (tau_view_rep* v) { return v->view; }
void shell_view_set (tau_view_rep* v, int view) { v->set_view (view); }
bool shell_view_placed (tau_view_rep* v) { return v->win != NULL; }

void
shell_view_frame (core_frame& f) {
  static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
  if (!strcmp (f.tag, "VIEW")) {
    // a view which is hidden: no more keys for it (the view which the
    // place shows now follows, or came already)
    int view= 0, window= 0;
    char what[16]= "shown";
    sscanf (std::string (f.body.begin (), f.body.end ()).c_str (), "%d %d %15s",
            &view, &window, what);
    tau_view_rep* v= view_canvas (view);
    if (!strcmp (what, "hidden") && v != NULL && v->view == view) v->set_view (0);
  }
  else if (!strcmp (f.tag, "PANT") && f.body.size () >= PANT_HEAD) {
    int32_t n[16];
    memcpy (n, f.body.data (), PANT_HEAD);
    tau_view_rep* v= view_canvas (n[0]);
    if (debug)
      fprintf (stderr, "tau_shell] PANT view %d place %d size %dx%d rect %d,%d %dx%d scroll %d,%d of %dx%d%s\n",
               n[0], n[1], n[2], n[3], n[4], n[5], n[6], n[7], n[10], n[11], n[8], n[9],
               v == NULL? " (no canvas)": (n[1] != v->place? " (another place)": ""));
    if (v != NULL) v->paint (n, f.body.data () + PANT_HEAD, f.body.size () - PANT_HEAD);
    first_drawn ();
  }
  else if (!strcmp (f.tag, "DLST") && f.body.size () >= 76) {
    int32_t n[19];
    memcpy (n, f.body.data (), 76);
    learn_definitions (n, (const unsigned char*) f.body.data () + 76, f.body.size () - 76);
    tau_view_rep* v= view_canvas (n[0]);
    if (debug)
      fprintf (stderr, "tau_shell] DLST view %d place %d size %dx%d rect %d,%d %dx%d scroll %d,%d of %dx%d, %d commands\n",
               n[0], n[1], n[2], n[3], n[4], n[5], n[6], n[7], n[10], n[11], n[8], n[9], n[16]);
    if (v != NULL) v->commands (n, (const unsigned char*) f.body.data () + 76, f.body.size () - 76);
    first_drawn ();
  }
  else if (!strcmp (f.tag, "PONG")) {
    // ("wheel <view>", "move <view>"...: see tau_view_rep)
    char what[16]; int view= 0;
    if (sscanf (std::string (f.body.begin (), f.body.end ()).c_str (), "%15s %d", what, &view) == 2) {
      tau_view_rep* v= view_canvas (view);
      if (v != NULL) v->done (what);
    }
  }
}

#endif // TAU_SHELL
