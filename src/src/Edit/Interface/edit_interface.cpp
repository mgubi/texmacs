
/******************************************************************************
* MODULE     : edit_interface.cpp
* DESCRIPTION: interface between the editor and the window manager
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "Interface/edit_interface.hpp"
#include "file.hpp"
#include "convert.hpp"
#include "server.hpp"
#include "tm_window.hpp"
#include "Metafont/tex_files.hpp"
#include "data_cache.hpp"
#include "drd_std.hpp"
#include "drd_mode.hpp"
#include "message.hpp"
#include "tree_traverse.hpp"
#include "tree_search.hpp"
#include "boot.hpp"
#ifdef EXPERIMENTAL
#include "../../Style/Evaluate/evaluate_main.hpp"
#endif
#include "gui.hpp" // for gui_interrupted
#include "iterator.hpp"
#include <unordered_map>

extern void (*env_next_prog)(void);
extern void set_snap_mode (tree t);
extern void set_snap_distance (SI d);

/*static*/ string
MODE_LANGUAGE (string mode) {
  if (mode == "text") return LANGUAGE;
  else if (mode == "math") return MATH_LANGUAGE;
  else if (mode == "prog") return PROG_LANGUAGE;
  else if (mode == "src") return LANGUAGE;
  std_error << "Invalid mode " << mode << ", assuming text mode instead\n";
  return LANGUAGE;
}

/******************************************************************************
* Main edit_interface routines
******************************************************************************/

static double
get_zoom (editor_rep* ed, tm_buffer buf) {
  if (!is_nil (buf) && buf->data->init->contains ("no-zoom"))
    return as_double (buf->data->init [ZOOM_FACTOR]);
  else return retina_zoom * ed->sv->get_default_zoom_factor ();
}

edit_interface_rep::edit_interface_rep ():
  editor_rep (), // NOTE: ignored by the compiler, but suppresses warning
  env_change (0),
  last_change (texmacs_time()), last_update (last_change-1),
  last_event (texmacs_time()),
  anim_next (1.0e12),
  full_screen (false), got_focus (false),
  sh_s (""), sh_mark (0),
  pre_edit_skip (false), pre_edit_acc (""),
  pre_edit_s (""), pre_edit_mark (0),
  popup_win (),
  message_l (""), message_r (""), last_l (""), last_r (""),
  zoomf (get_zoom (this, buf)),
  magf (zoomf / std_shrinkf),
  pixel ((SI) tm_round ((std_shrinkf * PIXEL) / zoomf)),
  zpixel (max ((SI) tm_round (std_shrinkf * PIXEL), pixel)),
  zoom_time (0), zoom_waiting (false), zoom_shown (0),
  zoom_anchor (), zoom_anchor_dx (0), zoom_anchor_dy (0),
  copy_always (),
  last_x (0), last_y (0), last_t (0),
  last_scx (0), last_scy (0), tooltip_tp (), tooltip_focus (false),
  tremble_count (0), tremble_right (false),
  table_selection (false), mouse_adjusting (false),
  oc (0, 0), temp_invalid_cursor (false),
  shadow (NULL), stored (NULL),
  cur_sb (2), cur_wb (2)
{
  input_mode= INPUT_NORMAL;
  last_overflow= 0;
  gui_root_extents (cur_wx, cur_wy);
}

static void forget_full_typesets (const void* ed);

edit_interface_rep::~edit_interface_rep () {
  forget_full_typesets (this);
  if (shadow != NULL) tm_delete (shadow);
  if (stored != NULL) tm_delete (stored);
  shadow = NULL;
  stored = NULL;
}

edit_interface_rep::operator tree () {
  return tuple ("editor", as_string (get_name ()));
}

void
edit_interface_rep::suspend () {
  //cout << "Suspend " << buf->buf->name << LF;
  if (got_focus) {
    interrupt_shortcut ();
    set_message ("", "", false);
  }
  got_focus= false;
  env_change= env_change & (~THE_FREEZE);
  notify_change (THE_FOCUS);
  if (shadow != NULL) tm_delete (shadow);
  if (stored != NULL) tm_delete (stored);
  shadow = NULL;
  stored = NULL;
}

void
edit_interface_rep::resume () {
  //cout << "Resume " << buf->buf->name << LF;
  got_focus= true;
  SERVER (menu_main ("(horizontal (link texmacs-menu))"));
  SERVER (menu_icons (0, "(horizontal (link texmacs-main-icons))"));
  SERVER (menu_icons (1, "(horizontal (link texmacs-mode-icons))"));
  SERVER (menu_icons (2, "(horizontal (link texmacs-focus-icons))"));
  SERVER (menu_icons (3, "(horizontal (link texmacs-extra-icons))"));
  array<url> a= buffer_to_windows (buf->buf->name);
  if (N(a) > 0) {
    string win = "(string->url \"" * as_string (a[0]) * "\")";
    string ldyn= "(dynamic (texmacs-left-tools " * win * "))";
    string rdyn= "(dynamic (texmacs-side-tools " * win * "))";
    string bdyn= "(dynamic (texmacs-bottom-tools " * win * "))";
    string xdyn= "(dynamic (texmacs-extra-tools " * win * "))";
    SERVER (side_tools (1, "(vertical " * ldyn * ")"));
    SERVER (side_tools (0, "(vertical " * rdyn * ")"));
    SERVER (bottom_tools (0, "(vertical " * bdyn * ")"));
    SERVER (bottom_tools (1, "(vertical " * xdyn * ")"));
  }
  cur_sb= 2;
  env_change= env_change & (~THE_FREEZE);
  notify_change (THE_FOCUS + THE_EXTENTS);
  drd_info old_drd= the_drd;
  the_drd= drd;
  path new_tp= make_cursor_accessible (tp, true);
  if (new_tp != tp) {
    notify_change (THE_CURSOR);
    tp= new_tp;
  }
  the_drd= old_drd;
  if (!headless_mode)
    invalidate_all ();
}

void
edit_interface_rep::keyboard_focus_on (string field) {
  array<url> a= buffer_to_windows (buf->buf->name);
  if (N(a) >= 1) {
    tm_window win= concrete_window (a[0]);
    send_keyboard_focus_on (win->wid, field);
  }
}

void box_broadcast (string msg);

void
edit_interface_rep::broadcast_message (string message) {
  rectangles rs;
  eb->broadcast (message, rs);
  if (N(rs) != 0) invalidate (rs);
  box_broadcast (message);
}

/******************************************************************************
* Routines for dealing with shrinked coordinates
******************************************************************************/

int
edit_interface_rep::get_pixel_size () {
  return pixel;
}

void
edit_interface_rep::set_zoom_factor (double zoom) {
  zoomf = zoom;
  magf  = zoomf / std_shrinkf;
  pixel = (SI) tm_round ((std_shrinkf * PIXEL) / zoomf);
  zpixel= max ((SI) tm_round (std_shrinkf * PIXEL), pixel);
}

void
edit_interface_rep::invalidate (SI x1, SI y1, SI x2, SI y2) {
  send_invalidate (this, (SI) floor (x1*magf), (SI) floor (y1*magf),
                         (SI) ceil  (x2*magf), (SI) ceil  (y2*magf));
}

void
edit_interface_rep::invalidate (rectangles rs) {
  while (!is_nil (rs)) {
    invalidate (rs->item->x1-pixel, rs->item->y1-pixel,
                rs->item->x2+pixel, rs->item->y2+pixel);
    rs= rs->next;
  }
}

void
edit_interface_rep::invalidate_all () {
  send_invalidate_all (this);
}

rectangle
edit_interface_rep::visible_part () {
  // the part of the document on the screen (animations elsewhere are
  // neither advanced nor repainted)
  update_visible ();
  SI m= 16 * pixel;
  return rectangle (vx1 - m, vy1 - m, vx2 + m, vy2 + m);
}

void
edit_interface_rep::update_visible () {
  SERVER (get_visible (vx1, vy1, vx2, vy2));
  vx1= (SI) (vx1 / magf); vy1= (SI) (vy1 / magf);
  vx2= (SI) (vx2 / magf); vy2= (SI) (vy2 / magf);
}

SI
edit_interface_rep::get_visible_width () {
  update_visible ();
  return vx2 - vx1;
}

SI
edit_interface_rep::get_visible_height () {
  update_visible ();
  return vy2 - vy1;
}

#ifdef QTTEXMACS
#include <QApplication>
#include <QStyle>
static SI
scrollbar_width () {
  // no QApplication, hence no style, under -headless (#923)
  if (headless_mode) return 20 * PIXEL;
  return (qApp->style()->pixelMetric (QStyle::PM_ScrollBarExtent) + 2) * PIXEL;
}
#else
static SI
scrollbar_width () {
  return 20 * PIXEL;
}
#endif

SI
edit_interface_rep::get_window_width () {
  SI w, h;
  widget me= ::get_canvas (widget (cvw));
  ::get_size (me, w, h);
  bool sb= (get_init_string (SCROLL_BARS) != "false");
  if (full_screen) {
    string medium= get_init_string (PAGE_MEDIUM);
    if (medium == "automatic" || medium == "beamer") sb= false;
  }
  if (sb) w -= scrollbar_width ();
#if defined(QTTEXMACS) && !defined(Q_OS_MAC) && (QT_VERSION < 0x050000)
  w= (SI) (w / retina_zoom);
#endif
  return w;
}

SI
edit_interface_rep::get_window_height () {
  SI w, h;
  widget me= ::get_canvas (widget (cvw));
  ::get_size (me, w, h);
#if defined(QTTEXMACS) && !defined(Q_OS_MAC) && (QT_VERSION < 0x050000)
  h= (SI) (h / retina_zoom);
#endif
  return h;
}

SI
edit_interface_rep::get_window_x () {
  SI wx, wy;
  ::get_position (get_window (this), wx, wy);
  return wx;
}

SI
edit_interface_rep::get_window_y () {
  SI wx, wy;
  ::get_position (get_window (this), wx, wy);
  return wy;
}

SI
edit_interface_rep::get_canvas_x () {
  SI ox, oy;
  widget me= ::get_canvas (widget (cvw));
  ::get_position (me, ox, oy);
  return ox;
}

SI
edit_interface_rep::get_canvas_y () {
  SI ox, oy;
  widget me= ::get_canvas (widget (cvw));
  ::get_position (me, ox, oy);
  return oy;
}

SI
edit_interface_rep::get_scroll_x () {
  SI scx, scy;
  SERVER (scroll_where (scx, scy));
  scx= (SI) (scx / magf);
  scy= (SI) (scy / magf);
  return scx;
}

SI
edit_interface_rep::get_scroll_y () {
  SI scx, scy;
  SERVER (scroll_where (scx, scy));
  scx= (SI) (scx / magf);
  scy= (SI) (scy / magf);
  return scy;
}

void
edit_interface_rep::scroll_to (SI x, SI y) {
  stored_rects= rectangles ();
  copy_always = rectangles ();
  SERVER (scroll_to ((SI) (x * magf), ((SI) (y * magf))));
}

SI
edit_interface_rep::get_cursor_x () {
  cursor cu= get_cursor ();
  return cu->ox;
}

SI
edit_interface_rep::get_cursor_y () {
  cursor cu= get_cursor ();
  return cu->oy;
}

void
edit_interface_rep::set_extents (SI x1, SI y1, SI x2, SI y2) {
  stored_rects= rectangles ();
  copy_always = rectangles ();
  SERVER (set_extents ((SI) floor (x1*magf), (SI) floor (y1*magf),
                       (SI) ceil  (x2*magf), (SI) ceil  (y2*magf)));
}

/******************************************************************************
* Scroll so as to make the cursor and the selection visible
******************************************************************************/

static SI absval (SI x) { return max (x, -x); }

void
edit_interface_rep::cursor_visible () {
  path sp= find_innermost_scroll (eb, tp);
  cursor cu= get_cursor ();
  if (is_nil (sp)) {
    update_visible ();
    cu->y1 -= 2*pixel; cu->y2 += 2*pixel;
    bool must_update=
      (cu->ox+ ((SI) (cu->y1 * cu->slope)) <  vx1) ||
      (cu->ox+ ((SI) (cu->y2 * cu->slope)) >= vx2) ||
      (cu->oy+ cu->y1 <  vy1) ||
      (cu->oy+ cu->y2 >= vy2);

    if (get_user_preference ("snap to pages", "off") == "on") {
      box pages= eb[0];
      if (N(pages) > 1) {
        SI vw= vx2 - vx1, vh= vy2 - vy1;
        for (int i=0; i<N(pages); i++) {
          SI scx, scy;
          SERVER (scroll_where (scx, scy));
          scx= (SI) (scx / magf);
          scy= (SI) (scy / magf);
          SI x1= eb->sy(0)+ pages->sx1 (i);
          SI x2= eb->sy(0)+ pages->sx2 (i);
          SI y1= eb->sy(0)+ pages->sy1 (i);
          SI y2= eb->sy(0)+ pages->sy2 (i);
          SI pw= x2 - x1, ph= y2 - y1;
          if (cu->ox >= x1 && x2 > cu->ox &&
              cu->oy >= y1 && y2 > cu->oy &&
              5*vw > 3*pw && 5*vh > 3*ph) {
            if (!must_update) {
              SI d= 5*pixel;
              if (pw >= vw) {
                if (vx1 > x1 + d && absval (x2 - vx2) > d) must_update= true;
                if (x2 > vx2 + d && absval (x1 - vx1) > d) must_update= true;
              }
              else if (vx1 > x1 + d || x2 > vx2 + d) must_update= true;
              if (ph >= vh) {
                if (vy1 > y1 + d && absval (y2 - vy2) > d) must_update= true;
                if (y2 > vy2 + d && absval (y1 - vy1) > d) must_update= true;
              }
              else if (vy1 > y1 + d || y2 > vy2 + d) must_update= true;
            }
            if (must_update) {
              //cout << "Cursor on page " << i << LF;
              //cout << "Visual " << vx1/PIXEL << ", " << vy1/PIXEL
              //     << "; " << vx2/PIXEL << ", " << vy2/PIXEL << LF;
              //cout << "Page " << x1/PIXEL << ", " << y1/PIXEL
              //     << "; " << x2/PIXEL << ", " << y2/PIXEL << LF;
              SI mx= (x1 + x2) >> 1, my= (y1 + y2) >> 1;
              if (pw >= vw) {
                if (cu->ox > mx) mx= x2 - ((vx2 - vx1) >> 1);
                else             mx= x1 + ((vx2 - vx1) >> 1);
              }
              if (ph >= vh) {
                if (cu->oy > my) my= y2 - ((vy2 - vy1) >> 1);
                else             my= y1 + ((vy2 - vy1) >> 1);
              }
              scroll_to (mx, my);
              send_invalidate_all (this);
              return;
            }
          }
        }
      }
    }

    if (must_update) {
      scroll_to (cu->ox, cu->oy);
      send_invalidate_all (this);
    }
  }
  else {
    SI x, y, sx, sy;
    rectangle outer, inner;
    find_canvas_info (eb, sp, x, y, sx, sy, outer, inner);
    if ((cu->ox+ ((SI) (cu->y1 * cu->slope)) < x + outer->x1) ||
        (cu->ox+ ((SI) (cu->y2 * cu->slope)) > x + outer->x2))
      {
        SI tx= inner->x2 - inner->x1;
        SI cx= outer->x2 - outer->x1;
        if (tx > cx) {
          SI outer_cx= cu->ox - x;
          SI inner_cx= outer_cx - sx;
          SI dx= inner_cx - inner->x1;
          double p= 100.0 * ((double) (dx - (cx>>1))) / ((double) (tx-cx));
          p= max (min (p, 100.0), 0.0);
          tree old_xt= eb[path_up (sp)]->get_info ("scroll-x");
          tree new_xt= as_string (p) * "%";
          if (new_xt != old_xt && is_accessible (obtain_ip (old_xt))) {
            object fun= symbol_object ("tree-set");
            object cmd= list_object (fun, old_xt, new_xt);
            exec_delayed (scheme_cmd (cmd));
            temp_invalid_cursor= true;
          }
        }
      }
    if ((cu->oy+ cu->y1 < y + outer->y1) ||
        (cu->oy+ cu->y2 > y + outer->y2))
      {
        SI ty= inner->y2 - inner->y1;
        SI cy= outer->y2 - outer->y1;
        if (ty > cy) {
          SI outer_cy= cu->oy + ((cu->y1 + cu->y2) >> 1) - y;
          SI inner_cy= outer_cy - sy;
          SI dy= inner_cy - inner->y1;
          double p= 100.0 * ((double) (dy - (cy>>1))) / ((double) (ty-cy));
          p= max (min (p, 100.0), 0.0);
          tree old_yt= eb[path_up (sp)]->get_info ("scroll-y");
          tree new_yt= as_string (p) * "%";
          if (new_yt != old_yt && is_accessible (obtain_ip (old_yt))) {
            object fun= symbol_object ("tree-set");
            object cmd= list_object (fun, old_yt, new_yt);
            exec_delayed (scheme_cmd (cmd));
            temp_invalid_cursor= true;
          }
        }
      }
  }
}

void
edit_interface_rep::selection_visible () {
  update_visible ();
  if ((vx2 - vx1 <= 80*pixel) || (vy2 - vy1 <= 80*pixel)) return;

  SI extra= (cur_sb == 1? 20 * pixel: 0);
  /*
  bool scroll_x= (end_x < vx1 + extra) || (end_x >= vx2 - extra);
  bool scroll_y= (end_y < vy1 + extra) || (end_y >= vy2 - extra);
  if (scroll_x || scroll_y) {
    SI new_x = (scroll_x)? end_x : (vx1+vx2)/2;
    SI new_y = (scroll_y)? end_y : (vy1+vy2)/2;
  */
  // trying a "proportional" scroll 
  SI mx = max (-end_x + vx1 + extra, max (end_x - vx2 + extra, 0));
  SI my = max (-end_y + vy1 + extra, max (end_y - vy2 + extra, 0));

  if ((mx>0) || (my>0)) {
    SI vxc = (vx1+vx2)/2, dx = end_x - vxc;
    SI vyc = (vy1+vy2)/2, dy = end_y - vyc;
    SI new_x = vxc+ ((extra)? (mx*dx)/extra: dx);
    SI new_y = vyc+ ((extra)? (my*dy)/extra: dy);
    //end change
    scroll_to (new_x, new_y);
    send_invalidate_all (this);
    SI old_vx1= vx1, old_vy1= vy1;
    update_visible ();
    end_x += vx1- old_vx1;
    end_y += vy1- old_vy1;
  }
}

/******************************************************************************
* Computation of environment rectangles
******************************************************************************/

static bool
is_graphical (tree t) {
  return
    is_func (t, _POINT) ||
    is_func (t, LINE) || is_func (t, CLINE) ||
    is_func (t, ARC) || is_func (t, CARC) ||
    is_func (t, SPLINE) || is_func (t, CSPLINE) ||
    is_func (t, BEZIER) || is_func (t, CBEZIER) ||
    is_func (t, SMOOTH) || is_func (t, CSMOOTH) ||
    is_func (t, PENSCRIPT) || is_func (t, CALLIGRAPHY);
}

static void
correct_adjacent (rectangles& rs1, rectangles& rs2) {
  if (N(rs1) != 1 || N(rs2) != 1) return;
  SI bot1= rs1->item->y1;
  SI top2= rs2->item->y2;
  if (rs1->item->y1 <= rs2->item->y1) {
    //cout << "Discard " << rs1->item->y1 << ", " << rs2->item->y1 << "\n";
    return;
  }
  if (rs1->item->y2 <= rs2->item->y2) {
    //cout << "Discard " << rs1->item->y2 << ", " << rs2->item->y2 << "\n";
    return;
  }
  SI mid= (bot1 + top2) >> 1;
  rs1->item->y1= mid;
  rs2->item->y2= mid;
}

void
edit_interface_rep::compute_env_rects (path p, rectangles& rs, bool recurse) {
  if (p == rp) return;
  tree pt= subtree (et, path_up (p));
  tree st= subtree (et, p);
  if ((is_func (st, TABLE) || is_func (st, SUBTABLE)) &&
      recurse && get_preference ("show table cells") == "on") {
    rectangles rl;
    for (int i=0; i<N(st); i++) {
      if (is_func (st[i], ROW))
        for (int j=0; j<N(st[i]); j++) {
          selection sel= eb->find_check_selection (p*i*j*0, p*i*j*1);
          // NOTE: cells covered by a joined cell are not typeset
          if (!sel->valid) continue;
          rectangles rsel= copy (thicken (sel->rs, 0, 2 * pixel));
          if (i > 0 && is_func (st[i-1], ROW) && j < N(st[i-1])) {
            selection bis= eb->find_check_selection (p*(i-1)*j*0, p*(i-1)*j*1);
            rectangles rbis= copy (thicken (bis->rs, 0, 2 * pixel));
            if (bis->valid) correct_adjacent (rbis, rsel);
          }
          if (i+1 < N(st) && is_func (st[i+1], ROW) && j < N(st[i+1])) {
            selection bis= eb->find_check_selection (p*(i+1)*j*0, p*(i+1)*j*1);
            rectangles rbis= copy (thicken (bis->rs, 0, 2 * pixel));
            if (bis->valid) correct_adjacent (rsel, rbis);
          }
          rectangles selp= thicken (rsel,  pixel/2,  pixel/2);
          rectangles selm= thicken (rsel, -pixel/2, -pixel/2);
          rl << simplify (::correct (selp - selm));
        }
    }
    rs << simplify (rl);
    if (recurse) compute_env_rects (path_up (p), rs, recurse);
  }
  else if (is_atomic (st) ||
           drd->is_child_enforcing (st) ||
           //is_document (st) || is_concat (st) ||
           is_func (st, TABLE) || is_func (st, SUBTABLE) ||
           is_func (st, ROW) || is_func (st, TFORMAT) ||
           is_graphical (st) ||
           (is_func (st, WITH) && is_graphical (st[N(st)-1])) ||
           (is_func (st, WITH) && is_graphical_text (st[N(st)-1])) ||
           (is_func (pt, GRAPHICS) &&
            (is_compound (st, "anim-edit") ||
             is_compound (st, "anim-static") ||
             is_compound (st, "anim-dynamic"))) ||
           is_compound (st, "shared", 3) ||
           (is_compound (st, "math", 1) &&
            is_compound (subtree (et, path_up (p)), "input")))
    compute_env_rects (path_up (p), rs, recurse);
  else {
    int new_mode= DRD_ACCESS_NORMAL;
    if (get_init_string (MODE) == "src") new_mode= DRD_ACCESS_SOURCE;
    int old_mode= set_access_mode (new_mode);
    tree st= subtree (et, p);
    if (is_accessible_cursor (et, p * right_index (st)) || in_source ()) {
      bool right;
      path p1= p * 0, p2= p * 1, q1, q2;
      if (is_script (subtree (et, p), right) ||
          is_func (st, TEXT_AT) ||
          is_func (st, MATH_AT))
        {
          p1= start (et, p * 0);
          p2= end   (et, p * 0);
        }
      if (is_func (st, CELL)) { q1= p1; q2= p2; }
      else selection_correct (p1, p2, q1, q2);
      selection sel= eb->find_check_selection (q1, q2);
      if (N(focus_get ()) >= N(p))
        if (!recurse || get_preference ("show full context") == "on")
          rs << outlines (sel->rs, pixel);
    }
    set_access_mode (old_mode);
    if (recurse || N(rs) == 0)
      compute_env_rects (path_up (p), rs, recurse);
  }
}

/******************************************************************************
* Typesetting loops made visible (#621)
******************************************************************************/

// The whole document typeset again at update after update, without any
// input, for seconds, is a loop (as #620: the editor of the console was
// typeset again at each update). A warning, once for each editor, says
// which document, and what changed in its initial environment.
struct full_typesets {
  time_t event= 0;      // the last input when the series began
  time_t first= 0;      // the first full typesetting of the series
  time_t last= 0;       // and the last one
  int    n= 0;          // their number
  bool   told= false;
  hashmap<string,tree> env;  // the initial environment at the last one
  string changed;       // the last change of it in the series
  array<string> sizes;  // the canvas sizes and zooms seen in the series
};
static std::unordered_map<const void*, full_typesets> the_full_typesets;

static void
forget_full_typesets (const void* ed) {
  the_full_typesets.erase (ed);
}

static string
init_changes (hashmap<string,tree> old_env, hashmap<string,tree> new_env) {
  string r;
  int n= 0;
  iterator<string> it= iterate (new_env);
  while (it->busy ()) {
    string var= it->next ();
    tree old_val= old_env->contains (var)? old_env[var]: tree ("(none)");
    if (old_val == new_env[var]) continue;
    if (n++ < 6)
      r << (N(r) == 0? "": ", ") << var << " " << tree_to_scheme (old_val)
        << " -> " << tree_to_scheme (new_env[var]);
  }
  it= iterate (old_env);
  while (it->busy ()) {
    string var= it->next ();
    if (new_env->contains (var)) continue;
    if (n++ < 6) r << (N(r) == 0? "": ", ") << var << " removed";
  }
  if (n > 6) r << ", ...";
  return r;
}

// whether the initial environment changed in the variables which follow
// the size of the canvas and the zoom only (or not at all)
static bool
only_size_changes (hashmap<string,tree> old_env, hashmap<string,tree> new_env) {
  iterator<string> it= iterate (new_env);
  while (it->busy ()) {
    string var= it->next ();
    if (old_env->contains (var) && old_env[var] == new_env[var]) continue;
    if (!starts (var, "page-screen-") && var != ZOOM_FACTOR) return false;
  }
  it= iterate (old_env);
  while (it->busy ()) {
    string var= it->next ();
    if (!new_env->contains (var) &&
        !starts (var, "page-screen-") && var != ZOOM_FACTOR) return false;
  }
  return true;
}

static void
watch_full_typesets (const void* ed, url name, time_t last_event,
                     hashmap<string,tree> init, SI wx, SI wy, double zoom) {
  full_typesets& f= the_full_typesets[ed];
  if (f.told) return;
  time_t now= texmacs_time ();
  // (a copy: the editor changes its environment in place)
  hashmap<string,tree> env;
  iterator<string> it= iterate (init);
  while (it->busy ()) { string var= it->next (); env (var)= init[var]; }
  // a canvas size or a zoom not seen yet in the series, with the variables
  // which follow them only, is a resize or a zoom without input events (a
  // live resize of the window, a pinch, a zoom by a script): a new series.
  // A loop comes back to the sizes it had (#620: two sizes in turn)
  string size= as_string (wx) * "x" * as_string (wy) * "@" * as_string (zoom);
  bool new_size= f.n > 0 && !contains (size, f.sizes) &&
                 only_size_changes (f.env, env);
  if (f.n == 0 || f.event != last_event || now - f.last > 1000) {
    f.event= last_event; f.first= now; f.n= 0; f.changed= "";
    f.sizes= array<string> ();
  }
  else if (new_size) {
    // (the sizes seen are kept: a loop between sizes is still counted)
    f.first= now; f.n= 0; f.changed= "";
  }
  else {
    string c= init_changes (f.env, env);
    if (N(c) > 0) f.changed= c;
  }
  if (!contains (size, f.sizes)) {
    if (N(f.sizes) >= 64) f.sizes= range (f.sizes, 1, N(f.sizes));
    f.sizes << size;
  }
  f.n++; f.last= now; f.env= env;
  if (f.n < 20 || now - f.first < 5000) return;
  f.told= true;
  std_warning << "the document " << name << " was typeset again from "
              << "scratch " << f.n << " times in " << (now - f.first)
              << " ms without any input: a loop? ("
              << (N(f.changed) == 0? string ("its initial environment did "
                                             "not change"): f.changed)
              << "; canvas " << (wx / PIXEL) << "x" << (wy / PIXEL)
              << ", zoom " << zoom << ")" << LF;
}

/******************************************************************************
* handling changes
******************************************************************************/

void
edit_interface_rep::notify_change (int env_set, int env_unset) {
  env_change= (env_change | env_set) & (~env_unset);
  // the environments kept for get-env (cur, typeset_exec_until) were
  // computed from the tree as it was: dropped at once after an edit, not
  // only by apply_changes, which does not run without a window (headless)
  // nor between the edits and the get-env of one command (#924). They are
  // computed again from pre, which set_pre also drops them for. A change of
  // the initial environment (init-env) does not make pre again: get-env
  // sees it only after typeset_invalidate_all (update-current-buffer, or
  // apply_changes, which calls it)
  if ((env_set & (THE_TREE | THE_ENVIRONMENT)) != 0)
    typeset_invalidate_env ();
  needs_update ();
  if ((env_set & (THE_TREE | THE_SELECTION | THE_CURSOR)) != 0)
    manual_focus_set (path (), (env_set & THE_TREE) != 0);
}

bool
edit_interface_rep::has_changed (int question) {
  return (env_change & question) != 0;
}

int
edit_interface_rep::idle_time (int event_type) {
  if (env_change == 0 &&
      got_focus &&
      (!query_invalid (this)) &&
      (!check_event (event_type)))
    return texmacs_time () - last_change;
  else return 0;
}

int
edit_interface_rep::change_time () {
  return last_change;
}

// (the times of an update of the menus, the icon bars and the tools, which
// follows every edit after a sixth of a second: TEXMACS_EDIT_PROFILE)
struct menus_profile {
  double t0, t;
  string parts;
  menus_profile (): t0 (edit_profile.on ? edit_profile_now () : 0), t (t0) {}
  void done (const char* what) {
    if (!edit_profile.on) return;
    double now= edit_profile_now ();
    parts << (N(parts) == 0 ? "" : ", ") << what << " "
          << as_string (floor ((now - t) * 100 + 0.5) / 100);
    t= now;
  }
  ~menus_profile () {
    if (edit_profile.on)
      cout << "edit-profile menus: " << edit_profile_now () - t0 << " ms ("
           << parts << ")" << LF; }
};

void
edit_interface_rep::update_menus () {
  menus_profile prof;
  SERVER (menu_main ("(horizontal (link texmacs-menu))"));
  prof.done ("menu bar");
  SERVER (menu_icons (0, "(horizontal (link texmacs-main-icons))"));
  prof.done ("main icons");
  SERVER (menu_icons (1, "(horizontal (link texmacs-mode-icons))"));
  prof.done ("mode icons");
  SERVER (menu_icons (2, "(horizontal (link texmacs-focus-icons))"));
  prof.done ("focus icons");
  SERVER (menu_icons (3, "(horizontal (link texmacs-extra-icons))"));
  prof.done ("extra icons");
  array<url> a= buffer_to_windows (buf->buf->name);
  if (N(a) > 0) {
    string win = "(string->url \"" * as_string (a[0]) * "\")";
    string ldyn= "(dynamic (texmacs-left-tools " * win * "))";
    string rdyn= "(dynamic (texmacs-side-tools " * win * "))";
    string bdyn= "(dynamic (texmacs-bottom-tools " * win * "))";
    string xdyn= "(dynamic (texmacs-extra-tools " * win * "))";
    SERVER (side_tools (1, "(vertical " * ldyn * ")"));
    SERVER (side_tools (0, "(vertical " * rdyn * ")"));
    SERVER (bottom_tools (0, "(vertical " * bdyn * ")"));
    SERVER (bottom_tools (1, "(vertical " * xdyn * ")"));
  }
  prof.done ("tools");
  set_footer ();
  prof.done ("footer");
  if (has_current_window ()) {
    array<url> ws= buffer_to_windows (
                     window_to_buffer (
                       abstract_window (concrete_window ())));
    int n= N(ws);
    bool ns= need_save ();
    for (int i=0; i<n; i++)
      concrete_window (ws[i])->set_modified (ns);
  }
  prof.done ("modified");
  if (!gui_interrupted ()) drd_update ();
  prof.done ("drd");
  cache_memorize ();
  prof.done ("memorize");
  last_update= last_change;
  save_user_preferences ();
  prof.done ("preferences");
}

int
edit_interface_rep::find_alt_selection_index
  (range_set alt_sel, SI y, int b, int e) {
  if (e - b <= 2) return b;
  int half= ((b + e) >> 2) << 1;
  int h= half;
  SI sy= 0;
  while (h < e) {
    range_set sub_sel= simple_range (alt_sel[h], alt_sel[h+1]);
    selection sel= compute_selection (sub_sel);
    if (is_nil (sel->rs)) { h += 2; continue; }
    sy= (sel->rs->item->y1 + sel->rs->item->y2) >> 1;
    break;
  }
  if (h >= e || y > sy)
    return find_alt_selection_index (alt_sel, y, b, half);
  else
    return find_alt_selection_index (alt_sel, y, h, e);
}

/******************************************************************************
* A zoom typesets the whole document again (its layout has lengths in
* pixels of the screen: the unit px, the space between the pages, the
* width of thin lines): the steps of a zoom which follow each other
* quickly (a key held down, pressed again and again, the wheel) are
* typeset once, when they stop. Until then the boxes of the previous zoom
* are drawn at the new one, at once.
* The first zoom of a document, a document whose page follows the window
* and another change of the environment do not wait (the canvas, resized
* to the new zoom, typesets the parts which changed, as after an edit).
******************************************************************************/

static const int zoom_wait= 250; // ms

bool
edit_interface_rep::zoom_defers () {
  if (zoom_time == 0 || is_nil (eb)) return false;
  if (env_change & THE_ENVIRONMENT) return false;
  if (get_init_string (PAGE_MEDIUM) == "automatic") return false;
  if (get_init_value (ZOOM_FACTOR) == "") return false;
  return texmacs_time () - zoom_time < zoom_wait;
}

// When the layout of the new zoom comes, the text under the middle of the
// view stays in place: the spaces in pixels of the screen (between the
// pages, above the first one) became larger with the previous layout, and
// the page moved a bit when they became smaller again
void
edit_interface_rep::zoom_anchor_take () {
  zoom_anchor= path ();
  update_visible ();
  SI cx= (vx1 + vx2) / 2, cy= (vy1 + vy2) / 2;
  path sp= find_innermost_scroll (eb, tp);
  path p= tree_path (sp, cx, cy, 0);
  if (is_nil (p) || !(rp <= p)) return;
  cursor cu= eb->find_check_cursor (p);
  if (!cu->valid) return;
  zoom_anchor= p;
  zoom_anchor_dx= cx - cu->ox;
  zoom_anchor_dy= cy - cu->oy;
}

void
edit_interface_rep::zoom_anchor_keep () {
  if (is_nil (zoom_anchor)) return;
  path p= zoom_anchor;
  zoom_anchor= path ();
  cursor cu= eb->find_check_cursor (p);
  if (!cu->valid) return;
  update_visible ();
  SI cx= cu->ox + zoom_anchor_dx, cy= cu->oy + zoom_anchor_dy;
  if (cx == (vx1 + vx2) / 2 && cy == (vy1 + vy2) / 2) return;
  scroll_to (cx, cy);
  send_invalidate_all (this);
  update_visible ();
}

/******************************************************************************
* The diagnostics of language servers
******************************************************************************/

static bool
valid_cursor_path (tree t, path p) {
  // is @p a cursor position in @t? (the ranges of diagnostics are made by
  // the programs for a former text, which may have changed since)
  if (is_nil (p)) return false;
  while (!is_nil (p->next)) {
    if (is_atomic (t) || p->item < 0 || p->item >= N(t)) return false;
    t= t[p->item];
    p= p->next;
  }
  if (is_atomic (t)) return p->item >= 0 && p->item <= N(t->label);
  return p->item == 0 || p->item == 1;
}

void
edit_interface_rep::update_diagnostic_rects (rectangle new_visible) {
  static const char* names[]= { "code-errors", "code-warnings", "code-infos" };
  static const char* colors[]= { "#e02020", "#e09000", "#2080e0" };
  rectangles visible (new_visible);
  for (int i=0; i<N(diagnostic_rects); i++)
    invalidate (thicken (diagnostic_rects[i], 0, 3*pixel) & visible);
  diagnostic_rects = array<rectangles> ();
  diagnostic_colors= array<color> ();
  for (int k=0; k<3; k++) {
    range_set all= get_alt_selection (names[k]);
    if (is_empty (all)) continue;
    // the ranges which are still ranges of the text, before the search of
    // the visible ones (which computes the selections of some of them);
    // the program gives them in the order of the text
    range_set sel;
    for (int i=0; i+1<N(all); i+=2)
      if (valid_cursor_path (et, all[i]) &&
          valid_cursor_path (et, all[i+1]) &&
          !path_less (all[i+1], all[i]))
        sel << all[i] << all[i+1];
    color col= named_color (colors[k]);
    int b= 0, e= N(sel);
    if (e - b >= 200) {
      b= max (find_alt_selection_index (sel, vy2, b, e) - 100, b);
      e= min (find_alt_selection_index (sel, vy1, b, e) + 100, e);
    }
    for (int i=b; i+1<e; i+=2) {
      selection s= compute_selection (simple_range (sel[i], sel[i+1]));
      if (N(s->rs) == 0) continue;
      diagnostic_rects  << s->rs;
      diagnostic_colors << col;
    }
  }
  for (int i=0; i<N(diagnostic_rects); i++)
    invalidate (thicken (diagnostic_rects[i], 0, 3*pixel) & visible);
}

// (apply_changes at work: apply_pending_changes does not start it again)
static int applying_changes= 0;

void
edit_interface_rep::apply_changes () {
  struct applying {
    applying () { applying_changes++; }
    ~applying () { applying_changes--; } } busy;
  //cout << "Apply changes\n";
  flush_cursor_hook ();
  // the interface became dark or light: a document in the Plain theme is
  // typeset again (edit_typeset_rep::screen_style)
  check_screen_style ();
  //cout << "et= " << et << "\n";
  //cout << "tp= " << tp << "\n";
  //cout << HRULE << "\n";

  update_visible ();
  rectangle new_visible= rectangle (vx1, vy1, vx2, vy2);  

  if (kbd_show_keys && N(kbd_last_times) > 0) {
    if (got_focus) {
      time_t last= kbd_last_times[N(kbd_last_times)-1];
      if (last + kbd_hide_delay < texmacs_time ()) {
        kbd_last_keys = array<string> ();
        kbd_last_times= array<time_t> ();
      }
      bool change= (env_change != 0);
      if (kbd_shown_keys != kbd_last_keys) {
        kbd_shown_keys= copy (kbd_last_keys);
        change= true;
      }
      rectangles rs (rectangle (vx1, vy1, vx2, vy1 + 100 * pixel));
      if (rs != keys_rects) { invalidate (keys_rects); change= true; }
      keys_rects= rs;
      if (change) invalidate (keys_rects);
    }
    else {
      if (!is_nil (keys_rects)) invalidate (keys_rects);
      keys_rects= rectangles ();
    }
  }

  if (tremble_count > 0 &&
      last_change-last_update > 0 &&
      (idle_time (INTERRUPTED_EVENT) >= 80 ||
       texmacs_time() - last_event >= 3000)) {
    tremble_count--;
    if (tremble_count > 2) {
      env_change = env_change | (THE_CURSOR + THE_FREEZE);
      last_change= texmacs_time ();
    }
    //cout << "Tremble- " << tremble_count << LF;
  }

  // a zoom which waited for the keys (or the wheel) to stop: now (none if
  // the zoom came back to that of the layout). Not a change of the
  // environment, which would typeset everything again: set_zoom says what
  // to typeset
  // (when the zoom came back to that of the layout, the extents and the
  // picture of the zoom in between are made again below)
  if (zoom_waiting && texmacs_time () - zoom_time >= zoom_wait)
    env_change |= THE_EXTENTS;

  if (env_change == 0) {
    if (last_change-last_update > 0 &&
        idle_time (INTERRUPTED_EVENT) >= 1000/6)
      update_menus ();
    if (new_visible == last_visible) return;
  }

  // cout << "Applying changes " << env_change << " to " << get_name() << "\n";
  // time_t t1= texmacs_time ();
  
  // cout << "Handling automatic resizing\n";
  int sb= 1;
  bool zoomed= false;
  bool zoom_tree= false; // the tree changed only for the zoom
  // (under -headless the window is a stand-in, to which the view is not
  // attached: the zoom of the window is the document's all the same, but
  // the stand-in has no size for an automatic page)
  bool attached= is_attached (this);
  if ((attached || headless_mode) && has_current_window ()) {
    tree new_zoom= as_string (zoomf);
    tree old_zoom= get_init_value (ZOOM_FACTOR);
    if (new_zoom == old_zoom) {
      // a zoom which waited came back to that of the layout: the extents
      // and the picture were made at the zoom in between
      if (zoom_waiting) {
        notify_change (THE_EXTENTS);
        send_invalidate_all (this);
      }
      zoom_waiting= false;
    }
    else if (zoom_defers ()) {
      // the boxes typeset at the previous zoom are drawn at the new one
      if (!zoom_waiting || zoom_shown != zoomf) {
        zoom_waiting= true;
        zoom_shown= zoomf;
        notify_change (THE_EXTENTS);
        send_invalidate_all (this);
      }
    }
    else {
      if (zoom_waiting) zoom_anchor_take ();
      zoom_waiting= false;
      zoom_tree= (env_change & THE_TREE) == 0;
      set_zoom (new_zoom);
      // (everything on the screen moves, also what was not typeset again)
      zoomed= true;
    }
  
    if (attached && get_init_string (PAGE_MEDIUM) == "automatic" &&
        !zoom_waiting)
    {
      SI wx, wy;
      if (cvw == NULL) ::get_size (get_window (this), wx, wy);
      else ::get_size (widget (cvw), wx, wy);
      // The size of the widget of a window is that of the whole window,
      // with its menu bar, tool bars and footer (Qt and Vue): a page which
      // follows it is taller than what is seen by the height of those,
      // which differs from one configuration to the next and changes when
      // a tool bar is shown or hidden. The page follows the canvas, which
      // is what is seen (the editor is told when its size changes); a
      // widget without a canvas of its own keeps its size.
      if (cvw != NULL) {
        widget cv= ::get_canvas (widget (cvw));
        SI cw= 0, ch= 0;
        if (!is_nil (cv)) ::get_size (cv, cw, ch);
        if (cw > 0 && ch > 0) { wx= cw; wy= ch; }
      }
      if (get_init_string (SCROLL_BARS) == "false") sb= 0;
      if (get_server () -> in_full_screen_mode ()) sb= 0;
      if (sb) wx -= scrollbar_width();
      // (also when the document lost the size it was given: its initial
      // environment is set again when it is loaded again, which the page of
      // a tmfs document is in the browser after its window got its size;
      // the page then kept the default size of 10cm for good)
      tree new_w= as_string ((SI) (wx/magf)) * "tmpt";
      tree new_h= as_string ((SI) (wy/magf)) * "tmpt";
      if (wx != cur_wx || wy != cur_wy || new_zoom != old_zoom ||
          get_init_value (PAGE_SCREEN_WIDTH) != new_w ||
          get_init_value (PAGE_SCREEN_HEIGHT) != new_h) {
        cur_wx= wx; cur_wy= wy;
        init_env (PAGE_SCREEN_WIDTH, new_w);
        init_env (PAGE_SCREEN_HEIGHT, new_h);
        notify_change (THE_ENVIRONMENT);
      }
    }
  }  
  if (get_init_string (PAGE_MEDIUM) == "beamer" && full_screen) sb= 0;
  if (sb != cur_sb) {
    cur_sb= sb;
    if (has_current_window ())
      concrete_window () -> set_scrollbars (sb);
  }
  init_env ("full-screen-mode", string (full_screen? "true": "false"));

  // window decorations (menu bar, icon bars, footer)
  int wb= 2;
  if (is_attached (this)) {
    string val= get_init_string (WINDOW_BARS);
    if (val == "auto") wb= 2;
    else if (val == "false") wb= 0;
    else if (val == "true") wb= 1;
    if (wb != cur_wb) {
      cur_wb= wb;
      if (wb != 2) {
        get_server () -> show_header (wb);
        get_server () -> show_footer (wb);
      }
    }
  }

  // cout << "Handling selection\n";
  if (env_change & (THE_TREE + THE_ENVIRONMENT +
                    THE_SELECTION + THE_SPELL_ERRORS)) {
    if (!is_nil (selection_rects)) {
      invalidate (selection_rects);
      if (!selection_active_any ()) {
        set_selection (tp, tp);
        selection_rects= rectangles ();
      }
    }
    if (N (alt_selection_rects) != 0) {
      rectangles visible (rectangle (vx1, vy1, vx2, vy2));
      for (int i=0; i<N(alt_selection_rects); i++)
        invalidate (alt_selection_rects[i] & visible);
      range_set alt_sel= append (append (get_alt_selection ("alternate"),
                                         get_alt_selection ("brackets")),
                                 get_alt_selection ("lsp-highlights"));
      if (is_empty (alt_sel))
        alt_selection_rects= array<rectangles> ();
    }
    if (N (spell_error_rects) != 0) {
      rectangles visible (rectangle (vx1, vy1, vx2, vy2));
      for (int i=0; i<N(spell_error_rects); i++)
        invalidate (spell_error_rects[i] & visible);
      range_set errs= get_alt_selection ("spell_errors");
      if (is_empty (errs))
        spell_error_rects= array<rectangles> ();
    }
  }

  // cout << "Handling environment\n";
  if (env_change & THE_ENVIRONMENT) {
    watch_full_typesets (this, buf->buf->name, last_event, get_init (),
                         cur_wx, cur_wy, zoomf);
    typeset_invalidate_all ();
  }

  // cout << "Handling tree\n";
  if (env_change & (THE_TREE+THE_ENVIRONMENT)) {
    typeset_invalidate_env ();
    SI x1, y1, x2, y2;
    double prof_t= 0;
    if (edit_profile.on) {
      bool on= true;
      edit_profile= edit_profile_data { on };
      prof_t= edit_profile_now ();
    }
    typeset (x1, y1, x2, y2);
    if (edit_profile.on) {
      // the rectangle which is invalidated, and the part of it in the view
      // (points of the screen)
      double total= edit_profile_now () - prof_t;
      rectangle all (x1- 2*pixel, y1- 2*pixel, x2+ 2*pixel, y2+ 2*pixel);
      rectangle vis= (x2 > x1 && y2 > y1)
        ? rectangle (max (all->x1, vx1), max (all->y1, vy1),
                     min (all->x2, vx2), min (all->y2, vy2))
        : rectangle (0, 0, 0, 0);
      double f= magf / PIXEL;
      double vw= (vx2 - vx1) * f, vh= (vy2 - vy1) * f;
      double rw= max (0.0, (vis->x2 - vis->x1) * f), rh= max (0.0, (vis->y2 - vis->y1) * f);
      cout << "edit-profile typeset: " << total << " ms in " << edit_profile.passes
           << " pass(es): bridges " << edit_profile.bridges << " ms ("
           << edit_profile.redone << " redone, " << edit_profile.cached << " reused"
           << (edit_profile.checked > 0
               ? ", " * as_string (edit_profile.checked) * " checked"
               : string (""))
           << "), pages "
           << edit_profile.pages << " ms"
           << (edit_profile.breaks_reused > 0 ? " (breaks reused)" : "")
           << (edit_profile.starts > 0
               ? " (search " * as_string (floor (edit_profile.search * 100 + 0.5) / 100)
                 * " ms, " * as_string (edit_profile.starts) * " starts, "
                 * as_string (edit_profile.starts_kept) * " with candidates kept)"
               : string (""))
           << (edit_profile.pages_made > 0
               ? " (" * as_string (edit_profile.pages_made) * " pages, "
                 * as_string (edit_profile.texts_kept) * " texts and "
                 * as_string (edit_profile.parts_kept)
                 * " headers and footers kept)"
               : string (""))
           << ", changes " << edit_profile.changes << " ms ("
           << edit_profile.rects << " rectangles from " << edit_profile.lines
           << " lines); invalid " << (int) rw << " x " << (int) rh << " of the view "
           << (int) vw << " x " << (int) vh << " = "
           << (vw * vh > 0 ? (int) (100.0 * rw * rh / (vw * vh) + 0.5) : 0) << "%" << LF;
    }
    invalidate (x1- 2*pixel, y1- 2*pixel, x2+ 2*pixel, y2+ 2*pixel);
    // check_data_integrety ();
    the_ghost_cursor()= eb->find_check_cursor (tp);
  }
  
#ifdef EXPERIMENTAL
  if (env_change & THE_ENVIRONMENT)
    environment_update ();
  if (env_change & THE_TREE) {
    cout << HRULE;
    mem= evaluate (ste, cct);
    tree rew= mem->get_tree ();
    cout << HRULE;
    cout << tree_to_texmacs (rew) << LF;
    //print_tree (rew);
  }
#endif
  
  // cout << "Handling extents\n";
  if (env_change & (THE_TREE+THE_ENVIRONMENT+THE_EXTENTS)) {
    // the parts between the old and the new box of the document pass from
    // its background to its surroundings or back (a slide which overflows
    // its page, for instance): the changes of the text do not cover them
    rectangle nb (eb->x1, eb->y1, eb->x2, eb->y2);
    if (nb != last_extents) {
      rectangles o (last_extents), n (nb);
      invalidate ((n - o) | (o - n));
      last_extents= nb;
    }
    // the marks of a slide which overflows the screen (draw_overflow) are
    // drawn again when the amount changes: the line and its label stay at
    // the bottom of the screen, which the changes of the text below it do
    // not cover
    SI over= get_page_overflow ();
    if (over != last_overflow) {
      invalidate (nb->x1, nb->y1, nb->x2, nb->y2);
      last_overflow= over;
    }
    string medium= get_init_string (PAGE_MEDIUM);
    SI ex1= (SI) (((double) eb->x1) * magf);
    SI ey1= (SI) (((double) eb->y1) * magf);
    SI ex2= (SI) (((double) eb->x2) * magf);
    SI ey2= (SI) (((double) eb->y2) * magf);
    abs_round (ex1, ey1);
    abs_round (ex2, ey2);
    SI w, h;
    widget me= ::get_canvas (widget (cvw));
    ::get_size (me, w, h);
#if defined(X11TEXMACS) || defined(QTWKTEXMACS) || defined(SDLTEXMACS) || defined(VUETEXMACS)
    w -= 2*PIXEL;
    h -= 2*PIXEL;
#endif
    if (cur_sb && ey2 - ey1 > h) w -= scrollbar_width ();
    if (cur_sb && ex2 - ex1 > w) h -= scrollbar_width ();
    if (ex2 - ex1 <= w + 2*PIXEL) {
      if (medium == "automatic")
        ex2= ex1 + w;
      else {
#if defined(X11TEXMACS) || defined(QTWKTEXMACS) || defined(SDLTEXMACS) || defined(VUETEXMACS)
        ex1= (ex1 + ex2 - w) / 2;
        abs_round (ex1);
        ex2= ex1 + w;
#endif
      }
    }
    if (ey2 - ey1 <= h + 2*PIXEL) {
      if (medium == "papyrus" || medium == "automatic")
        ey1= ey2 - h;
      else {
#if defined(X11TEXMACS) || defined(QTWKTEXMACS) || defined(SDLTEXMACS) || defined(VUETEXMACS)
        ey1= (ey1 + ey2 - h) / 2;
        abs_round (ey1);
        ey2= ey1 + h;
#endif
      }
    }
    SERVER (set_extents (ex1, ey1, ex2, ey2));
    //set_extents (eb->x1, eb->y1, eb->x2, eb->y2);
  }
  // the layout of a zoom which waited keeps the place of the text which was
  // seen (the anchor), and the scrolls made while it waited: the cursor is
  // not brought into view, unless it or the document changed meanwhile
  // (set_zoom announces a change of the tree: the parts which depend on
  // the zoom are typeset again)
  int edits= THE_CURSOR+THE_SELECTION+THE_FOCUS + (zoom_tree? 0: THE_TREE);
  bool zoom_layout= !is_nil (zoom_anchor) && (env_change & edits) == 0;
  zoom_anchor_keep ();

  // cout << "Cursor\n";
  temp_invalid_cursor= false;
  if (env_change & (THE_TREE+THE_ENVIRONMENT+THE_EXTENTS+
                    THE_CURSOR+THE_SELECTION+THE_FOCUS)) {
    int THE_CURSOR_BAK= env_change & THE_CURSOR;
    go_to_here ();
    env_change= (env_change & (~THE_CURSOR)) | THE_CURSOR_BAK;
    if ((env_change & (THE_TREE+THE_ENVIRONMENT+
                       THE_CURSOR+THE_SELECTION+THE_FOCUS)) != 0 &&
        !zoom_layout)
      if (!inside_active_graphics ())
        // a freeze (a resize, the focus, the mouse over a link) keeps the
        // view where it is, but not when the cursor was moved since the
        // last update: following a link to a label of another document,
        // the canvas of the new document is resized and gets the focus
        // before its first update (#816)
        if ((env_change & THE_FREEZE) == 0 ||
            (env_change & (THE_SELECTION + THE_MOVED)) != 0)
          cursor_visible ();

    SI dw= 0;
    if (tremble_count > 3) dw= (1 + min (tremble_count - 3, 25)) * 2 * pixel;
    SI /*P1= zpixel,*/ P2= 2*zpixel, P3= 3*zpixel;
    cursor cu= get_cursor();
    rectangle ocr (oc->ox+ ((SI) ((oc->y1-dw)*oc->slope))- P3 - dw,
                   oc->oy+ (oc->y1-dw)- P3,
                   oc->ox+ ((SI) ((oc->y2+dw)*oc->slope))+ P2 + dw,
                   oc->oy+ (oc->y2+dw)+ P3);
    copy_always= rectangles (ocr, copy_always);
    invalidate (ocr->x1, ocr->y1, ocr->x2, ocr->y2);
    rectangle ncr (cu->ox+ ((SI) ((cu->y1-dw)*cu->slope))- P3 - dw,
                   cu->oy+ (cu->y1-dw)- P3,
                   cu->ox+ ((SI) ((cu->y2+dw)*cu->slope))+ P2 + dw,
                   cu->oy+ (cu->y2+dw)+ P3);
    invalidate (ncr->x1, ncr->y1, ncr->x2, ncr->y2);
    copy_always= rectangles (ncr, copy_always);
    oc= copy (cu);
   
    // set hot spot in the gui
    send_cursor (this, (SI) floor (cu->ox * magf),
                       (SI) floor (cu->oy * magf));

    path sp= selection_get_cursor_path ();
    bool semantic_flag= semantic_active (path_up (sp));
    bool full_context= (get_preference ("show full context") == "on");
    bool table_cells= (get_preference ("show table cells") == "on");
    bool show_focus= (get_preference ("show focus") == "on");
    bool semantic_only= (get_preference ("show only semantic focus") == "on");
    rectangles old_env_rects= env_rects;
    rectangles old_foc_rects= foc_rects;
    env_rects= rectangles ();
    foc_rects= rectangles ();
    path pp= path_up (tp);
    tree pt= subtree (et, pp);
    if (none_accessible (pt));
    else pp= path_up (pp);
    if (full_context || table_cells)
      compute_env_rects (pp, env_rects, true);
    if (show_focus && (!semantic_flag || !semantic_only))
      compute_env_rects (pp, foc_rects, false);
    if (env_rects != old_env_rects) {
      invalidate (old_env_rects);
      invalidate (env_rects);
    }
    else if (env_change & THE_FOCUS) invalidate (env_rects);
    if (foc_rects != old_foc_rects) {
      invalidate (old_foc_rects);
      invalidate (foc_rects);
    }
    else if (env_change & THE_FOCUS) invalidate (foc_rects);
    
    rectangles old_sem_rects= sem_rects;
    bool old_sem_correct= sem_correct;
    sem_rects= rectangles ();
    sem_correct= true;
    if (semantic_flag && show_focus) {
      path sp= selection_get_cursor_path ();
      path p1= tp, p2= tp;
      if (selection_active_any ()) selection_get (p1, p2);
      sem_correct= semantic_select (path_up (sp), p1, p2, 2);
      if (!sem_correct) {
        path sr= semantic_root (path_up (sp));
        p1= start (et, sr);
        p2= end (et, sr);
      }
      path q1, q2;
      selection_correct (p1, p2, q1, q2);
      selection sel= eb->find_check_selection (q1, q2);
      sem_rects << outlines (sel->rs, pixel);
    }
    if (sem_rects != old_sem_rects || sem_correct != old_sem_correct) {
      invalidate (old_sem_rects);
      invalidate (sem_rects);
    }
    else if (env_change & THE_FOCUS) invalidate (sem_rects);
    
    invalidate_graphical_object ();
  }
  
  // cout << "Handling selection\n";
  if (env_change & THE_SELECTION) {
    if (selection_active_any ()) {
      table_selection= selection_active_table ();
      selection sel; selection_get (sel);
      rectangles rs= thicken (sel->rs, pixel, 3*pixel);
#if !(defined(QTTEXMACS)||defined(SDLTEXMACS)||defined(VUETEXMACS)||defined(AQUATEXMACS))
      rs= simplify (::correct (rs - thicken (rs, -pixel, -pixel)));
#endif
      selection_rects= rs;
      invalidate (selection_rects);
    }
  }

  // cout << "Handling alternative selection\n";
  if ((env_change & THE_SELECTION) || new_visible != last_visible) {
    range_set alt_sel= append (append (get_alt_selection ("alternate"),
                                       get_alt_selection ("brackets")),
                               // (the uses of the symbol at the cursor,
                               // from a language server)
                               get_alt_selection ("lsp-highlights"));
    if (!is_empty (alt_sel)) {
      alt_selection_rects= array<rectangles> (); int b= 0, e= N(alt_sel);
      if (e - b >= 200) {
        b= max (find_alt_selection_index (alt_sel, vy2, b, e) - 100, b);
        e= min (find_alt_selection_index (alt_sel, vy1, b, e) + 100, e);
      }
      for (int i=b; i+1<e; i+=2) {
        range_set sub_sel= simple_range (alt_sel[i], alt_sel[i+1]);
        selection sel= compute_selection (sub_sel);
        rectangles rs= thicken (sel->rs, pixel, 3*pixel);
#if !(defined(QTTEXMACS)||defined(SDLTEXMACS)||defined(VUETEXMACS)||defined(AQUATEXMACS))
        rs= simplify (::correct (rs - thicken (rs, -pixel, -pixel)));
#endif
        if (N(rs) != 0) alt_selection_rects << rs;
      }
      rectangles visible (new_visible);
      for (int i=0; i<N(alt_selection_rects); i++)
        invalidate (alt_selection_rects[i] & visible);
    }
  }

  // cout << "Handling continuous spell errors";
  if (env_change & (THE_TREE + THE_ENVIRONMENT)) {
    if (get_preference ("continuous spell checking", "off") != "off")
      call ("continuous-spell-check");
    else set_alt_selection ("spell-errors", range_set ());
  }

  // the programs which follow the text of the buffer (language servers)
  if (env_change & THE_TREE)
    call ("notify-buffer-changed", object (as_string (get_name ())));

  // cout << "Handling diagnostics";
  // (the cursor does not move them: only the text, its typesetting, the
  // alt selections which hold them and the visible part do)
  if ((env_change & (THE_TREE + THE_ENVIRONMENT + THE_EXTENTS +
                     THE_SELECTION + THE_SPELL_ERRORS)) ||
      new_visible != last_visible)
    update_diagnostic_rects (new_visible);
  if (env_change & (THE_CURSOR + THE_FOCUS + THE_TREE +
                    THE_ENVIRONMENT + THE_SELECTION + THE_SPELL_ERRORS)) {
    range_set errs= get_alt_selection ("spell-errors");
    if (!is_empty (errs)) {
      spell_error_rects= array<rectangles> (); int b= 0, e= N(errs);
      if (e - b >= 200) {
        b= max (find_alt_selection_index (errs, vy2, b, e) - 100, b);
        e= min (find_alt_selection_index (errs, vy1, b, e) + 100, e);
      }
      for (int i=b; i+1<e; i+=2) {
        range_set sub_sel= simple_range (errs[i], errs[i+1]);
        selection sel= compute_selection (sub_sel);
        rectangles rs= thicken (sel->rs, pixel, 3*pixel);
#if !defined (QTTEXMACS) && !defined (VUETEXMACS) && !defined (AQUATEXMACS)
        rs= simplify (::correct (rs - thicken (rs, -pixel, -pixel)));
#endif
        if (N(rs) != 0) spell_error_rects << rs;
      }
      rectangles visible (new_visible);
      for (int i=0; i<N(spell_error_rects); i++)
        invalidate (spell_error_rects[i] & visible);
    }
  }

  SI ser_scx, ser_scy;
  SERVER (scroll_where (ser_scx, ser_scy));
  bool sc_changed= ser_scx != last_scx || ser_scy != last_scy;
  last_scx= ser_scx; last_scy= ser_scy;

  // cout << "Handling locus highlighting\n";
  if (env_change & (THE_TREE+THE_ENVIRONMENT+THE_EXTENTS)) {
    update_mouse_loci ();
    update_focus_loci ();
    if (!is_nil (focus_ids) && got_focus)
      call ("link-follow-ids", object (focus_ids), object ("focus"));
  }
  else if ((env_change & (THE_CURSOR+THE_FOCUS+THE_SELECTION+
                          THE_LOCUS+THE_TOOLTIP)) ||
           sc_changed) {
    update_focus_loci ();
    // the balloons go when the cursor moves, not when it is only said to
    // have changed: go_to_here says so after each layout, and the balloon
    // which the mouse had just opened was closed at its next move (#399).
    // The cursor before is that of this editor: shared by all the editors,
    // the update of another one (the editor of the balloon itself, the
    // previews of the navigation panel) looked like a move of the cursor,
    // and closed the balloon a moment after it opened
    bool moved= (env_change & (THE_SELECTION+THE_LOCUS+THE_TOOLTIP)) ||
                sc_changed || tp != tooltip_tp || got_focus != tooltip_focus;
    tooltip_tp= copy (tp);
    tooltip_focus= got_focus;
    if (moved) call ("close-tooltips");
    if (!is_nil (focus_ids) && got_focus)
      call ("link-follow-ids", object (focus_ids), object ("focus"));
  }
  if (env_change & THE_LOCUS) {
    if (locus_new_rects != locus_rects) {
      invalidate (locus_rects);
      invalidate (locus_new_rects);
      locus_rects= locus_new_rects;
    }
  }
  
  // cout << "Handling backing store\n";
  if (!is_nil (stored_rects)) {
    if (env_change & (THE_TREE+THE_ENVIRONMENT+THE_SELECTION+THE_EXTENTS))
      stored_rects= rectangles ();
  }
  if (inside_active_graphics ()) {
    SI gx1, gy1, gx2, gy2;
    if (find_graphical_region (gx1, gy1, gx2, gy2)) {
      rectangle gr= rectangle (gx1, gy1, gx2, gy2);
      if (!is_nil (gr - stored_rects))
        invalidate (gx1, gy1, gx2, gy2);
    }
  }

  // cout << "Graphics snapping\n";
  if (inside_active_graphics () && is_current_editor ()) {
    tree t= as_tree (call ("graphics-get-snap-mode"));
    set_snap_mode (t);
    string val= as_string (call ("graphics-get-snap-distance"));
    set_snap_distance (as_length (val));
  }
  
  // cout << "Handling environment changes\n";
  if ((env_change & THE_ENVIRONMENT) || zoomed)
    send_invalidate_all (this);

  // cout << "Handling menus\n";
  if (env_change & THE_MENUS)
    update_menus ();

  // cout << "Applied changes\n";
  // time_t t2= texmacs_time ();
  // if (t2 - t1 >= 10) cout << "apply_changes took " << t2-t1 << "ms\n";
  env_change  = 0;
  last_change = texmacs_time ();
  last_update = last_change-1;
  last_visible= new_visible;
  manual_focus_release ();
}

// what the event loop does after the events, at once (a test zooms with
// it): as the event loop, only for a view in a window (tm_server_rep), and
// not from within apply_changes (from Scheme which it calls)
void
edit_interface_rep::apply_pending_changes () {
  // under -headless the window is a stand-in (headless_widget), to
  // which the view is never attached: apply the changes all the same,
  // but only to a view in a window (with-buffer makes views without)
  if (applying_changes > 0 || !has_current_window () ||
      (!headless_mode && !is_attached (this)))
    return;
  // at once: a zoom which waits for more steps (zoom_defers) is laid out,
  // also when nothing else changed (apply_changes would do nothing)
  zoom_time= 0;
  if (get_init_value (ZOOM_FACTOR) != as_string (zoomf))
    notify_change (THE_EXTENTS);
  apply_changes ();
}

/******************************************************************************
* Animations
******************************************************************************/

void
edit_interface_rep::animate () {
  double now= (double) texmacs_time ();
  if (now >= anim_next) {
    rectangle vis= visible_part ();
    rectangles rs= eb->anim_invalid (vis);
    if (is_nil (rs))
      // nothing to repaint (e.g. the animations left the screen), so that
      // draw_text will not update anim_next: do it here
      anim_next= max (now + 25.0, eb->anim_next (vis));
    else {
      invalidate (rs);
      stored_rects= rectangles ();
    }
  }
}

/******************************************************************************
* Miscellaneous routines
******************************************************************************/

void
edit_interface_rep::full_screen_mode (bool flag) {
  full_screen= flag;
  // (now, not at the next apply_changes: the informative flags of this
  // view are hidden in presentation mode, see typeset_preamble)
  init_env ("full-screen-mode", string (full_screen? "true": "false"));
  send_invalidate_all (this);
}

void
edit_interface_rep::before_menu_action () {
  archive_state ();
  start_editing ();
  set_input_normal ();
}

void
edit_interface_rep::after_menu_action () {
  notify_change (THE_DECORATIONS);
  end_editing ();
  windows_delayed_refresh (1);
}

void
edit_interface_rep::cancel_menu_action () {
  notify_change (THE_DECORATIONS);
  cancel_editing ();
  windows_delayed_refresh (1);
}

rectangle
edit_interface_rep::get_window_extents () {
  SI ox, oy, w, h;
  widget me= ::get_canvas (widget (cvw));
  ::get_position (me, ox, oy);
  ::get_size (me, w, h);
  SI vx1, vy1, vx2, vy2;
  SERVER (get_visible (vx1, vy1, vx2, vy2));
  ox -= vx1; oy -= vy2;
  return rectangle (ox, oy - h, ox + w, oy);
}

cursor
edit_interface_rep::search_cursor (path p) {
  return eb->find_check_cursor (p);
}

selection
edit_interface_rep::search_selection (path start, path end) {
  return eb->find_check_selection (start, end);
  //rectangle r= least_upper_bound (sel->rs) / std_shrinkf;
}

/******************************************************************************
* event handlers
******************************************************************************/

bool
edit_interface_rep::is_editor_widget () {
  return true;
}

bool
edit_interface_rep::is_embedded_widget () {
  if (!has_subtree (et, rp) || subtree (et, rp) == tree (UNINIT)) return false;
  // the view was closed (delete_view), but its widget may still receive
  // events, such as the focus event posted when it was created: like an
  // embedded widget, it should not take the focus
  if (buf == NULL) return true;
  string name= as_string (buf->buf->name);
  return starts (name, "tmfs://aux/");
  // FIXME: could be made more robust: test should not be based on file name
}

void
edit_interface_rep::handle_get_size_hint (SI& w, SI& h) {
  gui_root_extents (w, h);
}

void
edit_interface_rep::handle_notify_resize (SI w, SI h) {
  (void) w; (void) h;
  if (is_nil (buf)) return;
  notify_change (THE_TREE+THE_FREEZE);
}

void
edit_interface_rep::handle_set_zoom_factor (double zoom) {
  set_zoom_factor (zoom);
  zoom_time= texmacs_time ();
}
