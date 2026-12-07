
/******************************************************************************
* MODULE     : edit_repaint.cpp
* DESCRIPTION: repaint invalid rectangles
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "Interface/edit_interface.hpp"
#include "analyze.hpp"
#include "gui.hpp" // for gui_interrupted

extern int nr_painted;
extern void clear_pattern_rectangles (renderer ren, rectangle m, rectangles l);
extern bool animated_flag;

/******************************************************************************
* repainting the window
******************************************************************************/

void
edit_interface_rep::draw_background (renderer ren,
                                     SI x1, SI y1, SI x2, SI y2) {
  tree bg= get_init_value (BG_COLOR);
  ren->set_background (bg);
  if (get_init_value (PAGE_MEDIUM) == "paper") {
    ren->clear_device (x1, y1, x2, y2);
    eb->clear (ren, x1, y1, x2, y2);
  }
  else {
    rectangle m (eb->x1, eb->y1, eb->x2, eb->y2);
    rectangle r (x1, y1, x2, y2);
    rectangle tm= translate (m, ren->ox, ren->oy);
    rectangle tr= translate (r, ren->ox, ren->oy);
    ren->clear_device (x1, y1, x2, y2);
    clear_pattern_rectangles (ren, tm, tr);
  }
}

void
edit_interface_rep::draw_text (renderer ren, rectangles& l) {
  nr_painted=0;
  bool tp_found= false;
  tree bg= get_init_value (BG_COLOR);
  ren->set_background (bg);
  animated_flag= (texmacs_time () >= anim_next);
  if (animated_flag) anim_next= 1.0e12;
  eb->redraw (ren, eb->find_box_path (tp, tp_found), l);
  if (animated_flag) {
    double t= max (((double) texmacs_time ()) + 25.0,
                   eb->anim_next (visible_part ()));
    anim_next= min (anim_next, t);
  }
}

void
edit_interface_rep::draw_env (renderer ren) {
  if (!full_screen) {
    if (!is_nil (env_rects)) {
      color col= get_env_color (CONTEXT_COLOR);
      ren->set_pencil (pencil (col, ren->pixel));
      ren->draw_rectangles (env_rects);
    }
    if (!is_nil (foc_rects)) {
      color col= get_env_color (FOCUS_COLOR);
      ren->set_pencil (pencil (col, ren->pixel));
      ren->draw_rectangles (foc_rects);
    }
    if (!is_nil (sem_rects)) {
      if (sem_correct) {
        color col= get_env_color (CORRECT_COLOR);
        ren->set_pencil (pencil (col, ren->pixel));
      }
      else {
        color col= get_env_color (INCORRECT_COLOR);
        ren->set_pencil (pencil (col, ren->pixel));
      }
      ren->draw_rectangles (sem_rects);
    }
  }
}

void
edit_interface_rep::draw_overflow (renderer ren) {
  // a slide taller than the screen (page medium beamer, #819), whose page
  // is then as much taller (pager_rep::papyrus_make): while editing, the
  // part below the screen is tinted, under a dashed line at the bottom of
  // the screen and the amount ("+3.2 cm"); in presentation mode, a small
  // triangle at the bottom of the screen says that something is hidden.
  // Drawn by the editor over the page, from what the pager recorded in the
  // environment (page_overflow), never part of the boxes: neither printed
  // nor exported.
  if (is_nil (eb)) return;
  SI over= get_page_overflow ();
  if (over <= 0 || get_init_string (PAGE_MEDIUM) != "beamer") return;
  // (the page box goes from 0 down to -height, the screen from 0 down to
  // -height + over)
  SI x1= eb->x1, x2= eb->x2, y= eb->y1 + over;
  if (x2 <= x1) return;
  color mark= rgb_color (208, 32, 32);
  if (full_screen) {
    SI s= 8 * zpixel, xm= (x1 + x2) >> 1;
    // only when the bottom of the page is out of the window (a window
    // taller than the slide shows what is below the screen), at the
    // bottom of the window, where the hidden part begins
    if (eb->y1 >= vy1 - s) return;
    y= vy1;
    ren->set_pencil (pencil (mark, zpixel));
    ren->set_brush (brush (mark));
    array<SI> xs (3), ys (3);
    xs[0]= xm - s; ys[0]= y + s + 2*zpixel;
    xs[1]= xm + s; ys[1]= y + s + 2*zpixel;
    xs[2]= xm;     ys[2]= y + 2*zpixel;
    ren->polygon (xs, ys);
    return;
  }
  ren->set_brush (brush (rgb_color (208, 32, 32, 24)));
  ren->fill (x1, eb->y1, x2, y);
  ren->set_pencil (pencil (mark, zpixel));
  SI dash= 6 * zpixel, gap= 4 * zpixel;
  for (SI x= x1; x < x2; x += dash + gap)
    ren->line (x, y, min (x + dash, x2), y);
  // the amount, above the line
  // (with one decimal, as the footer and the menu say it)
  double cm= ((double) over) / ((double) max (as_length ("1cm"), 1));
  int tenths= (int) (cm * 10.0 + 0.5);
  string s= "+" * as_string (tenths / 10) * "." * as_string (tenths % 10)
            * " cm";
  tree t= use_macos_fonts () ? tuple ("apple-lucida", "ss", "medium", "right")
                             : tuple ("pagella", "rm", "medium", "right");
  t << tree ("10") << tree ("600");
  font fn= find_font (t);
  if (is_nil (fn)) return;
  metric ex;
  fn->get_extents (s, ex);
  SI pad= 4 * zpixel;
  // (at the right of the page: a place of the window would leave copies
  // of it when the window scrolls)
  SI xr= x2 - pad - ex->x2;
  ren->set_pencil (pencil (mark, zpixel));
  fn->draw (ren, s, xr, y + pad - fn->y1);
}

void
edit_interface_rep::draw_cursor (renderer ren) {
  if (get_preference ("draw cursor") == "on" &&
      !temp_invalid_cursor && (got_focus || full_screen)) {
    cursor cu= get_cursor();
    if (!inside_active_graphics ()) {
      SI dw= 0;
      if (tremble_count > 3) dw= min (tremble_count - 3, 25) * pixel;
      cu->y1 -= 2*zpixel + dw; cu->y2 += 2*zpixel + dw;
      SI x1= cu->ox + ((SI) (cu->y1 * cu->slope)), y1= cu->oy + cu->y1;
      SI x2= cu->ox + ((SI) (cu->y2 * cu->slope)), y2= cu->oy + cu->y2;
      string mode= get_env_string (MODE);
      string family, series;
      color cuc= get_env_color (CURSOR_COLOR);
      if (!cu->valid) cuc= green;
      else if (mode == "math") cuc= get_env_color (MATH_CURSOR_COLOR);
      ren->set_pencil (pencil (cuc, zpixel + dw));
      if ((mode == "text") || (mode == "src")) {
        family= get_env_string (FONT_FAMILY);
        series= get_env_string (FONT_SERIES);
      }
      else if (mode == "math") {
        family= get_env_string (MATH_FONT_FAMILY);
        series= get_env_string (MATH_FONT_SERIES);
      }
      else if (mode == "prog") {
        family= get_env_string (PROG_FONT_FAMILY);
        series= get_env_string (PROG_FONT_SERIES);
      }
      SI lserif= (series=="bold"? 2*zpixel: zpixel) + dw;
      SI rserif= zpixel + dw;
      if (family == "ss") lserif= rserif= 0;
      ren->line (x1-lserif, y1, x1+rserif, y1);
      if (y1<=y2-zpixel) {
        ren->line (x1, y1, x2, y2-zpixel);
        if (series == "bold") ren->line (x1-zpixel, y1, x2-zpixel, y2-zpixel);
        ren->line (x2-lserif, y2-zpixel, x2+rserif, y2-zpixel);
      }
    }
  }
}

/******************************************************************************
* The cursors of other users
*
* In a live document, which several users edit at once, each of them sees
* where the others are: a bar of the colour of the user at the position of
* the cursor of that user, with the name of the user in a flag above it.
* The positions are paths in the document, given from Scheme
* (set-user-cursor: client/client-live.scm, which gets them from the
* server); they are looked up at each repaint, so that the bars follow the
* typesetting.
******************************************************************************/

// The bar of the cursor of the other user i, from (x1, y1) to (x2, y2), and
// its flag, of fw by fh above the bar, with the name to write in it (fn is
// the font of the flags, made when it is first needed); false when the
// position of the cursor is not in the document as it is now (it changed
// since the position was given) and nothing is drawn
bool
edit_interface_rep::user_cursor_shape (int i, font& fn, string& name,
                                       SI& x1, SI& y1, SI& x2, SI& y2,
                                       SI& fw, SI& fh) {
  if (is_nil (eb)) return false;
  path p= user_cursor_paths[i];
  if (is_nil (p) || !(rp <= p) || !has_subtree (et, path_up (p))) return false;
  cursor cu= eb->find_check_cursor (p);
  if (!cu->valid) return false;
  SI cy1= cu->y1 - 2*zpixel, cy2= cu->y2 + 2*zpixel;
  x1= cu->ox + ((SI) (cy1 * cu->slope)); y1= cu->oy + cy1;
  x2= cu->ox + ((SI) (cy2 * cu->slope)); y2= cu->oy + cy2;
  name= user_cursor_names[i];
  fw= fh= 0;
  if (N(name) == 0) return true;
  // a long name would cover the text: its first characters only
  int pos= 0, nr= 0;
  while (pos < N(name) && nr < 24) { tm_char_forwards (name, pos); nr++; }
  if (pos < N(name)) name= name (0, pos) * "...";
  if (is_nil (fn)) {
    tree t= use_macos_fonts () ? tuple ("apple-lucida", "ss", "medium", "right")
                               : tuple ("pagella", "rm", "medium", "right");
    t << tree ("7") << tree ("600");
    fn= find_font (t);
  }
  metric ex;
  fn->get_extents (name, ex);
  SI pad= 2*zpixel;
  fw= ex->x2 - ex->x1 + 2*pad; fh= fn->y2 - fn->y1 + pad;
  return true;
}

// what the cursor of the other user i covers on the screen, where it was
// drawn last and where it goes now: only that is drawn again when the
// cursor moves (a whole repaint at every move of every user was the cost
// of a live document)
void
edit_interface_rep::invalidate_user_cursor (int i) {
  if (i < N(user_cursor_rects)) {
    rectangle r= user_cursor_rects[i]; // empty when it was not drawn
    if (r->x1 < r->x2) invalidate (r->x1, r->y1, r->x2, r->y2);
  }
  font fn;
  string name;
  SI x1, y1, x2, y2, fw, fh;
  if (user_cursor_shape (i, fn, name, x1, y1, x2, y2, fw, fh)) {
    SI m= 3*zpixel;
    invalidate (min (x1, x2) - m, y1 - m, max (x2 + fw, x1) + m, y2 + fh + m);
  }
}

void
edit_interface_rep::set_user_cursor (string id, path p, string col, string name) {
  int i;
  for (i=0; i<N(user_cursor_ids); i++)
    if (user_cursor_ids[i] == id) break;
  if (i == N(user_cursor_ids)) {
    user_cursor_ids << id;
    user_cursor_paths << p;
    user_cursor_colors << col;
    user_cursor_names << name;
    user_cursor_rects << rectangle ();
  }
  else {
    if (user_cursor_paths[i] == p && user_cursor_colors[i] == col &&
        user_cursor_names[i] == name) return;
    invalidate_user_cursor (i); // where it was
    user_cursor_paths[i]= p;
    user_cursor_colors[i]= col;
    user_cursor_names[i]= name;
  }
  invalidate_user_cursor (i);   // where it goes
}

void
edit_interface_rep::cancel_user_cursor (string id) {
  array<string> ids, cols, names;
  array<path> paths;
  array<rectangle> rects;
  for (int i=0; i<N(user_cursor_ids); i++)
    if (user_cursor_ids[i] != id) {
      ids << user_cursor_ids[i];
      paths << user_cursor_paths[i];
      cols << user_cursor_colors[i];
      names << user_cursor_names[i];
      rects << user_cursor_rects[i];
    }
    else invalidate_user_cursor (i);
  if (N(ids) == N(user_cursor_ids)) return;
  user_cursor_ids= ids;
  user_cursor_paths= paths;
  user_cursor_colors= cols;
  user_cursor_names= names;
  user_cursor_rects= rects;
}

void
edit_interface_rep::cancel_user_cursors () {
  if (N(user_cursor_ids) == 0) return;
  for (int i=0; i<N(user_cursor_ids); i++) invalidate_user_cursor (i);
  user_cursor_ids= array<string> ();
  user_cursor_paths= array<path> ();
  user_cursor_colors= array<string> ();
  user_cursor_names= array<string> ();
  user_cursor_rects= array<rectangle> ();
}

void
edit_interface_rep::draw_user_cursors (renderer ren) {
  if (N(user_cursor_ids) == 0 || is_nil (eb)) return;
  font fn;
  for (int i=0; i<N(user_cursor_ids); i++) {
    string name;
    SI x1, y1, x2, y2, fw, fh;
    if (!user_cursor_shape (i, fn, name, x1, y1, x2, y2, fw, fh)) {
      user_cursor_rects[i]= rectangle ();
      continue;
    }
    SI m= 3*zpixel;
    user_cursor_rects[i]= rectangle (min (x1, x2) - m, y1 - m,
                                     max (x2 + fw, x1) + m, y2 + fh + m);
    color col= named_color (user_cursor_colors[i]);
    ren->set_pencil (pencil (col, 2*zpixel));
    ren->line (x1, y1, x2, y2);
    if (N(name) == 0) continue;
    // the name of the user, in a flag of the colour above the bar
    metric ex;
    fn->get_extents (name, ex);
    SI pad= 2*zpixel;
    ren->set_background (col);
    ren->clear (x2 - zpixel, y2, x2 - zpixel + fw, y2 + fh);
    ren->set_pencil (pencil (white));
    fn->draw (ren, name, x2 - zpixel + pad - ex->x1, y2 + pad/2 - fn->y1);
  }
}

void
edit_interface_rep::draw_surround (renderer ren, rectangle r) {          
  ren->set_background (tm_background);
  string medium= get_init_string (PAGE_MEDIUM);
  if (medium == "automatic") return;
  // around the slides of a presentation, black (the background of the
  // window in Qt, where the canvas is only the size of the page)
  if (medium == "beamer" && full_screen) ren->set_background (black);
  ren->clear (r->x1, r->y1, max (r->x1, eb->x1), r->y2);
  ren->clear (min (r->x2, eb->x2), r->y1, r->x2, r->y2);
  if (medium == "papyrus") return;
  ren->clear (r->x1, r->y1, r->x2, max (r->y1, eb->y1));
  ren->clear (r->x1, min (r->y2, eb->y2), r->x2, r->y2);
}

void
edit_interface_rep::draw_context (renderer ren, rectangle r) {
  draw_surround (ren, r);
}

void
edit_interface_rep::draw_selection (renderer ren, rectangle r) {
  rectangles visible (thicken (r, 2 * ren->pixel, 2 * ren->pixel));
  if (!is_nil (locus_rects)) {
    color col= mouse_clickable_color ();
    ren->set_pencil (pencil (col, ren->pixel));
    ren->draw_rectangles (locus_rects);
  }
  for (int i=0; i<N(alt_selection_rects); i++) {
    color col= get_env_color (MATCH_COLOR);
    ren->set_pencil (pencil (col, ren->pixel));
#if defined(QTTEXMACS) || defined (SDLTEXMACS) || (defined(VUETEXMACS) || defined(TAUTEXMACS)) || defined (AQUATEXMACS)
    ren->draw_selection (alt_selection_rects[i] & visible);
#else
    ren->draw_rectangles (alt_selection_rects[i] & visible);
#endif
  }
  for (int i=0; i<N(spell_error_rects); i++) {
    color col= get_env_color (SPELL_ERROR_COLOR);
    ren->set_pencil (pencil (col, ren->pixel));
#if defined (QTTEXMACS) || defined (SDLTEXMACS) || (defined(VUETEXMACS) || defined(TAUTEXMACS)) || defined (AQUATEXMACS)
    ren->draw_selection (spell_error_rects[i] & visible);
#else
    ren->draw_rectangles (spell_error_rects[i] & visible);
#endif
  }
  for (int i=0; i<N(diagnostic_rects); i++) {
    // underlined, at the bottom of each line of the range
    ren->set_pencil (pencil (diagnostic_colors[i], 2 * ren->pixel));
    rectangles l= diagnostic_rects[i] & visible;
    for (; !is_nil (l); l= l->next) {
      rectangle lr (l->item);
      SI y= lr->y1 + ren->pixel;
      ren->line (lr->x1, y, lr->x2, y);
    }
  }
  if (!is_nil (selection_rects)) {
    color col= get_env_color (SELECTION_COLOR);
    if (table_selection) col= get_env_color (TABLE_SELECTION_COLOR);
    ren->set_pencil (pencil (col, ren->pixel));
#if defined(QTTEXMACS) || defined (SDLTEXMACS) || (defined(VUETEXMACS) || defined(TAUTEXMACS)) || defined (AQUATEXMACS)
    ren->draw_selection (selection_rects & visible);
#else
    ren->draw_rectangles (selection_rects & visible);
#endif
  }
}

void
edit_interface_rep::draw_graphics (renderer ren) {
  if (got_focus || full_screen) {
    cursor cu= get_cursor ();
    if (over_graphics (cu->ox, cu->oy) && inside_active_graphics ()) {
      eval ("(graphics-reset-context 'graphics-cursor)");
      draw_graphical_object (ren);
      string tm_curs= as_string (eval ("graphics-texmacs-pointer"));
      if (tm_curs != "none") {
        if (tm_curs == "graphics-cross") {
          ren->set_pencil (pencil (red, pixel));
          ren->line (cu->ox, cu->oy-5*pixel, cu->ox, cu->oy+5*pixel);
          ren->line (cu->ox-5*pixel, cu->oy, cu->ox+5*pixel, cu->oy);
        }
        else if (tm_curs == "graphics-cross-arrows") {
          int s= 6*pixel, a= 2*pixel;
          ren->set_pencil (pencil (red, pixel));
          ren->line (cu->ox, cu->oy-s, cu->ox, cu->oy+s);
          ren->line (cu->ox-s, cu->oy, cu->ox+s, cu->oy);
          ren->line (cu->ox, cu->oy-s,cu->ox-a, cu->oy-s+a);
          ren->line (cu->ox, cu->oy-s, cu->ox+a, cu->oy-s+a);
          ren->line (cu->ox, cu->oy+s, cu->ox-a, cu->oy+s-a);
          ren->line (cu->ox, cu->oy+s, cu->ox+a, cu->oy+s-a);
          ren->line (cu->ox-s, cu->oy, cu->ox-s+a, cu->oy+a);
          ren->line (cu->ox-s, cu->oy, cu->ox-s+a, cu->oy-a);
          ren->line (cu->ox+s, cu->oy, cu->ox+s-a, cu->oy+a);
          ren->line (cu->ox+s, cu->oy, cu->ox+s-a, cu->oy-a);
        }
      }
    }
    else eval ("(graphics-reset-context 'text-cursor)");
  }
}

void
edit_interface_rep::draw_keys (renderer ren) {
  if (kbd_show_keys && got_focus && N(kbd_shown_keys) > 0 &&
      !is_nil (keys_rects) &&
      vy2 - vy1 > 3 * (keys_rects->item->y2 - keys_rects->item->y1)) {
    string s;
    for (int i=0; i<N(kbd_shown_keys); i++) {
      if (i>0) s << " ";
      s << kbd_shown_keys[i];
    }
    tree rew= HOST->kbd_system_rewrite (s);
    if (!is_concat (rew)) rew= tree (CONCAT, rew);
    string ns;
    for (int i=0; i<N(rew); i++) {
      tree t= rew[i];
      while (is_compound (t, "render-key") || is_func (t, WITH))
        t= t[N(t)-1];
      if (is_atomic (t)) {
        if (N(ns) != 0) ns << "  ";
        ns << t->label;
      }
    }
    ren->set_background (rgb_color (240, 224, 208));
    rectangle r= keys_rects->item;
    ren->clear (r->x1, r->y1, r->x2, r->y2);
    font fn;
    if (use_macos_fonts ()) {
      tree t= tuple ("apple-lucida", "ss", "medium", "right");
      t << tree ("14") << tree ("600");
      fn= find_font (t);
    }
    else {
      tree t= tuple ("pagella", "rm", "medium", "right");
      t << tree ("14") << tree ("600");
      fn= find_font (t);
    }
    metric ex;
    fn->get_extents (ns, ex);
    SI dx= (r->x2 - r->x1 + ex->x1 - ex->x2) >> 1;
    SI dy= (r->y2 - r->y1) / 3;
    SI dp= 25 * pixel;
    if ((ex->x2 - ex->x1 + dp) > (r->x2 - r->x1))
      dx= r->x2 - r->x1 + ex->x1 - ex->x2 - dp;
    ren->set_pencil (pencil (rgb_color (0, 0, 64)));
    fn->draw (ren, ns, r->x1 + dx, r->y1 + dy);
  }
}

void
edit_interface_rep::draw_pre (renderer win, renderer ren, rectangle r) {
  // draw surroundings
  draw_background (ren, r->x1, r->y1, r->x2, r->y2);
  draw_surround (ren, r);

  // predraw cursor
  draw_cursor (ren);
  rectangles l= copy_always;
  while (!is_nil (l)) {
    rectangle lr (l->item);
    win->put_shadow (ren, lr->x1, lr->y1, lr->x2, lr->y2);
    l= l->next;
  }
}

void
edit_interface_rep::draw_post (renderer win, renderer ren, rectangle r) {
  win->set_zoom_factor (zoomf);
  ren->set_zoom_factor (zoomf);
  draw_context (ren, r);
  draw_overflow (ren);
  draw_env (ren);
  draw_selection (ren, r);
  draw_graphics (ren);
  draw_cursor (ren); // the text cursor must be drawn over the graphical object
  draw_user_cursors (ren);
  draw_keys (ren);
  ren->reset_zoom_factor ();
  win->reset_zoom_factor ();
}

void
edit_interface_rep::draw_with_shadow (renderer win, rectangle r) {
  rectangle sr= r * magf;
  win->new_shadow (shadow);
  win->get_shadow (shadow, sr->x1, sr->y1, sr->x2, sr->y2);
  renderer ren= shadow;

  rectangles l;
  win->set_zoom_factor (zoomf);
  ren->set_zoom_factor (zoomf);
  draw_pre (win, ren, r);
  draw_text (ren, l);
  ren->reset_zoom_factor ();
  win->reset_zoom_factor ();

  if (gui_interrupted ()) {
    ren->set_zoom_factor (zoomf);
    l= l & rectangles (translate (r, ren->ox, ren->oy));
    simplify (l);
    copy_always= translate (copy_always, ren->ox, ren->oy);
    while (!is_nil (copy_always)) {
      l= rectangles (copy_always->item, l);
      copy_always= copy_always->next;
    }
    ren->reset_zoom_factor ();

    draw_post (win, ren, r);
    while (!is_nil(l)) {
      SI x1= ((SI) (l->item->x1 * magf)) - ren->ox - PIXEL;
      SI y1= ((SI) (l->item->y1 * magf)) - ren->oy - PIXEL;
      SI x2= ((SI) (l->item->x2 * magf)) - ren->ox + PIXEL;
      SI y2= ((SI) (l->item->y2 * magf)) - ren->oy + PIXEL;
      ren->outer_round (x1, y1, x2, y2);
      win->put_shadow (ren, x1, y1, x2, y2);
      l= l->next;
    }
  }
}

void
edit_interface_rep::draw_with_stored (renderer win, rectangle r) {
  //cout << "Redraw " << (r*magf/PIXEL) << "\n";

  /* Verify whether the backing store is still valid */
  if (!is_nil (stored_rects)) {
    SI w1, h1, w2, h2;
    win    -> get_extents (w1, h1);
    stored -> get_extents (w2, h2);
    if (stored->ox != win->ox || stored->oy != win->oy ||
        w1 != w2 || h1 != h2) {
      // cout << "x"; cout.flush ();
      stored_rects= rectangles ();
    }
  }

  /* Either draw with backing store or regenerate */
  rectangle sr= r * magf;
  if (is_nil (rectangles (r) - stored_rects) && !is_nil (stored_rects)) {
    // cout << "*"; cout.flush ();
    win->new_shadow (shadow);
    win->get_shadow (shadow, sr->x1, sr->y1, sr->x2, sr->y2);
    shadow->put_shadow (stored, sr->x1, sr->y1, sr->x2, sr->y2);
    draw_post (win, shadow, r);
    win->put_shadow (shadow, sr->x1, sr->y1, sr->x2, sr->y2);
  }
  else {
    // cout << "."; cout.flush ();
    draw_with_shadow (win, r);
    if (!gui_interrupted ()) {
      if (inside_active_graphics ()) {
        shadow->new_shadow (stored);
        shadow->get_shadow (stored, sr->x1, sr->y1, sr->x2, sr->y2);
        //stored_rects= /*stored_rects |*/ rectangles (r);
        stored_rects= simplify (rectangles (r, stored_rects));
        //cout << "Stored: " << stored_rects << "\n";
        //cout << "M"; cout.flush ();
      }
      draw_post (win, shadow, r);
      win->put_shadow (shadow, sr->x1, sr->y1, sr->x2, sr->y2);
    }
    else draw_post (win, win, r);
  }
}

/******************************************************************************
* event handlers
******************************************************************************/

void
edit_interface_rep::handle_clear (renderer win, SI x1, SI y1, SI x2, SI y2) {
  x1= (SI) (x1 / magf); y1= (SI) (y1 / magf);
  x2= (SI) (x2 / magf); y2= (SI) (y2 / magf);
  win->set_zoom_factor (zoomf);
  draw_background (win, max (eb->x1, x1), max (eb->y1, y1),
                        min (eb->x2, x2), min (eb->y2, y2));
  draw_surround (win, rectangle (x1, y1, x2, y2));
  win->reset_zoom_factor ();
}

void
edit_interface_rep::handle_repaint (renderer win, SI x1, SI y1, SI x2, SI y2) {
  // (an editor whose view was deleted while its widget is shown, #663)
  if (buf == NULL) return;
  if (is_nil (eb)) apply_changes ();
  if (env_change != 0) {
    std_warning << "Invalid situation (" << env_change << ")"
                << " in edit_interface_rep::handle_repaint\n";
    return;
  }

  /*
  // In the past, we used the code below in order to hide the trace of
  // a moving cursor. This code is now incorrect, because the rectangle
  // (x1, y1)--(x2, y2) does not correspond to the repaint region clipping.
  // Nevertheless, the code seems no longer necessary. In case it would be,
  // it should be moved somewhere inside the internal repaint routines.
  SI extra= 3 * get_init_int (FONT_BASE_SIZE) * PIXEL * magf / 2;
  SI X1= (x1-extra) / magf, Y1= (y1-extra) / magf;
  SI X2= (x2+extra) / magf, Y2= (y2+extra) / magf;
  draw_with_stored (rectangle (X1, Y1, X2, Y2));
  */

  // cout << "Repainting\n";
  double prof_t= edit_profile.on ? edit_profile_now () : 0;
  draw_with_stored (win, rectangle (x1, y1, x2, y2) /magf);
  if (edit_profile.on)
    cout << "edit-profile repaint: " << (x2 - x1) / PIXEL << " x " << (y2 - y1) / PIXEL
         << " in " << edit_profile_now () - prof_t << " ms"
         << (gui_interrupted () ? " (interrupted)" : "") << LF;
  if (last_change-last_update > 0)
    last_change = texmacs_time ();
  // cout << "Repainted\n";
}
