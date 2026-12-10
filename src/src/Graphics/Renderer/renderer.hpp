
/******************************************************************************
* MODULE     : renderer.hpp
* DESCRIPTION: Abstract graphical rendering primitives
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef RENDERER_H
#define RENDERER_H
#include "bitmap_font.hpp"
#include "url.hpp"
#include "pencil.hpp"
#include "brush.hpp"
#include "picture.hpp"
#include "scalable.hpp"
#include "spacial.hpp"
#include "path.hpp"

#define PIXEL          256
#define PICTURE_ZOOM   1.0

/******************************************************************************
* The abstract renderer class
******************************************************************************/

class renderer_rep;
typedef renderer_rep* renderer;
class x_drawable_rep;
class qt_renderer_rep;
class rectangle;
class frame;
typedef list<rectangle> rectangles;
extern int std_shrinkf;

/******************************************************************************
* Tagged PDF (docs/pdf-tagging.md): the structure of what is drawn
******************************************************************************/

// A structure element: key names it (the place of its node in the
// document), role is its standard type (Document, P, H2, Formula, L...),
// alt its alternate description, pos the place of its node, for the order
// of the elements
struct tag_node {
  string key, role, alt;
  path   pos;
  string attrs;   // integer attributes of the table: "ColSpan=2 RowSpan=3"
  bool   own_alt; // the alternative text is the user's (not a caption's)
  bool   picture; // the element of an image itself
  tag_node (): own_alt (false), picture (false) {}
  tag_node (string k, string r, path p, string a= ""):
    key (k), role (r), alt (a), pos (p), own_alt (false), picture (false) {}
};
inline bool operator == (const tag_node& a, const tag_node& b) {
  return a.key == b.key; }
inline bool operator != (const tag_node& a, const tag_node& b) {
  return a.key != b.key; }

// What a tagging renderer asks about what it draws (made by print_doc)
class tagger_rep {
public:
  virtual ~tagger_rep () {}
  // the elements around the content of the box of inverse path ip, the
  // outermost (the document) first, and the place of that content; none
  // for an artifact (a header, a footer, a page number)
  virtual array<tag_node> resolve (path ip, path& pos) = 0;
  // the cells of the row at pos which are not covered by a span (TD)
  virtual array<tag_node> row_cells (path pos) = 0;
  virtual string language () = 0;   // of the document, as en or de-CH
  virtual string title () = 0;
  // the places of the pictures drawn without an alternative text of the
  // user's, in the body (they are described by a caption or a file name)
  virtual array<path> pictures_without_alt () { return array<path> (); }
};

// What the last tagged PDF drew (print_doc, for pdf-tag-check): whether a
// tagged PDF was made, the places of its pictures without an alternative
// text of the user's in the body which it printed, those pictures, the
// included files which hold them and the marks of pdf-tag-check on them
bool          pdf_tag_printed ();
array<path>   pdf_tag_printed_places ();
array<tree>   pdf_tag_printed_images ();
array<string> pdf_tag_printed_files ();
array<string> pdf_tag_printed_sources ();
void          pdf_tag_printed_reset ();

class renderer_rep {
public:
  SI  ox, oy;               // origin
  SI  cx1, cy1, cx2, cy2;   // visible region (clipping)
  bool is_screen;           // flag for renderers on screen
  double pixel_ratio;       // device pixel ratio
  double zoomf;             // zoom factor
  int shrinkf;              // shrinking factor
  int pixel;                // size of a pixel on the screen
  int retina_pixel;         // size of a pixel on a retina screen
  int brushpx;              // (hack) -1 or size of a pixel for patterns
  int thicken;              // extra thinkening when anti-aliasing characters
  renderer master;          // master renderer in case of shadow renderers
  rectangles clip_stack;    // stack with clipping regions
  int cur_page;             // current page number
  tagger_rep* tagger;       // a tagging renderer: the structure, or NULL
  path tag_ip;              // ... and the inverse path of the box drawn
  string glyph_src;         // the text of the next glyph (begin_glyph_source)
  int    glyph_src_depth;   // ... how many fonts said it, the outermost first
  bool   glyph_src_taken;   // ... and whether a glyph took it
  string glyph_txt;         // the text of several glyphs (begin_glyph_text)
  int    glyph_txt_depth;   // ... how many fonts said it, the outermost first
  bool   glyph_txt_taken;   // ... whether the first glyph took it
  bool   glyph_txt_busy;    // ... and whether a glyph is drawn with it

public:
  renderer_rep (bool screen_flag, double pixel_ratio= 1);
  virtual ~renderer_rep ();
  virtual bool is_started ();
  virtual void* get_handle ();
  virtual void* get_data_handle ();

  /* coordinate system */
  void set_origin (SI x, SI y);
  void move_origin (SI dx, SI dy);
  virtual void set_zoom_factor (double zoom, bool safe= true);
  void reset_zoom_factor ();
  void set_shrinking_factor (int sf);
  virtual void set_transformation (frame fr);
  virtual void reset_transformation ();

  /* clipping */
  virtual void get_clipping (SI &x1, SI &y1, SI &x2, SI &y2);
  virtual void set_clipping (SI x1, SI y1, SI x2, SI y2, bool restore= false);
  void extra_clipping (SI x1, SI y1, SI x2, SI y2);
  void clip (SI x1, SI y1, SI x2, SI y2);
  void unclip ();

  /* reencoding and rounding */
  virtual void decode (SI& x, SI& y);
  virtual void encode (SI& x, SI& y);
  virtual void decode (SI x, SI y, double& rx, double& ry);
  virtual void encode (double x, double y, SI& rx, SI& ry);
  void round (SI& x, SI& y);
  void inner_round (SI& x1, SI& y1, SI& x2, SI& y2);
  void outer_round (SI& x1, SI& y1, SI& x2, SI& y2);
  friend void abs_round (SI& l);
  friend void abs_round (SI& x, SI& y);
  friend void abs_inner_round (SI& x1, SI& y1, SI& x2, SI& y2);
  friend void abs_outer_round (SI& x1, SI& y1, SI& x2, SI& y2);
  bool is_visible (SI x1, SI y1, SI x2, SI y2);

  /* graphical state */
  virtual pencil get_pencil () = 0;
  virtual brush get_brush ();
  virtual brush get_background () = 0;
  virtual void set_pencil (pencil p) = 0;
  virtual void set_brush (brush b);
  virtual void set_background (brush b) = 0;

  /* drawing */
  virtual void clear_device (SI x1, SI y1, SI x2, SI y2) = 0; // device background
  virtual void draw (int char_code, font_glyphs fn, SI x, SI y) = 0;
  virtual void line (SI x1, SI y1, SI x2, SI y2) = 0;
  virtual void lines (array<SI> x, array<SI> y) = 0;
  virtual void clear (SI x1, SI y1, SI x2, SI y2) = 0;
  virtual void clear_pattern (SI mx1, SI my1, SI mx2, SI my2,
                              SI x1, SI y1, SI x2, SI y2);
  virtual void clear_pattern (SI x1, SI y1, SI x2, SI y2);
  virtual void fill (SI x1, SI y1, SI x2, SI y2) = 0;
  virtual void arc (SI x1, SI y1, SI x2, SI y2, int alpha, int delta) = 0;
  virtual void fill_arc (SI x1, SI y1, SI x2, SI y2, int alpha, int delta) = 0;
  virtual void polygon (array<SI> x, array<SI> y, bool convex=true) = 0;
  virtual void rounded_rectangle (SI x1, SI y1, SI x2, SI y2,
                                  SI r_tl, SI r_tr, SI r_br, SI r_bl,
                                  bool filled);
  virtual void draw_triangle (SI x1, SI y1, SI x2, SI y2, SI x3, SI y3);
  virtual void draw_spacial (spacial obj);
  virtual void draw_rectangles (rectangles rs);
  virtual void draw_selection (rectangles rs);

  /* shadowing and copying rectangular regions across renderers */
  virtual void fetch (SI x1, SI y1, SI x2, SI y2, renderer ren, SI x, SI y)=0;
  virtual void new_shadow (renderer& ren) = 0;
  virtual void delete_shadow (renderer& ren) = 0;
  virtual void get_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) = 0;
  virtual void put_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) = 0;
  virtual void apply_shadow (SI x1, SI y1, SI x2, SI y2) = 0;

  /* images */
  virtual renderer shadow (picture & pic, SI x1, SI y1, SI x2, SI y2);
  virtual renderer shadow (scalable& im , SI x1, SI y1, SI x2, SI y2);
  virtual void draw_picture  (picture  pic, SI x, SI y, int alpha= 255);
  virtual void draw_scalable (scalable im , SI x, SI y, int alpha= 255);

  /* special routines for printers */
  virtual bool is_printer ();
  virtual bool compiled_extensions ();
  virtual void get_extents (SI& w, SI& h);
  virtual void set_page_nr (int nr);
  virtual void next_page ();
  virtual void anchor (string label, SI x1, SI y1, SI x2, SI y2);
  virtual void href (string label, SI x1, SI y1, SI x2, SI y2);
  virtual void embed_video (url u, int ms, bool repeat,
                            SI x1, SI y1, SI x2, SI y2);
  virtual void toc_entry (string kind, string title, SI x, SI y);
  // the characters (in Cork) which the drawings until end_actual_text stand
  // for, as the text of a PDF ("" for none: the layers of an emoji)
  virtual void begin_actual_text (string s);
  virtual void end_actual_text ();
  // the characters (in Cork) which the glyph drawn next, until
  // end_glyph_source, stands for, for the text of a PDF (#950): the fonts
  // which know them say them around the drawing of a glyph, the outermost
  // deciding (a math font says "<b-x>" around the x of cmmib it draws for
  // it, where the TeX font would say "x"), and the writer takes them for
  // that glyph only (take_glyph_source; "" when nothing is said, or when
  // the glyph drawn is a second one)
  void begin_glyph_source (string s);
  void end_glyph_source ();
  string take_glyph_source ();
  // the characters (in Cork) which the glyphs drawn until end_glyph_text
  // stand for together (a negation, = and /; a delimiter of pieces): the
  // writer gives them to the first glyph and nothing to the others, each
  // with an /ActualText of its own (a span around all of them is read by
  // Preview as the text of the first, the others then read from the map)
  void begin_glyph_text (string s);
  void end_glyph_text ();
  bool take_glyph_text (string& s);
  // a glyph as text only, invisible (the characters of an emoji drawn in
  // layers, for the text of a PDF), its width scaled by hscale: nothing on
  // a screen
  virtual void draw_invisible (int char_code, font_glyphs fn, SI x, SI y,
                               double hscale= 1.0);
  virtual void set_metadata (string kind, string val);
  // whether the renderer writes a tagged PDF when given a tagger
  virtual bool supports_tagging ();
};

// The characters which a source (begin_glyph_source) stands for, or none
// when it says nothing a reader would understand: a symbol of no Unicode
// character (<big-sum-2>), a control, a private use or no character
array<int> glyph_source_unicode (string s);
// ... as the map of a font gives them for a glyph: a ligature of three
// letters as its presentation form (ffi as U+FB03), which a reader of the
// maps reads, Ghostscript reading three letters wrongly, the /ActualText
// spelling it
array<int> glyph_source_map (array<int> u);

/* native pictures and rendering on pictures */
renderer picture_renderer (picture p, double zoom);
renderer scalable_renderer (scalable im);
void delete_renderer (renderer ren);

double normal_zoom (double zoom);
void abs_round (SI& l);
void abs_round (SI& x, SI& y);
void abs_inner_round (SI& x1, SI& y1, SI& x2, SI& y2);
void abs_outer_round (SI& x1, SI& y1, SI& x2, SI& y2);

extern bool reverse_colors;
void reverse (int& r, int& g, int& b);

#if QT_VERSION >= 0x060000
const bool   retina_manual= false;
const bool   retina_iman  = false;
const int    retina_factor= 1;
const int    retina_zoom  = 1;
const int    retina_icons = 1;
const double retina_scale = 1.0;
#else
extern bool   retina_manual;
extern bool   retina_iman;
extern int    retina_factor;
extern int    retina_zoom;
extern int    retina_icons;
extern double retina_scale;
#endif
int    get_retina_factor ();   // MacOS style
int    get_retina_zoom ();     // GNU/Linux and Windows style
int    get_retina_icons ();
double get_retina_scale ();
void   set_retina_factor (int f);
void   set_retina_zoom (int z);
void   set_retina_icons (int i);
void   set_retina_scale (double s);

// An MP4 video of the frames of the animated image u, each during ms
// milliseconds, for a PDF (ImageMagick and ffmpeg); url_none () when it
// cannot be made. The file is added to temps, to be removed by the caller.
url video_for_pdf (url u, int ms, array<url>& temps);

#endif // defined RENDERER_H
