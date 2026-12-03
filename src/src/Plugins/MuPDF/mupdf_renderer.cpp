
/******************************************************************************
* MODULE     : mupdf_renderer.cpp
* DESCRIPTION: Raster device with MuPDF
* COPYRIGHT  : (C) 2022 Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "mupdf_renderer.hpp"
#include <vector>
#include <functional>
#include <string>
#include "analyze.hpp"
#include "iterator.hpp" // mupdf_image_gc
#include "image_files.hpp"
#include "file.hpp"
#include "image_files.hpp"
#include "services.hpp"
#include "frame.hpp"

#include "Freetype/tt_file.hpp"
#include "Freetype/free_type.hpp"


#include <mupdf/pdf.h>

#include "mupdf_picture.hpp"
#include "boot.hpp"

// MuPDF errors and warnings go to the log (an error thrown outside a fz_try
// block still terminates the process, see mupdf_picture.cpp)
static void
mupdf_error_callback (void* user, const char* message) {
  (void) user;
  cout << "TeXmacs] MuPDF error: " << message << LF;
}

static void
mupdf_warning_callback (void* user, const char* message) {
  (void) user;
  cout << "TeXmacs] MuPDF warning: " << message << LF;
}

// manage a single global context for fitz
fz_context*
mupdf_context () {
  static fz_context *ctx= NULL;
  if (!ctx) {
    ctx= fz_new_context (NULL, NULL, FZ_STORE_UNLIMITED);
    fz_set_error_callback (ctx, mupdf_error_callback, NULL);
    fz_set_warning_callback (ctx, mupdf_warning_callback, NULL);
    // the readers of documents (PDF, SVG), for the pictures which are
    // opened as documents (mupdf_picture.cpp: their size, their pixels)
    // and the SVG converted to PDF (mupdf_pdf_renderer.cpp). They were
    // registered by the latter only: a PDF or SVG picture failed ("No
    // document handlers registered") until an SVG had been converted
    fz_try (ctx) { fz_register_document_handlers (ctx); }
    fz_catch (ctx) {
      cout << "TeXmacs] MuPDF cannot register its document handlers: "
           << fz_caught_message (ctx) << LF;
    }
  }
  return ctx;
}

// load a font file, NULL if MuPDF cannot (fz_throw outside fz_try would
// terminate the process)
static fz_font*
mupdf_font_from_file (const char* path) {
  fz_context* ctx= mupdf_context ();
  fz_font* font= NULL;
  fz_var (font);
  fz_try (ctx) {
    font= fz_new_font_from_file (ctx, NULL, path, 0, 0);
  }
  fz_catch (ctx) {
    font= NULL;
    cout << "TeXmacs] MuPDF cannot load font " << path << ": "
         << fz_caught_message (ctx) << LF;
  }
  return font;
}

// global auxiliary document needed to invoke some functions
pdf_document*
mupdf_document () {
  static pdf_document *doc= NULL;
  if (!doc) {
    fz_context *ctx= mupdf_context ();
    fz_var (doc);
    fz_try (ctx) {
      doc= pdf_create_document (ctx);
    }
    fz_catch (ctx) {
      doc= NULL;
      cout << "TeXmacs] MuPDF cannot create the auxiliary document: "
           << fz_caught_message (ctx) << LF;
    }
  }
  return doc;
}


void
snapshot_pixmap (fz_context *ctx, fz_pixmap *pix) {
  static int i=0;
  string str = "/Users/mgubi/snapshot-";
  str << as_string (i) << ".png";
  i = (i+1) % 1000;
  c_string cstr (str);
  fz_output *out;
  fz_pixmap *rgb_pix;
  fz_var (out);
  fz_var (rgb_pix);
  fz_try (ctx) {
    rgb_pix = fz_convert_pixmap(ctx, pix, fz_device_rgb (ctx),
                                                NULL, NULL, fz_default_color_params, 1);
    out= fz_new_output_with_path (ctx, cstr, 0);
    fz_write_pixmap_as_png (ctx, out, rgb_pix);
  }
  fz_always (ctx) {
    fz_drop_pixmap (ctx, rgb_pix);
    fz_close_output (ctx, out);
    fz_drop_output (ctx, out);
  }
  fz_catch (ctx) {
    const char* error_msg = fz_caught_message(ctx);
    cout << "Fitz error in snapshot_pixmap: " << error_msg << LF;
  }
}

// A benchmark (tau_dry in src/Tau/tau_gui.cpp, misc/tau/test/render-bench.mjs):
// when it is on, what is drawn is written down as the commands of a
// display list would be (their kind and the size of their arguments, in a
// buffer) and not drawn. The time of a repaint is then what the editor
// spends to say what is to be drawn, without the drawing itself.
bool mupdf_dry= false;
long mupdf_dry_n[6]= { 0, 0, 0, 0, 0, 0 };
long mupdf_dry_bytes= 0;
static inline bool
mupdf_dry_op (int kind, int bytes) {
  if (!mupdf_dry) return false;
  static unsigned char buf[1 << 16];
  static int pos= 0;
  if (bytes > (1 << 15)) bytes= 1 << 15;
  if (pos + bytes > (1 << 16)) pos= 0;
  memset (buf + pos, kind + 1, bytes);
  pos += bytes;
  mupdf_dry_n[kind]++;
  mupdf_dry_bytes += bytes;
  return true;
}

// A prototype (src/Tau, misc/tau/test/render-bench.mjs --gpu): when it is
// on, what is drawn is recorded as a list of commands in the pixels of the
// view, which the page draws with its canvas (on the GPU), instead of being
// drawn here. A glyph is sent once, as its coverage (an id, its width and
// height, then a byte a pixel), and then named by its id. The commands are
// integers: 1 a rectangle (x1, y1, x2, y2, rgba), 2 a glyph (id, left, top,
// rgba), 3 a line (n, width in 1/16 pixel, rgba, then n points), 4 a filled
// polygon (n, rgba, n points), 5 an arc (x1, y1, x2, y2, start and length
// in 1/64 degree, width in 1/16 pixel, rgba, filled), 6 the clip (x1, y1,
// x2, y2), 7 a picture which is not drawn (x1, y1, x2, y2), 8 a picture
// (id, left, top, alpha), 9 a transformation which applies to what follows
// (six floats, as their bits: the matrix of PDF which MuPDF concatenates,
// in the space of to_x and to_y, y up), 10 the one before again. A picture
// is sent once too, as its pixels (an id, its width and height, then RGBA,
// not premultiplied), named by what it is (the file of an image and its
// size on the screen) when the renderer knows it.
bool mupdf_record= false;
std::vector<int> mupdf_record_ops;
std::string mupdf_record_glyphs;
std::string mupdf_record_images;
static hashmap<string,int> record_image_id (0);
static int record_image_next= 1;
static string record_image_key; // what the next picture is (draw_scalable)
// the transformations which apply (composed, in the space of to_x and to_y),
// and the clip in the pixels of the view when each began: a clip set under
// a transformation is said in the pixels of the view, within that one
static std::vector<std::vector<double> > record_mats;
static std::vector<std::vector<int> > record_outer;
static std::vector<int> record_clip= { -(1 << 24), -(1 << 24), 1 << 24, 1 << 24 };
static hashmap<string,int> record_glyph_id (0);
static std::vector<int> record_glyph_place; // per id: mode, a, b, h

static inline int
record_rgba (color c) {
  int r, g, b, a;
  get_rgb_color (c, r, g, b, a);
  return (int) (((unsigned) r << 24) | ((unsigned) g << 16) |
                ((unsigned) b << 8) | (unsigned) a);
}

static inline void
record_int (std::string& s, int v) {
  s.push_back ((char) (v & 255)); s.push_back ((char) ((v >> 8) & 255));
  s.push_back ((char) ((v >> 16) & 255)); s.push_back ((char) ((v >> 24) & 255));
}

/******************************************************************************
* Fitz pixmaps
******************************************************************************/

struct mupdf_pixmap_rep: concrete_struct {
  fz_pixmap *img;
  SI xo,yo;
  int w,h;
  mupdf_pixmap_rep (fz_pixmap* img2, SI xo2, SI yo2, int w2, int h2)
    : img (img2), xo (xo2), yo (yo2), w (w2), h (h2) {
    fz_keep_pixmap (mupdf_context (), img); }
  ~mupdf_pixmap_rep() { fz_drop_pixmap (mupdf_context (), img); }
  friend class mupdf_pixmap;
};

class mupdf_pixmap {
  CONCRETE_NULL (mupdf_pixmap);
  mupdf_pixmap (fz_pixmap* img2, SI xo2, SI yo2, int w2, int h2):
    rep (tm_new<mupdf_pixmap_rep> (img2, xo2, yo2, w2, h2)) {}
};

CONCRETE_NULL_CODE (mupdf_pixmap);

/******************************************************************************
* Fitz images
******************************************************************************/

struct mupdf_image_rep: concrete_struct {
  int w, h, xo, yo;
  fz_image *img;
  mupdf_image_rep (fz_image* img2)
    : w (0), h (0), xo (0), yo (0), img (img2) {
    if (img == NULL) return; // an image which could not be loaded
    fz_keep_image (mupdf_context (), img);
    // get pixmap size
    fz_pixmap *pix= mupdf_pixmap_from_image (img);
    if (pix != NULL) {
      w= fz_pixmap_width (mupdf_context (), pix);
      h= fz_pixmap_height (mupdf_context (), pix);
      fz_drop_pixmap (mupdf_context (), pix);
    }
  }
  ~mupdf_image_rep() { fz_drop_image (mupdf_context (), img); }
  friend class mupdf_image;
};

class mupdf_image {
  CONCRETE_NULL (mupdf_image);
  mupdf_image (fz_image* img2):
    rep (tm_new<mupdf_image_rep> (img2)) {}
};

CONCRETE_NULL_CODE (mupdf_image);

/******************************************************************************
* pdf patterns
******************************************************************************/

struct mupdf_pattern_rep: concrete_struct {
  pdf_pattern *pat;
  mupdf_pattern_rep (pdf_pattern* _pat)
    : pat (_pat) {
    pdf_keep_pattern (mupdf_context (), pat);
  }
  ~mupdf_pattern_rep() { pdf_drop_pattern (mupdf_context (), pat); }
  friend class mupdf_pattern;
};

class mupdf_pattern {
  CONCRETE_NULL (mupdf_pattern);
  mupdf_pattern (pdf_pattern* _pat):
    rep (tm_new<mupdf_pattern_rep> (_pat)) {}
};

CONCRETE_NULL_CODE (mupdf_pattern);

/******************************************************************************
* pdf figures, drawn as drawing
******************************************************************************/

// A PDF figure as a form XObject. Each lives in the document it was read
// from -- read into memory, so that no file stays open -- and the form is
// made there, around the contents and the resources of the first page;
// dropping the form drops the document, and the memory with it (a form
// grafted into the one auxiliary document would stay there for good).
struct mupdf_form_rep: concrete_struct {
  pdf_document *doc;
  pdf_obj *xo;
  mupdf_form_rep (pdf_document* doc2, pdf_obj* xo2): doc (doc2), xo (xo2) {}
  ~mupdf_form_rep () {
    pdf_drop_obj (mupdf_context (), xo);
    pdf_drop_document (mupdf_context (), doc);
  }
  friend class mupdf_form;
};

class mupdf_form {
  CONCRETE_NULL (mupdf_form);
  mupdf_form (pdf_document* doc2, pdf_obj* xo2):
    rep (tm_new<mupdf_form_rep> (doc2, xo2)) {}
};

CONCRETE_NULL_CODE (mupdf_form);

/******************************************************************************
* pdf fonts
******************************************************************************/

struct mupdf_font_rep: concrete_struct {
  pdf_font_desc *fn;
  mupdf_font_rep (pdf_font_desc* _fn)
    : fn (_fn) {
    pdf_keep_font (mupdf_context (), fn);
  }
  ~mupdf_font_rep() { pdf_drop_font (mupdf_context (), fn); }
  friend class mupdf_font;
};

class mupdf_font {
  CONCRETE_NULL (mupdf_font);
  mupdf_font (pdf_font_desc* _fn):
    rep (tm_new<mupdf_font_rep> (_fn)) {}
};

CONCRETE_NULL_CODE (mupdf_font);

/******************************************************************************
* Global support variables for all mupdf_renderers
******************************************************************************/

// bitmaps of all characters
static hashmap<basic_character, mupdf_image> character_image;

// caches
static hashmap<unsigned long long int, mupdf_image> picture_pool;
static hashmap<tree, mupdf_image>  image_pool;
static hashmap<tree, mupdf_pattern> pattern_pool; // by pattern_key
static hashmap<tree, mupdf_image> pattern_image_pool;
static hashmap<tree, mupdf_form> form_pool; // nil: MuPDF cannot read it
static void form_cache_forget (string name);  // the figures kept drawn
static hashmap<string, mupdf_font> native_fonts;

// Garbage collect the cached images whose name matches (image_gc in
// gui.hpp; the keys of the pools are tuples whose first element is the
// name of the file). "*" flushes everything.
void mupdf_image_gc (string name) {
  if (name == "*" || name == "") {
    image_pool= hashmap<tree, mupdf_image> ();
    pattern_pool= hashmap<tree, mupdf_pattern> ();
    pattern_image_pool= hashmap<tree, mupdf_image> ();
    form_pool= hashmap<tree, mupdf_form> ();
    form_cache_forget ("*");
    return;
  }
  array<tree> gone;
  iterator<tree> it= iterate (image_pool);
  while (it->busy ()) {
    tree key= it->next ();
    if (N(key) > 0 && is_atomic (key[0]) && occurs (name, key[0]->label))
      gone << key;
  }
  for (int i= 0; i < N(gone); i++) image_pool->reset (gone[i]);
  gone= array<tree> ();
  it= iterate (pattern_image_pool);
  while (it->busy ()) {
    tree key= it->next ();
    if (N(key) > 0 && is_atomic (key[0]) && occurs (name, key[0]->label))
      gone << key;
  }
  for (int i= 0; i < N(gone); i++) pattern_image_pool->reset (gone[i]);
  gone= array<tree> ();
  it= iterate (form_pool);
  while (it->busy ()) {
    tree key= it->next ();
    if (N(key) > 0 && is_atomic (key[0]) && occurs (name, key[0]->label))
      gone << key;
  }
  for (int i= 0; i < N(gone); i++) form_pool->reset (gone[i]);
  form_cache_forget (name);
}

// The fonts of MuPDF made so far are forgotten (fonts_forget in font.hpp):
// one whose file could not be read is kept as having none
void mupdf_fonts_forget () {
  native_fonts= hashmap<string, mupdf_font> ();
}

// flush caches
void del_obj_mupdf_renderer (void)  {
  character_image= hashmap<basic_character, mupdf_image> ();
  image_pool=  hashmap<tree, mupdf_image> ();
  picture_pool= hashmap<unsigned long long int, mupdf_image> ();
  pattern_pool= hashmap<tree, mupdf_pattern> ();
  pattern_image_pool= hashmap<tree, mupdf_image> ();
  form_pool= hashmap<tree, mupdf_form> ();
  form_cache_forget ("*");
  native_fonts= hashmap<string, mupdf_font> ();
}

/******************************************************************************
* mupdf_renderer
******************************************************************************/

mupdf_renderer_rep::mupdf_renderer_rep (int w2, int h2)
  : basic_renderer_rep (true, 1.0, w2, h2),
    pixmap (NULL), dev (NULL), proc (NULL),
    fg (-1), bg (-1),
    lw (-1), clip_level (0), transform_level (0), fill_is_pattern (false),
    proxy (false), in_text (false), cfn ("")
{
  reset_zoom_factor();
}

mupdf_renderer_rep::~mupdf_renderer_rep () {
  end ();
}

void*
mupdf_renderer_rep::get_handle () {
  return (void*) this;
}

void
mupdf_renderer_rep::get_extents (SI& w2, SI& h2) {
  if (pixmap) {
    w2= fz_pixmap_width (mupdf_context (), pixmap);
    h2= fz_pixmap_height (mupdf_context (), pixmap);
  } else {
    w2 = w; h2 = h;
  }
}

void
mupdf_renderer_rep::set_zoom_factor (double zoom, bool safe) {
  // the retina factor is applied here, not through pixel_ratio: the
  // consistency check of the base class does not apply
  (void) safe;
  renderer_rep::set_zoom_factor (retina_factor * zoom, false);
  retina_pixel= pixel * retina_factor;
}

void
mupdf_renderer_rep::begin (void* handle) {
  fz_pixmap *_pixmap= static_cast<fz_pixmap*>(handle);
  if (_pixmap) {
    fz_context *ctx= mupdf_context ();
    if (dev) end ();
    pixmap= _pixmap;
    fz_keep_pixmap (ctx, pixmap);
    w= fz_pixmap_width (ctx, pixmap);
    h= fz_pixmap_height (ctx, pixmap);
    dev= NULL; proc= NULL;
    fz_matrix ctm= fz_make_matrix(1, 0, 0, -1, 0, 0);
    bool ok= mupdf_protected ("mupdf_renderer_rep::begin", [&] () {
      dev= fz_new_draw_device (ctx, fz_identity, pixmap);
      proc= pdf_new_run_processor (ctx, mupdf_document (), dev, ctm, -1, "View", NULL, NULL, NULL, NULL, NULL);
    });
    if (!ok) {
      // the drawing operators need a processor: draw into a 1x1 dummy
      // pixmap instead (if even this fails we are out of memory)
      if (dev != NULL) { fz_drop_device (ctx, dev); dev= NULL; }
      fz_drop_pixmap (ctx, pixmap);
      pixmap= mupdf_new_pixmap (1, 1);
      w= h= 1;
      dev= fz_new_draw_device (ctx, fz_identity, pixmap);
      proc= pdf_new_run_processor (ctx, mupdf_document (), dev, ctm, -1, "View", NULL, NULL, NULL, NULL, NULL);
    }
    
    fg  = -1;
    bg  = -1;
    lw  = -1;
    current_width = -1.0;
    cfn= "";
    in_text = false;
    clip_level = 0;
    transform_level = 0;
    fill_is_pattern = false;
    
    // outmost save of the graphics state
    proc->op_q (mupdf_context (), proc);
    // set scaling suitable for dpi (pdf default is 72)
    proc->op_cm (mupdf_context (), proc, 1, 0, 0, 1, 0, 0);

    //set_origin(0, -500);
    //set_origin (0, h*pixel);
    //set_clipping (0, (int) (-h*pixel), (int) (w*pixel), 0);
  } else {
    debug_std << "mupdf_renderer_rep::begin : invalid pixmap" << LF;
  }
}

void
mupdf_renderer_rep::end () {
  end_text ();
  fz_context* ctx= mupdf_context ();
  // Protected: the device complains -- with an error, not a warning --
  // when a clip is left open (fz_close_device), and an error which nothing
  // catches ends the process. The processor and the device are dropped
  // whatever happens.
  if (proc) {
    mupdf_protected ("mupdf_renderer_rep::end", [&] () {
      // reset set_clipping calls in order to have well formed PDF.
      while (clip_level-- > 0) proc->op_Q (ctx, proc);
      // outmost restore for the graphics state (see begin_page)
      proc->op_Q (ctx, proc);
      pdf_close_processor (ctx, proc);
    });
    clip_level= 0;
    pdf_drop_processor (ctx, proc);
    proc= NULL;
  }
  if (dev) {
    mupdf_protected ("mupdf_renderer_rep::end, device", [&] () {
      fz_close_device (ctx, dev);
    });
    fz_drop_device (ctx, dev);
    dev= NULL;
  }
  if (pixmap) {
    fz_drop_pixmap (mupdf_context (), pixmap);
    pixmap= NULL;
  }
}

// The proxy whose text is pending. The run processor collects the glyphs
// of a text object and draws them at its end (ET); a proxy draws into the
// pixmap of another renderer, which must not use those pixels before.
static mupdf_renderer_rep* proxy_with_text= NULL;
static double glyph_bold ();  // (see below)

void
mupdf_renderer_rep::flush_proxy_text (fz_pixmap* pix) {
  if (proxy_with_text != NULL && proxy_with_text->pixmap == pix)
    proxy_with_text->end_text ();
}

void
mupdf_renderer_rep::begin_text () {
  if (!in_text) {
    in_text= true;
    if (proxy) proxy_with_text= this;
    prev_text_x= to_x(0);
    prev_text_y= to_y(0);
    proc->op_BT (mupdf_context (), proc);
    proc->op_Tm (mupdf_context (), proc, 1, 0, 0, 1, prev_text_x, prev_text_y);
    // filled and stroked (the glyphs made bolder), or filled
    proc->op_Tr (mupdf_context (), proc, glyph_bold () > 0.0 ? 2 : 0);
  }
}

/******************************************************************************
* The glyphs made bolder, as those of the GPU renderer (vue_gpu.cpp) and of
* the Qt port, whose bitmaps of TeXmacs are thickened by shrink: the text is
* filled and stroked (text rendering mode 2), its stroke "gpu glyph boldness"
* pixels wide (0.22 by default; the user space has a pixel a unit); not when
* the glyphs are those of MuPDF ("gpu glyphs" mupdf). TEXMACS_VUE_GLYPHS and
* TEXMACS_VUE_FT_BOLD override the preferences. Not by default in the core
* of Tau: a stroked glyph is not taken from the cache of MuPDF, and the
* views of its pixels were drawn 5 to 25 times slower (2026-10-15); the
* glyphs which it says as commands follow it (mupdf_glyph_bitmap).
******************************************************************************/

#ifdef TAUTEXMACS
#define GLYPH_BOLD_DEFAULT "0"
#else
#define GLYPH_BOLD_DEFAULT "0.22"
#endif

static double mupdf_glyph_bold= -1.0;  // not read yet

static double
read_glyph_bold () {
  string src= get_env ("TEXMACS_VUE_GLYPHS");
  if (N(src) == 0) src= get_user_preference ("gpu glyphs", "freetype");
  if (src == "mupdf") return 0.0;
  string b= get_env ("TEXMACS_VUE_FT_BOLD");
  if (N(b) == 0) b= get_user_preference ("gpu glyph boldness", GLYPH_BOLD_DEFAULT);
  double x= is_double (b) ? as_double (b) : as_double (string (GLYPH_BOLD_DEFAULT));
  return max (0.0, min (x, 2.0));
}

bool
mupdf_follow_glyph_settings () {
  double b= read_glyph_bold ();
  if (b == mupdf_glyph_bold) return false;
  bool changed= (mupdf_glyph_bold >= 0.0);
  mupdf_glyph_bold= b;
  return changed;
}

static double
glyph_bold () {
  if (mupdf_glyph_bold < 0.0) mupdf_follow_glyph_settings ();
  return mupdf_glyph_bold;
}

void
mupdf_renderer_rep::end_text () {
  if (in_text) {
    in_text= false;
    if (proxy_with_text == this) proxy_with_text= NULL;
    proc->op_ET (mupdf_context (), proc);
  }
}

/******************************************************************************
* Transformations
******************************************************************************/

void
mupdf_renderer_rep::set_transformation (frame fr) {
  (void) mupdf_dry_op (4, 52);
  ASSERT (fr->linear, "only linear transformations have been implemented");

  end_text ();

  SI cx1, cy1, cx2, cy2;
  get_clipping (cx1, cy1, cx2, cy2);
  rectangle oclip (cx1, cy1, cx2, cy2);

  // in the user space of to_x and to_y, whose y is up (the ctm of begin
  // flips it), as the PDF renderers: conjugated with a space whose y is
  // down, the rotations went the other way, displaced (#659)
  frame cv= scaling (point (pixel, pixel), point (-ox, -oy));
  frame tr= invert (cv) * fr * cv;
  point o = tr (point (0.0, 0.0));
  point ux= tr (point (1.0, 0.0)) - o;
  point uy= tr (point (0.0, 1.0)) - o;
  //cout << "Set transformation " << o << ", " << ux << ", " << uy << "\n";

  // protected: a q past MuPDF's limit of nested states is an error
  double m[6]= { ux[0], ux[1], uy[0], uy[1], o[0], o[1] };
  if (mupdf_record) {
    mupdf_record_ops.push_back (9);
    for (int i= 0; i < 6; i++) {
      float f= (float) m[i]; int v; memcpy (&v, &f, 4);
      mupdf_record_ops.push_back (v);
    }
    std::vector<double> c (m, m + 6);
    if (!record_mats.empty ()) {
      const std::vector<double>& q= record_mats.back ();
      c= { q[0]*m[0] + q[2]*m[1], q[1]*m[0] + q[3]*m[1],
           q[0]*m[2] + q[2]*m[3], q[1]*m[2] + q[3]*m[3],
           q[0]*m[4] + q[2]*m[5] + q[4], q[1]*m[4] + q[3]*m[5] + q[5] };
    }
    record_mats.push_back (c);
    record_outer.push_back (record_clip);
  }
  fz_context* ctx= mupdf_context ();
  mupdf_protected ("set_transformation", [&] () {
    proc->op_q (ctx, proc);
    proc->op_cm (ctx, proc, m[0], m[1], m[2], m[3], m[4], m[5]);
  });
  transform_level++;

  rectangle nclip= fr [oclip];
  clip (nclip->x1, nclip->y1, nclip->x2, nclip->y2);
}

void
mupdf_renderer_rep::reset_transformation () {
  (void) mupdf_dry_op (4, 4);
  if (mupdf_record) {
    mupdf_record_ops.push_back (10);
    // (before unclip, which gives the clip of before back: not transformed)
    if (!record_mats.empty ()) record_mats.pop_back ();
    if (!record_outer.empty ()) record_outer.pop_back ();
  }
  unclip ();
  fz_context* ctx= mupdf_context ();
  mupdf_protected ("reset_transformation", [&] () { proc->op_Q (ctx, proc); });
  if (transform_level > 0) transform_level--;
  restored_state ();
}

/******************************************************************************
* Clipping
******************************************************************************/

void
mupdf_renderer_rep::set_clipping (SI x1, SI y1, SI x2, SI y2, bool restore) {
  (void) mupdf_dry_op (4, 24);
  renderer_rep::set_clipping (x1, y1, x2, y2, restore);
  if (mupdf_record) {
    SI a1, b1, a2, b2;
    get_clipping (a1, b1, a2, b2);
    std::vector<int> c= { (int) to_x (a1), (int) -to_y (b2), (int) to_x (a2), (int) -to_y (b1) };
    if (!record_mats.empty ()) {
      // (under a transformation: where its corners land, within the clip
      // which was there when the transformation began)
      const std::vector<double>& q= record_mats.back ();
      double xs[2]= { to_x (a1), to_x (a2) }, ys[2]= { to_y (b1), to_y (b2) };
      double lx= 1e30, ly= 1e30, hx= -1e30, hy= -1e30;
      for (int i= 0; i < 2; i++)
        for (int j= 0; j < 2; j++) {
          double X= q[0]*xs[i] + q[2]*ys[j] + q[4], Y= q[1]*xs[i] + q[3]*ys[j] + q[5];
          lx= min (lx, X); hx= max (hx, X); ly= min (ly, -Y); hy= max (hy, -Y);
        }
      const std::vector<int>& o= record_outer.back ();
      c[0]= max (o[0], (int) floor (lx)); c[1]= max (o[1], (int) floor (ly));
      c[2]= max (c[0], min (o[2], (int) ceil (hx))); c[3]= max (c[1], min (o[3], (int) ceil (hy)));
    }
    record_clip= c;
    mupdf_record_ops.insert (mupdf_record_ops.end (), { 6, c[0], c[1], c[2], c[3] });
    return;
  }

  end_text();
  if (!proxy) flush_proxy_text (pixmap);
  
  outer_round (x1, y1, x2, y2);
  // protected: q and a clip past MuPDF's limits of nesting are errors;
  // clip_level counts the q which did happen, so that end balances them
  fz_context* ctx= mupdf_context ();
  if (restore) {
    // debug_convert << "restore clipping\n";
    if (clip_level > 0) {
      mupdf_protected ("set_clipping, restore", [&] () { proc->op_Q (ctx, proc); });
      clip_level--;
      restored_state ();
    }
    cfn= "";
  }
  else {
    // debug_convert << "set clipping\n";
    float xx1= to_x (min (x1, x2));
    float yy1= to_y (min (y1, y2));
    float xx2= to_x (max (x1, x2));
    float yy2= to_y (max (y1, y2));
    bool saved= false;
    mupdf_protected ("set_clipping", [&] () {
      proc->op_q (ctx, proc);
      saved= true;
      proc->op_re (ctx, proc, xx1, yy1, xx2-xx1, yy2-yy1);
      proc->op_W (ctx, proc);
      proc->op_n (ctx, proc);
    });
    if (saved) clip_level++;
  }
}

/******************************************************************************
 * Graphic state management
 ******************************************************************************/

void
mupdf_renderer_rep::select_alpha (int alpha) {
  float da = ((float) alpha)/1000.0;
  proc->op_gs_ca (mupdf_context (), proc, da);
  proc->op_gs_CA (mupdf_context (), proc, da);
}

void
mupdf_renderer_rep::select_stroke_color (color c) {;
  int r, g, b, a;
  get_rgb_color (c, r, g, b, a);
  r= ((r*1000)/255);
  g= ((g*1000)/255);
  b= ((b*1000)/255);
  a= ((a*1000)/255);
  float dr= ((float) r) / 1000.0;
  float dg= ((float) g) / 1000.0;
  float db= ((float) b) / 1000.0;
  proc->op_RG (mupdf_context (), proc, dr, dg, db); // stroke color
  select_alpha (a);
}

void
mupdf_renderer_rep::select_fill_color (color c) {;
  int r, g, b, a;
  get_rgb_color (c, r, g, b, a);
  r= ((r*1000)/255);
  g= ((g*1000)/255);
  b= ((b*1000)/255);
  a= ((a*1000)/255);
  float dr= ((float) r) / 1000.0;
  float dg= ((float) g) / 1000.0;
  float db= ((float) b) / 1000.0;
  proc->op_rg (mupdf_context (), proc, dr, dg, db); // non-stroking color
  select_alpha (a);
  fill_is_pattern= false;
}

static mupdf_image
get_image (url u, int w, int h, tree eff, SI pixel) {
  mupdf_image mpim= mupdf_image ();
  fz_pixmap *pix= mupdf_load_pixmap (u, w, h, eff, pixel);
  if (pix) {
    fz_image *im= mupdf_image_from_pixmap (pix);
    fz_drop_pixmap (mupdf_context (), pix);
    if (im != NULL) mpim= mupdf_image (im);
  }
  return mpim;
}

// A pdf_pattern of ours is reference counted like one MuPDF loads, and
// dropped the same way (pdf_drop_pattern_imp is not exported)
static void
drop_pattern_imp (fz_context *ctx, fz_storable *s) {
  pdf_pattern *pat= (pdf_pattern *) s;
  pdf_drop_obj (ctx, pat->resources);
  pdf_drop_obj (ctx, pat->contents);
  fz_free (ctx, pat);
}

static pdf_pattern*
new_pattern (fz_context *ctx, pdf_document *doc, float w, float h,
             pdf_obj *resources, pdf_obj *contents, fz_matrix m) {
  pdf_pattern *pat= fz_malloc_struct (ctx, pdf_pattern);
  FZ_INIT_STORABLE (pat, 1, drop_pattern_imp);
  pat->document= doc;
  pat->id= 0; // no id: no cached tiles, which would not know the phase
  pat->ismask= 0;
  pat->xstep= w;
  pat->ystep= h;
  pat->bbox= fz_make_rect (0, 0, w, h);
  pat->matrix= m;
  pat->resources= pdf_keep_obj (ctx, resources);
  pat->contents= pdf_keep_obj (ctx, contents);
  return pat;
}

// The pattern p placed for this renderer: its tiles have a corner at the
// origin of the document, as the Qt port places them (decode (0, 0)), so
// that the pattern moves with what it fills when the view scrolls -- and
// a strip repainted after a scroll shift meets the part which was moved
// without a seam. A pattern lives in the default space of the processor
// (the matrix of begin), which is the space of to_x and to_y. The one in
// the pool is the unplaced original; the placed one is made for each use
// and belongs to the caller.
static pdf_pattern*
placed_pattern (fz_context *ctx, pdf_pattern *t, double ox, double oy) {
  return new_pattern (ctx, t->document, t->xstep, t->ystep,
                      t->resources, t->contents,
                      fz_make_matrix (1, 0, 0, 1, (float) ox, (float) oy));
}

// The key of a pattern in pattern_pool: the pattern and the size of its
// tile in device pixels, which depends on the zoom (get_pattern_data), so
// that a pattern registered at one zoom is not used at another with tiles
// of the wrong size
static tree
pattern_key (brush br, SI pixel) {
  url u;
  SI w, h;
  tree eff;
  get_pattern_data (u, w, h, eff, br, pixel);
  return tuple (br->get_pattern (), as_string (w), as_string (h));
}

void
mupdf_renderer_rep::register_pattern (brush br, SI pixel) {
  // debug_convert << "register_pattern_image\n";
  if (is_nil (br) || br->get_type () != brush_pattern) {
    convert_warning << "mupdf_renderer_rep::register_pattern_image: "
                    << "brush with pattern expected\n";
    return;
  }
  tree p= pattern_key (br, pixel);
  if (pattern_pool->contains (p)) return;

  url u;
  SI w, h;
  tree eff;
  get_pattern_data (u, w, h, eff, br, pixel);
  tree key= tuple (u->t, as_string (w), as_string (h), eff);
  
  mupdf_image image_pdf;
  if (pattern_image_pool->contains (key))
    image_pdf= pattern_image_pool [key];
  else {
    // debug_convert << "Insert pattern image\n";
    image_pdf= get_image (u, w, h, eff, pixel);
    if (is_nil (image_pdf)) {
      convert_error << "mupdf_renderer_rep::register_pattern : Cannot read image file '" << u << "'"
        << " with get_image" << LF;
      return;
    }
    if (w != image_pdf->w || h != image_pdf->h) {
      convert_error << "mupdf_renderer_rep::register_pattern : Invalid image size '" << u << "'"
        << " after get_image" << LF;
      return;
    }
    pattern_image_pool(key) = image_pdf;
  }

  fz_context *ctx= mupdf_context ();
  pdf_document *doc= mupdf_document ();
  pdf_obj *subres= NULL;
  pdf_obj *contents= NULL;
  fz_buffer *buf= NULL;
  bool ok= mupdf_protected ("mupdf_renderer_rep::register_pattern", [&] () {
    // the resources of the pattern: /Resources << /XObject << /pattern-image ref >> >>
    subres= pdf_new_dict (ctx, doc, 1);
    pdf_obj *xobjs= pdf_new_dict (ctx, doc, 1);
    pdf_obj *ref= pdf_add_image (ctx, doc, image_pdf->img);
    pdf_dict_puts (ctx, xobjs, "pattern-image", ref);
    pdf_dict_puts (ctx, subres, "XObject", xobjs);
    pdf_drop_obj (ctx, ref);
    pdf_drop_obj (ctx, xobjs);
    buf= fz_new_buffer (ctx, 0);
    pdf_processor *pout= pdf_new_buffer_processor (ctx, buf, 0, 0);
    pout->op_q (ctx, pout);
    pout->op_cm (ctx, pout, w, 0, 0, h, 0, 0);
    pout->op_Do_image (ctx, pout, "pattern-image", NULL);
    pout->op_Q (ctx, pout);
    pdf_close_processor (ctx, pout);
    pdf_drop_processor (ctx, pout);
    contents= pdf_add_stream (ctx, doc, buf, NULL /* dict */, 0 /* compress */);
  });
  if (buf != NULL) fz_drop_buffer (ctx, buf);
  if (!ok) {
    if (subres != NULL) pdf_drop_obj (ctx, subres);
    if (contents != NULL) pdf_drop_obj (ctx, contents);
    return; // the pattern stays unregistered: the callers fall back
  }
  {
    pdf_pattern *pat= NULL;
    mupdf_protected ("mupdf_renderer_rep::register_pattern", [&] () {
      pat= new_pattern (ctx, doc, w, h, subres, contents, fz_identity);
    });
    pdf_drop_obj (ctx, subres);
    pdf_drop_obj (ctx, contents);
    if (pat == NULL) return;
    mupdf_pattern p_pdf (pat);
    pdf_drop_pattern (ctx, pat);
    pattern_pool (p) = p_pdf;
  }
}

void
mupdf_renderer_rep::select_stroke_pattern (brush br) {
  if (is_nil(br) || br->get_type () != brush_pattern) return;
  SI px= (brushpx == -1 ? pixel : brushpx);
  tree p_tree= pattern_key (br, px);
  register_pattern (br, px);
  if (!pattern_pool->contains (p_tree)) {
    convert_error << "mupdf_renderer_rep::select_stroke_pattern: "
                  << "cannot find registered pattern\n";
    return;
  }
  mupdf_pattern p= pattern_pool [p_tree];
  fz_context *ctx= mupdf_context ();
  pdf_pattern *pat= NULL;
  mupdf_protected ("select_stroke_pattern", [&] () {
    pat= placed_pattern (ctx, p->pat, to_x (0), to_y (0));
    proc->op_CS (ctx, proc, "Pattern", fz_device_rgb (ctx));
    proc->op_SC_pattern (ctx, proc, "*stroke-pattern*", pat, 0, NULL);
  });
  pdf_drop_pattern (ctx, pat); // the processor keeps its own
}

void
mupdf_renderer_rep::select_fill_pattern (brush br) {
  if (is_nil(br) || br->get_type () != brush_pattern) return;
  SI px= (brushpx == -1 ? pixel : brushpx);
  tree p_tree= pattern_key (br, px);
  register_pattern (br, px);
  if (!pattern_pool->contains (p_tree)) {
    convert_error << "mupdf_renderer_rep::select_fill_pattern: "
                  << "cannot find registered pattern\n";
    return;
  }
  mupdf_pattern p= pattern_pool [p_tree];
  fill_is_pattern= true;
  fz_context *ctx= mupdf_context ();
  pdf_pattern *pat= NULL;
  mupdf_protected ("select_fill_pattern", [&] () {
    pat= placed_pattern (ctx, p->pat, to_x (0), to_y (0));
    proc->op_CS (ctx, proc, "Pattern", fz_device_rgb (ctx));
    proc->op_sc_pattern (ctx, proc, "*fill-pattern*", pat, 0, NULL);
  });
  pdf_drop_pattern (ctx, pat); // the processor keeps its own
  select_alpha ((1000*br->get_alpha ())/255);
}

// A Q brings back the line width of its q, which select_line_width does not
// know: it would skip setting a width it believes current. Seen with the
// borders of the Vue widgets, stroked after the clip of their contents was
// closed: they came out with the width of a line drawn before the clip
// (several pixels for 1). The pencil in use is made current again.
void
mupdf_renderer_rep::restored_state () {
  current_width= -1.0;
  select_line_width (lw);
}

void
mupdf_renderer_rep::select_line_width (SI w) {
  float pw = w /pixel;
  //if (pw < 1) pw= 1;
  if (pw != current_width) {
    proc->op_w (mupdf_context (), proc, pw);
    current_width = pw;
  }
}

void
mupdf_renderer_rep::set_pencil (pencil pen2) {
  (void) mupdf_dry_op (4, 24);
  // debug_convert << "set_pencil\n";
  pen= pen2;
  lw= pen->get_width ();
  select_line_width (lw);
  color c= pen->get_color ();
  fg= c;
  select_fill_color (c);
  select_stroke_color (c);
  if (pen->get_type () == pencil_brush) {
    // debug_convert << "pencil has brush type" << LF;
    brush br= pen->get_brush ();
    fg_brush= br;
    select_fill_pattern (br);
    select_stroke_pattern (br);
  }
  if (pen->get_cap () == cap_round)
    proc->op_J (mupdf_context (), proc, 1); // round cap
  else
    proc->op_J (mupdf_context (), proc, 2); // square cap
  proc->op_j (mupdf_context (), proc, 1); // round join
}

void
mupdf_renderer_rep::set_brush (brush br) {
  (void) mupdf_dry_op (4, 24);
  // debug_convert << "set_brush\n";
  fg_brush= br;
  pen= pencil (br);
  set_pencil (pen);  // FIXME ???
  if (is_nil (br)) return;
  if (br->get_type () == brush_none) {
    pen = pencil ();
    fg_brush = brush ();
  }
  else {
    select_fill_color (pen->get_color ());
    select_stroke_color (pen->get_color ());
  }
  if (br->get_type () == brush_pattern) {
    // each registers the pattern and complains if it cannot
    select_fill_pattern (br);
    select_stroke_pattern (br);
  }
  //select_alpha (br->get_alpha ());
}
// The tile of the neutral pattern, composed over white once: what
// clear_device draws is white with the pattern over it, so the tile is
// opaque and the rectangle is tiled by copying rows (tile_direct). It is
// kept for one size at a time, the size following the density. It is
// keyed by the size of the brush and the pixel, which give its size in
// device pixels: get_pattern_data resolves the file of the pattern, which
// is not to be done at every repaint.
static fz_pixmap* neutral_tile= NULL;
static SI neutral_key_w= 0, neutral_key_h= 0, neutral_key_pixel= 0;

static fz_pixmap*
get_neutral_tile (brush neutral, SI bw, SI bh, SI pixel) {
  if (bw == neutral_key_w && bh == neutral_key_h && pixel == neutral_key_pixel)
    return neutral_tile;
  fz_context* ctx= mupdf_context ();
  if (neutral_tile != NULL) fz_drop_pixmap (ctx, neutral_tile);
  neutral_tile= NULL;
  neutral_key_w= bw; neutral_key_h= bh; neutral_key_pixel= pixel;
  url u;
  SI w, h;
  tree eff;
  get_pattern_data (u, w, h, eff, neutral, pixel);
  fz_pixmap* src= mupdf_load_pixmap (u, w, h, eff, pixel);
  if (src == NULL) return NULL;
  if (src->w == w && src->h == h && src->s == 0 &&
      ((src->n == 4 && src->alpha) || (src->n == 3 && !src->alpha)) &&
      (src->colorspace == fz_device_rgb (ctx) ||
       src->colorspace == fz_device_bgr (ctx))) {
    fz_pixmap* tile= mupdf_new_pixmap (w, h);
    if (tile->w == w && tile->h == h) {
      int r= (src->colorspace == fz_device_bgr (ctx)) ? 2 : 0, b= 2 - r;
      for (int y= 0; y < h; y++) {
        const unsigned char* sp= src->samples + (ptrdiff_t) y * src->stride;
        unsigned char* d= tile->samples + (ptrdiff_t) y * tile->stride;
        for (int x= 0; x < w; x++, sp += src->n, d += 4) {
          // premultiplied over white
          int ia= (src->n == 4) ? 255 - sp[3] : 0;
          d[0]= (unsigned char) (sp[r] + ia);
          d[1]= (unsigned char) (sp[1] + ia);
          d[2]= (unsigned char) (sp[b] + ia);
          d[3]= 255;
        }
      }
      neutral_tile= tile;
    }
    else fz_drop_pixmap (ctx, tile);
  }
  fz_drop_pixmap (ctx, src);
  return neutral_tile;
}

// tile the box with an opaque RGB tile whose corner is at the origin of
// the document, as the patterns of placed_pattern; false if MuPDF must do it
bool
mupdf_renderer_rep::tile_direct (SI x1, SI y1, SI x2, SI y2, fz_pixmap* tile) {
  if (tile == NULL || tile->samples == NULL || pixmap == NULL) return false;
  if (pixmap->n != 4 || pixmap->s != 0 || !pixmap->alpha) return false;
  if (tile->n != 4 || tile->w <= 0 || tile->h <= 0) return false;
  fz_context* ctx= mupdf_context ();
  bool bgr= (pixmap->colorspace == fz_device_bgr (ctx));
  if (!bgr && pixmap->colorspace != fz_device_rgb (ctx)) return false;
  end_text ();
  int px1, py1, px2, py2;
  if (!device_box (x1, y1, x2, y2, px1, py1, px2, py2)) return true;
  // the device position of the origin, and the tile pixel of each device
  // pixel: (x - dx0) mod w, (y - dy0) mod h, as MuPDF lays the tiles out
  int dx0= (int) to_x (0), dy0= (int) -to_y (0);
  int tw= tile->w, th= tile->h;
  for (int py= py1; py < py2; py++) {
    int ty= ((py - dy0) % th + th) % th;
    const unsigned char* srow= tile->samples + (ptrdiff_t) ty * tile->stride;
    unsigned char* d= pixmap->samples + (ptrdiff_t) py * pixmap->stride + 4 * px1;
    int tx= ((px1 - dx0) % tw + tw) % tw;
    for (int left= px2 - px1; left > 0; ) {
      int k= min (left, tw - tx);
      const unsigned char* sp= srow + 4 * tx;
      if (!bgr) memcpy (d, sp, (size_t) k * 4);
      else
        for (int i= 0; i < k; i++, sp += 4)
          { d[4*i]= sp[2]; d[4*i+1]= sp[1]; d[4*i+2]= sp[0]; d[4*i+3]= 255; }
      d += 4 * k; left -= k; tx= 0;
    }
  }
  return true;
}

void
mupdf_renderer_rep::clear_device (SI x1, SI y1, SI x2, SI y2) {
  if (mupdf_record) {
    int c= (int) 0xE6E6E6FF;
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 1, (int) to_x (min (x1, x2)), (int) -to_y (max (y1, y2)),
        (int) to_x (max (x1, x2)), (int) -to_y (min (y1, y2)), c });
    return;
  }
  if (mupdf_dry_op (1, 20)) return;
  // the neutral pattern around the pages, as in the Qt port: white, then
  // the pattern image tiled at its natural size
  static url u= url_none ();
  static int iw= 0, ih= 0;
  static bool resolved= false;
  if (!resolved) {
    resolved= true;
    u= resolve_pattern (url ("neutral-pattern.png"));
    if (!is_none (u)) image_size (u, iw, ih);
  }
  // at its natural size whatever the zoom, as in the Qt port: the size is
  // given in the units of the renderer, a pixel of the image being a point
  // of the screen (retina_factor device pixels)
  static brush neutral;
  static SI neutral_w= 0, neutral_h= 0;
  if (!is_none (u) && iw > 0 && ih > 0) {
    SI nw= (SI) (iw * retina_factor * pixel), nh= (SI) (ih * retina_factor * pixel);
    if (is_nil (neutral) || nw != neutral_w || nh != neutral_h) {
      neutral= brush (compound ("pattern", as_string (u),
                                as_string ((int) nw), as_string ((int) nh)),
                      255);
      neutral_w= nw; neutral_h= nh;
    }
  }
  else neutral= brush ();
  SI px= (brushpx == -1 ? pixel : brushpx);
  if (!is_nil (neutral) &&
      tile_direct (x1, y1, x2, y2,
                   get_neutral_tile (neutral, neutral_w, neutral_h, px)))
    return;
  end_text ();
  float xx1= to_x (min (x1, x2));
  float yy1= to_y (min (y1, y2));
  float xx2= to_x (max (x1, x2));
  float yy2= to_y (max (y1, y2));
  bool cleared= fill_direct (x1, y1, x2, y2, white);
  proc->op_q (mupdf_context (), proc);
  if (!cleared) {
    select_fill_color (white);
    proc->op_re (mupdf_context (), proc, xx1, yy1, xx2-xx1, yy2-yy1);
    proc->op_f (mupdf_context (), proc);
  }
  if (!is_nil (neutral)) {
    select_fill_pattern (neutral);
    proc->op_re (mupdf_context (), proc, xx1, yy1, xx2-xx1, yy2-yy1);
    proc->op_f (mupdf_context (), proc);
  }
  select_fill_color (fg);
  select_fill_pattern (fg_brush);
  proc->op_Q (mupdf_context (), proc);
}

void
mupdf_renderer_rep::set_background (brush b) {
  (void) mupdf_dry_op (4, 24);
  // debug_convert << "set_background\n";
  bg_brush= b;
  bg= b->get_color ();
}

/******************************************************************************
 * Graphics primitives
 ******************************************************************************/

void
mupdf_renderer_rep::line (SI x1, SI y1, SI x2, SI y2) {
  if (mupdf_record) {
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 3, 2, max (16, (int) ((16.0 * lw) / pixel)), record_rgba (fg),
        (int) to_x (x1), (int) -to_y (y1), (int) to_x (x2), (int) -to_y (y2) });
    return;
  }
  if (mupdf_dry_op (2, 20)) return;
  // debug_convert << "line\n";
  end_text ();
  proc->op_m (mupdf_context (), proc, to_x (x1), to_y (y1));
  proc->op_l (mupdf_context (), proc, to_x (x2), to_y (y2));
  proc->op_S (mupdf_context (), proc);
}

void
mupdf_renderer_rep::lines (array<SI> x, array<SI> y) {
  if (mupdf_record) {
    int n= min (N(x), N(y));
    if (n < 2) return;
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 3, n, max (16, (int) ((16.0 * lw) / pixel)), record_rgba (fg) });
    for (int i= 0; i < n; i++) {
      mupdf_record_ops.push_back ((int) to_x (x[i]));
      mupdf_record_ops.push_back ((int) -to_y (y[i]));
    }
    return;
  }
  if (mupdf_dry_op (2, 8 + 8 * N(x))) return;
  // debug_convert << "lines\n";
  end_text ();
  int i, n= N(x);
  if ((N(y) != n) || (n<1)) return;
  end_text ();
  proc->op_q (mupdf_context (), proc);
  if (pen->get_cap () == cap_round ||
      (x[N(x)-1] == x[0] && y[N(y)-1] == y[0]))
    proc->op_J (mupdf_context (), proc, 1); // round cap
  else
    proc->op_J (mupdf_context (), proc, 2); // square cap
  proc->op_j (mupdf_context (), proc, 1); // round join
  proc->op_m (mupdf_context (), proc, to_x (x[0]), to_y (y[0]));
  for (i=1; i<n; i++) {
    proc->op_l (mupdf_context (), proc, to_x (x[i]), to_y (y[i]));
  }
  proc->op_S (mupdf_context (), proc);
  proc->op_Q (mupdf_context (), proc);
}

void
mupdf_renderer_rep::clear (SI x1, SI y1, SI x2, SI y2) {
  if (mupdf_record && !is_nil (bg_brush) && bg_brush->get_type () == brush_pattern) {
    // (a pattern: its picture, tile by tile, as the renderers without
    // patterns of their own draw it)
    renderer_rep::clear_pattern (x1, y1, x2, y2);
    return;
  }
  if (mupdf_record) {
    int c= record_rgba (bg);
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 1, (int) to_x (min (x1, x2)), (int) -to_y (max (y1, y2)),
        (int) to_x (max (x1, x2)), (int) -to_y (min (y1, y2)), c });
    return;
  }
  if (mupdf_dry_op (1, 20)) return;
  if ((is_nil (bg_brush) || bg_brush->get_type () != brush_pattern) &&
      fill_direct (x1, y1, x2, y2, bg)) return; // a plain background color
  end_text ();
  float xx1= to_x (min (x1, x2));
  float yy1= to_y (min (y1, y2));
  float xx2= to_x (max (x1, x2));
  float yy2= to_y (max (y1, y2));
  // debug_convert << "clear" << xx1 << " " << yy1 << " " << xx2 << " " << yy2 << LF;
  proc->op_q (mupdf_context (), proc);
  select_fill_color (bg);
  select_fill_pattern (bg_brush);
  proc->op_re (mupdf_context (), proc, xx1, yy1, xx2-xx1, yy2-yy1);
  proc->op_f (mupdf_context (), proc);
  select_fill_color (fg);
  select_fill_pattern (fg_brush);
  proc->op_Q (mupdf_context (), proc);
}

/******************************************************************************
 * Direct pixel access
 *
 * The filled rectangles of the GUI and the blits of the backing stores of
 * the editors make up most of a frame of the Vue GUI. Drawn through the PDF
 * processor they are rasterized as paths and painted as images (with a
 * colorspace conversion, the window surface being BGR), which took most of
 * the frame time while scrolling. Axis-aligned boxes land on integer device
 * pixels (to_x/to_y divide SI by the pixel size), so they are written into
 * the pixmap directly, with the same result: solid or translucent colors
 * (source-over, premultiplied alpha as in MuPDF's pixmaps) within the
 * current clip, as long as the fill is not a pattern. Everything else
 * (rounded corners, arcs, text, patterns) still goes through MuPDF.
 ******************************************************************************/

// the device pixels [px1, px2) x [py1, py2) (y down) covered by the SI box,
// intersected with the current clip and with the pixmap; false if empty
bool
mupdf_renderer_rep::device_box (SI x1, SI y1, SI x2, SI y2,
                                int& px1, int& py1, int& px2, int& py2) {
  if (pixmap == NULL || pixmap->samples == NULL) return false;
  if (x1 > x2) { SI t= x1; x1= x2; x2= t; }
  if (y1 > y2) { SI t= y1; y1= y2; y2= t; }
  // to_x/to_y map SI (y up) to PDF points at integer positions, the device
  // is upside down (see the ctm in begin)
  px1= (int) to_x (x1); px2= (int) to_x (x2);
  py1= (int) -to_y (y2); py2= (int) -to_y (y1);
  if (clip_level > 0) {
    // the clip of the PDF state was set from the same SI coordinates
    SI ax1, ay1, ax2, ay2;
    get_clipping (ax1, ay1, ax2, ay2);
    px1= max (px1, (int) to_x (ax1)); px2= min (px2, (int) to_x (ax2));
    py1= max (py1, (int) -to_y (ay2)); py2= min (py2, (int) -to_y (ay1));
  }
  px1= max (px1, 0); py1= max (py1, 0);
  px2= min (px2, pixmap->w); py2= min (py2, pixmap->h);
  return px1 < px2 && py1 < py2;
}

// fill the box with a plain color; false if MuPDF must do it
bool
mupdf_renderer_rep::fill_direct (SI x1, SI y1, SI x2, SI y2, color c) {
  if (pixmap == NULL) return false;
  if (pixmap->n != 4 || pixmap->s != 0 || !pixmap->alpha) return false;
  fz_context* ctx= mupdf_context ();
  bool bgr= (pixmap->colorspace == fz_device_bgr (ctx));
  if (!bgr && pixmap->colorspace != fz_device_rgb (ctx)) return false;
  int px1, py1, px2, py2;
  end_text ();
  if (!device_box (x1, y1, x2, y2, px1, py1, px2, py2)) return true; // clipped away
  int r, g, b, a;
  get_rgb_color (c, r, g, b, a);
  if (bgr) { int t= r; r= b; b= t; }
  if (a <= 0) return true;
  unsigned char* row= pixmap->samples + (ptrdiff_t) py1 * pixmap->stride + 4 * px1;
  int n= px2 - px1;
  if (a >= 255) {
    // the first row by copies of what is already there (doubling), the
    // others copied from it: a byte at a time, as before, cost two thirds
    // of a frame of the browser build (WebAssembly without SIMD does not
    // vectorise the loop), where memcpy is the native memory.copy
    unsigned char c[4]= { (unsigned char) r, (unsigned char) g, (unsigned char) b, 255 };
    unsigned char* first= row;
    size_t len= (size_t) n * 4, done= 4;
    memcpy (first, c, 4);
    while (done < len) {
      size_t k= (done < len - done) ? done : len - done;
      memcpy (first + done, first, k);
      done += k;
    }
    row += pixmap->stride;
    for (int py= py1 + 1; py < py2; py++, row += pixmap->stride)
      memcpy (row, first, (size_t) n * 4);
  }
  else {
    // source-over with a premultiplied source color
    int sr= r*a/255, sg= g*a/255, sb= b*a/255, ia= 255 - a;
    for (int py= py1; py < py2; py++, row += pixmap->stride) {
      unsigned char* d= row;
      for (int i= 0; i < n; i++, d += 4) {
        d[0]= (unsigned char) (sr + (d[0]*ia)/255);
        d[1]= (unsigned char) (sg + (d[1]*ia)/255);
        d[2]= (unsigned char) (sb + (d[2]*ia)/255);
        d[3]= (unsigned char) (a  + (d[3]*ia)/255);
      }
    }
  }
  return true;
}

// blit the pixmap with its bottom left corner at (x, y) (SI), 1 device
// pixel per pixel of the source, composed with the given alpha; false if
// MuPDF must do it (other formats). opaque says that every pixel of the
// source has an alpha of 255, which the caller knows and we cannot afford
// to check: reading the source to find out costs as much as the blit.
// the picture src at (left, top), sent once (see mupdf_record)
static void
record_pixmap (fz_pixmap* src, int left, int top, int alpha) {
  fz_context* ctx= mupdf_context ();
  int w= src->w, h= src->h, sn= src->n;
  if (w <= 0 || h <= 0 || (sn != 3 && sn != 4)) return;
  // (named by where it is and what it is like: a pixmap which went and
  // whose place was taken by another one is not taken for it)
  string key= record_image_key;
  record_image_key= "";
  if (N(key) == 0) {
    // (a picture which the renderer does not know otherwise: where it is
    // and what it is like, so that a pixmap which went and whose place was
    // taken by another one is not taken for it)
    unsigned long sum= 0;
    for (int k= 0; k < 64; k++) {
      int px= (k * 7919) % w, py= (k * 104729) % h;
      sum= sum * 31 + src->samples [(size_t) py * src->stride + sn * px];
    }
    key= "pixmap:" * as_string ((long) (size_t) src) * "/" * as_string (w) *
         "x" * as_string (h) * "/" * as_string ((long) sum);
  }
  else key << "/" << as_string (w) << "x" << as_string (h);
  int id= record_image_id [key];
  if (id == 0) {
    id= record_image_next++;
    record_image_id (key)= id;
    bool bgr= (src->colorspace == fz_device_bgr (ctx));
    record_int (mupdf_record_images, id);
    record_int (mupdf_record_images, w);
    record_int (mupdf_record_images, h);
    for (int j= 0; j < h; j++) {
      const unsigned char* sp= src->samples + (size_t) j * src->stride;
      for (int i= 0; i < w; i++, sp += sn) {
        int r= sp[0], g= sp[1], b= sp[2], a= (sn == 4? sp[3]: 255);
        if (bgr) { int t= r; r= b; b= t; }
        if (sn == 4 && a > 0 && a < 255) {
          r= min (255, (r * 255) / a); g= min (255, (g * 255) / a);
          b= min (255, (b * 255) / a); }
        mupdf_record_images.push_back ((char) r);
        mupdf_record_images.push_back ((char) g);
        mupdf_record_images.push_back ((char) b);
        mupdf_record_images.push_back ((char) a);
      }
    }
  }
  mupdf_record_ops.insert (mupdf_record_ops.end (), { 8, id, left, top, alpha });
}


// A shape filled with a pattern, in the prototype (mupdf_record): drawn
// here into a picture of its size, which is sent as a picture (the page
// and the shell have no patterns of their own for any shape)
void
mupdf_renderer_rep::record_pattern_shape (SI x1, SI y1, SI x2, SI y2,
                                          std::function<void (renderer)> draw) {
  int bx1= (int) to_x (x1) - 2, bx2= (int) to_x (x2) + 2;
  int by1= (int) -to_y (y2) - 2, by2= (int) -to_y (y1) + 2;
  int bw= bx2 - bx1, bh= by2 - by1;
  if (bw <= 0 || bh <= 0 || bw > 8000 || bh > 8000) return;
  fz_context* ctx= mupdf_context ();
  picture pic= native_picture (bw, bh, 0, 0);
  fz_pixmap* pix= ((mupdf_picture_rep*) pic->get_handle ())->pix;
  fz_clear_pixmap (ctx, pix);
  mupdf_record= false;
  renderer r= picture_renderer (pic, ((double) std_shrinkf * PIXEL) / pixel);
  r->set_origin (ox - bx1 * pixel, oy + by1 * pixel);
  r->set_brush (fg_brush);
  draw (r);
  delete_renderer (r);
  mupdf_record= true;
  // (named by its pixels: the same shape drawn again is the same picture)
  unsigned long hsh= 1469598103934665603UL;
  for (int j= 0; j < bh; j++) {
    const unsigned char* sp= pix->samples + (size_t) j * pix->stride;
    for (int i= 0; i < 4 * bw; i++) hsh= (hsh ^ sp[i]) * 1099511628211UL;
  }
  record_image_key= "shape:" * as_string ((long) hsh);
  record_pixmap (pix, bx1, by1, 255);
}

bool
mupdf_renderer_rep::draw_pixmap_direct (fz_pixmap* src, SI x, SI y, int alpha,
                                       bool opaque) {
  if (mupdf_record && src != NULL && src->samples != NULL) {
    int ix1= (int) to_x (x), iy2= (int) -to_y (y);
    record_pixmap (src, ix1, iy2 - src->h, alpha);
    return true;
  }
  if (src == NULL || src->samples == NULL || pixmap == NULL) return false;
  if (pixmap->n != 4 || pixmap->s != 0 || !pixmap->alpha) return false;
  if (src->s != 0 || (!(src->n == 4 && src->alpha) && !(src->n == 3 && !src->alpha)))
    return false;
  fz_context* ctx= mupdf_context ();
  bool dst_bgr= (pixmap->colorspace == fz_device_bgr (ctx));
  bool src_bgr= (src->colorspace == fz_device_bgr (ctx));
  if (!dst_bgr && pixmap->colorspace != fz_device_rgb (ctx)) return false;
  if (!src_bgr && src->colorspace != fz_device_rgb (ctx)) return false;
  if (alpha <= 0) return true;
  end_text ();
  // the box of the image in device pixels, then the visible part of it
  int ix1= (int) to_x (x), iy2= (int) -to_y (y);
  int ix2= ix1 + src->w, iy1= iy2 - src->h;
  int px1, py1, px2, py2;
  if (!device_box (x, y, x + src->w * pixel, y + src->h * pixel, px1, py1, px2, py2)) return true;
  px1= max (px1, ix1); px2= min (px2, ix2);
  py1= max (py1, iy1); py2= min (py2, iy2);
  if (px1 >= px2 || py1 >= py2) return true;
  bool swap_rb= (dst_bgr != src_bgr);
  int sn= src->n, n= px2 - px1;
  const unsigned char* srow= src->samples + (ptrdiff_t) (py1 - iy1) * src->stride + sn * (px1 - ix1);
  unsigned char* drow= pixmap->samples + (ptrdiff_t) py1 * pixmap->stride + 4 * px1;
  // Nothing to compose and nothing to decide per pixel: the rows are copied
  // as they are, or reordered with a loop the compiler can vectorise. This
  // is the blit of an editor's backing store, which is opaque throughout
  // (see native_opaque_picture); it is an order of magnitude faster than
  // the general loop below, whose cost is the test on the alpha rather than
  // the reordering.
  if (opaque && alpha >= 255 && sn == 4) {
    for (int py= py1; py < py2; py++, srow += src->stride, drow += pixmap->stride) {
      if (!swap_rb) memcpy (drow, srow, (size_t) n * 4);
      else {
        const unsigned char* sp= srow;
        unsigned char* d= drow;
        for (int i= 0; i < n; i++, sp += 4, d += 4) {
          d[0]= sp[2]; d[1]= sp[1]; d[2]= sp[0]; d[3]= 255;
        }
      }
    }
    return true;
  }
  for (int py= py1; py < py2; py++, srow += src->stride, drow += pixmap->stride) {
    const unsigned char* sp= srow;
    unsigned char* d= drow;
    for (int i= 0; i < n; i++, sp += sn, d += 4) {
      int sr= sp[0], sg= sp[1], sb= sp[2], sa= (sn == 4) ? sp[3] : 255;
      if (swap_rb) { int t= sr; sr= sb; sb= t; }
      if (alpha < 255) { sr= sr*alpha/255; sg= sg*alpha/255; sb= sb*alpha/255; sa= sa*alpha/255; }
      if (sa >= 255) { d[0]= sr; d[1]= sg; d[2]= sb; d[3]= 255; }
      else if (sa > 0) {
        int ia= 255 - sa;
        d[0]= (unsigned char) (sr + (d[0]*ia)/255);
        d[1]= (unsigned char) (sg + (d[1]*ia)/255);
        d[2]= (unsigned char) (sb + (d[2]*ia)/255);
        d[3]= (unsigned char) (sa + (d[3]*ia)/255);
      }
    }
  }
  return true;
}

// the pixmap scaled by s, its bottom left corner at (x, y) (SI), each device
// pixel taking the nearest pixel of the source, composed with the given
// alpha; false if MuPDF must do it. For the smooth zoom of Vue, which draws
// two views of the page scaled at every frame: MuPDF's own drawing of an
// image (filtered, through the draw device) took some 20 ms for a window of
// a Retina display in the browser, and a transition of a few frames stuttered
bool
mupdf_renderer_rep::draw_pixmap_scaled_direct (fz_pixmap* src, SI x, SI y,
                                              double s, int alpha) {
  if (src == NULL || src->samples == NULL || pixmap == NULL || s <= 0) return false;
  if (pixmap->n != 4 || pixmap->s != 0 || !pixmap->alpha) return false;
  if (src->s != 0 || src->n != 4 || !src->alpha) return false;
  fz_context* ctx= mupdf_context ();
  bool dst_bgr= (pixmap->colorspace == fz_device_bgr (ctx));
  bool src_bgr= (src->colorspace == fz_device_bgr (ctx));
  if (!dst_bgr && pixmap->colorspace != fz_device_rgb (ctx)) return false;
  if (!src_bgr && src->colorspace != fz_device_rgb (ctx)) return false;
  if (alpha <= 0) return true;
  end_text ();
  // the box of the scaled image in device pixels, then the visible part
  double w= src->w * s, h= src->h * s;
  double fx1= to_x (x), fy2= -to_y (y), fy1= fy2 - h;
  int px1, py1, px2, py2;
  if (!device_box (x, y, x + (SI) (w * pixel), y + (SI) (h * pixel),
                   px1, py1, px2, py2)) return true;
  px1= max (px1, (int) floor (fx1)); px2= min (px2, (int) ceil (fx1 + w));
  py1= max (py1, (int) floor (fy1)); py2= min (py2, (int) ceil (fy2));
  if (px1 >= px2 || py1 >= py2) return true;
  int n= px2 - px1;
  int* cols= tm_new_array<int> (n);
  for (int i= 0; i < n; i++) {
    int sx= (int) ((px1 + i + 0.5 - fx1) / s);
    cols[i]= 4 * max (0, min (src->w - 1, sx));
  }
  bool swap_rb= (dst_bgr != src_bgr);
  int r= swap_rb ? 2 : 0, b= swap_rb ? 0 : 2;
  int ia= 255 - alpha;
  for (int py= py1; py < py2; py++) {
    int sy= max (0, min (src->h - 1, (int) ((py + 0.5 - fy1) / s)));
    const unsigned char* srow= src->samples + (ptrdiff_t) sy * src->stride;
    unsigned char* d= pixmap->samples + (ptrdiff_t) py * pixmap->stride + 4 * px1;
    if (alpha >= 255)
      for (int i= 0; i < n; i++, d += 4) {
        const unsigned char* sp= srow + cols[i];
        d[0]= sp[r]; d[1]= sp[1]; d[2]= sp[b]; d[3]= 255;
      }
    else
      for (int i= 0; i < n; i++, d += 4) {
        const unsigned char* sp= srow + cols[i];
        d[0]= (unsigned char) ((sp[r] * alpha + d[0] * ia) / 255);
        d[1]= (unsigned char) ((sp[1] * alpha + d[1] * ia) / 255);
        d[2]= (unsigned char) ((sp[b] * alpha + d[2] * ia) / 255);
        d[3]= 255;
      }
  }
  tm_delete_array (cols);
  return true;
}

void
mupdf_renderer_rep::fill (SI x1, SI y1, SI x2, SI y2) {
  if (mupdf_record && fill_is_pattern && !is_nil (fg_brush) &&
      fg_brush->get_type () == brush_pattern) {
    // (filled with a pattern: drawn as a background of that pattern)
    brush old= bg_brush;
    bg_brush= fg_brush;
    renderer_rep::clear_pattern (x1, y1, x2, y2);
    bg_brush= old;
    return;
  }
  if (mupdf_record) {
    int c= record_rgba (fg);
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 1, (int) to_x (min (x1, x2)), (int) -to_y (max (y1, y2)),
        (int) to_x (max (x1, x2)), (int) -to_y (min (y1, y2)), c });
    return;
  }
  if (mupdf_dry_op (1, 20)) return;
  if ((x1<x2) && (y1<y2))
  {
    if (!fill_is_pattern && fill_direct (x1, y1, x2, y2, fg)) return;
    end_text ();
    float xx1= to_x (min (x1, x2));
    float yy1= to_y (min (y1, y2));
    float xx2= to_x (max (x1, x2));
    float yy2= to_y (max (y1, y2));
    proc->op_re (mupdf_context (), proc, xx1, yy1, xx2-xx1, yy2-yy1);
    proc->op_f (mupdf_context (), proc); // FIXME Winding
  }
}

void
mupdf_renderer_rep::bezier_arc (SI x1, SI y1, SI x2, SI y2,
                                int alpha, int delta, bool filled)
{
  if (mupdf_dry_op (2, 32)) return;
  // PDF can describe only cubic bezier paths, so we have to make up the arc
  // with them. Since this is not mathematically exact, we minimize errors by
  // drawing beziers sub-arcs of at most 90??
  end_text ();
  proc->op_q (mupdf_context (), proc); // save graphics state

  float xx1 = to_x(x1), yy1 = to_y(y1), xx2 = to_x(x2), yy2 = to_y(y2);
  float cx = (xx1+xx2)/2, cy = (yy1+yy2)/2;
  float rx = (xx2-xx1)/2, ry = (yy2-yy1)/2;
  proc->op_cm (mupdf_context (), proc, 1, 0, 0, 1, cx, cy); // centering
  //we can't apply scale here because in pdf the pen is scaled too

  int i=1+abs(delta)/(90*64); //number of sub-arcs needed
  if ((abs(delta)%(90*64))==0) i-- ; //correction needed if exact multiple of 90??
  float phi= 2.0*M_PI*(delta)/(i*360.0*64.0); //angular span of each sub-arc
  float a = 2.0*M_PI*(alpha)/(360.0*64.0); //start angle in radians

  // Control points for an arc of radius 1, centered on the x-axis and
  // spanning phi degrees. From: http://www.tinaja.com/glib/bezcirc2.pdf
  float sphi = sin(phi/2),  cphi = cos(phi/2);
  float bx0 = cphi,      by0 = -sphi;
  float bx1 = (4.0-bx0)/3.0,  by1 = (1.0-bx0)*(3.0-bx0)/(3.0*by0);
  float bx2 = bx1,      by2 = -by1;
  float bx3 = bx0,      by3 = -by0;
  
  // repeatedly draw rotated and scaled sub-arc
  // cannot use user-space transformations with cm util path is painted
  // (otherwise path is lost) so we perform explicit rotation+scaling
  // calculations
  int k;
  for (k=0; k<i;k++) {
    sphi = sin(phi*(k+0.5)+a);
    cphi = cos(phi*(k+0.5)+a);
    if (k==0) {
      //start point
      proc->op_m (mupdf_context (), proc,
                  rx*(bx0*cphi-by0*sphi),ry* (+bx0*sphi+by0*cphi));
    }
    proc->op_c (mupdf_context (), proc,
      rx*(bx1*cphi-by1*sphi), ry*(+bx1*sphi+by1*cphi),
      rx*(bx2*cphi-by2*sphi), ry*(+bx2*sphi+by2*cphi),
      rx*(bx3*cphi-by3*sphi), ry*(+bx3*sphi+by3*cphi));
  }
  
  // paint
  if (filled) {
    // proc->op_l (mupdf_context (), proc, 0.0, 0.0); // for a filled "pie"
    // with vertex at the center
    proc->op_f (mupdf_context (), proc);
  } else {
    // here we close the path if it's a full circle
     if (abs(delta) == 360*64)
       proc->op_s (mupdf_context (), proc);
     else
       proc->op_S (mupdf_context (), proc);
  }
  // restore the graphics state (undoes centering only)
  proc->op_Q (mupdf_context (), proc);
}

void
mupdf_renderer_rep::arc (SI x1, SI y1, SI x2, SI y2, int alpha, int delta) {
  if (mupdf_record) {
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 5, (int) to_x (min (x1, x2)), (int) -to_y (max (y1, y2)),
        (int) to_x (max (x1, x2)), (int) -to_y (min (y1, y2)), alpha, delta,
        max (16, (int) ((16.0 * lw) / pixel)), record_rgba (fg), 0 });
    return;
  }
  if (mupdf_dry_op (2, 28)) return;
  // debug_convert << "arc\n";
  end_text ();
  bezier_arc(x1, y1, x2, y2, alpha, delta, false);
}

void
mupdf_renderer_rep::fill_arc (SI x1, SI y1, SI x2, SI y2,
                              int alpha, int delta) {
  if (mupdf_record && fill_is_pattern) {
    record_pattern_shape (min (x1, x2), min (y1, y2), max (x1, x2), max (y1, y2),
      [&] (renderer r) { r->fill_arc (x1, y1, x2, y2, alpha, delta); });
    return;
  }
  if (mupdf_record) {
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 5, (int) to_x (min (x1, x2)), (int) -to_y (max (y1, y2)),
        (int) to_x (max (x1, x2)), (int) -to_y (min (y1, y2)), alpha, delta,
        max (16, (int) ((16.0 * lw) / pixel)), record_rgba (fg), 1 });
    return;
  }
  if (mupdf_dry_op (2, 28)) return;
  // debug_convert << "fill_arc\n";
  end_text ();
  bezier_arc(x1, y1, x2, y2, alpha, delta, true);
}

void
mupdf_renderer_rep::polygon (array<SI> x, array<SI> y, bool convex) {
  if (mupdf_record && fill_is_pattern && min (N(x), N(y)) >= 3) {
    SI lx= x[0], hx= x[0], ly= y[0], hy= y[0];
    for (int i= 1; i < min (N(x), N(y)); i++) {
      lx= min (lx, x[i]); hx= max (hx, x[i]); ly= min (ly, y[i]); hy= max (hy, y[i]); }
    record_pattern_shape (lx, ly, hx, hy, [&] (renderer r) { r->polygon (x, y, convex); });
    return;
  }
  if (mupdf_record) {
    int n= min (N(x), N(y));
    if (n < 3) return;
    mupdf_record_ops.insert (mupdf_record_ops.end (), { 4, n, record_rgba (fg) });
    for (int i= 0; i < n; i++) {
      mupdf_record_ops.push_back ((int) to_x (x[i]));
      mupdf_record_ops.push_back ((int) -to_y (y[i]));
    }
    return;
  }
  if (mupdf_dry_op (2, 8 + 8 * N(x))) return;
  // debug_convert << "polygon\n";
  int i, n= N(x);
  if ((N(y) != n) || (n<1)) return;
  end_text ();

  proc->op_m (mupdf_context (), proc, to_x (x[0]), to_y (y[0]));
  for (i=1; i<n; i++)
    proc->op_l (mupdf_context (), proc, to_x (x[i]), to_y (y[i]));
  proc->op_h (mupdf_context (), proc);
  // as the PDF renderer (and X11): nonzero winding for convex polygons,
  // even-odd for the others (the Qt port uses the winding rule there)
  if (convex)
    proc->op_f (mupdf_context (), proc); // nonzero winding
  else
    proc->op_fstar (mupdf_context (), proc); // even-odd
}

void
mupdf_renderer_rep::rounded_rectangle (SI x1, SI y1, SI x2, SI y2,
                                       SI r_tl, SI r_tr, SI r_br, SI r_bl,
                                       bool filled) {
  if (mupdf_dry_op (2, 40)) return;
  // Draw a rectangle with rounded corners using cubic Bézier curves
  // r_tl, r_tr, r_br, r_bl are the radii for top-left, top-right,
  // bottom-right, and bottom-left corners respectively
  end_text ();

  // Ensure coordinates are ordered correctly
  float xx1 = to_x (min (x1, x2));
  float yy1 = to_y (min (y1, y2));
  float xx2 = to_x (max (x1, x2));
  float yy2 = to_y (max (y1, y2));

  // Convert radii to PDF coordinates
  float rtl = (float) r_tl / pixel;
  float rtr = (float) r_tr / pixel;
  float rbr = (float) r_br / pixel;
  float rbl = (float) r_bl / pixel;

  // Clamp radii to half the rectangle dimensions
  float max_rx = (xx2 - xx1) / 2.0;
  float max_ry = (yy2 - yy1) / 2.0;
  float max_r = (max_rx < max_ry) ? max_rx : max_ry;
  if (rtl > max_r) rtl = max_r;
  if (rtr > max_r) rtr = max_r;
  if (rbr > max_r) rbr = max_r;
  if (rbl > max_r) rbl = max_r;

  // Bézier control point distance for circular arc approximation
  // For a 90° arc, the magic number is 4/3 * tan(π/8) ≈ 0.5522847498
  float kappa = 0.5522847498;

  // Note: In PDF coordinates y increases downward, so yy1 is visually bottom, yy2 is top
  // Therefore: r_bl -> yy1 left, r_br -> yy1 right, r_tl -> yy2 left, r_tr -> yy2 right

  // Start at bottom-left corner (moving right from the rounded corner)
  proc->op_m (mupdf_context (), proc, xx1 + rbl, yy1);

  // Bottom edge
  proc->op_l (mupdf_context (), proc, xx2 - rbr, yy1);

  // Bottom-right corner
  if (rbr > 0) {
    float cx = rbr * kappa;
    proc->op_c (mupdf_context (), proc,
                xx2 - rbr + cx, yy1,
                xx2, yy1 + rbr - cx,
                xx2, yy1 + rbr);
  }

  // Right edge
  proc->op_l (mupdf_context (), proc, xx2, yy2 - rtr);

  // Top-right corner
  if (rtr > 0) {
    float cx = rtr * kappa;
    proc->op_c (mupdf_context (), proc,
                xx2, yy2 - rtr + cx,
                xx2 - rtr + cx, yy2,
                xx2 - rtr, yy2);
  }

  // Top edge
  proc->op_l (mupdf_context (), proc, xx1 + rtl, yy2);

  // Top-left corner
  if (rtl > 0) {
    float cx = rtl * kappa;
    proc->op_c (mupdf_context (), proc,
                xx1 + rtl - cx, yy2,
                xx1, yy2 - rtl + cx,
                xx1, yy2 - rtl);
  }

  // Left edge
  proc->op_l (mupdf_context (), proc, xx1, yy1 + rbl);

  // Bottom-left corner (closing the path)
  if (rbl > 0) {
    float cx = rbl * kappa;
    proc->op_c (mupdf_context (), proc,
                xx1, yy1 + rbl - cx,
                xx1 + rbl - cx, yy1,
                xx1 + rbl, yy1);
  }

  // Close and paint the path
  proc->op_h (mupdf_context (), proc);
  if (filled)
    proc->op_f (mupdf_context (), proc);
  else
    proc->op_S (mupdf_context (), proc);
}

/******************************************************************************
* Image rendering
******************************************************************************/

static void
set_default_gstate (fz_context *ctx, pdf_processor *proc) {
//  buf << "<< /Type /ExtGState\r\n";
//  buf << "/LW 1.0\r\n";
  proc->op_w (ctx, proc, 1.0);
//  buf << "/LC 0\r\n";
  proc->op_J (ctx, proc, 0);
//  buf << "/LJ 0\r\n";
  proc->op_j (ctx, proc, 0);
//  buf << "/ML 10.0\r\n";
  proc->op_M (ctx, proc, 10.0);
//       //buf << "/D [[] 0]\r\n"; // useless
//  buf << "/RI /RelativeColorimetric\r\n";
  proc->op_ri (ctx, proc, "RelativeColorimetric");
//  buf << "/OP false\r\n";
  proc->op_gs_OP (ctx, proc, 0);
//  buf << "/op false\r\n";
  proc->op_gs_op (ctx, proc, 0);
//  buf << "/FL 1.0\r\n";
  proc->op_i (ctx, proc, 1.0);
//  buf << "/SA false\r\n"; // Automatic Stroke Adjustement
  // not available in mupdf apparently
//  buf << "/BM /Normal\r\n";
  proc->op_gs_BM (ctx, proc, "Normal");
//  buf << "/SMask /None\r\n";
  proc->op_gs_SMask (ctx, proc, NULL, NULL, NULL, 0, NULL);
//  buf << "/CA 1.0\r\n";
  proc->op_gs_CA (ctx, proc, 1.0);
//  buf << "/ca 1.0\r\n";
  proc->op_gs_ca (ctx, proc, 1.0);
//  buf << "/AIS false\r\n"; // Alpha is shape
  // not available in mupdf apparently
//  buf << "/TK true\r\n"; // text knockout flag
  // not available in mupdf apparently
}

static void
image (fz_context *ctx, pdf_processor *proc, mupdf_image im, int alpha,
       float a, float b, float c, float d, float e, float f) {
  // debug_convert << "mupdf_renderer_rep::image " << u << ", " << w << " x " << h
  //    << " + (" << x << ", " << y << ")" << LF;
  if (is_nil (im) || im->img == NULL) return; // nothing to draw
  fz_image* img= im->img;
  // An image is decoded when it is drawn, and one which cannot be (a file
  // cut short, a format MuPDF does not know) is an error: protected, as in
  // draw_form, with q and Q outside so that the state stays balanced
  proc->op_q (ctx, proc);
  mupdf_protected ("image", [&] () {
    set_default_gstate (ctx, proc);
    proc->op_cm (ctx, proc, a, b, c, d, e, f);
    float da = ((float) alpha)/255.0;
    proc->op_gs_ca (ctx, proc, da);
    proc->op_gs_CA (ctx, proc, da);
    proc->op_Do_image (ctx, proc, "Image", img);
  });
  proc->op_Q (ctx, proc);
}

// the content streams of a page, which may be one stream or a list of them
static fz_buffer*
page_contents (fz_context* ctx, pdf_obj* contents) {
  if (!pdf_is_array (ctx, contents)) return pdf_load_stream (ctx, contents);
  fz_buffer* all= fz_new_buffer (ctx, 4096);
  int n= pdf_array_len (ctx, contents);
  for (int i=0; i<n; i++) {
    fz_buffer* b= NULL;
    fz_try (ctx) { b= pdf_load_stream (ctx, pdf_array_get (ctx, contents, i)); }
    fz_catch (ctx) { b= NULL; }
    if (b == NULL) continue;
    unsigned char* d= NULL;
    size_t len= fz_buffer_storage (ctx, b, &d);
    fz_append_data (ctx, all, d, len);
    fz_append_byte (ctx, all, '\n');
    fz_drop_buffer (ctx, b);
  }
  return all;
}

// The first page of a PDF file as a form, nil if MuPDF cannot read it.
static mupdf_form
load_pdf_form (url u) {
  fz_context* ctx= mupdf_context ();
  fz_buffer* data= NULL;
  fz_stream* in= NULL;
  fz_buffer* buf= NULL;
  pdf_document* doc= NULL;
  pdf_obj* xo= NULL;
  fz_var (data); fz_var (in); fz_var (buf); fz_var (doc); fz_var (xo);
  // made before fz_try: a throw is a longjmp, which skips destructors
  c_string path (concretize (u));
  fz_try (ctx) {
    data= fz_read_file (ctx, path);
    in= fz_open_buffer (ctx, data);
    doc= pdf_open_document_with_stream (ctx, in);
    pdf_obj* page= pdf_lookup_page_obj (ctx, doc, 0);
    fz_rect box; fz_matrix m;
    pdf_page_obj_transform (ctx, page, &box, &m);
    // pdf_page_obj_transform gives fitz's transform of the page, which
    // turns PDF space (y up) into fitz space (y down) as well as undoing
    // /Rotate; a form's /Matrix lives in PDF space, so the turn upside
    // down is taken back out, or every figure comes out upside down
    m= fz_concat (m, fz_scale (1, -1));
    buf= page_contents (ctx, pdf_dict_get (ctx, page, PDF_NAME(Contents)));
    pdf_obj* res= pdf_dict_get_inheritable (ctx, page, PDF_NAME(Resources));
    xo= pdf_new_xobject (ctx, doc, box, m, res, buf);
  }
  fz_always (ctx) {
    fz_drop_buffer (ctx, buf);
    fz_drop_stream (ctx, in);
    fz_drop_buffer (ctx, data);
  }
  fz_catch (ctx) {
    cout << "TeXmacs] MuPDF cannot read " << u << ": "
         << fz_caught_message (ctx) << LF;
    pdf_drop_obj (ctx, xo);
    pdf_drop_document (ctx, doc);
    return mupdf_form ();
  }
  return mupdf_form (doc, xo);
}

// A PostScript figure as a form: made a PDF by the converters, once --
// the form keeps what it read, so the file goes at once -- nil if that
// gives nothing MuPDF can read
static mupdf_form
load_ps_form (url u) {
  url pdf= url_temp (".pdf");
  int w= 0, h= 0;
  image_size (u, w, h);
  image_to_pdf (u, pdf, w, h, 300);
  mupdf_form fm;
  if (exists (pdf)) fm= load_pdf_form (pdf);
  remove (pdf);
  return fm;
}

// Draw a form into the box of size w by h (device pixels) whose lower left
// corner is at (x, y). A form is drawn in its /BBox as its own /Matrix
// places it -- a page turned by /Rotate comes with a matrix which turns it
// back -- so it is that placed box which is mapped onto the one asked for,
// as in the PDF renderer.
static void
draw_form (fz_context *ctx, pdf_processor *proc, mupdf_form fm, int alpha,
           double w, double h, double x, double y) {
  if (is_nil (fm) || fm->xo == NULL) return;
  fz_rect b= pdf_dict_get_rect (ctx, fm->xo, PDF_NAME(BBox));
  b= fz_transform_rect (b, pdf_dict_get_matrix (ctx, fm->xo, PDF_NAME(Matrix)));
  double bw= b.x1 - b.x0, bh= b.y1 - b.y0;
  if (bw <= 0 || bh <= 0) return;
  double sx= w / bw, sy= h / bh;
  // A translucent figure is made translucent as a whole: as a group, or
  // each of its paths and fills would take the alpha on its own and show
  // through the ones above it. An opaque one is not made a group, which
  // would cost a buffer the size of the figure at every repaint; the form
  // is ours, so /Group is put or taken away for each use.
  mupdf_protected ("draw_form group", [&] () {
    if (alpha < 255) {
      pdf_obj* g= pdf_dict_put_dict (ctx, fm->xo, PDF_NAME(Group), 2);
      pdf_dict_put (ctx, g, PDF_NAME(S), PDF_NAME(Transparency));
    }
    else pdf_dict_del (ctx, fm->xo, PDF_NAME(Group));
  });
  // q and Q stay outside: a figure which throws halfway must not leave
  // the graphics state one level deeper
  proc->op_q (ctx, proc);
  mupdf_protected ("draw_form", [&] () {
    set_default_gstate (ctx, proc);
    proc->op_cm (ctx, proc, sx, 0, 0, sy, x - b.x0 * sx, y - b.y0 * sy);
    float da= ((float) alpha) / 255.0;
    proc->op_gs_ca (ctx, proc, da);
    proc->op_gs_CA (ctx, proc, da);
    // a form is run against the resources of the stream it occurs in,
    // and the operators here come from no stream: give it an empty stack
    // (the form has resources of its own), the frame which
    // pdf_process_contents would have pushed
    pdf_processor_push_resources (ctx, proc, NULL);
    fz_try (ctx) { proc->op_Do_form (ctx, proc, "Fm", fm->xo); }
    fz_always (ctx) { pdf_drop_obj (ctx, pdf_processor_pop_resources (ctx, proc)); }
    fz_catch (ctx) { fz_rethrow (ctx); }
  });
  proc->op_Q (ctx, proc);
}

// A figure drawn as a drawing costs the interpretation of all of it every
// time a part of it is repainted, and a scroll repaints a strip at a time:
// measured with a plot of 50000 points and 5000 markers, the repaint of a
// frame took 5.8 ms on average and 44 ms at worst while scrolling through
// it, against 3.5 and 22 for the same figure as a PNG. So a figure is also
// kept drawn, at the size it has on the screen, in a pixmap with a
// transparent background, and that is blitted while the size stays the
// same -- until the zoom changes. Not under a transformation of the
// graphics (a figure turned in a drawing): that is drawn as a drawing.
// At most form_cache_max figures, and form_cache_bytes bytes, the oldest
// going first; image_gc empties it for the file it names.
//
// Bitmap images are kept the same way (image_pixmap): drawn through MuPDF
// they were decoded, and converted to the colorspace of the screen (a
// transform of lcms made anew each time), at every repaint -- a sixth of a
// repaint of the browser build for one picture in the page.
struct form_pixmap_entry {
  tree key;          // (the file, width, height)
  fz_pixmap* pix;
};
static array<form_pixmap_entry> form_cache;
static const int form_cache_max= 32;
static const size_t form_cache_bytes= 64 << 20;

static void
form_cache_drop (int i) {
  fz_drop_pixmap (mupdf_context (), form_cache[i].pix);
  array<form_pixmap_entry> rest;
  for (int j=0; j<N(form_cache); j++) if (j != i) rest << form_cache[j];
  form_cache= rest;
}

static void
form_cache_forget (string name) {  // "" or "*": everything
  for (int i= N(form_cache) - 1; i >= 0; i--) {
    tree k= form_cache[i].key;
    if (name == "" || name == "*" ||
        (N(k) > 0 && is_atomic (k[0]) && occurs (name, k[0]->label)))
      form_cache_drop (i);
  }
}

// the first page of the figure, drawn into a transparent w x h pixmap
static fz_pixmap*
render_form_pixmap (mupdf_form fm, int w, int h) {
  fz_context* ctx= mupdf_context ();
  pdf_document* doc= fm->doc;
  fz_pixmap* pix= NULL;
  fz_page* page= NULL;
  fz_device* dev= NULL;
  fz_var (pix); fz_var (page); fz_var (dev);
  fz_try (ctx) {
    page= (fz_page*) pdf_load_page (ctx, doc, 0);
    fz_rect b= fz_bound_page (ctx, page);  // the crop box, turned by /Rotate
    float bw= b.x1 - b.x0, bh= b.y1 - b.y0;
    if (bw <= 0 || bh <= 0) fz_throw (ctx, FZ_ERROR_GENERIC, "empty page");
    fz_matrix ctm= fz_concat (fz_translate (-b.x0, -b.y0),
                              fz_scale (w / bw, h / bh));
    pix= fz_new_pixmap (ctx, fz_device_rgb (ctx), w, h, NULL, 1);
    fz_clear_pixmap (ctx, pix);
    dev= fz_new_draw_device (ctx, fz_identity, pix);
    fz_run_page (ctx, page, dev, ctm, NULL);
    fz_close_device (ctx, dev);
  }
  fz_always (ctx) {
    fz_drop_device (ctx, dev);
    fz_drop_page (ctx, page);
  }
  fz_catch (ctx) {
    fz_drop_pixmap (ctx, pix);
    pix= NULL;
  }
  return pix;
}

// a bitmap image of wf x hf device pixels (fractions of them: the size it
// has in the document) drawn into a transparent pw x ph pixmap, with its
// bottom on the bottom of the pixmap: blitted with its bottom left corner
// where the image would have it, it covers the pixels it would, with the
// same fractions at its edges
static fz_pixmap*
render_image_pixmap (fz_image* img, double wf, double hf, int pw, int ph) {
  fz_context* ctx= mupdf_context ();
  fz_pixmap* pix= NULL;
  fz_device* dev= NULL;
  fz_var (pix); fz_var (dev);
  fz_try (ctx) {
    pix= fz_new_pixmap (ctx, fz_device_rgb (ctx), pw, ph, NULL, 1);
    fz_clear_pixmap (ctx, pix);
    dev= fz_new_draw_device (ctx, fz_identity, pix);
    // the first row of the image at the top (v= 0), as the PDF processor
    // draws it after the flip of its page
    fz_matrix ctm= fz_make_matrix ((float) wf, 0, 0, (float) hf, 0, (float) (ph - hf));
    fz_fill_image (ctx, dev, img, ctm, 1.0f, fz_default_color_params);
    fz_close_device (ctx, dev);
  }
  fz_always (ctx) {
    fz_drop_device (ctx, dev);
  }
  fz_catch (ctx) {
    fz_drop_pixmap (ctx, pix);
    pix= NULL;
  }
  return pix;
}

// a pixmap kept under key, made the newest; NULL if there is none
static fz_pixmap*
cached_pixmap (tree key) {
  for (int i=0; i<N(form_cache); i++)
    if (form_cache[i].key == key) {
      form_pixmap_entry e= form_cache[i];   // the newest goes last
      array<form_pixmap_entry> rest;
      for (int j=0; j<N(form_cache); j++) if (j != i) rest << form_cache[j];
      rest << e;
      form_cache= rest;
      return e.pix;
    }
  return NULL;
}

static void cache_pixmap (tree key, fz_pixmap* pix);

// the pixmap of a figure at a size, drawn now or kept from before
static fz_pixmap*
form_pixmap (tree name, mupdf_form fm, int w, int h) {
  tree key= tuple (name, as_string (w), as_string (h));
  fz_pixmap* pix= cached_pixmap (key);
  if (pix != NULL) return pix;
  pix= render_form_pixmap (fm, w, h);
  if (pix != NULL) cache_pixmap (key, pix);
  return pix;
}

// the pixmap of a bitmap image at a size, drawn now or kept from before
static fz_pixmap*
image_pixmap (tree name, fz_image* img, double wf, double hf, int pw, int ph) {
  tree key= tuple (name, "image", as_string (wf), as_string (hf));
  fz_pixmap* pix= cached_pixmap (key);
  if (pix != NULL) return pix;
  pix= render_image_pixmap (img, wf, hf, pw, ph);
  if (pix != NULL) cache_pixmap (key, pix);
  return pix;
}

// keep pix under key, the oldest going when there are too many
static void
cache_pixmap (tree key, fz_pixmap* pix) {
  form_pixmap_entry e= { key, pix };
  form_cache << e;
  size_t total= 0;
  for (int i=0; i<N(form_cache); i++)
    total += (size_t) form_cache[i].pix->stride * form_cache[i].pix->h;
  while (N(form_cache) > 1 &&
         (N(form_cache) > form_cache_max || total > form_cache_bytes)) {
    total -= (size_t) form_cache[0].pix->stride * form_cache[0].pix->h;
    form_cache_drop (0);
  }
}

void
mupdf_renderer_rep::draw_picture (picture p, SI x, SI y, int alpha) {
  if (mupdf_dry_op (3, 20)) return;
  p= as_mupdf_picture (p);
  mupdf_picture_rep* pict= (mupdf_picture_rep*) p->get_handle ();
  flush_proxy_text (pict->pix);
  if (draw_pixmap_direct (pict->pix, x - p->get_origin_x () * pixel,
                          y - p->get_origin_y () * pixel, alpha, pict->opaque))
    return;
  if (!pict->im) {
    // let's cache the image representation of the pixmap
    // it will be dropped by the object
    pict->im= mupdf_image_from_pixmap (pict->pix);
    if (pict->im == NULL) return;
  }
  int w= p->get_width (), h= p->get_height ();
  int ox= p->get_origin_x (), oy= p->get_origin_y ();
  end_text ();
  image (mupdf_context (), proc, pict->im, alpha,
         w, 0, 0, h,
         to_x (x - ox*pixel), to_y (y - oy*pixel));
}

// the picture scaled by s, its lower left corner at (x, y), with the pixels
// it has now: a picture which changes (the backing store of an editor) is
// not cached as an image, as draw_picture does (the smooth zoom of Vue)
void
mupdf_renderer_rep::draw_picture_scaled (picture p, SI x, SI y, double s,
                                         int alpha) {
  if (mupdf_record) return; // (not in the prototype)
  if (mupdf_dry_op (3, 28)) return;
  p= as_mupdf_picture (p);
  mupdf_picture_rep* pict= (mupdf_picture_rep*) p->get_handle ();
  flush_proxy_text (pict->pix);
  if (pict->opaque && draw_pixmap_scaled_direct (pict->pix, x, y, s, alpha))
    return;
  fz_image* im= mupdf_image_from_pixmap (pict->pix);
  if (im == NULL) return;
  float w= p->get_width () * s, h= p->get_height () * s;
  end_text ();
  image (mupdf_context (), proc, mupdf_image (im), alpha,
         w, 0, 0, h, to_x (x), to_y (y));
  fz_drop_image (mupdf_context (), im);
}

void
mupdf_renderer_rep::draw_scalable (scalable im, SI x, SI y, int alpha) {
  if (mupdf_dry_op (3, 20)) return;
  // debug_convert << "pdf renderer, draw_scalable "
  //   << im->get_name () << " at " << x << ", " << y
  //   << " (" << alpha << ")" << LF;
  if (im->get_type () != scalable_image ||
      (im->get_type () == scalable_image && im->get_effect () != tree ("")))
    renderer_rep::draw_scalable (im, x, y, alpha);
  else {
    url u= im->get_name ();
    tree lookup= tuple (u->t);
    string suf= locase_all (suffix (u));
    if (suf == "pdf" || suf == "eps" || suf == "ps") {
      // a PDF is drawn as what it is, a drawing, at any zoom; so is a
      // PostScript figure, made a PDF once by the converters (Ghostscript,
      // which keeps it a drawing), as the PDF renderer does
      if (!form_pool->contains (lookup))
        form_pool (lookup)= (suf == "pdf") ? load_pdf_form (u)
                                           : load_ps_form (u);
      mupdf_form fm= form_pool [lookup];
      if (!is_nil (fm)) {
        rectangle r= im->get_logical_extents ();
        SI w= r->x2 - r->x1, h= r->y2 - r->y1;
        end_text ();
        // kept drawn at its size on the screen, when it can be blitted
        // (see form_pixmap); drawn as a drawing otherwise
        int pw= (int) (((double) w)/pixel + 0.5);
        int ph= (int) (((double) h)/pixel + 0.5);
        // (recorded as a picture under a transformation too: the page or
        // the shell transforms it, mupdf_record)
        if ((transform_level == 0 || mupdf_record) && pw > 0 && ph > 0 &&
            pw <= 8000 && ph <= 8000) {
          fz_pixmap* pix= form_pixmap (u->t, fm, pw, ph);
          if (mupdf_record) record_image_key= "form:" * as_string (u);
          if (pix != NULL && draw_pixmap_direct (pix, x - r->x1, y - r->y1, alpha))
            return;
          record_image_key= "";
        }
        draw_form (mupdf_context (), proc, fm, alpha,
                   ((double) w)/pixel, ((double) h)/pixel,
                   to_x (x - r->x1), to_y (y - r->y1));
        return;
      }
      // MuPDF cannot read it: the converters may
    }
    mupdf_image im2;
    if (image_pool->contains (lookup))
      im2= image_pool [lookup];
    else {
      fz_image* fzim= mupdf_load_image (u);
      if (fzim == NULL) {
        // not loadable by MuPDF: the generic path converts the file
        renderer_rep::draw_scalable (im, x, y, alpha);
        return;
      }
      im2= mupdf_image (fzim);
      fz_drop_image (mupdf_context (), fzim);
      image_pool (lookup)= im2;
    }
    if (is_nil (im2) || im2->img == NULL) return;
    rectangle r= im->get_logical_extents ();
    SI w= r->x2 - r->x1, h= r->y2 - r->y1;
    int ox= r->x1, oy= r->y1;
    end_text ();
    // kept drawn at its size on the screen (see image_pixmap)
    double wf= ((double) w)/pixel, hf= ((double) h)/pixel;
    int pw= (int) ceil (wf), ph= (int) ceil (hf);
    if ((transform_level == 0 || mupdf_record) &&
        pw > 0 && ph > 0 && pw <= 8000 && ph <= 8000) {
      fz_pixmap* pix= image_pixmap (u->t, im2->img, wf, hf, pw, ph);
      if (mupdf_record) record_image_key= "image:" * as_string (u);
      if (pix != NULL && draw_pixmap_direct (pix, x - ox, y - oy, alpha))
        return;
      record_image_key= "";
    }
    image (mupdf_context (), proc, im2, alpha,
           ((double)w)/pixel, 0,
           0, ((double)h)/pixel ,
           to_x (x - ox), to_y (y - oy));

  }
}

/******************************************************************************
* Glyph rendering
******************************************************************************/

// Glyphs filled with the pattern of a brush pencil: the glyph mask
// modulates the pattern image, sampled where the glyph lands on the device
// (as in the Qt port), and the result is drawn as an image.

// the pattern images decoded as RGB pixmaps, by pattern data
static hashmap<tree,pointer> pattern_pixmap_pool (NULL);

static fz_pixmap*
get_pattern_pixmap (brush br, SI pixel) {
  url u;
  SI w, h;
  tree eff;
  get_pattern_data (u, w, h, eff, br, pixel);
  tree key= tuple (u->t, as_string (w), as_string (h), eff);
  if (pattern_pixmap_pool->contains (key))
    return (fz_pixmap*) pattern_pixmap_pool [key];
  fz_context* ctx= mupdf_context ();
  fz_pixmap* pix= mupdf_load_pixmap (u, w, h, eff, pixel);
  fz_pixmap* rgb= NULL;
  if (pix != NULL) {
    // RGB with alpha, whatever the file provides
    mupdf_protected ("pattern pixmap", [&] () {
      rgb= fz_convert_pixmap (ctx, pix, fz_device_rgb (ctx), NULL, NULL,
                              fz_default_color_params, 1);
    });
    fz_drop_pixmap (ctx, pix);
  }
  pattern_pixmap_pool (key)= (pointer) rgb; // NULL too: do not retry
  return rgb;
}

void
mupdf_renderer_rep::draw_bis (int c, font_glyphs fng, SI x, SI y) {
  fz_context* ctx= mupdf_context ();
  SI xo, yo;
  glyph pre_gl= fng->get (c); if (is_nil (pre_gl)) return;
  glyph gl= shrink (pre_gl, std_shrinkf, std_shrinkf, xo, yo, 1.0);
  int w= gl->width, h= gl->height;
  if (w <= 0 || h <= 0) return;
  brush br= pen->get_brush ();
  fz_pixmap* pat= get_pattern_pixmap (br, brushpx == -1? pixel: brushpx);
  if (pat == NULL) { // no pattern: plain glyph in the color of the pencil
    pencil saved= pen;
    pen= pencil (pen->get_color (), pen->get_width ());
    draw (c, fng, x, y);
    pen= saved;
    return;
  }
  int pattern_alpha= br->get_alpha ();
  int pw= fz_pixmap_width (ctx, pat), ph= fz_pixmap_height (ctx, pat);
  int pn= fz_pixmap_components (ctx, pat), stride= fz_pixmap_stride (ctx, pat);
  unsigned char* ps= fz_pixmap_samples (ctx, pat);
  // device position of the top left pixel of the glyph (the device y axis
  // points downwards, see the matrix of begin)
  int tx= (int) floor (to_x (x - xo*std_shrinkf));
  int ty= (int) floor (- to_y (y + yo*std_shrinkf));
  int nr_cols= std_shrinkf*std_shrinkf;
  if (nr_cols >= 64) nr_cols= 64;
  unsigned char *samples= (unsigned char *)
    Memento_label (fz_malloc (ctx, h*w*4), "pattern_glyph_data");
  unsigned char *d= samples;
  // the pattern is anchored at the origin of the document, as the fills
  // are (placed_pattern): its device position is (to_x (0), -to_y (0))
  int ax= tx - (int) floor (to_x (0)), ay= ty + (int) floor (to_y (0));
  for (int j=0; j<h; j++) {
    int py= ((ay + j) % ph + ph) % ph;
    for (int i=0; i<w; i++) {
      int px= ((ax + i) % pw + pw) % pw;
      unsigned char* s= ps + py*stride + px*pn;
      int r= s[0], g= (pn >= 3? s[1]: s[0]), b= (pn >= 3? s[2]: s[0]);
      int a= (pn == 4 || pn == 2)? s[pn-1]: 255;
      if (get_reverse_colors ()) reverse (r, g, b);
      int cov= (gl->get_x (i, j) * pattern_alpha) / nr_cols; // 0..255
      // fz pixmaps with alpha are premultiplied, and so is the result
      d[0]= (r*cov)/255;
      d[1]= (g*cov)/255;
      d[2]= (b*cov)/255;
      d[3]= (a*cov)/255;
      d+= 4;
    }
  }
  fz_pixmap* pix= NULL;
  fz_image* im= NULL;
  mupdf_protected ("pattern glyph image", [&] () {
    pix= fz_new_pixmap_with_data (ctx, fz_device_rgb (ctx),
                                  w, h, NULL, 1, w*4, samples);
    im= fz_new_image_from_pixmap (ctx, pix, NULL);
  });
  if (im == NULL) {
    if (pix != NULL) fz_drop_pixmap (ctx, pix);
    else fz_free (ctx, samples);
    return;
  }
  mupdf_image mi (im);
  fz_drop_pixmap (ctx, pix);
  fz_drop_image (ctx, im);
  end_text ();
  image (ctx, proc, mi, 255, w, 0.0, 0.0, h,
         to_x (x - xo*std_shrinkf), to_y (y + yo*std_shrinkf - h*pixel));
}

static
pdf_font_desc *load_pdf_font (string fontname) {
  int pos= search_forwards (":", fontname);
  string fname= (pos==-1? fontname: fontname (0, pos));
  // compound and other virtual fonts ("compound-(math ...)") have no file:
  // do not ask kpsewhich about them (the shell chokes on the name)
  if (occurs (" ", fname) || occurs ("(", fname) || occurs ("[", fname))
    return NULL;
  url u = url_none ();
  {
    //debug_convert << " try freetype " << LF;
    u = tt_font_find (fname);
    //debug_convert << fname << " " << u << LF;
  }
  if (!is_none (u)) {
    int pos= search_forwards (".", fontname);
    string rname= (pos==-1? fontname: fontname (0, pos));
    pdf_font_desc* fontdesc= NULL;
    {
      //debug_convert << "fz_new_font_from_file "  << u  << LF;
      c_string path (concretize (u));
      fz_font *font= mupdf_font_from_file (path);
      if (font) {
        // protected: the descriptor takes the font over, and drops it
        fz_context* ctx= mupdf_context ();
        bool ok= mupdf_protected ("load_pdf_font", [&] () {
          fontdesc= pdf_new_font_desc (ctx);
          fontdesc->font= font;
          fontdesc->encoding= pdf_load_system_cmap (ctx, "Identity-H");
        });
        if (!ok) {
          if (fontdesc != NULL) pdf_drop_font (ctx, fontdesc);
          else fz_drop_font (ctx, font);
          fontdesc= NULL;
        }
        // FIXME: do we need to care about all the other fields? (seems not)
        // fix the encoding for FreeType
        // see tt_face_rep::tt_face_rep
        else mupdf_select_custom_charmap (fontdesc->font);
      }
    }
    if (fontdesc != NULL) {
      return fontdesc;
    }
    else {
//      convert_warning << "mupdf_renderer, font: " << fname
//          << " in file " << u << " cannot be loaded. "
//          << "Will be rendered as pixmaps" << LF;
    }
  }
  return NULL;
}

// FIXME: cannot we handle more easily font size? (also in pdf_hummus)
static float
font_size (string name) {
  int pos= search_backwards (".", name);
  int szpos= pos-1;
  while ((szpos>0) && is_numeric (name[szpos-1])) szpos--;
  double size= as_double (name (szpos, pos));
  if (size == 0) size= 10;
  int end= pos+1;
  while (end < N(name) && is_numeric (name[end])) end++;
  double dpi= as_double (name (pos+1, end));
  double mag= (size) * (dpi/72.0);
  return mag;
}

// FreeType is reached only with MuPDF's lock held. The lock is what
// serializes FreeType between the threads MuPDF may run, and it points
// FreeType's allocator at the calling context: a face which allocates
// on first use -- an OpenType one asked for a glyph name loads its table
// of names then -- crashed the PDF renderer when it was asked directly.
// Selecting a charmap and looking up an index do not allocate, but the
// discipline is kept everywhere so that it does not depend on that.
void
mupdf_select_custom_charmap (fz_font* font) {
  fz_context* ctx= mupdf_context ();
  FT_Face face= (font == NULL) ? NULL : (FT_Face) fz_font_ft_face (ctx, font);
  if (face == NULL) return;
  fz_ft_lock (ctx);
  ft_select_charmap (face, ft_encoding_adobe_custom);
  fz_ft_unlock (ctx);
}

unsigned int
mupdf_glyph_index (fz_font* font, int i) {
  if (i >= 0xc000000) return i - 0xc000000;
  fz_context* ctx= mupdf_context ();
  FT_Face face= (font == NULL) ? NULL : (FT_Face) fz_font_ft_face (ctx, font);
  if (face == NULL) return 0;
  fz_ft_lock (ctx);
  FT_UInt g= ft_get_char_index (face, i);
  fz_ft_unlock (ctx);
  return g;
}

/******************************************************************************
* The outlines of glyphs, for the GPU renderer of the Vue port, which draws
* them in its fragment shader (vue_gpu.cpp, Slug): the font and the glyph
* as draw uses them, the curves as quadratics in em units (y up)
******************************************************************************/

struct outline_walk {
  array<double>* q;
  double lx, ly, sx, sy;
};

static void
outline_quad (outline_walk* w, double x2, double y2, double x3, double y3) {
  (*w->q) << w->lx << w->ly << x2 << y2 << x3 << y3;
  w->lx= x3; w->ly= y3;
}

static void
outline_close (fz_context* ctx, void* arg) {
  (void) ctx;
  outline_walk* w= (outline_walk*) arg;
  if (w->lx != w->sx || w->ly != w->sy)
    outline_quad (w, (w->lx + w->sx) / 2, (w->ly + w->sy) / 2, w->sx, w->sy);
}

static void
outline_move (fz_context* ctx, void* arg, float x, float y) {
  outline_walk* w= (outline_walk*) arg;
  outline_close (ctx, arg);
  w->lx= w->sx= x; w->ly= w->sy= y;
}

static void
outline_line (fz_context* ctx, void* arg, float x, float y) {
  (void) ctx;
  outline_walk* w= (outline_walk*) arg;
  outline_quad (w, (w->lx + x) / 2, (w->ly + y) / 2, x, y);
}

static void
outline_quadto (fz_context* ctx, void* arg, float x1, float y1, float x2, float y2) {
  (void) ctx;
  outline_quad ((outline_walk*) arg, x1, y1, x2, y2);
}

// a cubic as n quadratics, n from the size of its third derivative (the
// error of each piece goes as 1/n^3): at most 1/2048 of an em
static void
outline_curve (fz_context* ctx, void* arg, float x1, float y1,
               float x2, float y2, float x3, float y3) {
  (void) ctx;
  outline_walk* w= (outline_walk*) arg;
  double x0= w->lx, y0= w->ly;
  double ex= x3 - 3*x2 + 3*x1 - x0, ey= y3 - 3*y2 + 3*y1 - y0;
  double err= sqrt (ex*ex + ey*ey) * sqrt (3.0) / 36.0;
  int n= max (1, min (8, (int) ceil (cbrt (err * 2048.0))));
  for (int i= 0; i < n; i++) {
    double ta= (double) i / n, tb= (double) (i+1) / n, h= tb - ta;
    auto P= [&] (double t, double& x, double& y) {
      double m= 1 - t;
      x= m*m*m*x0 + 3*m*m*t*x1 + 3*m*t*t*x2 + t*t*t*x3;
      y= m*m*m*y0 + 3*m*m*t*y1 + 3*m*t*t*y2 + t*t*t*y3; };
    auto D= [&] (double t, double& x, double& y) {
      double m= 1 - t;
      x= 3*(m*m*(x1-x0) + 2*m*t*(x2-x1) + t*t*(x3-x2));
      y= 3*(m*m*(y1-y0) + 2*m*t*(y2-y1) + t*t*(y3-y2)); };
    double ax, ay, bx, by, dax, day, dbx, dby;
    P (ta, ax, ay); P (tb, bx, by); D (ta, dax, day); D (tb, dbx, dby);
    // the control point: the mean of the two tangent estimates
    outline_quad (w, (ax + dax*h/2 + bx - dbx*h/2) / 2,
                  (ay + day*h/2 + by - dby*h/2) / 2, bx, by);
  }
}

// the MuPDF font of a TeXmacs font, as draw loads it, and the size of an
// em in pixels; NULL when the font has no file
static fz_font*
glyph_font (string fontname, double& em) {
  if (!native_fonts->contains (fontname)) {
    pdf_font_desc* fd= load_pdf_font (fontname);
    native_fonts (fontname)= mupdf_font (fd);
    if (fd != NULL) pdf_drop_font (mupdf_context (), fd);
  }
  pdf_font_desc* fd= native_fonts (fontname)->fn;
  if (fd == NULL || fd->font == NULL) return NULL;
  em= font_size (fontname) / std_shrinkf;
  return fd->font;
}

// the glyph filled and stroked as draw renders it when the glyphs are made
// bolder (text rendering mode 2, glyph_bold): the text of one glyph drawn
// into a pixmap of its own, an alpha (NULL for a glyph with no ink; not
// made bolder when bold is 0: a glyph too large for MuPDF's cache). The
// commands of the core of Tau say their glyphs so, as its pixels have them
static fz_pixmap*
bold_glyph_pixmap (fz_context* ctx, fz_font* font, int gid, fz_matrix trm,
                   double bold) {
  fz_text* text= NULL;
  fz_stroke_state* stroke= NULL;
  fz_device* dev= NULL;
  fz_pixmap* pix= NULL;
  fz_var (text); fz_var (stroke); fz_var (dev); fz_var (pix);
  fz_try (ctx) {
    text= fz_new_text (ctx);
    fz_show_glyph (ctx, text, font, trm, gid, 0, 0, 0, FZ_BIDI_LTR, FZ_LANG_UNSET);
    if (bold > 0.0) {
      stroke= fz_new_stroke_state (ctx);
      stroke->linewidth= (float) bold;
      stroke->linejoin= FZ_LINEJOIN_ROUND;
    }
    fz_irect box= fz_round_rect (fz_bound_text (ctx, text, stroke, fz_identity));
    if (!fz_is_empty_irect (box)) {
      box.x0 -= 1; box.y0 -= 1; box.x1 += 1; box.y1 += 1;
      pix= fz_new_pixmap_with_bbox (ctx, NULL, box, NULL, 1);
      fz_clear_pixmap (ctx, pix);
      dev= fz_new_draw_device (ctx, fz_identity, pix);
      float black= 0.f;
      fz_fill_text (ctx, dev, text, fz_identity, fz_device_gray (ctx), &black, 1.f,
                    fz_default_color_params);
      if (stroke != NULL)
        fz_stroke_text (ctx, dev, text, stroke, fz_identity, fz_device_gray (ctx),
                        &black, 1.f, fz_default_color_params);
      fz_close_device (ctx, dev);
    }
  }
  fz_always (ctx) {
    fz_drop_device (ctx, dev);
    fz_drop_stroke_state (ctx, stroke);
    fz_drop_text (ctx, text);
  }
  fz_catch (ctx) {
    fz_drop_pixmap (ctx, pix);
    fz_rethrow (ctx);
  }
  return pix;
}

bool
mupdf_glyph_bitmap (string fontname, int c, string& cov,
                    int& w, int& h, int& x0, int& y0) {
  double em= 0;
  fz_font* font= glyph_font (fontname, em);
  if (font == NULL) return false;
  unsigned int gid= mupdf_glyph_index (font, c);
  fz_context* ctx= mupdf_context ();
  // the glyph space (y up, an em a unit) to the device (y down), the
  // origin on a whole pixel, as the text of draw lands
  fz_matrix ctm= fz_make_matrix ((float) em, 0, 0, (float) -em, 0, 0);
  fz_irect scissor= fz_infinite_irect;
  fz_pixmap* pix= NULL;
  double bold= glyph_bold ();
  if (!mupdf_protected ("mupdf_glyph_bitmap", [&] () {
        if (bold > 0.0) pix= bold_glyph_pixmap (ctx, font, (int) gid, ctm, bold);
        else pix= fz_render_glyph_pixmap (ctx, font, (int) gid, &ctm, &scissor,
                                          fz_text_aa_level (ctx));
        // (MuPDF renders no glyph of more than 256 pixels, MAX_GLYPH_SIZE,
        // a large zoom: filled from its outline then, by a draw device)
        if (pix == NULL && bold <= 0.0)
          pix= bold_glyph_pixmap (ctx, font, (int) gid, ctm, 0.0); }))
    return false;
  cov= string ();
  w= h= x0= y0= 0;
  if (pix == NULL) return true; // a glyph with no ink (a space)
  w= pix->w; h= pix->h; x0= pix->x; y0= pix->y;
  cov= string ((int) (w * h));
  for (int y= 0; y < h; y++) {
    const unsigned char* sp= pix->samples + (size_t) y * pix->stride;
    for (int x= 0; x < w; x++, sp += pix->n) cov[y*w + x]= (char) sp[pix->n - 1];
  }
  fz_drop_pixmap (ctx, pix);
  return true;
}

bool
mupdf_glyph_outline (string fontname, int c, array<double>& q, double& em) {
  fz_font* font= glyph_font (fontname, em);
  if (font == NULL) return false;
  unsigned int gid= mupdf_glyph_index (font, c);
  fz_context* ctx= mupdf_context ();
  fz_path* path= NULL;
  if (!mupdf_protected ("mupdf_glyph_outline", [&] () {
        path= fz_outline_glyph (ctx, font, (int) gid, fz_identity); }))
    return false;
  q= array<double> ();
  if (path == NULL) return true; // a glyph with no ink (a space)
  outline_walk w= { &q, 0, 0, 0, 0 };
  fz_path_walker walker= { outline_move, outline_line, outline_curve,
                           outline_close, outline_quadto, NULL, NULL, NULL };
  mupdf_protected ("mupdf_glyph_outline, walk", [&] () {
    fz_walk_path (ctx, path, &walker, &w);
  });
  outline_close (ctx, &w);
  fz_drop_path (ctx, path);
  return true;
}

void
mupdf_renderer_rep::draw (int c, font_glyphs fng, SI x, SI y) {
  if (mupdf_record) {
    // (a glyph of another boldness is another glyph: the page keeps each
    // coverage by its number, and a change of the preference shows at once)
    string key= fng->res_name * "/" * as_string (c);
    if (glyph_bold () > 0.0) key << "/" << as_string (glyph_bold ());
    int id= record_glyph_id [key];
    if (id == 0) {
      // the glyph as MuPDF renders it, else the bitmap of TeXmacs
      id= (int) (record_glyph_place.size () / 4) + 1;
      record_glyph_id (key)= id;
      string cov;
      int w= 0, h= 0, x0= 0, y0= 0;
      if (mupdf_glyph_bitmap (fng->res_name, c, cov, w, h, x0, y0))
        record_glyph_place.insert (record_glyph_place.end (), { 0, x0, y0, h });
      else {
        glyph pre_gl= fng->get (c);
        SI xo= 0, yo= 0;
        if (!is_nil (pre_gl)) {
          glyph gl= shrink (pre_gl, std_shrinkf, std_shrinkf, xo, yo, 1.0);
          w= gl->width; h= gl->height;
          int nr_cols= min (64, std_shrinkf * std_shrinkf);
          cov= string (w * h);
          for (int j= 0; j < h; j++)
            for (int i= 0; i < w; i++)
              cov[j*w + i]= (char) min (255, (255 * gl->get_x (i, j)) / nr_cols);
        }
        record_glyph_place.insert (record_glyph_place.end (), { 1, (int) xo, (int) yo, h });
      }
      record_int (mupdf_record_glyphs, id);
      record_int (mupdf_record_glyphs, w);
      record_int (mupdf_record_glyphs, h);
      for (int i= 0; i < w * h; i++) mupdf_record_glyphs.push_back (cov[i]);
    }
    const int* pl= &record_glyph_place [4 * (id - 1)];
    int left, top;
    if (pl[0] == 0) { left= (int) to_x (x) + pl[1]; top= (int) -to_y (y) + pl[2]; }
    else {
      left= (int) to_x (x - pl[1] * std_shrinkf);
      top= (int) -to_y (y + pl[2] * std_shrinkf - pl[3] * pixel) - pl[3];
    }
    mupdf_record_ops.insert (mupdf_record_ops.end (),
      { 2, id, left, top, record_rgba (pen->get_color ()) });
    return;
  }
  if (mupdf_dry_op (0, 16)) return;
  if (pen->get_type () == pencil_brush &&
      !is_nil (pen->get_brush ()) &&
      pen->get_brush ()->get_type () == brush_pattern) {
    draw_bis (c, fng, x, y); // glyphs filled with a pattern
    return;
  }
  string fontname = fng->res_name;
  pdf_font_desc* fontdesc= NULL;

  begin_text ();

  if (cfn != fontname) {
    // change font
    cfn= fontname;
    // try to find a native font
    if (!native_fonts->contains (fontname)) {
      fontdesc= load_pdf_font (fontname);
      if (fontdesc) {
        native_fonts (fontname)= mupdf_font (fontdesc);
        pdf_drop_font (mupdf_context (), fontdesc);
      } else {
        native_fonts (fontname)= mupdf_font (NULL);
        // this means use bitmap glyphs
      }
    } else {
      fontdesc= native_fonts (fontname)->fn;
    }
    if (fontdesc) {
      // we have a native font
      fsize = font_size (fontname);
      proc->op_Tf (mupdf_context (), proc, "draw", fontdesc, fsize/std_shrinkf);
    }
  } else {
    fontdesc= native_fonts (fontname)->fn;
  }
  // draw glyph
  if (fontdesc) {
    proc->op_Td (mupdf_context (), proc,
                 to_x (x) - prev_text_x, to_y (y) - prev_text_y);
    prev_text_x= to_x (x);
    prev_text_y= to_y (y);
    glyph gl= fng->get (c);
    if (is_nil (gl)) return;
    unsigned int gl_index; // = gl->index;
    {
      // apriori we already have the glyph index in gl->index
      // however we cannot trust this value since it is manipulated
      // in tt_face.cpp to go aroung a problem with glyph mapping in
      // Type1 fonts (for example) for pdf_hummus
      //
      // MuPDF seems to like the glyph value returned by
      // ft_get_char_index on the FT_Face it will use.
      gl_index= mupdf_glyph_index (fontdesc->font, c);
    }
    char glyphs[2] = { (char)(gl_index >> 8), (char)(gl_index) };
    // the width of the stroke which makes the glyphs bolder (the lines
    // select theirs again, see select_line_width)
    double bold= glyph_bold ();
    if (bold > 0.0 && current_width != bold) {
      proc->op_w (mupdf_context (), proc, bold);
      current_width= bold;
    }
    proc->op_Tj (mupdf_context (), proc, glyphs, 2);
    return;
  }
  // we do not have a native font, draw a bitmap
  // we use an "immediate" approach, without trying to build a Type3 font
  // this is appropriate for raster rendering, but we need to change it
  // if we want to render to a PDF file
  // get the pixmap
  color fgc= pen->get_color ();
  basic_character xc (c, fng, std_shrinkf, fgc, 0);
  mupdf_image mi= character_image [xc];
  if (is_nil (mi)) {
    int r, g, b, a;
    get_rgb (fgc, r, g, b, a);
    if (get_reverse_colors ()) reverse (r, g, b);
    SI xo, yo;
    glyph pre_gl= fng->get (c); if (is_nil (pre_gl)) return;
    glyph gl= shrink (pre_gl, std_shrinkf, std_shrinkf, xo, yo, 1.0);
    int w= gl->width, h= gl->height;

    unsigned char *samples = (unsigned char *)
         Memento_label (fz_malloc (mupdf_context (), h*w*4),
                        "glyph_pixmap_data");
    int nr_cols= std_shrinkf*std_shrinkf;
    if (nr_cols >= 64) nr_cols= 64;
    unsigned char *d= samples;
    for (int y=0; y <h; y++) {
      for (int x=0; x <w; x++) {
        int col = gl->get_x (x, y);
        // we need to store premultiplied values for fz_pixmap
        int alpha= ((a*col)/nr_cols) & 0xFF;
        d[0] = (r*alpha)/255;
        d[1] = (g*alpha)/255;
        d[2] = (b*alpha)/255;
        d[3] = alpha;
        d+= 4;
      }
    }
    fz_pixmap* pix= NULL;
    fz_image* im= NULL;
    mupdf_protected ("glyph image", [&] () {
      pix= fz_new_pixmap_with_data (mupdf_context (),
                                    fz_device_rgb (mupdf_context ()),
                                    w, h, NULL, 1, w*4, samples);
      im= fz_new_image_from_pixmap (mupdf_context (), pix, NULL);
    });
    if (im == NULL) { // the glyph is not drawn
      if (pix != NULL) fz_drop_pixmap (mupdf_context (), pix);
      else fz_free (mupdf_context (), samples);
      return;
    }
    mi= mupdf_image (im);
    mi->xo= xo; mi->yo= yo;
    character_image (xc)= mi;
    fz_drop_pixmap (mupdf_context (), pix);
    fz_drop_image (mupdf_context (), im);
  }
  // draw the character
  image (mupdf_context (), proc, mi, 255,
         mi->w, 0.0, 0.0, mi->h,
         to_x (x- mi->xo*std_shrinkf), to_y (y+ mi->yo*std_shrinkf-mi->h*pixel));
}

/******************************************************************************
 * Main renderer
 ******************************************************************************/

mupdf_renderer_rep*
the_mupdf_renderer () {
  static mupdf_renderer_rep* the_renderer= NULL;
  if (!the_renderer) {
    the_renderer= tm_new<mupdf_renderer_rep> ();
  }
  return the_renderer;
}

/******************************************************************************
* Copying regions
******************************************************************************/


// fitz does not have a function for low lever copy of pixmaps
// we have to do it ourselves

static void
translate_pixmap (fz_pixmap *dest_pix, fz_irect dest_rect,
                  fz_pixmap *src_pix, int dx, int dy) {
  fz_context *ctx= mupdf_context ();
  fz_irect src_rect = fz_translate_irect (dest_rect,  -dx, -dy);
  src_rect = fz_intersect_irect (src_rect, fz_pixmap_bbox (ctx, src_pix));
  src_rect = fz_intersect_irect (src_rect,
                fz_translate_irect (fz_pixmap_bbox (ctx, dest_pix), -dx, -dy));
  dest_rect = fz_translate_irect (src_rect,  dx, dy);
  if (fz_is_empty_irect(dest_rect))  return;
  // all set up, let's do the work now
  {
    unsigned char *srcp;
    unsigned char *destp;
    unsigned int y, w;
    size_t destspan, srcspan;
    w = (unsigned int)(dest_rect.x1 - dest_rect.x0);
    y = (unsigned int)(dest_rect.y1 - dest_rect.y0);

    srcspan = src_pix->stride;
    srcp = src_pix->samples + srcspan * (src_rect.y0 - src_pix->y) +
           (src_rect.x0 - src_pix->x) * (size_t)src_pix->n;
    destspan = dest_pix->stride;
    destp = dest_pix->samples + destspan * (dest_rect.y0 - dest_pix->y) +
            (dest_rect.x0 - dest_pix->x) * (size_t)dest_pix->n;

    if (src_pix->n == dest_pix->n)
    {
      w *= src_pix->n;
      do
      {
        memcpy (destp, srcp, w);
        srcp += srcspan;
        destp += destspan;
      }
      while (--y);
    }
    else
    {
      cout << "mupdf_renderer_rep / translate_pixmap : non compatible pixmaps"
           << LF;
    }
  }
}


void
mupdf_renderer_rep::fetch (SI x1, SI y1, SI x2, SI y2, renderer ren, SI x, SI y) {
  if (mupdf_record) return;
  if (mupdf_dry_op (5, 32)) return;
  ASSERT (ren != NULL, "invalid situation");
  if (ren->is_printer ()) return;
  mupdf_renderer_rep* src= (mupdf_renderer_rep*) ren->get_handle ();
  if (src->pixmap == pixmap && x1 == x && y1 == y) return;
  outer_round (x1, y1, x2, y2);
  SI X1= x1, Y1= y1;
  x1= max (x1, cx1- ox);
  y1= max (y1, cy1- oy);
  x2= min (x2, cx2- ox);
  y2= min (y2, cy2- oy);
  decode (X1, Y1);
  decode (x1, y1);
  decode (x2, y2);
  src->decode (x, y);
  x += x1 - X1;
  y += y1 - Y1;
  if (x1<x2 && y2<y1) {
    //  XCopyArea (dpy, src->win, win, gc, x, y, x2-x1, y1-y2, x1, y2);
    translate_pixmap (pixmap, fz_make_irect (x1, y2, x2, y1),
                      src->pixmap, x1-x, y1-y);
  }
}

/******************************************************************************
 * Shadow management methods 
 ******************************************************************************/

/******************************************************************************
* The shadow of a renderer is a proxy, as in the Qt port: a renderer of its
* own (its own device and graphics state) on the same pixmap, so that the
* editor draws straight into its backing store. The shadow used to be a
* pixmap of its own, and a full repaint copied the backing store into it,
* each paragraph back as it was drawn (apply_shadow) and the whole
* rectangle once more at the end: a third of the time of a repaint went to
* those copies. A proxy makes them no-ops. The shadow of a proxy (the
* store of the active graphics of the editor) is a real copy, again as in
* the Qt port.
******************************************************************************/

void
mupdf_renderer_rep::new_shadow (renderer& ren) {
  SI mw, mh, sw, sh;
  get_extents (mw, mh);
  bool want_proxy= !proxy;
  if (ren != NULL) {
    mupdf_renderer_rep* old= static_cast<mupdf_renderer_rep*>(ren);
    ren->get_extents (sw, sh);
    if (sw != mw || sh != mh || old->proxy != want_proxy) {
      delete_shadow (ren);
      ren= NULL;
    }
    else if (want_proxy && old->pixmap != pixmap)
      old->begin (pixmap); // our pixmap was replaced (resize, density)
  }
  if (ren == NULL)  {
    mupdf_renderer_rep* sh= tm_new<mupdf_renderer_rep> (mw, mh);
    if (want_proxy) {
      sh->proxy= true;
      sh->begin (pixmap);
    }
    else {
      fz_pixmap *pix= mupdf_new_pixmap (mw, mh);
      sh->begin (pix);
      fz_drop_pixmap (mupdf_context (), pix);
    }
    ren= (renderer) sh;
  }
}

// back to the state of begin on the same device, or begin on pix
void
mupdf_renderer_rep::reset_proxy (fz_pixmap* pix) {
  if (dev == NULL || proc == NULL || pixmap != pix || transform_level != 0) {
    begin (pix);
    return;
  }
  end_text ();
  fz_context* ctx= mupdf_context ();
  mupdf_protected ("reset_proxy", [&] () {
    while (clip_level > 0) { proc->op_Q (ctx, proc); clip_level--; }
  });
  clip_level= 0;
  fg= -1; bg= -1; lw= -1;
  current_width= -1.0;
  cfn= "";
  fill_is_pattern= false;
}

void 
mupdf_renderer_rep::delete_shadow (renderer& ren)  {
  if (ren != NULL) {
    static_cast<mupdf_renderer_rep*>(ren)->end();
    tm_delete (ren);
    ren= NULL;
  }
}

extern "C" {
// not exported from fitz/pixmap-imp.h
  void fz_copy_pixmap_rect(fz_context *ctx, fz_pixmap *dest, fz_pixmap *src, fz_irect r, const fz_default_colorspaces *default_cs);
}

void 
mupdf_renderer_rep::get_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) {
  // FIXME: we should use the routine fetch later
  ASSERT (ren != NULL, "invalid renderer");
  if (ren->is_printer ()) return;
  mupdf_renderer_rep* shadow= static_cast<mupdf_renderer_rep*>(ren);
  outer_round (x1, y1, x2, y2);
  x1= max (x1, cx1- ox);
  y1= max (y1, cy1- oy);
  x2= min (x2, cx2- ox);
  y2= min (y2, cy2- oy);
  shadow->ox= ox;
  shadow->oy= oy;
  shadow->master= this;
  shadow->cx1= x1+ ox;
  shadow->cy1= y1+ oy;
  shadow->cx2= x2+ ox;
  shadow->cy2= y2+ oy;
  
  decode (x1, y1);
  decode (x2, y2);
  if (shadow->pixmap == pixmap) {
    // a proxy: the state of the outermost q (no clip left from the previous
    // repaint) and the rectangle as its clip, in the space of the processor
    // (y up). The device and the processor are kept: making them anew at
    // each repaint cost a fifth of it (freeing the processor gives its
    // memory back to the system)
    shadow->reset_proxy (pixmap);
    if (x1 >= x2 || y2 >= y1) x2= x1, y1= y2; // nothing visible
    fz_context* ctx= mupdf_context ();
    pdf_processor* sp= shadow->proc;
    bool saved= false;
    mupdf_protected ("get_shadow", [&] () {
      sp->op_q (ctx, sp);
      saved= true;
      sp->op_re (ctx, sp, x1, -y1, x2-x1, y1-y2);
      sp->op_W (ctx, sp);
      sp->op_n (ctx, sp);
    });
    if (saved) shadow->clip_level++;
    return;
  }
  end_text ();
  if (x1<x2 && y2<y1) {
    fz_irect rect= fz_make_irect (x1, y2, x2, y1);
    fz_copy_pixmap_rect (mupdf_context(), shadow->pixmap, pixmap, rect, NULL);
  }
}

void
mupdf_renderer_rep::put_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) {
  // FIXME: we should use the routine fetch later
  ASSERT (ren != NULL, "invalid renderer");
  if (ren->is_printer ()) return;
  mupdf_renderer_rep* shadow= static_cast<mupdf_renderer_rep*>(ren);
  shadow->end_text ();
  if (shadow->pixmap == pixmap) return; // a proxy drew in place
  outer_round (x1, y1, x2, y2);
  x1= max (x1, cx1- ox);
  y1= max (y1, cy1- oy);
  x2= min (x2, cx2- ox);
  y2= min (y2, cy2- oy);
  decode (x1, y1);
  decode (x2, y2);
  if (x1<x2 && y2<y1) {
    fz_irect rect= fz_make_irect (x1, y2, x2, y1);
    fz_copy_pixmap_rect (mupdf_context(), pixmap, shadow->pixmap, rect, NULL);
  }
}

void 
mupdf_renderer_rep::apply_shadow (SI x1, SI y1, SI x2, SI y2)  {
  if (mupdf_record) return;
  if (mupdf_dry_op (5, 20)) return;
  if (master == NULL) return;
  if (pixmap == static_cast<mupdf_renderer_rep*>(master)->pixmap) return;
  outer_round (x1, y1, x2, y2);
  decode (x1, y1);
  decode (x2, y2);
  static_cast<mupdf_renderer_rep*>(master)->encode (x1, y1);
  static_cast<mupdf_renderer_rep*>(master)->encode (x2, y2);
  master->put_shadow (this, x1, y1, x2, y2);
}
