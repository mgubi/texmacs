
/******************************************************************************
* MODULE     : qt_picture_test.cpp
* DESCRIPTION: tests of the cache of the pictures loaded by Qt
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_test.hpp"

// (a test of the Qt builds only: the others load their pictures otherwise)
#ifdef QTTEXMACS

#include "picture.hpp"
#include "colors.hpp"
#include "file.hpp"
#include "sys_utils.hpp"
#include <QImage>
#include <QColor>
#include <QGuiApplication>
#include <utime.h>
#include <time.h>

// a png of 4 x 2 pixels of one color, with the given modification time
static void
save_png (url u, QColor c, time_t mtime) {
  QImage im (4, 2, QImage::Format_ARGB32);
  im.fill (c);
  c_string name (concretize (u));
  im.save (QString ((char*) name), "PNG");
  struct utimbuf t;
  t.actime= mtime;
  t.modtime= mtime;
  utime ((char*) name, &t);
}

static int
red_of (picture p) {
  int r, g, b, a;
  get_rgb_color (p->get_pixel (1, 1), r, g, b, a);
  return r;
}

// a picture whose file changed is loaded again
static void
test_file_change () {
  if (get_env ("TEXMACS_HOME_PATH") == "")
    SKIP ("TEXMACS_HOME_PATH is not set");
  url u= url ("$TEXMACS_HOME_PATH") * url ("qt_picture_test.png");
  time_t now= time (NULL);
  save_png (u, QColor (255, 0, 0), now - 100);
  picture p1= load_picture (u, 4, 2, "", 1);
  CHECK_EQ (red_of (p1), 255);
  save_png (u, QColor (0, 0, 255), now);
  picture p2= load_picture (u, 4, 2, "", 1);
  CHECK_EQ (red_of (p2), 0);
  // unchanged: the picture of the cache
  picture p3= load_picture (u, 4, 2, "", 1);
  CHECK_EQ (red_of (p3), 0);
  remove (u);
}

static void
save_text (url u, string s) {
  save_string (u, s, false);
}

static bool
dark_at (picture p, int x, int y) {
  int r, g, b, a;
  get_rgb_color (p->get_pixel (x, y), r, g, b, a);
  return a > 128 && r + g + b < 200;
}

// the point markers of gnuplot: a <use> painted in currentColor takes the
// colour of the <use> (#878)
static void
test_svg_marker_colour () {
  if (get_env ("TEXMACS_HOME_PATH") == "")
    SKIP ("TEXMACS_HOME_PATH is not set");
  url u= url ("$TEXMACS_HOME_PATH") * url ("qt_picture_test_marker.svg");
  save_text (u,
    "<svg xmlns='http://www.w3.org/2000/svg' "
    "xmlns:xlink='http://www.w3.org/1999/xlink' width='40' height='20' "
    "viewBox='0 0 40 20'><defs>"
    "<circle id='gpPt5' stroke-width='0.222' stroke='currentColor' "
    "cx='0' cy='0' r='1'/>"
    "<use xlink:href='#gpPt5' id='gpPt6' fill='currentColor' "
    "stroke='none'/></defs>"
    "<g color='black' stroke='currentColor'>"
    "<use xlink:href='#gpPt6' transform='translate(10,10) scale(8)' "
    "color='rgb(148,   0, 211)'/></g></svg>");
  picture p= load_picture (u, 40, 20, "", 1);
  int r, g, b, a;
  get_rgb_color (p->get_pixel (10, 10), r, g, b, a);
  CHECK_EQ (r, 148);
  CHECK_EQ (g, 0);
  CHECK_EQ (b, 211);
  remove (u);
}

// enhanced text of gnuplot: a <tspan> moved by dy (#878)
static void
test_svg_superscript () {
  if (get_env ("TEXMACS_HOME_PATH") == "")
    SKIP ("TEXMACS_HOME_PATH is not set");
  url u= url ("$TEXMACS_HOME_PATH") * url ("qt_picture_test_sup.svg");
  save_text (u,
    "<svg xmlns='http://www.w3.org/2000/svg' width='100' height='60' "
    "viewBox='0 0 100 60'><g font-family='Arial' font-size='20' "
    "fill='black'><text x='5' y='55'><tspan>a</tspan>"
    "<tspan dy='-35.00px'>H</tspan><tspan dy='35.00'></tspan>"
    "</text></g></svg>");
  picture p= load_picture (u, 100, 60, "", 1);
  // the H is between y = 5 and 20, right of the a
  bool high= false;
  for (int y= 0; y < 25; y++)
    for (int x= 0; x < 100; x++)
      if (dark_at (p, x, 59 - y)) high= true;
  bool low_right= false;
  for (int y= 40; y < 60; y++)
    for (int x= 22; x < 100; x++)
      if (dark_at (p, x, 59 - y)) low_right= true;
  CHECK (high);
  CHECK (!low_right);
  remove (u);
}

// the rightmost dark column of a picture, -1 when there is none
static int
right_end (picture p) {
  for (int x= p->get_width () - 1; x >= 0; x--)
    for (int y= 0; y < p->get_height (); y++)
      if (dark_at (p, x, y)) return x;
  return -1;
}

// the runs of a moved text are as wide as QSvgRenderer draws them, also at
// a size which is not a whole number (gnuplot's 9.6 for superscripts)
static void
test_svg_run_widths () {
  if (get_env ("TEXMACS_HOME_PATH") == "")
    SKIP ("TEXMACS_HOME_PATH is not set");
  url u1= url ("$TEXMACS_HOME_PATH") * url ("qt_picture_test_w1.svg");
  url u2= url ("$TEXMACS_HOME_PATH") * url ("qt_picture_test_w2.svg");
  // the runs end where QSvgRenderer's own line ends, whatever the fonts of
  // the system and the version of QtSvg (sizes which are not whole numbers
  // were laid out at 100 pixels by QtSvg 6.4, truncated by 6.9; families
  // which are lists, missing, or written with entities)
  // (each case in files of its own: the pictures are cached by name and
  // by modification time, in seconds)
  const char* fams[]= { "Arial", "Times,serif", "NoSuchFontAtAll",
                        "&quot;Courier&quot;", "DejaVu Sans", "Arial",
                        "Arial", "Arial", "Arial" };
  const char* weights[]= { "normal", "normal", "normal", "normal", "normal",
                           "300", "bold", "bolder", "bolder in bold" };
  // (13.9999996: a size whose written digits decide its whole pixels)
  const char* sizes[]= { "9.6", "10.5", "14.4", "13.9999996" };
  for (int k= 0; k < 9; k++)
    for (int z= 0; z < 4; z++) {
      string n= as_string (4 * k + z);
      u1= url ("$TEXMACS_HOME_PATH") * url ("qt_picture_test_w1_" * n * ".svg");
      u2= url ("$TEXMACS_HOME_PATH") * url ("qt_picture_test_w2_" * n * ".svg");
      string head= "<svg xmlns='http://www.w3.org/2000/svg' width='200' "
                   "height='20' viewBox='0 0 200 20'><g fill='black'>"
                   "<text x='2' y='15' font-family=\"" * string (fams[k]) *
                   "\" font-weight='" * string (weights[k]) *
                   "' font-size='" * string (sizes[z]) * "'>";
      // the last case: a run which ends with a space, in a bold group
      // with a bolder run
      if (k == 8) {
        head= "<svg xmlns='http://www.w3.org/2000/svg' width='200' "
              "height='20' viewBox='0 0 200 20'><g fill='black' "
              "font-weight='bold'><text x='2' y='15' font-family='Arial' "
              "font-size='" * string (sizes[z]) * "'>";
        save_text (u1, head * "Wwww <tspan font-weight='bolder'>ww <tspan "
                       "dx='0.001'>mm</tspan></tspan></text></g></svg>");
        save_text (u2, head * "Wwww <tspan font-weight='bolder'>ww mm"
                       "</tspan></text></g></svg>");
      }
      else {
        save_text (u1, head * "Wwww ww<tspan dx='0.001'>mm mm</tspan>"
                       "</text></g></svg>");
        save_text (u2, head * "Wwww wwmm mm</text></g></svg>");
      }
      picture p1= load_picture (u1, 400, 40, "", 1);
      picture p2= load_picture (u2, 400, 40, "", 1);
      int e1= right_end (p1), e2= right_end (p2);
      CHECK_MSG (e2 > 60 && abs (e1 - e2) <= 1,
                 string (fams[k]) * " " * string (weights[k]) * " at " *
                 string (sizes[z]) * ": ends at " * as_string (e1) *
                 ", not " * as_string (e2));
      remove (u1);
      remove (u2);
    }
}

int
main () {
  // the fonts need an application; no window is opened
  if (qgetenv ("QT_QPA_PLATFORM").isEmpty ())
    qputenv ("QT_QPA_PLATFORM", "offscreen");
  int argc= 1;
  char arg0[]= "qt_picture_test";
  char* argv[]= { arg0, NULL };
  QGuiApplication app (argc, argv);
  RUN (test_file_change);
  RUN (test_svg_marker_colour);
  RUN (test_svg_superscript);
  RUN (test_svg_run_widths);
  return test_report ();
}

#else

static void
test_qt () {
  SKIP ("the pictures are loaded by Qt in the Qt builds only");
}

int
main () {
  RUN (test_qt);
  return test_report ();
}

#endif
