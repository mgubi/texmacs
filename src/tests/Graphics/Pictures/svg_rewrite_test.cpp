
/******************************************************************************
* MODULE     : svg_rewrite_test.cpp
* DESCRIPTION: tests of the rewriting of SVG for the renderers (#878)
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_test.hpp"
#include "svg_rewrite.hpp"
#include "analyze.hpp"
#include <time.h>

// half the size per byte: "ab" at 16 is 16 wide
static double
fake_width (string family, double size, string weight, string style,
            string t) {
  (void) family; (void) weight; (void) style;
  return 0.5 * size * N(t);
}

static bool
has (string s, string what) {
  return search_forwards (what, 0, s) >= 0;
}

#define CHECK_HAS(s, what) \
  CHECK_MSG (has (s, what), "no " * string (what) * " in " * s)
#define CHECK_HAS_NOT(s, what) \
  CHECK_MSG (!has (s, what), string (what) * " in " * s)

static string
cc (string s) {
  return svg_rewrite (s, SVG_CURRENT_COLOR);
}

static string
runs (string s) {
  return svg_rewrite (s, SVG_TEXT_RUNS, fake_width);
}

static string gnuplot_defs=
  "<defs>\n"
  "\t<circle id='gpPt5' stroke-width='0.222' stroke='currentColor' "
  "cx='0' cy='0' r='1'/>\n"
  "\t<use xlink:href='#gpPt5' id='gpPt6' fill='currentColor' "
  "stroke='none'/>\n"
  "\t<rect id='gpPt4' stroke-width='0.222' stroke='currentColor' "
  "fill='currentColor' x='-1' y='-1' width='2' height='2'/>\n"
  "</defs>\n";

static string
svg (string body) {
  return "<?xml version=\"1.0\"?>\n<!-- a comment -->\n"
         "<svg xmlns=\"http://www.w3.org/2000/svg\" "
         "xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"200\" "
         "height=\"100\">\n" * body * "</svg>\n";
}

// the point markers of gnuplot take the colour of their <use>
static void
test_marker_colour () {
  string s= svg (gnuplot_defs *
    "<g color=\"black\" stroke=\"currentColor\">\n"
    "<use xlink:href='#gpPt6' transform='translate(20,20) scale(8.00)' "
    "color='rgb(148,   0, 211)'/>\n"
    "<use xlink:href='#gpPt4' x='5' y='6px' color='#00ff00'/>\n"
    "</g>\n");
  string r= cc (s);
  CHECK (r != s);
  // pt 7: a <use> of a <use> of a circle: both cloned in the colour of
  // the place, at the start of the file, and the <use> refers to its clone
  CHECK_HAS (r, "height=\"100\"><defs><circle stroke-width=\"0.222\" "
                "stroke=\"rgb(148,   0, 211)\" cx=\"0\" cy=\"0\" r=\"1\" "
                "id=\"tm-cc-1\"/><use xlink:href=\"#tm-cc-1\" "
                "fill=\"rgb(148,   0, 211)\" stroke=\"none\" id=\"tm-cc-0\"/>"
                "<rect stroke-width=\"0.222\" stroke=\"#00ff00\" "
                "fill=\"#00ff00\" x=\"-1\" y=\"-1\" width=\"2\" "
                "height=\"2\" id=\"tm-cc-2\"/></defs>");
  CHECK_HAS (r, "<use xlink:href=\"#tm-cc-0\" transform=\"translate(20,20) "
                "scale(8.00)\" color=\"rgb(148,   0, 211)\"/>");
  CHECK_HAS (r, "<use xlink:href=\"#tm-cc-2\" x=\"5\" y=\"6px\" "
                "color=\"#00ff00\"/>");
  CHECK_HAS (r, "<g color=\"black\" stroke=\"black\">");
  // the definitions stay, with their ids, and the rest of the file
  CHECK_HAS (r, "id=\"gpPt5\"");
  CHECK_HAS (r, "id=\"gpPt4\"");
  CHECK_HAS (r, "<?xml version=\"1.0\"?>\n<!-- a comment -->\n");
  CHECK_HAS (r, "xmlns:xlink=\"http://www.w3.org/1999/xlink\"");
  CHECK_HAS_NOT (r, "xlink:href=\"#gpPt6\" transform");
  // one clone per element and colour
  string twice= svg (gnuplot_defs * "<use xlink:href='#gpPt4' color='red'/>"
                     "<use xlink:href='#gpPt4' color='red'/>"
                     "<use xlink:href='#gpPt4' color='blue'/>");
  string rt= cc (twice);
  CHECK_HAS (rt, "<use xlink:href=\"#tm-cc-0\" color=\"red\"/>"
                 "<use xlink:href=\"#tm-cc-0\" color=\"red\"/>"
                 "<use xlink:href=\"#tm-cc-1\" color=\"blue\"/>");
  CHECK_HAS_NOT (rt, "tm-cc-2");
  // a clone does not take an id of the file
  string taken= replace (twice, "<defs>", "<defs><g id='tm-cc-0'/>");
  CHECK_HAS (cc (taken), "<use xlink:href=\"#tm-cc-1\" color=\"red\"/>");
}

static void
test_current_color_inherited () {
  string s= svg ("<g style='color: red'><path style='fill:currentColor;"
                 "stroke:none' d='M0,0'/><g color='inherit'>"
                 "<path stroke='currentcolor' d='M0,0'/></g></g>"
                 "<path stroke='currentColor' d='M1,1'/>");
  string r= cc (s);
  CHECK_HAS (r, "style=\"fill:red;stroke:none\"");
  CHECK_HAS (r, "<path stroke=\"red\" d=\"M0,0\"/>");
  // no colour known: left alone
  CHECK_HAS (r, "<path stroke=\"currentColor\" d=\"M1,1\"/>");
}

// what needs nothing is not touched, nor what cannot be parsed
static void
test_untouched () {
  string s= svg ("<rect id='r' fill='blue' width='1' height='1'/>"
                 "<use xlink:href='#r' color='red' x='3'/>");
  CHECK_EQ (cc (s), s);
  CHECK_EQ (runs (s), s);
  string sym= svg ("<symbol id='s'><path stroke='currentColor' d='M0,0'/>"
                   "</symbol><use href='#s' color='red'/>");
  CHECK_EQ (cc (sym), sym);
  string bad= "<svg><g color='red'><path stroke='currentColor'/></svg>";
  CHECK_EQ (cc (bad), bad);
  string bad2= "<svg><path stroke='currentColor' d='M0,0 /></svg>";
  CHECK_EQ (cc (bad2), bad2);
  string unknown= svg ("<use xlink:href='#nothing' color='red'/>"
                       "<path stroke='currentColor'/>");
  CHECK_EQ (cc (unknown), unknown);
  CHECK_EQ (svg_rewrite (s, 0), s);
}

// a <use> of its own ancestor ends
static void
test_use_cycle () {
  string s= svg ("<g id='a' color='red'><path stroke='currentColor' d='M0,0'/>"
                 "<use xlink:href='#a'/></g>");
  string r= cc (s);
  CHECK (N(r) > 0);
  CHECK (N(r) < 100000);
  string t= svg ("<g id='b'><use xlink:href='#b' color='red'/>"
                 "<use xlink:href='#b' color='red'/>"
                 "<use xlink:href='#b' color='red'/>"
                 "<path stroke='currentColor' d='M0,0'/></g>");
  // 3^8 copies would be too many: the file is left as it is
  string r2= cc (t);
  CHECK (N(r2) < 2000000);
}

// gnuplot's enhanced text: e^{n}
static void
test_text_runs () {
  string s= svg ("<g font-family=\"Arial\" font-size=\"16.00\">"
                 "<text x=\"10\" y=\"50\"><tspan>ab</tspan>"
                 "<tspan font-size=\"8\" dy=\"-6.00px\">cd</tspan>\n"
                 "<tspan font-size=\"16.0\" dy=\"6.00\"></tspan>e</text></g>");
  string r= runs (s);
  CHECK_HAS (r, "<g><text x=\"10\" y=\"50\" text-anchor=\"start\" "
                "font-size=\"16\" font-weight=\"400\" xml:space=\"preserve\">ab</text>"
                "<text font-size=\"8\" x=\"26\" y=\"44\" "
                "text-anchor=\"start\" font-weight=\"400\" xml:space=\"preserve\">cd</text>"
                "<text x=\"34\" y=\"50\" text-anchor=\"start\" "
                "font-size=\"16\" font-weight=\"400\" xml:space=\"preserve\">e</text>"
                "</g>");
}

static void
test_text_anchor () {
  // end: the whole line ends at x; middle: centered on it
  string s= svg ("<g transform=\"rotate(-90)\" font-size=\"10\" "
                 "text-anchor=\"end\"><text transform=\"translate(100,0)\" "
                 "id=\"t\"><tspan>a &amp; b</tspan><tspan dy=\"-4\">2"
                 "</tspan></text></g>"
                 "<text x=\"50\" y=\"0\" font-size=\"10\" "
                 "style=\"text-anchor: middle; fill: red\">ab"
                 "<tspan dx=\"2\">cd</tspan></text>");
  string r= runs (s);
  // "a & b" is 5 characters (25 wide), "2" one (5)
  CHECK_HAS (r, "<g transform=\"translate(100,0)\" id=\"t\"><text x=\"-30\" "
                "y=\"0\" text-anchor=\"start\" font-size=\"10\" "
                "font-weight=\"400\" xml:space=\"preserve\">a &amp; b</text>"
                "<text x=\"-5\" y=\"-4\" text-anchor=\"start\" "
                "font-size=\"10\" font-weight=\"400\" xml:space=\"preserve\">2</text></g>");
  CHECK_HAS (r, "<text font-size=\"10\" fill=\"red\" x=\"39\" "
                "y=\"0\" text-anchor=\"start\" font-weight=\"400\" xml:space=\"preserve\">ab</text>");
  CHECK_HAS (r, "x=\"51\" y=\"0\" text-anchor=\"start\" font-weight=\"400\" xml:space=\"preserve\">cd</text>");
}

// the styles of the <text> and of its <tspan>s are merged, a style winning
// over the attributes of its element (Inkscape writes its text so)
static void
test_text_styles () {
  string s= svg ("<text xml:space=\"preserve\" style='font-size:16px;"
                 "font-family:\"A B\", C;text-anchor:middle' x=\"50\" "
                 "y=\"20\"><tspan x=\"50\" y=\"22\" font-size=\"8\" "
                 "style=\"fill:blue;font-size:10px\">a  b</tspan></text>");
  string r= runs (s);
  CHECK_HAS (r, "<text xml:space=\"preserve\" font-size=\"10\" "
                "font-family='\"A B\", C' fill=\"blue\" x=\"40\" "
                "y=\"22\" text-anchor=\"start\" font-weight=\"400\">a  b</text>");
  // collapsed spaces, and none at the ends
  string d= svg ("<text font-size=\"10\"> a \t <tspan dy=\"1\"> b </tspan>"
                 " </text>");
  string rd= runs (d);
  CHECK_HAS (rd, "x=\"0\" y=\"0\" text-anchor=\"start\" font-weight=\"400\" xml:space=\"preserve\">a </text>");
  CHECK_HAS (rd, "x=\"10\" y=\"1\" text-anchor=\"start\" font-weight=\"400\" xml:space=\"preserve\">b</text>");
}

// a new absolute x begins a chunk, anchored apart
static void
test_text_chunks () {
  string s= svg ("<text font-size=\"10\" text-anchor=\"end\" y=\"5\">"
                 "<tspan x=\"100\">ab</tspan><tspan x=\"100\" dy=\"12\">"
                 "abcd</tspan></text>");
  string r= runs (s);
  CHECK_HAS (r, "<text font-size=\"10\" x=\"90\" y=\"5\" "
                "text-anchor=\"start\" font-weight=\"400\" xml:space=\"preserve\">ab</text>");
  CHECK_HAS (r, "<text font-size=\"10\" x=\"80\" y=\"17\" "
                "text-anchor=\"start\" font-weight=\"400\" xml:space=\"preserve\">abcd</text>");
}

// what cannot be laid out is left to the renderer
static void
test_text_untouched () {
  string lists= svg ("<text x=\"1 2 3\">ab<tspan dy=\"2\">c</tspan></text>");
  CHECK_EQ (runs (lists), lists);
  string rot= svg ("<text>ab<tspan dy=\"2\" rotate=\"30\">c</tspan></text>");
  CHECK_EQ (runs (rot), rot);
  string pct= svg ("<text>ab<tspan dy=\"10%\">c</tspan></text>");
  CHECK_EQ (runs (pct), pct);
  string link= svg ("<text>ab<tspan dy=\"2\">c</tspan><a>d</a></text>");
  CHECK_EQ (runs (link), link);
  string plain= svg ("<text x=\"1\">ab<tspan font-weight=\"bold\">c</tspan>"
                     "</text>");
  CHECK_EQ (runs (plain), plain);
  string defs= svg ("<defs><text id=\"t\">a<tspan dy=\"2\">b</tspan></text>"
                    "</defs>");
  CHECK_EQ (runs (defs), defs);
  CHECK_EQ (svg_rewrite (lists, SVG_TEXT_RUNS, NULL), lists);
  // a <tspan> where the <text> is (Inkscape) needs nothing
  string ink= svg ("<text x=\"5\" y=\"6px\" style=\"text-anchor:middle\">"
                   "<tspan x=\"5.0\" y=\"6\" dy=\"0\">ab</tspan></text>");
  CHECK_EQ (runs (ink), ink);
  // but a second line is a move
  string two= replace (ink, "</text>", "<tspan x=\"5\" y=\"16\">c</tspan></text>");
  CHECK (runs (two) != two);
}

// what the audit of #1069 found
static void
test_robustness () {
  // a style with an entity: split at its declarations, not at the entity
  string q= svg ("<text style=\"font-family:'Helvetica', &quot;Arial&quot;; "
                 "font-size:20px\">a<tspan dy=\"-5\">b</tspan></text>");
  string rq= runs (q);
  CHECK_HAS (rq, "font-family=\"'Helvetica', &quot;Arial&quot;\" "
                 "font-size=\"20\" x=\"0\"");
  // currentColor only where it is a colour
  string c= svg ("<g color='red'><rect class='currentColorIcon' "
                 "id='currentColor1' fill='currentColor'/></g>");
  CHECK_HAS (cc (c), "<rect class=\"currentColorIcon\" id=\"currentColor1\" "
                     "fill=\"red\"/>");
  // CSS: the text is left alone
  string css= svg ("<style>text.big{fill:green}</style><text class=\"big\">"
                   "a<tspan dy=\"-5\">b</tspan></text>");
  CHECK_EQ (runs (css), css);
  // a font which is not read: left alone; a size in percent is relative to
  // the inherited one (QtSvg reads pixels, but would draw an Inkscape
  // superscript, 65%, at 65 pixels: audit 3 of #1093)
  string sh= svg ("<text style=\"font: 12px Arial\">a<tspan dy=\"-5\">b"
                  "</tspan></text>");
  CHECK_EQ (runs (sh), sh);
  string pc= svg ("<text font-size=\"20\">ab<tspan font-size=\"50%\" "
                  "dy=\"-5\">cd</tspan>e</text>");
  string rpc= runs (pc);
  CHECK_HAS (rpc, "<text font-size=\"10\" x=\"20\" y=\"-5\"");
  CHECK_HAS (rpc, "<text font-size=\"20\" x=\"30\" y=\"-5\"");
  // the anchor of a chunk is the one where it begins (Inkscape writes it
  // on the <tspan>s)
  string ia= svg ("<text font-size=\"10\" x=\"50\" y=\"10\"><tspan x=\"50\" "
                  "y=\"10\" style=\"text-anchor:middle\">ab</tspan><tspan "
                  "x=\"50\" y=\"20\" style=\"text-anchor:middle\">abcd</tspan>"
                  "</text>");
  string ria= runs (ia);
  CHECK_HAS (ria, "x=\"45\" y=\"10\"");
  CHECK_HAS (ria, "x=\"40\" y=\"20\"");
}

// a file of nested <use>s is looked at in linear time
static void
test_use_bomb () {
  string s= "<svg xmlns=\"http://www.w3.org/2000/svg\" "
            "xmlns:xlink=\"http://www.w3.org/1999/xlink\"><defs>"
            "<circle id=\"l0\" r=\"1\"/>";
  for (int k= 1; k <= 12; k++) {
    s << "<g id=\"l" << as_string (k) << "\">";
    for (int i= 0; i < 10; i++)
      s << "<use xlink:href=\"#l" << as_string (k - 1) << "\"/>";
    s << "</g>";
  }
  s << "</defs><circle r=\"3\" fill=\"currentColor\"/>";
  for (int i= 0; i < 20; i++)
    s << "<use xlink:href=\"#l12\" x=\"" << as_string (i) << "\"/>";
  s << "</svg>";
  time_t t0= time (NULL);
  string r= cc (s);
  CHECK (time (NULL) - t0 < 5);
  CHECK_EQ (r, s);
}

// a colour per point (lc palette): one clone each, all of them
static void
test_use_many_colours () {
  string s= svg (gnuplot_defs);
  int n= 20000;
  for (int i= 0; i < n; i++)
    s << "<use xlink:href='#gpPt4' color='#" << as_hexadecimal (i, 6)
      << "'/>";
  string r= cc (s);
  CHECK_HAS (r, "<use xlink:href=\"#tm-cc-0\" color=\"#000000\"/>");
  CHECK_HAS (r, "<use xlink:href=\"#tm-cc-" * as_string (n - 1) *
                "\" color=\"#" * as_hexadecimal (n - 1, 6) * "\"/>");
  CHECK_HAS_NOT (r, "<use xlink:href=\"#gpPt4\"");
}

// the images of a rewritten file are found where the file is
static void
test_image_base () {
  string s= svg ("<g color='red'><path stroke='currentColor' d='M0,0'/></g>"
                 "<image xlink:href='pic.png'/><image href='sub/b&amp;c.png'/>"
                 "<image href='data:image/png;base64,AA'/>"
                 "<image href='/abs.png'/><image href='http://x/y.png'/>"
                 "<image href='C:/w.png'/>");
  string r= svg_rewrite (s, SVG_CURRENT_COLOR, NULL, "/my dir/a&b");
  CHECK_HAS (r, "<image xlink:href=\"/my dir/a&amp;b/pic.png\"/>");
  CHECK_HAS (r, "<image href=\"/my dir/a&amp;b/sub/b&amp;c.png\"/>");
  CHECK_HAS (r, "<image href=\"data:image/png;base64,AA\"/>");
  CHECK_HAS (r, "<image href=\"/abs.png\"/>");
  CHECK_HAS (r, "<image href=\"http://x/y.png\"/>");
  CHECK_HAS (r, "<image href=\"C:/w.png\"/>");
  // a file which needs nothing is not touched
  string n= svg ("<image href='pic.png'/>");
  CHECK_EQ (svg_rewrite (n, SVG_CURRENT_COLOR, NULL, "/d"), n);
}

// too deep a file is left to the renderer (the passes recurse)
static void
test_deep () {
  string s= "<svg xmlns=\"http://www.w3.org/2000/svg\">";
  for (int i= 0; i < 40000; i++) s << "<g color=\"red\">";
  s << "<path fill=\"currentColor\" d=\"M0,0\"/>";
  for (int i= 0; i < 40000; i++) s << "</g>";
  s << "</svg>";
  time_t t0= time (NULL);
  CHECK_EQ (cc (s), s);
  CHECK (time (NULL) - t0 < 10);
  string ok= "<svg xmlns=\"http://www.w3.org/2000/svg\">";
  for (int i= 0; i < 900; i++) ok << "<g color=\"red\">";
  ok << "<path fill=\"currentColor\" d=\"M0,0\"/>";
  for (int i= 0; i < 900; i++) ok << "</g>";
  ok << "</svg>";
  CHECK_HAS (cc (ok), "<path fill=\"red\" d=\"M0,0\"/>");
}

// xml:space is inherited (Illustrator writes it on the root)
static void
test_text_space_inherited () {
  string s= "<svg xmlns=\"http://www.w3.org/2000/svg\" xml:space=\"preserve\">"
            "<g><text font-size=\"10\">a   b<tspan dy=\"1\">c</tspan></text>"
            "</g></svg>";
  CHECK_HAS (runs (s), ">a   b</text>");
}

// chains of <use>s and files which cost more than their size warrants:
// left as they are, quickly, without running out of stack (third audit)
static void
test_costly () {
  string s= "<svg xmlns=\"http://www.w3.org/2000/svg\" "
            "xmlns:xlink=\"http://www.w3.org/1999/xlink\"><defs>";
  int n= 100000;
  for (int i= 0; i < n; i++)
    s << "<use id=\"u" << as_string (i) << "\" href=\"#u"
      << as_string (i + 1) << "\"/>";
  s << "<rect id=\"u" << as_string (n) << "\" fill=\"currentColor\"/>"
    << "</defs><use href=\"#u0\" color=\"red\"/></svg>";
  time_t t0= time (NULL);
  string r= cc (s);
  CHECK (time (NULL) - t0 < 10);
  CHECK (N(r) >= N(s));
  // the same through nested groups
  string g= "<svg xmlns=\"http://www.w3.org/2000/svg\"><defs>";
  for (int i= 0; i < 1200; i++) {
    g << "<g id=\"a" << as_string (i) << "\">";
    for (int k= 0; k < 100; k++) g << "<g>";
    g << "<use href=\"#a" << as_string (i + 1) << "\"/>";
    for (int k= 0; k < 100; k++) g << "</g>";
    g << "</g>";
  }
  g << "<rect id=\"a1200\" fill=\"currentColor\"/></defs>"
    << "<use href=\"#a0\" color=\"red\"/></svg>";
  t0= time (NULL);
  string rg= cc (g);
  CHECK (time (NULL) - t0 < 10);
  CHECK (N(rg) >= N(g));
  // a big element used many times in colour, with no currentColor itself:
  // each <use> does not look at it again
  string q= "<svg xmlns=\"http://www.w3.org/2000/svg\"><defs><g id=\"big\">";
  for (int i= 0; i < 20000; i++) q << "<rect width=\"1\" height=\"1\"/>";
  q << "</g>";
  for (int i= 0; i < 20000; i++) q << "<use href=\"#big\" color=\"red\"/>";
  q << "</defs><path fill=\"currentColor\"/></svg>";
  t0= time (NULL);
  string rq= cc (q);
  CHECK (time (NULL) - t0 < 10);
  CHECK_EQ (rq, q);
  // href wins over xlink:href (SVG 2)
  string h= svg (gnuplot_defs * "<use href='#gpPt4' xlink:href='#gpPt5' "
                 "color='red'/>");
  CHECK_HAS (cc (h), "<use href=\"#tm-cc-0\" xlink:href=\"#tm-cc-0\" "
                     "color=\"red\"/>");
}

// what costs bytes rather than elements (fourth audit): left as it was,
// at once, without gigabytes
static void
test_costly_bytes () {
  string big;
  for (int i= 0; i < 100000; i++) big << 'x';
  string s= "<svg xmlns=\"http://www.w3.org/2000/svg\" "
            "xmlns:xlink=\"http://www.w3.org/1999/xlink\"><defs><g id=\"m\">"
            "<!--" * big * "--><circle r=\"2\" fill=\"currentColor\"/></g>"
            "</defs>";
  for (int i= 0; i < 20000; i++)
    s << "<use xlink:href=\"#m\" color=\"#" << as_hexadecimal (i, 6) << "\"/>";
  s << "</svg>";
  time_t t0= time (NULL);
  CHECK_EQ (cc (s), s);
  string t= "<svg xmlns=\"http://www.w3.org/2000/svg\"><text x=\"10\" "
            "y=\"100\" font-size=\"20\" aria-label=\"" * big * "\">";
  for (int i= 0; i < 20000; i++)
    t << "<tspan dy=\"" << (i % 2 == 0? "1": "-1") << "\">x</tspan>";
  t << "</text></svg>";
  CHECK_EQ (runs (t), t);
  CHECK (time (NULL) - t0 < 10);
}

// currentColor set by CSS is not read: the file is left as it is
static void
test_current_color_css () {
  string s= svg ("<style>.r { color: red }</style><g class='r'>"
                 "<rect fill='currentColor' width='1' height='1'/></g>");
  CHECK_EQ (cc (s), s);
}

// a target in a coloured group, used after it in other colours
static void
test_current_color_order () {
  string s= svg ("<g color='red'><defs><rect id='m' fill='currentColor' "
                 "width='1' height='1'/></defs></g>"
                 "<use href='#m' color='blue'/><use href='#m' color='green'/>");
  string r= cc (s);
  CHECK_HAS (r, "<rect fill=\"blue\" width=\"1\" height=\"1\" id=\"tm-cc-0\"/>");
  CHECK_HAS (r, "<rect fill=\"green\" width=\"1\" height=\"1\" id=\"tm-cc-1\"/>");
  CHECK_HAS (r, "<rect id=\"m\" fill=\"red\"");
}

// a huge colour inherited by many elements: the bytes of the replacement
// are metered (sixth audit)
static void
test_costly_colour () {
  string col= "rgb(";
  for (int i= 0; i < 1000000; i++) col << '0';
  col << "1,0,0)";
  string s= "<svg xmlns=\"http://www.w3.org/2000/svg\"><g color=\"" * col *
            "\">";
  for (int i= 0; i < 100000; i++) s << "<path fill=\"currentColor\"/>";
  s << "</g></svg>";
  time_t t0= time (NULL);
  CHECK_EQ (cc (s), s);
  CHECK (time (NULL) - t0 < 10);
}

// a big style looked at again and again: the time limit is kept (audit 8)
static void
test_costly_style () {
  string st;
  for (int i= 0; i < 2000000; i++) st << "a:b;";
  st << "fill:none;stroke:black";
  string s= "<svg xmlns=\"http://www.w3.org/2000/svg\"><defs><g id=\"m\" "
            "style=\"" * st * "\"><path fill=\"currentColor\" d=\"M0,0\"/>"
            "</g></defs>";
  for (int i= 0; i < 3000; i++)
    s << "<use href=\"#m\" color=\"#" << as_hexadecimal (i, 6) << "\"/>";
  s << "</svg>";
  time_t t0= time (NULL);
  CHECK_EQ (cc (s), s);
  CHECK (time (NULL) - t0 < 4);
  // a file bigger than 16 MB is not parsed at all
  string big= svg ("<g color='red'><path fill='currentColor'/></g><!--");
  for (int i= 0; i < 4100000; i++) big << "xxxx";
  big << "-->";
  t0= time (NULL);
  CHECK_EQ (cc (big), big);
  CHECK (time (NULL) - t0 < 2);
  string small= svg ("<g color='red'><path fill='currentColor'/></g>");
  CHECK (cc (small) != small);
}

// the family as the renderer reads it: entities decoded (audit 8)
static double
family_width (string family, double size, string w, string st, string t) {
  (void) w; (void) st;
  return (family == "\"Courier\"" || family == "'Courier'"? 0.5: 0.9) *
         size * N(t);
}

static void
test_text_family_entities () {
  const char* fams[]= { "&quot;Courier&quot;", "&#39;Courier&#39;" };
  for (int k= 0; k < 2; k++) {
    string s= svg ("<text font-size=\"10\" font-family=\"" * string (fams[k]) *
                   "\">ab<tspan dy=\"1\">c</tspan></text>"
                   "<text font-size=\"10\" style=\"font-family:" *
                   string (fams[k]) * "\">ab<tspan dy=\"1\">c</tspan></text>");
    string r= svg_rewrite (s, SVG_TEXT_RUNS, family_width);
    CHECK_HAS (r, "x=\"10\" y=\"1\" text-anchor=\"start\" "
                  "font-weight=\"400\" xml:space=\"preserve\">c</text></g><g>");
    CHECK_HAS_NOT (r, "x=\"18\"");
  }
}

// an element with too many attributes: the file is left as it is, at once
// (audit 9)
static void
test_many_attributes () {
  string g= "<g color=\"red\"";
  for (int i= 0; i < 1001; i++) g << " a" << as_string (i) << "=\"\"";
  string s= svg (g * "><path fill=\"currentColor\"/></g>");
  CHECK_EQ (cc (s), s);
  // a run of more than 64 KB of text is not measured (audit 10)
  string txt;
  for (int i= 0; i < 70000; i++) txt << 'x';
  string lt= svg ("<text>a<tspan dy=\"1\">" * txt * "</tspan></text>");
  CHECK_EQ (runs (lt), lt);
  string ok= "<g color=\"red\"";
  for (int i= 0; i < 999; i++) ok << " a" << as_string (i) << "=\"\"";
  string t= svg (ok * "><path fill=\"currentColor\"/></g>");
  CHECK_HAS (cc (t), "<path fill=\"red\"/>");
}

// relative weights resolved against the inherited one, as QtSvg does
static void
test_text_weights () {
  string s= svg ("<g font-weight=\"bold\"><text font-size=\"10\">a<tspan "
                 "font-weight=\"bolder\">b<tspan dy=\"1\" "
                 "font-weight=\"lighter\">c</tspan></tspan></text></g>");
  string r= runs (s);
  CHECK_HAS (r, "font-weight=\"700\" xml:space=\"preserve\">a</text>");
  CHECK_HAS (r, "<text font-size=\"10\" font-weight=\"800\" x=\"5\"");
  CHECK_HAS (r, "<text font-size=\"10\" font-weight=\"700\" x=\"10\"");
  // on the <text> itself, applied once (audit 4 of #1076)
  string t= svg ("<text font-size=\"10\" font-weight=\"bolder\">a<tspan "
                 "dy=\"1\">b</tspan></text><text font-size=\"10\" "
                 "style=\"font-weight:lighter\">a<tspan dy=\"1\">b"
                 "</tspan></text><g font-size=\"20\"><text "
                 "font-size=\"50%\">a<tspan dy=\"1\">b</tspan></text></g>"
                 "<text font-size=\"10\" font-weight=\"+700\">a<tspan "
                 "dy=\"1\">b</tspan></text><text font-size=\"10\" "
                 "font-weight=\"99999999999\">a<tspan dy=\"1\">b</tspan>"
                 "</text>");
  string rt= runs (t);
  CHECK_HAS (rt, "font-weight=\"500\" x=\"0\" y=\"0\"");
  CHECK_HAS (rt, "font-weight=\"300\" x=\"0\" y=\"0\"");
  CHECK_HAS (rt, "<text font-size=\"10\" x=\"0\" y=\"0\"");
  CHECK_HAS (rt, "font-weight=\"700\" x=\"0\" y=\"0\"");
  CHECK_HAS_NOT (rt, "font-weight=\"600\"");
  CHECK_HAS_NOT (rt, "font-weight=\"200\"");
  CHECK_HAS_NOT (rt, "font-weight=\"0\"");
  CHECK_HAS_NOT (rt, "99999");
  // a value which is not a weight (or a style) is ignored, as QtSvg does
  string u= svg ("<g font-weight=\"bold\" font-style=\"italic\"><text "
                 "font-size=\"10\" font-weight=\"700.0\" "
                 "font-style=\"slanted\">a<tspan dy=\"1\">b</tspan>"
                 "</text></g>");
  CHECK_HAS (runs (u), "<text font-size=\"10\" font-weight=\"700\"");
}

// the units of text as QtSvg reads them (#1081): 1pt as 1.25 (as the
// number before QtSvg 6.2.1), its keywords; em and ex, which it reads as
// 0, leave the text as it is, but for the positions of <tspan>s
static void
test_text_units () {
  string s= svg ("<text font-size=\"8pt\" x=\"8pt\" y=\"1in\">ab<tspan "
                 "dx=\"4pt\" dy=\"-0.5em\">cd</tspan></text>");
  string r= runs (s);
  CHECK_HAS (r, "<text font-size=\"10\" x=\"10\" y=\"90\"");
  CHECK_HAS (r, "<text font-size=\"10\" x=\"25\" y=\"85\"");
  string o= svg_rewrite (s, SVG_TEXT_RUNS | SVG_UNITS_AS_NUMBERS, fake_width);
  CHECK_HAS (o, "<text font-size=\"8\" x=\"8\" y=\"1\"");
  CHECK_HAS (o, "<text font-size=\"8\" x=\"20\" y=\"-3\"");
  string k= svg ("<g font-size=\"x-large\"><text>a<tspan font-size="
                 "\"small\" dy=\"1\">b</tspan><tspan font-size=\"none\" "
                 "dy=\"1\">c</tspan></text></g>");
  string rk= runs (k);
  CHECK_HAS (rk, "<text x=\"0\" y=\"0\" text-anchor=\"start\" "
                 "font-size=\"17.3\"");
  CHECK_HAS (rk, "<text font-size=\"10\" x=\"8.65\" y=\"1\"");
  CHECK_HAS (rk, "<text font-size=\"17.3\" x=\"13.65\" y=\"2\"");
  const char* left[]= {
    "<text font-size=\"2em\">a<tspan dy=\"1\">b</tspan></text>",
    "<g font-size=\"1ex\"><text>a<tspan dy=\"1\">b</tspan></text></g>",
    "<text font-size=\"10\">a<tspan font-size=\"larger\" "
    "dy=\"1\">b</tspan></text>",
    "<text font-size=\"10\" x=\"1em\">a<tspan dy=\"1\">b</tspan></text>",
    "<text font-size=\"10\">a<tspan dy=\"1ex\">b</tspan></text>",
    "<text font-size=\"large \">a<tspan dy=\"1\">b</tspan></text>",
    "<text font-size=\"10pt%\">a<tspan dy=\"1\">b</tspan></text>",
    NULL };
  // dx and dy on the <text> are ignored, as QtSvg does
  string d= svg ("<text font-size=\"10\" x=\"5\" dx=\"30\" dy=\"7\">a"
                 "<tspan dx=\"1\">b</tspan></text>");
  CHECK_HAS (runs (d), "<text font-size=\"10\" x=\"5\" y=\"0\"");
  CHECK_HAS (runs (d), "<text font-size=\"10\" x=\"11\" y=\"0\"");
  // the keywords in a style: the spaces before them are skipped, as QtSvg
  // does, not those after them (audit 2 of #1093); the last declaration
  // wins
  string st= svg ("<text style=\"font-size: large\">a<tspan dy=\"1\">b"
                  "</tspan></text><text style=\"font-size:8px; "
                  "font-size: 20px\">a<tspan dy=\"1\">b</tspan></text>");
  CHECK_HAS (runs (st), "font-size=\"14.4\"");
  CHECK_HAS (runs (st), "font-size=\"20\"");
  CHECK_HAS_NOT (runs (st), "font-size=\"8\"");
  const char* spaced[]= {
    "<text style=\"font-size: large \">a<tspan dy=\"1\">b</tspan></text>",
    "<g font-size=\"20\"><text style=\"font-size:inherit ;\">a<tspan "
    "dy=\"1\">b</tspan></text></g>",
    "<g font-size=\"20\"><text font-size=\" inherit\">a<tspan "
    "dy=\"1\">b</tspan></text></g>",
    NULL };
  for (int i= 0; spaced[i] != NULL; i++) {
    string l= svg (spaced[i]);
    CHECK_EQ (runs (l), l);
  }
  // a size in em above a size which is read: the text is rewritten
  string eg= svg ("<g font-size=\"1.5em\"><text font-size=\"12\">a<tspan "
                  "dy=\"-5\">b</tspan></text></g>");
  CHECK_HAS (runs (eg), "<text font-size=\"12\" x=\"6\" y=\"-5\"");
  // an empty last declaration is dropped
  string ed= svg ("<text font-size=\"12\" style=\"font-size:20px;"
                  "font-size:\">a<tspan dy=\"1\">b</tspan></text>");
  CHECK_HAS (runs (ed), "font-size=\"20\"");
  // followed by a semicolon, QtSvg reads 0: the text is left to it (audit 4)
  const char* eds[]= {
    "<text style=\"font-size:20px;font-size:;\">a<tspan dy=\"1\">b</tspan>"
    "</text>",
    "<text font-size=\"20\" style=\"font-size:;fill:red\">a<tspan "
    "dy=\"1\">b</tspan></text>",
    NULL };
  for (int i= 0; eds[i] != NULL; i++) {
    string l= svg (eds[i]);
    CHECK_EQ (runs (l), l);
  }
  // an Inkscape superscript in a text of two lines
  string ik= svg ("<text xml:space=\"preserve\" style=\"font-size:16px\" "
                  "x=\"10\" y=\"30\"><tspan x=\"10\" y=\"30\">ab<tspan "
                  "style=\"font-size:65%;baseline-shift:super\">2</tspan>"
                  "</tspan><tspan x=\"10\" y=\"60\">c</tspan></text>");
  CHECK_HAS (runs (ik), "font-size=\"10.4\"");
  for (int i= 0; left[i] != NULL; i++) {
    string l= svg (left[i]);
    CHECK_EQ (runs (l), l);
  }
}

int
main () {
  RUN (test_marker_colour);
  RUN (test_current_color_inherited);
  RUN (test_untouched);
  RUN (test_use_cycle);
  RUN (test_text_runs);
  RUN (test_text_anchor);
  RUN (test_text_styles);
  RUN (test_text_weights);
  RUN (test_text_units);
  RUN (test_text_chunks);
  RUN (test_text_untouched);
  RUN (test_robustness);
  RUN (test_use_bomb);
  RUN (test_use_many_colours);
  RUN (test_image_base);
  RUN (test_deep);
  RUN (test_text_space_inherited);
  RUN (test_costly);
  RUN (test_costly_bytes);
  RUN (test_costly_colour);
  RUN (test_costly_style);
  RUN (test_text_family_entities);
  RUN (test_many_attributes);
  RUN (test_current_color_css);
  RUN (test_current_color_order);
  return test_report ();
}
