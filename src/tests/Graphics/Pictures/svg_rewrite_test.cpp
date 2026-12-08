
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

// half the size per byte: "ab" at 16 is 16 wide
static double
fake_width (string family, double size, bool bold, bool italic, string t) {
  (void) family; (void) bold; (void) italic;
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
  // pt 7: a <use> of a <use> of a circle, all in the colour of the place
  CHECK_HAS (r, "<g transform=\"translate(20,20) scale(8.00)\" "
                "color=\"rgb(148,   0, 211)\"><g fill=\"rgb(148,   0, 211)\" "
                "stroke=\"none\"><circle stroke-width=\"0.222\" "
                "stroke=\"rgb(148,   0, 211)\"");
  // x and y of the <use> as a translation, the copy without its id
  CHECK_HAS (r, "<g color=\"#00ff00\" transform=\"translate(5,6)\"><rect "
                "stroke-width=\"0.222\" stroke=\"#00ff00\" fill=\"#00ff00\" "
                "x=\"-1\"");
  CHECK_HAS (r, "<g color=\"black\" stroke=\"black\">");
  // the definitions stay, with their ids, and the rest of the file
  CHECK_HAS (r, "id=\"gpPt5\"");
  CHECK_HAS (r, "id=\"gpPt4\"");
  CHECK_HAS (r, "<?xml version=\"1.0\"?>\n<!-- a comment -->\n");
  CHECK_HAS (r, "xmlns:xlink=\"http://www.w3.org/1999/xlink\"");
  CHECK_HAS_NOT (r, "xlink:href=\"#gpPt6\"");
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
  CHECK_HAS (r, "<g><text x=\"10\" y=\"50\" text-anchor=\"start\">ab</text>"
                "<text font-size=\"8\" x=\"26\" y=\"44\" "
                "text-anchor=\"start\">cd</text>"
                "<text x=\"34\" y=\"50\" text-anchor=\"start\">e</text>"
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
                "y=\"0\" text-anchor=\"start\">a &amp; b</text>"
                "<text x=\"-5\" y=\"-4\" text-anchor=\"start\">2</text></g>");
  CHECK_HAS (r, "<text font-size=\"10\" fill=\"red\" x=\"39\" "
                "y=\"0\" text-anchor=\"start\">ab</text>");
  CHECK_HAS (r, "x=\"51\" y=\"0\" text-anchor=\"start\">cd</text>");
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
  CHECK_HAS (r, "<text xml:space=\"preserve\" font-size=\"10px\" "
                "font-family='\"A B\", C' fill=\"blue\" x=\"40\" "
                "y=\"22\" text-anchor=\"start\">a  b</text>");
  // collapsed spaces, and none at the ends
  string d= svg ("<text font-size=\"10\"> a \t <tspan dy=\"1\"> b </tspan>"
                 " </text>");
  string rd= runs (d);
  CHECK_HAS (rd, "x=\"0\" y=\"0\" text-anchor=\"start\">a </text>");
  CHECK_HAS (rd, "x=\"10\" y=\"1\" text-anchor=\"start\">b</text>");
}

// a new absolute x begins a chunk, anchored apart
static void
test_text_chunks () {
  string s= svg ("<text font-size=\"10\" text-anchor=\"end\" y=\"5\">"
                 "<tspan x=\"100\">ab</tspan><tspan x=\"100\" dy=\"12\">"
                 "abcd</tspan></text>");
  string r= runs (s);
  CHECK_HAS (r, "<text font-size=\"10\" x=\"90\" y=\"5\" "
                "text-anchor=\"start\">ab</text>");
  CHECK_HAS (r, "<text font-size=\"10\" x=\"80\" y=\"17\" "
                "text-anchor=\"start\">abcd</text>");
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

static void
test_text_units () {
  string s= svg ("<text x=\"1px\" y=\"2\" dy=\"-6.00px, 1e1px\">a</text>"
                 "<rect width=\"10px\"/><text dx=\"1em\">b</text>");
  string r= svg_rewrite (s, SVG_TEXT_UNITS);
  CHECK_HAS (r, "<text x=\"1\" y=\"2\" dy=\"-6.00, 1e1\">a</text>");
  CHECK_HAS (r, "<rect width=\"10px\"/>");
  CHECK_HAS (r, "<text dx=\"1em\">b</text>");
}

static string
mupdf (string s) {
  return svg_rewrite (s, SVG_CURRENT_COLOR | SVG_DASHES | SVG_PATTERNS);
}

// stroke-dasharray as the dashes themselves (for MuPDF)
static void
test_dashes () {
  string s= svg ("<g fill=\"none\"><path stroke='red' "
                 "stroke-dasharray='2,3' d='M0,0 L10,0'/>"
                 "<path stroke='red' stroke-dasharray='3' d='M0,0 h10'/>"
                 "<line x1='0' y1='0' x2='0' y2='10' style='stroke:blue; "
                 "stroke-dasharray: 2px 3px' stroke-dashoffset='1'/></g>");
  string r= mupdf (s);
  CHECK_HAS (r, "<path stroke=\"red\" stroke-dasharray=\"none\" "
                "d=\"M0,0 L2,0 M5,0 L7,0\" fill=\"none\"/>");
  CHECK_HAS (r, "d=\"M0,0 L3,0 M6,0 L9,0\"");
  // the offset moves the dashes back; the style loses its dashes
  CHECK_HAS (r, "<path style=\"stroke:blue\" d=\"M0,0 L0,1 M0,4 L0,6 "
                "M0,9 L0,10\" fill=\"none\" stroke-dasharray=\"none\"/>");
  // corners inside a dash, a closed polygon with its last side
  string c= svg ("<polygon fill='none' stroke='red' stroke-dasharray='5,5' "
                 "points='0,0 4,0 4,4'/>");
  CHECK_HAS (mupdf (c), "d=\"M0,0 L4,0 L4,1 M2.5858,2.5858 L0,0\"");
  // filled (black, the initial fill): the fill stays, without its stroke
  string f= svg ("<rect x='0' y='0' width='4' height='2' stroke='red' "
                 "stroke-dasharray='1,1'/>");
  string rf= mupdf (f);
  CHECK_HAS (rf, "<g><rect x=\"0\" y=\"0\" width=\"4\" height=\"2\" "
                 "stroke=\"none\" stroke-dasharray=\"1,1\"/><path stroke=\"red\"");
  // curves are flattened, arcs are left alone, and so are no dashes
  string q= svg ("<path fill='none' stroke='red' stroke-dasharray='1' "
                 "d='M0,0 Q5,5 10,0'/>");
  CHECK (mupdf (q) != q);
  string arc= svg ("<path fill='none' stroke='red' stroke-dasharray='1' "
                   "d='M0,0 A5,5 0 0 1 10,0'/>");
  CHECK_EQ (mupdf (arc), arc);
  string none= svg ("<path fill='none' stroke='red' stroke-dasharray='none' "
                    "d='M0,0 L10,0'/><path stroke-dasharray='0,0' "
                    "d='M0,0 L10,0'/><path stroke-dasharray='1,-1' "
                    "d='M0,0 L10,0'/>");
  CHECK_EQ (mupdf (none), none);
  // not where it is not drawn as such
  string clip= svg ("<clipPath id='c'><path stroke-dasharray='1' "
                    "d='M0,0 L10,0'/></clipPath>");
  CHECK_EQ (mupdf (clip), clip);
  CHECK_EQ (svg_rewrite (s, SVG_CURRENT_COLOR), s);
}

// a dash pattern which would give too many dashes is left alone
static void
test_dashes_budget () {
  string s= svg ("<path fill='none' stroke='red' stroke-dasharray='0.001' "
                 "d='M0,0 L100000,0'/>");
  CHECK_EQ (mupdf (s), s);
}

static string gnuplot_pattern=
  "<defs><pattern id='gpPat1' patternUnits='userSpaceOnUse' x='0' y='0' "
  "width='8' height='8'>\n<path style='fill:none; stroke:rgb(230,159,0); "
  "stroke-width:1.5' d='M0,0 L8,8'/>\n</pattern></defs>\n";

// the hatching of gnuplot (for MuPDF)
static void
test_patterns () {
  string s= svg (gnuplot_pattern *
                 "<g stroke='none'><polygon fill = 'url(#gpPat1)' "
                 "transform='translate(1,2)' points = '0,0 16,0 16,16 0,16 '/>"
                 "</g>");
  string r= mupdf (s);
  CHECK_HAS (r, "<g transform=\"translate(1,2)\"><path d=\"M0,0 L8,8 "
                "M0,8 L8,16 M8,0 L16,8 M8,8 L16,16\" fill=\"none\" stroke=\"rgb(230,159,0)\" "
                "stroke-width=\"1.5\" stroke-dasharray=\"none\"/>"
                "<polygon fill=\"none\" points=\"0,0 16,0 16,16 0,16 \"/></g>");
  // clipped to a concave shape: an L, the diagonals cut by the notch
  string l= svg (gnuplot_pattern *
                 "<path fill='url(#gpPat1)' fill-opacity='0.5' "
                 "d='M0,0 H16 V8 H8 V16 H0 Z'/>");
  string rl= mupdf (l);
  CHECK_HAS (rl, "d=\"M0,0 L8,8 M0,8 L8,16 M8,0 L16,8\" fill=\"none\"");
  CHECK_HAS (rl, "stroke-opacity=\"0.5\"");
  // a background in the tile
  string bg= svg ("<pattern id='p' patternUnits='userSpaceOnUse' width='4' "
                  "height='4'><rect width='4' height='4' fill='white'/>"
                  "<path stroke='black' fill='none' d='M0,2 H4'/></pattern>"
                  "<rect width='4' height='8' style='fill:url(#p)'/>");
  string rb= mupdf (bg);
  CHECK_HAS (rb, "<path d=\"M0,0 L4,0 L4,8 L0,8 Z\" fill=\"white\" "
                 "stroke=\"none\"/><path d=\"M0,2 L4,2 M0,6 L4,6\"");
  CHECK_HAS (rb, "<rect width=\"4\" height=\"8\" style=\"\" fill=\"none\"/>");
  // left alone: the units of the bounding box, a transform, other content
  string obb= replace (s, "patternUnits='userSpaceOnUse' ", "");
  CHECK_EQ (mupdf (obb), obb);
  string tr= replace (s, "<pattern id='gpPat1'",
                      "<pattern patternTransform='rotate(45)' id='gpPat1'");
  CHECK_EQ (mupdf (tr), tr);
  string circ= replace (s, "<path style", "<circle r='1'/><path style");
  CHECK_EQ (mupdf (circ), circ);
  string huge= replace (s, "16,16 0,16", "16000,16000 0,16000");
  CHECK_EQ (mupdf (huge), huge);
  string grad= svg ("<linearGradient id='g'/><rect width='1' height='1' "
                    "fill='url(#g)'/><pattern id='q'/>");
  CHECK_EQ (mupdf (grad), grad);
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
  RUN (test_text_chunks);
  RUN (test_text_untouched);
  RUN (test_text_units);
  RUN (test_dashes);
  RUN (test_dashes_budget);
  RUN (test_patterns);
  return test_report ();
}
