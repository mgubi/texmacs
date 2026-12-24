
/******************************************************************************
* MODULE     : svg_rewrite.hpp
* DESCRIPTION: rewriting SVG for the renderers which miss some of its features
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef SVG_REWRITE_H
#define SVG_REWRITE_H
#include "string.hpp"

// What svg_rewrite does (or-ed together)
//
// SVG_CURRENT_COLOR: an element painted in currentColor and drawn by <use>s
//   is cloned once per colour it is drawn in, the <use>s referring to their
//   clone, and currentColor is replaced by the colour it stands for (the
//   inherited "color"). Not done for a file with a <style> element. A renderer which resolves
//   currentColor where the element is defined (QSvgRenderer) or not at all
//   (MuPDF) paints the point markers of gnuplot in black otherwise.
// SVG_TEXT_RUNS: a <text> whose <tspan>s are moved (x, y, dx, dy) becomes
//   one <text> per run, each at its own place, the widths of the runs being
//   given by the measure function. QSvgRenderer ignores the positions of
//   <tspan> (the superscripts of gnuplot's enhanced text are on the line).
//   Not done for a file with a <style> element (CSS), whose selectors the
//   split text may no longer match. The lengths of the text (font-size, x,
//   y, dx, dy) are read as QtSvg 6.2.1 and later reads them (1pt as 1.25
//   user units, 1in as 90; see svg_units in svg_rewrite.cpp).
// SVG_UNITS_AS_NUMBERS: with SVG_TEXT_RUNS, the units of the lengths of the
//   text are ignored (1pt as 1 user unit), as QtSvg before 6.2.1 reads them.
// SVG_DASHES: the strokes with a stroke-dasharray drawn as their dashes
//   (shapes of lines and curves, not arcs), for MuPDF, which ignores it.
// SVG_PATTERNS: a shape filled with a <pattern> of lines in user space
//   (the hatching of gnuplot) filled with those lines, clipped to it, for
//   MuPDF, which paints such a fill black.
// The lengths of the shapes, dashes and patterns are read as MuPDF reads
// them (1pt as 1 user unit, 1in as 72).

#define SVG_CURRENT_COLOR 1
#define SVG_TEXT_RUNS     2
#define SVG_DASHES        8
#define SVG_PATTERNS      16
#define SVG_UNITS_AS_NUMBERS 32

// the advance width, in user units, of the text (UTF-8) in a font: its
// family, size, font-weight and font-style as written
typedef double (*svg_text_measure) (string family, double size,
                                    string weight, string style,
                                    string text);

// s rewritten; s itself when it needs nothing, cannot be parsed, is bigger
// than 16 MB, or would cost more than its size warrants (work, output and
// time, about a second, are metered). The
// relative references of its images are made absolute with respect to the
// folder base, when it is given (the result is read from memory).
// The size of text without a font-size (SVG_TEXT_RUNS) is @size, the
// renderer's own: QtSvg takes the font of the painter, the font of the
// application.
string svg_rewrite (string s, int what, svg_text_measure measure= NULL,
                    string base= "", double size= 16.0);

#endif // SVG_REWRITE_H
