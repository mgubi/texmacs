# usage: python3 tests/fonts/make-test-font.py tests/fonts/TeXmacsDiscoveryTest-Regular.ttf
# (needs fontTools)
# A tiny TrueType font for the test of the discovery of fonts (#1098)
# (tests/fonts also has an empty, a truncated and a zeroed copy, made by
# hand):
# family "TeXmacs Discovery Test", whose letter x is two em wide.
import sys
from fontTools.fontBuilder import FontBuilder
from fontTools.pens.ttGlyphPen import TTGlyphPen
def box(w, h):
    p = TTGlyphPen(None)
    p.moveTo((50, 0)); p.lineTo((50, h)); p.lineTo((w - 50, h)); p.lineTo((w - 50, 0)); p.closePath()
    return p.glyph()
fb = FontBuilder(1000, isTTF=True)
# the printable ASCII characters, as boxes, so that the font is analyzed as
# a font of text; the x is two em wide
names = ["g%02X" % c for c in range(0x21, 0x7F)]
order = [".notdef", "space"] + names
fb.setupGlyphOrder(order)
cmap = {0x20: "space"}
glyf = {".notdef": box(500, 700), "space": TTGlyphPen(None).glyph()}
hmtx = {".notdef": (500, 50), "space": (250, 0)}
for c, n in zip(range(0x21, 0x7F), names):
    cmap[c] = n
    w = 2000 if c == 0x78 else 600
    h = 700 if (chr(c).isupper() or chr(c).isdigit() or chr(c) in "bdfhklt") else 450
    glyf[n] = box(w, h)
    hmtx[n] = (w, 50)
fb.setupCharacterMap(cmap)
fb.setupGlyf(glyf)
fb.setupHorizontalMetrics(hmtx)
fb.setupHorizontalHeader(ascent=800, descent=-200)
fb.setupNameTable({"familyName": "TeXmacs Discovery Test", "styleName": "Regular",
                   "uniqueFontIdentifier": "TeXmacsDiscoveryTest-Regular",
                   "fullName": "TeXmacs Discovery Test Regular",
                   "psName": "TeXmacsDiscoveryTest-Regular", "version": "Version 1.000",
                   "copyright": "Public domain, made for the tests of GNU TeXmacs"})
fb.setupOS2(sTypoAscender=800, sTypoDescender=-200, usWinAscent=800, usWinDescent=200)
fb.setupPost()
fb.save(sys.argv[1])
