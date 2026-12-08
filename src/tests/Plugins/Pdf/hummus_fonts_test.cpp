/******************************************************************************
* MODULE     : hummus_fonts_test.cpp
* DESCRIPTION: the font parsers of the vendored PDFHummus (#961)
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_test.hpp"

// PDFHummus is built only with Qt or Cocoa (PDF_RENDERER); the Vue builds
// export through MuPDF and skip these tests
#ifdef PDF_RENDERER
#include <new>
#include <string>
#include <cstring>

#include "Pdf/PDFWriter/CFFFileInput.h"
#include "Pdf/PDFWriter/Type1Input.h"
#include "Pdf/PDFWriter/InputStringStream.h"
#include "Pdf/PDFWriter/InputByteArrayStream.h"
#include "Pdf/PDFWriter/FreeTypeFaceWrapper.h"
#include "Pdf/PDFWriter/WinAnsiEncoding.h"
#include "Pdf/PDFWriter/PDFDocEncoding.h"
#include <cstdlib>

// A custom CFF encoding of no codes (format 1, no ranges: STIX Two,
// Libertinus, EB Garamond) left mEncodingsCount undefined, and
// CFFEmbeddedFontWriter::WriteEncodings read that many codes through
// mEncoding, NULL. The fields are checked on memory which held something
// else before, as the heap does (written through a volatile pointer: an
// ordinary memset before the constructor may be dropped by the compiler,
// GCC's -flifetime-dse).
static void
test_cff_encodings_info () {
  alignas (EncodingsInfo) unsigned char mem[sizeof (EncodingsInfo)];
  volatile unsigned char* v= mem;
  for (size_t i=0; i<sizeof (mem); i++) v[i]= 0xAA;
  EncodingsInfo* e= new (mem) EncodingsInfo ();
  CHECK_EQ ((int) e->mEncodingsCount, 0);
  CHECK (e->mEncoding == NULL);
  CHECK_EQ ((long long) e->mEncodingStart, 0LL);
  CHECK_EQ ((long long) e->mEncodingEnd, 0LL);
  e->~EncodingsInfo ();
}

// A CFF font (made with fontTools) of the glyphs .notdef A B C X whose
// encoding is of format 1, two ranges: 65 and 2 more (A B C), 88 (X). A
// range holds nLeft+1 codes: the reader counted nLeft, 2 codes for 4.
static unsigned char test_cff[]= {
  0x01, 0x00, 0x04, 0x01, 0x00, 0x01, 0x01, 0x01, 0x08, 0x54, 0x65, 0x73,
  0x74, 0x43, 0x46, 0x46, 0x00, 0x01, 0x01, 0x01, 0x13, 0xf8, 0x1b, 0x02,
  0x8b, 0x8b, 0xef, 0xef, 0x05, 0xc0, 0x0f, 0xc7, 0x10, 0x8b, 0xf7, 0x07,
  0x12, 0xcd, 0x11, 0x00, 0x01, 0x01, 0x01, 0x08, 0x54, 0x65, 0x73, 0x74,
  0x43, 0x46, 0x46, 0x00, 0x00, 0x01, 0x00, 0x22, 0x02, 0x00, 0x39, 0x00,
  0x01, 0x02, 0x41, 0x02, 0x58, 0x00, 0x00, 0x05, 0x01, 0x01, 0x09, 0x11,
  0x19, 0x21, 0x29, 0xf8, 0x88, 0x8b, 0x16, 0xef, 0xef, 0x06, 0x0e, 0xf8,
  0x88, 0x8b, 0x16, 0xef, 0xef, 0x06, 0x0e, 0xf8, 0x88, 0x8b, 0x16, 0xef,
  0xef, 0x06, 0x0e, 0xf8, 0x88, 0x8b, 0x16, 0xef, 0xef, 0x06, 0x0e, 0xf8,
  0x88, 0x8b, 0x16, 0xef, 0xef, 0x06, 0x0e
};

static void
encoding_of (unsigned char* data, unsigned long n, int& count, std::string& codes) {
  count= -1;   // (a failure below returns before setting it)
  codes.clear ();
  InputByteArrayStream in (data, n);
  CFFFileInput cff;
  int status= (int) cff.ReadCFFFile (&in);
  CHECK_EQ (status, (int) PDFHummus::eSuccess);
  if (status != (int) PDFHummus::eSuccess) return;
  EncodingsInfo* e= cff.mTopDictIndex[0].mEncoding;
  CHECK (e != NULL);
  if (e == NULL) return;
  count= e->mEncodingsCount;
  codes.clear ();
  for (int i=0; i<count && e->mEncoding != NULL; i++)
    codes += (char) e->mEncoding[i];
}

static void
test_cff_encoding_ranges () {
  int count; std::string codes;
  encoding_of (test_cff, sizeof (test_cff), count, codes);
  CHECK_EQ (count, 4);
  CHECK_EQ (string (codes.c_str ()), string ("ABCX"));
  // the same encoding with no ranges (as in STIX Two): no codes
  unsigned char empty[sizeof (test_cff)];
  memcpy (empty, test_cff, sizeof (test_cff));
  CHECK_EQ ((int) empty[60], 1);   // format 1, at the offset of the encoding
  empty[61]= 0;                    // nRanges
  encoding_of (empty, sizeof (empty), count, codes);
  CHECK_EQ (count, 0);
}

// A Type 1 font of one segment of clear text (then an empty binary one and
// the end), whose /Notice has escapes: at each escape FromPSString read one
// character more beyond the end of the string
static std::string
pfb_segment (int type, const std::string& data) {
  std::string s;
  s += (char) 0x80;
  s += (char) type;
  unsigned long n= data.size ();
  for (int i=0; i<4; i++) s += (char) ((n >> (8*i)) & 0xff);
  return s + data;
}

static void
test_type1_ps_string () {
  std::string clear=
    "%!PS-AdobeFont-1.0: TestFont 001\n"
    "11 dict begin\n"
    "/FontInfo 3 dict dup begin\n"
    "/Notice (a\\(b\\) \\\\c \\101d) readonly def\n"
    "/Copyright () readonly def\n"
    "end readonly def\n"
    "/FontName /TestFont def\n"
    "end\n"
    "currentfile eexec\n";
  std::string pfb= pfb_segment (1, clear) + pfb_segment (2, "") +
                   std::string ("\x80\x03", 2);
  InputStringStream in (pfb);
  Type1Input t1;
  t1.ReadType1File (&in);   // (the font has no Private dictionary)
  CHECK_EQ (string (t1.mFontInfoDictionary.Notice.c_str ()),
            string ("a(b) \\c Ad"));
  CHECK_EQ (string (t1.mFontInfoDictionary.Copyright.c_str ()), string (""));
  CHECK_EQ (string (t1.mFontDictionary.FontName.c_str ()),
            string ("TestFont"));
}

// A TrueType font is written with WinAnsiEncoding when every character it
// draws has a code there, and it was flagged symbolic when one of them was
// not in the Adobe standard Latin character set: then the PDF had an
// Encoding and a cmap of several subtables for a symbolic font, and the
// widths of its codes taken through the wrong cmap (PDF/UA-1 7.21.6-3,
// 7.21.6-4, 7.21.5-1; #948 item 3). Every character of WinAnsiEncoding and
// PDFDocEncoding is in the set (ISO 32000-1, Annex D).
static void
test_adobe_standard_latin () {
  const char* tm= getenv ("TEXMACS_PATH");
  if (tm == NULL) SKIP ("TEXMACS_PATH not set");
  std::string path= std::string (tm) + "/fonts/type1/adobe/times-rm.pfb";
  FT_Library lib;
  if (FT_Init_FreeType (&lib) != 0) SKIP ("no FreeType");
  FT_Face face;
  if (FT_New_Face (lib, path.c_str (), 0, &face) != 0) {
    FT_Done_FreeType (lib);
    SKIP ("times-rm.pfb missing");
  }
  {
    FreeTypeFaceWrapper w (face, path, 0, false);
    WinAnsiEncoding win;
    PDFDocEncoding doc;
    int missing= 0;
    for (unsigned long u= 0x20; u < 0x10000; u++) {
      bool in= win.Encode (u).first || doc.Encode (u).first;
      if (in && !w.IsCharachterCodeAdobeStandard (u)) missing++;
    }
    CHECK_EQ (missing, 0);
    // (characters of no such encoding: Polish, the Cork SS read as one)
    CHECK (!w.IsCharachterCodeAdobeStandard (0x17C));
    CHECK (!w.IsCharachterCodeAdobeStandard (0x1E9E));
    CHECK (!w.IsCharachterCodeAdobeStandard (0x2665));
  }
  FT_Done_Face (face);
  FT_Done_FreeType (lib);
}

#else
static void test_cff_encodings_info () { SKIP ("no PDFHummus in this build"); }
static void test_cff_encoding_ranges () { SKIP ("no PDFHummus in this build"); }
static void test_type1_ps_string () { SKIP ("no PDFHummus in this build"); }
static void test_adobe_standard_latin () { SKIP ("no PDFHummus in this build"); }
#endif

int
main () {
  RUN (test_cff_encodings_info);
  RUN (test_cff_encoding_ranges);
  RUN (test_type1_ps_string);
  RUN (test_adobe_standard_latin);
  return test_report ();
}
