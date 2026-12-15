
/******************************************************************************
* MODULE     : tt_file.cpp
* DESCRIPTION: Finding a True Type font
* COPYRIGHT  : (C) 2003  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tt_file.hpp"
#include "tt_tools.hpp"
#include "file.hpp"
#include "boot.hpp"
#include "analyze.hpp"
#include "hashmap.hpp"
#include "iterator.hpp"
#include "Metafont/tex_files.hpp"
#include "tm_timer.hpp"
#include "data_cache.hpp"
#include "scheme.hpp"

static hashmap<string,string> tt_fonts ("no");
static bool tt_indexed= false; // see tt_index_find

url
add_to_path (url u, url d) {
  if (is_or (d)) return add_to_path (add_to_path (u, d[1]), d[2]);
  if (is_none (u) || u == d) return d;
  if (is_or (u) && u[1] == d) return u;
  if (is_or (u)) return u[1] | add_to_path (u[2], d);
  return u | d;
}

void
tt_font_index_reset () {
  tt_indexed= false; // (made again at the next look up, see tt_index_find)
}

void
tt_extend_font_path (url u) {
  tt_indexed= false; // (the index of the files of the path is made again)
  if (!is_directory (u)) u= head (u);
  string old= get_preference ("imported fonts", "");
  if (old == "") set_preference ("imported fonts", as_unix_string (u));
  else {
    url dirs= add_to_path (url_unix (old), u);
    set_preference ("imported fonts", as_unix_string (dirs));
  }
}

#ifndef OS_MINGW
// OpenType and TrueType font directories of the TeX Live installations
// found under the usual roots, whatever their year; a newer year comes
// before an older one. A distribution may also install TeX Live without a
// directory for the year. The trees are large and do not change while
// TeXmacs runs, so they are walked once.
static url
texlive_font_dirs () {
  static bool done= false;
  static url  r   = url_none ();
  if (done) return r;
  done= true;
  const char* roots[]= { "/usr/local/texlive", "/usr/share/texlive",
                         "/opt/texlive", "$HOME/texlive" };
  for (int i= 0; i < 4; i++) {
    url root= url_system (roots[i]);
    if (!is_directory (root)) continue;
    bool err= false;
    array<string> a= read_directory (root, err);
    if (err) continue;
    a << string ("");
    for (int j= N(a) - 1; j >= 0; j--) {
      if (starts (a[j], ".")) continue;
      url fonts= root * url ("texmf-dist") * url ("fonts");
      if (a[j] != "")
        fonts= root * url (a[j]) * url ("texmf-dist") * url ("fonts");
      if (!is_directory (fonts)) continue;
      r= r | search_sub_dirs (fonts * url ("opentype"))
           | search_sub_dirs (fonts * url ("truetype"));
    }
  }
  return r;
}
#endif

url
tt_font_path () {
  string xtt= get_env ("TEXMACS_FONT_PATH");
  url xu= url_none ();
  if (xtt != "") xu= search_sub_dirs (xtt);
  string ximp= get_preference ("imported fonts", "");
  if (ximp != "") xu= xu | search_sub_dirs (url_unix (ximp));
  return
    xu |
    search_sub_dirs ("$TEXMACS_HOME_PATH/fonts/truetype") |
    search_sub_dirs ("$TEXMACS_PATH/fonts/truetype") |
#if defined OS_MINGW
    search_sub_dirs ("$windir/Fonts");
#elif defined OS_MACOS
    search_sub_dirs ("$HOME/Library/Fonts") |
    search_sub_dirs ("/Library/Fonts") |
    search_sub_dirs ("/Library/Application Support/Apple/Fonts/iLife") |
    search_sub_dirs ("/Library/Application Support/Apple/Fonts/iWork") |
    search_sub_dirs ("/System/Library/Fonts") |
    search_sub_dirs ("/System/Library/PrivateFrameworks/FontServices.framework/Versions/A/Resources/Fonts/ApplicationSupport") |
    search_sub_dirs ("/opt/local/share/texmf-texlive/fonts/opentype") |
    search_sub_dirs ("/opt/local/share/texmf-texlive/fonts/truetype") |
    search_sub_dirs ("/opt/local/share/texmf-texlive-dist/fonts/opentype") |
    search_sub_dirs ("/opt/local/share/texmf-texlive-dist/fonts/truetype") |
    texlive_font_dirs ();
#else
    search_sub_dirs ("$HOME/.fonts") |
    search_sub_dirs ("/usr/share/fonts/opentype") |
    search_sub_dirs ("/usr/share/fonts/truetype") |
    search_sub_dirs ("/usr/local/share/fonts/opentype") |
    search_sub_dirs ("/usr/local/share/fonts/truetype") |
    texlive_font_dirs ();
#endif
}

// The files of the directories of the font path, by name: the place of
// the file in the first directory of the path which has it. The path and
// its directories are walked once (the system directories and the trees of
// TeX Live are large, and a font which is not there, as the many sizes of
// the TeX fonts, which have no sfnt form, was looked for in each of them);
// a directory imported meanwhile (tt_extend_font_path) makes it again
static hashmap<string,string> tt_index ("");

// the place of each file in the order of the font path
static hashmap<string,int> tt_index_rank (0);

static void
tt_index_add (url dirs) {
  if (is_none (dirs)) return;
  if (is_or (dirs)) {
    tt_index_add (dirs[1]);
    tt_index_add (dirs[2]);
    return;
  }
  bool err= false;
  array<string> a= read_directory (dirs, err);
  if (err) return;
  for (int i= 0; i < N(a); i++)
    if (N(a[i]) > 0 && a[i][0] != '.' && !tt_index->contains (a[i])) {
      tt_index (a[i])= as_string (dirs * url (a[i]));
      tt_index_rank (a[i])= N(tt_index_rank);
    }
}

static void
tt_index_make () {
  if (tt_indexed) return;
  tt_indexed= true;
  tt_index= hashmap<string,string> ("");
  tt_index_rank= hashmap<string,int> (0);
  bench_start ("tt font index");
  tt_index_add (tt_font_path ());
  bench_cumul ("tt font index");
}

static url
tt_index_find (string name) {
  tt_index_make ();
  if (!tt_index->contains (name)) {
    // the file systems of macOS store the names in decomposed Unicode, and
    // find a file by any form of its name, unlike the index: the names
    // which are not ASCII (as the Hiragino fonts asked by font.cpp) are
    // looked for in the directories
    for (int i= 0; i < N(name); i++)
      if (((unsigned char) name[i]) >= 128)
        return resolve (tt_font_path () * name);
    return url_none ();
  }
  url u= url_system (tt_index[name]);
  return exists (u)? u: url_none ();
}

// Whether the name of a font file may be that of a file of the family: the
// letters and digits of the family, in any case, start the name of the
// file, whatever comes between them ("Doulos SIL" for DoulosSIL-Regular.ttf,
// Doulos_SIL_Regular.ttf and DoulosSILR.ttf), and are followed by a new
// word ("Roman" is not the family of Romanesque.ttf), or by the one or two
// letters of a style of the names of Windows (arialbd.ttf, georgiaz.ttf).
// A file which matches wrongly (Romande.ttf) is only read: what it holds is
// not kept (font_database_discover).
static bool
tt_file_of_family (string file, string family) {
  string stem;
  if (ends (file, ".ttf") || ends (file, ".otf") || ends (file, ".ttc"))
    stem= file (0, N(file) - 4);
  else return false;
  int i= 0, j= 0, n= N(stem), m= N(family);
  while (j < m) {
    while (j < m && !is_alpha (family[j]) && !is_digit (family[j])) j++;
    if (j == m) break;
    while (i < n && !is_alpha (stem[i]) && !is_digit (stem[i])) i++;
    if (i == n) return false;
    if (locase (stem[i]) != locase (family[j])) return false;
    i++; j++;
  }
  if (i == 0) return false;
  if (i == n || !is_locase (stem[i])) return true;
  return n - i <= 2 && is_locase (stem[n-1]);
}

// The files of the font path which may hold a family that the font
// database does not know, the user having installed it after the database
// was made (see font_database_discover)
array<url>
tt_font_files_of_family (string family) {
  array<url> r;
  array<int> ranks;
  int letters= 0;
  for (int i=0; i<N(family); i++)
    if (is_alpha (family[i]) || is_digit (family[i])) letters++;
  if (letters < 3) return r;
  tt_index_make ();
  iterator<string> it= iterate (tt_index);
  while (it->busy ()) {
    string name= it->next ();
    if (tt_file_of_family (name, family)) {
      url u= url_system (tt_index[name]);
      if (is_regular (u)) { r << u; ranks << tt_index_rank[name]; }
    }
  }
  // in the order of the font path, as a scan has them: the first file of a
  // style is the one used, the user's own copy before that of TeX Live
  for (int i=1; i<N(r); i++)
    for (int j=i; j>0 && ranks[j-1] > ranks[j]; j--) {
      int k= ranks[j]; ranks[j]= ranks[j-1]; ranks[j-1]= k;
      url v= r[j]; r[j]= r[j-1]; r[j-1]= v;
    }
  return r;
}

static url
tt_locate (string name) {
  if (ends (name, ".pfb")) {
    /*
    if (starts (name, "rpag")) name= "uag" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rpbk")) name= "ubk" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rpcr")) name= "ucr" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rphv")) name= "uhv" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rpnc")) name= "unc" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rppl")) name= "upl" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rpsy")) name= "usy" * name (4, N (name));
    if (starts (name, "rptm")) name= "utm" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rpzc")) name= "uzc" * name (4, N (name) - 4) * "8a.pfb";
    if (starts (name, "rpzd")) name= "uzd" * name (4, N (name));
    */
    url u= resolve_tex (name);
    //cout << "tt_locate: " << name << " -> " << u << "\n";
    if (!is_none (u)) return u;
  }
  else if (use_locate &&
	   // NOTE: avoiding unnecessary locates can greatly improve timings
	   !starts (name, "ec") &&
	   !starts (name, "la") &&
	   !starts (name, "cm") &&
	   !starts (name, "msam") &&
	   !starts (name, "msbm") &&
	   !starts (name, "bbm") &&
	   !starts (name, "stmary") &&
	   !starts (name, "rsfs") &&
	   !starts (name, "grmn") &&
	   !starts (name, "mac-")
	   // FIXME: better caching of missed tt_locates would be better
	   )
    {
      string s= eval_system ("locate", "/" * name);
      //cout << "locate " << name << " -> " << s << "\n";
      int start, i, n= N(s);
      for (start=0, i=0; i<n; i++)
	if (s[i]=='\n') {
	  if (ends (s (start, i), name))
	    return url (s (start, i));
	  start= i+1;
	}
    }

  return tt_index_find (name);
}

url
tt_font_find_sub (string name) {
  //cout << "tt_font_find " << name << "\n";
  url u= tt_unpack (name);
  if (!is_none (u)) return u;
  // The sfnt formats come first, and Type 1 last. A TeX distribution ships
  // many families in both forms, and the Type 1 file carries the encoding
  // of the TeX world: in XCharter-Roman.pfb the code of 'a' is the pound
  // sign and the code of 'A' is 'a'. TeXmacs asks for characters by Unicode
  // and needs the cmap of the sfnt file. The same choice gives the PDF
  // writer real glyph indices instead of character codes.
  // (the font path is indexed once, see tt_index_find)
  u= tt_locate (name * ".otf");
  if (is_none (u)) u= tt_locate (name * ".ttf");
  if (is_none (u)) u= tt_locate (name * ".ttc");
  if (!is_none (u)) {
    // Except for a font of TeX, which has a TFM of its name (cmsy10,
    // msam10...): TeXmacs asks for its glyphs by their codes in the TFM,
    // which its Type 1 file has. An sfnt file of the same name elsewhere,
    // as the BaKoMa fonts of LyX in /usr/share/fonts on Linux (fonts-lyx,
    // which matplotlib needs), puts them at other codes, and the symbols
    // came out as boxes (#407). The families of the paragraph above have
    // no TFM of their name.
    if (exists_in_tex (name * ".tfm")) {
      url p= tt_locate (name * ".pfb");
      if (!is_none (p)) return p;
    }
    return u;
  }
  u= tt_locate (name * ".pfb");
  if (!is_none (u)) return u;
  u= tt_locate (name * ".dfont");
  return u;
}

url
tt_font_find (string name) {
  // The prefix of the key records which files this routine prefers. The
  // answers are cached in the home directory, which outlives an upgrade
  // and is shared by every installation, so a cache written when Type 1
  // came first still named the .pfb file of a family whose .otf TeXmacs
  // now wants; the font then had no OpenType feature and no MATH table.
  // Change the prefix whenever tt_font_find_sub changes its order ("sfnt:"
  // gave the fonts of TeX their TrueType files of LyX, #407).
  string s= "sfnt-tfm:" * name;
  if (is_cached ("font_cache.scm", s)) {
    string r= cache_get ("font_cache.scm", s) -> label;
    if (r == "") return url_none ();
    url u= url_system (r);
    if (exists (u)) return u;
    cache_reset ("font_cache.scm", s);
  }

  url r= tt_font_find_sub (name);
  if (is_none (r)) cache_set ("font_cache.scm", s, "");
  else cache_set ("font_cache.scm", s, as_string (r));
  return r;
}

bool
tt_font_exists (string name) {
  //cout << "tt_font_exists? " << name << "\n";
  if (tt_fonts->contains (name)) return tt_fonts[name] == "yes";
  bool yes= !is_none (tt_font_find (name));
  tt_fonts (name)= yes? string ("yes"): string ("no");
  return yes;
}

string
tt_find_name_sub (string name, int size) {
  if (size == 0) {
    if (tt_font_exists (name)) return name;
    else return "";
  }
  if (tt_font_exists (name * as_string (size)))
    return name * as_string (size);
  if (size > 333) size= (size+50)/100;
  if (tt_font_exists (name * as_string (size)))
    return name * as_string (size);

  if ((size >= 15) && tt_font_exists (name * "17")) return name * "17";
  if ((size >  12) && tt_font_exists (name * "12")) return name * "12";
  if ((size <  5 ) && tt_font_exists (name * "5" )) return name * "5" ;
  if ((size <  6 ) && tt_font_exists (name * "6" )) return name * "6" ;
  if ((size <  7 ) && tt_font_exists (name * "7" )) return name * "7" ;
  if ((size <  8 ) && tt_font_exists (name * "8" )) return name * "8" ;
  if ((size <  9 ) && tt_font_exists (name * "9" )) return name * "9" ;
  if ((size <  9 ) && tt_font_exists (name * "7" )) return name * "7" ;
  if (tt_font_exists (name * "10")) return name * "10";
  if ((size <  9 ) && tt_font_exists (name * "700" )) return name * "700" ;
  if ((size >= 15) && tt_font_exists (name * "1700")) return name * "1700";
  if (tt_font_exists (name * "1000")) return name * "1000";
  if (tt_font_exists (name)) return name;
  return "";
}

string
tt_find_name (string name, int size) {
  string s= "tt:" * name * as_string (size);
  if (is_cached ("font_cache.scm", s)) {
    string r= cache_get ("font_cache.scm", s) -> label;
    if (tt_font_exists (r)) return r;
    cache_reset ("font_cache.scm", s);
  }

  bench_start ("tt find name");
  string r= tt_find_name_sub (name, size);
  //cout << name << size << " -> " << r << "\n";
  bench_cumul ("tt find name");

  if (r != "") cache_set ("font_cache.scm", s, r);
  return r;
}
