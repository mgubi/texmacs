// The simple fonts of a PDF whose program is embedded as CFF (FontFile3,
// Type1C: PDFHummus converts the Type 1 fonts so): every code which the
// pages draw must name, through the /Encoding of the font, a glyph of the
// embedded program, and the /Widths of the code must be the width of that
// glyph (veraPDF, PDF/UA-1 7.21.4.1-2 and 7.21.5-1; #948). A code which
// names .notdef (a character which the font lacks; PDF/UA-1 7.21.8) is
// counted apart. Prints one line per problem and per .notdef drawn, then
// a summary: "<n> uses of CFF fonts, <n> codes drawn, <n> .notdef, <n>
// problems".
//
// usage: mutool run tests/documents/pdf-fonts.js file.pdf

// the standard strings of CFF (Adobe TN 5176, appendix A), the standard
// encoding (appendix B), and WinAnsiEncoding (ISO 32000-1, D.2)
var stdStrings = [
  ".notdef", "space", "exclam", "quotedbl", "numbersign", "dollar", "percent", "ampersand",
  "quoteright", "parenleft", "parenright", "asterisk", "plus", "comma", "hyphen", "period",
  "slash", "zero", "one", "two", "three", "four", "five", "six",
  "seven", "eight", "nine", "colon", "semicolon", "less", "equal", "greater",
  "question", "at", "A", "B", "C", "D", "E", "F",
  "G", "H", "I", "J", "K", "L", "M", "N",
  "O", "P", "Q", "R", "S", "T", "U", "V",
  "W", "X", "Y", "Z", "bracketleft", "backslash", "bracketright", "asciicircum",
  "underscore", "quoteleft", "a", "b", "c", "d", "e", "f",
  "g", "h", "i", "j", "k", "l", "m", "n",
  "o", "p", "q", "r", "s", "t", "u", "v",
  "w", "x", "y", "z", "braceleft", "bar", "braceright", "asciitilde",
  "exclamdown", "cent", "sterling", "fraction", "yen", "florin", "section", "currency",
  "quotesingle", "quotedblleft", "guillemotleft", "guilsinglleft", "guilsinglright", "fi", "fl", "endash",
  "dagger", "daggerdbl", "periodcentered", "paragraph", "bullet", "quotesinglbase", "quotedblbase", "quotedblright",
  "guillemotright", "ellipsis", "perthousand", "questiondown", "grave", "acute", "circumflex", "tilde",
  "macron", "breve", "dotaccent", "dieresis", "ring", "cedilla", "hungarumlaut", "ogonek",
  "caron", "emdash", "AE", "ordfeminine", "Lslash", "Oslash", "OE", "ordmasculine",
  "ae", "dotlessi", "lslash", "oslash", "oe", "germandbls", "onesuperior", "logicalnot",
  "mu", "trademark", "Eth", "onehalf", "plusminus", "Thorn", "onequarter", "divide",
  "brokenbar", "degree", "thorn", "threequarters", "twosuperior", "registered", "minus", "eth",
  "multiply", "threesuperior", "copyright", "Aacute", "Acircumflex", "Adieresis", "Agrave", "Aring",
  "Atilde", "Ccedilla", "Eacute", "Ecircumflex", "Edieresis", "Egrave", "Iacute", "Icircumflex",
  "Idieresis", "Igrave", "Ntilde", "Oacute", "Ocircumflex", "Odieresis", "Ograve", "Otilde",
  "Scaron", "Uacute", "Ucircumflex", "Udieresis", "Ugrave", "Yacute", "Ydieresis", "Zcaron",
  "aacute", "acircumflex", "adieresis", "agrave", "aring", "atilde", "ccedilla", "eacute",
  "ecircumflex", "edieresis", "egrave", "iacute", "icircumflex", "idieresis", "igrave", "ntilde",
  "oacute", "ocircumflex", "odieresis", "ograve", "otilde", "scaron", "uacute", "ucircumflex",
  "udieresis", "ugrave", "yacute", "ydieresis", "zcaron", "exclamsmall", "Hungarumlautsmall", "dollaroldstyle",
  "dollarsuperior", "ampersandsmall", "Acutesmall", "parenleftsuperior", "parenrightsuperior", "twodotenleader", "onedotenleader", "zerooldstyle",
  "oneoldstyle", "twooldstyle", "threeoldstyle", "fouroldstyle", "fiveoldstyle", "sixoldstyle", "sevenoldstyle", "eightoldstyle",
  "nineoldstyle", "commasuperior", "threequartersemdash", "periodsuperior", "questionsmall", "asuperior", "bsuperior", "centsuperior",
  "dsuperior", "esuperior", "isuperior", "lsuperior", "msuperior", "nsuperior", "osuperior", "rsuperior",
  "ssuperior", "tsuperior", "ff", "ffi", "ffl", "parenleftinferior", "parenrightinferior", "Circumflexsmall",
  "hyphensuperior", "Gravesmall", "Asmall", "Bsmall", "Csmall", "Dsmall", "Esmall", "Fsmall",
  "Gsmall", "Hsmall", "Ismall", "Jsmall", "Ksmall", "Lsmall", "Msmall", "Nsmall",
  "Osmall", "Psmall", "Qsmall", "Rsmall", "Ssmall", "Tsmall", "Usmall", "Vsmall",
  "Wsmall", "Xsmall", "Ysmall", "Zsmall", "colonmonetary", "onefitted", "rupiah", "Tildesmall",
  "exclamdownsmall", "centoldstyle", "Lslashsmall", "Scaronsmall", "Zcaronsmall", "Dieresissmall", "Brevesmall", "Caronsmall",
  "Dotaccentsmall", "Macronsmall", "figuredash", "hypheninferior", "Ogoneksmall", "Ringsmall", "Cedillasmall", "questiondownsmall",
  "oneeighth", "threeeighths", "fiveeighths", "seveneighths", "onethird", "twothirds", "zerosuperior", "foursuperior",
  "fivesuperior", "sixsuperior", "sevensuperior", "eightsuperior", "ninesuperior", "zeroinferior", "oneinferior", "twoinferior",
  "threeinferior", "fourinferior", "fiveinferior", "sixinferior", "seveninferior", "eightinferior", "nineinferior", "centinferior",
  "dollarinferior", "periodinferior", "commainferior", "Agravesmall", "Aacutesmall", "Acircumflexsmall", "Atildesmall", "Adieresissmall",
  "Aringsmall", "AEsmall", "Ccedillasmall", "Egravesmall", "Eacutesmall", "Ecircumflexsmall", "Edieresissmall", "Igravesmall",
  "Iacutesmall", "Icircumflexsmall", "Idieresissmall", "Ethsmall", "Ntildesmall", "Ogravesmall", "Oacutesmall", "Ocircumflexsmall",
  "Otildesmall", "Odieresissmall", "OEsmall", "Oslashsmall", "Ugravesmall", "Uacutesmall", "Ucircumflexsmall", "Udieresissmall",
  "Yacutesmall", "Thornsmall", "Ydieresissmall", "001.000", "001.001", "001.002", "001.003", "Black",
  "Bold", "Book", "Light", "Medium", "Regular", "Roman", "Semibold"
];
var stdEncoding = [
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  "space", "exclam", "quotedbl", "numbersign", "dollar", "percent", "ampersand", "quoteright",
  "parenleft", "parenright", "asterisk", "plus", "comma", "hyphen", "period", "slash",
  "zero", "one", "two", "three", "four", "five", "six", "seven",
  "eight", "nine", "colon", "semicolon", "less", "equal", "greater", "question",
  "at", "A", "B", "C", "D", "E", "F", "G",
  "H", "I", "J", "K", "L", "M", "N", "O",
  "P", "Q", "R", "S", "T", "U", "V", "W",
  "X", "Y", "Z", "bracketleft", "backslash", "bracketright", "asciicircum", "underscore",
  "quoteleft", "a", "b", "c", "d", "e", "f", "g",
  "h", "i", "j", "k", "l", "m", "n", "o",
  "p", "q", "r", "s", "t", "u", "v", "w",
  "x", "y", "z", "braceleft", "bar", "braceright", "asciitilde", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", "exclamdown", "cent", "sterling", "fraction", "yen", "florin", "section",
  "currency", "quotesingle", "quotedblleft", "guillemotleft", "guilsinglleft", "guilsinglright", "fi", "fl",
  ".notdef", "endash", "dagger", "daggerdbl", "periodcentered", ".notdef", "paragraph", "bullet",
  "quotesinglbase", "quotedblbase", "quotedblright", "guillemotright", "ellipsis", "perthousand", ".notdef", "questiondown",
  ".notdef", "grave", "acute", "circumflex", "tilde", "macron", "breve", "dotaccent",
  "dieresis", ".notdef", "ring", "cedilla", ".notdef", "hungarumlaut", "ogonek", "caron",
  "emdash", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", "AE", ".notdef", "ordfeminine", ".notdef", ".notdef", ".notdef", ".notdef",
  "Lslash", "Oslash", "OE", "ordmasculine", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", "ae", ".notdef", ".notdef", ".notdef", "dotlessi", ".notdef", ".notdef",
  "lslash", "oslash", "oe", "germandbls", ".notdef", ".notdef", ".notdef", ".notdef"
];
var winAnsiEncoding = [
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef", ".notdef",
  "space", "exclam", "quotedbl", "numbersign", "dollar", "percent", "ampersand", "quotesingle",
  "parenleft", "parenright", "asterisk", "plus", "comma", "hyphen", "period", "slash",
  "zero", "one", "two", "three", "four", "five", "six", "seven",
  "eight", "nine", "colon", "semicolon", "less", "equal", "greater", "question",
  "at", "A", "B", "C", "D", "E", "F", "G",
  "H", "I", "J", "K", "L", "M", "N", "O",
  "P", "Q", "R", "S", "T", "U", "V", "W",
  "X", "Y", "Z", "bracketleft", "backslash", "bracketright", "asciicircum", "underscore",
  "grave", "a", "b", "c", "d", "e", "f", "g",
  "h", "i", "j", "k", "l", "m", "n", "o",
  "p", "q", "r", "s", "t", "u", "v", "w",
  "x", "y", "z", "braceleft", "bar", "braceright", "asciitilde", ".notdef",
  "Euro", ".notdef", "quotesinglbase", ".notdef", "quotedblbase", "ellipsis", "dagger", "daggerdbl",
  "circumflex", "perthousand", "Scaron", "guilsinglleft", "OE", ".notdef", "quoteright", ".notdef",
  ".notdef", "quoteleft", ".notdef", "quotedblleft", "quotedblright", "bullet", "endash", "emdash",
  "tilde", "trademark", "scaron", "guilsinglright", "oe", ".notdef", "zcaron", "Ydieresis",
  "space", "exclamdown", "cent", "sterling", "currency", "yen", "brokenbar", "section",
  "dieresis", "copyright", "ordfeminine", "guillemotleft", "logicalnot", "hyphen", "registered", "macron",
  "degree", "plusminus", ".notdef", "threesuperior", "acute", "mu", "paragraph", "periodcentered",
  "cedilla", "onesuperior", "ordmasculine", "guillemotright", "onequarter", "onehalf", "threequarters", "questiondown",
  "Agrave", "Aacute", "Acircumflex", "Atilde", "Adieresis", "Aring", "AE", "Ccedilla",
  "Egrave", "Eacute", "Ecircumflex", "Edieresis", "Igrave", "Iacute", "Icircumflex", "Idieresis",
  "Eth", "Ntilde", "Ograve", "Oacute", "Ocircumflex", "Otilde", "Odieresis", "multiply",
  "Oslash", "Ugrave", "Uacute", "Ucircumflex", "Udieresis", "Yacute", "Thorn", "germandbls",
  "agrave", "aacute", "acircumflex", "atilde", "adieresis", "aring", "ae", "ccedilla",
  "egrave", "eacute", "ecircumflex", "edieresis", "igrave", "iacute", "icircumflex", "idieresis",
  "eth", "ntilde", "ograve", "oacute", "ocircumflex", "otilde", "odieresis", "divide",
  "oslash", "ugrave", "uacute", "ucircumflex", "udieresis", "yacute", "thorn", "ydieresis"
];

// CFF (Adobe TN 5176)

function card(b, p, n) {
  var v = 0;
  for (var i = 0; i < n; i++) v = v * 256 + b.readByte(p + i);
  return v;
}

function readIndex(b, p) {
  // the [start, end) of each item and the position after the INDEX
  var count = card(b, p, 2), items = [];
  if (count == 0) return { items: items, end: p + 2 };
  var os = b.readByte(p + 2), base = p + 3 + (count + 1) * os - 1;
  for (var i = 0; i < count; i++)
    items.push([base + card(b, p + 3 + i * os, os),
                base + card(b, p + 3 + (i + 1) * os, os)]);
  return { items: items, end: base + card(b, p + 3 + count * os, os) };
}

function readReal(b, p, end) {
  var s = "", nib = ["0","1","2","3","4","5","6","7","8","9",".","E","E-","","-",""];
  for (; p < end; p++) {
    var x = b.readByte(p), hi = x >> 4, lo = x & 15;
    if (hi == 15) return { v: parseFloat(s), p: p + 1 };
    s += nib[hi];
    if (lo == 15) return { v: parseFloat(s), p: p + 1 };
    s += nib[lo];
  }
  return { v: parseFloat(s), p: p };
}

function readDict(b, start, end) {
  // operator (12 x is 1200 + x) -> operands
  var d = {}, ops = [], p = start;
  while (p < end) {
    var x = b.readByte(p);
    if (x <= 21) {
      var op = x; p++;
      if (x == 12) { op = 1200 + b.readByte(p); p++; }
      d[op] = ops; ops = [];
    }
    else if (x == 28) { ops.push(((card(b, p + 1, 2) << 16) >> 16)); p += 3; }
    else if (x == 29) { ops.push(card(b, p + 1, 4) | 0); p += 5; }
    else if (x == 30) { var r = readReal(b, p + 1, end); ops.push(r.v); p = r.p; }
    else if (x <= 246) { ops.push(x - 139); p++; }
    else if (x <= 250) { ops.push((x - 247) * 256 + b.readByte(p + 1) + 108); p += 2; }
    else if (x <= 254) { ops.push(-(x - 251) * 256 - b.readByte(p + 1) - 108); p += 2; }
    else p++;
  }
  return d;
}

function charstringWidth(b, s, e, nominal, dflt) {
  // the width of a Type 2 charstring: an operand more than the first
  // stack-clearing operator takes; null after a subroutine call
  var n = 0, p = s;
  while (p < e) {
    var x = b.readByte(p);
    if (x == 28) { n++; p += 3; continue; }
    if (x >= 32) { n++; p += (x <= 246 ? 1 : x <= 254 ? 2 : 5); continue; }
    if (x == 10 || x == 29) return null; // callsubr, callgsubr
    var first;
    if (x == 1 || x == 3 || x == 18 || x == 23 || x == 19 || x == 20)
      return n % 2 == 1 ? nominal + firstOperand(b, s) : dflt;
    if (x == 21) return n > 2 ? nominal + firstOperand(b, s) : dflt;
    if (x == 4 || x == 22) return n > 1 ? nominal + firstOperand(b, s) : dflt;
    if (x == 14) return (n == 1 || n == 5) ? nominal + firstOperand(b, s) : dflt;
    return null;
  }
  return null;
}

function firstOperand(b, p) {
  var x = b.readByte(p);
  if (x == 28) return (card(b, p + 1, 2) << 16) >> 16;
  if (x <= 246) return x - 139;
  if (x <= 250) return (x - 247) * 256 + b.readByte(p + 1) + 108;
  if (x <= 254) return -(x - 251) * 256 - b.readByte(p + 1) - 108;
  return (card(b, p + 1, 4) | 0) / 65536;
}

function readCFF(b) {
  var p = b.readByte(2);
  var names = readIndex(b, p);
  var tops = readIndex(b, names.end);
  var strings = readIndex(b, tops.end);
  var top = readDict(b, tops.items[0][0], tops.items[0][1]);
  function sid(i) {
    if (i < stdStrings.length) return stdStrings[i];
    var it = strings.items[i - stdStrings.length], s = "";
    for (var q = it[0]; q < it[1]; q++) s += String.fromCharCode(b.readByte(q));
    return s;
  }
  var cs = readIndex(b, top[17][0]), n = cs.items.length;
  var glyphs = [".notdef"];
  var cp = top[15] ? top[15][0] : 0;
  if (cp > 2) {
    var fmt = b.readByte(cp); cp++;
    while (glyphs.length < n) {
      if (fmt == 0) { glyphs.push(sid(card(b, cp, 2))); cp += 2; }
      else {
        var first = card(b, cp, 2), left = card(b, cp + 2, fmt == 1 ? 1 : 2);
        cp += (fmt == 1 ? 3 : 4);
        for (var k = 0; k <= left && glyphs.length < n; k++) glyphs.push(sid(first + k));
      }
    }
  }
  else
    for (var g = 1; g < n; g++) glyphs.push(sid(g)); // ISOAdobe
  var nominal = 0, dflt = 0;
  if (top[18]) {
    var priv = readDict(b, top[18][1], top[18][1] + top[18][0]);
    if (priv[20]) dflt = priv[20][0];
    if (priv[21]) nominal = priv[21][0];
  }
  var scale = top[1207] ? top[1207][0] * 1000 : 1;
  var byName = {};
  for (var i = 0; i < n; i++)
    byName[glyphs[i]] = { gid: i, width: function (it) {
      var w = charstringWidth(b, it[0], it[1], nominal, dflt);
      return w === null ? null : w * scale; }(cs.items[i]) };
  // the built-in encoding (standard, expert, or a table of codes)
  var enc = [], ep = top[16] ? top[16][0] : 0;
  if (ep == 0) enc = stdEncoding.slice(0);
  else if (ep > 1) {
    var ef = b.readByte(ep), ncodes = b.readByte(ep + 1), q = ep + 2, gid = 1;
    if ((ef & 127) == 0) for (var c = 0; c < ncodes; c++) enc[b.readByte(q++)] = glyphs[gid++];
    else for (var r = 0; r < ncodes; r++) {
      var fc = b.readByte(q), nl = b.readByte(q + 1); q += 2;
      for (var k2 = 0; k2 <= nl; k2++) enc[fc + k2] = glyphs[gid++];
    }
    if (ef & 128) {
      var ns = b.readByte(q++);
      for (var s2 = 0; s2 < ns; s2++) { enc[b.readByte(q)] = sid(card(b, q + 1, 2)); q += 3; }
    }
  }
  return { glyphs: byName, encoding: enc };
}

// the codes drawn by the content streams

function contentCodes(stm, fontsUsed, forms, state) {
  // fontsUsed: resource name -> { code: true }; forms: the names of the
  // XObjects drawn (Do)
  // (state: the font and the saved ones, which go on from a stream of a
  // page to the next)
  var b = stm.readStream(), n = b.length, p = 0, cur = state.cur;
  function isWhite(c) { return c == 32 || c == 10 || c == 13 || c == 9 || c == 12 || c == 0; }
  function isDelim(c) { return c == 40 || c == 41 || c == 60 || c == 62 || c == 91 || c == 93 || c == 47 || c == 37 || c == 123 || c == 125; }
  function addCodes(codes) {
    if (cur === null) return;
    if (!fontsUsed[cur]) fontsUsed[cur] = {};
    for (var i = 0; i < codes.length; i++) fontsUsed[cur][codes[i]] = true;
  }
  var stack = [], saved = state.saved;
  while (p < n) {
    var c = b.readByte(p);
    if (isWhite(c)) { p++; continue; }
    if (c == 37) { while (p < n && b.readByte(p) != 10 && b.readByte(p) != 13) p++; continue; }
    if (c == 40) { // literal string
      var codes = [], depth = 1; p++;
      while (p < n) {
        c = b.readByte(p++);
        if (c == 92) {
          c = b.readByte(p++);
          if (c >= 48 && c <= 55) {
            var v = c - 48;
            for (var k = 0; k < 2 && b.readByte(p) >= 48 && b.readByte(p) <= 55; k++) v = v * 8 + b.readByte(p++) - 48;
            codes.push(v & 255);
          }
          else if (c == 110) codes.push(10); else if (c == 114) codes.push(13);
          else if (c == 116) codes.push(9); else if (c == 98) codes.push(8);
          else if (c == 102) codes.push(12); else if (c == 10 || c == 13) {}
          else codes.push(c);
        }
        else if (c == 40) { depth++; codes.push(c); }
        else if (c == 41) { if (--depth == 0) break; codes.push(c); }
        else codes.push(c);
      }
      stack.push({ str: codes }); continue;
    }
    if (c == 60 && p + 1 < n && b.readByte(p + 1) == 60) { stack.push({ other: true }); p += 2; continue; }
    if (c == 62 && p + 1 < n && b.readByte(p + 1) == 62) { p += 2; continue; }
    if (c == 60) { // hex string
      var hex = ""; p++;
      while (p < n && (c = b.readByte(p++)) != 62) if (!isWhite(c)) hex += String.fromCharCode(c);
      if (hex.length % 2) hex += "0";
      var hc = [];
      for (var h = 0; h < hex.length; h += 2) hc.push(parseInt(hex.substring(h, h + 2), 16));
      stack.push({ str: hc }); continue;
    }
    if (c == 91 || c == 93 || c == 123 || c == 125) { stack.push({ other: true }); p++; continue; }
    if (c == 47) { // name
      var nm = ""; p++;
      while (p < n && !isWhite(c = b.readByte(p)) && !isDelim(c)) { nm += String.fromCharCode(c); p++; }
      stack.push({ name: nm }); continue;
    }
    var tok = "";
    while (p < n && !isWhite(c = b.readByte(p)) && !isDelim(c)) { tok += String.fromCharCode(c); p++; }
    if (tok == "") { p++; continue; }
    if (/^[-+.0-9]/.test(tok)) { stack.push({ num: tok }); continue; }
    if (tok == "q") saved.push(cur); // the font is in the graphics state
    else if (tok == "Q") { if (saved.length > 0) cur = saved.pop(); }
    else if (tok == "Tf") {
      for (var s = stack.length - 1; s >= 0; s--) if (stack[s].name !== undefined) { cur = stack[s].name; break; }
    }
    else if (tok == "Tj" || tok == "'" || tok == "\"" || tok == "TJ")
      for (var t = 0; t < stack.length; t++) if (stack[t].str) addCodes(stack[t].str);
    else if (tok == "Do") {
      for (var u = stack.length - 1; u >= 0; u--) if (stack[u].name !== undefined) { forms.push(stack[u].name); break; }
    }
    else if (tok == "BI") { // skip an inline image
      while (p + 2 < n && !(isWhite(b.readByte(p)) && b.readByte(p + 1) == 69 && b.readByte(p + 2) == 73)) p++;
      p += 3;
    }
    stack = [];
  }
  state.cur = cur;
}

// the checks

// stands for a missing value (mutool gives the JavaScript null)
function no() { return false; }
var missing = { isNull: function () { return true; }, isDictionary: no,
                isStream: no, isArray: no, isName: no, isNumber: no,
                isIndirect: no, length: 0 };

function get(o, k) {
  // the value of k in o, missing when o or k is missing
  var v = (o === null || o === undefined || o === missing) ? null : o.get(k);
  return (v === null || v === undefined) ? missing : v;
}

var doc = Document.openDocument(scriptArgs[0]);
var problems = 0, nfonts = 0, ncodes = 0, notdefs = 0, notdefSeen = {};

function encodingOf(font, cff) {
  var e = get(font, "Encoding"), enc;
  var named = { "WinAnsiEncoding": winAnsiEncoding, "StandardEncoding": stdEncoding };
  if (e.isName()) return (named[e.asName()] || cff.encoding).slice(0);
  if (e.isDictionary()) {
    var be = get(e, "BaseEncoding");
    enc = be.isName() && named[be.asName()] ? named[be.asName()].slice(0) : cff.encoding.slice(0);
    var d = get(e, "Differences"), code = 0;
    if (d.isArray())
      for (var i = 0; i < d.length; i++) {
        var x = d.get(i);
        if (x.isNumber()) code = x.asNumber(); else { enc[code] = x.asName(); code++; }
      }
    return enc;
  }
  return cff.encoding.slice(0);
}

function checkFont(font, codes) {
  var fd = get(font, "FontDescriptor");
  if (!get(font, "Subtype").isName() || get(font, "Subtype").asName() != "Type1") return;
  if (!fd.isDictionary() || !get(fd, "FontFile3").isStream()) return;
  var sub = get(get(fd, "FontFile3"), "Subtype");
  if (!sub.isName() || sub.asName() != "Type1C") return; // (OpenType)
  var name = get(font, "BaseFont").asName();
  nfonts++;
  var cff = readCFF(get(fd, "FontFile3").readStream());
  var enc = encodingOf(font, cff);
  var first = get(font, "FirstChar").asNumber(), widths = get(font, "Widths");
  for (var code in codes) {
    code = +code; ncodes++;
    var g = enc[code];
    if (g === undefined || !cff.glyphs.hasOwnProperty(g)) {
      print(name + ": the code " + code + " names " + (g || "nothing") + ", not in the embedded font");
      problems++; continue;
    }
    if (g == ".notdef") {
      // a code of no glyph of the font (PDF/UA-1 7.21.8 forbids it): its
      // width is checked like the others, and it is counted apart
      // (once for a font and a code in the whole document)
      if (!notdefSeen[name + " " + code]) {
        notdefSeen[name + " " + code] = true;
        print(name + ": the code " + code + " draws .notdef");
        notdefs++;
      }
    }
    var i = code - first, w = (i >= 0 && i < widths.length) ? widths.get(i).asNumber() : null;
    var gw = cff.glyphs[g].width;
    if (gw !== null && (w === null || Math.abs(w - gw) > 1)) {
      print(name + ": the code " + code + " (" + g + ") has the width " + w + ", its glyph " + gw);
      problems++;
    }
  }
}

function scan(stm, resources, depth) {
  // the text of a content stream and of the forms which it draws
  var used = {}, forms = [];
  var state = { cur: null, saved: [] };
  if (stm.isArray()) for (var i = 0; i < stm.length; i++) contentCodes(stm.get(i), used, forms, state);
  else if (stm.isStream()) contentCodes(stm, used, forms, state);
  if (!resources.isDictionary()) return;
  var fonts = get(resources, "Font"), xobjects = get(resources, "XObject");
  if (fonts.isDictionary())
    for (var rn in used) {
      var f = get(fonts, rn);
      if (f.isDictionary()) checkFont(f, used[rn]);
    }
  if (xobjects.isDictionary() && depth < 10)
    for (var k = 0; k < forms.length; k++) {
      var x = get(xobjects, forms[k]);
      if (!x.isStream() || !get(x, "Subtype").isName() || get(x, "Subtype").asName() != "Form") continue;
      var key = x.isIndirect() ? x.asIndirect() : null;
      if (key !== null && seen[key]) continue;
      if (key !== null) seen[key] = true;
      var r = get(x, "Resources");
      scan(x, r.isDictionary() ? r : resources, depth + 1);
    }
}

var seen = {};
for (var pn = 0; pn < doc.countPages(); pn++) {
  var page = doc.findPage(pn), res = page.getInheritable("Resources");
  scan(get(page, "Contents"), res ? res : missing, 0);
}
print(nfonts + " uses of CFF fonts, " + ncodes + " codes drawn, " + notdefs + " .notdef, " + problems + " problems");
