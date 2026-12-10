
/******************************************************************************
* MODULE     : load_tfm.cpp
* DESCRIPTION: load TeX font metric file
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "load_tex.hpp"
#include "analyze.hpp"
#include "tm_timer.hpp"

RESOURCE_CODE(tex_font_metric);

/******************************************************************************
* Constructors and destructors for tex_font_metric
******************************************************************************/

// FIXME: work around compiler bug
typedef rep<tex_font_metric> rep_tex_font_metric;

tex_font_metric_rep::tex_font_metric_rep (string name):
  rep_tex_font_metric (name)
{
  header   = NULL;
  char_info= NULL;
  width    = NULL;
  height   = NULL;
  depth    = NULL;
  italic   = NULL;
  lig_kern = NULL;
  kern     = NULL;
  exten    = NULL;
  param    = NULL;
}

tex_font_metric_rep::~tex_font_metric_rep () {
  if (header != NULL) tm_delete_array (header);
  if (char_info != NULL) tm_delete_array (char_info);
  if (width != NULL) tm_delete_array (width);
  if (height != NULL) tm_delete_array (height);
  if (depth != NULL) tm_delete_array (depth);
  if (italic != NULL) tm_delete_array (italic);
  if (lig_kern != NULL) tm_delete_array (lig_kern);
  if (kern != NULL) tm_delete_array (kern);
  if (exten != NULL) tm_delete_array (exten);
  if (param != NULL) tm_delete_array (param);
}

/******************************************************************************
* Interpretation of tex_font_metric instances
******************************************************************************/

#define byte0(i) (((i)>>24)&255)
#define byte1(i) (((i)>>16)&255)
#define byte2(i) (((i)>>8)&255)
#define byte3(i) ((i)&255)
#define word0(i) (((i)>>16)&65535)
#define word1(i) ((i)&65535)

#define byte1a(i) (((i)>>20)&15)
#define byte1b(i) (((i)>>16)&15)
#define byte2x(i) (((i)>>10)&63)
#define word1x(i) ((i)&32767)

bool tex_font_metric_rep::exists (N8 c) {
  // (a code of no character has the width index 0, TFM format)
  if ((c<bc) || (c>ec)) return false;
  return byte0 (char_info[c-bc]) != 0; }
Z32 tex_font_metric_rep::w (N8 c) {
  if ((c<bc) || (c>ec)) return 0;
  return width [byte0 (char_info[c-bc])]; }
Z32 tex_font_metric_rep::h (N8 c) {
  if ((c<bc) || (c>ec)) return 0;
  return height [byte1a (char_info[c-bc])]; }
Z32 tex_font_metric_rep::d (N8 c) {
  if ((c<bc) || (c>ec)) return 0;
  return depth [byte1b (char_info[c-bc])]; }
Z32 tex_font_metric_rep::i (N8 c) {
  if ((c<bc) || (c>ec)) return 0;
  return italic [byte2x (char_info[c-bc])]; }
Z32 tex_font_metric_rep::tag (N8 c) {
  if ((c<bc) || (c>ec)) return 0;
  return (char_info [c-bc]>>8)&3; }
Z32 tex_font_metric_rep::rem (N8 c) {
  if ((c<bc) || (c>ec)) return 0;
  return char_info  [c-bc] & 255; }
N8  tex_font_metric_rep::top (N8 c) { return (N8) byte0 (exten [rem (c)]); }
N8  tex_font_metric_rep::mid (N8 c) { return (N8) byte1 (exten [rem (c)]); }
N8  tex_font_metric_rep::bot (N8 c) { return (N8) byte2 (exten [rem (c)]); }
N8  tex_font_metric_rep::rep (N8 c) { return (N8) byte3 (exten [rem (c)]); }
Z32 tex_font_metric_rep::design_size () { return header[1]; }
Z32 tex_font_metric_rep::parameter (int i) { return i<((int)np)? param[i]: 0; }
Z32 tex_font_metric_rep::spc () { return parameter (1); }
Z32 tex_font_metric_rep::spc_stretch () { return parameter (2); }
Z32 tex_font_metric_rep::spc_shrink () { return parameter (3); }
Z32 tex_font_metric_rep::x_height () { return parameter (4); }
Z32 tex_font_metric_rep::spc_quad () { return parameter (5); }
Z32 tex_font_metric_rep::spc_extra () { return parameter (6); }

int
tex_font_metric_rep::list_len (N8 c) {
  if (tag(c)!=2) return 1;
  return list_len (rem (c)) + 1;
}

N8
tex_font_metric_rep::nth_in_list (N8 c, int n) {
  if ((n==1) || (tag(c)!=2)) return c;
  return nth_in_list (rem (c), n-1);
}

double
tex_font_metric_rep::slope () {
  double slope= ((double) parameter(0)) / ((double) (1<<20));
  if (slope >= 1.0) slope= 0.25;
  if (slope <= -1.0) slope= -0.25;
  return slope;
}

/******************************************************************************
* Execution of the ligature kerning program
*------------------------------------------------------------------------------
* (s, n) the input string of length n
* buf    the output string of maximal length m
* ker    the output kerning array of maximal length m
* m      at input : maximal length of buf and ker;
*        at output: the length of buf and ker.
******************************************************************************/

void
tex_font_metric_rep::execute (Z32* s, int n, Z32* buf, Z32* ker, int& m,
                              int* org) {
  STACK_NEW_ARRAY (stack, int, m);
  // (where each character of the stack comes from, for org: a ligature
  // stands for the characters it replaces, from the first of them)
  STACK_NEW_ARRAY (from, int, m);
  int bp, sp=0, i;

  for (i=0; i<n; i++) { from[sp]= n-1-i; stack[sp++]= s[n-1-i]; }
  sp--; bp= 0;

  while (sp>=0) {
    int cur_char= stack [sp]& 255;
    // cout << "Processing " << (char) cur_char << "\n";

    /***************** the ligature-kerning program ******************/
    if ((cur_char<((int) bc)) || (cur_char>((int) ec))) sp--;
    else if ((tag (cur_char)==1) && (sp>0)) {
      int next_char= stack [sp-1]& 255;
      int pc= rem (cur_char);
      if (byte0 (lig_kern [pc]) > 128) pc= word1 (lig_kern [pc]);

      while (true) {
        int instr= lig_kern [pc];

        //if (byte0 (instr) >= 128) { // halt
        //  // cout << "  Halt\n";
        //  ker [bp]  = 0;
        //  buf [bp++]= stack[sp--];
        //  break;
        //}

        if (byte1 (instr) != next_char) { // continue
      	  // cout << "  " << (char) byte1 (instr) << " != " << (char) next_char
	        //      << " => pc := pc + " << (byte0 (instr)+1) << "\n";
          int skip_byte = byte0(instr);
          if (skip_byte >= 128) { // current instruction is the final instruction
      	    // cout << "  Halt\n";
            ker [bp]  = 0;
            if (org != NULL) org[bp]= from[sp];
            buf [bp++]= stack[sp--];
            break;
          }
          else {
            pc += skip_byte+1;
            continue;
          }
        }

        // cout << "  " << (char) byte1 (instr) << " == "
        //      << (char) next_char << " => ";
        
        if (byte2 (instr) < 128) { // ligature
          // cout << "Ligature ";
          int code= byte2 (instr);
          int a   = code>>2;
          int b   = code&1;        // keep next character
          int c   = (code>>1)&1;   // keep current character
            // cout << "(" << a << "," << b << "," << c << ")\n";
          int from_cur= from[sp], from_next= from[sp-1];
          if (b==0) sp--;
          // (the ligature stands for the current character too, unless it
          // is kept)
          from [sp]  = (c!=0? from_next: from_cur);
          stack [sp++]= byte3 (instr);
          if (c!=0) { from[sp]= from_cur; stack[sp++]= cur_char; }
          sp--;
          while (a>0) {
            ker [bp]  = 0;
            if (org != NULL) org[bp]= from[sp];
            buf [bp++]= stack [sp--];
            a--;
          }
          break;
        }
        
        else { // kerning
          // cout << "Kerning (" << kern  [word1x (instr)] << ")\n";
          ker [bp]  = kern  [word1x (instr)];
          if (org != NULL) org[bp]= from[sp];
          buf [bp++]= stack [sp--];
          break;
        }
      }
    }
    else {
      ker [bp]  = 0;
      if (org != NULL) org[bp]= from[sp];
      buf [bp++]= stack [sp--];
    }
    /***************** end ligature-kerning program ******************/

    if ((bp>=m-2) || (sp>=m-2)) {
      failed_error << "\nString is ";
      for (i=0; i<n; i++) failed_error << (char) s[i];
      failed_error << "\n";
      FAILED ("string too complex for ligature kerning");
    }
  }
  
  m= bp;
  STACK_DELETE_ARRAY (stack);
  STACK_DELETE_ARRAY (from);
}

/******************************************************************************
* Get the individual horzontal offsets of characters
******************************************************************************/

#define conv(x) ((Z32) (((double) (x))*unit))

#define ADVANCE(k)                         \
  x += conv (w(stack[sp--]) + k);          \
  x_bis= x;                                \
  if (pos < n-sp) xpos [pos++] = x;

#define SKIP                               \
  sp--;                                    \
  if (pos < n-sp) {                        \
    x_bis += conv (w(stack[sp+1]));        \
    xpos [pos++] = x_bis;                  \
  }

void
tex_font_metric_rep::get_xpositions (int* s, int n, double unit,
                                     SI* xpos, bool ligf) {
  (void) ligf;
  Z32 x    = 0;
  Z32 x_bis= 0;
  int pos  = 1;

  int m= n + 16;
  STACK_NEW_ARRAY (stack, int, m);
  int bp, sp=0, i;

  for (i=0; i<n; i++) stack[sp++]= s[n-1-i];
  sp--; bp= 0;

  while (sp>=0) {
    int cur_char= stack [sp]& 255;

    /***************** the ligature-kerning program ******************/
    if ((cur_char<((int) bc)) || (cur_char>((int) ec))) { SKIP; }
    else if ((tag (cur_char)==1) && (sp>0)) {
      int next_char= stack [sp-1]& 255;
      int pc= rem (cur_char);
      if (byte0 (lig_kern [pc]) > 128) pc= word1 (lig_kern [pc]);

      while (true) {
	int instr= lig_kern [pc];
	if (byte1 (instr) != next_char) {
	  if (byte0 (instr) >= 128) { ADVANCE (0); break; }
	  pc += byte0 (instr)+1;
	  continue;
	}
	if (byte2 (instr) < 128) {
          if (!ligf) { ADVANCE (0); break; }
	  int code= byte2 (instr);
	  int a   = code>>2;
	  int b   = code&1;        // keep next character
	  int c   = (code>>1)&1;   // keep current character
	  if (b==0) {
      SKIP;
    }
	  stack [sp++]= byte3 (instr);
	  if (c!=0) stack [sp++]= cur_char;
	  SKIP;
	  while (a>0) { ADVANCE (0); a--; }
	  break;
	}
	else { ADVANCE (kern [word1x (instr)]); break; }
      }
    }
    else {
      ADVANCE (0);
    }
    /***************** end ligature-kerning program ******************/

    if ((bp>=m-2) || (sp>=m-2)) {
      failed_error << "\nString is ";
      for (i=0; i<n; i++) failed_error << (char) s[i];
      failed_error << "\n";
      FAILED ("string too complex for ligature kerning");
    }
  }
  STACK_DELETE_ARRAY (stack);
}

#undef SKIP
#undef ADVANCE
#undef unit

/******************************************************************************
* Output of tex_font_metric instances
******************************************************************************/

static const char* HOR_RULE= "---------------------------------------------------------------------------\n";

double
fixed (int i) {
  double x= ((double) i) / ((double) (1<<20));
  int j= (int) (1000*x);
  return ((double) j)*0.001;
}

void
print (tex_font_metric tfm) {
  int i;
  cout << HOR_RULE;
  cout << "name:        " << tfm->res_name << "\n";
  cout << HOR_RULE;
  cout << "checksum:    " << tfm->header[0] << "\n";
  cout << "design size: " << fixed (tfm->header[1]) << "\n";

  cout << HOR_RULE;
  for (i=tfm->bc; i<=((int) tfm->ec); i++) {
    cout << "character ";
    if ((i&127)<32) cout << i << ":\t";
    else cout << ((char) i) << ":\t";
    cout << "w=" << fixed (tfm->w(i)) << ", ";
    cout << "h=" << fixed (tfm->h(i)) << ", ";
    cout << "d=" << fixed (tfm->d(i)) << ", ";
    cout << "i=" << fixed (tfm->i(i));
    switch (tfm->tag (i)) {
    case 1: cout << " [lig " << tfm->rem(i) << "]"; break;
    case 2: cout << " [list " << tfm->rem(i) << "]"; break;
    case 3: cout << " [ext "
		 << (int) tfm->top(i) << ", "
		 << (int) tfm->mid(i) << ", " 
		 << (int) tfm->bot(i) << ", " 
		 << (int) tfm->rep(i) << "]"; break;
    }
    cout << "\n";
  }

  cout << HOR_RULE;
  if (tfm->left!=-1)
    cout << "Left boundary character:  " << tfm->left << "\n";
  if (tfm->right!=-1)
    cout << "Right boundary character: " << tfm->right << "\n";
  if (tfm->left_prog!=-1) 
    cout << "Left boundary program:    " << tfm->left_prog << "\n";
  if (tfm->right_prog!=-1)
    cout << "Right boundary program:   " << tfm->right_prog << "\n";
  if ((tfm->left==-1) && (tfm->right==-1) &&
      (tfm->left_prog==-1) && (tfm->right_prog==-1))
    cout << "No boundary characters or programs\n";

  cout << HOR_RULE;
  cout << "Slope:         " << tfm->slope () << "\n";
  cout << "Space:         " << fixed (tfm->spc ()) << "\n";
  cout << "Space_stretch: " << fixed (tfm->spc_stretch ()) << "\n";
  cout << "Space_shrink:  " << fixed (tfm->spc_shrink ()) << "\n";
  cout << "X height:      " << fixed (tfm->x_height ()) << "\n";
  cout << "Quad space:    " << fixed (tfm->spc_quad ()) << "\n";
  cout << "Extra space:   " << fixed (tfm->spc_extra ()) << "\n";

  cout << HOR_RULE;
  for (i=7; i<((int) tfm->np); i++)
    cout << "Parameter " << i << ": " << fixed (tfm->parameter (i)) << "\n";

  cout << HOR_RULE;
}

/******************************************************************************
* Validation of the loaded data
******************************************************************************/

static bool
valid_lig_kern (tex_font_metric tfm, int pc) {
  if (pc >= ((int) tfm->nl)) return false;
  if (byte0 (tfm->lig_kern [pc]) > 128) pc= word1 (tfm->lig_kern [pc]);
  while (true) {
    if (pc >= ((int) tfm->nl)) return false;
    int instr= tfm->lig_kern [pc];
    if (byte2 (instr) >= 128) {
      if (word1x (instr) >= ((int) tfm->nk)) return false;
    }
    else {
      int op= byte2 (instr);
      if ((op > 7) && (op != 11)) return false;
      if (op == 4) return false;
    }
    if (byte0 (instr) >= 128) return true;
    pc += byte0 (instr) + 1;
  }
}

static bool
valid_tfm (tex_font_metric tfm) {
  int c;
  for (c= tfm->bc; c <= ((int) tfm->ec); c++) {
    int ci= tfm->char_info [c - tfm->bc];
    if ((byte0 (ci) >= ((int) tfm->nw)) || (byte1a (ci) >= ((int) tfm->nh)) ||
        (byte1b (ci) >= ((int) tfm->nd)) || (byte2x (ci) >= ((int) tfm->ni)))
      return false;
    int tg= (ci>>8)&3, rm= ci&255;
    if ((tg == 1) && !valid_lig_kern (tfm, rm)) return false;
    if ((tg == 2) && ((rm < ((int) tfm->bc)) || (rm > ((int) tfm->ec))))
      return false;
    if ((tg == 3) && (rm >= ((int) tfm->ne))) return false;
  }
  return true;
}

static tex_font_metric
invalid_tfm (tex_font_metric tfm, url file_name) {
  std_warning << "Invalid tfm file " << file_name << LF;
  tm_delete (tfm.rep);
  return tex_font_metric ();
}

/******************************************************************************
* Main program for loading
******************************************************************************/

tex_font_metric
load_tfm (url file_name, string family, int size) {
  tex_font_metric tfm=
    tm_new<tex_font_metric_rep> (family * as_string (size) * ".tfm");

  int i= 0;
  string s;
  if (load_string (file_name, s, false) || (N(s) < 24))
    return invalid_tfm (tfm, file_name);
  bench_start ("decode tfm");

  parse (s, i, tfm->lf);
  parse (s, i, tfm->lh);
  parse (s, i, tfm->bc);
  parse (s, i, tfm->ec);
  parse (s, i, tfm->nw);
  parse (s, i, tfm->nh);
  parse (s, i, tfm->nd);
  parse (s, i, tfm->ni);
  parse (s, i, tfm->nl);
  parse (s, i, tfm->nk);
  parse (s, i, tfm->ne);
  parse (s, i, tfm->np);

  if ((tfm->lf-6) !=
      (tfm->lh + (tfm->ec + 1 - tfm->bc) +
       tfm->nw + tfm->nh + tfm->nd + tfm->ni +
       tfm->nl + tfm->nk + tfm->ne + tfm->np) ||
      (4 * ((int) tfm->lf) > N(s)) || (tfm->lh < 2) ||
      (tfm->bc > tfm->ec + 1) || (tfm->ec > 255)) {
    bench_cumul ("decode tfm");
    return invalid_tfm (tfm, file_name);
  }
  
  parse (s, i, tfm->header, tfm->lh);
  parse (s, i, tfm->char_info, tfm->ec+1- tfm->bc);
  parse (s, i, tfm->width, tfm->nw);
  parse (s, i, tfm->height, tfm->nh);
  parse (s, i, tfm->depth, tfm->nd);
  parse (s, i, tfm->italic, tfm->ni);
  parse (s, i, tfm->lig_kern, tfm->nl);
  parse (s, i, tfm->kern, tfm->nk);
  parse (s, i, tfm->exten, tfm->ne);
  parse (s, i, tfm->param, tfm->np);
  if (!valid_tfm (tfm)) {
    bench_cumul ("decode tfm");
    return invalid_tfm (tfm, file_name);
  }
  
  tfm->left= tfm->right= tfm->left_prog= tfm->right_prog= -1;
  if (tfm->nl > 0) {
    int l= tfm->lig_kern [0];
    int r= tfm->lig_kern [tfm->nl- 1];
    if (byte0 (l) == 255) tfm->right= byte1 (l);
    if (byte0 (r) == 255) tfm->left_prog= word1 (r);
  }

  tfm->size= (tfm->header[1] + (1<<19)) >> 20;

  // Fixes for fonts by Dobkin which should be replaced by TeX Gyre fonts
  if (starts (family, "avant-garde-ti") || starts (family, "avant-garde-bi"))
    tfm->param[0]= (int) (0.185339 * ((double) (1<<20)));
  if (starts (family, "bookman-ti") || starts (family, "bookman-bi"))
    tfm->param[0]= (int) (0.176327 * ((double) (1<<20)));
  if (starts (family, "courier-ti") || starts (family, "courier-bi"))
    tfm->param[0]= (int) (0.212557 * ((double) (1<<20)));
  if (starts (family, "helvetica-ti") || starts (family, "helvetica-bi"))
    tfm->param[0]= (int) (0.212557 * ((double) (1<<20)));
  if (starts (family, "nc-schoolbook-ti") || starts (family, "nc-schoolbook-bi"))
    tfm->param[0]= (int) (0.286745 * ((double) (1<<20)));
  if (starts (family, "palatino-ti") || starts (family, "palatino-bi"))
    tfm->param[0]= (int) (0.176327 * ((double) (1<<20)));
  if (starts (family, "palatino-sl") || starts (family, "palatino-bl"))
    tfm->param[0]= (int) (0.167 * ((double) (1<<20)));
  if (starts (family, "times-ti"))
    tfm->param[0]= (int) (0.277325 * ((double) (1<<20)));
  if (starts (family, "times-bi"))
    tfm->param[0]= (int) (0.267949 * ((double) (1<<20)));    
  if (starts (family, "times-sl") || starts (family, "times-bl"))
    tfm->param[0]= (int) (0.167 * ((double) (1<<20)));
  // End fixes

  bench_cumul ("decode tfm");
  return tfm;
}
