/******************************************************************************
* MODULE     : stack_guard.hpp
* DESCRIPTION: How much of the stack of the thread is left
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef STACK_GUARD_H
#define STACK_GUARD_H

// The bytes left on the stack of the calling thread, or -1 when the system
// does not tell. A macro that calls itself (the evaluator and the typesetter
// expand it by recursion) must give an error box before the stack is full, not
// a crash: the recursions of macros stop when less than STACK_MARGIN is left,
// whatever the size of the stack (8 MB on the main thread of macOS and Linux,
// 16 MB with the CMake build for Windows, less in other threads) and the size
// of the frames (about 8 KB for each level of macro in a paragraph: with an
// 8 MB stack, a recursion of 800 levels is typeset; before, one of 1500 was a
// crash).
long stack_remaining ();

#define STACK_MARGIN (1024L * 1024L)

// The depth of the trees which the editor can take: the bridges, the
// typesetter and the paths recurse on the levels of a tree, with up to about
// 2 KB of stack for each (a <with> in a paragraph); 4 KB are counted, of the
// stack which is left (or of 8 MB, if the system does not tell), about 2000
// levels on the main thread. The readers of .tm files (fromtm.cpp) and the
// conversions of Scheme lists to trees (glue.cpp) cut what is deeper, with an
// error "nesting too deep" in its place (#813: deeper, the recursions of C++
// on the tree crashed). Whatever the stack left, TREE_DEPTH_FLOOR levels are
// always taken, so that a shallow tree is whole also when it is made deep in
// a recursion (of Scheme: near the limit of Guile, the stack nearly full cut
// trees 3 levels deep); reading them takes a few hundred bytes for each
#define TREE_DEPTH_FLOOR 64
int tree_max_depth ();

inline bool
stack_nearly_full () {
  long n= stack_remaining ();
  return n >= 0 && n < STACK_MARGIN;
}

// is a level @depth too deep, for a reader whose limit is @max (from
// tree_max_depth)?
inline bool
tree_too_deep (int depth, int max) {
  return depth >= max || (depth >= TREE_DEPTH_FLOOR && stack_nearly_full ());
}

// The Scheme interpreter may have a limit of its own for the stack it shares
// with C++ (Guile 1.8 stops with "Stack overflow" when the stack is deeper
// than its option stack, counted from where Guile started). It then sets this
// hook, which gives the lowest address that a frame may reach for the
// interpreter in the calling thread, or NULL when it has no limit there:
// stack_remaining counts up to it, if it comes first, so that the guards stop
// a recursion of C++ while the Scheme called from it (a message, a macro of
// Scheme) can still run (#813: on Linux the stack is 16 MB, set in main, but
// Guile stopped at 8 MB, in the message of the reader of a deep file)
extern char* (*scheme_stack_low) ();

// The work of a macro. The guards above stop a macro which calls itself
// before the stack is full, but one which calls itself twice, as
// <assign|d|<macro|x|<d|<arg|x>><d|<arg|x>>>>, is stopped at each of its
// 2^800 branches: its expansion took all the memory (#813, item 3). The
// evaluator (exec_compound) and the typesetter (concat_macro.cpp,
// bridge_compound.cpp, lazy_typeset.cpp) count the recursive applications of
// a macro: those made in its body, also through other macros, not in its
// arguments (see macro_in_frames in env.hpp). Each application which is not
// recursive (a use of the macro in the document, or in the argument of
// another use) has a count of its own, for the recursive applications in it:
// past MACRO_WORK_BUDGET, the macro gives an error, and the applications
// counted there, which are under way, drop what they made and give the error
// too, so that one error is left in place of the application which is not
// recursive (in the evaluator and in a line; blocks, bridges and lazy boxes,
// keep what they made). A macro which calls itself once is stopped by the guards of the
// stack or, where the stack lets it go deeper, at the application which
// passes the budget while none of the count has ended (the recursive
// applications under way, counted in the same way, are all those counted): an
// error "macro nesting too deep" in both cases, at that application only (the
// applications around it keep what they made, as when the guards stop them),
// and the budget is not spent. Before, the error there was "macro expansion
// too large", so that it depended on the stack and on the frames of the
// compiler (in the evaluator, about 3500 levels on macOS, where the guards
// count 8 MB, but more than 20000 in the CI on Linux under s7 and on Windows,
// with 16 MB, or 11.4 MB under Guile, and the frames of GCC). The error is
// thus the same on every system for such a chain, and for a macro whose work
// passes the budget even when each of its chains is stopped by the guards, as
// one which doubles ("macro expansion too large"). Other macros which call
// themselves several times may still give either, depending on whether the
// guards or the budget stop them first: one with a chain which never ends,
// before or after an application of the count which ends (as <l|a>, with
// <assign|l|<macro|x|<if|<equal|<arg|x>|a>|<concat|<l|b>|<l|c>>|<l|<arg|x>>>>>).
// In the documents of the tests and all the documentation, at most 47
// applications of a macro are recursive. A macro which doubles spends the
// budget in about 0.05 s and 50 MB. An application as a block (a bridge,
// about 40 KB) counts as MACRO_WORK_BLOCK, for the budget and for the depth.
#define MACRO_WORK_BUDGET 20000L
#define MACRO_WORK_BLOCK 16
// A count starts again where a macro is used in the argument of an
// application, and that argument may be expanded at each level of a
// recursion: <l|<l|a>>, with <assign|l|<macro|x|<concat|<arg|x>|<l|<arg|x>>>>>,
// made a new chain of l (stopped by the guards of the stack) at each of the
// thousands of levels of the first one, and took 80 s (#1084; as much with
// <l|<m|a>>, m another macro which calls itself, or <l|<v>> with v a macro
// whose body is <l|a>). A count started while more than MACRO_FREE_LEVELS
// recursive applications are under way charges each of its recursive
// applications, as its depth in its count (with the weights above), to a
// meter which is emptied when the recursion is back to MACRO_FREE_LEVELS:
// an argument passed down a chain is looked for through all its frames, at
// each level (Typeset/Env/env_exec.cpp exec_arg, concat_macro.cpp
// typeset_argument), so that the work of a chain grows as the square of its
// depth. Past MACRO_NESTED_BUDGET, the recursive applications are spent
// until the recursion is back to MACRO_FREE_LEVELS ("macro expansion too
// large" in place of the outermost of them); what follows is typeset. The
// uses at the first levels of a recursion (in the content of a macro which
// calls itself once, to fill in a default) are free, whatever their
// number. (Uses could not be told apart by their trees: the typesetter
// copies the bodies of macros, and distinct uses of a macro share its
// body.) A loop in a loop, <rep|n|<rep|m|x>>, costs about n m^2 / 2: it is
// cut from n = m = 125 or so (300 by 11 is whole). The first chains, at the
// free levels, are not counted: in the typesetter, where they are kept (a
// footnote, a block whose argument is in a line), they may still take
// minutes and gigabytes (the lookup above, and the markers it leaves for
// each frame, #1084 item 2).
#define MACRO_FREE_LEVELS 1
#define MACRO_NESTED_BUDGET 1.0e6

// enter the application of the macro @key (its tree), which counts @weight
// if it is @recursive (set to false if it gets a count of its own); @count
// is set to the count it belongs to, @deep says if the application is
// past the budget in a chain (see above: it gives "macro nesting too deep"),
// and the result says if that count is past the budget otherwise
bool macro_work_enter (const void* key, int weight, bool& recursive,
                       int& count, bool& deep);
// has the count @count of the macro @key, being applied, been spent?
bool macro_work_is_spent (const void* key, int count);
// leave the application of @key entered with @weight
void macro_work_leave (const void* key, int weight, bool recursive);

struct macro_work_scope {
  const void* key;  // the macro applied, or nullptr
  int  weight;      // what the application counts
  bool recursive;   // is the application recursive?
  int  count;       // the count to which the application belongs
  bool deep;        // do the recursive applications nest too deep?
  bool over;        // is this application past the budget?
  inline macro_work_scope (const void* key2, int weight2, bool recursive2):
    key (key2), weight (weight2), recursive (recursive2), count (0),
    deep (false),
    over (key2 != nullptr &&
          macro_work_enter (key2, weight2, recursive, count, deep)) {}
  // has the budget of this application been spent, here or within?
  inline bool spent () {
    return key != nullptr && macro_work_is_spent (key, count); }
  inline ~macro_work_scope () {
    if (key != nullptr) macro_work_leave (key, weight, recursive); }
};

#endif // STACK_GUARD_H
