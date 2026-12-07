/******************************************************************************
* MODULE     : android_file_watch.cpp
* DESCRIPTION: no watch of the files on Android (Scheme polls them)
* COPYRIGHT  : (C) 2026  the TeXmacs team
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "file_watch.hpp"

file_watch_backend*
make_os_file_watch_backend () {
  return NULL;
}
