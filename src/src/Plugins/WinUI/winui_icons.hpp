/******************************************************************************
* MODULE     : winui_icons.hpp
* DESCRIPTION: the icons of the interface, as pictures of TeXmacs
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef WINUI_ICONS_HPP
#define WINUI_ICONS_HPP

#include "config.h"

#if defined (WINUI_TEXMACS)

#include "picture.hpp"
#include "url.hpp"

// Menus can supply legacy XPM names even for the current vector icon sets.
picture winui_load_xpm (url file_name);
picture winui_icon_pixels (url name, picture logical, int width, int height);
class renderer_rep;
class widget;
struct winui_toolbar_bitmap;
winui_toolbar_bitmap winui_widget_icon (widget label, unsigned dpi, bool dark= false);
void winui_draw_xpm (renderer_rep* ren, url name, picture logical, SI x, SI y);
bool winui_image_size (url u, int& w, int& h, bool points);
bool winui_image_to_png (url u, url dest, int w, int h);
bool winui_save_picture (url dest, picture p);

#endif // WINUI_TEXMACS
#endif // WINUI_ICONS_HPP
