/******************************************************************************
* MSVC precompiled definitions for the portable editor sources.
* Copyright (C) 2026 TeXmacs Upsilon contributors
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "config.h"
#include <stdio.h>
#include <process.h>
#define popen  _popen
#define pclose _pclose

// windows64_server_log.cpp imports the SDK in its own namespace.
#ifndef TEXMACS_MSVC_NO_EARLY_WINDOWS
#include <windows.h>
#include <shellapi.h>
#endif

// TeXmacs also defines MENU_EVENT in gui.hpp.
#undef MENU_EVENT

#ifdef TEXMACS_MSVC_RENAME_FAR
#undef far
#undef near
#endif
#ifdef TEXMACS_MSVC_DROP_STDCALL
#define __stdcall
#endif

#ifdef TEXMACS_MSVC_FT_CONST_NAMES
#include <ft2build.h>
#include FT_FREETYPE_H
static inline FT_UInt texmacs_ft_name_index (FT_Face face, const FT_String* name) {
  return FT_Get_Name_Index (face, const_cast<FT_String*> (name));
}
#define FT_Get_Name_Index texmacs_ft_name_index
#endif

#define _USE_MATH_DEFINES
#include <math.h>
#define __attribute__(x)
#define fseeko64 _fseeki64
#define ftello64 _ftelli64
#define fseeko _fseeki64
#define ftello _ftelli64

#include <sys/types.h>
