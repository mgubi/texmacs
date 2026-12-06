/******************************************************************************
* MODULE     : force_include.h
* DESCRIPTION: the macros every MSVC unit of TeXmacs is compiled with, which
*              must be in force before the first Windows header (/FI of cl)
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
******************************************************************************/

#ifndef TEXMACS_MSVC_FORCE_INCLUDE_H
#define TEXMACS_MSVC_FORCE_INCLUDE_H

/* Windows defines min and max as macros, which the inline min and max of
 * Kernel/Abstractions/basic.hpp cannot then be; NOMINMAX suppresses them. */
#ifndef NOMINMAX
#define NOMINMAX
#endif

/* The Windows headers come in smaller when not needed whole; the platform
 * layer of TeXmacs asks for it itself, and so does this. */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif

/* The sources are UTF-8 (the messages and the comments of TeXmacs): MSVC
 * would else read them in the ANSI code page of the build machine. */
#ifndef _CRT_SECURE_NO_WARNINGS
#define _CRT_SECURE_NO_WARNINGS
#endif

#ifndef UNICODE
#define UNICODE
#endif
#ifndef _UNICODE
#define _UNICODE
#endif

/* The Windows API level (Windows 10), which a source including a Windows
 * SDK header on its own (System/Language/locale.cpp) needs for the target
 * architecture of winnt.h to be decided. */
/* The target architecture: <winnt.h> of the Windows SDK decides it from
 * these, which the compiler sets for MinGW but MSVC leaves to /D _AMD64_
 * (a source that includes a Windows header before cl's own defaults). */
#if defined(_M_X64) && !defined(_AMD64_)
#define _AMD64_
#endif
#if defined(_M_IX86) && !defined(_X86_)
#define _X86_
#endif

/* popen and pclose: the CRT names them _popen and _pclose */
/* config.h first: some headers (System/Link/tm_sockets.hpp) test OS_MINGW
 * at the top of the file, before any source has included config.h */
/* TeXmacs is a MinGW build on Windows, and a few sources test the compiler
 * directly (System/Link/socket_contact.cpp: #ifndef __MINGW32__): with MSVC
 * the Windows branch of those sources is the one to take. */
#if defined(_MSC_VER) && !defined(__MINGW32__)
#define __MINGW32__ 1
#endif

/* Windows declares the user32 mouse_event (a function), and TeXmacs has a
 * type of that name (Plugins/Widkit/Event/basic_event.hpp: EVENT(mouse_event)):
 * the Windows header is read first, and the name it declares is then hidden
 * (see the bottom of this file).  The same for the console input names of
 * wincontypes.h, which clash with the event codes of the GUI. */

#include "config.h"

#include <stdio.h>
#ifndef popen
#define popen _popen
#endif
#ifndef pclose
#define pclose _pclose
#endif

#ifndef WINVER
#define WINVER 0x0A00
#endif
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0A00
#endif
#ifndef NTDDI_VERSION
#define NTDDI_VERSION 0x0A000000
#endif

/* NOTE: off_t is NOT defined here: the CRT's <sys/stat.h> and <sys/types.h>
 * spell their fields with _off_t under the guard _OFF_T_DEFINED, and a
 * definition of off_t before them would leave those fields without a type.
 * The POSIX name is added after the CRT headers instead, in sys/types.h. */

/* The Windows headers are read here, once, and then their input names are
 * hidden: TeXmacs (Plugins/Widkit/Event) has event names of its own, and its
 * struct mouse_event_rep of basic_event.hpp would collide with the user32
 * function of that name.  A source which includes <windows.h> later finds
 * the include guard set, so the names stay hidden. */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
/* The Windows headers are read here for the units which need them early (the
 * ones which use HANDLE, HRESULT, ... without including windows.h).  A unit
 * which includes windows.h inside a namespace of its own -- the wlog of
 * Plugins/Windows64/windows64_server_log.cpp -- asks for the opposite, and
 * its include guard would leave that namespace empty: TEXMACS_MSVC_NO_EARLY_WINDOWS
 * is what it defines. */
#ifndef TEXMACS_MSVC_NO_EARLY_WINDOWS
#include <windows.h>
#include <shellapi.h>
#endif

/* The function declarations of the Windows headers cannot be taken back;
 * but a source which writes mouse_event (the struct of
 * Plugins/Widkit/Event/basic_event.hpp: EVENT(mouse_event)) can be made to
 * write another name, which is what an object-like macro does.  The Windows
 * declarations keep their own name and stay unused.
 *
 * The names are renamed only for the units which need it
 * (TEXMACS_WINDOWS_EVENT_NAMES_HIDDEN, /D on the GUI units): a unit which
 * CALLS the user32 mouse_event, or uses the name for anything else, keeps
 * the Windows meaning. */
/* (the scope is the whole build: the Edit layer, which includes gui.hpp,
 * includes Widkit/Event/basic_event.hpp as well, and the names clash there
 * too.  A unit which needs the user32 mouse_event itself says
 * TEXMACS_NO_EVENT_RENAME.) */
#if !defined(TEXMACS_NO_EVENT_RENAME)
#define mouse_event   tm_wk_mouse_event
#define MOUSE_EVENT   tm_wk_MOUSE_EVENT
#define MENU_EVENT    tm_wk_MENU_EVENT
#define KEY_EVENT     tm_wk_KEY_EVENT
#define FOCUS_EVENT   tm_wk_FOCUS_EVENT
#endif

/* Variable length arrays: Kernel/Abstractions/basic.hpp writes a VLA for
 * STACK_NEW_ARRAY unless the compiler is one of those which does not have
 * them (__SUNPRO_CC, __clang__), and takes the heap then.  MSVC has none
 * either, and __SUNPRO_CC is the one of those two which nothing else of
 * TeXmacs looks at, so it says so before basic.hpp is read. */
#if defined(_MSC_VER) && !defined(__SUNPRO_CC)
#define __SUNPRO_CC 0x5150
#endif

/* far, near and huge: the segment modifiers of 16-bit MSVC are keywords of
 * MSVC still (Lexical conventions, the Microsoft-specific keywords), and
 * TeXmacs has variables of those names (Texmacs/Window/tm_frame.cpp:
 * double far).  A file which uses them as identifiers has them renamed
 * before it is read. */
/* _Noreturn (C11, and what s7.c uses for its no_return with _MSC_VER) is
 * not a keyword of MSVC's C compiler: the MSVC spelling is __declspec. */
#if defined(_MSC_VER) && !defined(_Noreturn)
#define _Noreturn __declspec(noreturn)
#endif

/* The data model: x64 Windows is LLP64, not LP64, and __LP64__ is not
 * defined by MSVC.  s7.c (Scheme/S7) tests !defined(__LP64__) to decide
 * whether pointers are 32 bits, so it must be told the pointer size here;
 * with 64-bit pointers this is what the test expects of a 64-bit build. */
#if defined(_M_X64) || defined(_M_ARM64)
#ifndef __LP64__
#define __LP64__ 1
#endif
#endif

/* _P_NOWAIT and the other modes of _spawnv: <process.h>, which the CRT has */
#include <process.h>
#if !defined(_P_NOWAIT) && defined(_P_NOWAIT)
#endif

/* s7.c (Scheme/S7) writes its pointer size as the C names true and false,
 * which #if reads as constants only with C++ or C23: MSVC's C reads them as
 * identifiers (C1017).  The values are the ones POINTER_32 has in a 64-bit
 * build, and S7_DEBUGGING is off by default. */
#define POINTER_32 0
#ifndef S7_DEBUGGING
#define S7_DEBUGGING 0
#endif

/* __stdcall unsigned bkgread (Plugins/Windows64/windows64_spawn.hpp) puts the
 * calling convention before the return type: MinGW reads it, MSVC does not
 * (C2062).  With the 64-bit ABI all calling conventions are the same, so it
 * can be dropped for the sources which use it that way. */
#if defined(TEXMACS_MSVC_DROP_STDCALL)
#define __stdcall
#endif


/* M_PI and the other constants of <math.h>: the CRT has them only when
 * _USE_MATH_DEFINES is set before the first include of <math.h> */
#ifndef _USE_MATH_DEFINES
#define _USE_MATH_DEFINES
#endif
#include <math.h>

/* __attribute__((unused)) is a GCC extension which MSVC does not read
 * (Plugins/Pdf/PDFWriter/SafeBufferMacrosDefs.h writes it on a function
 * declaration).  As an object-like macro of the empty text, the attribute
 * disappears from the source the compiler sees, which is what it means for a
 * compiler which has no such warning. */
#if defined(_MSC_VER)
/* __attribute__((unused)) -> nothing (the argument of the macro) */
#define __attribute__(x)
#define TEXMACS_ATTRIBUTE_UNUSED 1
#endif

/* fseeko64 and ftello64 are the MinGW names of the 64-bit seek and tell
 * (Plugins/Pdf/PDFWriter); the CRT names them _fseeki64 and _ftelli64, and
 * the types they take in the callers, off_t, are long there. */
#include <stdio.h>
#ifndef fseeko64
#define fseeko64 _fseeki64
#endif
#ifndef ftello64
#define ftello64 _ftelli64
#endif
#ifndef fseeko
#define fseeko _fseeki64
#endif
#ifndef ftello
#define ftello _ftelli64
#endif

/* the portability headers of the port: the sources of TeXmacs include
 * <dirent.h>, <poll.h> and the like, which Windows does not have */
/*
 * sys/types.h comes first: ssize_t and pid_t are defined there, and a header
 * which is included by name (Windows64/windows64_system.hpp uses ssize_t in
 * the declarations of its first screenful) does not have <sys/types.h> in its
 * own includes.  The header of the port sets the include guard of the CRT one,
 * so it is also the one the sources get when they ask for it.
 */
#include "sys/types.h"

#include "dirent.h"

#include "late_typedefs.h"

#endif /* TEXMACS_MSVC_FORCE_INCLUDE_H */
