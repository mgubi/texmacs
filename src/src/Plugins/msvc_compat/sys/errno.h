/******************************************************************************
* MODULE     : sys/errno.h   (MSVC compatibility shim)
* DESCRIPTION: errno.h lives in the CRT root on Windows
******************************************************************************/
#ifndef TEXMACS_MSVC_SYS_ERRNO_H
#define TEXMACS_MSVC_SYS_ERRNO_H
#ifdef _MSC_VER
#include <errno.h>
#endif
#endif
