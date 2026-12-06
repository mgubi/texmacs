/******************************************************************************
* MODULE     : sys/socket.h   (MSVC compatibility shim)
* DESCRIPTION: <sys/socket.h> is POSIX.  On Windows the sockets come from
*              winsock2.h and ws2tcpip.h, which System/Link/tm_sockets.hpp
*              includes inside namespace wsoc: including them here first
*              would leave that namespace empty.
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_SOCKET_H
#define TEXMACS_MSVC_SYS_SOCKET_H

#ifdef _MSC_VER
/* deliberately empty: see the note above */
#endif

#endif /* TEXMACS_MSVC_SYS_SOCKET_H */
