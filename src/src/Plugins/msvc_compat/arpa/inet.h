/******************************************************************************
* MODULE     : arpa/inet.h   (MSVC compatibility shim)
* DESCRIPTION: <arpa/inet.h> is POSIX.  On Windows the inet calls come from
*              winsock2.h and ws2tcpip.h, which System/Link/tm_sockets.hpp
*              includes inside namespace wsoc: including them here first
*              would leave that namespace empty.
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
******************************************************************************/

#ifndef TEXMACS_MSVC_ARPA_INET_H
#define TEXMACS_MSVC_ARPA_INET_H

#ifdef _MSC_VER
/* deliberately empty: see the note above */
#endif

#endif /* TEXMACS_MSVC_ARPA_INET_H */
