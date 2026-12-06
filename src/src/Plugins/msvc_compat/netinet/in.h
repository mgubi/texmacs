/******************************************************************************
* MODULE     : netinet/in.h   (MSVC compatibility shim)
* DESCRIPTION: <netinet/in.h> is POSIX.  On Windows the sockets come from
*              winsock2.h and ws2tcpip.h, which System/Link/tm_sockets.hpp
*              includes inside namespace wsoc: including them here first
*              would leave that namespace empty (and the SOCKADDR_IN of
*              tm_sockets.hpp would then name nothing).
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
******************************************************************************/

#ifndef TEXMACS_MSVC_NETINET_IN_H
#define TEXMACS_MSVC_NETINET_IN_H

#ifdef _MSC_VER
/* deliberately empty: see the note above */
#endif

#endif /* TEXMACS_MSVC_NETINET_IN_H */
