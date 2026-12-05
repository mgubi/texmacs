# Settings needed before the common sources and config.h are generated.
if (NOT MSVC OR NOT CMAKE_CXX_COMPILER_ARCHITECTURE_ID STREQUAL "x64")
  message (FATAL_ERROR "WinUI requires an x64 MSVC Windows build")
endif ()
set (WINUI_TEXMACS 1)
set (CONFIG_GUI "WinUI")
set (TeXmacs_GUI_DIRS WinUI)

# The port provides native pictures and uses Windows code-page conversion.
set (USE_MUPDF OFF)
set (USE_RESVG OFF)
set (USE_ICONV 1)
set (CMAKE_DISABLE_FIND_PACKAGE_Iconv ON)
option (USE_GNUTLS "use GnuTLS" OFF)
