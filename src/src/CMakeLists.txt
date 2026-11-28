### --------------------------------------------------------------------
### TeXmacs source build
### --------------------------------------------------------------------

# Shared body of TeXmacs object files
add_library (texmacs_body OBJECT ${TeXmacs_All_SRCS})

# ---------------------------------------------------------------------------
# The two defines which a few files need, and which only those files get
#
# Each one is a difference between the sources of TeXmacs and what MSVC
# provides; force_include.h has the other side of each (the comment of the
# block there says what it does).
#
# Two others which the port needed at first are gone with the older packages
# of the dependencies: the const names of FreeType 2.8 (a wrapper in
# force_include.h) and the two CID functions which that library no longer
# exported (Plugins/msvc_compat/msvc_freetype_cid_stub.cpp).  FreeType 2.15,
# which is the one of vcpkg, has both.
# ----------------------------------------------------------------------------

if (MSVC)
  # this one includes windows.h inside a namespace of its own (wlog): the
  # include guard of <windows.h> would leave that namespace empty, because
  # force_include.h has already read it
  set_source_files_properties (${CMAKE_CURRENT_SOURCE_DIR}/Plugins/Windows64/windows64_server_log.cpp
    PROPERTIES COMPILE_DEFINITIONS TEXMACS_MSVC_NO_EARLY_WINDOWS)

  # the sources of the plugin write __stdcall before the return type (a form
  # which cl takes only as unsigned __stdcall f()), and on a build of 64 bits
  # the calling convention is the one of the platform: force_include.h removes
  # the keyword
  set_source_files_properties (
    ${CMAKE_CURRENT_SOURCE_DIR}/Plugins/Windows64/windows64_encoding.cpp
    ${CMAKE_CURRENT_SOURCE_DIR}/Plugins/Windows64/windows64_spawn.cpp
    ${CMAKE_CURRENT_SOURCE_DIR}/Plugins/Windows64/windows64_stacktrace.cpp
    ${CMAKE_CURRENT_SOURCE_DIR}/Plugins/Windows64/windows64_system.cpp
    PROPERTIES COMPILE_DEFINITIONS TEXMACS_MSVC_DROP_STDCALL)
endif ()

add_dependencies (texmacs_body git_revision)

target_include_directories (texmacs_body PUBLIC
  ${TeXmacs_Include_Dirs}
)

# the C units of tree-sitter (see CMakeLists.txt)
set_source_files_properties (
  "${TEXMACS_SOURCE_DIR}/src/Plugins/TreeSitter/tree_sitter_lib.c"
  "${TEXMACS_SOURCE_DIR}/src/Plugins/TreeSitter/ts_dynamic.c"
  "${TEXMACS_SOURCE_DIR}/src/Plugins/TreeSitter/ts_xz.c"
  PROPERTIES INCLUDE_DIRECTORIES
  "${TEXMACS_SOURCE_DIR}/src/Plugins/TreeSitter/tree-sitter/include;${TEXMACS_SOURCE_DIR}/src/Plugins/TreeSitter/tree-sitter/src")

target_compile_options (texmacs_body PRIVATE
  ${TEXMACS_PREINCLUDE_CONFIG}
  ${TEXMACS_PREINCLUDE_COMPAT}
)

target_link_libraries (texmacs_body PUBLIC
  ${TeXmacs_Libraries}
)

if (QTTEXMACS)
  set_target_properties (texmacs_body PROPERTIES AUTOMOC ON)
endif ()

# the objects of the executables: those of the sources in C++20 (the Vue
# GUI) are compiled apart
set (TEXMACS_OBJECTS $<TARGET_OBJECTS:texmacs_body>)
if (TeXmacs_CXX20_SRCS)
  add_library (texmacs_cxx20 OBJECT ${TeXmacs_CXX20_SRCS})
  target_include_directories (texmacs_cxx20 PUBLIC ${TeXmacs_Include_Dirs})
  target_compile_options (texmacs_cxx20 PRIVATE
    ${TEXMACS_PREINCLUDE_CONFIG} ${TEXMACS_PREINCLUDE_COMPAT})
  set_target_properties (texmacs_cxx20 PROPERTIES CXX_STANDARD 20)
  list (APPEND TEXMACS_OBJECTS $<TARGET_OBJECTS:texmacs_cxx20>)
endif ()

if (WIN32)
  set_source_files_properties (
    "${TEXMACS_SOURCE_DIR}/packages/windows/resource.rc"
    PROPERTIES COMPILE_FLAGS "-I\"${TEXMACS_SOURCE_DIR}/packages/windows\""
  )

  if (CMAKE_SIZEOF_VOID_P EQUAL 8)
    set (TEXMACS_ENTRYPOINT_SRC "${TEXMACS_SOURCE_DIR}/src/Plugins/Windows64/windows64_entrypoint.cpp")
  else ()
    set (TEXMACS_ENTRYPOINT_SRC "${TEXMACS_SOURCE_DIR}/src/Plugins/Windows/windows32_entrypoint.cpp")
  endif ()

  set (TEXMACS_RC_SRC "${TEXMACS_SOURCE_DIR}/packages/windows/resource.rc")

  # texmacs.exe
  add_executable (texmacs WIN32
    ${TEXMACS_OBJECTS}
    ${TEXMACS_ENTRYPOINT_SRC}
    ${TEXMACS_RC_SRC}
  )

  target_include_directories (texmacs PRIVATE ${TeXmacs_Include_Dirs})
  target_compile_options (texmacs PRIVATE
    ${TEXMACS_PREINCLUDE_CONFIG}
    ${TEXMACS_PREINCLUDE_COMPAT}
    -UQT_NEEDS_QMAIN
  )
  target_link_libraries (texmacs PRIVATE ${TeXmacs_Libraries})
  target_link_options (texmacs PRIVATE "-Wl,--stack,16777216")

  # texmacs-open.exe
  add_executable (texmacs-open WIN32
    ${TEXMACS_OBJECTS}
    "${TEXMACS_SOURCE_DIR}/src/Launcher/texmacs_open_main.cpp"
    ${TEXMACS_RC_SRC}
  )

  target_include_directories (texmacs-open PRIVATE ${TeXmacs_Include_Dirs})
  target_compile_options (texmacs-open PRIVATE
    ${TEXMACS_PREINCLUDE_CONFIG}
    ${TEXMACS_PREINCLUDE_COMPAT}
    -UQT_NEEDS_QMAIN
  )
  target_link_libraries (texmacs-open PRIVATE ${TeXmacs_Libraries})
  target_link_options (texmacs-open PRIVATE "-Wl,--stack,16777216")

  set_target_properties (texmacs texmacs-open PROPERTIES
    QT_NO_ENTRYPOINT TRUE
    RUNTIME_OUTPUT_DIRECTORY "${TEXMACS_TARGET_DIR}/bin"
    PDB_OUTPUT_DIRECTORY "${TEXMACS_TARGET_DIR}/bin"
  )

  if (TARGET deploy_texmacs_to_build)
    add_dependencies (texmacs deploy_texmacs_to_build)
    add_dependencies (texmacs-open deploy_texmacs_to_build)
  endif ()

  if (IS_IN_SOURCE_BUILD)
    add_custom_command (TARGET texmacs POST_BUILD
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs>"
        "${TEXMACS_TARGET_DIR}/bin/texmacs.bin"
      COMMENT "Copying texmacs.exe -> texmacs.bin in TeXmacs/bin"
    )

    add_custom_command (TARGET texmacs-open POST_BUILD
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs-open>"
        "${TEXMACS_TARGET_DIR}/bin/texmacs-open.bin"
      COMMENT "Copying texmacs-open.exe -> texmacs-open.bin in TeXmacs/bin"
    )
  else ()
    add_custom_command (TARGET texmacs POST_BUILD
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs>"
        "${CMAKE_BINARY_DIR}/TeXmacs/bin/texmacs.bin"
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs>"
        "${CMAKE_BINARY_DIR}/texmacs.exe"
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs>"
        "${CMAKE_BINARY_DIR}/bin/texmacs.exe"
      COMMENT "Copying texmacs.exe -> texmacs.bin in build/TeXmacs/bin and build/texmacs.exe"
    )

    add_custom_command (TARGET texmacs-open POST_BUILD
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs-open>"
        "${CMAKE_BINARY_DIR}/TeXmacs/bin/texmacs-open.bin"
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs-open>"
        "${CMAKE_BINARY_DIR}/texmacs-open.exe"
      COMMAND ${CMAKE_COMMAND} -E copy_if_different
        "$<TARGET_FILE:texmacs-open>"
        "${CMAKE_BINARY_DIR}/bin/texmacs-open.exe"
      COMMENT "Copying texmacs-open.exe -> texmacs-open.bin in build/TeXmacs/bin and build/texmacs-open.exe"
    )
  endif ()

  install (TARGETS texmacs texmacs-open DESTINATION ${CMAKE_INSTALL_PREFIX}/bin)

elseif (APPLE AND QTTEXMACS)
  set (TeXmacs_binary_name "TeXmacs")
  add_executable (${TeXmacs_binary_name} MACOSX_BUNDLE
    ${TEXMACS_OBJECTS}
    "${TEXMACS_SOURCE_DIR}/src/Plugins/Unix/unix_entrypoint.cpp"
  )
  target_include_directories (${TeXmacs_binary_name} PRIVATE ${TeXmacs_Include_Dirs})
  target_compile_options (${TeXmacs_binary_name} PRIVATE
    ${TEXMACS_PREINCLUDE_CONFIG}
    ${TEXMACS_PREINCLUDE_COMPAT}
  )
  target_link_libraries (${TeXmacs_binary_name} PRIVATE ${TeXmacs_Libraries})
  set_target_properties (${TeXmacs_binary_name} PROPERTIES
    MACOSX_BUNDLE TRUE
    MACOSX_BUNDLE_INFO_PLIST ${TEXMACS_SOURCE_DIR}/packages/macos/Info.plist.in
    DEBUG_OUTPUT_NAME ${TeXmacs_binary_name}${EXE_DEBUG_EXTENSION}
    RELEASE_OUTPUT_NAME ${TeXmacs_binary_name}
    RUNTIME_OUTPUT_DIRECTORY ${TEXMACS_BINARY_DIR}
  )
  # CFBundleVersion with the git commit, the hash (#753)
  add_custom_command (TARGET ${TeXmacs_binary_name} POST_BUILD
    COMMAND sh ${TEXMACS_SOURCE_DIR}/packages/macos/set-bundle-revision.sh
      "$<TARGET_BUNDLE_CONTENT_DIR:${TeXmacs_binary_name}>/Info.plist"
      ${TEXMACS_SOURCE_DIR}
    VERBATIM)
else ()
  # also the other GUIs on macOS: TeXmacs/bin/texmacs.bin, run by the
  # script TeXmacs/bin/texmacs, as on the other Unix systems
  set (TeXmacs_binary_name "texmacs.bin")
  add_executable (${TeXmacs_binary_name}
    ${TEXMACS_OBJECTS}
    "${TEXMACS_SOURCE_DIR}/src/Plugins/Unix/unix_entrypoint.cpp"
  )
  target_include_directories (${TeXmacs_binary_name} PRIVATE ${TeXmacs_Include_Dirs})
  target_compile_options (${TeXmacs_binary_name} PRIVATE
    ${TEXMACS_PREINCLUDE_CONFIG}
    ${TEXMACS_PREINCLUDE_COMPAT}
  )
  target_link_libraries (${TeXmacs_binary_name} PRIVATE ${TeXmacs_Libraries})
  set_target_properties (${TeXmacs_binary_name} PROPERTIES
    RUNTIME_OUTPUT_DIRECTORY "${TEXMACS_TARGET_DIR}/bin"
  )
  install (TARGETS ${TeXmacs_binary_name} DESTINATION ${tmbin}/bin)
endif ()
