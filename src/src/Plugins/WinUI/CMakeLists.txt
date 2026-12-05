# Native WinUI 3 desktop editor. The editor core and the WinRT projection
# use different header environments (in particular, both define FAILED).
set (tm "${TEXMACS_SOURCE_DIR}/src")
set (port "${CMAKE_CURRENT_SOURCE_DIR}")
set (compat "${port}/msvc_compat")
set (CMAKE_C_STANDARD 11)
set (CMAKE_CXX_STANDARD 20)
set (WINUI_FOUNDATION "" CACHE PATH "Extracted Microsoft.WindowsAppSDK.Foundation package")
set (WINUI_INTERACTIVE "" CACHE PATH "Extracted Microsoft.WindowsAppSDK.InteractiveExperiences package")
set (WINUI_XAML "" CACHE PATH "Extracted Microsoft.WindowsAppSDK.WinUI package")
set (WINUI_WEBVIEW2 "" CACHE FILEPATH "Microsoft.Web.WebView2.Core.winmd from the WebView2 NuGet package")
if (NOT EXISTS "${WINUI_WEBVIEW2}")
  message (FATAL_ERROR "Set WINUI_WEBVIEW2 to the WebView2 SDK's lib/Microsoft.Web.WebView2.Core.winmd")
endif ()
foreach (dir WINUI_FOUNDATION WINUI_INTERACTIVE WINUI_XAML)
  if (NOT IS_DIRECTORY "${${dir}}/metadata")
    message (FATAL_ERROR "Set -D${dir}=<extracted Windows App SDK package directory>")
  endif ()
endforeach ()

file (TO_CMAKE_PATH "$ENV{WindowsSdkDir}" sdk)
string (REGEX REPLACE "[/\\\\]+$" "" sdk_version "$ENV{WindowsSDKVersion}")
find_program (cppwinrt cppwinrt HINTS "${sdk}/bin/${sdk_version}/x64" REQUIRED)
file (GLOB metadata "${WINUI_XAML}/metadata/*.winmd"
  "${WINUI_INTERACTIVE}/metadata/10.0.17763.0/*.winmd"
  "${WINUI_FOUNDATION}/metadata/*.winmd")
list (APPEND metadata "${WINUI_WEBVIEW2}")
set (projections "${CMAKE_CURRENT_BINARY_DIR}/generated")
set (inputs "")
foreach (file IN LISTS metadata)
  list (APPEND inputs -in "${file}")
endforeach ()
add_custom_command (OUTPUT "${projections}/winui.stamp"
  COMMAND "${cppwinrt}" ${inputs} -ref "${sdk}/UnionMetadata/${sdk_version}/Windows.winmd" -out "${projections}"
  COMMAND ${CMAKE_COMMAND} -E touch "${projections}/winui.stamp"
  DEPENDS ${metadata} VERBATIM)
add_custom_target (winui_projection DEPENDS "${projections}/winui.stamp")

list (APPEND TeXmacs_All_SRCS "${compat}/msvc_compat_iconv.cpp")
add_library (texmacs_body OBJECT ${TeXmacs_All_SRCS})
add_dependencies (texmacs_body git_revision)
set (winui_defines NOMINMAX WIN32_LEAN_AND_MEAN UNICODE _UNICODE
  _CRT_SECURE_NO_WARNINGS WINVER=0x0A00 _WIN32_WINNT=0x0A00)
target_compile_definitions (texmacs_body PRIVATE ${winui_defines} __MINGW32__)
set_source_files_properties ("${tm}/Scheme/S7/s7.c"
  PROPERTIES COMPILE_DEFINITIONS "POINTER_32=0")
target_compile_options (texmacs_body PRIVATE /utf-8 /bigobj
  "$<$<COMPILE_LANGUAGE:CXX>:/FI${compat}/force_include.h>")
target_include_directories (texmacs_body PRIVATE ${compat} ${TeXmacs_Include_Dirs}
  "${tm}/Plugins/TreeSitter/tree-sitter/include" "${tm}/Plugins/TreeSitter/tree-sitter/src")
target_link_libraries (texmacs_body PRIVATE Freetype::Freetype PNG::PNG ZLIB::ZLIB)
set_source_files_properties ("${tm}/Plugins/Freetype/free_type.cpp"
  PROPERTIES COMPILE_DEFINITIONS TEXMACS_MSVC_FT_CONST_NAMES)
set_source_files_properties ("${tm}/Texmacs/Window/tm_frame.cpp"
  PROPERTIES COMPILE_DEFINITIONS TEXMACS_MSVC_RENAME_FAR)
set_source_files_properties ("${tm}/Plugins/Windows64/windows64_server_log.cpp"
  PROPERTIES COMPILE_DEFINITIONS TEXMACS_MSVC_NO_EARLY_WINDOWS)
foreach (unit encoding spawn stacktrace system)
  set_source_files_properties ("${tm}/Plugins/Windows64/windows64_${unit}.cpp"
    PROPERTIES COMPILE_DEFINITIONS TEXMACS_MSVC_DROP_STDCALL)
endforeach ()
set_source_files_properties (${TeXmacs_Pdf_SRCS} PROPERTIES COMPILE_OPTIONS /Zc:__cplusplus)

set (tm_windows_release "${VERSION_MAJOR},${VERSION_MINOR},${VERSION_BUILD},0")
set (SVNPATCH 0)
set (DEBUG_RC 0)
configure_file ("${TEXMACS_SOURCE_DIR}/packages/windows/resource.rc.in"
                "${CMAKE_CURRENT_BINARY_DIR}/resource.rc" @ONLY)
file (GLOB winui_sources CONFIGURE_DEPENDS "${port}/winui_*.cpp")
add_library (texmacs_winui OBJECT ${winui_sources})
add_dependencies (texmacs_winui winui_projection)
target_compile_definitions (texmacs_winui PUBLIC ${winui_defines})
target_compile_options (texmacs_winui PUBLIC "$<$<COMPILE_LANGUAGE:CXX>:/utf-8;/bigobj>")
target_include_directories (texmacs_winui PUBLIC "${projections}" ${compat} ${TeXmacs_Include_Dirs}
  "${WINUI_XAML}/include" "${WINUI_INTERACTIVE}/include" "${WINUI_FOUNDATION}/include")

add_executable (texmacs WIN32 $<TARGET_OBJECTS:texmacs_body>
  "${tm}/Plugins/Windows64/windows64_entrypoint.cpp" "${CMAKE_CURRENT_BINARY_DIR}/resource.rc")
set_source_files_properties ("${tm}/Plugins/Windows64/windows64_entrypoint.cpp"
  PROPERTIES COMPILE_OPTIONS "/FI${compat}/force_include.h")
set (bootstrap Microsoft.WindowsAppRuntime.Bootstrap)
target_link_libraries (texmacs_winui PUBLIC ${TeXmacs_Libraries} Freetype::Freetype PNG::PNG ZLIB::ZLIB
  "${WINUI_FOUNDATION}/lib/native/x64/${bootstrap}.lib"
  "${WINUI_INTERACTIVE}/lib/native/x64/Microsoft.UI.Dispatching.lib" delayimp
  windowsapp windows.data.pdf d2d1 d3d11 dxgi dwmapi windowscodecs oleaut32 comctl32 comdlg32 imm32 shlwapi shcore)
# The bootstrapper adds the Windows App SDK runtime to the package graph
# before the first XAML island starts processing messages.
target_link_options (texmacs_winui INTERFACE /DELAYLOAD:Microsoft.UI.Windowing.Core.dll)
target_link_libraries (texmacs PRIVATE texmacs_winui)
target_link_options (texmacs PRIVATE /STACK:16777216)
set_target_properties (texmacs PROPERTIES RUNTIME_OUTPUT_DIRECTORY "${TEXMACS_TARGET_DIR}/bin")
set (bootstrap_dll "${WINUI_FOUNDATION}/runtimes/win-x64/native/${bootstrap}.dll")
add_custom_command (TARGET texmacs POST_BUILD COMMAND ${CMAKE_COMMAND} -E copy_if_different
  "${bootstrap_dll}" "$<TARGET_FILE_DIR:texmacs>" VERBATIM)
install (TARGETS texmacs RUNTIME DESTINATION bin)
install (FILES "${bootstrap_dll}" DESTINATION bin)
install (FILES "${TEXMACS_TARGET_DIR}/SVNREV" DESTINATION .)

# The shared form modules load these layouts in their own Scheme scope, so
# WinUI uses the same document setters, validation and refresh callbacks.
function (winui_form_resource file destination)
  set (source "${port}/forms/${file}")
  set (directory "${TEXMACS_TARGET_DIR}/${destination}")
  add_custom_command (OUTPUT "${directory}/${file}"
    COMMAND ${CMAKE_COMMAND} -E make_directory "${directory}"
    COMMAND ${CMAKE_COMMAND} -E copy_if_different "${source}" "${directory}/${file}"
    DEPENDS "${source}" VERBATIM)
  set (winui_form_files ${winui_form_files} "${directory}/${file}" PARENT_SCOPE)
  install (FILES "${source}" DESTINATION "${destination}")
endfunction ()
foreach (form font-selector paragraph cell)
  winui_form_resource ("${form}.scm" progs/winui)
endforeach ()
foreach (dictionary font properties)
  winui_form_resource ("${dictionary}-english-chinese.scm" langs/natural/dic)
endforeach ()
add_custom_target (winui_form_resources DEPENDS ${winui_form_files})
add_dependencies (texmacs winui_form_resources)

if (TEXMACS_BUILD_TESTS)
  include ("${port}/tests/tests.cmake")
endif ()
