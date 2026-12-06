# Exercise the production editor core and backend without a desktop session.
add_executable (texmacs_winui_geometry_test "${port}/test_geometry.cpp")
add_test (NAME winui_geometry COMMAND texmacs_winui_geometry_test)
foreach (test renderer drop canvas)
  set (target texmacs_winui_${test}_test)
  add_executable (${target} "${port}/test_${test}.cpp" $<TARGET_OBJECTS:texmacs_body>)
  target_link_libraries (${target} PRIVATE texmacs_winui)
  add_custom_command (TARGET ${target} POST_BUILD
    COMMAND ${CMAKE_COMMAND} -E copy_if_different "${bootstrap_dll}"
            "$<TARGET_FILE_DIR:${target}>" VERBATIM)
endforeach ()
add_test (NAME winui_renderer COMMAND texmacs_winui_renderer_test
  "${TEXMACS_SOURCE_DIR}/TeXmacs/misc/pixmaps/neoclassical/light/tm_italic.svg"
  "${TEXMACS_SOURCE_DIR}/TeXmacs/misc/pixmaps/unknown.pdf")
add_test (NAME winui_drop COMMAND texmacs_winui_drop_test)
add_test (NAME winui_canvas COMMAND texmacs_winui_canvas_test)
set_tests_properties (winui_drop winui_canvas PROPERTIES ENVIRONMENT "TEXMACS_PATH=${TEXMACS_SOURCE_DIR}/TeXmacs")
add_test (NAME winui_cli COMMAND powershell.exe -NoProfile -ExecutionPolicy Bypass
  -File "${port}/tests/gui/winui-cli.ps1" -Executable "$<TARGET_FILE:texmacs>"
  -ResourcePath "${TEXMACS_TARGET_DIR}" -ScratchRoot "${CMAKE_CURRENT_BINARY_DIR}")
set_tests_properties (winui_cli PROPERTIES TIMEOUT 150)
