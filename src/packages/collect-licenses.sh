#!/bin/bash
# The licenses of the libraries of the system which a bundle brings:
#
#   packages/collect-licenses.sh <folder of the libraries> <folder of the licenses>
#
# for each library of the folder (*.dll, *.so*), the license files of the
# package of the system it comes from: under MSYS2 (the Windows bundles,
# WINDOWS_BUNDLE of Makefile.in) those of $MINGW_PREFIX/share/licenses/<package>
# (/mingw64 or /ucrt64, as the MSYS2 environment says, /mingw64 by default),
# under Debian or Ubuntu (the AppImages, packages/appimage/build-appimage.sh)
# /usr/share/doc/<package>/copyright. The libraries which no package of the
# system has (those built by the CI, whose licenses are in
# TeXmacs/misc/licenses) are skipped. It never fails the build.

libs="$1"
out="$2"
[ -d "$libs" ] || exit 0
mkdir -p "$out" || exit 0
seen=" "
mp="${MINGW_PREFIX:-/mingw64}"
# the name of an MSYS2 package without its prefix: mingw-w64-x86_64-qt6-base
# and mingw-w64-ucrt-x86_64-qt6-base are both qt6-base
realname () {
  echo "$1" | sed -E 's/^mingw-w64-((ucrt|clang)-)?(x86_64|aarch64|i686)-//'
}
for f in "$libs"/*.dll "$libs"/*.so*; do
  [ -f "$f" ] || continue
  name=$(basename "$f")
  pkg=
  if command -v pacman > /dev/null 2>&1; then
    [ -f "$mp/bin/$name" ] && pkg=$(pacman -Qqo "$mp/bin/$name" 2> /dev/null | head -1)
  elif command -v dpkg > /dev/null 2>&1; then
    pkg=$(dpkg -S "*/$name" 2> /dev/null | head -1 | cut -d: -f1)
  fi
  [ -n "$pkg" ] || continue
  case "$seen" in *" $pkg "*) continue ;; esac
  seen="$seen$pkg "
  if [ -d "$mp/share/licenses/$pkg" ]; then
    cp -R "$mp/share/licenses/$pkg" "$out/" 2> /dev/null
  elif [ -d "$mp/share/licenses/$(realname "$pkg")" ]; then
    # (the folder is named without the prefix, mingw-w64-x86_64- or
    # mingw-w64-ucrt-x86_64-)
    cp -R "$mp/share/licenses/$(realname "$pkg")" "$out/$pkg" 2> /dev/null
  elif [ -f "/usr/share/doc/$pkg/copyright" ]; then
    cp "/usr/share/doc/$pkg/copyright" "$out/$pkg.copyright" 2> /dev/null
  fi
done
echo "licenses of the libraries of the system: $(ls "$out" | wc -l) packages in $out"
exit 0
