#!/bin/sh
# Run the Scheme test suites of TeXmacs without a window, with an exit status.
#
# usage: tests/scheme/check.sh [suite...]
#
#   all          the regression suites of check-master.scm
#   typeset-check  the typeset suite with the caches of the typesetting in
#                their check modes (TEXMACS_TYPESET_READS=check...), which
#                make each cached result again and count the differences
#   (no suite: all and typeset-check)
#   integration  the integration suites (server backup, cache...)
#   <name>       one suite of check-master.scm, such as glue or tmhtml
#   <file.scm>   a test module which is not listed yet: foo-test.scm is
#                loaded and its suite foo-test-failures is run
#
# TeXmacs is run with TEXMACS_PATH set to the source tree and a scratch
# TEXMACS_HOME_PATH (tests/build/scheme/home, or TM_TEST_HOME). An error in
# a -x expression keeps TeXmacs from quitting, so the expression catches
# every error and exits itself, and a run which takes longer than
# TM_TEST_TIMEOUT seconds (default 600) is stopped and fails. A TeXmacs
# exception (FAILED or ASSERT in C++) is not a Scheme error: it can skip the
# rest of the expression, and -q then quits with status 0 (#995). So the
# expression prints a sentinel once the suite has returned, and a run which
# exits with 0 without it fails as stopped before the end.

here=$(cd "$(dirname "$0")" && pwd)
top=$(cd "$here/../.." && pwd)
out="$top/tests/build/scheme"
bin="$top/TeXmacs/bin/texmacs.bin"
[ -x "$bin" ] || { echo "no $bin, build TeXmacs first" >&2; exit 1; }
export TEXMACS_PATH="$top/TeXmacs"
export TEXMACS_HOME_PATH="${TM_TEST_HOME:-$out/home}"
# the fonts of the tests, as fonts installed by the user which the font
# database does not know (fonts-test.scm, #1098)
export TEXMACS_FONT_PATH="$top/tests/fonts${TEXMACS_FONT_PATH:+:$TEXMACS_FONT_PATH}"
mkdir -p "$out" "$TEXMACS_HOME_PATH"
timeout=${TM_TEST_TIMEOUT:-600}
sentinel="check.sh: the suite returned"

[ $# -eq 0 ] && set -- all typeset-check
status=0
for suite in "$@"; do
  checks=
  case $suite in
    all)         expr="(run-all-tests)"; name=all ;;
    typeset-check)
      expr="(run-regression-suite \"typeset\")"; name=typeset-check
      checks="TEXMACS_TYPESET_READS=check TEXMACS_TYPESET_CACHES=check
              TEXMACS_PAGE_REUSE=check TEXMACS_PAGE_BREAK_FAST=check
              TEXMACS_PAGE_BREAK_CACHE=check" ;;
    integration) expr="(run-integration-tests)"; name=integration ;;
    *.scm)
      file=$(cd "$(dirname "$suite")" && pwd)/$(basename "$suite")
      name=$(basename "$suite" .scm)
      expr="(begin (load \"$file\") ($name-failures))" ;;
    *)           expr="(run-regression-suite \"$suite\")"; name=$suite ;;
  esac
  log="$out/$name.log"
  env $checks perl -e 'alarm shift; exec @ARGV' "$timeout" "$bin" \
    -x "(exit (catch #t (lambda () (let ((r (min 1 $expr)))
                                     (display \"\\n$sentinel\\n\")
                                     (force-output) r))
                        (lambda args (display* \"error: \" args \"\\n\") 2)))" \
    -q > "$log" 2>&1
  code=$?
  [ $code -eq 0 ] && ! grep -q "^$sentinel" "$log" && code=stopped
  grep -E '^ *(FAILED|FAIL |Total|Test suite|Suites:|error|Regression failure)' \
    "$log" | sed 's/^/  /'
  case $code in
    0)   echo "$name: ok" ;;
    1)   echo "$name: FAILED (see $log)"; status=1 ;;
    stopped)
      # the TeXmacs exception, as the handler of the GUI reports it
      grep 'failed-error' "$log" | tail -2 | sed 's/^/  /'
      echo "$name: FAILED, stopped before the end (see $log)"; status=1 ;;
    142) echo "$name: FAILED, stopped after $timeout s (see $log)"; status=1 ;;
    *)   echo "$name: FAILED, exit status $code (see $log)"; status=1 ;;
  esac
done
exit $status
