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
# TEXMACS_HOME_PATH (tests/build/scheme/home, or TM_TEST_HOME), with
# -headless for the Vue build (TM_TEST_HEADLESS overrides, see below). An error in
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
# the Cocoa build: the copies of the runs with a window go to a pasteboard of
# their own, not to the clipboard of the user (#708); the Vue build keeps
# them inside TeXmacs (#894)
export TEXMACS_NS_PASTEBOARD=private
export TEXMACS_VUE_CLIPBOARD=private
# the Cocoa build in the light appearance, whatever that of the system: a
# document in the Plain theme is typeset in the Dark mode theme on a dark
# interface (edit_typeset_rep::screen_style), which the checks do not expect
export TEXMACS_NS_THEME="${TEXMACS_NS_THEME:-light}"
# the configurations of Git of the user are not used (Git 2.32 or newer)
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
mkdir -p "$out" "$TEXMACS_HOME_PATH"
timeout=${TM_TEST_TIMEOUT:-600}
# the Vue build has no offscreen platform: without -headless its window
# would open (#980). It is found by the makefile of configure: a Vue build
# made otherwise (CMake, a binary from elsewhere) needs TM_TEST_HEADLESS=1.
# TM_TEST_HEADLESS=0 runs without -headless (the Vue build with its window),
# any other value with it.
headless=${TM_TEST_HEADLESS:-}
if [ -z "$headless" ]; then
  headless=0
  grep -q -- '-DVUETEXMACS' "$top/src/makefile" 2> /dev/null && headless=1
fi
[ "$headless" = 0 ] && headless= || headless=-headless
sentinel="check.sh: the suite returned"

[ $# -eq 0 ] && set -- all typeset-check code-lines-check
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
    code-lines-check)
      # the records, the rows and the colours of code-lines kept from one
      # pass to the next, against what is made again
      expr="(run-regression-suite \"code-lines\")"; name=code-lines-check
      checks="TEXMACS_TYPESET_CACHES=check" ;;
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
    $headless -q > "$log" 2>&1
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
