#!/bin/sh
# List the local arrays of SCM (or of pointers to objects, or of structures
# holding them) which are not rooted_array: they must not live across an
# allocation or a call into Scheme (see ../README, "Roots"). Each one which
# is kept has a comment "(not a root: <why>)" on its line; the others are
# printed, and the exit status is 1 if there are any.
cd "$(dirname "$0")/../src" || exit 2
types='SCM|Obj\*|BytecodeObj\*|LocalVar|UpvalInfo|NamedLoopInfo|OuterCekBinding|EnvBinding|SrcInfo'
out=$(grep -nE "^[[:space:]]*(static )?array<($types)> [a-z_][a-z_0-9]*( *[=;({,])" *.cpp | grep -v "not a root:")
if [ -n "$out" ]; then echo "$out"; exit 1; fi
echo "no plain array of roots"
