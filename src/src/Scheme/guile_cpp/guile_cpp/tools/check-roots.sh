#!/bin/sh
# List the containers of the C++ heap (TeXmacs array, hashmap, hashset,
# list) of SCM, of pointers to heap objects (*Obj*), or of the structures
# of guile_cpp which hold them, which are not rooted_array: the collector
# does not scan the heap of C++, so that such a container must not be the
# only reference to its objects across an allocation or a call into Scheme
# (see ../README, "Roots"). A container which is kept says why on its line:
# "not a root: <reason>". The heap objects of scm.hpp (traced by the
# collector) are not listed. The other lines are printed, and the exit
# status is 1 if there are any.
cd "$(dirname "$0")/.." || exit 2
elem='[^;]*(SCM|Obj[[:space:]]*\*|LocalVar|UpvalInfo|NamedLoopInfo|OuterCekBinding|EnvBinding|SrcInfo|VmFrameSnap|VmFrame|SubrFn|SmobTypeInfo)'
decl="^[[:space:]]*((static|const|mutable|inline)[[:space:]]+)*(array|hashmap|hashset|list)[[:space:]]*<$elem[^;]*>[[:space:]&*]*[A-Za-z_][A-Za-z_0-9]*[[:space:]]*([=;({,]|$)"
autod="^[[:space:]]*((static|const)[[:space:]]+)*auto[[:space:]&]*[A-Za-z_][A-Za-z_0-9]*[[:space:]]*=[[:space:]]*(array_from|array_fill|array_list|array_splice|copy)[[:space:]]*[<(]"
out=$( (grep -nE "$decl" src/*.cpp include/guile_cpp/vm.hpp include/guile_cpp/tm_string.hpp ../guile_cpp_tm.cpp ../guile_cpp_tm.hpp;
        grep -nE "$autod" src/*.cpp include/guile_cpp/*.hpp ../guile_cpp_tm.cpp) | grep -v "not a root:" | grep -v "rooted_array")
if [ -n "$out" ]; then echo "$out"; exit 1; fi
echo "no unrooted container of objects"
