#pragma once

// TeXmacs: the part of scm.hpp which the interface of TeXmacs
// (../../guile_cpp_tm.hpp, included by most of TeXmacs) needs: the tagged
// values, the header of the heap objects and the pairs; it includes no other
// header of guile_cpp and nothing of the standard library but <cstdint>.

#include <cstdint>
#include <cstddef>

namespace guile {

struct Obj;
enum class ObjTag : uint16_t;

// ============================================================================
// 64-bit Tagged Value Representation (SCM)
// ============================================================================
// Low bits:
//   bits & 7 == 0 (non-zero) : Pointer to 8-byte aligned heap Obj*
//   bits & 3 == 2            : 62-bit signed fixnum (int64_t(bits) >> 2)
//   bits & 0xFF == 0x04      : Immediate special constants (#f, #t, (), eof, undef, unspec)
//   bits & 0xFF == 0x0C      : Character (uint32_t(bits >> 8))
// ============================================================================

#ifdef __EMSCRIPTEN__
// WebAssembly keeps the values of its locals outside the linear memory,
// where the scan of the C stack (gc.cpp) does not see them. So, there, every
// SCM is kept in memory, on the C stack of Emscripten, which the scan reads:
// - its copy constructor is user-provided, so the ABI passes an SCM by
//   reference and returns it through a slot of the caller (sret), and
//   materializes the temporaries in memory;
// - each constructor lets the address of the object escape (an empty asm
//   which takes it as an operand), so the optimizer cannot promote a local
//   SCM to a WebAssembly local: across each call (each allocation, each
//   collection) its value is in memory.
// The destructor stays trivial (SCM is a literal type, SlabPool and the
// arrays of SCM need no destructor). Natively SCM stays trivial, the scan
// of the registers and of the stack sees the values there.
inline void scm_escape (const void* p) noexcept { asm volatile ("" :: "r" (p)); }
#define GUILE_CPP_SCM_ESCAPE \
    { if (!__builtin_is_constant_evaluated ()) scm_escape (this); }
#else
#define GUILE_CPP_SCM_ESCAPE {}
#endif

struct RawSCM;

struct SCM {
    uint64_t bits = 0;

#ifdef __EMSCRIPTEN__
    constexpr SCM() noexcept GUILE_CPP_SCM_ESCAPE
    constexpr SCM(const SCM& o) noexcept : bits(o.bits) GUILE_CPP_SCM_ESCAPE
    constexpr SCM& operator=(const SCM& o) noexcept { bits = o.bits; return *this; }
    explicit constexpr SCM(uint64_t b) noexcept : bits(b) GUILE_CPP_SCM_ESCAPE
#else
    constexpr SCM() noexcept = default;
    explicit constexpr SCM(uint64_t b) noexcept : bits(b) {}
#endif

    // (the bits of a RawSCM, below: no temporary SCM, so nothing in memory)
    inline SCM& operator=(const RawSCM& r) noexcept;

    constexpr bool operator==(const SCM& o) const noexcept { return bits == o.bits; }
    constexpr bool operator!=(const SCM& o) const noexcept { return bits != o.bits; }

    static constexpr uint64_t TAG_BOOL_F      = 0x0004ULL;
    static constexpr uint64_t TAG_BOOL_T      = 0x0404ULL;
    static constexpr uint64_t TAG_EOL         = 0x0304ULL;
    static constexpr uint64_t TAG_EOF         = 0x0A04ULL;
    static constexpr uint64_t TAG_UNDEFINED   = 0x0904ULL;
    static constexpr uint64_t TAG_UNSPECIFIED = 0x0804ULL;
    static constexpr uint64_t TAG_UNBOUND     = 0x0B04ULL;
    static constexpr uint64_t TAG_ELISP_NIL   = 0x0104ULL;
    static constexpr uint64_t TAG_CHAR_MASK   = 0x00FFULL;
    static constexpr uint64_t TAG_CHAR_VAL    = 0x000CULL;

    static constexpr int64_t FIXNUM_MIN = -(int64_t{1} << 61);
    static constexpr int64_t FIXNUM_MAX =  (int64_t{1} << 61) - 1;

    static constexpr SCM from_bool(bool b) noexcept {
        return SCM(b ? TAG_BOOL_T : TAG_BOOL_F);
    }
    static constexpr SCM from_fixnum(int64_t v) noexcept {
        return SCM((static_cast<uint64_t>(v) << 2) | 2ULL);
    }
    static constexpr SCM from_char(uint32_t ch) noexcept {
        return SCM((static_cast<uint64_t>(ch) << 8) | TAG_CHAR_VAL);
    }
    static inline SCM from_obj(Obj* p) noexcept {
        return SCM(reinterpret_cast<uint64_t>(p));
    }

    static constexpr bool fits_fixnum(int64_t v) noexcept {
        return v >= FIXNUM_MIN && v <= FIXNUM_MAX;
    }

    constexpr bool is_heap() const noexcept { return bits != 0 && (bits & 7ULL) == 0; }
    constexpr bool is_imp() const noexcept { return !is_heap(); }
    constexpr bool is_fixnum() const noexcept { return (bits & 3ULL) == 2ULL; }
    constexpr bool is_char() const noexcept { return (bits & TAG_CHAR_MASK) == TAG_CHAR_VAL; }
    constexpr bool is_false() const noexcept { return bits == TAG_BOOL_F; }
    constexpr bool is_true() const noexcept { return bits != TAG_BOOL_F; }
    constexpr bool is_bool() const noexcept { return bits == TAG_BOOL_F || bits == TAG_BOOL_T; }
    constexpr bool is_null() const noexcept { return bits == TAG_EOL; }
    constexpr bool is_eof() const noexcept { return bits == TAG_EOF; }
    constexpr bool is_undefined() const noexcept { return bits == TAG_UNDEFINED; }
    constexpr bool is_unspecified() const noexcept { return bits == TAG_UNSPECIFIED; }
    constexpr bool is_unbound() const noexcept { return bits == TAG_UNBOUND; }

    constexpr int64_t to_fixnum() const noexcept {
        return static_cast<int64_t>(bits) >> 2;
    }
    constexpr uint32_t to_char() const noexcept {
        return static_cast<uint32_t>(bits >> 8);
    }
    inline Obj* to_obj() const noexcept {
        return reinterpret_cast<Obj*>(bits);
    }
};

constexpr SCM SCM_BOOL_F      = SCM(SCM::TAG_BOOL_F);
constexpr SCM SCM_BOOL_T      = SCM(SCM::TAG_BOOL_T);
constexpr SCM SCM_EOL         = SCM(SCM::TAG_EOL);
constexpr SCM SCM_EOF         = SCM(SCM::TAG_EOF);
constexpr SCM SCM_UNDEFINED   = SCM(SCM::TAG_UNDEFINED);
constexpr SCM SCM_UNSPECIFIED = SCM(SCM::TAG_UNSPECIFIED);
constexpr SCM SCM_UNBOUND     = SCM(SCM::TAG_UNBOUND);
constexpr SCM SCM_ELISP_NIL   = SCM(SCM::TAG_ELISP_NIL);

// ============================================================================
// RawSCM (TeXmacs): a Scheme value which the collector does not see
// ============================================================================
// Under __EMSCRIPTEN__ each SCM is kept in memory (above), which costs a
// store and an escape at each copy and a load after it: the hot paths (the
// loop of the bytecode VM, the walks of lists...) pay it at each value they
// look at. A RawSCM is the same 64 bits as a plain value, in a local of
// WebAssembly (natively the same code as SCM): the scan of the stack does
// not see it. The rule: a RawSCM may hold a value only while
// - nothing can collect between its production and its last use: no
//   allocation, no call into Scheme, no error or throw (an error allocates
//   its arguments), no call of a function which may do one of these; or
// - the value is also kept where the collector sees it for that time: a slot
//   of the VM stack below its synchronized depth (sync_gc), an SCM in
//   memory, a field of an object so kept, which nothing changes meanwhile;
//   or it has no object (a fixnum, a character, a constant).
// Before such a call, it is converted to an SCM (scm ()) or read again from
// its rooted slot. See the README ("Roots", "WebAssembly");
// tools/check-roots.py lists the RawSCM locals which reach a call which may
// allocate. Natively nothing changes: the registers and the stack are
// scanned.
struct RawSCM {
    uint64_t bits;

    RawSCM() noexcept = default;
    explicit constexpr RawSCM(uint64_t b) noexcept : bits(b) {}
    explicit constexpr RawSCM(const SCM& x) noexcept : bits(x.bits) {}
    // (into memory: an SCM which the collector sees)
    SCM scm() const noexcept { return SCM(bits); }

    constexpr bool operator==(RawSCM o) const noexcept { return bits == o.bits; }
    constexpr bool operator!=(RawSCM o) const noexcept { return bits != o.bits; }

    static constexpr RawSCM from_bool(bool b) noexcept {
        return RawSCM(b ? SCM::TAG_BOOL_T : SCM::TAG_BOOL_F);
    }
    static constexpr RawSCM from_fixnum(int64_t v) noexcept {
        return RawSCM((static_cast<uint64_t>(v) << 2) | 2ULL);
    }
    static inline RawSCM from_obj(const void* p) noexcept {
        return RawSCM(reinterpret_cast<uint64_t>(p));
    }

    constexpr bool is_heap() const noexcept { return bits != 0 && (bits & 7ULL) == 0; }
    constexpr bool is_fixnum() const noexcept { return (bits & 3ULL) == 2ULL; }
    constexpr bool is_false() const noexcept { return bits == SCM::TAG_BOOL_F; }
    constexpr bool is_true() const noexcept { return bits != SCM::TAG_BOOL_F; }
    constexpr bool is_null() const noexcept { return bits == SCM::TAG_EOL; }
    constexpr bool is_undefined() const noexcept { return bits == SCM::TAG_UNDEFINED; }
    constexpr int64_t to_fixnum() const noexcept { return static_cast<int64_t>(bits) >> 2; }
    inline Obj* to_obj() const noexcept { return reinterpret_cast<Obj*>(bits); }
    // a heap object of tag t (is (ObjTag::Pair) for is_pair...)
    inline bool is(ObjTag t) const noexcept;
};

inline SCM& SCM::operator=(const RawSCM& r) noexcept { bits = r.bits; return *this; }

// ============================================================================
// Heap Object Tags
// ============================================================================

enum class ObjTag : uint16_t {
    Pair = 1,
    Symbol,
    Keyword,
    String,
    Vector,
    WeakVector,
    Bignum,
    Fraction,
    Real,
    Complex,
    Subr,
    Closure,
    Macro,
    Variable,
    Port,
    Fluid,
    DynamicState,
    HashTable,
    Struct,
    Continuation,
    ContFrame,
    DynWind,
    Promise,
    Values,
    Hook,
    Guardian,
    Arbiter,
    RandomState,
    Regexp,
    Dir,
    UniformVector,
    BitVector,
    Array,
    CharSet,
    ProcWithSetter,
    EvalClosure,
    Smob,
    Stack,
    Frame,
    Environment,
    Observer,
    Mutex,
    CondVar,
    Thread,
    DynamicLib,
    Async,
    Box,
    Bytecode,
};

struct alignas(8) Obj {
    Obj* gc_next = nullptr;
    ObjTag tag;
    uint8_t gc_mark = 0;
    uint8_t flags = 0;
    uint32_t extra = 0;

    explicit Obj(ObjTag t) noexcept : tag(t) {}
};

template <typename T>
inline bool is_a(const SCM& x, ObjTag t) noexcept {
    return x.is_heap() && x.to_obj()->tag == t;
}

// A pointer to a heap object which C++ keeps while it allocates must be seen
// by the collector, as an SCM is. Under __EMSCRIPTEN__ the pointers which
// as_obj and Heap::alloc return are obj_ptr, kept in memory as SCM is (see
// above): a local is declared `auto x = as_obj<T> (v)` or `auto x = alloc<T>
// (...)`, never `T* x = ...` (tools/check-roots.py), which would keep the
// pointer in a local of WebAssembly (the dangerous case: an object allocated,
// then filled with values which allocate). An obj_ptr converts to T*, for the
// arguments of a call (the obj_ptr of the caller stays in memory during the
// call) and for comparisons. Natively obj_ptr<T> is T*. obj_raw<T> gives the
// raw pointer at once (car, cdr, the accessors which allocate nothing).
#ifdef __EMSCRIPTEN__
template <typename T>
struct obj_ptr {
    T* p;
    obj_ptr() noexcept : p(nullptr) { scm_escape (this); }
    obj_ptr(T* q) noexcept : p(q) { scm_escape (this); }
    obj_ptr(const obj_ptr& o) noexcept : p(o.p) { scm_escape (this); }
    template <typename U, typename = decltype(static_cast<T*>((U*) nullptr))>
    obj_ptr(const obj_ptr<U>& o) noexcept : p(o.p) { scm_escape (this); }
    obj_ptr& operator=(const obj_ptr& o) noexcept { p = o.p; return *this; }
    obj_ptr& operator=(T* q) noexcept { p = q; return *this; }
    T* operator->() const noexcept { return p; }
    T& operator*() const noexcept { return *p; }
    operator T*() const noexcept { return p; }
};
#else
template <typename T>
using obj_ptr = T*;
#endif

template <typename T>
inline T* obj_raw(const SCM& x) noexcept {
    return static_cast<T*>(x.to_obj());  // (not a root: obj_raw itself)
}

template <typename T>
inline T* obj_raw(RawSCM x) noexcept {
    return static_cast<T*>(x.to_obj());  // (not a root: obj_raw itself)
}

inline bool RawSCM::is(ObjTag t) const noexcept { return is_heap() && to_obj()->tag == t; }

template <typename T>
inline obj_ptr<T> as_obj(const SCM& x) noexcept {
    return static_cast<T*>(x.to_obj());  // (not a root: as_obj itself)
}

// ============================================================================
// Core Heap Objects
// ============================================================================

struct PairObj : Obj {
    SCM car;
    SCM cdr;
    PairObj(const SCM& a, const SCM& d) noexcept : Obj(ObjTag::Pair), car(a), cdr(d) {}
};

// (the car and cdr of a pair as RawSCM, see above)
inline RawSCM raw_car(RawSCM x) noexcept { return RawSCM(obj_raw<PairObj>(x)->car); }
inline RawSCM raw_cdr(RawSCM x) noexcept { return RawSCM(obj_raw<PairObj>(x)->cdr); }

struct SymbolObj;
struct StringObj;

using RawSubrFn = SCM(*)(const SCM* args, size_t nargs);

inline bool is_pair(const SCM& x) noexcept { return is_a<PairObj>(x, ObjTag::Pair); }
inline bool is_symbol(const SCM& x) noexcept { return is_a<SymbolObj>(x, ObjTag::Symbol); }
inline bool is_string(const SCM& x) noexcept { return is_a<StringObj>(x, ObjTag::String); }

} // namespace guile
