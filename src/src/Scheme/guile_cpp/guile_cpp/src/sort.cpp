#include "guile_cpp/vm.hpp"

namespace guile {

// TeXmacs: the sorts are a merge sort of our own, not std::sort or
// std::stable_sort with a comparator which calls Scheme. Those assume a
// strict weak ordering which does not change: with <=, string<=?, a
// predicate always true, random or which changes the data, std::sort's
// unguarded partition of libc++ and std::stable_sort's unguarded insertion
// of libstdc++ ran off their buffers; and std::stable_sort merges through a
// buffer of malloc which the collector does not scan. Here:
// - the elements are copied into a rooted array (ScmRootVec items), sorted
//   there with a rooted scratch array (tmp) and written back at the end:
//   while the predicate runs, items holds all the elements (a merge writes
//   into tmp only and copies back after its last call), so any predicate
//   gives a permutation of the input, an error of the predicate leaves the
//   sequence as it was, and every index is bounded by construction;
// - it is the top-down merge sort of Guile 1.8 (sort.c), stable, with its
//   splits, so that the order of the elements which the predicate does not
//   order (<= on equal keys) is the one of Guile 1.8: for lists
//   (scm_merge_list_step) the first half has n/2 elements, for vectors
//   (scm_merge_vector_step) (n+1)/2; a merge takes from the second half
//   when (less second first) is true.
namespace {

struct MergeSorter {
    VM& vm;
    ScmRootVec& items;
    ScmRootVec& tmp;
    SCM less;
    bool list_split;

    void sort(size_t lo, size_t n) {
        if (n < 2) return;
        size_t nl = list_split ? n / 2 : (n + 1) / 2;
        sort(lo, nl);
        sort(lo + nl, n - nl);
        size_t i = lo, ie = lo + nl, j = lo + nl, je = lo + n, k = lo;
        while (i < ie && j < je) {
            if (vm.call2(less, items[j], items[i]).is_true()) tmp[k++] = items[j++];
            else tmp[k++] = items[i++];
        }
        while (i < ie) tmp[k++] = items[i++];
        while (j < je) tmp[k++] = items[j++];
        for (k = lo; k < je; ++k) items[k] = tmp[k];
    }
};

} // namespace

void VM::init_sort() {
    auto validate_less = [this](SCM less, const char* subr, int pos) {
        if (!is_procedure(less)) wrong_type_arg(subr, pos, less, "procedure");
        if (is_closure(less)) {
            int req = 0;
            bool rst = false;
            SCM f = as_obj<ClosureObj>(less)->formals;
            while (is_pair(f)) { ++req; f = cdr(f); }
            if (!f.is_null()) rst = true;
            if (req > 2 || (!rst && req < 2)) wrong_type_arg(subr, pos, less, "2-argument procedure");
        } else if (is_subr(less)) {
            auto s = as_obj<SubrObj>(less);
            if (s->req > 2 || (!s->rst && s->req + s->opt < 2)) wrong_type_arg(subr, pos, less, "2-argument procedure");
        }
    };

    // sorts the rooted items (see above)
    auto sort_items = [this](ScmRootVec& items, SCM less, bool list_split) {
        if (N(items) < 2) return;
        ScmRootVec tmp(heap_);
        tmp.vec = copy(items.vec);
        tmp.sync();
        MergeSorter ms{*this, items, tmp, less, list_split};
        ms.sort(0, static_cast<size_t>(N(items)));
    };

    // the indices in its vector of the elements of a one-dimensional
    // array on a vector (empty if it is not one)
    auto array_indices = [this](SCM seq, const char* subr, array<size_t>& idx) -> bool {
        if (!is_array(seq)) return false;
        auto ar = as_obj<ArrayObj>(seq);
        if (static_cast<size_t>(N(ar->dims)) != 1 || !is_vector(ar->base_vec)) return false;
        auto v = as_obj<VectorObj>(ar->base_vec);
        int64_t len = ar->dims[0].ubnd - ar->dims[0].lbnd + 1;
        for (int64_t i = 0; i < len; ++i) {
            int64_t k = ar->base_offset + i * ar->dims[0].inc;
            if (k < 0 || k >= static_cast<int64_t>(N(v->elts))) out_of_range(subr, seq);
            (idx << static_cast<size_t>(k));
        }
        return true;
    };

    // sort, sort!, stable-sort, stable-sort!: all stable (Guile 1.8 sorts
    // the vectors of sort and sort! by a quicksort, which is not)
    auto sort_impl = [this, validate_less, sort_items, array_indices](SCM seq, SCM less, bool destructive,
                                                                       const char* subr) -> SCM {
        if (seq.is_null()) return seq;  // (before the predicate, as Guile 1.8)
        validate_less(less, subr, 2);
        if (is_pair(seq)) {
            // a proper list (a circular one is an error, as in Guile 1.8)
            int64_t len = scm_ilength(seq);
            if (len < 0) wrong_type_arg(subr, 1, seq, "proper list");
            ScmRootVec items(heap_);
            for (SCM cur = seq; is_pair(cur); cur = cdr(cur)) (items << car(cur));
            sort_items(items, less, true);
            if (destructive) {
                // (the predicate may have cut the list: the pairs left
                // get the first elements)
                SCM cur = seq;
                for (size_t i = 0; i < static_cast<size_t>(N(items)) && is_pair(cur); ++i) {
                    set_car(cur, items[i]);
                    cur = cdr(cur);
                }
                return seq;
            }
            return list_n(gcpp_data(items), static_cast<size_t>(N(items)));
        }
        if (is_vector(seq)) {
            auto v = as_obj<VectorObj>(seq);
            ScmRootVec items(heap_);
            items.vec = copy(v->elts);
            items.sync();
            sort_items(items, less, false);
            if (destructive) {
                v->elts = items.vec;
                return seq;
            }
            return heap_.alloc_scm<VectorObj>(items.vec);
        }
        array<size_t> idx;
        if (array_indices(seq, subr, idx)) {
            auto v = as_obj<VectorObj>(as_obj<ArrayObj>(seq)->base_vec);
            ScmRootVec items(heap_);
            for (int i = 0; i < N(idx); ++i) (items << v->elts[idx[i]]);
            sort_items(items, less, false);
            if (destructive) {
                for (int i = 0; i < N(idx); ++i)
                    if (idx[i] < static_cast<size_t>(N(v->elts))) v->elts[idx[i]] = items[static_cast<size_t>(i)];
                return seq;
            }
            return heap_.alloc_scm<VectorObj>(items.vec);
        }
        wrong_type_arg(subr, 1, seq, "list or vector");
    };

    define_proc("sort", 2, 0, false, [sort_impl](const SCM* a, size_t) -> SCM { return sort_impl(a[0], a[1], false, "sort"); });
    define_proc("sort!", 2, 0, false, [sort_impl](const SCM* a, size_t) -> SCM { return sort_impl(a[0], a[1], true, "sort!"); });
    define_proc("stable-sort", 2, 0, false, [sort_impl](const SCM* a, size_t) -> SCM { return sort_impl(a[0], a[1], false, "stable-sort"); });
    define_proc("stable-sort!", 2, 0, false, [sort_impl, validate_less](const SCM* a, size_t) -> SCM {
        validate_less(a[1], "stable-sort!", 2);  // (even for (), as Guile 1.8)
        return sort_impl(a[0], a[1], true, "stable-sort!");
    });

    define_proc("restricted-vector-sort!", 4, 0, false, [this, sort_items, validate_less](const SCM* a, size_t) -> SCM {
        validate_less(a[1], "restricted-vector-sort!", 2);
        if (!is_vector(a[0])) wrong_type_arg("restricted-vector-sort!", 1, a[0], "vector");
        auto v = as_obj<VectorObj>(a[0]);
        int64_t len = static_cast<int64_t>(N(v->elts));
        // (as Guile 1.8: start in [0, len], then end in [start, len])
        int64_t start = scm_to_int64(a[2], "restricted-vector-sort!", 3);
        if (start < 0 || start > len) out_of_range("restricted-vector-sort!", a[2]);
        int64_t end = scm_to_int64(a[3], "restricted-vector-sort!", 4);
        if (end < start || end > len) out_of_range("restricted-vector-sort!", a[3]);
        ScmRootVec items(heap_);
        for (int64_t i = start; i < end; ++i) (items << v->elts[static_cast<size_t>(i)]);
        sort_items(items, a[1], false);
        for (int64_t i = start; i < end && i < static_cast<int64_t>(N(v->elts)); ++i)
            v->elts[static_cast<size_t>(i)] = items[static_cast<size_t>(i - start)];
        return a[0];
    });

    define_proc("sorted?", 2, 0, false, [this, validate_less, array_indices](const SCM* a, size_t) -> SCM {
        validate_less(a[1], "sorted?", 2);
        if (a[0].is_null()) return SCM_BOOL_T;
        if (is_pair(a[0])) {
            int64_t len = scm_ilength(a[0]);
            if (len < 0) out_of_range("sorted?", a[0]);
            // (the predicate may cut the list or make it circular: at most
            // len - 1 steps, as Guile 1.8)
            SCM cur = a[0];
            for (int64_t j = len - 1; j > 0 && is_pair(cur) && is_pair(cdr(cur)); --j) {
                SCM next = cdr(cur);
                if (call2(a[1], car(next), car(cur)).is_true()) return SCM_BOOL_F;
                cur = next;
            }
            return SCM_BOOL_T;
        }
        if (is_vector(a[0])) {
            auto v = as_obj<VectorObj>(a[0]);
            for (size_t i = 1; i < static_cast<size_t>(N(v->elts)); ++i) {
                SCM x = v->elts[i], y = v->elts[i - 1];
                if (call2(a[1], x, y).is_true()) return SCM_BOOL_F;
            }
            return SCM_BOOL_T;
        }
        array<size_t> idx;
        if (array_indices(a[0], "sorted?", idx)) {
            auto v = as_obj<VectorObj>(as_obj<ArrayObj>(a[0])->base_vec);
            for (int i = 1; i < N(idx); ++i) {
                SCM x = v->elts[idx[i]], y = v->elts[idx[i - 1]];
                if (call2(a[1], x, y).is_true()) return SCM_BOOL_F;
            }
            return SCM_BOOL_T;
        }
        wrong_type_arg("sorted?", 1, a[0], "list or vector");
    });

    // merge and merge! as in Guile 1.8: () gives the other list (the
    // predicate is not checked), the lists must be proper; merge copies
    // the pairs it takes and shares the tail left, merge! links the pairs.
    // The predicate may cut the lists (each step checks its pairs) or make
    // them circular (the lengths bound the walk).
    auto merge_impl = [this, validate_less](SCM l1, SCM l2, SCM less, bool destructive) -> SCM {
        const char* subr = destructive ? "merge!" : "merge";
        if (l1.is_null()) return l2;
        if (l2.is_null()) return l1;
        validate_less(less, subr, 3);
        int64_t len1 = is_pair(l1) ? scm_ilength(l1) : -1;
        if (len1 < 0) wrong_type_arg(subr, 1, l1, "non-empty proper list");
        int64_t len2 = is_pair(l2) ? scm_ilength(l2) : -1;
        if (len2 < 0) wrong_type_arg(subr, 2, l2, "non-empty proper list");
        SCM head = SCM_EOL, tail = SCM_EOL;
        auto take = [&](SCM& l, int64_t& len) {
            SCM n = destructive ? l : cons(car(l), SCM_EOL);
            l = cdr(l);
            --len;
            if (head.is_null()) head = n;
            else set_cdr(tail, n);
            tail = n;
        };
        // (the lengths measured at the start bound the walk, as in Guile
        // 1.8: the predicate may make a list circular)
        while (len1 > 0 && len2 > 0 && is_pair(l1) && is_pair(l2)) {
            if (call2(less, car(l2), car(l1)).is_true()) take(l2, len2);
            else take(l1, len1);
        }
        SCM rest = len1 > 0 && is_pair(l1) ? l1 : l2;
        if (head.is_null()) return rest;
        set_cdr(tail, rest);
        return head;
    };
    define_proc("merge", 3, 0, false, [merge_impl](const SCM* a, size_t) -> SCM { return merge_impl(a[0], a[1], a[2], false); });
    define_proc("merge!", 3, 0, false, [merge_impl](const SCM* a, size_t) -> SCM { return merge_impl(a[0], a[1], a[2], true); });
}

} // namespace guile
