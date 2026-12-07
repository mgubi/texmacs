// self-test: markers (the raw pointers to objects; the marked lines must be found, no other)
static obj_ptr<BytecodeObj> compile_lambda_proto(SCM formals, SCM body, FnCompiler* parent);
RandomStateObj* get_rstate(const SCM* a, size_t nargs, size_t idx, const char* subr);

void f2(Heap& heap, SCM x, SCM v, obj_ptr<PairObj> p, const SCM* a, size_t n) {
    BytecodeObj* raw;
    raw = p;  // bad: a raw pointer declared before, given an obj_ptr
    raw = as_obj<BytecodeObj>(x);  // bad
    raw = heap.alloc<BytecodeObj>();  // bad
    raw = obj_ptr<BytecodeObj>(q);  // bad
    raw = nullptr;
    PairObj* p2 = heap.alloc_raw<PairObj>(x, v);  // bad
    SCM s = SCM::from_obj(heap.alloc_raw<PairObj>(x, v));  // bad: alloc_raw outside the allocator
    auto* bc = compile_lambda_proto(x, v, nullptr);  // bad
    BytecodeObj* bc2 = FnCompiler::compile_lambda_proto(x, v, nullptr);  // bad
    auto bc3 = compile_lambda_proto(x, v, nullptr);
    RandomStateObj* rs = get_rstate(a, n, 0, "random");  // bad
    auto rs2 = get_rstate(a, n, 0, "random");  // bad: a raw pointer, by auto
    auto* rs3 = get_rstate(a, n, 0, "random");  // bad
    auto ok = as_obj<PairObj>(x);
    PairObj* q = static_cast<PairObj*>(x.to_obj());  // bad
    use(static_cast<VectorObj*>(v.to_obj())->elts);  // bad
    Obj* o = x.to_obj();  // bad
    Obj* o2 = x.to_obj();  // not a root: kept by x
    auto o3 = x.to_obj();  // bad
    PairObj* o4 = obj_raw<PairObj>(x);  // bad
    use(obj_raw<PairObj>(x)->car);
    { PairObj* cell = nullptr; use(cell); }
    int cell = 0;
    cell = n;
    for (Obj* cur = o2; cur; cur = cur->gc_next) use(cur);  // not a root: walks nothing
    PairObj* kept = nullptr;
    if (raw == nullptr) kept = nullptr;
}
