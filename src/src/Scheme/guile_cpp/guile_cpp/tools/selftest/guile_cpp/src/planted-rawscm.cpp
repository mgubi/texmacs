// self-test: markers (RawSCM locals live across a call which may collect; the marked lines must be found, no other)
RawSCM raw_first(RawSCM x) noexcept { return raw_car(x); }

SCM f3(VM& v, SCM* stk, size_t sp, SCM proc) {
    RawSCM a (stk[sp - 1]), b (stk[sp - 2]);
    if (a.is_fixnum() && b.is_fixnum()) {
        stk[sp - 2] = RawSCM::from_fixnum(a.to_fixnum() + b.to_fixnum());
        DISPATCH();
    }
    if (a.is(ObjTag::Real)) {
        double d = obj_raw<RealObj>(a)->val;
        stk[sp - 2] = v.heap().alloc_scm<RealObj>(d);
        DISPATCH();
    }
    SCM args[2] = {a.scm (), b.scm ()};
    stk[sp - 2] = slow_global_call(0, args, 2);
    RawSCM c (stk[sp - 1]);
    SCM l = v.cons(stk[sp - 1], SCM_EOL);  // bad: c is used below
    use(c);
    RawSCM d = RawSCM(stk[sp - 3]);
    sync_gc();  // bad
    v.apply(proc, stk, 2);  // bad: runs Scheme
    stk[sp - 3] = d;
    RawSCM e (stk[sp - 4]);
    if (e.is_undefined()) {
        sync_gc();
        v.error(v.sym_unbound_variable, nullptr, "unbound", v.list1(SCM_BOOL_F), SCM_BOOL_F);
    }
    stk[sp] = e;
    RawSCM g (stk[sp - 5]);
    SCM k = v.make_vector(3, SCM_BOOL_F);  // not a root: g is kept by stk[sp - 5]
    use(g);
    RawSCM h (stk[sp - 6]);
    stk[sp - 6] = v.heap().alloc_scm<PairObj>(h.scm (), SCM_EOL);
    return l;
}

// (an audit: the last statement of a block is a jump only at its own level;
// the condition of a block which ends with a jump runs on the path)
SCM f4(VM& v, SCM* stk, size_t sp) {
    RawSCM a (stk[sp - 1]);
    if (a.is_fixnum()) {
        sync_gc();  // bad: the block ends with a nested block, not a jump
        if (cond()) {
            stk[sp] = v.cons(stk[sp], SCM_EOL);
            DISPATCH();
        }
    }
    use(a);
    RawSCM b (stk[sp - 2]);
    if (v.make_vector(3, SCM_BOOL_F).is_true()) {  // bad: the condition runs before the jump
        DISPATCH();
    }
    use(b);
    RawSCM c (stk[sp - 3]);
    if (c.is_fixnum()) { sync_gc(); v.error(v.sym_unbound_variable, nullptr, "x", SCM_EOL, SCM_BOOL_F); }
    use(c);
    return SCM_EOL;
}

// (an audit: a block whose last statement is a conditional jump, a break or a
// continue may go on to the later uses)
SCM f5(VM& v, SCM* stk, size_t sp, int k, bool x) {
    RawSCM a (stk[sp - 1]);
    if (a.is_fixnum()) { sync_gc(); if (cond()) return SCM_EOL; }  // bad: conditional return, one line
    use(a);
    RawSCM b (stk[sp - 2]);
    switch (k) { case 1: stk[sp] = v.cons(stk[sp], SCM_EOL); break; }  // bad: break leaves the switch
    use(b);
    RawSCM c (stk[sp - 3]);
    for (int i = 0; i < 3; i++) { stk[sp] = v.cons(stk[sp], SCM_EOL); continue; }  // bad: the loop goes on
    use(c);
    RawSCM d (stk[sp - 4]);
    if (x) {
        sync_gc();  // bad: conditional return, multi-line
        if (cond()) return SCM_EOL;
    }
    use(d);
    return SCM_EOL;
}
