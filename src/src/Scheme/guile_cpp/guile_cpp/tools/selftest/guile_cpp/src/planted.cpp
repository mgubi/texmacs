void f1() {
    array<SCM> v1;
    static array<SCM> v2;
    const array<SCM>& v3 = g();
    hashmap<string, SCM> v4;
    hashset<SCM> v5;
    list<SCM> v6;
    array<PairObj*> v7;
    array<VmFrame> v8;
    array<VmFrameSnap> v9;
    array<SubrFn> v10;
    array<SmobTypeInfo> v11;
    mutable array<SCM> v12;
    auto v13 = array_from(p, n);
    auto& v14 = copy(x);
    array<array<SCM>> v15;
    hashmap<SCM,int> v16(0);
    array<SCM> v17, v18;
    std::vector<SCM> v19;
    array<SCM>v20;
    array< SCM > v21;
    array<SCM> *v22;
    auto v23 = array_list<SCM>({a, b});
    array<Obj *> v24;
    tuple<SCM,int> v25;
    array<pair<SCM,int>> v26;
    array<SCM> v27 = x; rooted_array<SCM> r;
    array<SCM> v28 =
        y;
    SCM* v29 = new SCM[10];
    array<ClosureObj*> v30 = f(); // not a root: ok
    array<int> notroot;
    struct S { array<SCM> m; };
    auto v31 = gvals.vec;
    for (array<SCM> v32: x) {}
    void g(array<SCM> param);
    array<SCM> fn_returning(int);
}
