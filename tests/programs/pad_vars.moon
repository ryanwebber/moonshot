// A pad var has no first value: the fresh start (PROGINIT) stores none of its words, since the
// ground loads them. Until the harness loads `// pad:` lines, a test's pad vars read the zeros
// yaAGC powers up with. One writer stores to its pad var as to any `var`.
// expect: TESTW0 = 0
// expect: TESTW1 = 0
// expect: TESTW2 = 7
type Nav = { position: vec<dp<B24, m>>, at: time };
pad var nav: Nav;
pad var REFSMMAT: mat<dp<B1>>;
pad var count: int;

state main () {
    $tests::set_raw(slot: 0, value: saturate((nav.at / 100) as int));
    let row = REFSMMAT[0];
    $tests::set_raw(slot: 1, value: saturate((row[0] * 100) as int));
    count = 7;
    goto report;
}

state report () {
    $tests::set_raw(slot: 2, value: count);
    done;
}
