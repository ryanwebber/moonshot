// A pad var has no first value: the fresh start (PROGINIT) stores none of its words, and the
// run reads what the `// pad:` lines load, as the ground would. The load gives the words the
// literal rules give: -1.5m at B24 is a −0 high word over a negative low one. One writer stores
// to its pad var as to any `var`.
// pad: nav = Nav { position: [-1.5m, 2.0m, 0.0m], at: 1234cs }
// pad: REFSMMAT = [[0.5, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, -0.25]]
// pad: count = 3
// expect: TESTW0 = 1234
// expect: TESTW1 = 50
// expect: TESTW2 = -25
// expect: TESTW3 = -24
// expect: TESTW4 = 3
// expect: TESTW5 = 7
type Nav = { position: vec<dp<B24, m>>, at: time };
pad var nav: Nav;
pad var REFSMMAT: mat<dp<B1>>;
pad var count: int;

state main () {
    $tests::set_raw(slot: 0, value: saturate(nav.at as int));
    $tests::set_raw(slot: 1, value: saturate((REFSMMAT[0][0] * 100) as int));
    $tests::set_raw(slot: 2, value: saturate((REFSMMAT[2][2] * 100) as int));
    $tests::set_raw(slot: 3, value: saturate((nav.position[0] * 16 / 1m) as int));
    $tests::set_raw(slot: 4, value: count);
    count = 7;
    goto report;
}

state report () {
    $tests::set_raw(slot: 5, value: count);
    done;
}
