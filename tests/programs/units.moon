// Units are checked at compile time and take no code: a literal converts exactly to its
// place's unit (2s is 200cs), and `as` attaches or drops a unit without changing the word. An
// alias names a type with its unit.
// expect: TESTW0 = 200
// expect: TESTW1 = 2
// expect: TESTW2 = 4096
// expect: TESTW3 = 5120
// expect: TESTW4 = 3
// expect: TESTW5 = 1536
// expect: TESTW6 = 300
type Rate = sp<B5, m/s>;
sub speed(dist: sp<B14, m>, time: sp<B9, s>) -> Rate {
    return dist / time;
}
state main () [] {
    let wait: sp<B14, cs> = 2s;
    // 15ms is 1.5cs, which rounds to 2 (with a warning).
    let tick: sp<B14, cs> = 15ms;
    let turn: sp<B0, rev> = 90deg;
    let v: Rate = speed(dist: 1_200.0m, time: 120.0s);
    let n: int = 3;
    let held: sp<B14, cs> = n as sp<B14, cs>;
    let h: sp<B4, m> = 1.5m;
    let plain: sp<B4> = h as sp<B4>;
    $tests::set_raw(slot: 0, value: wait as sp<B14>);
    $tests::set_raw(slot: 1, value: tick as sp<B14>);
    $tests::set_raw(slot: 2, value: turn as sp<B0>);
    $tests::set_raw(slot: 3, value: v as sp<B5>);
    $tests::set_raw(slot: 4, value: held as sp<B14>);
    $tests::set_raw(slot: 5, value: plain);
    $tests::set_raw(slot: 6, value: (wait + 1s) as sp<B14>);
    done;
}
