// One body's temporaries keep words of their own while they're live at once: `a` holds its
// value while `b` and `c` are worked out from it. A GOJAM anywhere in `main` runs it again from
// the top.
// expect: TESTW0 = 20
// restart-at: main.entry, hit 1, after 10 cycles
// restart-at: main.entry, hit 1, after 20 cycles
state main () {
    let a: int = 3;
    let b: int = a + 4;
    let c: int = b + a;
    $tests::set_raw(slot: 0, value: a + b + c);
    done;
}
