// A save reads the old state's words as it writes the new state's parameters: `pick`'s save
// writes `a` before it reads `y` for `b`, so `a` takes none of `pick`'s words, and a GOJAM in the
// middle of the save redoes it from a `y` that's still there.
// expect: TESTW0 = 7
// expect: TESTW1 = 4
// restart-at: target.save, hit 1, after 4 cycles    # `a` copied
// restart-at: target.save, hit 1, after 8 cycles    # `b` copied too
state main () {
    goto pick(x: 3);
}

state pick (x: int) {
    let y: int = x + 1;
    goto target(a: 7, b: y);
}

state target (a: int, b: int) {
    $tests::set_raw(slot: 0, value: a);
    $tests::set_raw(slot: 1, value: b);
    done;
}
