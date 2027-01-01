// An arm reads its caller's parameters in place, from the caller's workspace, so an arm that
// goes back to its caller with two of them swapped writes the words it reads: the save copies
// each to a staging word first, as a `goto` to itself does. A GOJAM in the middle of the save
// redoes it from the staged values; one in the wait or the arm runs them again from `pair`'s,
// which nothing has written yet.
// expect: TESTW0 = 2
// expect: TESTW1 = 1
// expect: TESTW2 = 7
// restart-at: wait.entry, hit 1
// restart-at: pair.then.elapsed.entry, hit 1
// restart-at: pair.then.elapsed.body, hit 1
// restart-at: pair.save, hit 2
// restart-at: pair.save, hit 2, after 4 cycles
// restart-at: pair.save, hit 2, after 8 cycles
// expect-timing: E1006
state main () {
    goto pair(a: 1, b: 2, c: 7, swapped: false);
}

state pair (a: int, b: int, c: int, swapped: bool) {
    if swapped {
        $tests::set_raw(slot: 0, value: a);
        $tests::set_raw(slot: 1, value: b);
        $tests::set_raw(slot: 2, value: c);
        done;
    }
    goto wait(for: 2cs) then goto pair(a: b, b: a, swapped: true, ..);
}
