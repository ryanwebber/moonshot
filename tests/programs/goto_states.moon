// `goto` enters a state afresh: its arguments are worked out in the old state, they become the
// new state's parameters, and its body starts at the top. A state may go to itself, and
// `goto S(a: x, ..)` gives some parameters and keeps the rest as they are.
// expect: TESTW0 = 6
// expect: TESTW1 = 3
// expect: TESTW2 = 4
// expect: TESTW3 = 1
state main () {
    goto count(left: 3, sum: 3, entries: 1, step: 1);
}

state count (left: int, sum: int, entries: int, step: int) {
    if left > 1 {
        goto count(left: left - step, sum: sum + left - step, entries: entries + 1, ..);
    }
    goto finish(total: sum, steps: entries + 1, last: true);
}

state finish (total: int, steps: int, last: bool) {
    $tests::set_raw(slot: 0, value: total);
    $tests::set_raw(slot: 1, value: steps - 1);
    $tests::set_raw(slot: 2, value: steps);
    if last {
        $tests::set_raw(slot: 3, value: 1);
    }
    done;
}
