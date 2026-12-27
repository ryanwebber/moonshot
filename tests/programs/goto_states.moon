// `goto` enters a state afresh: its arguments are evaluated in the old state, its initialisers
// make its values from them, and its body starts at the top. A state may go to itself.
// expect: TESTW0 = 6
// expect: TESTW1 = 3
// expect: TESTW2 = 4
// expect: TESTW3 = 1
state main () [] {
    goto count(from: 3, total: 0);
}

state count (from: int, total: int) [
    left: int = from,
    sum: int = total + from,
    entries: int = 1,
] {
    entries = entries + 1;
    if left > 1 {
        goto count(from: left - 1, total: sum);
    }
    goto finish(total: sum, steps: entries + 2);
}

state finish (total: int, steps: int) [total, steps, last: bool = true] {
    $tests::set_raw(slot: 0, value: total);
    $tests::set_raw(slot: 1, value: steps - 1);
    $tests::set_raw(slot: 2, value: steps);
    if last {
        $tests::set_raw(slot: 3, value: 1);
    }
    done;
}
