// `goto wait(for: d)` enters the next state a time from now, and `goto wait_until(time: t)` at
// a time: the entry checks the mission clock when it wakes, so it never wakes early, and wakes
// within a few centiseconds. A time already past doesn't wait. Each check that fails ends the
// test with its own code.
state main () {
    let start: time = $clock::now();
    goto wait(for: 2s) then goto two(start: start);
}

state two (start: time) {
    let woke: time = $clock::now();
    if woke - start < 2s or woke - start > 205cs {
        goto $tests::fail(code: 1);
    }
    goto wait_until(time: start + 5s) then goto five(start: start);
}

state five (start: time) {
    let later: time = $clock::now();
    if later - start < 5s or later - start > 505cs {
        goto $tests::fail(code: 2);
    }
    goto wait_until(time: start) then goto past(later: later);
}

state past (later: time) {
    let again: time = $clock::now();
    // A time already past still sleeps to the next T3 tick, and both reads count whole cs.
    if again - later > 3cs {
        goto $tests::fail(code: 3);
    }
    goto $tests::pass;
}
