// `goto … after` enters the new state a time from now, and `goto … at` at a time: the entry
// checks the mission clock when it wakes, so it never wakes early, and wakes within a few
// centiseconds. A time already past doesn't wait.
// expect: TESTW0 = 1
// expect: TESTW1 = 1
// expect: TESTW2 = 1
state main () {
    let start: time = $clock::now();
    goto wait(for: 2s) then goto two(start: start);
}

state two (start: time) {
    let woke: time = $clock::now();
    if woke - start >= 2s and woke - start <= 205cs {
        $tests::set_raw(slot: 0, value: 1);
    }
    goto wait_until(time: start + 5s) then goto five(start: start);
}

state five (start: time) {
    let later: time = $clock::now();
    if later - start >= 5s and later - start <= 505cs {
        $tests::set_raw(slot: 1, value: 1);
    }
    goto wait_until(time: start) then goto past(later: later);
}

state past (later: time) {
    let again: time = $clock::now();
    if again - later <= 2cs {
        $tests::set_raw(slot: 2, value: 1);
    }
    done;
}
