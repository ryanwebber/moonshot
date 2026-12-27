// `yield after` sleeps the job for a time from now, and `yield at` until a time: each checks the
// mission clock when it wakes, so it never wakes early, and wakes within a few centiseconds.
// A deadline already past doesn't wait.
// expect: TESTW0 = 1
// expect: TESTW1 = 1
// expect: TESTW2 = 1
state main () [] {
    let start: time = $clock::now();
    yield after 2s;
    let woke: time = $clock::now();
    yield at start + 5s;
    let later: time = $clock::now();
    yield at start;
    let again: time = $clock::now();
    if woke - start >= 2s and woke - start <= 205cs {
        $tests::set_raw(slot: 0, value: 1);
    }
    if later - start >= 5s and later - start <= 505cs {
        $tests::set_raw(slot: 1, value: 1);
    }
    if again - later <= 2cs {
        $tests::set_raw(slot: 2, value: 1);
    }
    done;
}
