// Range analysis (semantics 3.2): what an `if` says about its operands holds on its branches,
// so a check it makes unnecessary there is removed, and the program still computes the same.
// `steps` divides only by a positive `d`; `bounded` adds two values the `if`s bound; `fall`
// is example 16.1's shape, a divisor negated under `hdot < 0`; in `total`, `i < n` keeps `i + 1` in
// `Count`, so neither the add nor the `as` is checked. A check that can still fail is
// kept, and fires: the last division by `z` raises 03003.
// expect: TESTW0 = 4
// expect: TESTW1 = 0
// expect: TESTW2 = 16000
// expect: TESTW3 = 3
// expect: TESTW4 = 16383
// expect: TESTW5 = 10
// expect-alarm: 03003
type Count = int in 0..100;

sub total(n: Count) -> int {
    var i: Count = 0;
    var sum: int = 0;
    while i < n bound 100 {
        sum = wrap(sum + i);
        i = (i + 1) as Count;
    }
    return sum;
}

sub steps(n: int, d: int) -> int {
    if d > 0 {
        return (n / d) as int;
    }
    return 0;
}

sub bounded(a: int, b: int) -> int {
    if a < 8000 and a > -8000 {
        if b < 8000 and b > -8000 {
            return a + b;
        }
    }
    return 16000;
}

sub fall(h: sp<B14, m>, hdot: sp<B9, m/s>) -> sp<B9, s> {
    if hdot < 0.0m/s {
        return saturate(h / -hdot);
    }
    return 0.0s;
}

// A job of its own, so that a failed check records its alarm and goes on.
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        var z: int = 0;
        $tests::set_raw(slot: 0, value: steps(n: 9, d: 2));
        $tests::set_raw(slot: 1, value: steps(n: 9, d: z));
        $tests::set_raw(slot: 2, value: bounded(a: 9000, b: 1));
        $tests::set_raw(slot: 3, value: (fall(h: 30.0m, hdot: -10.0m/s) / 1.0s) as int);
        $tests::set_raw(slot: 4, value: (9 / z) as int);
        $tests::set_raw(slot: 5, value: total(n: 5));
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}
