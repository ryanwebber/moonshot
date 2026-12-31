// Ranged types (semantics 2.5). `as` into a range checks the value is in it, and `saturate(…)`
// moves it to the nearer end; `clamp` with constant ends gives a value of that range, which goes
// where the range is wanted without a check. A `for` counter has its loop's range.
// expect-alarm: 03004 03004 03004
// expect: TESTW0 = 5
// expect: TESTW1 = 7
// expect: TESTW2 = 0
// expect: TESTW3 = 7
// expect: TESTW4 = 0
// expect: TESTW5 = 3
// expect: TESTW6 = 12
// expect: TESTW7 = 8192
// expect: TESTW8 = 6
// expect: TESTW9 = 7
// expect: TESTW10 = 3
// A job of its own, so that a failed check records its alarm and goes on.
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        let five: int = 5;
        let big: int = 30;
        let small: int = -4;
        $tests::set_raw(slot: 0, value: five as Slot);
        $tests::set_raw(slot: 1, value: saturate(big as Slot));
        $tests::set_raw(slot: 2, value: saturate(small as Slot));
        // Checked: the alarm, then the nearer end, under `Continue`.
        $tests::set_raw(slot: 3, value: big as Slot);
        $tests::set_raw(slot: 4, value: small as Slot);
        let s: Slot = clamp(five - 2, lo: 0, hi: 7);
        $tests::set_raw(slot: 5, value: s);
        // A ranged value widens to its base, and arithmetic on it forgets the range.
        $tests::set_raw(slot: 6, value: s + 9);
        let three_quarters: sp<B0> = 0.75;
        let half: sp<B0> in -0.5..0.5 = saturate(three_quarters as Half);
        $tests::set_raw(slot: 7, value: half);
        var total: int = 0;
        for i in 1..3 {
            total = total + slot_of(i: i);
        }
        $tests::set_raw(slot: 8, value: total);
        // A range can be written in the `as`, and is then the type of its value.
        $tests::set_raw(slot: 9, value: saturate(big as int in 0..7));
        let r = five as int in -3..3;
        $tests::set_raw(slot: 10, value: r);
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}

type Slot = int in 0..7;
type Half = sp<B0> in -0.5..0.5;

sub slot_of(i: Slot) -> Slot {
    return i;
}
