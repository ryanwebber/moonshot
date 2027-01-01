// $dps::set_thrust across restarts (docs/proposals/hardware.md 2): the throttle up to 12,000 N,
// up to 20,000 N, then down to 10,000 N, each 1 cs apart, checking the counter after each. yaAGC
// drains THRUST only in a world, so it holds every pulse the commands sent, and after each it must be
// the command itself (rounded down: 957, 1595, 797 pulses): a restart that sent a difference
// twice, or lost one, leaves it off. The hardware's drain doesn't matter to a restart: GOJAM and
// RSTHW clear THRUST DRIVE, so the counter holds still until RELATCH, after the staged write is
// finished. The slots are the counter after each command; a run that finds it off fails at once
// with code 1, 2 or 3.
// expect: TESTW0 = 957
// expect: TESTW1 = 1595
// expect: TESTW2 = 797
// restart-at: THR.start.body, hit 1
// restart-at: THR::up.body, hit 1
// restart-at: THR::down.body, hit 1

sub counter() -> int {
    var t: int = 0;
    @asm(effect: repeatable) CA THRUST;
    @asm(effect: repeatable) TS (t);
    return t;
}

job THR (priority: 20) {
    state start () {
        $dps::set_thrust(value: 12_000.0N);
        let t = counter();
        $tests::set_raw(slot: 0, value: t);
        if t != 957 {
            goto $tests::fail(code: 1);
        }
        goto wait(for: 1cs) then goto up;
    }
}

state up () {
    $dps::set_thrust(value: 20_000.0N);
    let t = counter();
    $tests::set_raw(slot: 1, value: t);
    if t != 1595 {
        goto $tests::fail(code: 2);
    }
    goto wait(for: 1cs) then goto down;
}

state down () {
    $dps::set_thrust(value: 10_000.0N);
    let t = counter();
    $tests::set_raw(slot: 2, value: t);
    if t != 797 {
        goto $tests::fail(code: 3);
    }
    goto $tests::pass;
}

program P66 (number: 66) { THR }

state main () {
    goto $program::select(next: P66);
}
