// A T5 task that truly misses: DAP runs every 2 cs while MAIN selects P2 in and out, and P2's
// SLOW, a T3 task, runs a loop of some 2200 mct at interrupt level. T5RUPT can't come in a
// T3RUPT run, so a DAP due as SLOW starts waits for all of it, past its 2 cs (1707 mct).
// t5_select_late.moon is the same shape with nothing that long: it passes. Neither
// has a bound here: a late DAP delays MAIN, whose selects each bring the DSKY job a PROG.
// expect-error: 11:1 error[E1008]: task DAP's response has no bound, so it can't be shown within its every of 2 cs
// expect-error: 16:1 error[E1008]: task SLOW's response has no bound, so it can't be shown within its every of 20 cs

type Count = int in 0 .. 100;

task DAP (every: 2cs, timer: Timer::T5) {
    sub run() {
    }
}

task SLOW(every: 20cs) {
    sub run () {
        for i in 1..120 {
            $tests::set_raw(slot: 0, value: i);
        }
    }
}

program P1(number: 1) { }

program P2(number: 2) { SLOW }

state main () {
    $core::arm(DAP, at: $clock::now());
    goto to_two(n: 0);
}

state to_two (n: Count) {
    $core::select(P2);
    goto wait(for: 50cs) then goto to_one(n: n);
}

state to_one (n: Count) {
    $core::select(P1);
    if n < 3 {
        goto wait(for: 50cs) then goto to_two(n: saturate((n + 1) as Count));
    }
    $core::disarm(DAP);
    goto $tests::pass;
}
