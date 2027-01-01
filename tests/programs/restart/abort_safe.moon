// An abort leaves the outputs where the abort program puts them (semantics 10.2), read back from
// the outputs themselves. BURN, in P63, turns the descent engine on and throttles to 20,000 N,
// and once WATCH has seen the counter there, aborts; P63's abort program SAFE runs SAFING, which
// turns the engine off and the throttle to 0 N, then selects P00. At the end, channel 11's last
// write has the engine off (bit 14, not 13), and the THRUST counter, which yaAGC drains only in
// a world, holds the last command: 0 pulses (-0, from 1595 - 1595). A restart anywhere must leave
// the same, since every restart re-issues the engine latch and finishes a staged throttle write.
// expect: THRUST = 0
// expect: SELPROG = 0
// expect: MODREG = 0
// expect-channel: 11 30000 20000
// expect-lamps: PROG
// expect-alarm: 01404
// expect-timing: E1006
// restart-at: BURN.start.body, hit 1    # the engine on, the throttle not yet
// restart-at: ABTCOMIT, hit 1, after 3 cycles
// restart-at: SAFING.start.body, hit 1    # the engine off, the throttle not yet

type Flag = int in 0 .. 1;
type Polls = int in 0 .. 20;
var burning: Flag = 0;    // BURN's: 1 once the engine is on at 20,000 N
var seen: Flag = 0;       // WATCH's: 1 once it has seen the counter at 20,000 N
var safed: Flag = 0;      // SAFING's: 1 once the outputs are safe

sub counter() -> int {
    var t: int = 0;
    @asm(effect: repeatable) CA THRUST;
    @asm(effect: repeatable) TS (t);
    return t;
}

job BURN(priority: 20) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 20_000.0N);
        burning = 1;
        goto hold(polls: 0);
    }

    state hold (polls: Polls) {
        if seen == 1 {
            goto abort(alarm: 0o1404);
        }
        if polls == 20 {
            goto $tests::fail(code: 1);
        }
        goto wait(for: 1cs) then goto hold(polls: saturate((polls + 1) as Polls));
    }
}

job SAFING(priority: 30) {
    state start () {
        $dps::engine_off();
        $dps::set_thrust(value: 0.0N);
        safed = 1;
        goto $program::select(next: P00);
    }
}

job WATCH(priority: 5) {
    state start () {
        goto burn(polls: 0);
    }

    state burn (polls: Polls) {
        if burning == 1 {
            if counter() != 1595 {
                goto $tests::fail(code: 2);
            }
            seen = 1;
            goto safe(polls: 0);
        }
        if polls == 20 {
            goto $tests::fail(code: 3);
        }
        goto wait(for: 1cs) then goto burn(polls: saturate((polls + 1) as Polls));
    }

    state safe (polls: Polls) {
        if safed == 1 {
            goto $tests::pass;
        }
        if polls == 20 {
            goto $tests::fail(code: 4);
        }
        goto wait(for: 1cs) then goto safe(polls: saturate((polls + 1) as Polls));
    }
}

program P63(number: 63, abort: SAFE) { BURN }

program SAFE(number: 70) { SAFING }

state main () {
    $core::start(WATCH);
    goto $program::select(next: P63);
}
