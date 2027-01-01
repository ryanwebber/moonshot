// $dps::set_thrust across restarts against the harness world, whose yaAGC drains THRUST into the
// DECA as NASSP's does (docs/nassp.md 2, burst drain). The LM starts at 100 m, 7,000 kg; the
// throttle goes to its weight, 11,340 N, then to half of it, and each time the PIPAs' X rate over
// 8 cs must be the thrust's: about 1.62 pulses a cs, then 0.81. A step sent twice (the drain took
// the first copy and a restart's THRFIN sent it again) gives 3.24, then 0: code 1 or 2. So does a
// step lost. The rates are checked with room for a frame's lump (1/60 s) either side. SETTHRST
// keeps THRUST DRIVE off from before it reads the counter until RELATCH (runtime/hardware.agc),
// so nothing drains mid-command; the THRSTEP2 lines GOJAM just after its TS THRUST.
// world: altitude 100m, mass 7000kg
// expect: TESTW0 = 1
// restart-at: THR.start.body, hit 1
// restart-at: THR::half.body, hit 1
// restart-at: THRSTEP2, hit 1, after 6 cycles
// restart-at: THRSTEP2, hit 2, after 6 cycles
// expect-timing: E1006

// The PIPAs' X pulses over a window, with its length in cs.
type Count = int in -100 .. 100;
type Cs = int in 0 .. 50;
type Window = { pulses: Count, cs: Cs };

sub rate_over(a: $pipa::Reading) -> Window {
    let b = $pipa::read();
    return Window { pulses: saturate(wrap(b.x - a.x) as Count), cs: saturate((wrap(b.at - a.at) as int) as Cs) };
}

job THR (priority: 20) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 11_340.0N);
        goto wait(for: 2cs) then goto settled(next: 1);
    }
}

// The thrust acts from the frame after the DECA took it: read from 2 cs on.
state settled (next: int) {
    let a = $pipa::read();
    goto wait(for: 8cs) then goto measure(a: a, next: next);
}

// 100 times the pulses, against the window: 162 a cs at the weight, 81 at half of it.
state measure (a: $pipa::Reading, next: int) {
    let w = rate_over(a: a);
    let rate = (100 * w.pulses) as int;
    if next == 1 {
        if rate < ((120 * w.cs) as int) or rate > ((210 * w.cs) as int) {
            goto $tests::fail(code: 1);
        }
        goto half;
    }
    if rate < ((40 * w.cs) as int) or rate > ((125 * w.cs) as int) {
        goto $tests::fail(code: 2);
    }
    $tests::set_raw(slot: 0, value: 1);
    goto $tests::pass;
}

state half () {
    $dps::set_thrust(value: 5_672.0N);
    goto wait(for: 2cs) then goto settled(next: 2);
}

program P66 (number: 66) { THR }

state main () {
    goto $program::select(next: P66);
}
