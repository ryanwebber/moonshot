// world: altitude 1000m, attitude 0 3 0 deg
// expect-world: needles 5 0 0 deg within 0.25 deg from 1s
//
// The FDAI's attitude error needles through the stdlib's `$fdai` (docs/nassp.md gap 13), as
// Luminary's NEEDLER drives them: `$fdai::show(e)` takes an error in body axes, P, Q and R, and
// sends each needle the change from what it shows, in steps of about 0.11 deg (5 × 2^-14 rev),
// limited to ±384 steps, 42 deg. Its first two calls enable the needles' counters (channel 12
// bit 6), and from the third on it drives them. A restart zeroes the needles, as it does
// Luminary's, and the next calls enable and drive them again.
//
// The needles are an output with one writer: the task or job that calls `$fdai::show` is the
// only one that may (E0905), and a program must list it (E0917). Call it every DAP cycle, as
// here: a T5 task in P66, every 10 cs, shows the error of the LM's attitude to a commanded one. The harness's world holds the LM at 3 deg about
// the inner gimbal, and the commanded attitude is 5 deg about the outer, so the needles show a
// P error of 5 deg and a Q error of -3 deg; `needles` in `expect-world:` checks every frame from
// 1 s on against the error the world works out, to a step and a bit (0.25 deg).

type Cdus = $imu::Cdus;

const COMMANDED_X: $imu::Angle = ~5.0deg;   // the outer gimbal's; the others' are 0

task NEEDLES (every: 10cs, timer: Timer::T5) {
    sub run() {
        let c = $imu::task_cdus();
        let m = $att::gimbal_to_body(cdus: c);
        let e = $att::to_body(m: m, d: Cdus { x: wrap(COMMANDED_X - c.x), y: -c.y, z: -c.z });
        $fdai::show(e: e);
    }
}

program P66 (number: 66) { NEEDLES }

state main () {
    $core::select(P66);   // which arms NEEDLES
    goto wait(for: 200cs) then goto check;
}

state check () {
    $core::select(P00);
    $core::disarm(NEEDLES);
    goto $tests::pass;
}
