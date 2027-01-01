// The harness's world (crates/harness/src/world.rs) behind the DPS and the PIPAs: the LM starts at
// 100 m, 7,000 kg, and the throttle asks for its weight, 11,340 N. The THRUST counter drains into
// the DECA, which gives 904 pulses' worth (BITPERF rounds down), 11,329 N, so over one second the
// PIPAs count its 1.62 m/s of sensed velocity: about 162 pulses up, none across. A run that
// counts anything else fails with code 1 (up) or 2 (across). It needs THRUST DRIVE (channel 14
// bit 4) on from the fresh start: nothing in it restarts.
// world: altitude 100m, mass 7000kg
// expect: TESTW0 = 1

job HOVER (priority: 20) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 11_340.0N);
        // The DECA takes the pulses at the frame's end and the thrust acts from the next.
        goto wait(for: 10cs) then goto settled;
    }
}

state settled () {
    let a = $pipa::read();
    goto wait(for: 100cs) then goto measure(x: a.x, y: a.y, z: a.z);
}

state measure (x: int, y: int, z: int) {
    let b = $pipa::read();
    let up = wrap(b.x - x);
    if up < 160 or up > 163 {
        goto $tests::fail(code: 1);
    }
    if b.y != y or b.z != z {
        goto $tests::fail(code: 2);
    }
    $tests::set_raw(slot: 0, value: 1);
    goto $tests::pass;
}

program P66 (number: 66) { HOVER }

state main () {
    goto $program::select(next: P66);
}
