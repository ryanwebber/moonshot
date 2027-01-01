// A landing radar reading across restarts ($lr, runtime/hardware.agc): the job moves the antenna
// to position 2, asks for the range and reads it 12 cs later. A GOJAM clears channel 13, so a
// request in flight is lost and the rerun finds no reading: `read` asks again. A GOJAM in RADAREAD
// leaves LRSTAT +0, the same. Whatever the restart, the range read is RNRAD's 476 at low scale,
// 513.6 ft, with the antenna at position 2; any other fails with code 1 or 2.
// radar: range 476, discretes 40
// restart-at: LR.start.body, hit 1
// restart-at: LR::read.body, hit 1

job LR (priority: 20) {
    state start () {
        $lr::move_antenna(to: $lr::Antenna::Two);
        goto measure();
    }
}

state measure () {
    // Refused: one is in flight (a reading from before a restart), which read takes or drops.
    $lr::request(beam: $lr::Beam::Range);
    goto wait(for: 12cs) then goto read();
}

state read () {
    match $lr::range() {
        Some(r) => {
            if r.ft < 513.5ft or r.ft > 513.75ft {
                goto $tests::fail(code: 1);
            }
            if r.antenna != $lr::Antenna::Two {
                goto $tests::fail(code: 2);
            }
            goto $tests::pass;
        }
        None => {
            goto measure();
        }
    }
}

program P63 (number: 63) { LR }

state main () {
    goto $program::select(next: P63);
}
