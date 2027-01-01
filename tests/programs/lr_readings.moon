// $lr against fixed readings (docs/proposals/hardware.md 5.2): the radar answers range 476 and
// velocity counts 12288, 12300 and 12200, with channel 33 saying data good, low scale and the
// antenna at position 2 (bit 6 set: not at 1). The job asks for each beam in turn, waits 12 cs and
// reads it: the range is 476 × 1.079 ft, 513.6 ft; the velocities 0, 12 × 1.211975 ft/s (14.54)
// and −88 × 0.866807 ft/s (−76.28). A second request while one is in flight is refused, and until
// the reading is in, `range` is None. A failure's code says which check.
// radar: range 476, velocity 12288 12300 12200, discretes 40
// expect: TESTW0 = 1

job LR (priority: 20) {
    state start () {
        if not $lr::request(beam: $lr::Beam::Range) {
            goto $tests::fail(code: 1);
        }
        if $lr::request(beam: $lr::Beam::Range) {
            goto $tests::fail(code: 2);
        }
        match $lr::range() {
            Some(r) => { goto $tests::fail(code: 3); }
            None => {}
        }
        goto wait(for: 12cs) then goto range;
    }
}

state range () {
    match $lr::range() {
        Some(r) => {
            if r.ft < 513.5ft or r.ft > 513.75ft {
                goto $tests::fail(code: 4);
            }
            if r.antenna != $lr::Antenna::Two {
                goto $tests::fail(code: 5);
            }
        }
        None => { goto $tests::fail(code: 6); }
    }
    match $lr::velocity() {
        Some(v) => { goto $tests::fail(code: 7); }
        None => {}
    }
    if not $lr::request(beam: $lr::Beam::VelX) {
        goto $tests::fail(code: 8);
    }
    goto wait(for: 12cs) then goto vel_x;
}

state vel_x () {
    match $lr::velocity() {
        Some(v) => {
            if v.beam != $lr::Beam::VelX or v.fps != 0.0ft/s {
                goto $tests::fail(code: 9);
            }
        }
        None => { goto $tests::fail(code: 10); }
    }
    match $lr::range() {
        Some(r) => { goto $tests::fail(code: 11); }
        None => {}
    }
    if not $lr::request(beam: $lr::Beam::VelY) {
        goto $tests::fail(code: 12);
    }
    goto wait(for: 12cs) then goto vel_y;
}

state vel_y () {
    match $lr::velocity() {
        Some(v) => {
            if v.beam != $lr::Beam::VelY or v.fps < 14.5ft/s or v.fps > 14.625ft/s {
                goto $tests::fail(code: 13);
            }
        }
        None => { goto $tests::fail(code: 14); }
    }
    if not $lr::request(beam: $lr::Beam::VelZ) {
        goto $tests::fail(code: 15);
    }
    goto wait(for: 12cs) then goto vel_z;
}

state vel_z () {
    match $lr::velocity() {
        Some(v) => {
            if v.beam != $lr::Beam::VelZ or v.fps < -76.375ft/s or v.fps > -76.25ft/s {
                goto $tests::fail(code: 16);
            }
        }
        None => { goto $tests::fail(code: 17); }
    }
    match $lr::antenna() {
        Some(a) => {
            if a != $lr::Antenna::Two {
                goto $tests::fail(code: 18);
            }
        }
        None => { goto $tests::fail(code: 19); }
    }
    $tests::set_raw(slot: 0, value: 1);
    goto $tests::pass;
}

program P63 (number: 63) { LR }

state main () {
    goto $program::select(next: P63);
}
