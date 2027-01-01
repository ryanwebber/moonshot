// $lr against the harness's world (crates/harness/src/world.rs), NASSP's landing radar over a flat
// Moon: the LM hovers from 100 m, descending 2 m/s, moving 3 m/s along Y and -1 m/s along Z, with
// the antenna at position 2, vertical. The radar is 3 m below the LM's reference point and its range
// beam is 20.38° off the vertical, so the range is (h − 3 m) / cos 20.38° / 0.3048 ft: 339.5 ft at
// the start, 7.0 ft less each second. The job reads it and checks it against that, at the time the
// reading came in, within 3 ft; then the three velocities, each within 1 ft/s of the LM's velocity
// along its beam (the counts are truncated, 0.64 to 1.21 ft/s each): X, the vertical, -6.56 ft/s;
// Y, 6° off the LM's Y toward −Z, 10.13 ft/s; Z -2.23 ft/s. A failure's code says which check.
// world: altitude 100m, velocity -2 3 -1 m/s, mass 7000kg
// expect: TESTW0 = 1

type Feet = dp<B18, ft>;
type Fps  = dp<B15, ft/s>;

const RANGE_AT_0: Feet = ~339.49ft;
const FALLING: sp<B-3, ft/cs> = ~0.07ft/cs;   // 2 m/s along the beam, 1/cos 20.38°

job LR (priority: 20) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 11_340.0N);   // the LM's weight: it keeps its velocity
        goto measure(beam: $lr::Beam::Range);
    }
}

state measure (beam: $lr::Beam) {
    if not $lr::request(beam: beam) {
        goto $tests::fail(code: 1);
    }
    goto wait(for: 12cs) then goto read(beam: beam);
}

sub near(value: Fps, expected: Fps) -> bool {
    return value > expected - 1.0ft/s and value < expected + 1.0ft/s;
}

state read (beam: $lr::Beam) {
    match beam {
        $lr::Beam::Range => {
            match $lr::range() {
                Some(r) => {
                    let expected = saturate(RANGE_AT_0 - FALLING * saturate(r.at as sp<B14, cs>));
                    if r.ft < expected - 3.0ft or r.ft > expected + 3.0ft {
                        goto $tests::fail(code: 2);
                    }
                    if r.antenna != $lr::Antenna::Two {
                        goto $tests::fail(code: 3);
                    }
                }
                None => { goto $tests::fail(code: 4); }
            }
            goto measure(beam: $lr::Beam::VelX);
        }
        $lr::Beam::VelX => {
            match $lr::velocity() {
                Some(v) => {
                    if not near(value: v.fps, expected: ~-6.56ft/s) {
                        goto $tests::fail(code: 5);
                    }
                }
                None => { goto $tests::fail(code: 6); }
            }
            goto measure(beam: $lr::Beam::VelY);
        }
        $lr::Beam::VelY => {
            match $lr::velocity() {
                Some(v) => {
                    if not near(value: v.fps, expected: ~10.13ft/s) {
                        goto $tests::fail(code: 7);
                    }
                }
                None => { goto $tests::fail(code: 8); }
            }
            goto measure(beam: $lr::Beam::VelZ);
        }
        $lr::Beam::VelZ => {
            match $lr::velocity() {
                Some(v) => {
                    if not near(value: v.fps, expected: ~-2.23ft/s) {
                        goto $tests::fail(code: 9);
                    }
                }
                None => { goto $tests::fail(code: 10); }
            }
        }
    }
    $tests::set_raw(slot: 0, value: 1);
    goto $tests::pass;
}

program P64 (number: 64) { LR }

state main () {
    goto $program::select(next: P64);
}
