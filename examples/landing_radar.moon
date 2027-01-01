// The landing radar, $lr, over the harness's flat Moon (the world: header): the LM hovers at 60 m
// and sinks at 1 m/s, the way P66 would fly it. The job points the antenna at position 2, straight
// down for the landing, waits until it is there, then asks for the range and, 12 cs later, reads
// it: RADARUPT brings the reading about 90 ms after the request, and the clock counts whole
// centiseconds. The range beam is 20.38° off the antenna's axis, so the altitude is the range
// × cos 20.38°, less the radar's 3 m below the LM's reference point. Then the velocity beam X, the
// vertical at position 2: the LM sinking is a negative count from the radar's bias. A reading that
// isn't in or isn't good (data good clear at the request and at RADARUPT, the scale unchanged, the
// antenna at a position) is None, and the job asks again.
// world: altitude 60m, velocity -1 0 0 m/s, mass 7000kg

type Feet = dp<B18, ft>;

const COS_RANGE_BEAM: sp<B0> = ~0.9374;   // cos 20.38°

job ALT (priority: 20) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 11_340.0N);   // the LM's weight in lunar gravity: it keeps sinking at 1 m/s
        $lr::move_antenna(to: $lr::Antenna::Two);
        goto antenna();
    }
}

state antenna () {
    match $lr::antenna() {
        Some(at) => {
            if at == $lr::Antenna::Two {
                goto altitude();
            }
        }
        None => {}
    }
    goto wait(for: 12cs) then goto antenna();   // it takes seconds to move
}

state altitude () {
    $lr::request(beam: $lr::Beam::Range);   // false: one is in flight already
    goto wait(for: 12cs) then goto read_altitude();
}

state read_altitude () {
    match $lr::range() {
        Some(r) => {
            // 57 m is 187 ft; the reading is a fraction of a second into the descent.
            let h: Feet = r.ft * COS_RANGE_BEAM;
            if h < 180.0ft or h > 188.0ft {
                goto $tests::fail(code: 1);
            }
            goto sink_rate();
        }
        None => {
            goto altitude();
        }
    }
}

state sink_rate () {
    $lr::request(beam: $lr::Beam::VelX);
    goto wait(for: 12cs) then goto read_sink_rate();
}

state read_sink_rate () {
    match $lr::velocity() {
        Some(v) => {
            // 1 m/s is 3.28 ft/s; a count is 0.644 ft/s, and the radar truncates.
            if v.fps < -4.0ft/s or v.fps > -2.5ft/s {
                goto $tests::fail(code: 2);
            }
            goto $tests::pass;
        }
        None => {
            goto sink_rate();
        }
    }
}

program P66 (number: 66) { ALT }

state main () {
    goto $program::select(next: P66);
}
