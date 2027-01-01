// semantics.md 16.4, a cycling job, shared data and a record: SERVICER integrates the
// accelerometers, passes the counters' last reading to its next cycle, and writes `nav`, a
// module-level record, at each save. Against 16.4 this:
//   - keeps `nav` in `sp`: a `vec<sp<B4, m>>` position and a `vec<sp<B9, m/s>>` velocity, where
//     16.4 has `vec<dp<…>>`. `vec<dp>` arithmetic is interpretive (phase 6). An `sp` product is a
//     `dp`, so each one says with `as` what it's stored as.
//   - calls `gravity`, a test sub that gives 1 m/s² down, where 16.4 calls an interpretive
//     program sub (phase 6).
//   - reads the counters with `pipa_counts`, a test sub, where 16.4 has `$pipa::counts()`
//     (bindings to hardware come later). A task, PIPAS, counts x into a `var` every 3 cs, where
//     the hardware counts each pulse (a task run costs about 1 cs of CPU, so one every 1 cs would
//     starve SERVICER), and y and z stay 0. `first_interval`'s save arms it, so the first reading
//     is zero.
//   - cycles every 2 cs, not every 2 s (`2cs` and `~0.02s` for `2s`, `~0.01s` for `1s`), so
//     that the sweep stays short, and passes after 3 cycles, where 16.4 cycles for ever:
//     `integrate` counts them in `cycles`.
//   - declares `period: 2cs`, the gap of its `wait_until` loop, which the load check can't work
//     out from `due + 2cs`, and a deadline of `2cs`, where 16.4 has `1500ms` (a deadline counts
//     whole cs).
//   - makes the scales and checks fit the one bank of code a program has until code banking
//     (phase 4b): PIPA_SCALE is `sp<B-5>`, so a product is at velocity's scale already, `was`
//     reads `nav` once, and only x counts.
// The last cycle checks what 16.4 promises: whatever a restart does, every pulse is counted
// once, so the x velocity is the counter's last reading times PIPA_SCALE, exactly. (PIPA_SCALE
// is 1/64 m/s and the counter counts in twos, so every change is a whole 1/32 m/s, which
// `sp<B9, m/s>` holds: nothing rounds.)
// restart-at: SERVICER::first_interval.save, hit 1, after 4 cycles    # arming PIPAS
// restart-at: SERVICER::integrate.entry, hit 2    # a cycle due, nav not yet written
// restart-at: SERVICER::integrate.body, hit 2    # nav written, not yet saved
// restart-at: SERVICER::integrate.save, hit 2, after 10 cycles    # mid save: nav and the next cycle
// restart-at: PIPAS.run.save, hit 2    # a count mid save
// expect-timing: E1006

type Position = vec<sp<B4, m>>;               // ±16 m
type Velocity = vec<sp<B9, m/s>>;             // ±512 m/s
type Cycles = int in 0 .. 3;

type NavState = {
    position: Position,
    velocity: Velocity,
    at:       time,
};

var nav: NavState = NavState {             // written by SERVICER
    position: [0.0m, 0.0m, 0.0m],
    velocity: [0.0m/s, 0.0m/s, 0.0m/s],
    at:       0cs,
};

const PIPA_SCALE: sp<B-5, m/s> = 0.015625m/s;  // velocity per pulse

var pipa_x: int = 0;                        // written by PIPAS

task PIPAS (every: 3cs) {
    sub run() {
        pipa_x = wrap(pipa_x + 2);
    }
}

sub pipa_counts() -> vec<int> {
    return [pipa_x, 0, 0];
}

sub gravity(at: Position) -> vec<sp<B14, m/s2>> {
    return [0.0m/s2, 0.0m/s2, -1.0m/s2];
}

job SERVICER(priority: 20, period: 2cs, deadline: 2cs, on_error: OnError::Restart) {
    state start () {
        goto first_interval;
    }
}

state first_interval () {
    let due = $clock::now() + 2cs;
    let last = pipa_counts();
    $core::arm(PIPAS, at: $clock::now());
    goto wait_until(time: due) then goto integrate(last: last, due: due, cycles: 0);
}

state integrate (last: vec<int>, due: time, cycles: Cycles) {   // runs at `due`
    let now    = pipa_counts();                        // repeatable: the counters as they are
    let pulses = wrap(now - last);                       // element by element; the counters wrap
    let dv     = (pulses * PIPA_SCALE) as Velocity;      // three S×S products, B14+B-5 = B9
    let was    = nav;                                    // one read of the record, not one a field
    let g      = gravity(at: was.position);
    let v      = was.velocity + dv + (g * ~0.02s) as Velocity;   // m/s + m/s + (m/s² × s)
    nav = NavState {                                     // one write: readers see the fields agree
        position: was.position + ((was.velocity + v) * ~0.01s) as Position,   // average velocity × 2 cs
        velocity: v,
        at:       due,
    };
    if cycles == 2 {
        $core::disarm(PIPAS);
        if v[0] != (now[0] * PIPA_SCALE) as sp<B9, m/s> {
            goto $tests::fail(code: 1);
        }
        goto $tests::pass;
    }
    let next = due + 2cs;
    goto wait_until(time: next) then goto integrate(     // saves nav and the next cycle together
        last: now,
        due: next,
        cycles: (cycles + 1) as Cycles,
    );
}

state main () {
    $core::start(SERVICER);
    done;
}
