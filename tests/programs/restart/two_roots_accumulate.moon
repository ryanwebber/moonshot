// Two roots, each adding into a module-level `var` of its own across its saves, with both alive
// at every restart. A restart must resume each job at its own last save: a job resumed from an
// earlier save, or from its start, adds again what it already added, and its total comes out too
// big. (two_roots passes its counts in parameters, so it can't tell the two apart.)
// restart-at: COUNT.step.entry, hit 3    # COUNT mid-way, MAIN waiting
// restart-at: COUNT.step.body, hit 2    # COUNT's add stored, not yet saved
// restart-at: COUNT.step.save, hit 2, after 4 cycles    # mid-save
// restart-at: tick.body, hit 3    # MAIN's add stored, COUNT waiting
// restart-at: tick.save, hit 2, after 4 cycles
// expect: TESTW0 = 6
// expect: TESTW1 = 12
// expect-timing: E1006

var seen: int = 0;   // MAIN's
var total: int = 0;  // COUNT's

job COUNT (priority: 10) {
    state start () {
        goto step(n: 1);
    }

    state step (n: int) {
        total = total + n + n;
        if n < 3 {
            goto wait(for: 1cs) then goto step(n: n + 1);
        }
        $tests::set_raw(slot: 1, value: total);
        done;
    }
}

state main () {
    $core::start(COUNT);
    goto tick(k: 1);
}

state tick (k: int) {
    seen = seen + k;
    if k < 3 {
        goto wait(for: 1cs) then goto tick(k: k + 1);
    }
    $tests::set_raw(slot: 0, value: seen);
    done;
}
