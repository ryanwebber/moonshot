// expect-alarm: 01406
// expect: TESTW0 = 600
// expect: TESTW1 = 1000
// expect: TESTW2 = 70
// expect: SELPROG = 0
// expect: MODREG = 0
//
// Programs: which jobs and tasks run together, selected one at a time, as P63 and P64 were.
//
// `program NAME (number: n, abort: A) { J, T, … }` declares one, listing jobs and tasks. Its
// number, 0 to 99, is what the DSKY's PROG shows while it's selected. `goto $program::select(next:
// P)` selects one with the state's save: it stops the jobs and disarms the tasks of the old program
// that `P` doesn't list, then starts and arms those it does. A root no program lists, as `MAIN`,
// goes on through every select. At a fresh start `P00`, the idle program, which lists nothing, is
// selected.
//
// An abort (`goto abort(alarm: a)`, or a failed check under `OnError::Abort`) ends the root that
// failed and selects its program's `abort`, `P00` if it names none. An abort program makes the
// outputs safe, so the compiler holds its jobs to rules: each outranks every job outside the abort
// programs, and it doesn't wait, commit an action or reach a check that can fail, since a restart
// runs it again and an abort inside it has nowhere left to go. An output, such as the engine, has
// one writer in each program, and only roots a program lists command one: an abort stops the
// others.
//
// Here `main` selects P63, whose `BRAKING` lights the engine and brings the altitude down 500 m
// every 2 cs. Below 1500 m it selects P64, which stops it and starts `APPROACH`. `APPROACH` reads
// the last altitude `BRAKING` committed and steps it down, until a reading under its 800 m limit
// aborts with 01406. P64's abort is `SAFE`, so `SAFING` runs next, ahead of everything: it shuts
// the engine down, notes the altitude, and selects P00.

var altitude: int = 3000;               // BRAKING's

job BRAKING (priority: 25) {
    state start () {
        $dps::engine_on();
        goto descend();
    }

    state descend () {
        altitude = wrap(altitude - 500);
        if altitude < 1500 {
            goto $program::select(next: P64);
        }
        goto wait(for: 2cs) then goto descend;
    }
}

job APPROACH (priority: 25) {
    state start () {
        goto step(h: altitude);
    }

    state step (h: int) {
        $tests::set_raw(slot: 0, value: h);
        if h < 800 {
            goto abort(alarm: 0o1406);
        }
        goto wait(for: 2cs) then goto step(h: wrap(h - 200));
    }
}

job SAFING (priority: 30) {
    state start () {
        $dps::engine_off();
        $tests::set_raw(slot: 1, value: altitude);
        $tests::set_raw(slot: 2, value: 70);
        goto $program::select(next: P00);
    }
}

program P63 (number: 63, abort: SAFE) { BRAKING }

program P64 (number: 64, abort: SAFE) { APPROACH }

program SAFE (number: 70) { SAFING }

state main () {
    goto $program::select(next: P63);
}
