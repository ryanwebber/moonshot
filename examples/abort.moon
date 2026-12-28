// expect: TESTW0 = 30
// expect: PROGLITE = -16127
// expect-alarm: 04001
//
// Ending on purpose: `goto abort` and `goto restart`.
//
// Two states come with the runtime, and every program can `goto` them. `goto abort(alarm: c)`
// records the alarm, lights PROG, makes the outputs safe and ends the program: it's a save into
// the runtime's abort state, so a restart anywhere in it records the alarm once, and it's always
// safe after a `commit`, since nothing runs again. `goto restart(alarm: c)` records the alarm and
// restarts the computer on purpose: the state runs again from its entry, with its saved
// arguments, for a fault a fresh look may clear. Because the state runs again, a restart can't
// come after a `commit` (E0412). Either may end a `goto … else` block.
//
// Here a search for a radar lock tries four times, then gives up with an abort. The run ends with
// the alarm in FAILREG and PROG lit: PROGLITE is the lights word, and OCT 40400 is -16127.
const ALM_NO_LOCK: int = 0o4001;
const ALM_RADAR_HUNG: int = 0o4002;
const TRIES: int = 4;

// Illustrative: the signal the radar reports on each try. A real one reads an input.
sub signal(tries: int) -> int {
    return (10 * tries) as int;
}

state main () {
    goto search(tries: 0);
}

state search (tries: int) requires { tries < TRIES } {
    let reading = signal(tries: tries);
    if reading < 0 {
        // A radar that reads below zero is hung. A restart reads it again from the top, and
        // after three with no save between, the runtime aborts with alarm 1110 instead.
        goto restart(alarm: ALM_RADAR_HUNG);
    }
    $tests::set_raw(slot: 0, value: reading);
    if reading >= 50 {
        done;
    }
    goto search(tries: tries + 1) else {
        goto abort(alarm: ALM_NO_LOCK);
    }
}
