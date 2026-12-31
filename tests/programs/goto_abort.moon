// `goto abort(alarm: code)` ends the program: it records the alarm, lights PROG, runs the
// program's `safe:` sub (none yet) and ends. What the state did before it stays done.
// expect: TESTW0 = 1
// expect-lamps: PROG
// expect-alarm: 04001
const ALM_SENSOR_HUNG: int = 0o4001;

state main () {
    $tests::set_raw(slot: 0, value: 1);
    goto abort(alarm: ALM_SENSOR_HUNG);
}
