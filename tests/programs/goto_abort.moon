// `goto abort(alarm: code)` ends the program: it records the alarm, lights PROG, runs the
// program's `safe:` sub (none yet) and ends. What the state did before it stays done. PROGLITE
// is the word of the caution and status lights: PROG lit is OCT 40400, -16127 as a signed word.
// expect: TESTW0 = 1
// expect: PROGLITE = -16127
// expect-alarm: 04001
const ALM_SENSOR_HUNG: int = 0o4001;

state main () {
    $tests::set_raw(slot: 0, value: 1);
    goto abort(alarm: ALM_SENSOR_HUNG);
}
