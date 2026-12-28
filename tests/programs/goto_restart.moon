// `goto restart(alarm: code)` restarts the computer on purpose: it records the alarm, and the
// state runs again from its entry. Here the state restarts once, then finds the alarm it recorded.
// expect: TESTW0 = 7
// expect-alarm: 04003
state main () {
    var seen: int = 0;
    @asm(effect: repeatable) CA FAILREG;
    @asm(effect: repeatable) TS (seen);
    if seen == 0 {
        goto restart(alarm: 0o4003);
    }
    $tests::set_raw(slot: 0, value: 7);
    done;
}
