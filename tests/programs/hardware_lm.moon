// The LM's switches through $lm (docs/proposals/hardware.md). AUTO until 0.5 s, then ATT HOLD
// (channel 31 bit 13 clear). The ROD switch, channel 16, clicks up once and down twice, each
// click released before the next: MARKRUPT counts +1, -1, -1, and the releases count nothing.
// input: 50cs 31 67777
// input: 60cs 16 00040
// input: 65cs 16 00000
// input: 70cs 16 00100
// input: 75cs 16 00000
// input: 80cs 16 00100
// input: 85cs 16 00000
// expect: TESTW0 = 0
// expect: TESTW1 = 0
// expect: TESTW2 = -1
// expect: TESTW3 = 1

sub flag(b: bool) -> int {
    if b {
        return 1;
    }
    return 0;
}

state main () {
    $tests::set_raw(slot: 0, value: $lm::rod_clicks());
    $tests::set_raw(slot: 1, value: flag(b: $lm::att_hold()));
    goto wait_until(time: 100cs) then goto finish;
}

state finish () {
    $tests::set_raw(slot: 2, value: $lm::rod_clicks());
    $tests::set_raw(slot: 3, value: flag(b: $lm::att_hold()));
    goto $tests::pass;
}
