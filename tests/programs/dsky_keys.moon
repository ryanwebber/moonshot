// Keys pressed while a program runs come in on KEYRUPT1, which starts nothing yet: pinball is
// phase 7's next piece. The program runs on undisturbed, and the DSKY shows what the fresh start
// left, every digit blank.
// keys: V35E
// expect-dsky: PROG blank
// expect-dsky: VERB blank
// expect-dsky: NOUN blank
// expect-dsky: R1 blank

state main () {
    // Past the last key, at 0.4 s.
    goto wait(for: 60cs) then goto finish;
}

state finish () {
    goto $tests::pass;
}
