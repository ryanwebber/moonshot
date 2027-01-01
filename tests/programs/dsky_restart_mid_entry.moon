// A restart in the middle of a load's digits (the GOJAM 40 MCTs into KEYRUPT1, as pinball takes
// the 2) clears pinball's words, as Luminary's STARTSB2 does, and the keys work on after it:
// V01N09E shows the alarm code, which the load never wrote. Not in restart/, whose sweep would
// lose keys to its GOJAMs.
// keys: V21N09E 12 V01N09E
// max-time: 16s
// restart-at: KEYRUPT1, hit 9, after 40 cycles
// expect-dsky: VERB 01
// expect-dsky: NOUN 09
// expect-dsky: R1 _00000

state main () {
    goto wait(for: 11s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
