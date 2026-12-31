// The monitor holds off while the keys are in use, and lights KEY REL.
// keys: V16N36E V
// expect-lights: KEYREL
// expect-dsky: VERB __
// expect-dsky: NOUN 36

state main () {
    goto wait(for: 3s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
