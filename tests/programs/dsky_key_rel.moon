// The monitor holds off while the keys are in use, and lights KEY REL; KEY REL gives the display
// back to it, and it shows V16 N36 again.
// keys: V16N36E V K
// expect-lights: none
// expect-dsky: VERB 16
// expect-dsky: NOUN 36
// expect-dsky: R1 +00000

state main () {
    goto wait(for: 4s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
