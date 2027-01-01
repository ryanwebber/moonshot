// V25N09E loads all three alarm words, one ENTER each; V03 shows the third in R1, V04 the
// first two in R1 and R2.
// keys: V25N09E 1E 2E 3E V04N09E V03E
// max-time: 24s
// expect-dsky: VERB 03
// expect-dsky: NOUN 09
// expect-dsky: R1 _00003
// expect-dsky: R2 _00002
// expect-lights: none
// expect-alarm: 1 2 3

state main () {
    goto wait(for: 19s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
