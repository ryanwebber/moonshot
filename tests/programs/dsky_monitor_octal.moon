// V11N09E monitors the first alarm word in octal, in R1; R2 and R3 are blank.
// keys: V11N09E
// expect-dsky: VERB 11
// expect-dsky: NOUN 09
// expect-dsky: R1 _00000
// expect-dsky: R3 ______
// expect-lights: none

state main () {
    goto wait(for: 4s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
