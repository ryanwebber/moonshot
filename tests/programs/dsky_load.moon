// V21N09E loads R1 into the first alarm code (FAILREG), in octal; V01N09E shows it.
// keys: V21N09E 1234E V01N09E
// max-time: 19s
// expect-dsky: VERB 01
// expect-dsky: NOUN 09
// expect-dsky: R1 _01234
// expect-lights: none
// expect-alarm: 1234

state main () {
    goto wait(for: 14s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
