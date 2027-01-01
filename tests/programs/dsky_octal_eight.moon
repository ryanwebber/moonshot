// An 8 or 9 in an octal word is refused with OPR ERR; the load still waits for its data.
// keys: V21N09E 8
// expect-lights: FLASH OPRERR
// expect-dsky: VERB 21
// expect-dsky: NOUN 09
// expect-dsky: R1 ______

state main () {
    goto wait(for: 3s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
