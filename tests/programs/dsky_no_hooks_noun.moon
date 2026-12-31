// A program with no hooks: a noun not the runtime's lights OPR ERR, for a display and a load.
// keys: V21N40E
// expect-dsky: VERB 21
// expect-dsky: NOUN 40
// expect-lights: OPRERR

state main () {
    goto wait(for: 2s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
