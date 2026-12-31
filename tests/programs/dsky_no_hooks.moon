// A program with no hooks: V37 lights OPR ERR, as an extended verb and a noun not the runtime's
// do (dsky_opr_err, dsky_no_hooks_noun).
// keys: V37E12E
// expect-lights: OPRERR

state main () {
    goto wait(for: 2s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
