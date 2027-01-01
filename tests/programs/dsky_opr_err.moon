// A verb pinball doesn't have lights OPR ERR; RSET puts it out, and a digit 8 in an octal load
// is refused (OPR ERR again).
// keys: V77E
// expect-lights: OPRERR
// expect-dsky: VERB 77

state main () {
    goto wait(for: 2s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
