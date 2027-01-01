// RSET puts OPR ERR out.
// keys: V77E R
// expect-lights: none

state main () {
    goto wait(for: 3s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
