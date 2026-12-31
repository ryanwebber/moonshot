// V32 (recycle) during a load.
// keys: V21N09E V32E
// expect-dsky: VERB 32
// expect-lights: none

state main () {
    goto wait(for: 4s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
