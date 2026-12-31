// V33 (proceed) during a load ends it without data.
// keys: V21N09E V33E
// expect-dsky: VERB 33
// expect-lights: none

state main () {
    goto wait(for: 4s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
