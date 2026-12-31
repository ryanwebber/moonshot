// V34 (terminate) during a load ends it: VERB and NOUN stop flashing.
// keys: V21N09E V34E
// expect-dsky: VERB 34
// expect-lights: none

state main () {
    goto wait(for: 4s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
