// The lights test ends after 5 s: the lights go off, the digits stay 8.
// keys: V35E
// expect-dsky: VERB 88
// expect-dsky: R3 +88888
// expect-lamps: none
// expect-lights: none

state main () {
    goto wait(for: 6s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
