// A decimal word needs all five digits: ENTER after two lights OPR ERR, and the load waits for the
// rest, flashing.
// keys: V21N09E +12E
// expect-lights: FLASH OPRERR
// expect-dsky: R1 +12___

state main () {
    goto wait(for: 2s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
