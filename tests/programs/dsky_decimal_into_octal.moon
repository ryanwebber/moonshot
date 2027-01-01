// A signed (decimal) word for N09, an octal noun, lights OPR ERR and asks again: the load starts
// over, flashing, and FAILREG keeps its codes.
// keys: V21N09E +12345E
// max-time: 14s
// expect-lights: FLASH OPRERR
// expect-dsky: VERB 21
// expect-dsky: NOUN 09

state main () {
    goto wait(for: 9s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
