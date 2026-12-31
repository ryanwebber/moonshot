// V35E, the lights test: every digit 8 and every light on, for 5 s.
// keys: V35E
// expect-dsky: PROG 88
// expect-dsky: VERB 88
// expect-dsky: NOUN 88
// expect-dsky: R1 +88888
// expect-dsky: R2 +88888
// expect-dsky: R3 +88888
// expect-lamps: PROG TRACKER GIMBAL ALT NOATT VEL
// expect-lights: UPLINK KEYREL FLASH OPRERR

state main () {
    // Past the last key, at 0.3 s.
    goto wait(for: 1s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
