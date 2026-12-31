// V16N36E monitors the clock: R3 counts on, redisplayed about once a second.
// keys: V16N36E
// expect-dsky: VERB 16
// expect-dsky: NOUN 36
// expect-dsky: R1 +00000
// expect-dsky: R2 +00000
// expect-lights: none

state main () {
    goto wait(for: 3s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
