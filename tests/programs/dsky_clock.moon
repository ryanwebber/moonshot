// V06N36E: the clock, in decimal: hours, minutes, centiseconds into the minute.
// keys: V06N36E
// expect-dsky: VERB 06
// expect-dsky: NOUN 36
// expect-dsky: R1 +00000
// expect-dsky: R2 +00000
// expect-lights: none

state main () {
    goto wait(for: 1s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
