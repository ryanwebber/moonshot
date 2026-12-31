// V05N09E shows the alarm codes (FAILREG), octal, in R1 to R3.
// keys: V05N09E
// expect-dsky: VERB 05
// expect-dsky: NOUN 09
// expect-dsky: R1 _04105
// expect-dsky: R2 _00000
// expect-dsky: R3 _00000
// expect-alarm: 4105

state main () {
    alarm(0o4105);
    goto wait(for: 2s) then goto finish;
}

state finish () {
    done;
}
