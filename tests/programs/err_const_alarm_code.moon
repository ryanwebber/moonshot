// expect-error: error[E0602]: `0o1202` is an alarm code the runtime uses: the runtime's are `0o1100` to `0o1277`
// expect-error: error[E0602]: `-0o4001` isn't an alarm code: a code is above zero
// expect-error: error[E0602]: `FRACTION` is a `sp<B3>`, but an alarm code is an `int`
// expect-error: error[E0602]: `FLAG` is a `bool`, but an alarm code is an `int`
// An `int` `const` is an alarm code if its value would be one written out.
const RUNTIME: int = 0o1202;
const NEGATIVE: int = -0o4001;
const FRACTION: sp<B3> = 0.5;
const FLAG: bool = true;
const GOOD: int = 0o4001;
state main () [] {
    alarm(RUNTIME);
    alarm(NEGATIVE);
    alarm(FRACTION);
    check(FLAG, alarm: FLAG);
    alarm(GOOD);
    done;
}
