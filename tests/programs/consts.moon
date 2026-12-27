// expect-alarm: 04001 04002
// expect: ASSRTVAL = 1234
// A `const` is typed as a `let` of its value would be, may name one declared after it, and is
// folded into each use. An `int` one is an alarm code.
const TOTAL: int = BASE;
const BASE: int = 1234;
const DOWN: int = -BASE;
const ALM_LOW: int = 0o4001;
const ALM_HIGH: int = 0o4002;
const HALF: sp<B1> = 0.5;
// Widened from `sp<B1>` when it's folded.
const WIDE: sp<B3> = HALF;
const MINUS_HALF: sp<B3> = -HALF;
const STEP: sp<B3, m> = 1.5m;
const ARMED: bool = true;

state main () [] {
    alarm(ALM_LOW);
    check(ARMED, alarm: ALM_HIGH);
    alarm(ALM_HIGH);
    // 0.5 - 0.5 = 0, and 1.5 m twice is 3 m.
    let zero: sp<B3> = WIDE + MINUS_HALF;
    let stride: sp<B3, m> = STEP + STEP;
    var total = TOTAL + DOWN + BASE;
    if zero == 0.0 and stride == 3m {
        $tests::exit_with(value: total);
    }
    done;
}
