// `goto … then` with arms that bind an exit's values and read the caller's: `base` is taken
// at the goto and saved with `pick`, and `second`'s `k` too, at a second site of `pick`.
// expect: TESTW0 = 7
// expect: TESTW1 = 2
state main() {
    let base: int = 5;
    goto pick(n: 3) then {
        big(v) => {
            $tests::set_raw(slot: 0, value: v + base);
            goto second(k: base);
        },
        small => {
            done;
        },
    }
}

state second(k: int) {
    goto pick(n: 0) then {
        big(_) => { done; }
        small => {
            $tests::set_raw(slot: 1, value: k - 3);
            done;
        }
    }
}

state pick(n: int)
exits {
    big(v: int),
    small,
} {
    if n > 1 {
        exit big(v: n - 1);
    }
    exit small;
}
