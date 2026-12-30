// A `goto … then` in a branch range analysis finds dead gets no number and no row in its
// state's exit table, so the live sites after it keep their rows: `t`'s exit runs `t`'s arm.
// expect: ASSRTVAL = 333
state main () {
    goto s(k: 3);
}

state s (k: int) {
    let j: int = 3;
    if j > 100 {
        goto w(n: 1) then {
            back => {
                $tests::exit_with(value: 111);
                done;
            },
        }
    }
    goto w(n: 2) then {
        back => {
            goto t(m: 7);
        },
    }
}

state t (m: int) {
    goto w(n: 3) then {
        back => {
            $tests::exit_with(value: 333);
            done;
        },
    }
}

state w (n: int) exits { back, } {
    exit back;
}
