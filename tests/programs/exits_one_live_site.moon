// Of `w`'s two sites only the second is live, so it is the one site numbered and the exit has
// no table: it goes straight to the second site's arm.
// expect: ASSRTVAL = 222
state main () {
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
            $tests::exit_with(value: 222);
            done;
        },
    }
}

state w (n: int) exits { back, } {
    exit back;
}
