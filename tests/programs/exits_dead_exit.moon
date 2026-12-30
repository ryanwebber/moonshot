// `w`'s exit is in a branch range analysis finds dead: `main`'s site is saved, but its arm is
// never reached, so it isn't compiled.
// expect: ASSRTVAL = 5
state main () {
    goto w(n: 2) then {
        back => {
            $tests::exit_with(value: 111);
            done;
        },
    }
}

state w (n: int) exits { back, } {
    let j: int = 3;
    if j > 100 {
        exit back;
    }
    $tests::exit_with(value: 5);
    done;
}
