// `w` declares an exit but never takes it: `main`'s site is saved, but no exit goes to its arm,
// so the arm isn't compiled.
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
    $tests::exit_with(value: 5);
    done;
}
