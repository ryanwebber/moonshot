// Arms read what they capture in place: `main`'s `a` and `b` from `main`'s workspace, and the
// outer arm's `s` from the outer arm's. The inner `then` goes into the same target, `settle`,
// which writes only its own parameters and site, so a restart anywhere in the second run of
// `settle` or in either arm finds the captured values as the `goto` left them.
// expect: TESTW0 = 8
// expect: TESTW1 = 23
// expect: TESTW2 = 4
// restart-at: settle.entry, hit 2
// restart-at: settle.body, hit 2
// restart-at: main.then.settled.entry, hit 1
// restart-at: main.then.settled.body, hit 1
// restart-at: settle.save, hit 2, after 3 cycles
// restart-at: main.then.settled.then.settled.save, hit 1, after 2 cycles
// restart-at: main.then.settled.then.settled.entry, hit 1
// restart-at: main.then.settled.then.settled.body, hit 1
state main () {
    let a: int = 3;
    let b: int = 4;
    goto settle(n: 1) then {
        settled(v) => {
            let s = a + b + v;
            goto settle(n: 20) then {
                settled(w) => {
                    $tests::set_raw(slot: 0, value: s);
                    $tests::set_raw(slot: 1, value: w + a);
                    goto finish(k: b);
                },
            }
        },
    }
}

state settle (n: int) exits { settled(v: int), } {
    exit settled(v: n);
}

state finish (k: int) {
    $tests::set_raw(slot: 2, value: k);
    done;
}
