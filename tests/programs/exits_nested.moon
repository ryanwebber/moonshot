// Nested `then`s: an arm goes to a state with exits itself, and reads the outer arm's `let` and
// the caller's record. `count`'s arm nests one more, and both hand `count`'s return on.
// expect: TESTW0 = 11
// expect: TESTW1 = 5
// expect: TESTW2 = 4
type P = { a: int, b: int };
state main() {
    let p = P { a: 1, b: 10 };
    goto hold(n: 1) then {
        elapsed => {
            let q = p.a + p.b;
            goto hold(n: 2) then {
                elapsed => {
                    $tests::set_raw(slot: 0, value: q);
                    goto loop(i: 0);
                },
            }
        },
    }
}

state loop(i: int) {
    goto count(i: i, to: 4) then {
        reached(at) => {
            $tests::set_raw(slot: 2, value: at);
            $tests::set_raw(slot: 1, value: i + 5);
            done;
        },
    }
}

state count(i: int, to: int) exits { reached(at: int), } {
    if i >= to {
        exit reached(at: i);
    }
    goto hold(n: 0) then {
        elapsed => {
            goto hold(n: 0) then goto count(i: i + 1, ..);
        },
    }
}

state hold(n: int) exits { elapsed, } {
    exit elapsed;
}
