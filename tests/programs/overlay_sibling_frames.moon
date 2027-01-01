// Two calls one after the other: `second`'s frame takes the words `first`'s left, holding what
// `first` worked out. Under lower::Mutation::ReadBeforeWrite("second"), `second` reads `b` before
// writing it, and unpoisoned it reads `first`'s `a`, which holds the same 5: the run passes. The
// poison at `second`'s entry makes it read poison instead, so the poisoned run fails
// (crates/moonshot/tests/programs.rs).
// expect: ASSRTVAL = 10
sub first(n: int) -> int {
    let a = n + 1;
    return a;
}

sub second(n: int) -> int {
    let b = n + 1;
    return b;
}

state main () {
    let x = first(n: 4);
    let y = second(n: 4);
    $tests::exit_with(value: x + y);
    done;
}
