// `commit` on a repeatable call, or around a block with nothing `once` in it, is a warning.
// expect: TESTW0 = 5
state main () {
    let n = commit add(a: 2, b: 3);
    commit {
        $tests::set_raw(slot: 0, value: n);
        @asm(effect: repeatable) CA (n);
    }
    done;
}

sub add(a: int, b: int) -> int {
    return wrap(a + b);
}
