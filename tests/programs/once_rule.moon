// What the once rule accepts. An `@asm` without `effect: repeatable` is `once`, and so is a sub
// that runs one: `pulse` here. After a `once` call, a state may only move values, do arithmetic
// that can't fail, and branch on what it has, until it reaches a checkpoint.
// expect: TESTW0 = 42
// expect: TESTW1 = 62
// expect: TESTW2 = 1
// expect: TESTW3 = 2
state main () [] {
    var n: int = 20;
    let a = twice(n: 21);
    $tests::set_raw(slot: 0, value: a);
    let b = wrap(a + n);
    $tests::set_raw(slot: 1, value: b);
    if a > 40 {
        $tests::set_raw(slot: 2, value: 1);
        // A `goto` is a checkpoint too, if its arguments can't fail.
        goto after(n: wrap(b - 60));
    }
    done;
}

state after (n: int) [n] {
    $tests::set_raw(slot: 3, value: n);
    done;
}

// A sub's `once` call must be its last action: it may return what it made.
sub twice(n: int) -> int {
    let x = pulse(n: n);
    return x;
}

// A run of `@asm` instructions is one block, so only the last one must be last.
sub pulse(n: int) -> int {
    var x: int = n;
    @asm CA (x);
    @asm AD (x);
    @asm TS (x);
    return x;
}
