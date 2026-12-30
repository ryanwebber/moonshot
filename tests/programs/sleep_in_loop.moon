// Sleeps inside loops, from `@asm`: the segment each wakes into starts inside its loops, so WCET
// bounds it by the rest of the round to the innermost head, then each loop from its head with its
// whole bound. `main` sleeps under an `if` in a `for`, `inner` in a `while` inside a `for`.
// expect: ASSRTVAL = 10
state main () {
    var t: int = 0;
    for i in 0..3 {
        t = t + 1;
        if t > 2 {
            @asm(effect: repeatable) TC CLOCKNOW;
            @asm(effect: repeatable) TC SLEEPJOB;
        }
    }
    goto inner(t: clamp(t, lo: 0, hi: 10));
}

state inner (t: int in 0..10) {
    var s: int = t;
    for i in 0..2 {
        var n: int = 0;
        while n < 2 bound 5 {
            n = n + 1;
            @asm(effect: repeatable) TC CLOCKNOW;
            @asm(effect: repeatable) TC SLEEPJOB;
        }
        s = s + n;
    }
    $tests::exit_with(value: s);
    done;
}
