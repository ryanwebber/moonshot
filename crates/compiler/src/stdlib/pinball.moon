// The runtime's pinball (runtime/pinball/pinball.agc), as the DSKY job in <stdlib>/job.moon calls
// it (docs/proposals/dsky.md, section 5). Programs use `$dsky`.

// What pinball hands the DSKY job, once it has run what was due. `Display`: noun `number`'s
// registers, which the job's `noun` sets and `show` shows; `Load`: the crew keyed noun `number`'s
// registers, which the job's `load` stores; `Extended`: verb `number`, 40 up; `Program`: V37 and
// the program's `number`.
enum Key { Idle, Display, Load, Extended, Program }

type Request = { key: Key, number: int in 0 .. 99 };

// Runs the oldest of what is due (the lights test's end, the monitor's display, a key), or ends
// the job when nothing is.
sub next() -> Request {
    var key = Key::Idle;
    var number: int in 0 .. 99 = 0;
    // `key` is Idle, +0: each of pinball's calls takes +0 in A.
    @asm(effect: repeatable) CA (key);
    @asm(effect: repeatable) TC PINJKEY;
    @asm(effect: repeatable) TS (key);
    @asm(effect: repeatable) CA PINARG;
    @asm(effect: repeatable) TS (number);
    return Request { key: key, number: number };
}

// After `Display`: pinball goes on with the verb the noun was keyed for, or lights OPR ERR if there
// is no such noun.
sub show(found: bool) {
    var zero: int = 0;
    if found {
        @asm(effect: repeatable) CA (zero);
        @asm(effect: repeatable) TC PINSHOW;
    } else {
        @asm(effect: repeatable) CA (zero);
        @asm(effect: repeatable) TC PINNOSHW;
    }
}
