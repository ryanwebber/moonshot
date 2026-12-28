// Calling a `once` sub, or running a plain `@asm`, takes `commit` where it happens, inside `once`
// subs too.
// expect-error: error[E0410]: `pulse` is `once`, so calling it takes `commit`
// expect-error: error[E0410]: `counted` is `once`, so calling it takes `commit`
// expect-error: error[E0410]: a plain `@asm` is `once`, so it takes `commit`
// expect-error: error[E0410]: a plain `@asm` is `once`, so it takes `commit`
state main () {
    var n: int = 1;
    pulse();                            // a `once` call
    let a = counted(n: n) + 1;          // in an expression
    @asm CA (n);                        // a plain `@asm`
    @asm(effect: repeatable) CA (n);    // fine: it says it's repeatable
    done;
}

sub pulse() once {
    var x: int = 0;
    @asm CA (x);                        // `once` subs too
    commit {
        @asm TS (x);
    }
}

sub counted(n: int) once -> int {
    commit pulse();
    return n;
}
