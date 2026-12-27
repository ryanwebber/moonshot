// expect-error: 8:14 error[E0111]: `n` can't be assigned: it's a parameter
state main () [] {
    f(n: 1);
    done;
}

sub f(n: int) {
    @asm TS (n);
}
