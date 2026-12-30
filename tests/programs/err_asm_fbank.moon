// expect-error: error[E0303]: @asm can't name `FBANK`
sub f() {
    @asm(effect: repeatable) DXCH FBANK;
}

state main () {
    f();
    goto $tests::pass;
}
