// expect-error: error[E0804]: `helper` is a sub, and only a state can `goto`
state main () [] {
    helper();
    done;
}

sub helper() {
    goto main();
}
