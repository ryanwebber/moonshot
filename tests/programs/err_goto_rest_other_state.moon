// `..` keeps the parameters a state already has, so it's only for a `goto` to the same state.
// expect-error: error[E0808]: `..` keeps the parameters of `main`, and this goes to `next`
state main () {
    goto next(n: 1, ..);
}

state next (n: int, m: int) {
    $tests::set_raw(slot: 0, value: n + m);
    done;
}
