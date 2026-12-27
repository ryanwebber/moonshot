// A dp takes two test words, so slot 15 leaves it no room for its lower word.
// expect-error: error[E0208]: a `dp<B3>` at slot 15 doesn't fit in the 16 test words
state main () [] {
    let d: dp<B3> = 1.5;
    $tests::set_raw(slot: 15, value: d);
    done;
}
