// The test words are 0 to 15.
// expect-error: error[E0208]: there is no test word 16
state main () [] {
    $tests::set_raw(slot: 16, value: 1);
    done;
}
