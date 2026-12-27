// expect: TESTW0 = 4096
// A `~` on a literal its type holds exactly does nothing, and warns: 0.25 is an sp<B0>.
state main () [] {
    let quarter: sp<B0> = ~0.25;
    $tests::set_raw(slot: 0, value: quarter);
    done;
}
