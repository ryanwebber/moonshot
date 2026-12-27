// A state's values start as its initialisers make them, and its body reads and assigns them.
// expect: TESTW0 = 3
// expect: TESTW1 = 13
// expect: TESTW2 = 1
state main () [
    count: int = 3,
    total: dp<B14> = 7,
    seen: bool = false,
] {
    $tests::set_raw(slot: 0, value: count);
    while count > 0 bound 3 {
        total = total + 2;
        count = count - 1;
    }
    seen = total == 13;
    $tests::set_raw(slot: 1, value: total);
    if seen {
        $tests::set_raw(slot: 2, value: 1);
    }
    done;
}
