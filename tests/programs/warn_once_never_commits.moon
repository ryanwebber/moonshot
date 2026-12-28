// A sub declared `once` that commits nothing is a warning: the declaration may be deliberate,
// but it's probably stale. Its callers still commit.
// expect: TESTW0 = 3
state main () {
    let n = commit stale(n: 2);
    $tests::set_raw(slot: 0, value: n);
    done;
}

sub stale(n: int) once -> int {
    return wrap(n + 1);
}
