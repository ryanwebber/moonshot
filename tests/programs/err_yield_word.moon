// expect-error: error[E0807]: `yield` waits `after` a time or `at` one, not `until`
state main () [] {
    yield until 2s;
    done;
}
