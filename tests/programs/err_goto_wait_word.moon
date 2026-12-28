// expect-error: error[E0809]: `goto` waits `after` a time or `at` one, not `until`
state main () {
    goto main() until 2s;
}
