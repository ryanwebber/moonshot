// expect-error: error[E0809]: `goto S(…)` ends at its arguments, not `until`
state main () {
    goto main() until 2s;
}
