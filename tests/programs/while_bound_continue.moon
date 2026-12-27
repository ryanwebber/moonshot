// Under the continue policy, a `while` with no `else` whose bound runs out records alarm 03005
// and leaves the loop.
// on-error: continue
// expect-alarm: 03005
// expect: ASSRTVAL = 104
state main () [] {
    var n: int = 0;
    while n < 10 bound 4 {
        n = n + 1;
    }
    $tests::exit_with(value: n + 100);
    done;
}
