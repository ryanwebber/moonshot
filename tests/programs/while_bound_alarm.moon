// A `while` with no `else` whose bound runs out records alarm 03005 and, under the abort
// policy, ends the program there.
// expect-alarm: 03005
// expect: ASSRTVAL = 4
state main () [] {
    var n: int = 0;
    while n < 10 bound 4 {
        n = n + 1;
        @asm(effect: repeatable) CAE (n);
        @asm(effect: repeatable) XCH ASSRTVAL;
    }
    $tests::exit_with(value: 1000);
    done;
}
