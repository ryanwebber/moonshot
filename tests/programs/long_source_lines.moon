// The compiler echoes each source line into the assembly as a comment. yaYUL reads a line 255
// bytes at a time and parses the rest of a longer one as the next line, so the echo is cut
// short: these lines are each longer than that, and the program still assembles and runs.
state main () {
    goto check(first_argument_of_many: 1, second_argument_of_many: 2, third_argument_of_many: 3, fourth_argument_of_many: 4, fifth_argument_of_many: 5, sixth_argument_of_many: 6, seventh_argument_of_many: 7, eighth_argument_of_many: 8, ninth_argument_of_many: 9);
}

state check (first_argument_of_many: int, second_argument_of_many: int, third_argument_of_many: int, fourth_argument_of_many: int, fifth_argument_of_many: int, sixth_argument_of_many: int, seventh_argument_of_many: int, eighth_argument_of_many: int, ninth_argument_of_many: int) {
    let total: int = first_argument_of_many + second_argument_of_many + third_argument_of_many + fourth_argument_of_many + fifth_argument_of_many + sixth_argument_of_many + seventh_argument_of_many + eighth_argument_of_many + ninth_argument_of_many; // and a long trailing comment past the limit
    if total == 45 {
        goto $tests::pass;
    }
    goto $tests::fail(code: 1);
}
