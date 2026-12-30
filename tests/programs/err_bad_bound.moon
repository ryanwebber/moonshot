// expect-error: 5:23 error[E0506]: a `while` bound must be at least 1, but this is 0
// expect-error: 8:23 error[E0506]: a `while` bound must be at least 1, but this is -2
state main () {
    var a: int = 0;
    while a < 3 bound 0 {
        a = a + 1;
    }
    while a < 3 bound -2 {
        a = a + 1;
    }
    done;
}
