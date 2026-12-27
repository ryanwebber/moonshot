// `if`, `else if` and `else`, nested, with each branch setting a different bit.
// expect: ASSRTVAL = 45
state main () [] {
    var r: int = 0;
    let a: int = 5;
    if a > 3 {
        r = r + 1;
    }
    if a > 7 {
        r = r + 2;
    } else {
        r = r + 4;
    }
    if a == 1 {
        r = r + 64;
    } else if a == 5 {
        if a != 4 {
            r = r + 8;
        }
        r = r + 32;
    } else {
        r = r + 128;
    }
    $tests::exit_with(value: r);
    done;
}
