// `and`, `or` and `not`, as conditions and as values. The right of `and` and `or` runs only
// when it decides the result: `boom` ends the program if it's ever called.
// expect: ASSRTVAL = 1000
state main () [] {
    let t: bool = true;
    let f: bool = false;
    if f and boom() { $tests::exit_with(value: 1); }
    if t or boom() {} else { $tests::exit_with(value: 2); }
    if not (t and f) {} else { $tests::exit_with(value: 3); }
    if f or not t { $tests::exit_with(value: 4); }
    let both: bool = t and t;
    let either: bool = f or t;
    let neither: bool = not (f or f) and not f;
    let lt: bool = 2 < 3;
    var all: bool = both and either and neither and lt;
    if not all { $tests::exit_with(value: 5); }
    all = f;
    if all { $tests::exit_with(value: 6); }
    if both == either {} else { $tests::exit_with(value: 7); }
    if both != f {} else { $tests::exit_with(value: 8); }
    if is_odd(n: 3) and not is_odd(n: 4) {} else { $tests::exit_with(value: 9); }
    $tests::exit_with(value: 1000);
    done;
}

sub boom() -> bool {
    $tests::exit_with(value: 999);
    return true;
}

sub is_odd(n: int) -> bool {
    var left: int = n;
    var odd: bool = false;
    while left > 0 bound 100 {
        left = left - 1;
        odd = not odd;
    }
    return odd;
}
