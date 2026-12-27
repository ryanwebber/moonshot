// `for` runs its body for each value in the inclusive range, nested and with negative bounds.
// expect: ASSRTVAL = 95
state main () [] {
    var sum: int = 0;
    for i in 1..10 {
        sum = sum + i;
    }
    // 55, then 3 x 3 = 9 more, then -3 + -2 + ... + 3 = 0, then 7 for a one-value range, then
    // 9 + 8 + 7.
    for i in 1..3 {
        for j in -1..1 {
            sum = sum + 1;
        }
    }
    for k in -3..3 {
        sum = sum + k;
    }
    for k in 7..7 {
        sum = sum + k;
    }
    // A counter that ends at the largest int doesn't overflow stepping past it.
    for k in 16381..16383 {
        sum = sum + 14;
        sum = sum - k + 16376;
    }
    $tests::exit_with(value: sum);
    done;
}
