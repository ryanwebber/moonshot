// expect-error: error[E0811]: this `goto` may not meet the `requires` of `descent`
// expect-error: error[E0811]: this `goto` may not meet the `requires` of `report`
// expect-error: error[E0811]: this `goto` may not meet the `requires` of `window`
// A plain `goto` must be proven to meet the `requires`: range analysis can't see into a sub's
// result, and an `if` that tests something else proves nothing. With several conditions, the
// error names the ones not proven.
sub negative(rate: int) -> bool {
    return rate < 0;
}

state main () {
    var r: int = -2;
    if r < 0 {
        goto descent(rate: r);
    }
    goto report(n: r);
}

state descent (rate: int) requires { negative(rate: rate) } {
    goto window(alt: 30, rate: rate);
}

state report (n: int) requires { n > 0 } {
    done;
}

state window (alt: int, rate: int) requires { alt > 0, negative(rate: rate) } {
    done;
}
