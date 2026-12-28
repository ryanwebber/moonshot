// expect-error: error[E0810]: the `requires` of `descent` calls `arm`, which is `once`
// expect-error: error[E0810]: the `requires` of `hold` commits
// A `requires` runs at every `goto` into its state, so it can't act on the world.
sub arm(rate: int) once -> bool {
    commit {
        @asm CA (rate);
    }
    return rate < 0;
}

sub negative(rate: int) -> bool {
    return rate < 0;
}

state main () {
    goto descent(rate: -1) else {
        goto hold(rate: -1) else {
            done;
        }
    }
}

state descent (rate: int) requires { arm(rate: rate) } {
    done;
}

state hold (rate: int) requires { commit negative(rate: rate) } {
    done;
}
