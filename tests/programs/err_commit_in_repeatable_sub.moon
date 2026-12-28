// A sub that commits an action must be declared `once`, so its callers commit too.
// expect-error: error[E0411]: `fire` commits an action, so it must be declared `once`
// expect-error: error[E0411]: `relay` commits an action, so it must be declared `once`
state main () {
    fire(n: 2);
    var m: int = relay(n: 1);
    done;
}

sub fire(n: int) {
    var x: int = n;
    commit {
        @asm CA (x);
    }
}

sub pulse() once {
    var x: int = 0;
    commit {
        @asm CA (x);
    }
}

sub relay(n: int) -> int {
    commit pulse();
    return n;
}
