// The effects between `)` and `->` are known words, each once. `repeatable` is the default and
// isn't written.
// expect-error: error[E0413]: `fast` isn't an effect
// expect-error: error[E0413]: `once` is declared twice
// expect-error: error[E0413]: `repeatable` isn't written in a signature
state main () {
    a();
    commit b();
    c();
    done;
}

sub a() fast {}

sub b() once once {
    var x: int = 0;
    commit {
        @asm CA (x);
    }
}

sub c() repeatable {}
