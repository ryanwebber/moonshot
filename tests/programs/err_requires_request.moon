// A `requires` is checked at every `goto` into its state, before anything is saved, so a request
// made in one would be the `goto`'s own, applied by its save.
// expect-error: error[E0810]: the `requires` of `guarded` calls `go`, which makes a request through `launch`
job ROD(priority: 12) {
    state start () {
        done;
    }
}

sub launch () {
    $core::start(ROD);
}

sub go () -> bool {
    launch();
    return true;
}

state guarded () requires { go() } {
    done;
}

state main () {
    goto guarded();
}
