// A module-level `var` has one writer: two jobs that store to it are an error.
// expect-error: error[E0905]: `count` is stored to by both `A` and `B`

var count: int = 0;

job A (priority: 5) {
    state start () {
        count = 1;
        done;
    }
}

job B (priority: 6) {
    state start () {
        count = 2;
        done;
    }
}

state main () {
    $core::start(A);
    $core::start(B);
    done;
}
