// A `Job` handle is a constant, a `let`, a parameter or an argument, so the jobs a root's code
// can name are known when it's compiled: nothing that can be written later may hold one.
// expect-error: error[E0903]: a record field can't hold a `Job`
// expect-error: error[E0903]: an `Option`'s payload can't hold a `Job`
// expect-error: error[E0903]: a `var` can't hold a `Job`
job ROD(priority: 12) {
    state start () {
        done;
    }
}

type Held = { which: Job };

state main () {
    let maybe: Option<Job> = None;
    var j = ROD;
    $core::start(j);
    done;
}
