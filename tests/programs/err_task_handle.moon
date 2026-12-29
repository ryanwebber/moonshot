// A `Task` handle is a constant, a `let`, a parameter or an argument, as a `Job` one is: nothing
// written later holds one, so the tasks a root's code can arm are known when it's compiled.
// expect-error: error[E0903]: a `var` can't hold a `Task`
// expect-error: error[E0903]: an `Option`'s payload can't hold a `Task`
task STAMP {
    sub run() {}
}

state main () {
    var last = STAMP;
    let maybe: Option<Task> = None;
    done;
}
