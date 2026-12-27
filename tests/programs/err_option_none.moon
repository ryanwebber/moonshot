// expect-error: error[E0132]: `None` needs a type from its place
// expect-error: error[E0132]: `None` needs a type from its place
// expect-error: error[E0132]: `None` needs a type from its place
state main () [] {
    let a = None;
    let b: Option<int> = None;
    let c = match b {
        Some(_) => None,
        None => None,
    };
    done;
}
