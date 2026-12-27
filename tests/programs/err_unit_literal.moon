// Units come with phase 1b; until then a literal is a plain number.
// expect-error: error[E0003]: `2.5m`: units aren't supported yet
state main () [] {
    let a: sp<B3> = 2.5m;
    done;
}
