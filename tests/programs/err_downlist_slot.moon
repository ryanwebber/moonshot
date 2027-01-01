// A downlist block fills the slots the runtime's list leaves to the program, by their
// Luminary names; a name the list doesn't have, or one the runtime sends itself, is an error,
// and so is a name that isn't a module-level var, or a field it doesn't have.
// expect-error: error[E0144]: the downlist has no slot `RANGE`
// expect-error: error[E0144]: the downlist has no slot `REDOCTR`
// expect-error: error[E0104]: no module-level `var` `here`
// expect-error: error[E0127]: `nav` has no field `v`
type Nav = { r: vec<dp<B24, m>>, at: time };

var nav: Nav = Nav { r: [0.0m, 0.0m, 0.0m], at: 0cs };

downlist {
    RANGE: nav.r,
    REDOCTR: nav.at,
    RN: here,
    VN: nav.v,
}

state main () {
    let here = 1;
    done;
}
