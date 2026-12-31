// expect-error: error[E0106]: unknown module `$nope`
// expect-error: error[E0103]: unknown type `$lm::Mode`
// expect-error: error[E0103]: unknown type `$lm::rod_clicks`
// expect-error: error[E0103]: unknown type `$lm::Mode`
// expect-error: error[E0122]: `$lm::rod_clicks` isn't an enum, so it has no variants
// expect-error: error[E0106]: unknown module `$nope`
// A type path and a variant may name another module's type, `$m::Enum` and `$m::Enum::Variant`:
// the module must be one, and the type one it declares.
state main () {
    let a: $nope::Mode = 1;
    let b: Option<$lm::Mode> = None;
    let c: $lm::rod_clicks = 1;
    let d = $lm::Mode::Auto;
    let e = $lm::rod_clicks::X;
    match a {
        $nope::Mode::Auto => {}
        _ => {}
    }
    done;
}
