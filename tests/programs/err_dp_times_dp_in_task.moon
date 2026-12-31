// A task runs in T3RUPT, inhibited, and the interpreter is the interrupted job's: `dp * dp`, which
// runs on it, can't be in code a task reaches, even in a sub a job calls too; nor can `/` by a `dp`
// or `dot` or `cross`, nor those on a `vec<dp>`'s components. `dp` times `sp` can.
// expect-error: error[E0921]: `dp * dp` in code a task reaches
// expect-error: error[E0921]: `dp * dp` in code a task reaches
// expect-error: error[E0921]: `/` by a `dp` in code a task reaches
// expect-error: error[E0921]: `dot` in code a task reaches
// expect-error: error[E0921]: `cross` in code a task reaches
// expect-error: error[E0921]: `dp * dp` in code a task reaches
// expect-error: error[E0921]: `dp * dp` in code a task reaches
// expect-error: error[E0921]: `dp * dp` in code a task reaches
// expect-error: error[E0921]: `/` by a `dp` in code a task reaches
// expect-error: error[E0921]: `/` by a `dp` in code a task reaches
// expect-error: error[E0921]: `/` by a `dp` in code a task reaches
sub square(x: dp<B2>) -> dp<B4> {
    return x * x;
}

task TICK(every: 10cs) {
    sub run() {
        let a: dp<B2> = 1.5;
        let b: dp<B4> = a * (a as sp<B2>);
        let c = square(x: a);
        let e = a * a;
        let q = saturate(a / a);
        let v: vec<dp<B2>> = [a, a, a];
        let d = dot(v, v);
        let x = cross(v, v);
        // A `vec<dp>` times or divided by a `dp` runs on the interpreter once a component.
        let w = v * a;
        let u = saturate(v / a);
    }
}

state main () {
    let d = square(x: 0.5);
    $core::arm(TICK, at: $clock::now());
    done;
}
