//! Units generate no code (semantics 2.2): a program with units assembles to the same words as
//! the one without them, once the literals are written in the unit their place has.

use moonshot::{Options, compile_source};

/// The assembly with its comments and blank lines dropped: comments name source positions,
/// which move when the units are taken out.
fn code(name: &str, text: &str) -> Vec<String> {
    let compilation = compile_source(name, text, Options::default());
    let assembly = compilation
        .assembly()
        .filter(|_| !compilation.has_errors())
        .unwrap_or_else(|| panic!("{name}:\n{}", compilation.render_diagnostics()));
    assembly
        .lines()
        .map(|line| line.split('#').next().unwrap_or("").trim_end().to_string())
        .filter(|line| !line.is_empty())
        .collect()
}

const WITH_UNITS: &str = "
sub speed(dist: dp<B24, m>, time: sp<B9, s>) -> sp<B9, m/s> {
    return (dist as sp<B14, m>) / time;
}
sub accel(dv: sp<B9, m/s>, dt: sp<B9, s>) -> sp<B4, m/s2> {
    return saturate((dv / dt) as sp<B4, m/s2>);
}
state main () [] {
    let h: dp<B24, m> = 15_000.0m;
    let t: sp<B9, s> = 2.5s;
    let wait: sp<B14, cs> = 2s;
    var v: sp<B9, m/s> = speed(dist: h - 120.0m, time: t);
    if v > 5.0m/s {
        v = clamp(v - 0.5m/s, lo: -10.0m/s, hi: 1.0m/s);
    }
    let a: sp<B4, m/s2> = accel(dv: v, dt: t + 50cs);
    let turn: sp<B0, rev> = 90deg;
    $tests::set_raw(slot: 0, value: v as sp<B9>);
    $tests::set_raw(slot: 1, value: a as sp<B4>);
    $tests::set_raw(slot: 2, value: turn as sp<B0>);
    done;
}
";

const WITHOUT_UNITS: &str = "
sub speed(dist: dp<B24>, time: sp<B9>) -> sp<B9> {
    return (dist as sp<B14>) / time;
}
sub accel(dv: sp<B9>, dt: sp<B9>) -> sp<B4> {
    return saturate((dv / dt) as sp<B4>);
}
state main () [] {
    let h: dp<B24> = 15_000.0;
    let t: sp<B9> = 2.5;
    let wait: sp<B14> = 200.0;
    var v: sp<B9> = speed(dist: h - 120.0, time: t);
    if v > 5.0 {
        v = clamp(v - 0.5, lo: -10.0, hi: 1.0);
    }
    let a: sp<B4> = accel(dv: v, dt: t + 0.5);
    let turn: sp<B0> = 0.25;
    $tests::set_raw(slot: 0, value: v as sp<B9>);
    $tests::set_raw(slot: 1, value: a as sp<B4>);
    $tests::set_raw(slot: 2, value: turn as sp<B0>);
    done;
}
";

#[test]
fn units_change_no_words() {
    assert_eq!(code("with_units.moon", WITH_UNITS), code("without_units.moon", WITHOUT_UNITS));
}
