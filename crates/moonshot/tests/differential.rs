//! The differential test (architecture section 10): random typed arithmetic from
//! `harness::generate`, compiled and run on yaAGC, against what `agc::arith` says it gives.
//!
//! Each seed makes one program. It stores the results of its expressions in the test words, and
//! its `expect:` headers say what the model gives, so it's checked as a `tests/programs` program
//! is. `cargo test` runs a fixed set of seeds in a few seconds; `MOONSHOT_SEED=<n>` starts at
//! another seed and `MOONSHOT_PROGRAMS=<n>` runs more, so
//! `MOONSHOT_SEED=1000 MOONSHOT_PROGRAMS=5000 cargo test --test differential` is a longer sweep.
//!
//! A program that fails is saved as `tests/generated/seed_<n>.moon`, and `saved_programs` runs
//! every program there each time, so a failure found by a sweep stays found. A saved program
//! states the model's answer: if the model is what's wrong, fix it and save the program again.
//!
//! `dot_programs_match_the_model`, `cross_programs_match_the_model`,
//! `vec_sum_programs_match_the_model`, `vec_scale_programs_match_the_model`,
//! `abs_programs_match_the_model` and `unit_programs_match_the_model` do the same for `dot`,
//! `cross`, `+` and `-`, times a `dp`, `abs` and `unit`, of random vectors, which the generator
//! doesn't make, against `agc::interp::dot`, `vxv`, `vad`, `vxsc`, `abval` and `unit`.

mod common;

use std::{
    fmt::Write,
    path::Path,
    sync::{
        Mutex,
        atomic::{AtomicU64, Ordering},
    },
};

use agc::{
    arith::{
        fixed::{Fault, Fixed, Scale, Ty, Words, decimal},
        machine::DoubleWord,
    },
    interp,
};
use common::REPO_ROOT;
use harness::{
    generate::{Program, Shape, TEST_WORDS},
    rng::Rng,
};

const SEED_ENV: &str = "MOONSHOT_SEED";
const PROGRAMS_ENV: &str = "MOONSHOT_PROGRAMS";
const PROGRAMS: u64 = 48;
const SAVED: &str = "tests/generated";

/// Checked, saturating and wrapping arithmetic, run under the `continue` policy so a failed
/// check gives its substitute and the program goes on.
const SHAPE: Shape = Shape {
    cases: 12,
    max_depth: 3,
    saturate_and_wrap: true,
};

fn env_u64(name: &str, default: u64) -> u64 {
    match std::env::var(name) {
        Ok(text) => text.parse().unwrap_or_else(|e| panic!("{name}={text}: {e}")),
        Err(_) => default,
    }
}

#[test]
fn generated_programs_match_the_model() {
    let first = env_u64(SEED_ENV, 0);
    let count = env_u64(PROGRAMS_ENV, PROGRAMS);
    let next = AtomicU64::new(first);
    let failures = Mutex::new(Vec::new());
    let threads = std::thread::available_parallelism().map_or(4, |n| n.get());
    std::thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| {
                loop {
                    let seed = next.fetch_add(1, Ordering::Relaxed);
                    if seed >= first + count {
                        break;
                    }
                    if let Err(e) = check_seed(seed) {
                        failures.lock().unwrap().push((seed, e));
                    }
                }
            });
        }
    });

    let mut failures = failures.into_inner().unwrap();
    failures.sort_by_key(|(seed, _)| *seed);
    if let Some((seed, error)) = failures.first() {
        let seeds: Vec<String> = failures.iter().map(|(seed, _)| seed.to_string()).collect();
        panic!(
            "{} of {count} generated programs failed (seeds {}), saved in {SAVED}/.\n\
             The first, seed {seed}:\n{error}",
            failures.len(),
            seeds.join(", ")
        );
    }
}

/// The program from `seed`: with fewer cases, if that's what it takes to fit in fixed memory. Its
/// cases are one state, which goes in one bank, and a seed with many guarded divisions can be
/// bigger than that (E0819). It must fit as the largest build `common::check_program` makes of it,
/// poisoned and in verification mode.
fn program(seed: u64) -> String {
    let mut shape = SHAPE;
    loop {
        let source = Program::generate(seed, shape).test_program(|fault| compiler::alarm::Check::from(fault).code());
        let options = moonshot::Options {
            verify_analyses: true,
            spread_banks: true,
            spread_ebanks: true,
            poison: true,
            ..moonshot::Options::default()
        };
        let compilation = moonshot::compile_source("generated.moon", &source, options);
        let fits = !compilation.diagnostics().iter().any(|d| d.code == syntax::Code::FixedFull);
        if fits || shape.cases == 1 {
            return source;
        }
        shape.cases -= 1;
    }
}

/// Checks the program from `seed`, and saves it if it fails. A panic (in the compiler, say) is a
/// failure of this seed's, not of the test's.
fn check_seed(seed: u64) -> Result<(), String> {
    let name = format!("seed_{seed}");
    let relative = format!("{SAVED}/{name}.moon");
    let source = program(seed);
    std::panic::catch_unwind(|| common::check_program(&name, &relative, &source))
        .unwrap_or_else(|panic| {
            let message = (panic.downcast_ref::<String>().map(String::as_str))
                .or_else(|| panic.downcast_ref::<&str>().copied())
                .unwrap_or("");
            Err(format!("panicked: {message}"))
        })
        .map(drop)
        .inspect_err(|_| {
            let path = Path::new(REPO_ROOT).join(&relative);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, &source).unwrap();
        })
}

/// How many `dot` and `cross` programs `cargo test` runs; `MOONSHOT_DOT_PROGRAMS` runs more, from
/// `MOONSHOT_SEED`.
const DOT_PROGRAMS: u64 = 12;
const DOT_PROGRAMS_ENV: &str = "MOONSHOT_DOT_PROGRAMS";

/// `dot(a, b)` of random vectors, `vec<sp>` and `vec<dp>` at random scales, against
/// `agc::interp::dot`: the words `DOT` leaves when it doesn't set OVFIND, made to agree in sign,
/// and otherwise the largest `dp` of OVFIND's sign and an overflow alarm.
#[test]
fn dot_programs_match_the_model() {
    vec_programs_match_the_model(VecProduct::Dot);
}

/// `cross(a, b)` of random vectors, as for `dot`, against `agc::interp::vxv`: the components
/// `VXV` leaves, each made to agree in sign, with an overflow alarm when it sets OVFIND.
#[test]
fn cross_programs_match_the_model() {
    vec_programs_match_the_model(VecProduct::Cross);
}

/// `a + b` or `a - b` of random `vec<dp>`s of one type, against `agc::interp::vad`: the
/// components `VAD` or `VSU` leaves, each made to agree in sign, with an overflow alarm when it
/// sets OVFIND (a component that overflowed is left wrapped).
#[test]
fn vec_sum_programs_match_the_model() {
    vec_programs_match_the_model(VecProduct::Sum);
}

/// `v * s` of a random `vec<dp>` and `dp`, against `agc::interp::vxsc`: each component's product,
/// rounded, which never overflows.
#[test]
fn vec_scale_programs_match_the_model() {
    vec_programs_match_the_model(VecProduct::Scale);
}

/// `abs(v)` of a random vector, `vec<sp>` or `vec<dp>`, against `agc::interp::abval` of its
/// words widened and agreeing: the length, or the largest `dp` and an overflow alarm when
/// `ABVAL` sets OVFIND. A widened `vec<sp>`'s negative components have a +0 lower word, which
/// the program's `VAGREE` makes agree.
#[test]
fn abs_programs_match_the_model() {
    vec_programs_match_the_model(VecProduct::Abs);
}

/// `unit(v)` of a random vector, against `agc::interp::unit` of its words widened: each
/// component at B1, or a zero vector and an overflow alarm when `UNIT` sets OVFIND.
#[test]
fn unit_programs_match_the_model() {
    vec_programs_match_the_model(VecProduct::Unit);
}

/// `m * v` or `transpose(m) * v` of a random `mat<dp>` and vector, against `agc::interp::mxv`
/// and `vxm`: the components `MXV` or `VXM` leaves, each made to agree in sign, with an overflow
/// alarm when it sets OVFIND.
#[test]
fn mat_vec_programs_match_the_model() {
    vec_programs_match_the_model(VecProduct::Matrix);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum VecProduct {
    Dot,
    Cross,
    /// `m * v`, or `transpose(m) * v`; `m`'s rows are `m{case}r0` to `r2`, the case's `a`'s type.
    Matrix,
    Sum,
    Scale,
    Abs,
    Unit,
}

impl VecProduct {
    fn name(self) -> &'static str {
        match self {
            VecProduct::Dot => "dot",
            VecProduct::Cross => "cross",
            VecProduct::Matrix => "mat_vec",
            VecProduct::Sum => "vec_sum",
            VecProduct::Scale => "vec_scale",
            VecProduct::Abs => "abs",
            VecProduct::Unit => "unit",
        }
    }
}

fn vec_programs_match_the_model(op: VecProduct) {
    let first = env_u64(SEED_ENV, 0);
    let count = env_u64(DOT_PROGRAMS_ENV, DOT_PROGRAMS);
    let failures: Vec<String> = (first..first + count)
        .filter_map(|seed| {
            let name = format!("{}_seed_{seed}", op.name());
            let relative = format!("{SAVED}/{name}.moon");
            let source = vec_program(op, seed);
            common::check_program(&name, &relative, &source).err().map(|e| {
                let path = Path::new(REPO_ROOT).join(&relative);
                std::fs::create_dir_all(path.parent().unwrap()).unwrap();
                std::fs::write(&path, &source).unwrap();
                format!("seed {seed}, saved as {relative}:\n{e}")
            })
        })
        .collect();
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}

/// A program of `dot`, `cross`, sum, scale, `abs` or `unit` cases, each result's `dp`s in the
/// test words: eight `dot`s or `abs`s, or two of the others.
fn vec_program(op: VecProduct, seed: u64) -> String {
    let mut rng = Rng::new(seed);
    let (mut lets, mut stores, mut expects, mut faults) = (String::new(), String::new(), String::new(), Vec::new());
    let mut expect = |slot: usize, d: Fixed| {
        let Words::Double(DoubleWord { hi, lo }) = d.words() else {
            unreachable!()
        };
        writeln!(expects, "// expect: TESTW{slot} = {}", hi.as_i16()).unwrap();
        writeln!(expects, "// expect: TESTW{} = {}", slot + 1, lo.as_i16()).unwrap();
    };
    let width = match op {
        VecProduct::Dot | VecProduct::Abs => 2,
        VecProduct::Cross | VecProduct::Matrix | VecProduct::Sum | VecProduct::Scale | VecProduct::Unit => 6,
    };
    for case in 0..TEST_WORDS / width {
        let (a, b) = match op {
            VecProduct::Dot | VecProduct::Cross | VecProduct::Abs | VecProduct::Unit => {
                (dot_vector(&mut rng), dot_vector(&mut rng))
            }
            VecProduct::Sum => {
                let a = dp_vector(&mut rng, None);
                (a, dp_vector(&mut rng, Some(a[0].ty())))
            }
            // `a` is the first row.
            VecProduct::Matrix => (dp_vector(&mut rng, None), dot_vector(&mut rng)),
            // The scalar is `b[0]`.
            VecProduct::Scale => (dp_vector(&mut rng, None), dp_vector(&mut rng, None)),
        };
        let words = |v: &[Fixed; 3]| {
            v.map(|c| match c.widen(Ty::dp(c.ty().scale)).words() {
                Words::Double(words) => words,
                Words::Single(_) => unreachable!(),
            })
        };
        let ty = match op {
            VecProduct::Abs => Ty::dp(a[0].ty().scale),
            VecProduct::Unit => Ty::dp(Scale::new(1)),
            _ => Ty::dp(Scale::product(a[0].ty().scale, b[0].ty().scale)),
        };
        let slot = width * case;
        match op {
            VecProduct::Dot => {
                let dot = interp::dot(words(&a), words(&b));
                let result = if dot.overflow() {
                    faults.push(compiler::alarm::Check::from(Fault::Overflow).code());
                    Fixed::limit(ty, dot.ovfind.is_negative())
                } else {
                    Fixed::from_double(ty.scale, dot.mpac.double())
                };
                expect(slot, result);
                writeln!(stores, "        $tests::set_raw(slot: {slot}, value: dot(a{case}, b{case}));").unwrap();
            }
            VecProduct::Abs => {
                let length = interp::abval(words(&a));
                let result = if length.overflow() {
                    faults.push(compiler::alarm::Check::from(Fault::Overflow).code());
                    Fixed::limit(ty, false)
                } else {
                    Fixed::from_double(ty.scale, length.mpac.double())
                };
                expect(slot, result);
                writeln!(stores, "        $tests::set_raw(slot: {slot}, value: abs(a{case}));").unwrap();
            }
            VecProduct::Unit => {
                let unit = interp::unit(words(&a));
                if unit.overflow() {
                    faults.push(compiler::alarm::Check::from(Fault::Overflow).code());
                }
                writeln!(stores, "        let c{case} = unit(a{case});").unwrap();
                for (i, at) in (0..3).zip((slot..).step_by(2)) {
                    let component = if unit.overflow() {
                        Fixed::from_units(ty, 0).unwrap()
                    } else {
                        Fixed::from_double(ty.scale, unit.component(i))
                    };
                    expect(at, component);
                    writeln!(stores, "        $tests::set_raw(slot: {at}, value: c{case}[{i}]);").unwrap();
                }
            }
            VecProduct::Cross => {
                let cross = interp::vxv(words(&a), words(&b));
                if cross.overflow() {
                    faults.push(compiler::alarm::Check::from(Fault::Overflow).code());
                }
                writeln!(stores, "        let c{case} = cross(a{case}, b{case});").unwrap();
                for (i, at) in (0..3).zip((slot..).step_by(2)) {
                    expect(at, Fixed::from_double(ty.scale, cross.component(i)));
                    writeln!(stores, "        $tests::set_raw(slot: {at}, value: c{case}[{i}]);").unwrap();
                }
            }
            VecProduct::Matrix => {
                let rows = [a, dp_vector(&mut rng, Some(a[0].ty())), dp_vector(&mut rng, Some(a[0].ty()))];
                let transpose = rng.one_in(2);
                let m = rows.map(|row| words(&row));
                let product = if transpose {
                    interp::vxm(m, words(&b))
                } else {
                    interp::mxv(m, words(&b))
                };
                if product.overflow() {
                    faults.push(compiler::alarm::Check::from(Fault::Overflow).code());
                }
                let literal: Vec<String> = rows
                    .iter()
                    .map(|row| {
                        let lanes: Vec<String> = row.iter().map(|c| decimal(c.units(), c.ty().unit_exponent())).collect();
                        format!("[{}]", lanes.join(", "))
                    })
                    .collect();
                writeln!(lets, "        let m{case}: mat<{}> = [{}];", a[0].ty(), literal.join(", ")).unwrap();
                let m = if transpose {
                    format!("transpose(m{case})")
                } else {
                    format!("m{case}")
                };
                writeln!(stores, "        let c{case} = {m} * b{case};").unwrap();
                for (i, at) in (0..3).zip((slot..).step_by(2)) {
                    expect(at, Fixed::from_double(ty.scale, product.component(i)));
                    writeln!(stores, "        $tests::set_raw(slot: {at}, value: c{case}[{i}]);").unwrap();
                }
            }
            VecProduct::Sum => {
                let subtract = rng.one_in(2);
                let sum = interp::vad(words(&a), words(&b), subtract);
                if sum.overflow() {
                    faults.push(compiler::alarm::Check::from(Fault::Overflow).code());
                }
                let sign = if subtract { '-' } else { '+' };
                writeln!(stores, "        let c{case} = a{case} {sign} b{case};").unwrap();
                for (i, at) in (0..3).zip((slot..).step_by(2)) {
                    expect(at, Fixed::from_double(a[0].ty().scale, sum.component(i)));
                    writeln!(stores, "        $tests::set_raw(slot: {at}, value: c{case}[{i}]);").unwrap();
                }
            }
            VecProduct::Scale => {
                let scaled = interp::vxsc(words(&a), words(&b)[0]);
                assert!(!scaled.overflow());
                writeln!(stores, "        let c{case} = a{case} * s{case};").unwrap();
                for (i, at) in (0..3).zip((slot..).step_by(2)) {
                    expect(at, Fixed::from_double(ty.scale, scaled.component(i)));
                    writeln!(stores, "        $tests::set_raw(slot: {at}, value: c{case}[{i}]);").unwrap();
                }
            }
        }
        for (name, v) in [("a", &a), ("b", &b)] {
            let lanes: Vec<String> = v.iter().map(|c| decimal(c.units(), c.ty().unit_exponent())).collect();
            if matches!(op, VecProduct::Abs | VecProduct::Unit) && name == "b" || op == VecProduct::Matrix && name == "a" {
                continue;
            }
            if op == VecProduct::Scale && name == "b" {
                writeln!(lets, "        let s{case}: {} = {};", v[0].ty(), lanes[0]).unwrap();
            } else {
                writeln!(lets, "        let {name}{case}: vec<{}> = [{}];", v[0].ty(), lanes.join(", ")).unwrap();
            }
        }
    }
    let mut text = format!("// {}_programs_match_the_model, seed {seed}.\n", op.name());
    let failreg = match *faults.as_slice() {
        [] => vec![],
        [first] => vec![first],
        [first, second] => vec![first, second],
        [first, second, .., last] => vec![first, second, last | if faults.len() > 3 { 0o40000 } else { 0 }],
    };
    if !failreg.is_empty() {
        let codes: Vec<String> = failreg.iter().map(|code| format!("{code:05o}")).collect();
        writeln!(text, "// expect-alarm: {}", codes.join(" ")).unwrap();
    }
    text.push_str(&expects);
    text.push_str("job TEST (priority: 10, on_error: OnError::Continue) {\n    state start () {\n");
    text.push_str(&lets);
    text.push_str(&stores);
    text.push_str("        done;\n    }\n}\n\nstate main () {\n    $core::start(TEST);\n    done;\n}\n");
    text
}

/// A vector for `dot` or `cross`: `sp` or `dp`, at a scale from B-6 to B14, its components of any size,
/// near the largest or with a random number of bits, so some sums overflow.
fn dot_vector(rng: &mut Rng) -> [Fixed; 3] {
    let scale = Scale::new(rng.range(-6, 14) as i16);
    let ty = if rng.one_in(3) { Ty::sp(scale) } else { Ty::dp(scale) };
    let max = i64::from(ty.precision.max_units());
    let near = rng.one_in(2);
    std::array::from_fn(|_| {
        let size = if near {
            max - rng.below(max as u64 / 8) as i64
        } else {
            let bits = rng.range(1, 63 - i64::from(max.leading_zeros()));
            rng.below(1 << bits) as i64
        };
        let units = if rng.one_in(2) { -size } else { size };
        Fixed::from_units(ty, units as i32).unwrap()
    })
}

/// A `vec<dp>` of `ty`, or of a random scale, its components as [`dot_vector`]'s.
fn dp_vector(rng: &mut Rng, ty: Option<Ty>) -> [Fixed; 3] {
    loop {
        let v = dot_vector(rng);
        let ty = ty.unwrap_or_else(|| Ty::dp(v[0].ty().scale));
        if v[0].ty() == ty {
            return v;
        }
    }
}

/// Every program a run of the differential test has saved, several at once.
#[test]
fn saved_programs() {
    let dir = Path::new(REPO_ROOT).join(SAVED);
    let Ok(entries) = std::fs::read_dir(&dir) else { return };
    let mut paths: Vec<_> = entries
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "moon"))
        .collect();
    paths.sort();
    let next = AtomicU64::new(0);
    let failures = Mutex::new(Vec::new());
    let threads = std::thread::available_parallelism().map_or(4, |n| n.get());
    std::thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| {
                while let Some(path) = paths.get(next.fetch_add(1, Ordering::Relaxed) as usize) {
                    let name = path.file_stem().unwrap().to_string_lossy().into_owned();
                    let relative = format!("{SAVED}/{name}.moon");
                    let source = std::fs::read_to_string(path).unwrap();
                    if let Err(e) = common::check_program(&name, &relative, &source) {
                        failures.lock().unwrap().push(format!("{relative}: {e}"));
                    }
                }
            });
        }
    });
    let mut failures = failures.into_inner().unwrap();
    failures.sort();
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}
