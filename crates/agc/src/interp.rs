//! Luminary's interpreter (runtime/luminary/INTERPRETER.agc), op by op and bit for bit.
//!
//! The interpreter keeps its value in MPAC: a `dp` in MPAC and MPAC+1, with a third word in
//! MPAC+2 that some ops leave and `SQRT` reads. Each function here ports one op's code, built on
//! [`machine`]'s instructions, so it leaves the words yaAGC leaves, whatever their signs. The
//! harness runs each one on yaAGC against this (crates/harness/tests/arith_machine.rs), and the
//! differential tests use it as the oracle for what the compiler lowers onto the interpreter.

use crate::{
    Word,
    arith::machine::{self, DoubleWord, Overflow, Pair, Register},
};

/// What each op costs past an empty region's `TC INTPRET` and `EXIT` (runtime/interface.moon's
/// `INTPRET`), in MCT, at its worst: from the word that dispatches it to the next op's dispatch,
/// with its operand in unswitched or switched erasable or in fixed; switched erasable is the
/// dearest. crates/harness/tests/costs.rs measures each on yaAGC.
pub mod cost {
    pub const DLOAD: u64 = 82;
    pub const DMP: u64 = 105;
    /// Counted, not measured: DDV's path depends on its operands and the tests can't be sure
    /// they reach the worst one. Its dispatch and entry (to BDDV+4), with the divisor in
    /// switched erasable, measure 69 on a zero dividend, whose path in the routine is 20; the
    /// routine's dearest path, counted from INTERPRETER.agc and isa::cost, is 522: the divisor
    /// prefix and BUFZERO 86, both signs' negations 24, MPAC's agreements and MAXDVSW 52,
    /// 13 DVNORM shifts 227, the doubling 48, MAXTEST to GENDDV 49, FINALDV's negation 23 and
    /// the return 3. costs.rs checks no measured case passes it.
    pub const DDV: u64 = 69 + 522;
    pub const STORE: u64 = 69;
    pub const VLOAD: u64 = 99;
    /// The dearest measured, 301 (costs.rs: a second vector in switched erasable, the first two
    /// products' sum overflowing and then the whole sum, through OVERFLOW and SETOVF2), and 2 for
    /// OVERFLOW's two `CAF ZERO`s, which no measured case may take.
    pub const DOT: u64 = 301 + 2;
    /// The dearest measured, 510 (costs.rs: both vectors in switched erasable, z and y
    /// overflowing, through OVERFLWZ, OVERFLWY and SETOVF2; no case can overflow all three), and
    /// 2 for OVERFLOW's `CAF ZERO`, once in each overflowing component, which no measured case
    /// may take.
    pub const VXV: u64 = 510 + 2;
    /// The dearest measured, 837 (costs.rs: `VXM` with each `DOT` on its dearest path, from
    /// switched erasable), and 2 for each `DOT`'s `CAF ZERO`s in OVERFLOW, which no measured case
    /// may take.
    pub const MXV: u64 = 837 + 6;
    /// `VXM`: `MXV`'s; it measures 1 MCT dearer, which `MXV`'s bound already counts.
    pub const VXM: u64 = MXV;
    /// `STORE` in `vector` mode: its three `dp`s, 18 more than one.
    pub const VSTORE: u64 = 69 + 18;
    /// The dearest measured, 196 (costs.rs: the second vector in switched erasable, all three
    /// components overflowing, through OVERFLWY, OVERFLWZ and SETOVF), and 2 for OVERFLOW's
    /// `CAF ZERO` in each component, which no measured case may take.
    pub const VAD: u64 = 196 + 6;
    /// VAD's, and `VSU`'s `TCF` into it.
    pub const VSU: u64 = VAD + 1;
    /// The dearest path, measured (costs.rs): the scalar in switched erasable and each
    /// component's `VROUND` rounding with a carry into its upper word. The carry can't overflow.
    pub const VXSC: u64 = 288;
    /// `RTB VAGREE`: the `RTB`, `SWCALL`'s way there and back, and VAGREE's dearest path, each
    /// component's words both negative (costs.rs). The `RTB` starts its own op word, as the
    /// compiler emits it after an op pair; as a pair's second op it costs about 25 less.
    pub const VAGREE: u64 = 164;
    /// The dearest measured, 556 (costs.rs: the smallest vectors whose squares don't drop to
    /// zero, 2^-21 or so, which take SQRT's longest normalizing and GENSCR's shifts), and 2 for
    /// OVERFLOW's two `CAF ZERO`s, which no measured case may take.
    pub const ABVAL: u64 = 556 + 2;
    /// The dearest measured, 1026 (costs.rs: a vector of three negative components whose root
    /// takes the shift-14 prologue), and 50 for the sizes and shift counts no case measures: the
    /// debugger has room for only a few, and the others sampled were up to 60 cheaper.
    pub const UNIT: u64 = 1026 + 50;
}

/// MPAC's first three words. A `dp` in MPAC is the first two; the third is what lies below it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Triple(pub [Word; 3]);

impl Triple {
    /// The `dp` that a `STORE` in `dp` mode writes: MPAC and MPAC+1, as they are.
    #[must_use]
    pub fn double(self) -> DoubleWord {
        DoubleWord {
            hi: self.0[0],
            lo: self.0[1],
        }
    }
}

/// `XCH K` on erasable: A ↔ K. K gets A overflow-corrected, A gets K.
fn xch(a: Register, k: &mut Word) -> Register {
    let old = *k;
    *k = a.corrected();
    Register::load(old)
}

/// `DAS K` on two words of `mpac`, from `at`: A is the upper word's overflow afterwards.
fn das(addend: Pair, mpac: &mut [Word; 3], at: usize) -> Register {
    let das = machine::das(
        addend,
        DoubleWord {
            hi: mpac[at],
            lo: mpac[at + 1],
        },
    );
    mpac[at] = das.stored.hi;
    mpac[at + 1] = das.stored.lo;
    das.a
}

/// `DMPSUB` (INTERP:912-937): MPAC, MPAC+1 times the `dp` `k`, a triple in MPAC. It is the
/// interpreter's `DMP`, and the routine a basic `TC DMP` calls.
///
/// It forms the three larger partial products and only the upper word of the minor × minor
/// one, so the triple can be below the exact product, and its words need not agree in sign.
#[must_use]
pub fn dmp(m: DoubleWord, k: DoubleWord) -> Triple {
    dmp_with_a(m, k).0
}

/// `DMPSUB`, and the A it leaves: the last `DAS`'s overflow, +0 unless MPAC's major was.
fn dmp_with_a(m: DoubleWord, k: DoubleWord) -> (Triple, Register) {
    let mut mpac = [m.hi, m.lo, Word::PLUS_ZERO];
    // INDEX ADDRWD, CA 1; TS MPAC+2.
    let a = Register::load(k.lo);
    mpac[2] = machine::ts(a).stored;
    // CAF ZERO; XCH MPAC+1; TS MPTEMP.
    let a = xch(Register::ZERO, &mut mpac[1]);
    let mut mptemp = machine::ts(a).stored;
    // MP MPAC+2: the minors.
    let p = machine::mp(a, mpac[2]);
    // XCH MPAC+2: keep the product's upper word, bring back k's minor.
    let a = xch(p.a, &mut mpac[2]);
    // MP MPAC: MPAC's major × k's minor, into MPAC+1, +2.
    let p = machine::mp(a, mpac[0]);
    das(p, &mut mpac, 1);
    // INDEX ADDRWD, CA 0; XCH MPTEMP: k's major to MPTEMP, MPAC's minor to A.
    let a = xch(Register::load(k.hi), &mut mptemp);
    // MP MPTEMP: k's major × MPAC's minor, into MPAC+1, +2, with the net overflow in A.
    let p = machine::mp(a, mptemp);
    let a = das(p, &mut mpac, 1);
    // XCH MPAC: MPAC becomes the overflow, A MPAC's major.
    let a = xch(a, &mut mpac[0]);
    // MP MPTEMP: the majors, into MPAC, +1.
    let p = machine::mp(a, mptemp);
    let a = das(p, &mut mpac, 0);
    (Triple(mpac), a)
}

/// What `DOT` leaves: MPAC's three words, and OVFIND, from +0: ±1 if it set it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Dot {
    pub mpac: Triple,
    pub ovfind: Word,
}

impl Dot {
    /// Whether it set OVFIND.
    #[must_use]
    pub fn overflow(self) -> bool {
        self.ovfind != Word::PLUS_ZERO
    }
}

/// `ADS K` on a word: A + K → A and K, K overflow-corrected.
fn ads(a: Register, k: &mut Word) -> Register {
    let sum = machine::ad(a, *k);
    *k = sum.corrected();
    sum
}

/// `OVERFLOW` (INTERP:848-862) for the `dp` at `mpac[at]` (L = `at`: 0, or 3 and 5 from
/// `OVERFLWY` and `OVERFLWZ`), with A ±1 from the `TS` or `DAS` that overflowed.
/// It adds the overflow's sign times 1 (2^14 to MPAC+1 and POSMAX to MPAC, with the carry
/// between them), which takes a total that wrapped back to the true sum ∓1, and sets OVFIND, to
/// ±1, only if that addition overflows in turn.
fn overflow(a: Register, mpac: &mut [Word], at: usize) -> Option<Word> {
    // INDEX A; CS LIMITS: CS BIT15 (POSMAX) for +1, CS POSMAX (NEGMAX) for −1; TS BUF.
    let positive = a.bits() == 1;
    let limit = machine::cs(Word::from_bits(if positive { 0o40000 } else { 0o37777 }));
    let buf = machine::ts(limit).stored;
    // AUG A: the limit one further from zero, which overflows A.
    let a = machine::add(limit, Register::from_bits(if positive { 1 } else { 0o177776 }));
    // ADS MPAC+1; TS 7, which skips CAF ZERO when the sum overflowed, keeping its carry in A.
    let ts = machine::ts(ads(a, &mut mpac[at + 1]));
    let a = if ts.skips { ts.a } else { Register::ZERO };
    // AD BUF; ADS MPAC; TS 7: an overflow here skips to SETOVF2, which sets OVFIND.
    let a = machine::ad(a, buf);
    let ts = machine::ts(ads(a, &mut mpac[at]));
    ts.skips.then(|| ts.a.corrected())
}

/// `DOT` (DOTSUB, INTERP:977-1010): the vector in MPAC (x in MPAC, +1, y in MPAC+3, +4 and z in
/// MPAC+5, +6) dotted with the vector `k`, three `DMPSUB` triples summed into MPAC.
///
/// An overflow of the x + y partial sum sets OVFIND and drops its carry; one of the total goes
/// to `OVERFLOW`, which leaves MPAC near ±1 and may or may not set OVFIND.
#[must_use]
pub fn dot(m: [DoubleWord; 3], k: [DoubleWord; 3]) -> Dot {
    sum_of(std::array::from_fn(|i| dmp(m[i], k[i]).0))
}

/// DOTSUB's sum, which `VSQSUB` ends in too: the triples of x and y summed into BUF, an overflow
/// setting OVFIND and dropping its carry, then z's added in ENDDOT, through `OVERFLOW`.
fn sum_of([x, y, z]: [[Word; 3]; 3]) -> Dot {
    let mut ovfind = Word::PLUS_ZERO;
    let mut buf = x;
    // DXCH MPAC+1; DAS BUF+1; AD MPAC; AD BUF; TS BUF.
    let das = machine::das(
        Pair {
            a: Register::load(y[1]),
            l: Register::load(y[2]),
        },
        DoubleWord { hi: buf[1], lo: buf[2] },
    );
    (buf[1], buf[2]) = (das.stored.hi, das.stored.lo);
    let ts = machine::ts(machine::ad(machine::ad(das.a, y[0]), buf[0]));
    buf[0] = ts.stored;
    if ts.skips {
        ovfind = ts.a.corrected();
    }
    // ENDDOT: DXCH BUF+1; DAS MPAC+1; AD MPAC; AD BUF; TS MPAC.
    let mut mpac = z;
    let das = machine::das(
        Pair {
            a: Register::load(buf[1]),
            l: Register::load(buf[2]),
        },
        DoubleWord {
            hi: mpac[1],
            lo: mpac[2],
        },
    );
    (mpac[1], mpac[2]) = (das.stored.hi, das.stored.lo);
    let ts = machine::ts(machine::ad(machine::ad(das.a, mpac[0]), buf[0]));
    mpac[0] = ts.stored;
    if ts.skips
        && let Some(set) = overflow(ts.a, &mut mpac, 0)
    {
        ovfind = set;
    }
    Dot {
        mpac: Triple(mpac),
        ovfind,
    }
}

/// What a vector op (`VXV`, `VAD`, `VSU`, `VXSC`) leaves: the vector in MPAC (x in MPAC, +1,
/// with a third word in MPAC+2, y in MPAC+3, +4 and z in MPAC+5, +6), and OVFIND, from +0: ±1
/// if it set it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Vector {
    pub mpac: [Word; 7],
    pub ovfind: Word,
}

impl Vector {
    /// Whether it set OVFIND.
    #[must_use]
    pub fn overflow(self) -> bool {
        self.ovfind != Word::PLUS_ZERO
    }

    /// Component `i`, as MPAC holds it.
    #[must_use]
    pub fn component(self, i: usize) -> DoubleWord {
        let at = [0, 3, 5][i];
        DoubleWord {
            hi: self.mpac[at],
            lo: self.mpac[at + 1],
        }
    }
}

/// `DAS` of `addend` into the `dp` at `mpac[at]`, through `OVERFLOW` (from `OVERFLWY` and
/// `OVERFLWZ` for y and z) when it overflows, as `VAD`, `VSU` and `VXV` add.
fn das_into(mpac: &mut [Word; 7], addend: Pair, at: usize, ovfind: &mut Word) {
    let das = machine::das(
        addend,
        DoubleWord {
            hi: mpac[at],
            lo: mpac[at + 1],
        },
    );
    (mpac[at], mpac[at + 1]) = (das.stored.hi, das.stored.lo);
    if das.a != Register::ZERO
        && let Some(set) = overflow(das.a, mpac, at)
    {
        *ovfind = set;
    }
}

/// `VXV` (INTERP:1283-1333): the vector `m` in MPAC crossed with the vector `k`, `m × k`, from
/// six `DMPSUB`s, each component the difference of two truncated products, made in the order z,
/// y, x. A component's difference that overflows goes to `OVERFLOW`, as `DOT`'s total does.
#[must_use]
pub fn vxv(m: [DoubleWord; 3], k: [DoubleWord; 3]) -> Vector {
    let mut ovfind = Word::PLUS_ZERO;
    let mut mpac = [m[0].hi, m[0].lo, Word::PLUS_ZERO, m[1].hi, m[1].lo, m[2].hi, m[2].lo];
    let upper = |t: Triple| DoubleWord { hi: t.0[0], lo: t.0[1] };
    let neg = |d: DoubleWord| DoubleWord {
        hi: machine::negate(d.hi),
        lo: machine::negate(d.lo),
    };
    // m3·x1, kept in VBUF+2; −m2·x1 into MPAC+5; −m3·x2 in VBUF+4; m1·x2 added to MPAC+5: z.
    let m3x1 = upper(dmp(m[2], k[0]));
    mpac[5..7].copy_from_slice(&{
        let t = upper(dmp(neg(m[1]), k[0]));
        [t.hi, t.lo]
    });
    let neg_m3x2 = upper(dmp(neg(m[2]), k[1]));
    let m1x2 = upper(dmp(m[0], k[1]));
    das_into(&mut mpac, machine::dca(m1x2), 5, &mut ovfind);
    // −m1·x3 added to m3·x1 in MPAC+3: y.
    let neg_m1x3 = upper(dmp(neg(m[0]), k[2]));
    (mpac[3], mpac[4]) = (m3x1.hi, m3x1.lo);
    das_into(&mut mpac, machine::dca(neg_m1x3), 3, &mut ovfind);
    // m2·x3, its triple in MPAC, and −m3·x2 added: x.
    let t = dmp(m[1], k[2]);
    mpac[..3].copy_from_slice(&t.0);
    das_into(&mut mpac, machine::dca(neg_m3x2), 0, &mut ovfind);
    Vector { mpac, ovfind }
}

/// `MXV` (INTERP:1166-1210): the matrix `m`, rows of `dp`s, times the vector `v` in MPAC, `m v`:
/// `v` dotted with each row by `DOTSUB`, as `DOT` dots it, x, y then z. Each `DOTSUB` that
/// overflows sets OVFIND, and the last one to set it leaves its sign. MPAC+2 is left with z's
/// third word.
#[must_use]
pub fn mxv(m: [[DoubleWord; 3]; 3], v: [DoubleWord; 3]) -> Vector {
    let mut ovfind = Word::PLUS_ZERO;
    let [x, y, z] = m.map(|row| {
        let d = dot(v, row);
        if d.overflow() {
            ovfind = d.ovfind;
        }
        d.mpac.0
    });
    Vector {
        mpac: [x[0], x[1], z[2], y[0], y[1], z[0], z[1]],
        ovfind,
    }
}

/// `VXM` (INTERP:1170-1210): the vector `v` in MPAC times the matrix `m`, `v m`, the transpose
/// of `m` times `v`: `MXV`'s `DOTSUB`s down the columns instead of along the rows.
#[must_use]
pub fn vxm(m: [[DoubleWord; 3]; 3], v: [DoubleWord; 3]) -> Vector {
    mxv(std::array::from_fn(|i| std::array::from_fn(|j| m[j][i])), v)
}

/// `VAD`, or `VSU` when `subtract` (INTERP:797-833): the vector `k` added to the vector `m` in
/// MPAC, or taken from it, with a `DAS` (of `DCA`s or `DCS`s) for each component, in the order
/// y, z, x. A component that overflows goes to `OVERFLOW`, as `VXV`'s do. MPAC+2 is left as it
/// was, +0 after a `VLOAD`.
#[must_use]
pub fn vad(m: [DoubleWord; 3], k: [DoubleWord; 3], subtract: bool) -> Vector {
    let mut ovfind = Word::PLUS_ZERO;
    let mut mpac = [m[0].hi, m[0].lo, Word::PLUS_ZERO, m[1].hi, m[1].lo, m[2].hi, m[2].lo];
    let load = |d: DoubleWord| if subtract { machine::dcs(d) } else { machine::dca(d) };
    das_into(&mut mpac, load(k[1]), 3, &mut ovfind);
    das_into(&mut mpac, load(k[2]), 5, &mut ovfind);
    das_into(&mut mpac, load(k[0]), 0, &mut ovfind);
    Vector { mpac, ovfind }
}

/// `VXSC` with a vector in MPAC (VVXSC, INTERP:1222-1243): each component of `m` times the `dp`
/// `s`, a `DMPSUB` and then `VROUND`, which adds one to the lower word when the third word is at
/// least half of one in size, carrying into the upper word and, if that overflows (it can't from
/// two `dp`s whose words agree), setting OVFIND. MPAC+2 is left with the A z's `DMPSUB` left.
#[must_use]
pub fn vxsc(m: [DoubleWord; 3], s: DoubleWord) -> Vector {
    let mut ovfind = Word::PLUS_ZERO;
    let mut out = [Word::PLUS_ZERO; 7];
    for (c, at) in [0, 3, 5].into_iter().enumerate() {
        let (Triple(mut t), a) = dmp_with_a(m[c], s);
        // VROUND: XCH MPAC+2; DOUBLE; TS L, which skips to the rounding when |MPAC+2| ≥ 1/2.
        let a = xch(a, &mut t[2]);
        let ts = machine::ts(machine::add(a, a));
        if ts.skips {
            // AD MPAC+1; TS MPAC+1; and on an overflow AD MPAC; TS MPAC; and SETOVF2.
            let ts = machine::ts(machine::ad(ts.a, t[1]));
            t[1] = ts.stored;
            if ts.skips {
                let ts = machine::ts(machine::ad(ts.a, t[0]));
                t[0] = ts.stored;
                if ts.skips {
                    ovfind = ts.a.corrected();
                }
            }
        }
        (out[at], out[at + 1]) = (t[0], t[1]);
        if c == 2 {
            out[2] = t[2];
        }
    }
    Vector { mpac: out, ovfind }
}

/// `DSQSUB` (INTERP:2476-2490): the `dp` in MPAC, MPAC+1 squared, a triple in MPAC: the minor
/// squared's upper word, twice the cross term (`DDOUBL`) and the major squared, as `DMPSUB` of it
/// by itself but for the doubling.
fn dsq(m: DoubleWord) -> [Word; 3] {
    let mut mpac = [m.hi, m.lo, Word::PLUS_ZERO];
    // CA MPAC+1; SQUARE; TS MPAC+2.
    let p = machine::mp(Register::load(mpac[1]), mpac[1]);
    mpac[2] = machine::ts(p.a).stored;
    // CAF ZERO; XCH MPAC+1; MP MPAC; DDOUBL; DAS MPAC+1.
    let a = xch(Register::ZERO, &mut mpac[1]);
    let p = ddoubl(machine::mp(a, mpac[0]));
    let a = das(p, &mut mpac, 1);
    // XCH MPAC; SQUARE; DAS MPAC.
    let a = xch(a, &mut mpac[0]);
    let p = machine::mp(a, a.corrected());
    das(p, &mut mpac, 0);
    mpac
}

/// `DDOUBL` (`DAS L`): A, L added to themselves, the lower word's overflow carried into A, which
/// keeps its own.
fn ddoubl(p: Pair) -> Pair {
    let lo = machine::add(p.l, p.l);
    let mut hi = machine::add(p.a, p.a);
    match lo.overflow() {
        Overflow::Positive => hi = machine::add(hi, Register::from_bits(1)),
        Overflow::Negative => hi = machine::add(hi, Register::load(MINUS_ONE)),
        Overflow::None => {}
    }
    Pair {
        a: hi,
        l: Register::load(lo.corrected()),
    }
}

/// `VSQSUB` (INTERP:2492-2515): the vector `m` dotted with itself, each component's `DSQSUB`
/// triple summed as `DOT` sums its products.
#[must_use]
pub fn vsq(m: [DoubleWord; 3]) -> Dot {
    sum_of(m.map(dsq))
}

/// `ABVAL` (INTERP:2372-2378, then SQRT): the length of the vector `m`, `SQRT` of `VSQSUB`'s
/// triple. OVFIND is `VSQSUB`'s: set when the square of the length overflows, as `DOT`'s is,
/// and then the length is of what that left. Each component's words must agree, zeros too
/// (`abval_needs_agreeing_zeros`), which `VAGREE` makes them.
#[must_use]
pub fn abval(m: [DoubleWord; 3]) -> Dot {
    let square = vsq(m);
    let mpac = sqrt(square.mpac).expect("a sum of squares is never below -1 in MPAC, where SQRT aborts");
    Dot {
        mpac,
        ovfind: square.ovfind,
    }
}

/// `ALSIGNAG` (INTERP:1350-1373): the `dp` `d` made to agree in sign, keeping its value. A zero
/// upper word becomes +0, as `CCS A` leaves it, and the lower word is left as it is.
fn alsignag(d: DoubleWord) -> DoubleWord {
    let (a, branch) = ccs(d.hi);
    let positive = match branch {
        0 => true,
        2 => false,
        _ => {
            return DoubleWord {
                hi: a.corrected(),
                lo: d.lo,
            };
        }
    };
    // XCH L, then ±1.0 added to the lower word: it overflows, to the INCR L that restores the
    // decremented upper word, when the words agreed.
    let mut l = a.corrected();
    let a = Register::load(d.lo);
    let a = if positive {
        machine::ad(machine::ad(a, HALF), HALF)
    } else {
        machine::ad(machine::ad(a, NEGMAX), MINUS_ONE)
    };
    if ovsk(a) {
        l = incr(l);
    }
    DoubleWord {
        hi: if positive { l } else { machine::negate(l) },
        lo: a.corrected(),
    }
}

const NEGMAX: Word = Word::from_bits(0o40000);

/// How `UNITDV` shifts each component before dividing it by the normalized length: `DDOUBL`s
/// (the prologue at MAXTEST−1−n), or the prologue at MAXTEST−21 that halves it, for a length
/// that needed no normalizing.
#[derive(Clone, Copy)]
enum Prologue {
    Left(u16),
    Half,
}

/// `UNIT` (INTERP:2221-2348): the vector `m` divided by twice its length, the unit vector at
/// B1. `VECAGREE` agrees each component's words, `VSQSUB` squares the length, `SQRTSUB` takes
/// its normalized root, and `UNITDV` divides each component, shifted left as the root was, by
/// it. OVFIND is set when the square overflows or the root is zero (components below about
/// 2^-21 square to nothing); then MPAC is not the unit vector, and its x is ±POSMAX.
#[must_use]
pub fn unit(m: [DoubleWord; 3]) -> Vector {
    let v = m.map(alsignag);
    let failed = Vector {
        mpac: [POSMAX, POSMAX, Word::PLUS_ZERO, v[1].hi, v[1].lo, v[2].hi, v[2].lo],
        ovfind: Word::from_bits(1),
    };
    let square = vsq(v);
    if square.overflow() {
        return failed;
    }
    let mut s = Sqrt {
        mpac: square.mpac.0,
        mptemp: 0,
    };
    s.sub()
        .expect("a sum of squares is never below -1 in MPAC, where SQRT aborts");
    // CCS MPAC: a root that isn't positive was of zero.
    if ccs(s.mpac[0]).1 != 0 {
        return failed;
    }
    let n = s.mptemp;
    let mut vbuf = v;
    let prologue = match n {
        // SMALL: the upper words are zero, so each component is shifted a word left, by XCHs
        // that leave each lower word the upper word of the component before, a zero of either
        // sign, and then (our runtime's change) agreed: a negative component's +0 would be -0
        // under a positive word after UMPAC-'s DCS, which yaAGC's DV misreads by 2^14.
        15.. => {
            vbuf = [
                DoubleWord {
                    hi: v[0].lo,
                    lo: Word::PLUS_ZERO,
                },
                DoubleWord {
                    hi: v[1].lo,
                    lo: v[0].hi,
                },
                DoubleWord {
                    hi: v[2].lo,
                    lo: v[1].hi,
                },
            ]
            .map(alsignag);
            Prologue::Left(n - 15)
        }
        14 => Prologue::Left(13),
        0 => Prologue::Half,
        _ => Prologue::Left(n - 1),
    };
    let root = DoubleWord {
        hi: s.mpac[0],
        lo: s.mpac[1],
    };
    let mut mpac = [Word::PLUS_ZERO; 7];
    mpac[2] = s.mpac[2];
    for (c, at) in [0, 3, 5].into_iter().enumerate() {
        let q = unitdv(vbuf[c], root, prologue);
        (mpac[at], mpac[at + 1]) = (q.hi, q.lo);
    }
    Vector {
        mpac,
        ovfind: Word::PLUS_ZERO,
    }
}

/// `UNITDV` (INTERP:2335-2362): the component `c`'s magnitude, shifted by `prologue`, divided by
/// the normalized `root` through GENDDV and FINALDV, and signed as `c` was. A zero component is
/// left as it is.
fn unitdv(c: DoubleWord, root: DoubleWord, prologue: Prologue) -> DoubleWord {
    let (a, branch) = match ccs(c.hi) {
        (_, 1 | 3) => ccs(c.lo),
        other => other,
    };
    let (dvsign, p) = match branch {
        0 => (a.corrected(), machine::dca(c)),
        2 => (Word::MINUS_ZERO, machine::dcs(c)),
        _ => return c,
    };
    let p = match prologue {
        Prologue::Left(k) => (0..k).fold(p, |p, _| ddoubl(p)),
        // LXCH SR; MP HALF; XCH L; AD SR; XCH L: A, L shifted right one.
        Prologue::Half => {
            let low = sr(p.l.corrected());
            let half = machine::mp(p.a, HALF);
            Pair {
                a: half.a,
                l: machine::ad(half.l, low),
            }
        }
    };
    let mut s = Ddv {
        mpac: [p.a.corrected(), p.l.corrected(), Word::PLUS_ZERO],
        buf: [root.hi, root.lo],
        dvsign,
        shifts: 0,
        maxdvsw: MINUS_ONE,
    };
    let a = match s.genddv() {
        Ok(a) => machine::dv(Pair { a, l: Register::ZERO }, s.buf[0]).a,
        Err(a) => a,
    };
    s.finish(a);
    DoubleWord {
        hi: s.mpac[0],
        lo: s.mpac[1],
    }
}

/// `SQRTABRT`: `SQRT` of an argument below about −10⁻⁴, which aborts with alarm 01302.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SqrtAbort;

/// `SQRT` (INTERP:2402-2419): the square root of the triple in MPAC, which reads MPAC+2 when the
/// upper words are small. `SQRTSUB` leaves the root normalized, with the right shift that
/// undoes the normalization in MPTEMP, and SQRT shifts it back: by `MPACSHR`'s three
/// multiplies for a shift of 13 or less, otherwise a word at a time first (`GENSCR`).
pub fn sqrt(arg: Triple) -> Result<Triple, SqrtAbort> {
    let mut s = Sqrt { mpac: arg.0, mptemp: 0 };
    s.sub()?;
    // CCS MPTEMP: no shift, or AD NEG12; BZMF SQRTSHFT.
    let n = s.mptemp;
    if n == 0 {
        return Ok(Triple(s.mpac));
    }
    if n <= 13 {
        // INDEX MPTEMP; CAF BIT15; TS MPTEMP; CAF ZERO; TCF MPACSHR +3.
        s.shift_right(bit(15 - n), Word::PLUS_ZERO);
        return Ok(Triple(s.mpac));
    }
    // ZL; LXCH ADDRWD (ADDRWD +0: no round); TCF GENSCR +4, A = MPTEMP − 13.
    let mut a = n - 13;
    loop {
        // GENSCR +4: AD NEGONE; TS MPTEMP; and MPAC shifted a word right.
        a -= 1;
        s.mpac = [Word::PLUS_ZERO, s.mpac[0], s.mpac[1]];
        // CCS MPTEMP: −0 (the count was 14) is done.
        if a == 0 {
            return Ok(Triple(s.mpac));
        }
        // TS MPTEMP (the count less one); GENSCR +1: AD NEG12; BZMF DOSSHFT.
        let stored = a - 1;
        if stored <= 12 {
            // DOSSHFT: INDEX MPTEMP; CAF BIT14; TS MPTEMP; TCF MPACSHR.
            let b = bit(14 - stored);
            let low = machine::mp(Register::load(b), s.mpac[2]).a.corrected();
            s.shift_right(b, low);
            return Ok(Triple(s.mpac));
        }
        // AD NEGONE again at GENSCR +4, for another word.
        a = stored - 12;
    }
}

/// `BITn` from the constant pool: 2^(n−1).
fn bit(n: u16) -> Word {
    Word::from_bits(1 << (n - 1))
}

/// The registers `SQRTSUB` works in.
struct Sqrt {
    mpac: [Word; 3],
    mptemp: u16,
}

const SLOPEHI: Word = Word::from_bits(0o22650);
const SLOPELO: Word = Word::from_bits(0o32506);
const BIASHI: Word = Word::from_bits(0o06552);
const BIASLO: Word = Word::from_bits(0o04604);
/// `-1/2+2` (INTERP:1879).
const LESS_HALF: Word = Word::from_bits(0o60001);
const QUARTER: Word = Word::from_bits(0o10000);

impl Sqrt {
    /// `MPACSHR +3` with A: A → MPAC+2, then MPAC, MPAC+1 times `b` (a right shift), the lower
    /// word's product added in below.
    fn shift_right(&mut self, b: Word, a: Word) {
        self.mpac[2] = a;
        let p = machine::mp(Register::load(b), self.mpac[0]);
        let lo = self.mpac[1];
        (self.mpac[0], self.mpac[1]) = (p.a.corrected(), p.l.corrected());
        let p = machine::mp(Register::load(b), lo);
        das(p, &mut self.mpac, 1);
    }

    /// `SQRTSUB` (INTERP:2520-2611).
    fn sub(&mut self) -> Result<(), SqrtAbort> {
        let (a, branch) = ccs(self.mpac[0]);
        match branch {
            0 => {
                self.positive(a);
                return Ok(());
            }
            2 => return self.negative(a),
            _ => {}
        }
        // MPAC is zero: XCH MPAC+2; XCH MPAC+1; TS MPAC, a shift left 14; CAF SEVEN; TS MPTEMP.
        let a = xch(a, &mut self.mpac[2]);
        let a = xch(a, &mut self.mpac[1]);
        self.mpac[0] = machine::ts(a).stored;
        self.mptemp = 7;
        let (a, branch) = ccs(self.mpac[0]);
        match branch {
            0 => self.positive(a),
            2 => self.fix(Word::PLUS_ZERO),
            _ => {}
        }
        if matches!(branch, 0 | 2) {
            return Ok(());
        }
        // Zero again: XCH MPAC+1; TS MPAC; CAF SEVEN; ADS MPTEMP.
        let a = xch(a, &mut self.mpac[1]);
        self.mpac[0] = machine::ts(a).stored;
        self.mptemp += 7;
        let (a, branch) = ccs(self.mpac[0]);
        match branch {
            0 => self.positive(a),
            // SQRT(0) = 0, as MPAC is.
            1 => {}
            // ZEROANS, and FIXROOT so as not to leave −0.
            _ => self.fix(Word::PLUS_ZERO),
        }
        Ok(())
    }

    /// `FIXROOT` with A: MPAC and MPAC+1.
    fn fix(&mut self, a: Word) {
        self.mpac[0] = a;
        self.mpac[1] = a;
    }

    /// `SQRTNEG`, A |MPAC| − 1: an argument within one unit of MPAC below zero has the root zero.
    fn negative(&mut self, a: Register) -> Result<(), SqrtAbort> {
        if a.bits() != 0 {
            return Err(SqrtAbort);
        }
        let (_, branch) = ccs(self.mpac[1]);
        match branch {
            // ZEROANS: CAF ZERO; TCF FIXROOT.
            0 => self.fix(Word::PLUS_ZERO),
            1 | 3 => self.fix(Word::PLUS_ZERO),
            _ => return Err(SqrtAbort),
        }
        Ok(())
    }

    /// The `DXCH MPAC; LXCH SR; MP HALF; DXCH MPAC; XCH SR; ADS MPAC+1` that halves MPAC, MPAC+1.
    fn halve(&mut self) {
        let p = machine::mp(Register::load(self.mpac[0]), HALF);
        let sr = sr(self.mpac[1]);
        (self.mpac[0], self.mpac[1]) = (p.a.corrected(), p.l.corrected());
        ads(Register::load(sr), &mut self.mpac[1]);
    }

    /// `SMPAC+`, A MPAC − 1, MPAC positive.
    fn positive(&mut self, a: Register) {
        // AD -1/2+2; BZMF SRTEST.
        let a = machine::ad(a, LESS_HALF);
        if !zero_or_minus(a) {
            // At least a half: the root of MPAC/2, from ARGHI.
            self.halve();
            return self.root(SLOPEHI, BIASHI);
        }
        // SRTEST: AD QUARTER; BZMF SQRTNORM.
        let a = machine::ad(a, QUARTER);
        if !zero_or_minus(a) {
            self.halve();
            return self.root(SLOPELO, BIASLO);
        }
        // SQRTNORM, then NORMTEST, SQRTNM2 and SQRTNORM until MPAC is at least an eighth.
        let mut first = true;
        loop {
            if !first {
                self.double();
            }
            first = false;
            self.mptemp += 1;
            let a = self.double();
            // DOUBLE; TS CYL; CCS CYL; CCS CYL: CYL cycles left as each writes it.
            let c1 = cyl(machine::ts(machine::add(a, a)).stored);
            let (_, branch) = ccs(c1);
            match branch {
                0 => {
                    let c2 = cyl(c1);
                    match ccs(c2).1 {
                        0 => continue,
                        1 => return self.root(SLOPEHI, BIASHI),
                        _ => return self.root(SLOPELO, BIASLO),
                    }
                }
                1 => continue,
                2 => return self.root(SLOPEHI, BIASHI),
                _ => return self.root(SLOPELO, BIASLO),
            }
        }
    }

    /// `DCA MPAC+1; DAS MPAC+1; AD MPAC; ADS MPAC`: MPAC's triple shifted left one. A is the new
    /// MPAC.
    fn double(&mut self) -> Register {
        let p = machine::dca(DoubleWord {
            hi: self.mpac[1],
            lo: self.mpac[2],
        });
        let a = das(p, &mut self.mpac, 1);
        let a = machine::ad(a, self.mpac[0]);
        ads(a, &mut self.mpac[0])
    }

    /// ARGHI (or ARGLO, with its constants): a linear first guess X0/2 at the root of the
    /// argument in MPAC, then two Newton steps, the first single precision, the second double.
    fn root(&mut self, slope: Word, bias: Word) {
        // CAF SLOPE; MP MPAC; AD BIAS; TS BUF.
        let p = machine::mp(Register::load(slope), self.mpac[0]);
        let mut buf = machine::ts(machine::ad(p.a, bias)).stored;
        // CA MPAC; ZL; DV BUF; MP HALF; ADS BUF: X1.
        let q = machine::dv(
            Pair {
                a: Register::load(self.mpac[0]),
                l: Register::ZERO,
            },
            buf,
        );
        let p = machine::mp(q.a, HALF);
        let a = ads(p.a, &mut buf);
        // MP HALF; DXCH MPAC: X1/2 into MPAC, the argument into A, L.
        let half = machine::mp(a, HALF);
        let arg = Pair {
            a: Register::load(self.mpac[0]),
            l: Register::load(self.mpac[1]),
        };
        (self.mpac[0], self.mpac[1]) = (half.a.corrected(), half.l.corrected());
        // DV BUF; TS BUF+1; CAF ZERO; XCH L; DV BUF; TS L; CA BUF+1; DAS MPAC.
        let q = machine::dv(arg, buf);
        let major = machine::ts(q.a).stored;
        let r = machine::dv(
            Pair {
                a: q.l,
                l: Register::ZERO,
            },
            buf,
        );
        let a = das(
            Pair {
                a: Register::load(major),
                l: r.a,
            },
            &mut self.mpac,
            0,
        );
        // BZF TCQBNK00; CAF POSMAX; FIXROOT: an argument near POSMAX overflows.
        if !zero(a) {
            self.fix(POSMAX);
        }
    }
}

/// A write to SR: the word shifted right one, its sign kept.
fn sr(w: Word) -> Word {
    let b = w.bits() & 0o77777;
    Word::from_bits((b >> 1) | (b & 0o40000))
}

/// A write to CYL: the word cycled left one.
fn cyl(w: Word) -> Word {
    let b = w.bits() & 0o77777;
    Word::from_bits(((b << 1) & 0o77777) | (b >> 14))
}

/// What `DDV` leaves: MPAC's three words, and whether it set OVFIND.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Division {
    pub mpac: Triple,
    pub overflow: bool,
}

const POSMAX: Word = Word::from_bits(0o37777);
const MINUS_ONE: Word = Word::from_bits(0o77776);

/// `CCS K`: A gets |K| − 1, or +0 for a zero, and the branch taken: 0 for K > 0, 1 for +0, 2
/// for K < 0, 3 for −0.
fn ccs(k: Word) -> (Register, usize) {
    let branch = match (k.as_i16(), k.is_negative()) {
        (0, false) => 1,
        (0, true) => 3,
        (_, false) => 0,
        (_, true) => 2,
    };
    let magnitude = k.magnitude().saturating_sub(1);
    (Register::load(Word::from_magnitude(magnitude, false)), branch)
}

/// `INCR K` on erasable.
fn incr(k: Word) -> Word {
    machine::ad(Register::load(k), Word::from_bits(1)).corrected()
}

/// `BZMF`'s test: A is ±0 or negative, read from all 16 bits.
fn zero_or_minus(a: Register) -> bool {
    a.bits() == 0 || a.bits() & 0o100000 != 0
}

/// `BZF`'s test: A is ±0.
fn zero(a: Register) -> bool {
    a.bits() == 0 || a.bits() == 0o177777
}

/// `OVSK` (`TS A`): whether A holds an overflow. A is left as it is.
fn ovsk(a: Register) -> bool {
    a.overflow() != Overflow::None
}

/// The erasable `DDV/BDDV` works in.
#[derive(Clone, Copy)]
struct Ddv {
    mpac: [Word; 3],
    buf: [Word; 2],
    dvsign: Word,
    /// BUFNORM's shifts: DVNORMCT is −1 less this.
    shifts: usize,
    maxdvsw: Word,
}

impl Ddv {
    /// `ADS K`: A + K → K, A.
    fn ads(a: Register, k: &mut Word) -> Register {
        let sum = machine::ad(a, *k);
        *k = sum.corrected();
        sum
    }

    /// The sign agreement MPAC+ applies to MPAC and to BUF: ±1.0 below the upper word, and
    /// POSMAX, or POSMAX and the carry, to it (INTERP:1880-1893).
    fn agree(words: &mut [Word]) {
        let a = machine::add(Register::load(HALF), Register::load(HALF));
        let a = machine::ad(a, words[1]);
        let ts = machine::ts(a);
        words[1] = ts.stored;
        let a = if ts.skips { ts.a } else { Register::ZERO };
        let a = machine::ad(a, POSMAX);
        Self::ads(a, &mut words[0]);
    }

    /// `TPAGREE` (INTERP:1091-1117): MPAC's triple made to agree in sign, keeping its value.
    fn tpagree(&mut self) {
        let sign = self.mpac.iter().find(|w| w.as_i16() != 0).map(|w| w.is_negative());
        let Some(negative) = sign else {
            self.mpac = [Word::PLUS_ZERO; 3];
            return;
        };
        let q = if negative { machine::negate(POSMAX) } else { POSMAX };
        // TS Q; AUG A: ±1.0.
        let a = Register::load(q);
        let a = machine::add(
            a,
            if negative {
                machine::cs(Word::from_bits(1))
            } else {
                Register::load(Word::from_bits(1))
            },
        );
        let mut carry = a;
        for i in (0..3).rev() {
            let a = machine::ad(carry, self.mpac[i]);
            let ts = machine::ts(a);
            self.mpac[i] = ts.stored;
            if i == 0 {
                // ARGZERO2 skips TS MPAC+1 on the overflow it always has.
                if !ts.skips {
                    self.mpac[1] = ts.stored;
                }
                return;
            }
            let a = if ts.skips { ts.a } else { Register::ZERO };
            carry = machine::ad(a, q);
        }
    }

    /// `FINALDV +3` with A: A → MPAC+1, and MPAC negated if DVSIGN is −0.
    fn finish(&mut self, a: Register) {
        self.mpac[1] = machine::ts(a).stored;
        if self.dvsign.is_negative_zero() {
            self.mpac[0] = machine::negate(self.mpac[0]);
            self.mpac[1] = machine::negate(self.mpac[1]);
        }
    }

    /// `DVOVF`: ±POSMAX, signed by DVSIGN.
    fn overflow(mut self) -> Division {
        self.mpac[0] = POSMAX;
        self.finish(Register::load(POSMAX));
        Division {
            mpac: Triple(self.mpac),
            overflow: true,
        }
    }

    /// `SGNDVOVF`: DVSIGN flipped if A is positive, then DVOVF.
    fn signed_overflow(mut self, a: Register) -> Division {
        if !zero_or_minus(a) {
            self.dvsign = incr(self.dvsign);
        }
        self.overflow()
    }

    fn done(self) -> Division {
        Division {
            mpac: Triple(self.mpac),
            overflow: false,
        }
    }
}

const HALF: Word = Word::from_bits(0o20000);

/// How far `DDV`'s quotient can be from the exact one truncated toward zero, in units of the
/// `dp`'s last bit, for a dividend from `DLOAD` (MPAC+2 zero): its low bits may be off
/// (INTERP:1999). Sampled, not proven: 20 million cases of every size found it at most 4 over
/// and 3 short, and this allows twice that.
pub const DDV_ERROR: i64 = 8;

/// How many units a `DOT` that leaves OVFIND clear can fall short of the exact dot product
/// truncated toward zero. Sampled at most 1; the bound allows one for the triples' dropped words
/// and one for the sum's.
pub const DOT_ERROR: i64 = 2;

/// How far a `VXV` component can be from the exact difference of its products, in units of its
/// last bit: each of the two products truncates toward zero, by less than a unit.
pub const CROSS_ERROR: i64 = 2;

/// How far a `VXSC` component can be from the exact product, in units of its last bit: `DMPSUB`'s
/// triple is below it by less than one, and `VROUND` rounds it to the nearer `dp`.
pub const SCALE_ERROR: i64 = 1;

/// How far `ABVAL`'s length can be from the exact one truncated toward zero, in units of the
/// `dp`'s last bit, when OVFIND is clear. `VSQSUB`'s triples drop what is below 2^-42, so the
/// square can be 3 × 2^-42 short, and a short vector's length, whose square is all down there, up
/// to √3 × 2^-21, 222 units: a vector of components below 2^-21 has the length zero. Above that
/// SQRT's guess and two Newton steps were sampled at most 7 units over.
pub const ABS_ERROR: i64 = 222 + 2 * 7;

/// How far `UNIT`'s components can be from the exact half-unit vector's, in units of the
/// `dp`'s last bit, when OVFIND is clear, past what `VSQSUB` drops from |v|²: up to 3 × 2^-42,
/// which makes each component long by up to √(|v|² / (|v|² − 3 × 2^-42)) of it: under a unit for a
/// vector of length 2^-7 or more but double for one of 2^-20. Sampled at most 7 over that.
pub const UNIT_ERROR: i64 = 16;

/// `DDV` (INTERP:1385-1396, 1809-2083): the `dp` in MPAC, MPAC+1 divided by the `dp`
/// `divisor`, MPAC+2 being what lies below the dividend.
///
/// The quotient's low two bits may be off (INTERP:1999). A quotient that doesn't fit, a zero
/// divisor among them, leaves ±POSMAX in both words and sets OVFIND. A zero dividend leaves
/// MPAC as it was.
#[must_use]
pub fn ddv(dividend: Triple, divisor: DoubleWord) -> Division {
    let mut s = Ddv {
        mpac: dividend.0,
        buf: [divisor.hi, divisor.lo],
        dvsign: MINUS_ONE,
        shifts: 0,
        maxdvsw: MINUS_ONE,
    };

    // CCS BUF: force the divisor positive with its major part nonzero.
    let (a, branch) = ccs(s.buf[0]);
    let mut buf_positive = match branch {
        0 => {
            // BUFPOS.
            let (_, branch) = ccs(a.corrected());
            if branch == 0 || zero_or_minus(machine::cs(s.buf[1])) {
                Some(true)
            } else {
                let a = machine::add(Register::load(HALF), Register::load(HALF));
                Ddv::ads(a, &mut s.buf[1]);
                s.buf[0] = Word::PLUS_ZERO;
                None
            }
        }
        2 => {
            // BUFNEG.
            let (_, branch) = ccs(a.corrected());
            if branch == 0 || zero_or_minus(Register::load(s.buf[1])) {
                Some(false)
            } else {
                let a = machine::add(machine::cs(HALF), machine::cs(HALF));
                Ddv::ads(a, &mut s.buf[1]);
                s.buf[0] = Word::PLUS_ZERO;
                None
            }
        }
        _ => None,
    };

    if buf_positive.is_none() {
        // BUFZERO.
        s.mpac[2] = Word::PLUS_ZERO;
        s.tpagree();
        let (_, branch) = ccs(s.mpac[0]);
        match branch {
            0 => return s.signed_overflow(machine::cs(s.buf[1])),
            2 => {
                s.dvsign = incr(s.dvsign);
                return s.signed_overflow(machine::cs(s.buf[1]));
            }
            _ => {}
        }
        // Shift the dividend and divisor left 14. MPAC+1 gets MPAC+2, a zero that TPAGREE
        // signed as the dividend; Luminary's BUF's zero could be −0 under a positive word,
        // which yaAGC's `DV` misreads (runtime/luminary/INTERPRETER.agc, MOONSHOT).
        s.buf = [s.buf[1], Word::PLUS_ZERO];
        s.mpac = [s.mpac[1], s.mpac[2], s.mpac[2]];
        let (_, branch) = ccs(s.buf[0]);
        buf_positive = match branch {
            0 => Some(true),
            2 => Some(false),
            _ => return s.signed_overflow(machine::cs(s.mpac[0])),
        };
    }

    if buf_positive == Some(false) {
        // BUF-.
        s.buf = [machine::negate(s.buf[0]), machine::negate(s.buf[1])];
        s.dvsign = incr(s.dvsign);
    }

    // BUF+: force the dividend positive; a zero one is the quotient.
    let (_, branch) = ccs(s.mpac[0]);
    let negative = match branch {
        0 => false,
        2 => true,
        _ => match ccs(s.mpac[1]).1 {
            0 => false,
            2 => true,
            _ => return s.done(),
        },
    };
    if negative {
        // MPAC-.
        s.mpac[0] = machine::negate(s.mpac[0]);
        s.mpac[1] = machine::negate(s.mpac[1]);
        s.dvsign = incr(s.dvsign);
    }

    // MPAC+: unless the divisor's major part is at least two more, check for overflow.
    let a = machine::ad(machine::ad(machine::cs(s.mpac[0]), MINUS_ONE), s.buf[0]);
    if ccs(a.corrected()).1 != 0 {
        Ddv::agree(&mut s.mpac);
        Ddv::agree(&mut s.buf);
        let a = machine::ad(machine::cs(s.mpac[0]), s.buf[0]);
        match ccs(a.corrected()).1 {
            0 => {}
            3 => {
                s.maxdvsw = Word::PLUS_ZERO;
                let a = machine::ad(machine::cs(s.mpac[1]), s.buf[1]);
                if zero_or_minus(a) {
                    return s.overflow();
                }
            }
            _ => return s.overflow(),
        }
    }

    // DVNORM: shift the divisor left until it is at least .5, and the dividend with it.
    while !ovsk(machine::add(Register::load(s.buf[0]), Register::load(s.buf[0]))) {
        s.shifts += 1;
        let buf = DoubleWord {
            hi: s.buf[0],
            lo: s.buf[1],
        };
        let das = machine::das(machine::dca(buf), buf);
        s.buf = [das.stored.hi, das.stored.lo];
    }
    for _ in 0..s.shifts {
        let pair = machine::dca(DoubleWord {
            hi: s.mpac[0],
            lo: s.mpac[1],
        });
        let das = machine::das(
            pair,
            DoubleWord {
                hi: s.mpac[0],
                lo: s.mpac[1],
            },
        );
        // DDOUBL keeps A's overflow, which a dividend below the divisor never has.
        s.mpac[0] = das.stored.hi;
        s.mpac[1] = das.stored.lo;
    }

    // MAXTEST.
    let maxdv = s.maxdvsw == Word::PLUS_ZERO && zero(machine::ad(machine::cs(s.mpac[0]), s.buf[0]));
    let minor = if maxdv {
        // MAXDV: the major parts are equal.
        s.mpac[0] = POSMAX;
        let a = machine::ad(machine::cs(s.buf[1]), s.mpac[1]);
        Ok(machine::ad(a, s.buf[0]))
    } else {
        s.genddv()
    };
    // FINALDV: ZL; DV BUF.
    let a = match minor {
        Ok(a) => machine::dv(Pair { a, l: Register::ZERO }, s.buf[0]).a,
        Err(a) => a,
    };
    s.finish(a);
    s.mpac[2] = Word::PLUS_ZERO;
    s.done()
}

impl Ddv {
    /// GENDDV (INTERP:2002-2040): the major part of the quotient in MPAC, and A the dividend
    /// of its minor part, which FINALDV divides.
    ///
    /// A zero left by `-UP` skips that divide: it goes to MPAC+1 as it is, a −0 too, and an `Err`
    /// says so.
    fn genddv(&mut self) -> Result<Register, Register> {
        let p = machine::dv(
            machine::dca(DoubleWord {
                hi: self.mpac[0],
                lo: self.mpac[1],
            }),
            self.buf[0],
        );
        self.mpac[0] = p.a.corrected();
        self.mpac[1] = p.l.corrected();
        let product = machine::mp(machine::cs(self.mpac[0]), self.buf[1]);
        let mut a = machine::ad(product.a, self.mpac[1]);
        if ovsk(a) {
            a = machine::su(a, self.buf[0]);
            self.mpac[0] = incr(self.mpac[0]);
        } else if zero_or_minus(a) {
            // -UP.
            if zero(a) {
                return Err(a);
            }
            self.mpac[0] = dim(self.mpac[0]);
            return Ok(machine::ad(a, self.buf[0]));
        }
        // +DOWN.
        a = machine::su(a, self.buf[0]);
        if zero(a) {
            self.mpac[0] = incr(self.mpac[0]);
            return Ok(a);
        }
        if zero_or_minus(a) {
            return Ok(machine::ad(a, self.buf[0]));
        }
        self.mpac[0] = incr(self.mpac[0]);
        Ok(a)
    }
}

/// `DIM K` on erasable: K's magnitude less one, a zero kept.
fn dim(k: Word) -> Word {
    match k.as_i16() {
        0 => k,
        v if v > 0 => machine::su(Register::load(k), Word::from_bits(1)).corrected(),
        _ => machine::ad(Register::load(k), Word::from_bits(1)).corrected(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::arith::{Fixed, Scale};

    fn dp(units: i32) -> DoubleWord {
        match Fixed::from_units(crate::arith::Ty::dp(Scale::new(0)), units).unwrap().words() {
            crate::arith::Words::Double(words) => words,
            crate::arith::Words::Single(_) => unreachable!(),
        }
    }

    fn value(words: DoubleWord) -> i64 {
        i64::from(words.hi.as_i16()) * (1 << 14) + i64::from(words.lo.as_i16())
    }

    /// Why the compiler runs `VAGREE` before `ABVAL`: a lower word of the other sign's zero
    /// under a negative upper word (a widened `sp`'s +0) puts -0 in the middle of the sum of the
    /// squares, and SQRT's root is then thousands of units off. The agreeing -0 gives the exact
    /// length, 6.5 at 2^-23: 3328 and 0.
    #[test]
    fn abval_needs_agreeing_zeros() {
        let u = 1 << 23;
        let length = |lo| {
            let z = DoubleWord { hi: dp(-6 * u).hi, lo };
            value(abval([dp(3 * u / 2), dp(2 * u), z]).mpac.double())
        };
        assert_eq!(length(Word::MINUS_ZERO), 3328 << 14);
        let wrong = (length(Word::PLUS_ZERO) - (3328 << 14)).abs();
        assert!(wrong > 1000, "{wrong}");
    }

    #[test]
    fn dmp_of_halves_is_a_quarter() {
        let half = dp(1 << 27);
        assert_eq!(value(dmp(half, half).double()), 1 << 26);
    }

    /// With words that agree in sign, as every `dp` in memory has, the partial products all
    /// carry the product's sign, and the one word DMPSUB drops is the exact product's bits below
    /// MPAC+2. So the `dp` is the exact product truncated toward zero, its words agreeing.
    #[test]
    fn dmp_of_agreeing_words_is_the_exact_product_truncated() {
        let mut seed = 0x2545_f491_u64;
        let mut next = || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            let max = (1i64 << 28) - 1;
            let edges = [0, 1, -1, max, -max, (1 << 14) - 1, -(1 << 14), 1 << 14];
            match seed % 8 {
                0 => edges[(seed >> 8) as usize % edges.len()],
                _ => (seed >> 3) as i64 % (2 * max + 1) - max,
            }
        };
        for _ in 0..200_000 {
            let (a, b) = (next(), next());
            let got = dmp(dp(a as i32), dp(b as i32)).double();
            assert_eq!(value(got), a * b / (1 << 28), "{a} × {b}");
            let agree = got.hi.as_i16() == 0 || got.lo.as_i16() == 0 || got.hi.is_negative() == got.lo.is_negative();
            assert!(agree, "{a} × {b}: {got:?}");
            // Never −0 beside a positive word, which yaAGC's `DV` misreads (channel kb).
            let minus_zero = |w: Word| w.bits() == 0o77777;
            let plus = |w: Word| !w.is_negative() && w.as_i16() != 0;
            assert!(!(minus_zero(got.lo) && plus(got.hi)), "{a} × {b}: {got:?}");
            assert!(!(minus_zero(got.hi) && plus(got.lo)), "{a} × {b}: {got:?}");
        }
    }

    /// DOT of vectors with agreeing words: OVFIND is set whenever the exact dot product is out
    /// of range, and when it is not set the `dp` in MPAC, MPAC+1 is within `DOT_ERROR` units below
    /// the exact one (each of the three products truncates), of its sign.
    #[test]
    fn dot_sets_ovfind_when_out_of_range_and_is_close_otherwise() {
        let mut seed = 0x6c07_8965_u64;
        let mut next = |below: i64| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed >> 3) as i64 % below
        };
        let max = (1i64 << 28) - 1;
        let (mut worst, mut overflows) = (0, 0);
        for i in 0..300_000 {
            let mut component = || {
                let size = match i % 3 {
                    0 => next(max + 1),
                    1 => max - next(1 << 26),
                    _ => {
                        let bits = next(28) + 1;
                        next(1 << bits).min(max)
                    }
                };
                if next(2) == 0 { size } else { -size }
            };
            let (m, k): (Vec<i64>, Vec<i64>) = (0..3).map(|_| (component(), component())).unzip();
            let got = dot(
                std::array::from_fn(|c| dp(m[c] as i32)),
                std::array::from_fn(|c| dp(k[c] as i32)),
            );
            let exact = (0..3).map(|c| i128::from(m[c]) * i128::from(k[c])).sum::<i128>() / (1 << 28);
            if exact.abs() > i128::from(max) {
                overflows += 1;
                assert!(got.overflow(), "{m:?} . {k:?}: {exact} out of range but no OVFIND");
                continue;
            }
            // A false alarm: x + y overflowed though the total fits, which the check allows.
            if got.overflow() {
                continue;
            }
            let q = i128::from(value(got.mpac.double()));
            let short = exact.abs() - q.abs();
            assert!(
                q == 0 || exact == 0 || (q < 0) == (exact < 0),
                "{m:?} . {k:?}: {q} for {exact}"
            );
            worst = worst.max(short.abs());
        }
        assert!(overflows > 1000 && worst <= DOT_ERROR.into());
    }

    /// VXV of vectors with agreeing words: OVFIND is set when, and only when, a component's exact
    /// value is out of range (to within the products' truncation), and each component it leaves
    /// otherwise is within `CROSS_ERROR` units of the exact one.
    #[test]
    fn vxv_sets_ovfind_when_a_component_is_out_of_range_and_is_close_otherwise() {
        let mut seed = 0x2545_f491_u64;
        let mut next = |below: i64| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed >> 3) as i64 % below
        };
        let max = (1i64 << 28) - 1;
        let (mut worst, mut overflows) = (0, 0);
        for i in 0..300_000 {
            let mut component = || {
                let size = match i % 3 {
                    0 => next(max + 1),
                    1 => max - next(1 << 27),
                    _ => {
                        let bits = next(28) + 1;
                        next(1 << bits).min(max)
                    }
                };
                if next(2) == 0 { size } else { -size }
            };
            let (m, k): (Vec<i64>, Vec<i64>) = (0..3).map(|_| (component(), component())).unzip();
            let got = vxv(
                std::array::from_fn(|c| dp(m[c] as i32)),
                std::array::from_fn(|c| dp(k[c] as i32)),
            );
            let product = |a: usize, b: usize| i128::from(m[a]) * i128::from(k[b]);
            let exact: Vec<i128> = [(1, 2), (2, 0), (0, 1)]
                .iter()
                .map(|&(a, b)| (product(a, b) - product(b, a)) / (1 << 28))
                .collect();
            let limit = i128::from(max);
            let slack = i128::from(CROSS_ERROR);
            if exact.iter().any(|e| e.abs() > limit + slack) {
                overflows += 1;
                assert!(got.overflow(), "{m:?} x {k:?}: {exact:?} out of range but no OVFIND");
                continue;
            }
            if got.overflow() {
                assert!(
                    exact.iter().any(|e| e.abs() >= limit - slack),
                    "{m:?} x {k:?}: {exact:?} fits but OVFIND"
                );
                continue;
            }
            for (c, e) in exact.iter().enumerate() {
                let q = i128::from(value(got.component(c)));
                worst = worst.max((e - q).abs());
            }
        }
        assert!(
            overflows > 1000 && worst <= CROSS_ERROR.into(),
            "{overflows} overflows, worst {worst}"
        );
    }

    /// Random `dp`s with agreeing words, of every size, near the limit a third of the time.
    fn components(seed: u64) -> impl FnMut(usize) -> i64 {
        let mut seed = seed;
        let mut next = move |below: i64| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed >> 3) as i64 % below
        };
        move |i: usize| {
            let max = (1i64 << 28) - 1;
            let size = match i % 3 {
                0 => next(max + 1),
                1 => max - next(1 << 27),
                _ => {
                    let bits = next(28) + 1;
                    next(1 << bits).min(max)
                }
            };
            if next(2) == 0 { size } else { -size }
        }
    }

    /// VAD and VSU of vectors with agreeing words: OVFIND is set when, and only when, a
    /// component's exact sum is out of range, and each component is the exact sum otherwise.
    #[test]
    fn vad_sets_ovfind_when_and_only_when_a_component_is_out_of_range() {
        let mut component = components(0x51ed_270b);
        let max = (1i64 << 28) - 1;
        let mut overflows = 0;
        for i in 0..300_000 {
            let subtract = i % 2 == 1;
            let (m, k): (Vec<i64>, Vec<i64>) = (0..3).map(|_| (component(i), component(i))).unzip();
            let got = vad(
                std::array::from_fn(|c| dp(m[c] as i32)),
                std::array::from_fn(|c| dp(k[c] as i32)),
                subtract,
            );
            let exact: Vec<i64> = (0..3).map(|c| if subtract { m[c] - k[c] } else { m[c] + k[c] }).collect();
            if exact.iter().any(|e| e.abs() > max) {
                overflows += 1;
                assert!(got.overflow(), "{m:?} {k:?} {subtract}: {exact:?} out of range but no OVFIND");
                continue;
            }
            assert!(!got.overflow(), "{m:?} {k:?} {subtract}: {exact:?} fits but OVFIND");
            for (c, e) in exact.iter().enumerate() {
                assert_eq!(value(got.component(c)), *e, "{m:?} {k:?} {subtract}");
            }
        }
        assert!(overflows > 1000, "{overflows} overflows");
    }

    /// VXSC of a vector and a `dp` with agreeing words: it never sets OVFIND, and each component
    /// is within `SCALE_ERROR` units of the exact product.
    #[test]
    fn vxsc_is_within_its_bound_of_the_exact_products() {
        let mut component = components(0x2f6b_1d3a);
        let mut worst = 0;
        for i in 0..300_000 {
            let m: Vec<i64> = (0..3).map(|_| component(i)).collect();
            let k = component(i + 1);
            let got = vxsc(std::array::from_fn(|c| dp(m[c] as i32)), dp(k as i32));
            assert!(!got.overflow(), "{m:?} * {k}");
            for (c, m) in m.iter().enumerate() {
                let exact = i128::from(*m) * i128::from(k);
                let q = i128::from(value(got.component(c))) * (1 << 28);
                worst = worst.max((exact - q).abs());
            }
        }
        assert!(
            worst <= i128::from(SCALE_ERROR) << 28,
            "worst {}",
            worst as f64 / f64::from(1 << 28)
        );
    }

    /// ABVAL of vectors with agreeing words: OVFIND is set when the exact square of the length
    /// is out of range, and the length is within `ABS_ERROR` units of the exact one otherwise.
    #[test]
    fn abval_is_within_its_bound_of_the_exact_length() {
        let mut component = components(0x51c3_77e1);
        let (mut worst, mut overflows) = (0i128, 0);
        for i in 0..300_000 {
            // Every size of vector, down to ones whose square is only in MPAC+2 or below it.
            let shift = (i / 3) % 29;
            let m: Vec<i64> = (0..3).map(|_| component(i) >> shift).collect();
            let got = abval(std::array::from_fn(|c| dp(m[c] as i32)));
            let square: i128 = m.iter().map(|m| i128::from(*m) * i128::from(*m)).sum();
            if got.overflow() {
                overflows += 1;
                assert!(square >= (1 << 56) - (1 << 30), "{m:?}: OVFIND, but |v|² is {square}");
                continue;
            }
            assert!(square < 1 << 56, "{m:?}: no OVFIND, but |v|² is {square}");
            let exact = isqrt(square as u128) as i128;
            let error = (i128::from(value(got.mpac.double())) - exact).abs();
            worst = worst.max(error);
        }
        assert!(overflows > 1000, "only {overflows} overflowed");
        assert!(worst <= i128::from(ABS_ERROR), "worst {worst}");
    }

    /// ABVAL on any words at all never reaches SQRTABRT: `abval` would panic.
    #[test]
    fn abval_never_aborts() {
        let mut seed = 0x9e37_79b9_7f4a_7c15u64;
        let mut word = move || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            Word::from_bits((seed >> 20) as u16 & 0o77777)
        };
        for _ in 0..300_000 {
            let _ = abval(std::array::from_fn(|_| DoubleWord { hi: word(), lo: word() }));
        }
    }

    /// UNIT of vectors with agreeing words, of every size: OVFIND is set when the exact square
    /// of the length is out of range or so small that `VSQSUB`'s triple drops it all, and each
    /// component is within `UNIT_ERROR` units of the exact half-unit component otherwise.
    #[test]
    fn unit_is_within_its_bound_of_the_exact_half_unit_vector() {
        let mut component = components(0x6a0f_11c5);
        let (mut worst, mut overflows, mut small) = (0f64, 0, 0);
        for i in 0..300_000 {
            let shift = (i / 3) % 29;
            let m: Vec<i64> = (0..3).map(|_| component(i) >> shift).collect();
            let got = unit(std::array::from_fn(|c| dp(m[c] as i32)));
            let square: i128 = m.iter().map(|m| i128::from(*m) * i128::from(*m)).sum();
            if got.overflow() {
                overflows += 1;
                assert!(
                    !(3 << 14..(1 << 56) - (1 << 30)).contains(&square),
                    "{m:?}: OVFIND, but |v|² is {square}"
                );
                continue;
            }
            assert!(square < 1 << 56, "{m:?}: no OVFIND, but |v|² is {square}");
            if square < 1 << 30 {
                small += 1;
            }
            let length = (square as f64).sqrt();
            for (c, k) in m.iter().enumerate() {
                let exact = *k as f64 * f64::from(1 << 27) / length;
                // What VSQSUB's triples drop from |v|², up to 3 × 2^-42, makes each component
                // long by up to √(|v|² / (|v|² − 3 × 2^-42)) of it.
                let short = square as f64 - f64::from(3 << 14);
                let dropped = if short > 0.0 {
                    exact.abs() * ((square as f64 / short).sqrt() - 1.0)
                } else {
                    f64::INFINITY
                };
                let e = (value(got.component(c)) as f64 - exact).abs() - dropped;
                worst = worst.max(e);
            }
        }
        assert!(overflows > 1000, "only {overflows} overflowed");
        assert!(small > 1000, "only {small} small");
        assert!(worst <= UNIT_ERROR as f64, "worst {worst}");
    }

    /// UNIT on any words at all never reaches SQRTABRT, nor panics.
    #[test]
    fn unit_never_aborts() {
        let mut seed = 0x7f4a_7c15_9e37_79b9u64;
        let mut word = move || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            Word::from_bits((seed >> 20) as u16 & 0o77777)
        };
        for _ in 0..300_000 {
            let _ = unit(std::array::from_fn(|_| DoubleWord { hi: word(), lo: word() }));
        }
    }

    fn isqrt(n: u128) -> u128 {
        let mut x = (n as f64).sqrt() as u128;
        while x * x > n {
            x -= 1;
        }
        while (x + 1) * (x + 1) <= n {
            x += 1;
        }
        x
    }

    /// DDV's quotient of agreeing words, as DLOAD leaves them, against the exact one truncated
    /// toward zero: within `DDV_ERROR` units of it, and of its sign.
    #[test]
    fn ddv_is_within_its_bound_of_the_truncated_quotient() {
        let mut seed = 0x9e37_79b9_u64;
        let mut next = |below: i64| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed >> 3) as i64 % below
        };
        let mut worst = (0, 0);
        for i in 0..400_000 {
            let max = (1i64 << 28) - 1;
            // Divisors and dividends of every size: a magnitude below a random power of two.
            let d = match i % 4 {
                0 => next(1 << 14) + 1,
                1 => max - next(1 << 10),
                _ => {
                    let bits = next(28) + 1;
                    next(1 << bits).min(max - 1) + 1
                }
            };
            let n = match i % 3 {
                0 if i % 2 == 0 => next(d.min(4096)),
                0 => d - 1 - next(d.min(1 << 8)),
                1 => next(d),
                _ => {
                    let bits = next(28) + 1;
                    next(d.min(1 << bits))
                }
            };
            let n = if next(2) == 0 { n } else { -n };
            let d = if next(2) == 0 { d } else { -d };
            let got = ddv(Triple([dp(n as i32).hi, dp(n as i32).lo, Word::PLUS_ZERO]), dp(d as i32));
            assert!(!got.overflow, "{n} / {d}");
            let exact = (i128::from(n) << 28) / i128::from(d);
            let q = value(got.mpac.double());
            let short = exact.abs() - i128::from(q.abs());
            assert!(q == 0 || exact == 0 || (q < 0) == (exact < 0), "{n} / {d}: {q} for {exact}");
            if short > worst.0 || short < worst.1 {
                worst = (worst.0.max(short), worst.1.min(short));
            }
        }
        // Never more than `DDV_ERROR` either way. 20 million of these cases found 3 short and 4 over.
        assert!(
            worst.0 <= i128::from(DDV_ERROR) && -worst.1 <= i128::from(DDV_ERROR),
            "how far DDV falls short of the exact quotient (most, least): {worst:?}"
        );
    }
}
