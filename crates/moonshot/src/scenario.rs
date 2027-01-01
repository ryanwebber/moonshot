//! `moonshot scenario`: turns a NASSP scenario flown with Luminary099 into one that flies a
//! moonshot program (docs/nassp.md, 4). The LM's AGC block keeps the hardware (the counters,
//! the input channels) and loses Luminary's erasable; the program's pad load is written in its
//! place, at the program's addresses and in its scales, converted from the Luminary words that
//! hold the same quantities. The AGC is left as a GOJAM leaves it, so the program starts at
//! 04000 as it would on the pad. The CSM and everything outside the LM's AGC block stay as they
//! were, but for the LM's `APOLLONO`, which names the rope NASSP loads.

use std::collections::{BTreeMap, HashMap};

use agc::{
    Word,
    arith::{Fixed, Scale, Ty, Words},
};
use anyhow::{Context, bail, ensure};
use compiler::{report::PadLine, units::Unit};

/// Luminary's erasable symbols, from a yaYUL listing of Luminary099, by flat address: E-bank ×
/// 0400 + the offset in the bank, as a scenario's `EMEM` lines give it. NASSP's Luminary099 rope
/// is the one yaYUL builds from Virtual AGC's source, but for the parity bits, so the listing's
/// addresses are the scenario's.
pub struct Luminary {
    symbols: HashMap<String, u16>,
}

impl Luminary {
    /// Reads the symbol table at the end of a yaYUL listing: entries like `4656,E:   REFSMMAT
    /// E3,1733`, three to a line. Fixed-memory symbols are left out.
    pub fn from_listing(listing: &str) -> anyhow::Result<Self> {
        let table = listing
            .find("Symbol Table")
            .context("the listing has no symbol table: is it a yaYUL listing?")?;
        let mut symbols = HashMap::new();
        for entry in listing[table..].lines().flat_map(|line| line.split('\t')) {
            let Some((_, rest)) = entry.split_once(':') else { continue };
            let mut fields = rest.split_whitespace();
            let (Some(name), Some(at), None) = (fields.next(), fields.next(), fields.next()) else {
                continue;
            };
            if let Some(address) = erasable_address(at) {
                symbols.insert(name.to_string(), address);
            }
        }
        ensure!(!symbols.is_empty(), "the listing's symbol table has no erasable symbols");
        Ok(Self { symbols })
    }

    /// The flat address of an erasable symbol.
    pub fn address(&self, name: &str) -> anyhow::Result<u16> {
        self.symbols
            .get(name)
            .copied()
            .with_context(|| format!("the Luminary listing has no erasable symbol {name}"))
    }
}

/// `E3,1733` (switched erasable, at 1400-1777 in the bank) or a plain octal address below 04000
/// (unswitched erasable, or a register or counter). `None` for fixed memory.
fn erasable_address(text: &str) -> Option<u16> {
    let (bank, offset) = match text.split_once(',') {
        Some((bank, offset)) => (bank.strip_prefix('E')?.parse::<u16>().ok()?, offset),
        None => (0, text),
    };
    let offset = u16::from_str_radix(offset, 8).ok()?;
    match text.contains(',') {
        true if (0o1400..0o2000).contains(&offset) && bank < 8 => Some(bank * 0o400 + offset - 0o1400),
        false if offset < 0o4000 => Some(offset),
        _ => None,
    }
}

/// How a quantity's numbers are laid out, and the suffix that names each one in the pad.
#[derive(Clone, Copy)]
enum Shape {
    Scalar,
    Vector,
    Matrix,
}

impl Shape {
    fn suffixes(self) -> Vec<String> {
        match self {
            Shape::Scalar => vec![String::new()],
            Shape::Vector => (0..3).map(|i| format!("[{i}]")).collect(),
            Shape::Matrix => (0..9).map(|n| format!("[{}][{}]", n / 3, n % 3)).collect(),
        }
    }
}

/// One double-precision Luminary variable that a quantity adds up, and its scale about each
/// body: the exponent k of Bk, the value being its words' fraction times 2^k.
struct Term {
    symbol: &'static str,
    moon: i16,
    earth: i16,
}

/// A quantity the pad can load from Luminary's erasable.
struct Quantity {
    name: &'static str,
    shape: Shape,
    /// Its unit in Luminary, as a type writes it.
    unit: &'static str,
    terms: &'static [Term],
}

const fn term(symbol: &'static str, moon: i16, earth: i16) -> Term {
    Term { symbol, moon, earth }
}

/// What the pad can load, with the Luminary099 symbols and scales that hold each: LUMINARY 1A's
/// erasable assignments and INTEGRATION INITIALIZATION (the LM's permanent state vector is the
/// conic RCV, VCV plus the deviation DELTA, NUV at TET).
const QUANTITIES: &[Quantity] = &[
    Quantity {
        name: "refsmmat",
        shape: Shape::Matrix,
        unit: "",
        terms: &[term("REFSMMAT", 1, 1)],
    },
    Quantity {
        name: "lm.position",
        shape: Shape::Vector,
        unit: "m",
        terms: &[term("RCVLEM", 27, 29), term("DELTALEM", 18, 22)],
    },
    Quantity {
        name: "lm.velocity",
        shape: Shape::Vector,
        unit: "m/cs",
        terms: &[term("VCVLEM", 5, 7), term("NUVLEM", -1, 3)],
    },
    Quantity {
        name: "lm.time",
        shape: Shape::Scalar,
        unit: "cs",
        terms: &[term("TETLEM", 28, 28)],
    },
    Quantity {
        name: "site",
        shape: Shape::Vector,
        unit: "m",
        terms: &[term("RLS", 27, 27)],
    },
    Quantity {
        name: "tland",
        shape: Shape::Scalar,
        unit: "cs",
        terms: &[term("TLAND", 28, 28)],
    },
];

/// The quantities' names, for usage and errors.
#[must_use]
pub fn quantity_names() -> Vec<&'static str> {
    QUANTITIES.iter().map(|q| q.name).collect()
}

/// A value exactly: `m × 2^e`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Exact {
    m: i128,
    e: i32,
}

impl Exact {
    fn plus(self, other: Exact) -> Exact {
        let e = self.e.min(other.e);
        Exact {
            m: (self.m << (self.e - e)) + (other.m << (other.e - e)),
            e,
        }
    }

    fn to_f64(self) -> f64 {
        self.m as f64 * 2f64.powi(self.e)
    }
}

/// `n / d`, rounded half away from zero. `d` is positive.
fn round_div(n: i128, d: i128) -> i128 {
    let q = (2 * n.abs() + d) / (2 * d);
    if n < 0 { -q } else { q }
}

/// The LM computer's erasable, as its scenario block saves it: every word not listed is 0.
pub type Memory = BTreeMap<u16, u16>;

/// One component of a quantity in Luminary's erasable.
fn luminary_value(memory: &Memory, luminary: &Luminary, q: &Quantity, component: u16, moon: bool) -> anyhow::Result<Exact> {
    let word = |address: u16| Word::from_bits(memory.get(&address).copied().unwrap_or(0));
    let mut sum = Exact { m: 0, e: 0 };
    for term in q.terms {
        let at = luminary.address(term.symbol)? + 2 * component;
        let hi = i128::from(word(at).as_i16());
        let lo = i128::from(word(at + 1).as_i16());
        let k = if moon { term.moon } else { term.earth };
        sum = sum.plus(Exact {
            m: hi * (1 << 14) + lo,
            e: i32::from(k) - 28,
        });
    }
    Ok(sum)
}

/// Whether Luminary's state vectors are about the moon: MOONFLAG, bit 12 of FLAGWRD0.
fn about_moon(memory: &Memory, luminary: &Luminary) -> anyhow::Result<bool> {
    let flags = memory.get(&luminary.address("FLAGWRD0")?).copied().unwrap_or(0);
    Ok(flags & (1 << 11) != 0)
}

/// One pad number, as `pad_load` converts it.
pub struct Loaded {
    /// The pad line's name, `nav.position[0]`.
    pub name: String,
    /// The quantity's component it is, `lm.position[0]`.
    pub from: String,
    /// Its value in Luminary's unit, which `unit` names.
    pub value: f64,
    pub unit: &'static str,
    /// The words written, each a flat address and its value.
    pub words: Vec<(u16, u16)>,
}

/// The pad load of a program, each pad line from the quantity `map` names for it: `map` pairs a
/// pad var or part of one (`nav.position`) with a quantity (`lm.position`). Each pad number must
/// come from exactly one quantity, and each quantity named must fill every number of its part.
pub fn pad_load(pad: &[PadLine], map: &[(String, String)], luminary: &Luminary, memory: &Memory) -> anyhow::Result<Vec<Loaded>> {
    let moon = about_moon(memory, luminary)?;
    let mut used = vec![0; map.len()];
    let mut loaded = Vec::new();
    for line in pad {
        let mut found = None;
        for (i, (part, quantity)) in map.iter().enumerate() {
            let q = QUANTITIES
                .iter()
                .find(|q| q.name == quantity)
                .with_context(|| format!("no quantity `{quantity}`: there are {}", quantity_names().join(", ")))?;
            let Some(suffix) = line.name.strip_prefix(part.as_str()) else {
                continue;
            };
            if let Some(component) = q.shape.suffixes().iter().position(|s| s == suffix) {
                ensure!(
                    found.is_none(),
                    "pad number {} is given twice: by `{part}` and another",
                    line.name
                );
                found = Some((i, q, component));
            }
        }
        let (i, q, component) = found.with_context(|| {
            format!(
                "pad number {} ({}) has no quantity: give its var or part with --pad NAME=QUANTITY",
                line.name, line.ty
            )
        })?;
        used[i] += 1;
        let component = u16::try_from(component).expect("at most 9 components");
        let value = luminary_value(memory, luminary, q, component, moon)?;
        let words = encode(line, value, q.unit)?;
        loaded.push(Loaded {
            name: line.name.clone(),
            from: format!("{}{}", q.name, q.shape.suffixes()[usize::from(component)]),
            value: value.to_f64(),
            unit: q.unit,
            words,
        });
    }
    for ((part, quantity), used) in map.iter().zip(used) {
        let q = QUANTITIES.iter().find(|q| q.name == quantity).expect("checked above");
        let want = q.shape.suffixes().len();
        ensure!(
            used == want,
            "`{part}={quantity}` fills {used} pad numbers, not {want}: `{part}` must name a pad \
             var or a part of one shaped as {quantity} is"
        );
    }
    Ok(loaded)
}

/// `value`, in `from`, as `line`'s words.
fn encode(line: &PadLine, value: Exact, from: &str) -> anyhow::Result<Vec<(u16, u16)>> {
    let to = Unit::parse(&line.unit).map_err(|e| anyhow::anyhow!("pad number {}'s unit: {e:?}", line.name))?;
    let from_unit = Unit::parse(from).expect("the quantities' units parse");
    let factor = from_unit.factor_to(to).with_context(|| {
        format!(
            "pad number {} is in {}, which isn't a measure of {from}",
            line.name, line.unit
        )
    })?;
    let (num, den) = factor.ratio().context("the unit factor is too large")?;
    let ty = match line.words {
        1 => Ty::sp(Scale::new(line.scale)),
        2 => Ty::dp(Scale::new(line.scale)),
        n => bail!("pad number {} is {n} words: only sp and dp are loaded", line.name),
    };
    // units = value × factor / 2^unit_exponent, all exact until the one rounding.
    let shift = value.e - ty.unit_exponent();
    let (num, den) = (i128::try_from(num)?, i128::try_from(den)?);
    let power = |shift: i32| 1i128.checked_shl(shift.unsigned_abs()).filter(|p| *p > 0);
    let (n, d) = if shift >= 0 {
        (power(shift).and_then(|p| (value.m * num).checked_mul(p)), Some(den))
    } else {
        (Some(value.m * num), power(shift).and_then(|p| den.checked_mul(p)))
    };
    let (n, d) = n
        .zip(d)
        .with_context(|| format!("pad number {}'s scale is too far from Luminary's", line.name))?;
    let units = round_div(n, d);
    let fixed = i32::try_from(units)
        .ok()
        .and_then(|units| Fixed::from_units(ty, units))
        .with_context(|| {
            format!(
                "pad number {} is {} {from} in Luminary: out of range of {}",
                line.name,
                value.to_f64(),
                line.ty
            )
        })?;
    Ok(match fixed.words() {
        Words::Single(w) => vec![(line.address, w.bits())],
        Words::Double(w) => vec![(line.address, w.hi.bits()), (line.address + 1, w.lo.bits())],
    })
}

/// The hardware counters, whose words the new block keeps: TIME2 to CDUZ (024-034) and the PIPAs
/// (037-041). Every other word of Luminary's is dropped, so none names a restart the program
/// would take (no REDOCTR).
fn is_counter(address: u16) -> bool {
    (0o24..=0o34).contains(&address) || (0o37..=0o41).contains(&address)
}

/// The channels a GOJAM writes 0 to (5, 6, 010-014, 034, 035), in the decimal a scenario's
/// `VICHAN` and `OCHAN` lines number them by.
const CLEARED_CHANNELS: [u16; 9] = [5, 6, 8, 9, 10, 11, 12, 28, 29];

/// The STATE bits a GOJAM clears: ExtraCode, InIsr to ExtraDelay, DownruptTimeValid, ParityFail,
/// and TookBZF to Trap32. AllowInterrupt (bit 3) it sets.
const STATE_CLEARED: u32 = (1 << 2) | (0o777 << 4) | (1 << 13) | (1 << 23) | (0o37 << 27);
const STATE_ALLOW_INTERRUPT: u32 = 1 << 3;

/// Where the LM's vessel and its AGC block are in a scenario's lines.
struct Lm {
    apollo_no: usize,
    agc: (usize, usize),
}

fn find_lm(lines: &[&str]) -> anyhow::Result<Lm> {
    let mut lms = lines.iter().enumerate().filter(|(_, line)| {
        !line.starts_with(char::is_whitespace)
            && (line.trim_end().ends_with(":ProjectApollo/LEM") || line.trim_end().ends_with(":ProjectApollo\\LEM"))
    });
    let (start, _) = lms
        .next()
        .context("the scenario has no LM (a vessel of class ProjectApollo/LEM)")?;
    ensure!(lms.next().is_none(), "the scenario has more than one LM");
    let end = (start..lines.len())
        .find(|&i| lines[i].trim_end() == "END")
        .context("the LM's vessel has no END")?;
    let find = |what: &str| (start..end).find(|&i| lines[i].trim() == what || lines[i].trim().starts_with(&format!("{what} ")));
    let apollo_no = find("APOLLONO").context("the LM has no APOLLONO")?;
    let agc_begin = find("AGC_BEGIN").context("the LM has no AGC block (AGC_BEGIN)")?;
    let agc_end = (agc_begin..end)
        .find(|&i| lines[i].trim() == "AGC_END")
        .context("the LM's AGC block has no AGC_END")?;
    Ok(Lm {
        apollo_no,
        agc: (agc_begin, agc_end),
    })
}

/// A line of an AGC block: its key and value.
fn key_value(line: &str) -> (&str, &str) {
    let line = line.trim();
    line.split_once(char::is_whitespace)
        .map_or((line, ""), |(k, v)| (k, v.trim()))
}

/// The LM computer's erasable, from its AGC block's `EMEM` lines.
pub fn lm_memory(scenario: &str) -> anyhow::Result<Memory> {
    let lines: Vec<&str> = scenario.lines().collect();
    let lm = find_lm(&lines)?;
    let mut memory = Memory::new();
    for line in &lines[lm.agc.0 + 1..lm.agc.1] {
        let (key, value) = key_value(line);
        if let Some(address) = key.strip_prefix("EMEM") {
            let address = u16::from_str_radix(address, 8).with_context(|| format!("bad EMEM line `{line}`"))?;
            let value = u16::from_str_radix(value, 8).with_context(|| format!("bad EMEM line `{line}`"))?;
            ensure!(address < 0o4000 && value <= 0o77777, "bad EMEM line `{line}`");
            memory.insert(address, value);
        }
    }
    Ok(memory)
}

/// `scenario` with the LM's AGC block flying the program whose pad `pad` is (see the module).
pub fn convert(scenario: &str, pad: &[(u16, u16)]) -> anyhow::Result<String> {
    let lines: Vec<&str> = scenario.lines().collect();
    let lm = find_lm(&lines)?;
    let memory = lm_memory(scenario)?;

    // Z is always saved; the counters as they were; the pad, zeros too.
    let mut words: Memory = memory
        .iter()
        .filter(|(a, _)| is_counter(**a))
        .map(|(a, v)| (*a, *v))
        .collect();
    words.insert(0o5, 0o4000);
    for &(address, value) in pad {
        ensure!(
            !is_counter(address) && address != 0o5,
            "pad word at {address:04o} is a counter or Z"
        );
        words.insert(address, value);
    }

    let mut out: Vec<String> = Vec::with_capacity(lines.len());
    let mut emem_written = false;
    let mut chan33 = false;
    for (i, &line) in lines.iter().enumerate() {
        if i == lm.apollo_no {
            let indent = &line[..line.len() - line.trim_start().len()];
            out.push(format!("{indent}APOLLONO Moonshot"));
            continue;
        }
        if i <= lm.agc.0 || i > lm.agc.1 {
            out.push(line.to_string());
            continue;
        }
        let indent = &line[..line.len() - line.trim_start().len()];
        let (key, value) = key_value(line);
        let set = |value: &dyn std::fmt::Display| format!("{indent}{key} {value}");
        let channel = |prefix: &str| key.strip_prefix(prefix).and_then(|n| n.parse::<u16>().ok());
        if i == lm.agc.1 {
            if !emem_written {
                out.extend(words.iter().map(|(a, v)| format!("  EMEM{a:04o} {v:o}")));
            }
            if !chan33 {
                out.push(format!("  VICHAN027 {}", 0o2000));
            }
            out.push(line.to_string());
        } else if key.starts_with("EMEM") {
            if !emem_written {
                out.extend(words.iter().map(|(a, v)| format!("{indent}EMEM{a:04o} {v:o}")));
                emem_written = true;
            }
        } else if key == "STATE" {
            let state: u32 = value.parse().with_context(|| format!("bad STATE line `{line}`"))?;
            out.push(set(&(state & !STATE_CLEARED | STATE_ALLOW_INTERRUPT)));
        } else if matches!(key, "STATE2" | "IDXV" | "VOC7") || key.starts_with("VINT") {
            out.push(set(&0));
        } else if key == "NEXTZ" {
            out.push(set(&0o4000));
        } else if channel("VICHAN") == Some(7)
            || channel("VICHAN")
                .or_else(|| channel("OCHAN"))
                .is_some_and(|n| CLEARED_CHANNELS.contains(&n))
        {
            // Dropped: the superbank (the program sets its own) and what a GOJAM clears.
        } else if channel("VICHAN") == Some(27) {
            // Channel 033: a GOJAM sets bit 11, the AGC warning.

            let bits: u32 = value.parse().with_context(|| format!("bad VICHAN line `{line}`"))?;
            out.push(set(&(bits | 0o2000)));
            chan33 = true;
        } else {
            out.push(line.to_string());
        }
    }
    let mut text = out.join("\n");
    if scenario.ends_with('\n') {
        text.push('\n');
    }
    Ok(text)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn line(name: &str, address: u16, words: u32, scale: i16, unit: &str) -> PadLine {
        PadLine {
            name: name.to_string(),
            address,
            words,
            ty: format!("dp<B{scale}>"),
            scale,
            unit: unit.to_string(),
            writers: Vec::new(),
            copy: false,
        }
    }

    #[test]
    fn listing_addresses_are_flat() {
        assert_eq!(erasable_address("E3,1733"), Some(0o1733 - 0o1400 + 0o1400));
        assert_eq!(erasable_address("E4,1422"), Some(0o2022));
        assert_eq!(erasable_address("E5,1400"), Some(0o2400));
        assert_eq!(erasable_address("0074"), Some(0o74));
        assert_eq!(erasable_address("0000024"), Some(0o24));
        assert_eq!(erasable_address("05,3525"), None);
        assert_eq!(erasable_address("4370"), None);
        let listing = "junk\nSymbol Table\n  1,E:   REFSMMAT     E3,1733  \t\t  2,F:   MODESW       07,2000  \t\t  3,C:   TIME2        0000024  \n";
        let lum = Luminary::from_listing(listing).unwrap();
        assert_eq!(lum.address("REFSMMAT").unwrap(), 0o1733);
        assert_eq!(lum.address("TIME2").unwrap(), 0o24);
        assert!(lum.address("MODESW").is_err());
    }

    #[test]
    fn a_value_converts_exactly_then_rounds_once() {
        // 1 m/cs at B5 is 2^23 units of a dp; as m/s at B13 it is 100 × 2^15 units.
        let value = Exact { m: 1 << 23, e: 5 - 28 };
        let words = encode(&line("v", 0o300, 2, 13, "m/s"), value, "m/cs").unwrap();
        assert_eq!(words, vec![(0o300, 200), (0o301, 0)], "100 × 2^15 units");
        // −1.5 units rounds away from zero to −2; an sp takes one word.
        let words = encode(&line("x", 0o302, 1, 14, ""), Exact { m: -3, e: -1 }, "").unwrap();
        assert_eq!(words, vec![(0o302, Word::from_i16(-2).unwrap().bits())]);
        assert!(encode(&line("x", 0o302, 1, 14, "m"), Exact { m: 1, e: 0 }, "cs").is_err());
        assert!(encode(&line("x", 0o302, 1, 1, ""), Exact { m: 3, e: 0 }, "").is_err());
    }

    #[test]
    fn mixed_sign_words_add_as_the_agc_adds_them() {
        let mut memory = Memory::new();
        let lum = Luminary {
            symbols: [("TLAND".to_string(), 0o2400), ("FLAGWRD0".to_string(), 0o74)].into(),
        };
        // hi +1, lo −1: 2^14 − 1 units of B28 cs.
        memory.insert(0o2400, 1);
        memory.insert(0o2401, Word::from_i16(-1).unwrap().bits());
        let tland = QUANTITIES.iter().find(|q| q.name == "tland").unwrap();
        assert_eq!(luminary_value(&memory, &lum, tland, 0, true).unwrap().to_f64(), 16383.0);
    }
}
