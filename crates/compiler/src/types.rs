//! Types, interned into a table so they compare by id.
//!
//! A value is a `bool` or a number: `sp<Bk>` or `dp<Bk>`, one word or two, with its scale in the
//! type (semantics 2.1) and its unit, if it has one (2.2). `int` is `sp<B14>` with no unit, not a
//! type of its own. The arithmetic on numbers is `agc::arith::fixed`'s, and so is a number's
//! representation, `agc::arith::Ty`; the unit is only the type checker's. `Ty::Unit` is the type
//! of a call to a sub that returns nothing, and `Error` the type of an expression that didn't
//! resolve. A number may also declare a narrower range than its representation holds (2.5). An
//! `enum` is one word holding its variant's index; its names are in the table's `EnumDef`. A
//! record is its fields, in order, and its `RecordDef` says where each is. An `Option<T>` is `T`
//! with a tag word after it, or `T` alone when `T` has a word to spare for `None`
//! (`OptionLayout`). A `vec<T>` is three `T`s.

use std::{collections::HashMap, fmt};

use agc::arith::{self, Fixed, Precision, Scale, fixed::decimal};
use syntax::{define_id, index::IndexVec};

use crate::symbol::Symbol;
use crate::units::{Base, Unit};

define_id!(pub struct TyId, "ty");
define_id!(pub struct EnumId, "enum");
define_id!(pub struct VariantIdx, "v");
define_id!(pub struct RecordId, "record");
define_id!(pub struct FieldIdx, "f");

impl TyId {
    /// The types every table has, at fixed ids, so passes can name them without the table.
    pub const UNIT: TyId = TyId(0);
    pub const ERROR: TyId = TyId(1);
    pub const INT: TyId = TyId(2);
    pub const BOOL: TyId = TyId(3);
    /// What `resolve` gives every expression, and a `let` without a type. `typeck` replaces each
    /// one, and the HIR verifier rejects any left.
    pub const UNKNOWN: TyId = TyId(4);
    pub const JOB: TyId = TyId(5);
    pub const TASK: TyId = TyId(6);
    pub const PROGRAM: TyId = TyId(7);

    /// Whether it's a handle, `Job`, `Task` or `Program`: something only a constant, a `let`, a
    /// parameter or an argument may hold (E0903).
    #[must_use]
    pub fn is_handle(self) -> bool {
        self == TyId::JOB || self == TyId::TASK || self == TyId::PROGRAM
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ty {
    /// No value: what a sub without a return type returns.
    Unit,
    /// The type of something that failed to resolve, whose error has been reported. Checks accept
    /// it wherever a type is expected, so one error doesn't cause others.
    Error,
    /// Not checked yet: see [`TyId::UNKNOWN`].
    Unknown,
    /// One word: +0 is false and +1 is true. Code that tests one treats −0 as false and any other
    /// word as true, but only those two are ever stored.
    Bool,
    /// `sp<Bk>` or `dp<Bk>`, with a unit or without.
    Num(Num),
    /// One of an `enum`'s variants: one word, its index.
    Enum(EnumId),
    /// A record: its fields' words, one after another.
    Record(RecordId),
    /// `Option<T>`, of the payload type `T`: see [`OptionLayout`] for how it's stored.
    Option(TyId),
    /// `vec<T>`: three numbers of type `T`, one after another.
    Vec(TyId),
    /// `mat<T>`, of its row type `vec<T>` (`T` a `dp`): three rows, one after another.
    Mat(TyId),
    /// A handle to a job, `Job`: one word, its row in the job table. Only a `const`, a `let`, a
    /// parameter or an argument holds one (proposal jobs-and-scheduler, 2.1).
    Job,
    /// A handle to a task, `Task`: one word, its row in the task table. Held where a `Job` may be.
    Task,
    /// A handle to a program, `Program`: one word, its row in the program table. Held where a
    /// `Job` may be.
    Program,
}

/// One of a `vec`'s three components: `v[0]`, `v[1]` or `v[2]`. Constant for now; a ranged
/// index (semantics 2.5) will be checked against the same three.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Component(u8);

impl Component {
    /// All three, in order.
    pub const ALL: [Component; 3] = [Component(0), Component(1), Component(2)];

    /// Component `i`, if a `vec` has one.
    #[must_use]
    pub fn new(i: i64) -> Option<Component> {
        u8::try_from(i).ok().filter(|&i| i < 3).map(Component)
    }

    #[must_use]
    pub fn index(self) -> u32 {
        u32::from(self.0)
    }
}

impl fmt::Display for Component {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// How an `Option<T>` is stored (docs/ir.md, "Options").
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OptionLayout {
    /// In `T`'s one word, with `None` a word no `T` is: one past the last variant of an enum, or
    /// 2 for a `bool`.
    Niche { none: u16 },
    /// `T`'s words, then a `bool` word, at `tag`, that is true for `Some`. Every bit pattern of a
    /// number is a value, so a number has no word to spare.
    Tagged { tag: u32 },
}

/// A number type: how it's stored, what it measures, and the values it may hold.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Num {
    pub repr: arith::Ty,
    pub unit: Unit,
    /// The range it declares (semantics 2.5), if narrower than its representation's.
    pub range: Option<Range>,
}

/// The values a ranged type holds, `in lo..hi`, inclusive: in units of its representation, so
/// exact. It's never the whole representation's range, which is no range at all.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Range {
    lo: i32,
    hi: i32,
}

impl Range {
    #[must_use]
    pub fn lo(self) -> i32 {
        self.lo
    }

    #[must_use]
    pub fn hi(self) -> i32 {
        self.hi
    }
}

impl Num {
    /// A plain number: one with no unit and no range.
    #[must_use]
    pub fn plain(repr: arith::Ty) -> Num {
        Num::new(repr, Unit::NONE)
    }

    /// A number with no range.
    #[must_use]
    pub fn new(repr: arith::Ty, unit: Unit) -> Num {
        Num { repr, unit, range: None }
    }

    /// `time`, `dp<B28, cs>`.
    #[must_use]
    pub fn time() -> Num {
        let repr = arith::Ty {
            precision: Precision::Double,
            scale: Scale::new(28),
        };
        Num::new(repr, Unit::base(Base::Cs))
    }

    /// The type without its range: what arithmetic on it gives (semantics 2.5).
    #[must_use]
    pub fn base(self) -> Num {
        Num { range: None, ..self }
    }

    /// This type's base, holding only `lo` to `hi`, values of its representation.
    ///
    /// Panics if `lo > hi` or either isn't of the representation: resolve and typeck check them.
    #[must_use]
    pub fn in_range(self, lo: Fixed, hi: Fixed) -> Num {
        assert!(lo.ty() == self.repr && hi.ty() == self.repr && lo.units() <= hi.units());
        let max = self.repr.precision.max_units();
        let range = (lo.units() != -max || hi.units() != max).then_some(Range {
            lo: lo.units(),
            hi: hi.units(),
        });
        Num { range, ..self }
    }

    /// The least and greatest values this type holds.
    #[must_use]
    pub fn bounds(self) -> (Fixed, Fixed) {
        let max = self.repr.precision.max_units();
        let (lo, hi) = self.range.map_or((-max, max), |r| (r.lo, r.hi));
        let value = |units| Fixed::from_units(self.repr, units).expect("a range is within its representation");
        (value(lo), value(hi))
    }

    /// Whether `value` is one this type holds, exactly: bits below its scale count.
    #[must_use]
    pub fn contains(self, value: Fixed) -> bool {
        let (lo, hi) = self.bounds();
        Fixed::compare(lo, value).is_le() && Fixed::compare(value, hi).is_le()
    }

    /// Whether every value of `from` converts to this type implicitly (semantics 2.4): it's
    /// stored in a representation that holds it, in the same unit, and within this range.
    #[must_use]
    pub fn holds(self, from: Num) -> bool {
        let (lo, hi) = from.bounds();
        self.unit == from.unit && self.repr.holds(from.repr) && self.contains(lo) && self.contains(hi)
    }

    /// How many words it takes: one for an `sp`, two for a `dp`.
    #[must_use]
    pub fn words(self) -> u32 {
        match self.repr.precision {
            Precision::Single => 1,
            Precision::Double => 2,
        }
    }
}

impl fmt::Display for Num {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = match self.repr.precision {
            Precision::Single => "sp",
            Precision::Double => "dp",
        };
        match (self.unit.is_none(), self.repr == arith::Ty::INT) {
            // The programmer writes `int`, so errors say it.
            (true, true) => f.write_str("int")?,
            (true, false) => write!(f, "{name}<{}>", self.repr.scale)?,
            (false, _) => write!(f, "{name}<{}, {}>", self.repr.scale, self.unit)?,
        }
        if self.range.is_some() {
            let (lo, hi) = self.bounds();
            write!(f, " in {}..{}", exact(lo), exact(hi))?;
        }
        Ok(())
    }
}

/// The largest scale a type may have, either way: B−1000 to B1000. Real quantities are within
/// B±64; the limit keeps the scales of products and quotients far from overflowing.
pub const MAX_SCALE: i16 = 1000;

impl Ty {
    /// `sp<B14>`: whole numbers from −16383 to 16383.
    pub const INT: Ty = Ty::Num(Num {
        repr: arith::Ty::INT,
        unit: Unit::NONE,
        range: None,
    });

    /// How a number of this type is stored, if it is one: all that code generation needs.
    #[must_use]
    pub fn num(self) -> Option<arith::Ty> {
        self.number().map(|n| n.repr)
    }

    /// The number type, with its unit, if this is one.
    #[must_use]
    pub fn number(self) -> Option<Num> {
        match self {
            Ty::Num(n) => Some(n),
            _ => None,
        }
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Ty::Unit => f.write_str("()"),
            Ty::Unknown => f.write_str("{unknown}"),
            Ty::Error => f.write_str("{error}"),
            Ty::Bool => f.write_str("bool"),
            Ty::Num(n) => write!(f, "{n}"),
            // Only the table knows its name: `Types::display` prints that.
            Ty::Enum(e) => write!(f, "{e}"),
            Ty::Record(r) => write!(f, "{r}"),
            Ty::Option(t) => write!(f, "Option<{t}>"),
            Ty::Vec(t) => write!(f, "vec<{t}>"),
            Ty::Mat(row) => write!(f, "mat of {row}"),
            Ty::Job => f.write_str("Job"),
            Ty::Task => f.write_str("Task"),
            Ty::Program => f.write_str("Program"),
        }
    }
}

/// `value` as an exact decimal, as the programmer would write it: `-0.5`, `7`.
#[must_use]
pub fn exact(value: Fixed) -> String {
    let (units, exponent) = value.exact();
    let mut digits = decimal(units, exponent);
    if digits.ends_with(".0") {
        digits.truncate(digits.len() - 2);
    }
    digits
}

/// The scale `k` of a type the programmer writes as `Bk`, if it is within [`MAX_SCALE`].
#[must_use]
pub fn scale_in_range(k: i64) -> Option<Scale> {
    let k = i16::try_from(k).ok()?;
    (k.abs() <= MAX_SCALE).then_some(Scale::new(k))
}

/// An `enum` item: its name and its variants, in order. A variant is stored as its index.
#[derive(Debug)]
pub struct EnumDef {
    pub name: Symbol,
    /// How diagnostics and dumps write the type: its name, with its module's if it has one.
    pub text: Box<str>,
    pub variants: IndexVec<VariantIdx, Symbol>,
}

/// A record type: its name and its fields, in order. Field `i` is at word `fields[i].offset`.
#[derive(Debug)]
pub struct RecordDef {
    pub name: Symbol,
    /// How diagnostics and dumps write the type.
    pub text: Box<str>,
    pub fields: IndexVec<FieldIdx, Field>,
    pub words: u32,
}

#[derive(Debug, Clone, Copy)]
pub struct Field {
    pub name: Symbol,
    pub ty: TyId,
    /// Its first word's offset from the record's.
    pub offset: u32,
}

impl RecordDef {
    /// The field called `name`, if there is one.
    #[must_use]
    pub fn field(&self, name: Symbol) -> Option<FieldIdx> {
        self.fields.iter_enumerated().find(|(_, f)| f.name == name).map(|(i, _)| i)
    }
}

#[derive(Debug)]
pub struct Types {
    tys: IndexVec<TyId, Ty>,
    ids: HashMap<Ty, TyId>,
    enums: IndexVec<EnumId, EnumDef>,
    records: IndexVec<RecordId, RecordDef>,
}

impl Default for Types {
    fn default() -> Self {
        Self::new()
    }
}

impl Types {
    #[must_use]
    pub fn new() -> Self {
        let mut types = Types {
            tys: IndexVec::new(),
            ids: HashMap::new(),
            enums: IndexVec::new(),
            records: IndexVec::new(),
        };
        let fixed = [
            (TyId::UNIT, Ty::Unit),
            (TyId::ERROR, Ty::Error),
            (TyId::INT, Ty::INT),
            (TyId::BOOL, Ty::Bool),
            (TyId::UNKNOWN, Ty::Unknown),
            (TyId::JOB, Ty::Job),
            (TyId::TASK, Ty::Task),
            (TyId::PROGRAM, Ty::Program),
        ];
        for (id, ty) in fixed {
            let interned = types.intern(ty);
            debug_assert_eq!(interned, id);
        }
        types
    }

    #[must_use]
    pub fn intern(&mut self, ty: Ty) -> TyId {
        *self.ids.entry(ty).or_insert_with(|| self.tys.push(ty))
    }

    /// The plain number type stored as `ty`.
    #[must_use]
    pub fn num(&mut self, ty: arith::Ty) -> TyId {
        self.intern(Ty::Num(Num::plain(ty)))
    }

    /// What a `vec` or a `mat` is three of, one after another: a `vec`'s components, a `mat`'s
    /// rows.
    #[must_use]
    pub fn components(&self, ty: TyId) -> Option<TyId> {
        match self.get(ty) {
            Ty::Vec(c) | Ty::Mat(c) => Some(c),
            _ => None,
        }
    }

    /// The number type of `ty`, or of its components if it's a `vec`.
    pub fn lane_num(&self, ty: TyId) -> Option<arith::Ty> {
        match self.get(ty) {
            Ty::Vec(c) => self.get(c).num(),
            t => t.num(),
        }
    }

    #[must_use]
    pub fn number(&mut self, num: Num) -> TyId {
        self.intern(Ty::Num(num))
    }

    /// `time` (semantics 2.1): the mission clock's count of centiseconds, `dp<B28, cs>`.
    #[must_use]
    pub fn time(&mut self) -> TyId {
        self.number(Num::time())
    }

    /// Whether `ty` is `time`, with no range.
    #[must_use]
    pub fn is_time(&self, ty: TyId) -> bool {
        self.get(ty) == Ty::Num(Num::time())
    }

    #[must_use]
    pub fn get(&self, id: TyId) -> Ty {
        self.tys[id]
    }

    /// A new `enum` type. Each `enum` item is a type of its own, even with the same variants.
    #[must_use]
    pub fn new_enum(&mut self, def: EnumDef) -> TyId {
        let id = self.enums.push(def);
        self.intern(Ty::Enum(id))
    }

    #[must_use]
    pub fn enum_def(&self, id: EnumId) -> &EnumDef {
        &self.enums[id]
    }

    /// A new record type, with its fields laid out in order. Each `type` item that defines a
    /// record is a type of its own, even with the same fields.
    #[must_use]
    pub fn new_record(&mut self, name: Symbol, text: Box<str>, fields: impl IntoIterator<Item = (Symbol, TyId)>) -> TyId {
        let mut words = 0;
        let fields = fields
            .into_iter()
            .map(|(name, ty)| {
                let offset = words;
                words += self.words(ty);
                Field { name, ty, offset }
            })
            .collect();
        let id = self.records.push(RecordDef {
            name,
            text,
            fields,
            words,
        });
        self.intern(Ty::Record(id))
    }

    #[must_use]
    pub fn record_def(&self, id: RecordId) -> &RecordDef {
        &self.records[id]
    }

    /// How many words a value of type `id` takes.
    #[must_use]
    pub fn words(&self, id: TyId) -> u32 {
        match self.get(id) {
            Ty::Unit | Ty::Error | Ty::Unknown => 0,
            Ty::Bool | Ty::Enum(_) | Ty::Job | Ty::Task | Ty::Program => 1,
            Ty::Num(n) => n.words(),
            Ty::Record(r) => self.records[r].words,
            Ty::Vec(t) | Ty::Mat(t) => 3 * self.words(t),
            Ty::Option(t) => match self.option_layout(t) {
                OptionLayout::Niche { .. } => 1,
                OptionLayout::Tagged { tag } => tag + 1,
            },
        }
    }

    /// How an `Option` of `payload` is stored.
    #[must_use]
    pub fn option_layout(&self, payload: TyId) -> OptionLayout {
        let none = match self.get(payload) {
            Ty::Bool => 2,
            Ty::Enum(e) => self.enums[e].variants.len(),
            _ => {
                return OptionLayout::Tagged {
                    tag: self.words(payload),
                };
            }
        };
        OptionLayout::Niche {
            none: u16::try_from(none).expect("an enum has fewer than 2^15 variants"),
        }
    }

    /// Whether a value of type `ty` starts `word` words into one of type `whole`: `whole` itself,
    /// at 0, or a field of it, or a field of one of its fields, an `Option`'s payload or tag, or a `vec`'s component.
    #[must_use]
    pub fn has_part(&self, whole: TyId, word: u32, ty: TyId) -> bool {
        if word == 0 && whole == ty {
            return true;
        }
        let r = match self.get(whole) {
            Ty::Record(r) => r,
            Ty::Option(payload) => {
                return match self.option_layout(payload) {
                    OptionLayout::Tagged { tag } if word == tag => ty == TyId::BOOL,
                    _ => word < self.words(payload) && self.has_part(payload, word, ty),
                };
            }
            Ty::Vec(c) | Ty::Mat(c) => {
                let n = self.words(c);
                return word < 3 * n && self.has_part(c, word % n, ty);
            }
            // Any value fits anywhere in it: what's there is up to the `goto` that wrote it.
            _ => return false,
        };
        self.records[r]
            .fields
            .iter()
            .any(|f| (f.offset..f.offset + self.words(f.ty)).contains(&word) && self.has_part(f.ty, word - f.offset, ty))
    }

    /// The type as the programmer writes it, for diagnostics and dumps.
    #[must_use]
    pub fn display(&self, id: TyId) -> impl fmt::Display + use<> {
        match self.get(id) {
            Ty::Enum(e) => self.enums[e].text.to_string(),
            Ty::Record(r) => self.records[r].text.to_string(),
            Ty::Option(t) => format!("Option<{}>", self.display(t)),
            Ty::Vec(t) => format!("vec<{}>", self.display(t)),
            Ty::Mat(row) => match self.get(row) {
                Ty::Vec(t) => format!("mat<{}>", self.display(t)),
                _ => unreachable!("a `mat`'s rows are `vec`s"),
            },
            ty => ty.to_string(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::units::Base;

    #[test]
    fn interning_gives_one_id_per_type() {
        let mut types = Types::new();
        assert_eq!(types.intern(Ty::INT), TyId::INT);
        assert_eq!(types.num(arith::Ty::sp(Scale::INT)), TyId::INT);
        assert_eq!(types.intern(Ty::Bool), TyId::BOOL);
        assert_eq!(types.intern(Ty::Unit), TyId::UNIT);
        assert_eq!(types.get(TyId::ERROR), Ty::Error);
        assert_eq!(types.display(TyId::INT).to_string(), "int");
        assert_eq!(types.display(TyId::BOOL).to_string(), "bool");
    }

    #[test]
    fn numbers_print_as_written() {
        let mut types = Types::new();
        let sp = types.num(arith::Ty::sp(Scale::new(-3)));
        let dp = types.num(arith::Ty::dp(Scale::new(28)));
        assert_eq!(types.display(sp).to_string(), "sp<B-3>");
        assert_eq!(types.display(dp).to_string(), "dp<B28>");
        assert_eq!(types.words(dp), 2);
        assert_eq!(types.words(TyId::INT), 1);
    }

    #[test]
    fn an_option_uses_a_spare_word_when_its_payload_has_one() {
        let (mut types, mut interner) = (Types::new(), crate::symbol::Interner::default());
        let phase = types.new_enum(EnumDef {
            name: interner.intern("Phase"),
            text: "Phase".into(),
            variants: ["A", "B", "C"].map(|v| interner.intern(v)).into_iter().collect(),
        });
        let dp = types.num(arith::Ty::dp(Scale::new(28)));
        let flag = types.intern(Ty::Option(TyId::BOOL));
        let stage = types.intern(Ty::Option(phase));
        let time = types.intern(Ty::Option(dp));
        assert_eq!(types.option_layout(TyId::BOOL), OptionLayout::Niche { none: 2 });
        assert_eq!(types.option_layout(phase), OptionLayout::Niche { none: 3 });
        assert_eq!(types.option_layout(dp), OptionLayout::Tagged { tag: 2 });
        assert_eq!((types.words(flag), types.words(stage), types.words(time)), (1, 1, 3));
        // An option of an option has no spare word: the inner one's `None` took it.
        let nested = types.intern(Ty::Option(stage));
        assert_eq!(types.words(nested), 2);
        assert!(types.has_part(time, 0, dp) && types.has_part(time, 2, TyId::BOOL));
        assert!(types.has_part(stage, 0, phase) && !types.has_part(stage, 1, TyId::BOOL));
        assert!(types.has_part(nested, 0, phase) && types.has_part(nested, 1, TyId::BOOL));
        assert_eq!(types.display(time).to_string(), "Option<dp<B28>>");
    }

    #[test]
    fn a_vec_is_three_components() {
        let mut types = Types::new();
        let dp = types.num(arith::Ty::dp(Scale::new(13)));
        let v = types.intern(Ty::Vec(dp));
        assert_eq!(types.words(v), 6);
        assert!(types.has_part(v, 4, dp) && !types.has_part(v, 3, dp) && !types.has_part(v, 6, dp));
        assert_eq!(types.display(v).to_string(), "vec<dp<B13>>");
        assert_eq!(Component::new(2).map(Component::index), Some(2));
        assert_eq!((Component::new(3), Component::new(-1)), (None, None));
    }

    #[test]
    fn units_are_part_of_the_type() {
        let mut types = Types::new();
        let speed = Unit::base(Base::M) / Unit::base(Base::S);
        let rate = types.number(Num::new(arith::Ty::sp(Scale::new(9)), speed.unwrap()));
        let seconds = types.number(Num::new(arith::Ty::INT, Unit::base(Base::S)));
        assert_eq!(types.display(rate).to_string(), "sp<B9, m/s>");
        assert_eq!(types.display(seconds).to_string(), "sp<B14, s>");
        assert_ne!(rate, types.num(arith::Ty::sp(Scale::new(9))));
        assert_ne!(seconds, TyId::INT);
    }

    #[test]
    fn ranges_narrow_a_type_and_print_exactly() {
        let int = Num::plain(arith::Ty::INT);
        let units = |ty, n| Fixed::from_units(ty, n).unwrap();
        let slot = int.in_range(units(arith::Ty::INT, 0), units(arith::Ty::INT, 7));
        assert_eq!(Ty::Num(slot).to_string(), "int in 0..7");
        assert!(int.holds(slot));
        assert!(!slot.holds(int));
        assert_eq!(slot.base(), int);
        // The whole representation is no range at all.
        let (lo, hi) = int.bounds();
        assert_eq!(int.in_range(lo, hi), int);
        // Ranges compare exactly across scales: 0.5 at B0 is 8192 units, 1 at B1.
        let half = Num::plain(arith::Ty::sp(Scale::new(0)));
        let to_half = half.in_range(units(half.repr, -8192), units(half.repr, 8192));
        assert_eq!(Ty::Num(to_half).to_string(), "sp<B0> in -0.5..0.5");
        let wide = Num::plain(arith::Ty::sp(Scale::new(1)));
        let one_half = wide.in_range(units(wide.repr, -4096), units(wide.repr, 4096));
        assert!(one_half.holds(to_half));
        assert!(!to_half.holds(one_half));
    }
}
