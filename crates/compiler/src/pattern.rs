//! What a `match`'s patterns cover (semantics 4): the values no arm matches, which make it
//! non-exhaustive, and the arms no value reaches.
//!
//! Patterns are flat for now (`_`, `true`, `false`, `Enum::Variant`, `None`, and `Some` of a name
//! or `_`): a list of them covers a type when one is `_` or they name every value it has, where
//! every `Some` names all of an `Option`'s values but `None`. A type with too many values to
//! list, such as a number, is covered only by `_`.

use crate::{
    hir::PatternKind,
    symbol::Interner,
    types::{Ty, TyId, Types},
};

/// The values of type `ty` that none of `patterns` match, written as patterns, in the order
/// the type declares them. Empty when the patterns are exhaustive.
pub fn uncovered(types: &Types, interner: &Interner, ty: TyId, patterns: &[PatternKind]) -> Vec<String> {
    if patterns.contains(&PatternKind::Wild) {
        return Vec::new();
    }
    match types.get(ty) {
        Ty::Bool => [false, true]
            .into_iter()
            .filter(|&b| !patterns.contains(&PatternKind::Bool(b)))
            .map(|b| b.to_string())
            .collect(),
        Ty::Option(_) => {
            let some = patterns.iter().any(|p| matches!(p, PatternKind::Some(_)));
            let none = patterns.contains(&PatternKind::None);
            [(some, "Some(_)"), (none, "None")]
                .into_iter()
                .filter(|&(covered, _)| !covered)
                .map(|(_, p)| p.to_string())
                .collect()
        }
        Ty::Enum(e) => {
            let def = types.enum_def(e);
            def.variants
                .iter_enumerated()
                .filter(|&(v, _)| !patterns.contains(&PatternKind::Variant(e, v)))
                .map(|(_, &name)| format!("{}::{}", def.text, interner.get(name)))
                .collect()
        }
        // An error was reported already.
        Ty::Error => Vec::new(),
        Ty::Num(_) | Ty::Record(_) | Ty::Vec(_) | Ty::Mat(_) | Ty::Job | Ty::Task | Ty::Program | Ty::Unit | Ty::Unknown => {
            vec!["_".to_string()]
        }
    }
}

/// Whether `p` matches some value of type `ty` that none of `earlier` do.
pub fn reachable(types: &Types, interner: &Interner, ty: TyId, earlier: &[PatternKind], p: PatternKind) -> bool {
    match p {
        PatternKind::Wild => !uncovered(types, interner, ty, earlier).is_empty(),
        // Any `Some` matches what another does: they differ only in what they bind.
        PatternKind::Some(_) => !earlier.iter().any(|e| matches!(e, PatternKind::Wild | PatternKind::Some(_))),
        PatternKind::Bool(_) | PatternKind::Variant(..) | PatternKind::None => {
            !earlier.contains(&PatternKind::Wild) && !earlier.contains(&p)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use syntax::index::Idx;

    use crate::types::{EnumDef, VariantIdx};

    fn phase(types: &mut Types, interner: &mut Interner) -> (TyId, crate::types::EnumId) {
        let variants = ["Braking", "Approach", "Terminal"]
            .map(|v| interner.intern(v))
            .into_iter()
            .collect();
        let ty = types.new_enum(EnumDef {
            name: interner.intern("Phase"),
            text: "Phase".into(),
            variants,
        });
        let Ty::Enum(e) = types.get(ty) else { unreachable!() };
        (ty, e)
    }

    #[test]
    fn lists_missing_variants_in_order() {
        let (mut types, mut interner) = (Types::new(), Interner::default());
        let (ty, e) = phase(&mut types, &mut interner);
        let approach = PatternKind::Variant(e, VariantIdx::new(1));
        assert_eq!(
            uncovered(&types, &interner, ty, &[approach]),
            ["Phase::Braking", "Phase::Terminal"]
        );
        assert!(uncovered(&types, &interner, ty, &[approach, PatternKind::Wild]).is_empty());
    }

    #[test]
    fn wildcard_after_every_variant_is_unreachable() {
        let (mut types, mut interner) = (Types::new(), Interner::default());
        let (ty, e) = phase(&mut types, &mut interner);
        let all: Vec<_> = (0..3).map(|v| PatternKind::Variant(e, VariantIdx::new(v))).collect();
        assert!(!reachable(&types, &interner, ty, &all, PatternKind::Wild));
        assert!(reachable(&types, &interner, ty, &all[..2], PatternKind::Wild));
        assert!(!reachable(&types, &interner, ty, &all[..1], all[0]));
    }

    #[test]
    fn an_option_needs_some_and_none() {
        let (mut types, interner) = (Types::new(), Interner::default());
        let ty = types.intern(Ty::Option(TyId::INT));
        let bound = PatternKind::Some(Some(crate::hir::LocalId::new(0)));
        assert_eq!(uncovered(&types, &interner, ty, &[]), ["Some(_)", "None"]);
        assert_eq!(uncovered(&types, &interner, ty, &[bound]), ["None"]);
        assert!(uncovered(&types, &interner, ty, &[PatternKind::None, bound]).is_empty());
        assert!(!reachable(&types, &interner, ty, &[bound], PatternKind::Some(None)));
        assert!(reachable(&types, &interner, ty, &[bound], PatternKind::None));
        assert!(!reachable(
            &types,
            &interner,
            ty,
            &[bound, PatternKind::None],
            PatternKind::Wild
        ));
    }

    #[test]
    fn numbers_need_a_wildcard() {
        let (types, interner) = (Types::new(), Interner::default());
        assert_eq!(uncovered(&types, &interner, TyId::INT, &[]), ["_"]);
        assert_eq!(
            uncovered(&types, &interner, TyId::BOOL, &[PatternKind::Bool(true)]),
            ["false"]
        );
    }
}
