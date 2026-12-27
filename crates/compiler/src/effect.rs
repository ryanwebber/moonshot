//! Effects (semantics 6.4): what a call does to the world outside the program's erasable memory,
//! judged by the one question that matters on the AGC: what happens if a restart makes it happen
//! twice?

use std::fmt;

/// An effect class. They're ordered from weakest to strongest, and what a body does has the
/// strongest effect of anything it does: [`Effect::join`].
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Effect {
    /// Doing it again is harmless: a read, or a write of an absolute value. Allowed anywhere,
    /// including initialisers.
    #[default]
    Repeatable,
    /// Doing it again does more, because it's incremental or irreversible. It must be followed at
    /// once by a checkpoint, so that a restart can repeat it only from a few instructions.
    Once,
}

impl Effect {
    /// The effect of doing both.
    #[must_use]
    pub fn join(self, other: Effect) -> Effect {
        self.max(other)
    }

    /// How it's written in a declaration: `effect: repeatable`.
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            Effect::Repeatable => "repeatable",
            Effect::Once => "once",
        }
    }

    #[must_use]
    pub fn from_keyword(word: &str) -> Option<Effect> {
        [Effect::Repeatable, Effect::Once].into_iter().find(|e| e.keyword() == word)
    }
}

impl fmt::Display for Effect {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.keyword())
    }
}

#[cfg(test)]
mod tests {
    use super::Effect;

    #[test]
    fn join_is_the_stronger() {
        use Effect::{Once, Repeatable};
        assert_eq!(Repeatable.join(Repeatable), Repeatable);
        assert_eq!(Repeatable.join(Once), Once);
        assert_eq!(Once.join(Repeatable), Once);
        assert_eq!(Effect::default(), Repeatable);
        assert_eq!(Effect::from_keyword("once"), Some(Once));
        assert_eq!(Effect::from_keyword("pure"), None);
    }
}
