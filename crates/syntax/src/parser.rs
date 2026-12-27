use std::fmt;
use std::fmt::Display;
use std::fmt::Formatter;

use crate::ast;
use crate::types::{self, Numeric};
use lalrpop_util::{ParseError, lalrpop_mod};

lalrpop_mod!(
    #[allow(clippy::all)]
    pub moonshot
);

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum SemanticError {
    InvalidNumberLiteral,
}

impl Display for SemanticError {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        use self::SemanticError::*;
        match *self {
            InvalidNumberLiteral => write!(f, "Invalid number literal"),
        }
    }
}

/// A parse failure, located by line and column (both 1-based) in the source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyntaxError {
    pub line: usize,
    pub column: usize,
    pub message: String,
}

impl Display for SyntaxError {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "{}:{}: {}", self.line, self.column, self.message)
    }
}

impl std::error::Error for SyntaxError {}

impl SyntaxError {
    fn at(src: &str, offset: usize, message: String) -> Self {
        let before = &src[..offset.min(src.len())];
        let line = before.matches('\n').count() + 1;
        let column = before.rsplit('\n').next().map_or(0, |l| l.chars().count()) + 1;
        Self { line, column, message }
    }
}

pub fn parse(src: &str) -> Result<ast::ProgramFragment, SyntaxError> {
    let parser = moonshot::ProgramFragmentParser::new();
    parser.parse(src).map_err(|error| {
        let expected = |expected: &[String]| match expected {
            [] => String::new(),
            [one] => format!(", expected {one}"),
            many => format!(", expected one of {}", many.join(" ")),
        };

        match error {
            ParseError::InvalidToken { location } => SyntaxError::at(src, location, "invalid token".to_string()),
            ParseError::UnrecognizedEof { location, expected: e } => {
                SyntaxError::at(src, location, format!("unexpected end of file{}", expected(&e)))
            }
            ParseError::UnrecognizedToken {
                token: (start, token, _),
                expected: e,
            } => SyntaxError::at(src, start, format!("unexpected `{}`{}", token.1, expected(&e))),
            ParseError::ExtraToken {
                token: (start, token, _),
            } => SyntaxError::at(src, start, format!("unexpected extra `{}`", token.1)),
            ParseError::User { error } => SyntaxError::at(src, 0, error.to_string()),
        }
    })
}

fn to_string(s: &str) -> String {
    s.to_string()
}

fn to_numeric(s: &str) -> Result<Numeric, SemanticError> {
    // The grammar only produces decimal digit strings here. Range checks against the target word
    // size happen in the compiler.
    let value: i32 = s.parse().map_err(|_| SemanticError::InvalidNumberLiteral)?;
    Ok(Numeric::Real(value.into()))
}

#[cfg(test)]
mod tests {
    use moonshot::{DirectiveParser, StringParser};

    use super::*;

    #[test]
    fn test_parse_string() {
        StringParser::new().parse("\"hello\"").unwrap();
        assert!(StringParser::new().parse("hello").is_err());
        assert!(StringParser::new().parse("\"hello").is_err());
        assert!(StringParser::new().parse("hello\"").is_err());
    }

    #[test]
    fn test_include_directive() {
        DirectiveParser::new().parse("inc \"hello\" as world").unwrap();
        assert!(DirectiveParser::new().parse("inc \"hello\" as \"world\"").is_err());
        assert!(DirectiveParser::new().parse("inc \"hello\" world").is_err());
        assert!(DirectiveParser::new().parse("inc \"hello\"").is_err());
    }

    #[test]
    fn test_program_directive() {
        let src = indoc::indoc! {"
            prog {
                .verb = 00;
                .noun = 01;
                .entry = my_entry;
            }
        "};

        DirectiveParser::new().parse(src).unwrap();
    }

    #[test]
    fn test_state_directive() {
        let src = indoc::indoc! {"
            state my_state (x: i15, y: BLAH) [
                x: i15 = x;
                y: BLAH = y;
            ] {
                32;
                thirty_two;
                let z: s = 32;
            }
        "};

        DirectiveParser::new().parse(src).unwrap();
    }
}
