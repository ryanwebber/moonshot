//! The hand-written lexer that feeds the LALRPOP grammar.
//!
//! It's ours rather than LALRPOP's so that a number and the unit glued to it (`15_000.0m/s`,
//! `2s`) can be one token, so that a bad character gets an error of its own and lexing carries
//! on, and so that the `<` after `as T` can open type arguments (below).

use std::fmt;

use crate::{
    ast::Decimal,
    diagnostic::{Code, Diagnostic, Diagnostics},
    index::to_u32,
    source::{FileId, Span},
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tok<'input> {
    // Keywords
    And,
    As,
    Bound,
    Commit,
    Const,
    Done,
    Downlist,
    Else,
    Enum,
    Exit,
    Exits,
    False,
    For,
    Goto,
    If,
    In,
    Job,
    Let,
    Match,
    Not,
    Or,
    Pad,
    Requires,
    Program,
    Return,
    State,
    Sub,
    Task,
    Then,
    True,
    Type,
    Var,
    While,
    /// `_`, the wildcard pattern. A name that only starts with `_` is a name.
    Underscore,
    AtAsm,
    /// `@budget`: an annotation on the item after it. It holds the name, without the `@`.
    Annotation(&'input str),

    // Punctuation
    Plus,
    Minus,
    Star,
    Slash,
    Lt,
    Le,
    Gt,
    Ge,
    EqEq,
    Ne,
    /// A `<` that opens the type arguments of the type after `as`: `x as sp<B3>`. In an
    /// expression, `as int < y` would otherwise need more than one token of lookahead to tell
    /// from `as sp<B3>`. As in Rust, a `<` there always opens type arguments.
    TypeLt,
    DotDot,
    /// `.`, before a field.
    Dot,
    Semi,
    Comma,
    Colon,
    ColonColon,
    Arrow,
    FatArrow,
    Eq,
    LParen,
    RParen,
    LBrace,
    /// A `{` that opens a record's fields: `NavState { at: t }`. After a name, a `{` would need
    /// two more tokens of lookahead to tell from a block's, as in `if ready {`: the lexer marks
    /// it when a name and a `:` follow, which no block starts with.
    RecordLBrace,
    RBrace,
    LBracket,
    RBracket,
    /// `~`, before a number literal whose rounding is accepted: `~0.1m/s`.
    Tilde,

    /// A name. May start with `$`, which marks the built-in modules (`$tests`).
    Ident(&'input str),
    /// A number and the unit glued to it: `1234`, `15_000.0m/s`, `2s`.
    Number(NumberTok<'input>),
}

/// A number token: its value as an exact decimal, and its unit as written, if it has one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NumberTok<'input> {
    pub text: &'input str,
    pub value: Decimal,
    /// The unit's offset in `text`, and the unit.
    pub unit: Option<(u32, &'input str)>,
}

impl fmt::Display for Tok<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let text = match self {
            Tok::And => "and",
            Tok::As => "as",
            Tok::Bound => "bound",
            Tok::Commit => "commit",
            Tok::Const => "const",
            Tok::Done => "done",
            Tok::Downlist => "downlist",
            Tok::Else => "else",
            Tok::Exit => "exit",
            Tok::Exits => "exits",
            Tok::Enum => "enum",
            Tok::False => "false",
            Tok::For => "for",
            Tok::Goto => "goto",
            Tok::If => "if",
            Tok::In => "in",
            Tok::Job => "job",
            Tok::Let => "let",
            Tok::Match => "match",
            Tok::Not => "not",
            Tok::Or => "or",
            Tok::Pad => "pad",
            Tok::Requires => "requires",
            Tok::Program => "program",
            Tok::Return => "return",
            Tok::State => "state",
            Tok::Sub => "sub",
            Tok::Task => "task",
            Tok::Then => "then",
            Tok::True => "true",
            Tok::Type => "type",
            Tok::Var => "var",
            Tok::While => "while",
            Tok::Underscore => "_",
            Tok::AtAsm => "@asm",
            Tok::Annotation(name) => return write!(f, "@{name}"),
            Tok::Plus => "+",
            Tok::Minus => "-",
            Tok::Star => "*",
            Tok::Slash => "/",
            Tok::Lt | Tok::TypeLt => "<",
            Tok::Le => "<=",
            Tok::Gt => ">",
            Tok::Ge => ">=",
            Tok::EqEq => "==",
            Tok::Ne => "!=",
            Tok::DotDot => "..",
            Tok::Dot => ".",
            Tok::Semi => ";",
            Tok::Comma => ",",
            Tok::Colon => ":",
            Tok::ColonColon => "::",
            Tok::Arrow => "->",
            Tok::FatArrow => "=>",
            Tok::Eq => "=",
            Tok::LParen => "(",
            Tok::RParen => ")",
            Tok::LBrace | Tok::RecordLBrace => "{",
            Tok::RBrace => "}",
            Tok::LBracket => "[",
            Tok::RBracket => "]",
            Tok::Tilde => "~",
            Tok::Ident(text) => text,
            Tok::Number(n) => n.text,
        };
        f.write_str(text)
    }
}

/// The most digits a number literal may have, counting leading zeros.
const MAX_DIGITS: u32 = 38;

/// The keywords, as written.
const KEYWORDS: &[(&str, Tok<'static>)] = &[
    ("and", Tok::And),
    ("as", Tok::As),
    ("bound", Tok::Bound),
    ("commit", Tok::Commit),
    ("const", Tok::Const),
    ("done", Tok::Done),
    ("downlist", Tok::Downlist),
    ("else", Tok::Else),
    ("enum", Tok::Enum),
    ("exit", Tok::Exit),
    ("exits", Tok::Exits),
    ("false", Tok::False),
    ("for", Tok::For),
    ("goto", Tok::Goto),
    ("if", Tok::If),
    ("in", Tok::In),
    ("job", Tok::Job),
    ("let", Tok::Let),
    ("match", Tok::Match),
    ("not", Tok::Not),
    ("or", Tok::Or),
    ("pad", Tok::Pad),
    ("requires", Tok::Requires),
    ("program", Tok::Program),
    ("return", Tok::Return),
    ("state", Tok::State),
    ("sub", Tok::Sub),
    ("task", Tok::Task),
    ("then", Tok::Then),
    ("true", Tok::True),
    ("type", Tok::Type),
    ("var", Tok::Var),
    ("while", Tok::While),
    ("_", Tok::Underscore),
];

/// One token and the byte offsets it spans, as LALRPOP wants them.
pub type Spanned<'input> = (u32, Tok<'input>, u32);

/// Splits `text` into tokens. Characters that can't start a token are reported and skipped.
#[must_use]
pub fn lex(file: FileId, text: &str) -> (Vec<Spanned<'_>>, Diagnostics) {
    let mut lexer = Lexer {
        file,
        text,
        pos: 0,
        tokens: Vec::new(),
        diagnostics: Diagnostics::new(),
    };
    lexer.run();
    mark_record_braces(&mut lexer.tokens);
    (lexer.tokens, lexer.diagnostics)
}

/// Marks each `{` that opens a record literal's fields as a [`Tok::RecordLBrace`]: one after a
/// name and before a name and a `:`.
fn mark_record_braces(tokens: &mut [Spanned<'_>]) {
    for i in 1..tokens.len().saturating_sub(2) {
        if matches!(
            (&tokens[i - 1].1, &tokens[i].1, &tokens[i + 1].1, &tokens[i + 2].1),
            (Tok::Ident(_), Tok::LBrace, Tok::Ident(_), Tok::Colon)
        ) {
            tokens[i].1 = Tok::RecordLBrace;
        }
    }
}

struct Lexer<'input> {
    file: FileId,
    text: &'input str,
    pos: usize,
    tokens: Vec<Spanned<'input>>,
    diagnostics: Diagnostics,
}

fn is_ident_start(c: char) -> bool {
    c.is_alphabetic() || c == '_' || c == '$'
}

fn is_ident_continue(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

impl<'input> Lexer<'input> {
    fn peek(&self) -> Option<char> {
        self.text[self.pos..].chars().next()
    }

    fn peek2(&self) -> Option<char> {
        self.text[self.pos..].chars().nth(1)
    }

    fn eat_while(&mut self, f: impl Fn(char) -> bool) {
        while let Some(c) = self.peek().filter(|&c| f(c)) {
            self.pos += c.len_utf8();
        }
    }

    fn push(&mut self, start: usize, tok: Tok<'input>) {
        self.tokens.push((to_u32(start), tok, to_u32(self.pos)));
    }

    fn span(&self, start: usize) -> Span {
        Span::new(self.file, to_u32(start), to_u32(self.pos))
    }

    /// Whether the last two tokens are `as` and a name, so a `<` now opens type arguments.
    fn after_cast_type(&self) -> bool {
        matches!(self.tokens.as_slice(), [.., (_, Tok::As, _), (_, Tok::Ident(_), _)])
    }

    fn run(&mut self) {
        while let Some(c) = self.peek() {
            let start = self.pos;
            if c.is_whitespace() {
                self.eat_while(char::is_whitespace);
            } else if c == '/' && self.peek2() == Some('/') {
                self.eat_while(|c| c != '\n');
            } else if c == '0' && self.peek2() == Some('o') {
                self.octal(start);
            } else if c.is_ascii_digit() {
                self.number(start);
            } else if is_ident_start(c) {
                self.pos += c.len_utf8();
                self.eat_while(is_ident_continue);
                let text = &self.text[start..self.pos];
                let tok = KEYWORDS
                    .iter()
                    .find(|(keyword, _)| *keyword == text)
                    .map_or(Tok::Ident(text), |&(_, tok)| tok);
                self.push(start, tok);
            } else if c == '@' {
                self.pos += 1;
                self.eat_while(is_ident_continue);
                match &self.text[start + 1..self.pos] {
                    "asm" => self.push(start, Tok::AtAsm),
                    "" => {
                        self.diagnostics.emit(
                            Diagnostic::error(
                                Code::InvalidCharacter,
                                "unexpected character `@`",
                                self.span(start),
                                "not a token",
                            )
                            .with_help("an annotation is a name after the `@`: `@budget(10ms)`"),
                        );
                    }
                    name => self.push(start, Tok::Annotation(name)),
                }
            } else {
                self.punctuation(start, c);
            }
        }
    }

    /// Digits, `_` separators, an optional fraction, then a unit glued on: letters, digits, `_`,
    /// `/` and `^`, starting with a letter. `0..2` is a range: a `.` is a fraction's only if a
    /// digit follows it.
    fn number(&mut self, start: usize) {
        let mut value = Some(Decimal {
            digits: 0,
            frac_digits: 0,
        });
        // Every digit written counts, leading zeros too: 10^38 is the largest power of ten a
        // `u128` holds, and later code divides by 10^frac_digits.
        let mut count = 0;
        let mut digit = |value: &mut Option<Decimal>, c: char, frac: bool| {
            if let (Some(d), Some(n)) = (value.as_mut(), c.to_digit(10)) {
                count += 1;
                *value = (count <= MAX_DIGITS).then(|| Decimal {
                    digits: d.digits * 10 + u128::from(n),
                    frac_digits: d.frac_digits + u32::from(frac),
                });
            }
        };
        while let Some(c) = self.peek().filter(|c| c.is_ascii_digit() || *c == '_') {
            digit(&mut value, c, false);
            self.pos += 1;
        }
        if self.peek() == Some('.') && self.peek2().is_some_and(|c| c.is_ascii_digit()) {
            self.pos += 1;
            while let Some(c) = self.peek().filter(|c| c.is_ascii_digit() || *c == '_') {
                digit(&mut value, c, true);
                self.pos += 1;
            }
        }
        let number_end = self.pos;
        let unit = if self.peek().is_some_and(char::is_alphabetic) {
            self.eat_while(|c| c.is_alphanumeric() || matches!(c, '_' | '/' | '^'));
            Some((to_u32(number_end - start), &self.text[number_end..self.pos]))
        } else {
            None
        };
        let text = &self.text[start..self.pos];
        let value = value.unwrap_or_else(|| {
            self.diagnostics.emit(
                Diagnostic::error(
                    Code::NumberTooLong,
                    format!("`{}` has too many digits", &self.text[start..number_end]),
                    Span::new(self.file, to_u32(start), to_u32(number_end)),
                    "too many digits",
                )
                .with_note(format!("a number has at most {MAX_DIGITS} digits")),
            );
            Decimal {
                digits: 0,
                frac_digits: 0,
            }
        });
        self.push(start, Tok::Number(NumberTok { text, value, unit }));
    }

    /// `0o` and octal digits, with `_` separators: a whole number, as alarm codes are written.
    /// A digit 8 or 9, a fraction or a unit is an error, and so is `0o` with no digits.
    fn octal(&mut self, start: usize) {
        self.pos += 2;
        let digits_start = self.pos;
        self.eat_while(|c| c.is_ascii_alphanumeric() || c == '_');
        let text = &self.text[start..self.pos];
        let digits = &self.text[digits_start..self.pos];
        let value = digits
            .chars()
            .filter(|&c| c != '_')
            .try_fold(0u128, |v, c| {
                let d = c.to_digit(8)?;
                v.checked_mul(8)?.checked_add(u128::from(d))
            })
            .filter(|_| digits.chars().any(|c| c.is_digit(8)));
        let value = value.unwrap_or_else(|| {
            self.diagnostics.emit(
                Diagnostic::error(
                    Code::BadOctal,
                    format!("`{text}` isn't an octal number"),
                    self.span(start),
                    "not octal",
                )
                .with_note("an octal number is `0o` and the digits 0 to 7"),
            );
            0
        });
        let value = Decimal {
            digits: value,
            frac_digits: 0,
        };
        self.push(start, Tok::Number(NumberTok { text, value, unit: None }));
    }

    fn punctuation(&mut self, start: usize, c: char) {
        let two = |second| self.peek2() == Some(second);
        let (tok, len) = match c {
            ':' if two(':') => (Some(Tok::ColonColon), 2),
            '-' if two('>') => (Some(Tok::Arrow), 2),
            '<' if two('=') => (Some(Tok::Le), 2),
            '>' if two('=') => (Some(Tok::Ge), 2),
            '=' if two('=') => (Some(Tok::EqEq), 2),
            '=' if two('>') => (Some(Tok::FatArrow), 2),
            '!' if two('=') => (Some(Tok::Ne), 2),
            '.' if two('.') => (Some(Tok::DotDot), 2),
            '.' => (Some(Tok::Dot), 1),
            '<' if self.after_cast_type() => (Some(Tok::TypeLt), 1),
            '<' => (Some(Tok::Lt), 1),
            '>' => (Some(Tok::Gt), 1),
            '+' => (Some(Tok::Plus), 1),
            '~' => (Some(Tok::Tilde), 1),
            '-' => (Some(Tok::Minus), 1),
            '*' => (Some(Tok::Star), 1),
            '/' => (Some(Tok::Slash), 1),
            ';' => (Some(Tok::Semi), 1),
            ',' => (Some(Tok::Comma), 1),
            ':' => (Some(Tok::Colon), 1),
            '=' => (Some(Tok::Eq), 1),
            '(' => (Some(Tok::LParen), 1),
            ')' => (Some(Tok::RParen), 1),
            '{' => (Some(Tok::LBrace), 1),
            '}' => (Some(Tok::RBrace), 1),
            '[' => (Some(Tok::LBracket), 1),
            ']' => (Some(Tok::RBracket), 1),
            _ => (None, c.len_utf8()),
        };
        self.pos += len;
        match tok {
            Some(tok) => self.push(start, tok),
            None => {
                self.diagnostics.emit(Diagnostic::error(
                    Code::InvalidCharacter,
                    format!("unexpected character `{c}`"),
                    self.span(start),
                    "not part of any token",
                ));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::index::Idx;

    fn tokens(text: &str) -> Vec<Tok<'_>> {
        let (tokens, diagnostics) = lex(FileId::new(0), text);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        tokens.into_iter().map(|(_, tok, _)| tok).collect()
    }

    fn number(text: &str) -> NumberTok<'_> {
        match tokens(text).as_slice() {
            [Tok::Number(n)] => *n,
            other => panic!("not one number: {other:?}"),
        }
    }

    #[test]
    fn keywords_names_and_punctuation() {
        let toks = tokens("sub f(a: int) -> int { return $tests::g(x: a + 1); }");
        let text: Vec<String> = toks.iter().map(ToString::to_string).collect();
        assert_eq!(
            text,
            [
                "sub", "f", "(", "a", ":", "int", ")", "->", "int", "{", "return", "$tests", "::", "g", "(", "x", ":", "a", "+",
                "1", ")", ";", "}"
            ]
        );
        assert_eq!(toks[0], Tok::Sub);
        assert_eq!(toks[1], Tok::Ident("f"));
        assert_eq!(toks[10], Tok::Return);
    }

    #[test]
    fn every_keyword_is_one() {
        for &(text, tok) in KEYWORDS {
            assert_eq!(tokens(text), [tok]);
            assert_eq!(tok.to_string(), text);
        }
        assert_eq!(tokens("done_ ifx"), [Tok::Ident("done_"), Tok::Ident("ifx")]);
    }

    #[test]
    fn operators_take_the_longest_match() {
        assert_eq!(
            tokens("a<=b>=c==d!=e<f>g-h*i/j..k->=>_"),
            [
                Tok::Ident("a"),
                Tok::Le,
                Tok::Ident("b"),
                Tok::Ge,
                Tok::Ident("c"),
                Tok::EqEq,
                Tok::Ident("d"),
                Tok::Ne,
                Tok::Ident("e"),
                Tok::Lt,
                Tok::Ident("f"),
                Tok::Gt,
                Tok::Ident("g"),
                Tok::Minus,
                Tok::Ident("h"),
                Tok::Star,
                Tok::Ident("i"),
                Tok::Slash,
                Tok::Ident("j"),
                Tok::DotDot,
                Tok::Ident("k"),
                Tok::Arrow,
                Tok::FatArrow,
                Tok::Underscore,
            ]
        );
    }

    #[test]
    fn a_less_than_after_as_and_a_type_opens_its_arguments() {
        assert_eq!(
            tokens("x as sp<B3> < y"),
            [
                Tok::Ident("x"),
                Tok::As,
                Tok::Ident("sp"),
                Tok::TypeLt,
                Tok::Ident("B3"),
                Tok::Gt,
                Tok::Lt,
                Tok::Ident("y"),
            ]
        );
        assert_eq!(tokens("a: sp<B3>")[3], Tok::Lt);
    }

    #[test]
    fn a_brace_before_a_field_opens_a_record() {
        let toks = tokens("if ready { x = S { a: 1 }.a; }");
        assert_eq!(toks[2], Tok::LBrace);
        assert_eq!(toks[6], Tok::RecordLBrace);
        assert_eq!(toks[11], Tok::Dot);
        assert_eq!(tokens("type S = { a: int };")[3], Tok::LBrace);
        assert_eq!(tokens("x.y..z")[1..4], [Tok::Dot, Tok::Ident("y"), Tok::DotDot]);
    }

    #[test]
    fn numbers_are_exact_decimals_with_their_unit() {
        let n = number("15_000.25m/s");
        assert_eq!(
            n.value,
            Decimal {
                digits: 1_500_025,
                frac_digits: 2
            }
        );
        assert_eq!(n.unit, Some((9, "m/s")));
        assert_eq!(n.text, "15_000.25m/s");
        assert_eq!(number("2s").unit, Some((1, "s")));
        assert_eq!(
            number("0.6667Hz").value,
            Decimal {
                digits: 6667,
                frac_digits: 4
            }
        );
        assert_eq!(
            number("16383").value,
            Decimal {
                digits: 16383,
                frac_digits: 0
            }
        );
        assert_eq!(number("16383").unit, None);
    }

    #[test]
    fn octal_numbers() {
        assert_eq!(number("0o3001").value.digits, 0o3001);
        assert_eq!(number("0o1_202").value.digits, 0o1202);
        assert_eq!(number("0o3001").text, "0o3001");
        for bad in ["0o", "0o18", "0o12m"] {
            let (_, diagnostics) = lex(FileId::new(0), bad);
            assert_eq!(diagnostics.len(), 1, "{bad}");
        }
    }

    #[test]
    fn a_range_is_not_a_fraction() {
        assert_eq!(
            tokens("0..2"),
            [
                Tok::Number(NumberTok {
                    text: "0",
                    value: Decimal {
                        digits: 0,
                        frac_digits: 0
                    },
                    unit: None
                }),
                Tok::DotDot,
                Tok::Number(NumberTok {
                    text: "2",
                    value: Decimal {
                        digits: 2,
                        frac_digits: 0
                    },
                    unit: None
                }),
            ]
        );
    }

    #[test]
    fn a_number_with_too_many_digits_is_reported() {
        let (tokens, diagnostics) = lex(FileId::new(0), "1234567890123456789012345678901234567890 1");
        assert_eq!(tokens.len(), 2);
        let messages: Vec<_> = diagnostics.iter().map(|d| d.message.as_str()).collect();
        assert_eq!(messages, ["`1234567890123456789012345678901234567890` has too many digits"]);
    }

    #[test]
    fn comments_and_asm() {
        assert_eq!(
            tokens("// a comment\n@asm CAE (x); // another"),
            vec![
                Tok::AtAsm,
                Tok::Ident("CAE"),
                Tok::LParen,
                Tok::Ident("x"),
                Tok::RParen,
                Tok::Semi
            ]
        );
    }

    #[test]
    fn annotations() {
        assert_eq!(
            tokens("@budget(10ms) sub"),
            vec![
                Tok::Annotation("budget"),
                Tok::LParen,
                Tok::Number(NumberTok {
                    text: "10ms",
                    value: Decimal {
                        digits: 10,
                        frac_digits: 0
                    },
                    unit: Some((2, "ms"))
                }),
                Tok::RParen,
                Tok::Sub
            ]
        );
    }

    #[test]
    fn spans_are_byte_offsets() {
        let (tokens, _) = lex(FileId::new(0), "let é = 1;");
        let spans: Vec<(u32, u32)> = tokens.iter().map(|&(lo, _, hi)| (lo, hi)).collect();
        assert_eq!(spans, vec![(0, 3), (4, 6), (7, 8), (9, 10), (10, 11)]);
    }

    #[test]
    fn bad_characters_are_reported_and_skipped() {
        let (tokens, diagnostics) = lex(FileId::new(0), "a # b ^ c @ !");
        let tokens: Vec<_> = tokens.into_iter().map(|(_, tok, _)| tok).collect();
        assert_eq!(tokens, vec![Tok::Ident("a"), Tok::Ident("b"), Tok::Ident("c")]);
        let messages: Vec<_> = diagnostics.iter().map(|d| d.message.as_str()).collect();
        assert_eq!(
            messages,
            vec![
                "unexpected character `#`",
                "unexpected character `^`",
                "unexpected character `@`",
                "unexpected character `!`"
            ]
        );
    }
}
