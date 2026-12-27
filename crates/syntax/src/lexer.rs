//! The hand-written lexer that feeds the LALRPOP grammar.
//!
//! It's ours rather than LALRPOP's so that a number and the unit glued to it (`15_000.0m/s`,
//! `2s`) can be one token, and so that a bad character gets an error of its own and lexing
//! carries on.

use std::fmt;

use crate::{
    diagnostic::{Code, Diagnostic, Diagnostics},
    index::to_u32,
    source::{FileId, Span},
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tok<'input> {
    // Keywords
    Goto,
    Let,
    Return,
    State,
    Sub,
    AtAsm,

    // Punctuation
    Plus,
    Semi,
    Comma,
    Colon,
    ColonColon,
    Arrow,
    Eq,
    LParen,
    RParen,
    LBrace,
    RBrace,
    LBracket,
    RBracket,

    /// A name. May start with `$`, which marks the built-in modules (`$tests`).
    Ident(&'input str),
    /// A number with anything glued to it: `1234`, `15_000.0m/s`, `2s`. The compiler decides
    /// what it means.
    Number(&'input str),
}

impl fmt::Display for Tok<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let text = match self {
            Tok::Goto => "goto",
            Tok::Let => "let",
            Tok::Return => "return",
            Tok::State => "state",
            Tok::Sub => "sub",
            Tok::AtAsm => "@asm",
            Tok::Plus => "+",
            Tok::Semi => ";",
            Tok::Comma => ",",
            Tok::Colon => ":",
            Tok::ColonColon => "::",
            Tok::Arrow => "->",
            Tok::Eq => "=",
            Tok::LParen => "(",
            Tok::RParen => ")",
            Tok::LBrace => "{",
            Tok::RBrace => "}",
            Tok::LBracket => "[",
            Tok::RBracket => "]",
            Tok::Ident(text) | Tok::Number(text) => text,
        };
        f.write_str(text)
    }
}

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
    (lexer.tokens, lexer.diagnostics)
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

    fn run(&mut self) {
        while let Some(c) = self.peek() {
            let start = self.pos;
            if c.is_whitespace() {
                self.eat_while(char::is_whitespace);
            } else if c == '/' && self.peek2() == Some('/') {
                self.eat_while(|c| c != '\n');
            } else if c.is_ascii_digit() {
                self.number(start);
            } else if is_ident_start(c) {
                self.pos += c.len_utf8();
                self.eat_while(is_ident_continue);
                let text = &self.text[start..self.pos];
                let tok = match text {
                    "goto" => Tok::Goto,
                    "let" => Tok::Let,
                    "return" => Tok::Return,
                    "state" => Tok::State,
                    "sub" => Tok::Sub,
                    _ => Tok::Ident(text),
                };
                self.push(start, tok);
            } else if c == '@' {
                self.pos += 1;
                self.eat_while(is_ident_continue);
                if &self.text[start..self.pos] == "@asm" {
                    self.push(start, Tok::AtAsm);
                } else {
                    let span = Span::new(self.file, to_u32(start), to_u32(self.pos));
                    self.diagnostics.emit(
                        Diagnostic::error(
                            Code::InvalidCharacter,
                            format!("unknown attribute `{}`", &self.text[start..self.pos]),
                            span,
                            "not an attribute",
                        )
                        .with_help("the only attribute is `@asm`"),
                    );
                }
            } else {
                self.punctuation(start, c);
            }
        }
    }

    /// Digits, `_` separators, an optional fraction, then a unit glued on: letters, digits, `_`,
    /// `/` and `^`, starting with a letter.
    fn number(&mut self, start: usize) {
        self.eat_while(|c| c.is_ascii_digit() || c == '_');
        if self.peek() == Some('.') && self.peek2().is_some_and(|c| c.is_ascii_digit()) {
            self.pos += 1;
            self.eat_while(|c| c.is_ascii_digit() || c == '_');
        }
        if self.peek().is_some_and(char::is_alphabetic) {
            self.eat_while(|c| c.is_alphanumeric() || matches!(c, '_' | '/' | '^'));
        }
        self.push(start, Tok::Number(&self.text[start..self.pos]));
    }

    fn punctuation(&mut self, start: usize, c: char) {
        let two = |second| self.peek2() == Some(second);
        let (tok, len) = match c {
            ':' if two(':') => (Some(Tok::ColonColon), 2),
            '-' if two('>') => (Some(Tok::Arrow), 2),
            '+' => (Some(Tok::Plus), 1),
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
                let span = Span::new(self.file, to_u32(start), to_u32(self.pos));
                self.diagnostics.emit(Diagnostic::error(
                    Code::InvalidCharacter,
                    format!("unexpected character `{c}`"),
                    span,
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

    #[test]
    fn keywords_names_and_punctuation() {
        assert_eq!(
            tokens("sub f(a: WORD) -> WORD { return $tests::g(x: a + 1); }"),
            vec![
                Tok::Sub,
                Tok::Ident("f"),
                Tok::LParen,
                Tok::Ident("a"),
                Tok::Colon,
                Tok::Ident("WORD"),
                Tok::RParen,
                Tok::Arrow,
                Tok::Ident("WORD"),
                Tok::LBrace,
                Tok::Return,
                Tok::Ident("$tests"),
                Tok::ColonColon,
                Tok::Ident("g"),
                Tok::LParen,
                Tok::Ident("x"),
                Tok::Colon,
                Tok::Ident("a"),
                Tok::Plus,
                Tok::Number("1"),
                Tok::RParen,
                Tok::Semi,
                Tok::RBrace,
            ]
        );
    }

    #[test]
    fn units_are_glued_to_numbers() {
        assert_eq!(
            tokens("15_000.0m/s 2s 0.6667Hz 3 + 4"),
            vec![
                Tok::Number("15_000.0m/s"),
                Tok::Number("2s"),
                Tok::Number("0.6667Hz"),
                Tok::Number("3"),
                Tok::Plus,
                Tok::Number("4"),
            ]
        );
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
    fn spans_are_byte_offsets() {
        let (tokens, _) = lex(FileId::new(0), "let é = 1;");
        let spans: Vec<(u32, u32)> = tokens.iter().map(|&(lo, _, hi)| (lo, hi)).collect();
        assert_eq!(spans, vec![(0, 3), (4, 6), (7, 8), (9, 10), (10, 11)]);
    }

    #[test]
    fn bad_characters_are_reported_and_skipped() {
        let (tokens, diagnostics) = lex(FileId::new(0), "a # b - c @foo");
        let tokens: Vec<_> = tokens.into_iter().map(|(_, tok, _)| tok).collect();
        assert_eq!(tokens, vec![Tok::Ident("a"), Tok::Ident("b"), Tok::Ident("c")]);
        let messages: Vec<_> = diagnostics.iter().map(|d| d.message.as_str()).collect();
        assert_eq!(
            messages,
            vec![
                "unexpected character `#`",
                "unexpected character `-`",
                "unknown attribute `@foo`"
            ]
        );
    }
}
