//! Lexical analysis (tokenization) for EventQL.
//!
//! This module provides a single-pass tokenizer conforming to the EventQL 1.2.0 grammar
//! with `O(1)` incremental line and UTF-8 column tracking.

use crate::error::LexerError;
use crate::token::{Operator, Sym, Symbol, Token};
use std::borrow::Cow;

/// Tokenize an EventQL query string.
///
/// Converts the input string into a sequence of [`Token`]s ending with [`Sym::Eof`].
/// Supports line comments (`//`), block comments (`/* ... */`), double- and single-quoted
/// string literals with escape sequences (`\n`, `\r`, `\t`, `\"`, `\'`, `\\`),
/// 64-bit integer and floating-point literals, Unicode/underscore identifiers,
/// operators, and structural symbols.
pub(crate) fn tokenize(input: &str) -> Result<Vec<Token<'_>>, LexerError> {
    let mut lexer = Lexer::new(input);
    lexer.tokenize_all()
}

struct Lexer<'a> {
    input: &'a str,
    bytes: &'a [u8],
    pos: usize,
    line: u32,
    col: u32,
}

impl<'a> Lexer<'a> {
    #[inline]
    fn new(input: &'a str) -> Self {
        Self {
            input,
            bytes: input.as_bytes(),
            pos: 0,
            line: 1,
            col: 1,
        }
    }

    fn tokenize_all(&mut self) -> Result<Vec<Token<'a>>, LexerError> {
        let mut tokens = Vec::with_capacity((self.bytes.len() / 3 + 4).max(8));

        loop {
            self.skip_whitespace_and_comments()?;

            if self.pos >= self.bytes.len() {
                tokens.push(Token {
                    sym: Sym::Eof,
                    line: self.line,
                    col: self.col,
                    raw: "",
                });
                return Ok(tokens);
            }

            let token = self.next_token(&tokens)?;
            tokens.push(token);
        }
    }

    #[inline]
    fn skip_whitespace_and_comments(&mut self) -> Result<(), LexerError> {
        let bytes = self.bytes;
        let len = bytes.len();

        while self.pos < len {
            let b = bytes[self.pos];
            match b {
                b' ' | b'\t' | b'\r' => {
                    self.pos += 1;
                    self.col += 1;
                }
                b'\n' => {
                    self.pos += 1;
                    self.line += 1;
                    self.col = 1;
                }
                b'/' if self.pos + 1 < len && bytes[self.pos + 1] == b'/' => {
                    self.pos += 2;
                    self.col += 2;
                    while self.pos < len {
                        let cb = bytes[self.pos];
                        if cb == b'\r' || cb == b'\n' {
                            break;
                        }
                        self.pos += 1;
                        if (cb & 0xC0) != 0x80 {
                            self.col += 1;
                        }
                    }
                }
                b'/' if self.pos + 1 < len && bytes[self.pos + 1] == b'*' => {
                    self.pos += 2;
                    self.col += 2;
                    let mut closed = false;
                    while self.pos < len {
                        let cb = bytes[self.pos];
                        if cb == b'*' && self.pos + 1 < len && bytes[self.pos + 1] == b'/' {
                            self.pos += 2;
                            self.col += 2;
                            closed = true;
                            break;
                        }
                        if cb == b'\n' {
                            self.line += 1;
                            self.col = 1;
                        } else if (cb & 0xC0) != 0x80 {
                            self.col += 1;
                        }
                        self.pos += 1;
                    }
                    if !closed {
                        return Err(LexerError::IncompleteInput);
                    }
                }
                _ => break,
            }
        }

        Ok(())
    }

    #[inline]
    fn next_token(&mut self, prior_tokens: &[Token<'a>]) -> Result<Token<'a>, LexerError> {
        let line = self.line;
        let col = self.col;
        let b = self.bytes[self.pos];

        let symbol = match b {
            b'(' => Some(Symbol::OpenParen),
            b')' => Some(Symbol::CloseParen),
            b'.' => Some(Symbol::Dot),
            b',' => Some(Symbol::Comma),
            b':' => Some(Symbol::Colon),
            b'[' => Some(Symbol::OpenBracket),
            b']' => Some(Symbol::CloseBracket),
            b'{' => Some(Symbol::OpenBrace),
            b'}' => Some(Symbol::CloseBrace),
            _ => None,
        };
        if let Some(sym) = symbol {
            let start = self.pos;
            self.pos += 1;
            self.col += 1;
            return Ok(Token {
                sym: Sym::Symbol(sym),
                line,
                col,
                raw: &self.input[start..self.pos],
            });
        }

        match b {
            b'+' | b'-' | b'*' | b'/' | b'%' | b'<' | b'>' | b'!' | b'=' => {
                self.scan_operator(b, line, col)
            }
            b'"' | b'\'' => self.scan_string(b, line, col),
            b'0'..=b'9' => self.scan_number(prior_tokens, line, col),
            b'a'..=b'z' | b'A'..=b'Z' | b'_' => Ok(self.scan_ident(line, col)),
            _ if b >= 0x80 => {
                let first = self.input[self.pos..].chars().next().unwrap();
                if is_ident_start(first) {
                    Ok(self.scan_ident(line, col))
                } else {
                    Err(LexerError::InvalidSymbol(line, col))
                }
            }
            _ => Err(LexerError::InvalidSymbol(line, col)),
        }
    }

    #[inline]
    fn scan_operator(&mut self, first: u8, line: u32, col: u32) -> Result<Token<'a>, LexerError> {
        let start = self.pos;
        let has_eq = self.pos + 1 < self.bytes.len() && self.bytes[self.pos + 1] == b'=';

        let (op, width) = match (first, has_eq) {
            (b'=', true) => (Operator::Eq, 2),
            (b'!', true) => (Operator::Neq, 2),
            (b'<', true) => (Operator::Lte, 2),
            (b'>', true) => (Operator::Gte, 2),
            (b'+', _) => (Operator::Add, 1),
            (b'-', _) => (Operator::Sub, 1),
            (b'*', _) => (Operator::Mul, 1),
            (b'/', _) => (Operator::Div, 1),
            (b'%', _) => (Operator::Mod, 1),
            (b'<', false) => (Operator::Lt, 1),
            (b'>', false) => (Operator::Gt, 1),
            _ => return Err(LexerError::InvalidSymbol(line, col)),
        };

        self.pos += width;
        self.col += width as u32;
        Ok(Token {
            sym: Sym::Operator(op),
            line,
            col,
            raw: &self.input[start..self.pos],
        })
    }

    #[inline]
    fn scan_string(&mut self, quote: u8, line: u32, col: u32) -> Result<Token<'a>, LexerError> {
        let raw_start = self.pos;
        self.pos += 1;
        self.col += 1;
        let content_start = self.pos;
        let bytes = self.bytes;
        let len = bytes.len();

        let mut has_escapes = false;
        let mut unescaped = String::new();

        while self.pos < len {
            let b = bytes[self.pos];
            if b == quote {
                let content = if has_escapes {
                    Cow::Owned(unescaped)
                } else {
                    Cow::Borrowed(&self.input[content_start..self.pos])
                };
                self.pos += 1;
                self.col += 1;
                return Ok(Token {
                    sym: Sym::String(content),
                    line,
                    col,
                    raw: &self.input[raw_start..self.pos],
                });
            }

            if b == b'\r' || b == b'\n' {
                return Err(LexerError::InvalidSymbol(self.line, self.col));
            }

            if b == b'\\' {
                if !has_escapes {
                    has_escapes = true;
                    unescaped.push_str(&self.input[content_start..self.pos]);
                }
                let esc_line = self.line;
                let esc_col = self.col;
                self.pos += 1;
                self.col += 1;
                if self.pos >= len {
                    return Err(LexerError::IncompleteInput);
                }
                let mapped = match bytes[self.pos] {
                    b'n' => '\n',
                    b'r' => '\r',
                    b't' => '\t',
                    b'"' => '"',
                    b'\'' => '\'',
                    b'\\' => '\\',
                    _ => return Err(LexerError::InvalidEscapeSequence(esc_line, esc_col)),
                };
                self.pos += 1;
                self.col += 1;
                unescaped.push(mapped);
                continue;
            }

            if b < 0x80 {
                if has_escapes {
                    unescaped.push(b as char);
                }
                self.pos += 1;
                self.col += 1;
            } else {
                let ch = self.input[self.pos..].chars().next().unwrap();
                if has_escapes {
                    unescaped.push(ch);
                }
                self.pos += ch.len_utf8();
                self.col += 1;
            }
        }

        Err(LexerError::IncompleteInput)
    }

    #[inline]
    fn scan_number(
        &mut self,
        prior_tokens: &[Token<'a>],
        line: u32,
        col: u32,
    ) -> Result<Token<'a>, LexerError> {
        let start = self.pos;
        let bytes = self.bytes;
        let len = bytes.len();

        let mut int_val: u64 = 0;
        let mut overflowed = false;
        while self.pos < len && bytes[self.pos].is_ascii_digit() {
            let digit = (bytes[self.pos] - b'0') as u64;
            match int_val.checked_mul(10).and_then(|v| v.checked_add(digit)) {
                Some(next) => int_val = next,
                None => overflowed = true,
            }
            self.pos += 1;
        }

        if self.pos + 1 < len && bytes[self.pos] == b'.' && bytes[self.pos + 1].is_ascii_digit() {
            self.pos += 2;
            while self.pos < len && bytes[self.pos].is_ascii_digit() {
                self.pos += 1;
            }
            let raw = &self.input[start..self.pos];
            self.col += (self.pos - start) as u32;
            let value: f64 = raw
                .parse()
                .ok()
                .filter(|v: &f64| v.is_finite())
                .ok_or(LexerError::InvalidNumber(line, col))?;

            return Ok(Token {
                sym: Sym::Float(value),
                line,
                col,
                raw,
            });
        }

        let raw = &self.input[start..self.pos];
        self.col += (self.pos - start) as u32;

        if overflowed {
            return Err(LexerError::InvalidNumber(line, col));
        }

        let value = if let Ok(ival) = i64::try_from(int_val) {
            ival
        } else if int_val == (i64::MAX as u64) + 1 && is_preceded_by_unary_minus(prior_tokens) {
            let mut lookahead = Lexer {
                input: self.input,
                bytes: self.bytes,
                pos: self.pos,
                line: self.line,
                col: self.col,
            };
            lookahead.skip_whitespace_and_comments()?;
            if lookahead.pos < len && (bytes[lookahead.pos] == b'.' || bytes[lookahead.pos] == b'[')
            {
                return Err(LexerError::InvalidNumber(line, col));
            }
            i64::MIN
        } else {
            return Err(LexerError::InvalidNumber(line, col));
        };

        Ok(Token {
            sym: Sym::Int(value),
            line,
            col,
            raw,
        })
    }

    #[inline]
    fn scan_ident(&mut self, line: u32, col: u32) -> Token<'a> {
        let start = self.pos;
        let bytes = self.bytes;
        let len = bytes.len();

        while self.pos < len {
            let b = bytes[self.pos];
            if b < 0x80 {
                if b.is_ascii_alphanumeric() || b == b'_' {
                    self.pos += 1;
                    self.col += 1;
                } else {
                    break;
                }
            } else {
                let ch = self.input[self.pos..].chars().next().unwrap();
                if is_ident_continue(ch) {
                    self.pos += ch.len_utf8();
                    self.col += 1;
                } else {
                    break;
                }
            }
        }

        let raw = &self.input[start..self.pos];
        let sym = match raw.len() {
            2 => {
                if raw.eq_ignore_ascii_case("or") {
                    Sym::Operator(Operator::Or)
                } else if raw.eq_ignore_ascii_case("as") {
                    Sym::Operator(Operator::As)
                } else {
                    Sym::Id(raw)
                }
            }
            3 => {
                if raw.eq_ignore_ascii_case("and") {
                    Sym::Operator(Operator::And)
                } else if raw.eq_ignore_ascii_case("xor") {
                    Sym::Operator(Operator::Xor)
                } else if raw.eq_ignore_ascii_case("not") {
                    Sym::Operator(Operator::Not)
                } else {
                    Sym::Id(raw)
                }
            }
            8 if raw.eq_ignore_ascii_case("contains") => Sym::Operator(Operator::Contains),
            _ => Sym::Id(raw),
        };

        Token {
            sym,
            line,
            col,
            raw,
        }
    }
}

fn is_preceded_by_unary_minus(prior_tokens: &[Token<'_>]) -> bool {
    let Some((last, before)) = prior_tokens.split_last() else {
        return false;
    };
    if !matches!(last.sym, Sym::Operator(Operator::Sub)) {
        return false;
    }

    let Some((prev, before_prev)) = before.split_last() else {
        return true;
    };

    if matches!(
        before_prev.last().map(|t| &t.sym),
        Some(Sym::Symbol(Symbol::Dot))
    ) {
        return false;
    }

    match &prev.sym {
        Sym::Operator(_) => true,
        Sym::Symbol(Symbol::OpenParen | Symbol::OpenBracket | Symbol::Comma | Symbol::Colon) => {
            true
        }
        Sym::Id(kw) | Sym::Keyword(kw) => {
            ["where", "having", "by", "skip", "top", "into", "distinct"]
                .iter()
                .any(|k| kw.eq_ignore_ascii_case(k))
        }
        _ => false,
    }
}

#[inline]
fn is_ident_start(c: char) -> bool {
    c.is_ascii_alphabetic() || c == '_' || (!c.is_ascii() && !c.is_whitespace())
}

#[inline]
fn is_ident_continue(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_' || (!c.is_ascii() && !c.is_whitespace())
}
