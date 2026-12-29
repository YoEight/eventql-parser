//! Lexical analysis (tokenization) for EventQL.
//!
//! This module provides the tokenizer that converts raw EventQL query strings
//! into a sequence of tokens conforming to the EventQL 1.2.0 grammar.

use crate::error::LexerError;
use crate::token::{Operator, Sym, Symbol, Text, Token};
use nom::Input;
use std::borrow::Cow;

/// Tokenize an EventQL query string.
///
/// Converts the input string into a sequence of [`Token`]s ending with [`Sym::Eof`].
/// Supports line comments (`//`), block comments (`/* ... */`), double- and single-quoted
/// string literals with escape sequences (`\n`, `\r`, `\t`, `\"`, `\'`, `\\`),
/// 64-bit integer and floating-point literals, Unicode/underscore identifiers,
/// operators, and structural symbols.
pub(crate) fn tokenize(input: &str) -> Result<Vec<Token<'_>>, LexerError> {
    let mut span = Text::new(input);
    let mut tokens = Vec::new();

    loop {
        span = skip_whitespace_and_comments(span)?;

        let (remaining, token) = lex_token(span, &tokens)?;
        let is_eof = matches!(token.sym, Sym::Eof);
        tokens.push(token);
        span = remaining;

        if is_eof {
            break;
        }
    }

    Ok(tokens)
}

fn span_pos(span: Text<'_>) -> (u32, u32) {
    (span.location_line(), span.get_utf8_column() as u32)
}

fn skip_whitespace_and_comments(mut span: Text<'_>) -> Result<Text<'_>, LexerError> {
    loop {
        let frag = *span.fragment();

        let ws_bytes: usize = frag
            .chars()
            .take_while(|c| matches!(c, ' ' | '\t' | '\r' | '\n'))
            .map(char::len_utf8)
            .sum();
        if ws_bytes > 0 {
            span = span.take_from(ws_bytes);
            continue;
        }

        if let Some(after_slashes) = frag.strip_prefix("//") {
            let comment_len: usize = after_slashes
                .chars()
                .take_while(|&c| c != '\r' && c != '\n')
                .map(char::len_utf8)
                .sum();
            span = span.take_from(2 + comment_len);
            continue;
        }

        if let Some(after_open) = frag.strip_prefix("/*") {
            if let Some(end_offset) = after_open.find("*/") {
                span = span.take_from(2 + end_offset + 2);
                continue;
            }
            return Err(LexerError::IncompleteInput);
        }

        return Ok(span);
    }
}

fn lex_token<'a>(
    span: Text<'a>,
    prior_tokens: &[Token<'a>],
) -> Result<(Text<'a>, Token<'a>), LexerError> {
    let frag = *span.fragment();
    let (line, col) = span_pos(span);

    let Some(first) = frag.chars().next() else {
        return Ok((
            span,
            Token {
                sym: Sym::Eof,
                line,
                col,
                raw: "",
            },
        ));
    };

    if let Some(sym) = match_symbol(first) {
        let raw = &frag[..1];
        return Ok((
            span.take_from(1),
            Token {
                sym: Sym::Symbol(sym),
                line,
                col,
                raw,
            },
        ));
    }

    if matches!(first, '+' | '-' | '*' | '/' | '%' | '<' | '>' | '!' | '=') {
        return lex_operator(span);
    }

    if first == '"' || first == '\'' {
        return lex_string(span, first);
    }

    if first.is_ascii_digit() {
        return lex_number(span, prior_tokens);
    }

    if is_ident_start(first) {
        return Ok(lex_ident(span));
    }

    Err(LexerError::InvalidSymbol(line, col))
}

fn match_symbol(c: char) -> Option<Symbol> {
    match c {
        '(' => Some(Symbol::OpenParen),
        ')' => Some(Symbol::CloseParen),
        '.' => Some(Symbol::Dot),
        ',' => Some(Symbol::Comma),
        ':' => Some(Symbol::Colon),
        '[' => Some(Symbol::OpenBracket),
        ']' => Some(Symbol::CloseBracket),
        '{' => Some(Symbol::OpenBrace),
        '}' => Some(Symbol::CloseBrace),
        _ => None,
    }
}

fn lex_operator(span: Text<'_>) -> Result<(Text<'_>, Token<'_>), LexerError> {
    let frag = *span.fragment();
    let (line, col) = span_pos(span);

    let (op, len) = if frag.starts_with("==") {
        (Operator::Eq, 2)
    } else if frag.starts_with("!=") {
        (Operator::Neq, 2)
    } else if frag.starts_with("<=") {
        (Operator::Lte, 2)
    } else if frag.starts_with(">=") {
        (Operator::Gte, 2)
    } else {
        match frag.as_bytes()[0] {
            b'+' => (Operator::Add, 1),
            b'-' => (Operator::Sub, 1),
            b'*' => (Operator::Mul, 1),
            b'/' => (Operator::Div, 1),
            b'%' => (Operator::Mod, 1),
            b'<' => (Operator::Lt, 1),
            b'>' => (Operator::Gt, 1),
            _ => return Err(LexerError::InvalidSymbol(line, col)),
        }
    };

    let raw = &frag[..len];
    Ok((
        span.take_from(len),
        Token {
            sym: Sym::Operator(op),
            line,
            col,
            raw,
        },
    ))
}

fn lex_string(span: Text<'_>, quote: char) -> Result<(Text<'_>, Token<'_>), LexerError> {
    let frag = *span.fragment();
    let (line, col) = span_pos(span);
    let inner = &frag[1..];

    let mut chars = inner.char_indices();
    let mut has_escapes = false;
    let mut unescaped = String::new();

    while let Some((idx, ch)) = chars.next() {
        if ch == quote {
            let content = if has_escapes {
                Cow::Owned(unescaped)
            } else {
                Cow::Borrowed(&inner[..idx])
            };
            let consumed = 1 + idx + 1;
            return Ok((
                span.take_from(consumed),
                Token {
                    sym: Sym::String(content),
                    line,
                    col,
                    raw: &frag[..consumed],
                },
            ));
        }

        if ch == '\r' || ch == '\n' {
            let err_span = span.take_from(1 + idx);
            let (eline, ecol) = span_pos(err_span);
            return Err(LexerError::InvalidSymbol(eline, ecol));
        }

        if ch == '\\' {
            if !has_escapes {
                has_escapes = true;
                unescaped.push_str(&inner[..idx]);
            }

            let Some((_, esc)) = chars.next() else {
                return Err(LexerError::IncompleteInput);
            };

            let mapped = match esc {
                'n' => '\n',
                'r' => '\r',
                't' => '\t',
                '"' => '"',
                '\'' => '\'',
                '\\' => '\\',
                _ => {
                    let err_span = span.take_from(1 + idx);
                    let (eline, ecol) = span_pos(err_span);
                    return Err(LexerError::InvalidEscapeSequence(eline, ecol));
                }
            };
            unescaped.push(mapped);
            continue;
        }

        if has_escapes {
            unescaped.push(ch);
        }
    }

    Err(LexerError::IncompleteInput)
}

fn lex_number<'a>(
    span: Text<'a>,
    prior_tokens: &[Token<'a>],
) -> Result<(Text<'a>, Token<'a>), LexerError> {
    let frag = *span.fragment();
    let (line, col) = span_pos(span);

    let int_len = frag.bytes().take_while(|b| b.is_ascii_digit()).count();

    let after_int = &frag[int_len..];
    if let Some(after_dot) = after_int.strip_prefix('.') {
        let frac_len = after_dot.bytes().take_while(|b| b.is_ascii_digit()).count();

        if frac_len > 0 {
            let total_len = int_len + 1 + frac_len;
            let raw = &frag[..total_len];
            let value: f64 = raw
                .parse()
                .ok()
                .filter(|v: &f64| v.is_finite())
                .ok_or(LexerError::InvalidNumber(line, col))?;

            return Ok((
                span.take_from(total_len),
                Token {
                    sym: Sym::Float(value),
                    line,
                    col,
                    raw,
                },
            ));
        }
    }

    let raw = &frag[..int_len];
    let uval: u64 = raw
        .parse()
        .map_err(|_| LexerError::InvalidNumber(line, col))?;

    let value = if let Ok(ival) = i64::try_from(uval) {
        ival
    } else if uval == (i64::MAX as u64) + 1 && is_preceded_by_unary_minus(prior_tokens) {
        let after_num = skip_whitespace_and_comments(span.take_from(int_len))?;
        let next_frag = *after_num.fragment();
        if next_frag.starts_with('.') || next_frag.starts_with('[') {
            return Err(LexerError::InvalidNumber(line, col));
        }
        i64::MIN
    } else {
        return Err(LexerError::InvalidNumber(line, col));
    };

    Ok((
        span.take_from(int_len),
        Token {
            sym: Sym::Int(value),
            line,
            col,
            raw,
        },
    ))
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

fn lex_ident(span: Text<'_>) -> (Text<'_>, Token<'_>) {
    let frag = *span.fragment();
    let (line, col) = span_pos(span);

    let mut len = 0;
    for (idx, ch) in frag.char_indices() {
        if idx == 0 {
            len = ch.len_utf8();
        } else if is_ident_continue(ch) {
            len = idx + ch.len_utf8();
        } else {
            break;
        }
    }

    let raw = &frag[..len];
    let sym = if raw.eq_ignore_ascii_case("and") {
        Sym::Operator(Operator::And)
    } else if raw.eq_ignore_ascii_case("or") {
        Sym::Operator(Operator::Or)
    } else if raw.eq_ignore_ascii_case("xor") {
        Sym::Operator(Operator::Xor)
    } else if raw.eq_ignore_ascii_case("not") {
        Sym::Operator(Operator::Not)
    } else if raw.eq_ignore_ascii_case("contains") {
        Sym::Operator(Operator::Contains)
    } else if raw.eq_ignore_ascii_case("as") {
        Sym::Operator(Operator::As)
    } else {
        Sym::Id(raw)
    };

    (
        span.take_from(len),
        Token {
            sym,
            line,
            col,
            raw,
        },
    )
}

fn is_ident_start(c: char) -> bool {
    c.is_ascii_alphabetic() || c == '_' || (!c.is_ascii() && !c.is_whitespace())
}

fn is_ident_continue(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_' || (!c.is_ascii() && !c.is_whitespace())
}
