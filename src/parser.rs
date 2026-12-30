//! Syntactic analysis (parsing) for EventQL.
//!
//! This module provides the parser that converts a sequence of tokens into
//! an abstract syntax tree (AST). The parser implements a recursive descent
//! parser with Pratt operator precedence for expressions.
//!
//! # Main Function
//!
//! - [`parse`] - Convert a slice of tokens into a [`Query`] AST

use crate::arena::Arena;
use crate::ast::{
    Access, App, Attrs, Binary, Field, Index, Order, OrderBy, Query, Source, SourceKind, Unary,
    Value,
};
use crate::error::ParserError;
use crate::token::{Operator, Sym, Symbol, Token};
use crate::{Binding, ExprRef, GroupBy, Raw, RecRef, StrRef, VecRef};
use ordered_float::OrderedFloat;

const MAX_RECURSION_DEPTH: usize = 128;
const MAX_AST_DEPTH: usize = 256;
const PREFIX_BINDING_POWER: u64 = 60;

/// Result type for parser operations.
pub type ParseResult<A> = Result<A, ParserError>;

/// A parser for EventQL expressions and queries.
///
/// The parser takes a stream of tokens and builds an abstract syntax tree (AST)
/// representing the structure of the EventQL query or expression.
pub struct Parser<'a> {
    input: &'a [Token<'a>],
    arena: &'a mut Arena,
    offset: usize,
    depth: usize,
    query_depth: usize,
    fallback_eof: Token<'a>,
}

impl<'a> Parser<'a> {
    /// Creates a new parser from a slice of tokens.
    ///
    /// # Example
    ///
    /// ```rust
    /// use eventql_parser::Session;
    ///
    /// let session = Session::builder().build();
    /// let tokens = session.tokenize("1 + 2").unwrap();
    /// ```
    pub fn new(arena: &'a mut Arena, input: &'a [Token<'a>]) -> Self {
        arena.exprs.clear_scratch();
        arena.exprs.reserve_for_tokens(input.len());
        let (line, col) = input.last().map_or((1, 1), |tok| (tok.line, tok.col));
        Self {
            arena,
            input,
            offset: 0,
            depth: 0,
            query_depth: 0,
            fallback_eof: Token::new(Sym::Eof, line, col),
        }
    }

    /// Returns `true` if the parser has reached the end of the token stream.
    pub fn is_eof(&self) -> bool {
        matches!(self.peek().sym, Sym::Eof)
    }

    fn peek(&self) -> &Token<'a> {
        self.input.get(self.offset).unwrap_or(&self.fallback_eof)
    }

    fn peek_next(&self) -> &Token<'a> {
        self.input
            .get(self.offset.saturating_add(1))
            .unwrap_or(&self.fallback_eof)
    }

    fn shift(&mut self) -> Token<'a> {
        if let Some(tok) = self.input.get(self.offset) {
            if !matches!(tok.sym, Sym::Eof) {
                self.offset += 1;
            }
            tok.clone()
        } else {
            self.fallback_eof.clone()
        }
    }

    fn peek_keyword(&self, keyword: &str) -> bool {
        match &self.peek().sym {
            Sym::Id(name) | Sym::Keyword(name) => name.eq_ignore_ascii_case(keyword),
            _ => false,
        }
    }

    fn eat_keyword(&mut self, keyword: &str) -> bool {
        if self.peek_keyword(keyword) {
            self.shift();
            return true;
        }

        false
    }

    fn enter_recursion(&mut self) -> ParseResult<()> {
        if self.depth >= MAX_RECURSION_DEPTH {
            let tok = self.peek();
            return Err(ParserError::RecursionLimitExceeded(tok.line, tok.col));
        }
        self.depth += 1;
        Ok(())
    }

    #[inline]
    fn expr_height(&self, expr: ExprRef) -> usize {
        self.arena.exprs.height(expr)
    }

    fn alloc_expr(
        &mut self,
        attrs: Attrs,
        value: Value,
        err_pos: (u32, u32),
    ) -> ParseResult<ExprRef> {
        let child_height = match value {
            Value::Int(_)
            | Value::Float(_)
            | Value::String(_)
            | Value::Bool(_)
            | Value::Null
            | Value::Id(_) => 0,
            Value::Group(inner) => self.expr_height(inner),
            Value::Unary(Unary { expr, .. }) => self.expr_height(expr),
            Value::Access(Access { target, .. }) => self.expr_height(target),
            Value::Index(Index { target, index }) => {
                self.expr_height(target).max(self.expr_height(index))
            }
            Value::Binary(Binary { lhs, rhs, .. }) => {
                self.expr_height(lhs).max(self.expr_height(rhs))
            }
            Value::Array(vec_ref) | Value::App(App { args: vec_ref, .. }) => self
                .arena
                .exprs
                .vec(vec_ref)
                .iter()
                .map(|&e| self.expr_height(e))
                .max()
                .unwrap_or(0),
            Value::Record(rec_ref) => self
                .arena
                .exprs
                .rec(rec_ref)
                .iter()
                .map(|f| self.expr_height(f.expr))
                .max()
                .unwrap_or(0),
        };

        let height = child_height + 1;
        if self.query_depth + height > MAX_AST_DEPTH {
            return Err(ParserError::RecursionLimitExceeded(err_pos.0, err_pos.1));
        }

        let expr_ref = self
            .arena
            .exprs
            .alloc_with_height(attrs, value, height as u16);
        Ok(expr_ref)
    }

    /// Parses an unrestricted identifier (allowed after `.` and as map keys in `{ key: expr }`),
    /// permitting EventQL keywords and word operators as field names.
    fn parse_unrestricted_ident(&mut self) -> ParseResult<StrRef> {
        let token = self.shift();

        match &token.sym {
            Sym::Id(id) | Sym::Keyword(id) => Ok(self.arena.strings.alloc(id)),
            Sym::Operator(op)
                if matches!(
                    op,
                    Operator::And
                        | Operator::Or
                        | Operator::Xor
                        | Operator::Not
                        | Operator::Contains
                        | Operator::As
                ) =>
            {
                if token.raw.is_empty() {
                    let s = op.to_string();
                    Ok(self.arena.strings.alloc(&s))
                } else {
                    Ok(self.arena.strings.alloc(token.raw))
                }
            }
            _ => Err(ParserError::ExpectedIdent(
                token.line,
                token.col,
                token.sym.to_string(),
            )),
        }
    }

    /// Parses a restricted identifier (variables, bindings, source names, function names),
    /// rejecting reserved EventQL clause keywords.
    fn parse_restricted_ident(&mut self) -> ParseResult<(Token<'a>, &'a str)> {
        let token = self.shift();

        if let Sym::Id(id) = token.sym
            && !is_reserved_keyword(id)
        {
            return Ok((token, id));
        }

        Err(ParserError::ExpectedIdent(
            token.line,
            token.col,
            token.sym.to_string(),
        ))
    }

    fn parse_source_kind(&mut self) -> ParseResult<SourceKind<Raw>> {
        let next = self.peek();
        match &next.sym {
            Sym::Id(id) if !is_reserved_keyword(id) => {
                let id = *id;
                self.shift();
                Ok(SourceKind::Name(self.arena.strings.alloc_no_case(id)))
            }
            Sym::String(_) => {
                let token = self.shift();
                let Sym::String(sub) = token.sym else {
                    unreachable!()
                };
                Ok(SourceKind::Subject(self.arena.strings.alloc(sub.as_ref())))
            }
            Sym::Symbol(Symbol::OpenParen) => {
                self.shift();
                let query = self.parse_query()?;
                expect_symbol(&self.shift(), Symbol::CloseParen)?;

                Ok(SourceKind::Subquery(Box::new(query)))
            }
            _ => {
                let token = self.shift();
                Err(ParserError::UnexpectedToken(
                    token.line,
                    token.col,
                    token.sym.to_string(),
                ))
            }
        }
    }

    fn parse_source(&mut self) -> ParseResult<Source<Raw>> {
        expect_keyword(&self.shift(), "from")?;

        let (token, name) = self.parse_restricted_ident()?;
        let binding = Binding {
            name: self.arena.strings.alloc_no_case(name),
            pos: (&token).into(),
        };

        expect_keyword(&self.shift(), "in")?;
        let kind = self.parse_source_kind()?;

        Ok(Source { binding, kind })
    }

    fn parse_where_clause(&mut self) -> ParseResult<ExprRef> {
        expect_keyword(&self.shift(), "where")?;
        self.parse_subexpr()
    }

    fn parse_group_by(&mut self) -> ParseResult<GroupBy> {
        expect_keyword(&self.shift(), "group")?;
        expect_keyword(&self.shift(), "by")?;

        let expr = self.parse_subexpr()?;
        let predicate = if self.eat_keyword("having") {
            Some(self.parse_subexpr()?)
        } else {
            None
        };

        Ok(GroupBy { expr, predicate })
    }

    fn parse_order_by(&mut self) -> ParseResult<OrderBy> {
        expect_keyword(&self.shift(), "order")?;
        expect_keyword(&self.shift(), "by")?;

        let expr = self.parse_subexpr()?;
        let order = if self.eat_keyword("asc") {
            Order::Asc
        } else if self.eat_keyword("desc") {
            Order::Desc
        } else {
            Order::Asc
        };

        Ok(OrderBy { expr, order })
    }

    /// Parses a complete standalone expression from the token stream, requiring `EOF` afterward.
    ///
    /// # Example
    ///
    /// ```rust
    /// use eventql_parser::Session;
    ///
    /// let session = Session::builder().build();
    /// let tokens = session.tokenize("NOW()").unwrap();
    /// ```
    pub fn parse_expr(&mut self) -> ParseResult<ExprRef> {
        let expr = self.parse_subexpr()?;
        let trailing = self.peek();
        if !matches!(trailing.sym, Sym::Eof) {
            return Err(ParserError::UnexpectedToken(
                trailing.line,
                trailing.col,
                trailing.sym.to_string(),
            ));
        }
        Ok(expr)
    }

    fn parse_subexpr(&mut self) -> ParseResult<ExprRef> {
        let token = self.peek();

        match &token.sym {
            Sym::Eof => Err(ParserError::UnexpectedEof),

            Sym::Id(name)
                if name.eq_ignore_ascii_case("true")
                    || name.eq_ignore_ascii_case("false")
                    || name.eq_ignore_ascii_case("null")
                    || !is_reserved_keyword(name) =>
            {
                self.parse_binary(0)
            }

            Sym::Keyword(name)
                if name.eq_ignore_ascii_case("true")
                    || name.eq_ignore_ascii_case("false")
                    || name.eq_ignore_ascii_case("null") =>
            {
                self.parse_binary(0)
            }

            Sym::String(_)
            | Sym::Int(_)
            | Sym::Float(_)
            | Sym::Symbol(Symbol::OpenParen | Symbol::OpenBracket | Symbol::OpenBrace)
            | Sym::Operator(Operator::Sub | Operator::Not) => self.parse_binary(0),

            _ => Err(ParserError::UnexpectedToken(
                token.line,
                token.col,
                token.sym.to_string(),
            )),
        }
    }

    fn parse_prefix(&mut self) -> ParseResult<ExprRef> {
        if let Sym::Operator(op) = self.peek().sym
            && matches!(op, Operator::Sub | Operator::Not)
        {
            let token = self.shift();
            let attrs = (&token).into();

            if matches!(op, Operator::Sub)
                && matches!(self.peek().sym, Sym::Int(i64::MIN))
                && !matches!(
                    self.peek_next().sym,
                    Sym::Symbol(Symbol::Dot | Symbol::OpenBracket)
                )
            {
                self.shift();
                return self.alloc_expr(attrs, Value::Int(i64::MIN), (token.line, token.col));
            }

            let operand = self.parse_binary(PREFIX_BINDING_POWER)?;
            return self.alloc_expr(
                attrs,
                Value::Unary(Unary {
                    operator: op,
                    expr: operand,
                }),
                (token.line, token.col),
            );
        }

        self.parse_postfix()
    }

    fn parse_postfix(&mut self) -> ParseResult<ExprRef> {
        let mut expr = self.parse_atom()?;
        let base_attrs = self.arena.exprs.get(expr).attrs;

        loop {
            match self.peek().sym {
                Sym::Symbol(Symbol::Dot) => {
                    let tok = self.peek();
                    let err_pos = (tok.line, tok.col);
                    if self.query_depth + self.expr_height(expr) + 1 > MAX_AST_DEPTH {
                        return Err(ParserError::RecursionLimitExceeded(err_pos.0, err_pos.1));
                    }
                    self.shift();
                    let field = self.parse_unrestricted_ident()?;
                    expr = self.alloc_expr(
                        base_attrs,
                        Value::Access(Access {
                            target: expr,
                            field,
                        }),
                        err_pos,
                    )?;
                }
                Sym::Symbol(Symbol::OpenBracket) => {
                    let tok = self.peek();
                    let err_pos = (tok.line, tok.col);
                    if self.query_depth + self.expr_height(expr) + 1 > MAX_AST_DEPTH {
                        return Err(ParserError::RecursionLimitExceeded(err_pos.0, err_pos.1));
                    }
                    self.shift();
                    let index = self.parse_subexpr()?;
                    expect_symbol(&self.shift(), Symbol::CloseBracket)?;
                    expr = self.alloc_expr(
                        base_attrs,
                        Value::Index(Index {
                            target: expr,
                            index,
                        }),
                        err_pos,
                    )?;
                }
                _ => break,
            }
        }

        Ok(expr)
    }

    fn parse_atom(&mut self) -> ParseResult<ExprRef> {
        let token = self.shift();
        let attrs: Attrs = (&token).into();

        let value = match token.sym {
            Sym::Keyword(name) if name.eq_ignore_ascii_case("true") => Value::Bool(true),
            Sym::Keyword(name) if name.eq_ignore_ascii_case("false") => Value::Bool(false),
            Sym::Keyword(name) if name.eq_ignore_ascii_case("null") => Value::Null,

            Sym::Id(name) => {
                if name.eq_ignore_ascii_case("true") {
                    Value::Bool(true)
                } else if name.eq_ignore_ascii_case("false") {
                    Value::Bool(false)
                } else if name.eq_ignore_ascii_case("null") {
                    Value::Null
                } else if is_reserved_keyword(name) {
                    return Err(ParserError::UnexpectedToken(
                        token.line,
                        token.col,
                        Sym::Id(name).to_string(),
                    ));
                } else if matches!(self.peek().sym, Sym::Symbol(Symbol::OpenParen)) {
                    self.shift();
                    let args = self.parse_subexpr_list(Symbol::CloseParen)?;

                    Value::App(App {
                        func: self.arena.strings.alloc_no_case(name),
                        args,
                    })
                } else {
                    Value::Id(self.arena.strings.alloc_no_case(name))
                }
            }

            Sym::String(s) => Value::String(self.arena.strings.alloc(s.as_ref())),
            Sym::Int(n) => Value::Int(n),
            Sym::Float(n) => Value::Float(OrderedFloat(n)),

            Sym::Symbol(Symbol::OpenParen) => {
                let expr = self.parse_subexpr()?;
                expect_symbol(&self.shift(), Symbol::CloseParen)?;
                Value::Group(expr)
            }

            Sym::Symbol(Symbol::OpenBracket) => {
                Value::Array(self.parse_subexpr_list(Symbol::CloseBracket)?)
            }

            Sym::Symbol(Symbol::OpenBrace) => Value::Record(self.parse_record_fields()?),

            Sym::Eof => return Err(ParserError::UnexpectedEof),

            other => {
                return Err(ParserError::UnexpectedToken(
                    token.line,
                    token.col,
                    other.to_string(),
                ));
            }
        };

        self.alloc_expr(attrs, value, (token.line, token.col))
    }

    fn parse_subexpr_list(&mut self, closing: Symbol) -> ParseResult<VecRef> {
        let mark = self.arena.exprs.scratch_expr_mark();
        let res = (|| -> ParseResult<()> {
            if !matches!(self.peek().sym, Sym::Symbol(sym) if sym == closing) {
                let first = self.parse_subexpr()?;
                self.arena.exprs.push_scratch_expr(first);

                while matches!(self.peek().sym, Sym::Symbol(Symbol::Comma)) {
                    self.shift();
                    let next = self.parse_subexpr()?;
                    self.arena.exprs.push_scratch_expr(next);
                }
            }

            expect_symbol(&self.shift(), closing)
        })();

        match res {
            Ok(()) => Ok(self.arena.exprs.commit_scratch_vec(mark)),
            Err(err) => {
                self.arena.exprs.truncate_scratch_exprs(mark);
                Err(err)
            }
        }
    }

    fn parse_record_fields(&mut self) -> ParseResult<RecRef> {
        let mark = self.arena.exprs.scratch_field_mark();
        let res = (|| -> ParseResult<()> {
            if !matches!(self.peek().sym, Sym::Symbol(Symbol::CloseBrace)) {
                let first = self.parse_record_field()?;
                self.arena.exprs.push_scratch_field(first);

                while matches!(self.peek().sym, Sym::Symbol(Symbol::Comma)) {
                    self.shift();
                    let next = self.parse_record_field()?;
                    self.arena.exprs.push_scratch_field(next);
                }
            }

            expect_symbol(&self.shift(), Symbol::CloseBrace)
        })();

        match res {
            Ok(()) => Ok(self.arena.exprs.commit_scratch_rec(mark)),
            Err(err) => {
                self.arena.exprs.truncate_scratch_fields(mark);
                Err(err)
            }
        }
    }

    fn parse_record_field(&mut self) -> ParseResult<Field> {
        let attrs: Attrs = self.peek().into();
        let name = self.parse_unrestricted_ident()?;
        expect_symbol(&self.shift(), Symbol::Colon)?;
        let expr = self.parse_subexpr()?;

        Ok(Field { attrs, name, expr })
    }

    fn parse_binary(&mut self, min_bind: u64) -> ParseResult<ExprRef> {
        self.enter_recursion()?;
        let res = self.parse_binary_inner(min_bind);
        self.depth -= 1;
        res
    }

    fn parse_binary_inner(&mut self, min_bind: u64) -> ParseResult<ExprRef> {
        let mut lhs = self.parse_prefix()?;
        let lhs_attrs = self.arena.exprs.get(lhs).attrs;

        while let Sym::Operator(operator) = self.peek().sym {
            let Some((lhs_bind, rhs_bind)) = binding_pow(operator) else {
                break;
            };

            if lhs_bind < min_bind {
                break;
            }

            let op_tok = self.peek();
            let err_pos = (op_tok.line, op_tok.col);
            if self.query_depth + self.expr_height(lhs) + 1 > MAX_AST_DEPTH {
                return Err(ParserError::RecursionLimitExceeded(err_pos.0, err_pos.1));
            }

            self.shift();

            let rhs = if matches!(operator, Operator::As) {
                let next = self.peek();
                match &next.sym {
                    Sym::Eof => return Err(ParserError::UnexpectedEof),
                    Sym::Id(name)
                        if !is_reserved_keyword(name)
                            && !matches!(
                                self.peek_next().sym,
                                Sym::Symbol(Symbol::Dot | Symbol::OpenBracket | Symbol::OpenParen)
                            ) =>
                    {
                        let name = *name;
                        let tok = self.shift();
                        let id = self.arena.strings.alloc_no_case(name);
                        self.alloc_expr((&tok).into(), Value::Id(id), (tok.line, tok.col))?
                    }
                    _ => {
                        return Err(ParserError::ExpectedType(next.line, next.col));
                    }
                }
            } else {
                self.parse_binary(rhs_bind)?
            };

            lhs = self.alloc_expr(
                lhs_attrs,
                Value::Binary(Binary { lhs, operator, rhs }),
                err_pos,
            )?;
        }

        Ok(lhs)
    }

    fn parse_query(&mut self) -> ParseResult<Query<Raw>> {
        self.enter_recursion()?;
        self.query_depth += 1;
        let res = self.parse_query_inner();
        self.query_depth -= 1;
        self.depth -= 1;
        res
    }

    fn parse_query_inner(&mut self) -> ParseResult<Query<Raw>> {
        let mut sources = Vec::with_capacity(1);
        let pos = self.peek().into();

        while self.peek_keyword("from") {
            sources.push(self.parse_source()?);
        }

        if sources.is_empty() {
            let token = self.peek();
            return Err(ParserError::MissingFromStatement(token.line, token.col));
        }

        let predicate = if self.peek_keyword("where") {
            Some(self.parse_where_clause()?)
        } else {
            None
        };

        let mut group_by = None;
        let mut order_by = None;
        loop {
            if group_by.is_none() && self.peek_keyword("group") {
                group_by = Some(self.parse_group_by()?);
            } else if order_by.is_none() && self.peek_keyword("order") {
                order_by = Some(self.parse_order_by()?);
            } else {
                break;
            }
        }

        let skip = if self.eat_keyword("skip") {
            Some(self.parse_subexpr()?)
        } else {
            None
        };

        let top = if self.eat_keyword("top") {
            Some(self.parse_subexpr()?)
        } else {
            None
        };

        expect_keyword(&self.shift(), "project")?;
        expect_keyword(&self.shift(), "into")?;

        let distinct = self.eat_keyword("distinct");
        let projection = self.parse_subexpr()?;

        Ok(Query {
            attrs: Attrs::new(pos),
            sources,
            predicate,
            group_by,
            order_by,
            skip,
            top,
            projection,
            distinct,
            meta: Raw,
        })
    }
}

fn is_reserved_keyword(name: &str) -> bool {
    [
        "asc", "by", "desc", "distinct", "false", "from", "group", "having", "in", "into", "null",
        "order", "project", "skip", "top", "true", "where",
    ]
    .iter()
    .any(|kw| name.eq_ignore_ascii_case(kw))
}

fn expect_keyword(token: &Token<'_>, keyword: &'static str) -> ParseResult<()> {
    match &token.sym {
        Sym::Id(id) | Sym::Keyword(id) if id.eq_ignore_ascii_case(keyword) => Ok(()),
        _ => Err(ParserError::ExpectedKeyword(
            token.line,
            token.col,
            keyword,
            token.sym.to_string(),
        )),
    }
}

fn expect_symbol(token: &Token<'_>, expect: Symbol) -> ParseResult<()> {
    if let Sym::Symbol(sym) = token.sym
        && sym == expect
    {
        return Ok(());
    }

    Err(ParserError::ExpectedSymbol(
        token.line,
        token.col,
        expect,
        token.sym.to_string(),
    ))
}

// Pratt parser binary operator binding power matching EventQL.g4 precedence.
// Unary prefix operators (`-`, `NOT`) use `PREFIX_BINDING_POWER` (60),
// and postfix operators (`.`, `[]`) bind tightest inside `parse_postfix`.
fn binding_pow(op: Operator) -> Option<(u64, u64)> {
    match op {
        Operator::Mul | Operator::Div | Operator::Mod => Some((50, 51)),
        Operator::Add | Operator::Sub => Some((40, 41)),
        Operator::As => Some((30, 31)),
        Operator::Lt | Operator::Lte | Operator::Gt | Operator::Gte => Some((20, 21)),
        Operator::Eq | Operator::Neq | Operator::Contains => Some((15, 16)),
        Operator::And => Some((10, 11)),
        Operator::Xor => Some((6, 7)),
        Operator::Or => Some((2, 3)),
        Operator::Not => None,
    }
}

/// Parse a complete sequence of tokens into a [`Query`] AST, requiring `EOF` after the query.
pub(crate) fn parse<'a>(arena: &'a mut Arena, input: &'a [Token<'a>]) -> ParseResult<Query<Raw>> {
    let mut parser = Parser::new(arena, input);
    let query = parser.parse_query()?;

    let trailing = parser.peek();
    if !matches!(trailing.sym, Sym::Eof) {
        return Err(ParserError::UnexpectedToken(
            trailing.line,
            trailing.col,
            trailing.sym.to_string(),
        ));
    }

    Ok(query)
}
