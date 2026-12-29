//! Error types for lexical analysis, parsing, and static analysis.
//!
//! This module defines the error types that can occur during tokenization,
//! parsing, and type checking of EventQL queries. All errors include position
//! information (line and column numbers) to help diagnose issues in query strings.

use crate::token::Symbol;
use serde::Serialize;
use thiserror::Error;

/// Top-level error type for the EventQL parser.
///
/// This enum wraps lexer, parser, and static analysis errors, providing a unified
/// error type for the entire parsing pipeline.
#[derive(Debug, PartialEq, Eq, Error, Serialize)]
pub enum Error {
    /// Error during lexical analysis (tokenization).
    #[error(transparent)]
    Lexer(LexerError),

    /// Error during syntactic analysis (parsing).
    #[error(transparent)]
    Parser(ParserError),

    /// Error during static analysis.
    #[error(transparent)]
    Analysis(AnalysisError),
}

/// Errors that can occur during lexical analysis.
///
/// These errors are produced by the tokenizer when the input string
/// contains invalid characters, malformed literals, or ends unexpectedly.
#[derive(Debug, PartialEq, Eq, Error, Serialize)]
pub enum LexerError {
    /// The input ended unexpectedly while parsing a token (such as an unclosed string or block comment).
    #[error("unexpected end of input")]
    IncompleteInput,

    /// An invalid character was encountered at the specified `(line, column)` position.
    #[error("{0}:{1}: invalid character")]
    InvalidSymbol(u32, u32),

    /// A numeric literal overflowed or could not be parsed at `(line, column)`.
    #[error("{0}:{1}: invalid numeric literal")]
    InvalidNumber(u32, u32),

    /// An unknown string escape sequence was encountered at `(line, column)`.
    #[error("{0}:{1}: invalid escape sequence")]
    InvalidEscapeSequence(u32, u32),
}

/// Errors that can occur during syntactic analysis.
///
/// These errors are produced by the parser when the token sequence
/// does not match the expected grammar of EventQL.
#[derive(Debug, PartialEq, Eq, Error, Serialize)]
pub enum ParserError {
    /// Expected an identifier but found something else.
    ///
    /// Fields: `(line, column, found_token)`
    #[error("{0}:{1}: expected identifier but got {2}")]
    ExpectedIdent(u32, u32, String),

    /// The query is missing a required FROM statement.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: missing FROM statement")]
    MissingFromStatement(u32, u32),

    /// Expected a specific keyword but found something else.
    ///
    /// Fields: `(line, column, expected_keyword, found_token)`
    #[error("{0}:{1}: expected keyword {2} but got {3}")]
    ExpectedKeyword(u32, u32, &'static str, String),

    /// Expected a specific symbol but found something else.
    ///
    /// Fields: `(line, column, expected_symbol, found_token)`
    #[error("{0}:{1}: expected {2} but got {3}")]
    ExpectedSymbol(u32, u32, Symbol, String),

    /// An unexpected token was encountered.
    ///
    /// Fields: `(line, column, found_token)`
    #[error("{0}:{1}: unexpected token {2}")]
    UnexpectedToken(u32, u32, String),

    /// Expected a type name on the right-hand side of `AS`.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: expected a type")]
    ExpectedType(u32, u32),

    /// Expression or subquery nesting exceeded the maximum allowed recursion depth.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: maximum nesting depth exceeded")]
    RecursionLimitExceeded(u32, u32),

    /// The input ended unexpectedly while parsing.
    #[error("unexpected end of file")]
    UnexpectedEof,
}

/// Errors that can occur during static analysis.
///
/// These errors are produced by the type checker when it encounters
/// type mismatches, undeclared variables, or other semantic issues
/// in the query.
#[derive(Debug, PartialEq, Eq, Error, Serialize)]
pub enum AnalysisError {
    /// A binding with the same name already exists in the current scope.
    ///
    /// Fields: `(line, column, binding_name)`
    #[error("{0}:{1}: binding '{2}' already exists")]
    BindingAlreadyExists(u32, u32, String),

    /// A variable was referenced but not declared in any accessible scope.
    ///
    /// Fields: `(line, column, variable_name)`
    #[error("{0}:{1}: variable '{2}' is undeclared")]
    VariableUndeclared(u32, u32, String),

    /// A type mismatch occurred between expected and actual types.
    ///
    /// Fields: `(line, column, expected_type, actual_type)`
    #[error("{0}:{1}: type mismatch: expected {2} but got {3} ")]
    TypeMismatch(u32, u32, String, String),

    /// A record field was accessed but doesn't exist in the record type.
    ///
    /// Fields: `(line, column, field_name)`
    #[error("{0}:{1}: record field '{2}' is undeclared ")]
    FieldUndeclared(u32, u32, String),

    /// A record literal defines the same field name more than once.
    ///
    /// Fields: `(line, column, field_name)`
    #[error("{0}:{1}: duplicate record field '{2}'")]
    DuplicateField(u32, u32, String),

    /// A function was called but is not declared in the scope.
    ///
    /// Fields: `(line, column, function_name)`
    #[error("{0}:{1}: function '{2}' is undeclared ")]
    FuncUndeclared(u32, u32, String),

    /// Expected a record type but found a different type.
    ///
    /// Fields: `(line, column, actual_type)`
    #[error("{0}:{1}: expected record but got {2}")]
    ExpectRecord(u32, u32, String),

    /// Expected a record or sourced-property but found a different type.
    ///
    /// Fields: `(line, column, actual_type)`
    #[error("{0}:{1}: expected a record or a sourced-property but got {2}")]
    ExpectRecordOrSourcedProperty(u32, u32, String),

    /// Expected an array type but found a different type.
    ///
    /// Fields: `(line, column, actual_type)`
    #[error("{0}:{1}: expected an array but got {2}")]
    ExpectArray(u32, u32, String),

    /// Expected a field literal but found a different expression.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: expected a field")]
    ExpectFieldLiteral(u32, u32),

    /// Expected a record literal but found a different expression.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: expected a record")]
    ExpectRecordLiteral(u32, u32),

    /// When a type is not supported by EventQL.
    #[error("{0}:{1}: unknown type '{2}'")]
    UnknownType(u32, u32, String),

    /// A function was called with the wrong number of arguments.
    ///
    /// Fields: `(line, column, function_name)`
    #[error("{0}:{1}: incorrect number of arguments supplied to function '{2}'")]
    FunWrongArgumentCount(u32, u32, String),

    /// An aggregate function was used outside of an allowed clause.
    ///
    /// Fields: `(line, column, function_name)`
    #[error("{0}:{1}: aggregate function '{2}' can only be used in a PROJECT INTO clause")]
    WrongAggFunUsage(u32, u32, String),

    /// An aggregate function was used together with source-bound fields.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: aggregate functions cannot be used with source-bound fields")]
    UnallowedAggFuncUsageWithSrcField(u32, u32),

    /// An empty record literal was used in a context where it is not allowed.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: unexpected empty record")]
    EmptyRecord(u32, u32),

    /// An aggregate function was called with an argument that is not a source-bound field.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: aggregate functions arguments must be source-bound fields")]
    ExpectSourceBoundProperty(u32, u32),

    /// A constant expression is used in PROJECT INTO clause.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: constant expressions are forbidden in PROJECT INTO clause")]
    ConstantExprInProjectIntoClause(u32, u32),

    /// Expect an aggregate expression at this position in the query.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: expect aggregate expression")]
    ExpectAggExpr(u32, u32),

    /// Expression or subquery nesting exceeded the maximum allowed recursion depth.
    ///
    /// Fields: `(line, column)`
    #[error("{0}:{1}: maximum nesting depth exceeded")]
    RecursionLimitExceeded(u32, u32),
}

impl From<LexerError> for Error {
    fn from(value: LexerError) -> Self {
        Self::Lexer(value)
    }
}

impl From<ParserError> for Error {
    fn from(value: ParserError) -> Self {
        Self::Parser(value)
    }
}

impl From<AnalysisError> for Error {
    fn from(value: AnalysisError) -> Self {
        Self::Analysis(value)
    }
}
