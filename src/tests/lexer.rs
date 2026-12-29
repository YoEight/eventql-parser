use crate::Session;

#[test]
fn test_lexer_all_kind() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(session.tokenize("foo != 123(]{.:"));
}

#[test]
fn test_lexer_negative_number() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(session.tokenize("-123.456"));
}

#[test]
fn test_lexer_comment() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(session.tokenize("// useless comment\n "));
}

#[test]
fn test_lexer_id_with_underscore() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(session.tokenize("event_type"));
}

#[test]
fn test_lexer_caret_returns_error_not_panic() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(session.tokenize("1 ^ 2"), @r#"
    Err:
      Lexer:
        InvalidSymbol:
          - 1
          - 3
    "#);
}

#[test]
fn test_lexer_strings_escapes_and_single_quotes() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(
        session.tokenize(r#""hello \"world\"\n\t\\" 'it\'s ok'"#),
        @r#"
    Ok:
      - sym:
          String: "hello \"world\"\n\t\\"
        line: 1
        col: 1
      - sym:
          String: "it's ok"
        line: 1
        col: 25
      - sym: Eof
        line: 1
        col: 35
    "#
    );
}

#[test]
fn test_lexer_invalid_string_escape_and_newline() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(session.tokenize(r#""bad \x escape""#), @r#"
    Err:
      Lexer:
        InvalidEscapeSequence:
          - 1
          - 6
    "#);

    insta::assert_yaml_snapshot!(session.tokenize("\"unterminated"), @r#"
    Err:
      Lexer: IncompleteInput
    "#);

    insta::assert_yaml_snapshot!(session.tokenize("\"line\nbreak\""), @r#"
    Err:
      Lexer:
        InvalidSymbol:
          - 1
          - 6
    "#);
}

#[test]
fn test_lexer_block_comments_modulo_unicode_and_large_ints() {
    let session = Session::builder().build();
    insta::assert_yaml_snapshot!(
        session.tokenize("/* header\n comment */ _id % 9007199254740993 /* inline */ über"),
        @r#"
    Ok:
      - sym:
          Id: _id
        line: 2
        col: 13
      - sym:
          Operator: Mod
        line: 2
        col: 17
      - sym:
          Int: 9007199254740993
        line: 2
        col: 19
      - sym:
          Id: über
        line: 2
        col: 49
      - sym: Eof
        line: 2
        col: 53
    "#
    );

    insta::assert_yaml_snapshot!(session.tokenize("/* unclosed"), @r#"
    Err:
      Lexer: IncompleteInput
    "#);

    insta::assert_yaml_snapshot!(session.tokenize("99999999999999999999999999"), @r#"
    Err:
      Lexer:
        InvalidNumber:
          - 1
          - 1
    "#);
}

#[test]
fn test_lexer_token_eq_and_i64_min_boundaries() {
    use crate::token::{Sym, Token};

    let session = Session::builder().build();
    let toks = session.tokenize("42").unwrap();
    assert_eq!(toks[0], Token::new(Sym::Int(42), 1, 1));

    assert!(session.tokenize("-9223372036854775808").is_ok());
    assert!(session.tokenize("9223372036854775808").is_err());
    assert!(session.tokenize("1 - 9223372036854775808").is_err());
    assert!(session.tokenize("e.and - 9223372036854775808").is_err());
    assert!(session.tokenize("e.top - 9223372036854775808").is_err());
    assert!(session.tokenize("-9223372036854775808.foo").is_err());
    assert!(session.tokenize("-9223372036854775808[0]").is_err());
}
