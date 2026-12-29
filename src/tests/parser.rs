use crate::Session;

#[test]
fn test_parse_from_events_nested_data() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/from_events_nested_data.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parse_from_events_using_subquery() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/from_events_using_subquery.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parse_from_events_where_subject_project_record_with_count() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!(
        "./resources/from_events_where_subject_project_record_with_count.eql"
    ));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parse_from_events_with_top_identity_projection() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!(
        "./resources/from_events_with_top_identity_projection.eql"
    ));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parse_from_events_with_type_to_project_record() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!(
        "./resources/from_events_with_type_to_project_record.eql"
    ));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parse_binary_op() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/parser_binary_op.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_unhinged_unary_op() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/parser_unhinged_unary_op.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_from_events_with_group_by_and_having() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!(
        "./resources/from_events_with_group_by_and_having.eql"
    ));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_from_events_with_distinct() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/from_events_with_distinct.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_valid_contains() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/valid_contains.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_valid_type_conversion() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/valid_type_conversion.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_invalid_type_conversion_expr() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/invalid_type_conversion_expr.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_with_comment() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/with_comment.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_order_by_no_ordering() {
    let mut session = Session::builder().build();
    let query = session.parse(include_str!("./resources/query_order_by_no_ordering.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| q.view(&session.arena)));
}

#[test]
fn test_parser_rejects_trailing_tokens_after_projection() {
    let mut session = Session::builder().build();
    let res = session.parse("FROM e IN events PROJECT INTO e WHERE e.id == \"1\"");
    insta::assert_yaml_snapshot!(res.map(|q| q.view(&session.arena)), @r#"
    Err:
      Parser:
        UnexpectedToken:
          - 1
          - 33
          - WHERE
    "#);
}

#[test]
fn test_parser_unary_and_binary_precedence() {
    let mut session = Session::builder().build();
    let query = session
        .parse(
            "FROM e IN events \
             WHERE NOT e.deleted AND e.active OR e.admin XOR e.guest \
             PROJECT INTO { a: -1 + 2, b: [1, 2, 3] CONTAINS 1 + 2, c: 1 + 2 AS STRING, d: e.x AS INT + 1 }",
        )
        .unwrap();

    insta::assert_yaml_snapshot!(query.view(&session.arena));
}

#[test]
fn test_parser_rejects_infix_not() {
    let mut session = Session::builder().build();
    let res = session.parse("FROM e IN events WHERE e.type NOT IN (\"a\") PROJECT INTO e");
    insta::assert_yaml_snapshot!(res.map(|q| q.view(&session.arena)), @r#"
    Err:
      Parser:
        ExpectedKeyword:
          - 1
          - 31
          - project
          - NOT
    "#);
}

#[test]
fn test_parser_pagination_order_group_null_indexing_and_unrestricted_idents() {
    let mut session = Session::builder().build();
    let query = session
        .parse(
            "FROM e IN events \
             WHERE e.predecessorhash == NULL \
             ORDER BY AVG(e.data.salary) DESC \
             GROUP BY e.data.department \
             SKIP 10 + 10 \
             TOP 5 * 2 \
             PROJECT INTO { as: (e).data.items[0].as, contains: e.data.contains % 2, from: NULL }",
        )
        .unwrap();

    assert!(query.order_by.is_some());
    assert!(query.group_by.is_some());
    assert!(query.skip.is_some());
    assert!(query.top.is_some());
}

#[test]
fn test_parser_empty_slice_missing_eof_and_recursion_limit() {
    use crate::error::ParserError;
    use crate::parser::Parser;
    use crate::token::{Sym, Token};

    let mut session = Session::builder().build();
    let empty: &[Token<'_>] = &[];
    let err = Parser::new(session.arena_mut(), empty)
        .parse_expr()
        .unwrap_err();
    assert_eq!(err, ParserError::UnexpectedEof);

    let single = [Token::new(Sym::Int(42), 1, 1)];
    let expr = Parser::new(session.arena_mut(), &single)
        .parse_expr()
        .unwrap();
    insta::assert_yaml_snapshot!(expr.view(session.arena()), @r#"
    attrs:
      pos:
        line: 1
        col: 1
    value:
      Int: 42
    "#);

    let deep = format!(
        "FROM e IN events WHERE {}true{} PROJECT INTO e",
        "(".repeat(300),
        ")".repeat(300)
    );
    let err = session.parse(&deep).unwrap_err();
    assert!(matches!(
        err,
        crate::error::Error::Parser(ParserError::RecursionLimitExceeded(_, _))
    ));
}

#[test]
fn test_parser_i64_min_no_unary_plus_parse_expr_eof_and_chain_limits() {
    use crate::Value;
    use crate::error::ParserError;
    use crate::parser::Parser;

    let mut session = Session::builder().build();

    let min_q = session
        .parse(
            "FROM e IN events WHERE e.x == -9223372036854775808 PROJECT INTO -9223372036854775808",
        )
        .unwrap();
    assert_eq!(
        session.arena().get_expr(min_q.projection).value,
        Value::Int(i64::MIN)
    );

    assert!(
        session
            .parse("FROM e IN events WHERE +1 == 1 PROJECT INTO e")
            .is_err()
    );

    let trailing_toks = session.tokenize("1 + 2 ) trailing").unwrap();
    let mut parser = Parser::new(session.arena_mut(), &trailing_toks);
    assert!(!parser.is_eof());
    assert!(matches!(
        parser.parse_expr(),
        Err(ParserError::UnexpectedToken(_, _, _))
    ));

    let valid_toks = session.tokenize("1 + 2").unwrap();
    let mut parser2 = Parser::new(session.arena_mut(), &valid_toks);
    assert!(parser2.parse_expr().is_ok());
    assert!(parser2.is_eof());

    let deep_postfix = format!("FROM e IN events PROJECT INTO [e{}]", ".a".repeat(10_000));
    assert!(matches!(
        session.parse(&deep_postfix),
        Err(crate::error::Error::Parser(
            ParserError::RecursionLimitExceeded(_, _)
        ))
    ));

    let deep_binary = format!(
        "FROM e IN events PROJECT INTO ({}1).a",
        "1 + ".repeat(10_000)
    );
    assert!(matches!(
        session.parse(&deep_binary),
        Err(crate::error::Error::Parser(
            ParserError::RecursionLimitExceeded(_, _)
        ))
    ));
}

#[test]
fn test_parser_as_reserved_keyword_and_keyword_literal_tokens() {
    use crate::Value;
    use crate::error::{Error, ParserError};
    use crate::parser::Parser;
    use crate::token::{Sym, Token};

    let mut session = Session::builder().build();

    let err = session
        .parse("FROM e IN events WHERE e.x AS PROJECT INTO e")
        .unwrap_err();
    assert_eq!(err, Error::Parser(ParserError::ExpectedType(1, 31)));

    for (kw, expected) in [
        ("TRUE", Value::Bool(true)),
        ("FALSE", Value::Bool(false)),
        ("NULL", Value::Null),
    ] {
        let toks = [Token::new(Sym::Keyword(kw), 1, 1)];
        let expr = Parser::new(session.arena_mut(), &toks)
            .parse_expr()
            .unwrap();
        assert_eq!(session.arena().get_expr(expr).value, expected);
    }

    // Grouped postfix/binary chains must accumulate true AST height rather than resetting per `(`.
    let mut nested_postfix = "e".to_owned();
    for _ in 0..8 {
        nested_postfix = format!("({nested_postfix}{})", ".a".repeat(250));
    }
    let sql_postfix = format!("FROM e IN events PROJECT INTO {nested_postfix}");
    assert!(matches!(
        session.parse(&sql_postfix),
        Err(Error::Parser(ParserError::RecursionLimitExceeded(_, _)))
    ));

    let mut nested_binary = "1".to_owned();
    for _ in 0..8 {
        nested_binary = format!("({nested_binary}{})", " + 1".repeat(250));
    }
    let sql_binary = format!("FROM e IN events PROJECT INTO {{ x: {nested_binary} }}");
    assert!(matches!(
        session.parse(&sql_binary),
        Err(Error::Parser(ParserError::RecursionLimitExceeded(_, _)))
    ));
}
