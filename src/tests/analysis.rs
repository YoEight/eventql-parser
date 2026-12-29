use crate::typing::analysis::AnalysisContext;
use crate::{Session, Type, parser::Parser};

#[test]
fn test_infer_wrong_where_clause_1() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/infer_wrong_where_clause_1.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_infer_wrong_where_clause_2() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/infer_wrong_where_clause_2.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_rename_duplicate_variable_names() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/rename_duplicate_variable_names.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_rename_non_existing_variable() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/rename_non_existing_variable.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_rename_subquery() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/rename_subquery.eql"));

    insta::with_settings!({sort_maps => true}, {
        insta::assert_yaml_snapshot!(query.and_then(|q| {
            session
                .run_static_analysis(q)
                .map(|q| q.view(&session.arena))
        }));
    });
}

#[test]
fn test_analyze_valid_contains() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/valid_contains.eql"));

    insta::with_settings!({sort_maps => true}, {
        insta::assert_yaml_snapshot!(query.and_then(|q| {
            session
                .run_static_analysis(q)
                .map(|q| q.view(&session.arena))
        }));
    })
}

#[test]
fn test_analyze_invalid_type_contains() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/invalid_type_contains.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_valid_type_conversion() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/valid_type_conversion.eql"));
    insta::assert_yaml_snapshot!(query.map(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_valid_type_conversion_weird_case() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/valid_type_conversion-weird-case.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_unknown_type_conversion() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse("FROM e IN events PROJECT INTO { value: e.data.value AS Foobar }");

    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }), @r###"
    Err:
      Analysis:
        UnknownType:
          - 1
          - 56
          - Foobar
    "###);
}

#[test]
fn test_analyze_prevent_using_aggregate_with_source_based_props() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/aggregate_with_sourced_bases_props.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_valid_agg_usage() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/valid_agg_usage.eql"));

    insta::with_settings!({sort_maps => true}, {
        insta::assert_yaml_snapshot!(query.and_then(|q| {
            session
                .run_static_analysis(q)
                .map(|q| q.view(&session.arena))
        }));
    });
}

#[test]
fn test_analyze_reject_agg_in_predicate() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/reject_agg_in_predicate.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_agg_must_use_source_bound() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/agg_must_use_source_bound.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_optional_param_func() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/optional_param_func.eql"));

    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_typecheck_datetime_contravariance_1() {
    let mut session = Session::builder().use_stdlib().build();
    let tokens = session.tokenize("e.time").unwrap();
    let expr = Parser::new(&mut session.arena, tokens.as_slice())
        .parse_expr()
        .unwrap();

    let event_type = session.options.default_event_type;
    let mut analysis = session.analysis();

    analysis.test_declare("e", event_type);

    // `e.time` is a `Type::DateTime` but it will typecheck if a `Type::Date` is expected
    insta::assert_yaml_snapshot!(analysis.analyze_expr(
        &mut AnalysisContext::default(),
        expr,
        Type::Date
    ));
}

#[test]
fn test_typecheck_datetime_contravariance_2() {
    let mut session = Session::builder().use_stdlib().build();
    let tokens = session.tokenize("NOW()").unwrap();
    let expr = Parser::new(&mut session.arena, tokens.as_slice())
        .parse_expr()
        .unwrap();

    let mut analysis = session.analysis();

    // `NOW()` is a `Type::DateTime` but it will typecheck if a `Type::Time` is expected
    insta::assert_yaml_snapshot!(analysis.analyze_expr(
        &mut AnalysisContext::default(),
        expr,
        Type::Time
    ));
}

#[test]
fn test_typecheck_datetime_contravariance_3() {
    let mut session = Session::builder().use_stdlib().build();
    let tokens = session.tokenize("YEAR(NOW())").unwrap();
    let expr = Parser::new(&mut session.arena, tokens.as_slice())
        .parse_expr()
        .unwrap();

    let mut analysis = session.analysis();

    insta::assert_yaml_snapshot!(analysis.analyze_expr(
        &mut AnalysisContext::default(),
        expr,
        Type::Number
    ));
}

#[test]
fn test_typecheck_datetime_contravariance_4() {
    let mut session = Session::builder().use_stdlib().build();
    let tokens = session.tokenize("HOUR(NOW())").unwrap();
    let expr = Parser::new(&mut session.arena, tokens.as_slice())
        .parse_expr()
        .unwrap();

    let mut analysis = session.analysis();

    insta::assert_yaml_snapshot!(analysis.analyze_expr(
        &mut AnalysisContext::default(),
        expr,
        Type::Number
    ));
}

#[test]
fn test_analyze_allow_regular_property_project_into() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/allow_regular_property_project_into.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_undeclared_variable_in_project_into_clause() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/undeclared_variable_in_project_into_clause.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_lowercase_function() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/lowercase_function.eql"));

    insta::with_settings!({sort_maps => true}, {
        insta::assert_yaml_snapshot!(query.and_then(|q| {
            session
                .run_static_analysis(q)
                .map(|q| q.view(&session.arena))
        }));
    });
}

#[test]
fn test_analyze_project_agg_value() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/project_agg_value.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_reject_constant_expr_in_project_into_clause() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/reject_constant_expr.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_allow_constant_agg_func() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/allow_constant_agg_func.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_reject_group_by_with_order_by_no_agg() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/reject_group_by_with_order_by_no_agg.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_accept_group_by_with_order_by_with_agg() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/accept_group_by_with_order_by_with_agg.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_reject_group_by_no_agg() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/reject_group_by_no_agg.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_reject_group_by_no_agg_in_rec() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!(
        "./resources/reject_group_by_no_agg_in_rec.eql"
    ));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_analyze_accept_group_by_with_agg_rec() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/accept_group_by_with_agg_rec.eql"));

    insta::with_settings!({sort_maps => true}, {
        insta::assert_yaml_snapshot!(query.and_then(|q| {
            session
                .run_static_analysis(q)
                .map(|q| q.view(&session.arena))
        }));
    });
}

#[test]
fn test_reject_invalid_having_clause() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/reject_invalid_having_clause.eql"));
    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_accept_valid_having_clause() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/valid_having_clause.eql"));

    insta::with_settings!({sort_maps => true}, {
        insta::assert_yaml_snapshot!(query.and_then(|q| {
            session
                .run_static_analysis(q)
                .map(|q| q.view(&session.arena))
        }));
    });
}

#[test]
fn test_ids_in_order_by_should_pass() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/ids_in_order_by_should_pass.eql"));

    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_ids_in_group_by_should_pass() {
    let mut session = Session::builder().use_stdlib().build();
    let query = session.parse(include_str!("./resources/ids_in_group_by_should_pass.eql"));

    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_project_event_decls() {
    let mut builder = Session::builder().use_stdlib();

    builder
        .declare_type()
        .define_record()
        .prop("id", Type::String)
        .prop("name", Type::String)
        .prop("version", Type::String)
        .prop("summary", Type::String)
        .prop("schema", Type::Unspecified)
        .for_data_source("command_decls");

    let mut session = builder.build();

    let query = session.parse(include_str!("./resources/project_event_decls.eql"));

    insta::assert_yaml_snapshot!(query.and_then(|q| {
        session
            .run_static_analysis(q)
            .map(|q| q.view(&session.arena))
    }));
}

#[test]
fn test_not_in_subquery_and_projection_does_not_panic() {
    let mut session = Session::builder().use_stdlib().build();

    let valid = session
        .parse("FROM x IN (FROM e IN events PROJECT INTO { ok: NOT (e.id == \"1\") }) WHERE x.ok == true PROJECT INTO x")
        .and_then(|q| session.run_static_analysis(q));
    assert!(valid.is_ok());

    let invalid_proj = session
        .parse("FROM e IN events PROJECT INTO NOT true")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(invalid_proj.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        ExpectRecordOrSourcedProperty:
          - 1
          - 31
          - Bool
    "#);

    let mismatch = session
        .parse("FROM e IN events WHERE 1 == [NOT true] PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(mismatch.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        TypeMismatch:
          - 1
          - 29
          - Number
          - "[]Bool"
    "#);
}

#[test]
fn test_empty_array_and_record_in_projected_func_do_not_panic() {
    let mut session = Session::builder().use_stdlib().build();

    let empty_arr = session
        .parse("FROM e IN events PROJECT INTO IF(true, [], [])")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(empty_arr.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        ConstantExprInProjectIntoClause:
          - 1
          - 34
    "#);

    let empty_rec = session
        .parse("FROM e IN events PROJECT INTO IF(true, {}, {})")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(empty_rec.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        ConstantExprInProjectIntoClause:
          - 1
          - 34
    "#);
}

#[test]
fn test_deep_access_chain_returns_recursion_error_not_u8_overflow() {
    let mut session = Session::builder().use_stdlib().build();

    let ok_chain = format!("e.data.{}", vec!["a"; 50].join("."));
    let ok_sql = format!("FROM e IN events WHERE {ok_chain} == 1 PROJECT INTO e");
    let ok_res = session
        .parse(&ok_sql)
        .and_then(|q| session.run_static_analysis(q));
    assert!(ok_res.is_ok());

    let type_deep_chain = format!("e.data.{}", vec!["a"; 80].join("."));
    let type_deep_sql = format!("FROM e IN events WHERE {type_deep_chain} == 1 PROJECT INTO e");
    let type_deep_res = session
        .parse(&type_deep_sql)
        .and_then(|q| session.run_static_analysis(q));
    assert!(matches!(
        type_deep_res,
        Err(crate::error::Error::Analysis(
            crate::error::AnalysisError::RecursionLimitExceeded(_, _)
        ))
    ));

    let deep_chain = format!("e.data.{}", vec!["a"; 300].join("."));
    let deep_sql = format!("FROM e IN events WHERE {deep_chain} == 1 PROJECT INTO e");
    let res = session
        .parse(&deep_sql)
        .and_then(|q| session.run_static_analysis(q));
    assert!(matches!(
        res,
        Err(crate::error::Error::Parser(
            crate::error::ParserError::RecursionLimitExceeded(_, _)
        ))
    ));
}

#[test]
fn test_self_comparison_and_stdlib_function_comparison_do_not_corrupt_session() {
    let mut session = Session::builder().use_stdlib().build();

    let self_eq = session
        .parse("FROM e IN events WHERE e == e PROJECT INTO { id: e.id }")
        .and_then(|q| session.run_static_analysis(q));
    assert!(self_eq.is_ok());

    let fn_cmp1 = session
        .parse("FROM e IN events WHERE abs == ceil PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    assert!(fn_cmp1.is_err());

    let fn_cmp2 = session
        .parse("FROM e IN events WHERE unique == sum PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    assert!(fn_cmp2.is_err());

    let valid_after = session
        .parse("FROM e IN events GROUP BY e.type PROJECT INTO { t: UNIQUE(e.type), s: SUM(e.data.v), a: ABS(-5) }")
        .and_then(|q| session.run_static_analysis(q));
    assert!(valid_after.is_ok());
}

#[test]
fn test_nested_record_schema_deep_cloned_across_queries() {
    let mut builder = Session::builder().use_stdlib();
    let (nested_rec, _) = builder
        .declare_type()
        .define_record()
        .prop("flex", Type::Unspecified)
        .build();
    builder
        .declare_type()
        .define_record()
        .prop("meta", nested_rec)
        .for_data_source("custom");
    let mut session = builder.build();

    let q1 = session
        .parse("FROM c IN custom WHERE c.meta.flex == 42 PROJECT INTO c")
        .and_then(|q| session.run_static_analysis(q));
    assert!(q1.is_ok());

    let q2 = session
        .parse("FROM c IN custom WHERE c.meta.flex == \"text\" PROJECT INTO c")
        .and_then(|q| session.run_static_analysis(q));
    assert!(q2.is_ok());
}

#[test]
fn test_datetime_coercion_does_not_demote_field_in_place() {
    let mut session = Session::builder().use_stdlib().build();
    let res = session
        .parse("FROM e IN events WHERE YEAR(e.time) == 2026 AND HOUR(e.time) == 12 PROJECT INTO { t: e.time }")
        .and_then(|q| session.run_static_analysis(q));

    insta::assert_yaml_snapshot!(res.map(|q| q.view(&session.arena).meta), @r#"
    Ok:
      project:
        Record:
          t: DateTime
      aggregate: false
    "#);
}

#[test]
fn test_as_cast_analyzes_lhs_and_checks_expected_type() {
    let mut session = Session::builder().use_stdlib().build();

    let bad_lhs = session
        .parse("FROM e IN events WHERE missing_var AS BOOLEAN PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(bad_lhs.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        VariableUndeclared:
          - 1
          - 24
          - missing_var
    "#);

    let agg_in_lhs = session
        .parse("FROM e IN events WHERE COUNT() AS BOOLEAN PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(agg_in_lhs.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        WrongAggFunUsage:
          - 1
          - 24
          - count
    "#);

    let bad_expect = session
        .parse("FROM e IN events WHERE e.id AS INT PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(bad_expect.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        TypeMismatch:
          - 1
          - 24
          - Bool
          - Number
    "#);
}

#[test]
fn test_subquery_scope_stack_and_projection_types_preserved() {
    let mut session = Session::builder().use_stdlib().build();

    let nested = session
        .parse(
            "FROM a IN events \
             FROM b IN (FROM c IN (FROM d IN events PROJECT INTO { id: d.id }) PROJECT INTO c) \
             WHERE a.id == b.id \
             PROJECT INTO { a_id: a.id, b_id: b.id }",
        )
        .and_then(|q| session.run_static_analysis(q));
    assert!(nested.is_ok());

    let typed_mismatch = session
        .parse("FROM sub IN (FROM e IN events PROJECT INTO { id: e.id }) WHERE sub.id == 123 PROJECT INTO sub")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(typed_mismatch.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        TypeMismatch:
          - 1
          - 74
          - String
          - Number
    "#);

    let agg_sub = session
        .parse("FROM sub IN (FROM e IN events PROJECT INTO { total: COUNT() }) WHERE sub.total > 5 PROJECT INTO sub")
        .and_then(|q| session.run_static_analysis(q));
    assert!(agg_sub.is_ok());
}

#[test]
fn test_having_rejects_unaggregated_access_and_stdlib_pi_instr_work() {
    let mut session = Session::builder().use_stdlib().build();

    let bad_having = session
        .parse("FROM e IN events GROUP BY e.data.dept HAVING AVG(e.data.salary) > e.data.salary PROJECT INTO AVG((e.data.salary))")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(bad_having.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        UnallowedAggFuncUsageWithSrcField:
          - 1
          - 67
    "#);

    let stdlib_ok = session
        .parse("FROM e IN events WHERE INSTR(e.source, \"http\") > 0 AND e.data.angle < PI() PROJECT INTO AVG((e.data.angle))")
        .and_then(|q| session.run_static_analysis(q));
    assert!(stdlib_ok.is_ok());
}

#[test]
fn test_duplicate_record_fields_array_backprop_indexing_null_and_limits() {
    let mut session = Session::builder().use_stdlib().build();

    let dup = session
        .parse("FROM e IN events PROJECT INTO { a: e.id, a: e.source }")
        .and_then(|q| session.run_static_analysis(q));
    insta::assert_yaml_snapshot!(dup.map(|q| q.view(&session.arena)), @r#"
    Err:
      Analysis:
        DuplicateField:
          - 1
          - 42
          - a
    "#);

    let backprop = session
        .parse("FROM e IN events WHERE [e.data.x, 1] CONTAINS 1 AND e.data.x == \"bad\" PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    assert!(matches!(
        backprop,
        Err(crate::error::Error::Analysis(
            crate::error::AnalysisError::TypeMismatch(_, _, _, _)
        ))
    ));

    let bad_rel = session
        .parse("FROM e IN events WHERE { a: 1 } < { a: 2 } PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    assert!(bad_rel.is_err());

    let bad_top = session
        .parse("FROM e IN events TOP \"ten\" PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q));
    assert!(bad_top.is_err());

    let idx_and_null = session
        .parse("FROM e IN events WHERE e.predecessorhash == NULL AND e.data.items[0].price > 10 SKIP 5 TOP 10 PROJECT INTO e")
        .and_then(|q| session.run_static_analysis(q))
        .unwrap();
    insta::with_settings!({sort_maps => true}, {
        insta::assert_yaml_snapshot!(idx_and_null.view(&session.arena).meta, @r#"
        project:
          Record:
            data:
              Record:
                items:
                  Array:
                    Record:
                      price: Number
            datacontenttype: String
            hash: String
            id: String
            predecessorhash: String
            signature: String
            source: String
            specversion: String
            subject: Subject
            time: DateTime
            traceparent: String
            tracestate: String
            type: String
        aggregate: false
        "#);
    });
}

#[test]
fn test_arena_str_ref_scope_lookup_and_free_space_reclamation() {
    let mut session = Session::builder().use_stdlib().build();

    let count_ref = session
        .arena()
        .str_ref_no_case("COUNT")
        .expect("count in baseline");
    assert!(session.global_scope().get(count_ref).is_some());

    let typed = session
        .parse("FROM Evt IN events WHERE Evt.type != \"COUNT\" PROJECT INTO { evt: Evt.id, Foo: Evt.source }")
        .and_then(|q| session.run_static_analysis(q))
        .unwrap();

    let evt_ref = session
        .arena()
        .str_ref_no_case("evt")
        .expect("evt binding interned");
    assert!(typed.meta.scope.get(evt_ref).is_some());
    assert_eq!(session.arena().str_ref_no_case("COUNT"), Some(count_ref));

    let rec = typed.meta.project.as_record_or_panic();
    let foo_exact = session.arena().str_ref("Foo").expect("Foo field interned");
    assert!(session.arena().get_type_rec(rec).contains_key(&foo_exact));
    assert!(session.arena().str_ref("foo").is_none());

    session.free_space();
    assert!(session.arena().str_ref_no_case("evt").is_none());
    assert!(session.arena().str_ref("Foo").is_none());
    assert_eq!(session.arena().str_ref_no_case("count"), Some(count_ref));

    let typed2 = session
        .parse("FROM other IN events PROJECT INTO { id: other.id }")
        .and_then(|q| session.run_static_analysis(q));
    assert!(typed2.is_ok());
}

#[test]
#[should_panic(expected = "stale StrRef from a freed arena generation")]
fn test_stale_str_ref_after_free_space_panics_cleanly_instead_of_aliasing() {
    let mut session = Session::builder().use_stdlib().build();
    let _ = session
        .parse("FROM first_var IN events PROJECT INTO first_var")
        .unwrap();
    let stale_ref = session.arena().str_ref_no_case("first_var").unwrap();

    session.free_space();
    let _ = session
        .parse("FROM second_var IN events PROJECT INTO second_var")
        .unwrap();

    let _ = session.arena().get_str(stale_ref);
}

#[test]
fn test_string_and_type_arenas_handle_hash_collisions_without_aliasing() {
    use crate::arena::{StringArena, TypeArena};
    use std::hash::{BuildHasher, Hasher};

    #[derive(Default)]
    struct ConstantHasher;

    impl Hasher for ConstantHasher {
        fn finish(&self) -> u64 {
            0xDEAD_BEEF
        }

        fn write(&mut self, _bytes: &[u8]) {}
    }

    impl BuildHasher for ConstantHasher {
        type Hasher = ConstantHasher;

        fn build_hasher(&self) -> Self::Hasher {
            ConstantHasher
        }
    }

    let mut strings: StringArena<ConstantHasher> = StringArena::default();
    let r_alpha = strings.alloc("alpha");
    let r_beta = strings.alloc("beta");
    let r_alpha_upper_exact = strings.alloc("ALPHA");
    let r_alpha_nocase_1 = strings.alloc_no_case("alpha");
    let r_alpha_nocase_2 = strings.alloc_no_case("ALPHA");
    let r_gamma_nocase = strings.alloc_no_case("gamma");

    assert_ne!(r_alpha, r_beta);
    assert_ne!(r_alpha, r_alpha_upper_exact);
    assert_ne!(r_alpha, r_alpha_nocase_1);
    assert_eq!(r_alpha_nocase_1, r_alpha_nocase_2);
    assert_ne!(r_alpha_nocase_1, r_gamma_nocase);
    assert_eq!(strings.get(r_alpha), "alpha");
    assert_eq!(strings.get(r_beta), "beta");
    assert_eq!(strings.get(r_alpha_upper_exact), "ALPHA");
    assert_eq!(strings.get(r_gamma_nocase), "gamma");
    assert_eq!(strings.str_ref("beta"), Some(r_beta));
    assert_eq!(strings.str_ref("gamma"), None);
    assert_eq!(strings.str_ref_no_case("GAMMA"), Some(r_gamma_nocase));

    let mut types: TypeArena<ConstantHasher> = TypeArena::default();
    let a1 = types.alloc_args(&[Type::Number]);
    let a2 = types.alloc_args(&[Type::String]);
    let a1_dup = types.alloc_args(&[Type::Number]);

    assert_ne!(a1, a2);
    assert_eq!(a1, a1_dup);
    assert_eq!(types.get_args(a1), &[Type::Number]);
    assert_eq!(types.get_args(a2), &[Type::String]);
}

#[test]
fn test_func_record_params_and_returns_do_not_corrupt_baseline() {
    let mut builder = Session::builder().use_stdlib();
    let (rec, _) = builder
        .declare_type()
        .define_record()
        .prop("payload", Type::Unspecified)
        .build();
    builder.declare_func("inspect", &[rec], Type::Bool);
    builder.declare_func("produce", &[], rec);
    let mut session = builder.build();

    assert!(
        session
            .parse("FROM e IN events WHERE inspect({ payload: 42 }) AND produce().payload == 42 PROJECT INTO e")
            .and_then(|q| session.run_static_analysis(q))
            .is_ok()
    );
    session.free_space();

    assert!(
        session
            .parse("FROM e IN events WHERE inspect({ payload: \"hello\" }) AND produce().payload == \"hello\" PROJECT INTO e")
            .and_then(|q| session.run_static_analysis(q))
            .is_ok()
    );
}

#[test]
fn test_composite_backprop_bare_funcs_null_soundness_and_open_records() {
    let mut session = Session::builder().use_stdlib().build();

    for bad_query in [
        "FROM e IN events WHERE [e.data.x] == [1] AND e.data.x == \"bad\" PROJECT INTO e",
        "FROM e IN events WHERE { a: e.data.x } == { a: 1 } AND e.data.x == \"bad\" PROJECT INTO e",
        "FROM e IN events WHERE [{ a: e.data.x }, { a: 1 }] CONTAINS { a: 1 } AND e.data.x == \"bad\" PROJECT INTO e",
        "FROM e IN events WHERE [[e.data.x], [1]] CONTAINS [1] AND e.data.x == \"bad\" PROJECT INTO e",
        "FROM e IN events WHERE [[e.data.x]] CONTAINS [1] AND e.data.x == \"bad\" PROJECT INTO e",
        "FROM e IN events GROUP BY abs PROJECT INTO COUNT()",
        "FROM e IN events ORDER BY count PROJECT INTO e",
        "FROM e IN events PROJECT INTO { fn_val: abs, id: e.id }",
        "FROM e IN events WHERE (abs AS BOOLEAN) PROJECT INTO e",
        "FROM e IN events WHERE [abs] == [ceil] PROJECT INTO e",
        "FROM e IN events GROUP BY e.data.dept PROJECT INTO RAND()",
        "FROM e IN events GROUP BY e.data.dept PROJECT INTO LOWER(\"abc\")",
        "FROM e IN events GROUP BY e.data.dept PROJECT INTO { a: 1 }",
        "FROM e IN events GROUP BY { a: 1 }.a PROJECT INTO COUNT()",
        "FROM e IN events ORDER BY { a: RAND() }.a PROJECT INTO e",
        "FROM e IN events ORDER BY e PROJECT INTO e",
        "FROM e IN events WHERE e.data.tags CONTAINS \"x\" ORDER BY e.data.tags PROJECT INTO e",
        "FROM e IN events WHERE e.data.flag == true ORDER BY e.data.flag PROJECT INTO e",
        "FROM e IN events ORDER BY e.data.price PROJECT INTO COUNT()",
        "FROM e IN events WHERE (NULL).foo == 1 PROJECT INTO e",
        "FROM e IN events WHERE (NULL)[0] == 1 PROJECT INTO e",
        "FROM e IN events WHERE NULL CONTAINS 1 PROJECT INTO e",
        "FROM e IN events WHERE NULL PROJECT INTO e",
        "FROM e IN events WHERE NOT NULL PROJECT INTO e",
        "FROM e IN events WHERE NULL + 1 == 2 PROJECT INTO e",
        "FROM e IN events WHERE -NULL == 0 PROJECT INTO e",
        "FROM e IN events WHERE NULL < 5 PROJECT INTO e",
        "FROM e IN events SKIP NULL PROJECT INTO e",
        "FROM e IN events TOP NULL PROJECT INTO e",
        "FROM e IN events SKIP e.data.offset PROJECT INTO e",
        "FROM e IN events TOP e.data.limit PROJECT INTO e",
    ] {
        let res = session
            .parse(bad_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(res.is_err(), "expected error for query: {bad_query}");
    }

    for good_query in [
        "FROM e IN events WHERE e.data.x != NULL AND e.data.x > 10 PROJECT INTO e",
        "FROM e IN events PROJECT INTO { n: COUNT(STARTSWITH(e.subject, \"/books\")), s: SUM(ABS(e.data.delta)), v: SUM([10, 20, 30][e.data.tier]), c: COUNT([e.type, \"other\"] CONTAINS \"admin\") }",
        "FROM e IN events GROUP BY e.type PROJECT INTO { u: UNIQUE([e.type]) }",
        "FROM e IN events WHERE e.data == { a: 1, b: \"two\" } AND e.data.a == 1 PROJECT INTO e",
        "FROM e IN events WHERE e.data.a == 1 AND e.data == { a: 1, b: \"two\" } PROJECT INTO e",
    ] {
        let res = session
            .parse(good_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(
            res.is_ok(),
            "expected ok for query: {good_query}, got: {res:?}"
        );
    }
}

#[test]
fn test_order_by_refreshes_projection_and_display_type_is_deterministic() {
    let mut session = Session::builder().use_stdlib().build();

    let typed = session
        .parse("FROM e IN events ORDER BY e.data.price PROJECT INTO e.data")
        .and_then(|q| session.run_static_analysis(q))
        .unwrap();
    assert_eq!(session.display_type(typed.meta.project), "{ price: Any }");

    let typed_rec = session
        .parse("FROM e IN events PROJECT INTO { z: e.id, a: 1, m: true }")
        .and_then(|q| session.run_static_analysis(q))
        .unwrap();
    assert_eq!(
        session.display_type(typed_rec.meta.project),
        "{ a: Number, m: Bool, z: String }"
    );

    let mut sql = "FROM s0 IN events PROJECT INTO { v: [[[[[[s0.id]]]]]] }".to_owned();
    for i in 1..=15 {
        sql = format!("FROM s{i} IN ({sql}) PROJECT INTO {{ v: [[[[[[s{i}.v]]]]]] }}");
    }
    let deep_type_res = session
        .parse(&sql)
        .and_then(|q| session.run_static_analysis(q));
    assert!(matches!(
        deep_type_res,
        Err(crate::error::Error::Analysis(
            crate::error::AnalysisError::RecursionLimitExceeded(_, _)
        ))
    ));
}

#[test]
fn test_occurs_check_prevents_cyclic_records() {
    let mut session = Session::builder().use_stdlib().build();

    for cyclic_query in [
        "FROM e IN events WHERE e.data.a == e.data PROJECT INTO { id: e.id }",
        "FROM e IN events WHERE e.data.a == e.data AND e.data == e.data PROJECT INTO e",
        "FROM e IN events WHERE e.data.a == e.data AND e.data == 1 PROJECT INTO e",
        "FROM e IN events WHERE e.data.a.b == e.data PROJECT INTO e",
    ] {
        let res = session
            .parse(cyclic_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(
            res.is_err(),
            "expected occurs-check error for: {cyclic_query}"
        );
    }
}

#[test]
fn test_nested_comparison_replay_is_linear_not_exponential() {
    let mut session = Session::builder().use_stdlib().build();

    let mut expr1 = "true".to_owned();
    let mut expr2 = "true".to_owned();
    for _ in 0..40 {
        expr1 = format!("{{ a: [], b: {expr1} }} == {{ a: [], b: true }}");
        expr2 = format!("{{ a: [], b: {expr2} }} == {{ a: [1], b: true }}");
    }

    for expr in [expr1, expr2] {
        let sql = format!("FROM e IN events WHERE {expr} PROJECT INTO e");
        let res = session
            .parse(&sql)
            .and_then(|q| session.run_static_analysis(q));
        assert!(res.is_ok());
    }
}

#[test]
fn test_analyze_expr_accepts_frozen_baseline_record_expect() {
    let mut builder = Session::builder().use_stdlib();
    let (rec_tpe, _) = builder
        .declare_type()
        .define_record()
        .prop("x", Type::Number)
        .build();
    let mut session = builder.build();

    let tokens = session.tokenize("{ x: 1 }").unwrap();
    let expr = Parser::new(session.arena_mut(), &tokens)
        .parse_expr()
        .unwrap();
    let mut analysis = session.analysis();

    let res = analysis.analyze_expr(&mut AnalysisContext::default(), expr, rec_tpe);
    assert!(res.is_ok());
}

#[test]
fn test_record_literal_access_closes_open_records_fixpoint_and_error_kinds() {
    let mut session = Session::builder().use_stdlib().build();

    for bad_query in [
        "FROM e IN events WHERE { a: NULL }.a + 1 == 2 PROJECT INTO e",
        "FROM e IN events WHERE { a: NULL }.a < 5 PROJECT INTO e",
        "FROM e IN events WHERE NOT { a: NULL }.a PROJECT INTO e",
        "FROM e IN events WHERE { a: NULL }.a CONTAINS 1 PROJECT INTO e",
        "FROM e IN events WHERE { a: NULL }.a[0] == 1 PROJECT INTO e",
        "FROM e IN events WHERE { a: NULL }.a.b == 1 PROJECT INTO e",
        "FROM e IN events WHERE { a: e.data.x }.a == 1 AND e.data.x == \"bad\" PROJECT INTO e",
        "FROM e IN events WHERE e.data.a == 1 AND e.data == { a: 1, b: e.data.b == 1 } PROJECT INTO e",
        "FROM e IN events WHERE e.data.a == 1 AND e.data == { a: 1, b: \"two\" } AND e.data.c == 3 PROJECT INTO e",
        "FROM e IN events WHERE e.data.a == 1 AND { a: 1, b: \"two\" } == e.data AND e.data.c == 3 PROJECT INTO e",
        "FROM e IN events WHERE e.data.x < e.data.y AND e.data.x == true AND e.data.y == [1, 2] PROJECT INTO e",
        "FROM e IN events WHERE e.data.x == e.data.y AND e.data.x == 1 AND e.data.y == \"hello\" PROJECT INTO e",
        "FROM e IN events WHERE e.data.arr CONTAINS e.data.x AND e.data.arr CONTAINS 1 AND e.data.x == \"hello\" PROJECT INTO e",
        "FROM sub IN (FROM e IN events ORDER BY e.data.x PROJECT INTO e) WHERE sub.data.x == true PROJECT INTO sub",
        "FROM sub IN (FROM e IN events ORDER BY e.data.x PROJECT INTO { x: e.data.x }) WHERE sub.x == true PROJECT INTO sub",
    ] {
        let res = session
            .parse(bad_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(res.is_err(), "expected error for: {bad_query}");
    }

    let undeclared_proj = session
        .parse("FROM e IN events PROJECT INTO [undeclared_var][0]")
        .and_then(|q| session.run_static_analysis(q));
    assert!(matches!(
        undeclared_proj,
        Err(crate::error::Error::Analysis(
            crate::error::AnalysisError::VariableUndeclared(_, _, _)
        ))
    ));

    let agg_proj = session
        .parse("FROM e IN events PROJECT INTO { a: COUNT() }.a")
        .and_then(|q| session.run_static_analysis(q));
    assert!(matches!(
        agg_proj,
        Err(crate::error::Error::Analysis(
            crate::error::AnalysisError::WrongAggFunUsage(_, _, _)
        ))
    ));
}

#[test]
fn test_default_scope_non_function_globals_materialize_consistently() {
    use crate::prelude::{Analysis, AnalysisOptions};

    let mut session = Session::builder().build();
    let toks_g = session.tokenize("g").unwrap();
    let _ = Parser::new(session.arena_mut(), &toks_g)
        .parse_expr()
        .unwrap();
    let g = session.arena().str_ref_no_case("g").unwrap();

    let mut opts = AnalysisOptions::default();
    opts.default_scope.declare(g, Type::Unspecified);

    let toks_direct = session.tokenize("g.foo == 1 AND (g).foo == 2").unwrap();
    let expr_direct = Parser::new(session.arena_mut(), &toks_direct)
        .parse_expr()
        .unwrap();
    let mut analysis = Analysis::new(session.arena_mut(), &opts);
    assert!(
        analysis
            .analyze_expr(&mut AnalysisContext::default(), expr_direct, Type::Bool)
            .is_ok()
    );

    let toks_conflict = session.tokenize("g.x == 1 AND g.x == \"bad\"").unwrap();
    let expr_conflict = Parser::new(session.arena_mut(), &toks_conflict)
        .parse_expr()
        .unwrap();
    let mut analysis2 = Analysis::new(session.arena_mut(), &opts);
    assert!(
        analysis2
            .analyze_expr(&mut AnalysisContext::default(), expr_conflict, Type::Bool)
            .is_err()
    );
}

#[test]
fn test_deeply_nested_subqueries_linear_reverification() {
    let mut session = Session::builder().use_stdlib().build();

    let mut sql = "FROM s0 IN events PROJECT INTO s0.data".to_owned();
    for i in 1..=30 {
        sql = format!("FROM s{i} IN ({sql}) WHERE s{i}.f{i} == 1 PROJECT INTO s{i}");
    }
    let q = session.parse(&sql).unwrap();
    assert!(session.run_static_analysis(q).is_ok());

    let mut sql_constrained =
        "FROM s0 IN events WHERE s0.data.f30 == 1 PROJECT INTO s0.data".to_owned();
    for i in 1..=30 {
        sql_constrained =
            format!("FROM s{i} IN ({sql_constrained}) WHERE s{i}.f{i} == 1 PROJECT INTO s{i}");
    }
    let q2 = session.parse(&sql_constrained).unwrap();
    assert!(session.run_static_analysis(q2).is_ok());

    let mut sql_bad =
        "FROM s0 IN events WHERE s0.data.f30 == \"bad\" PROJECT INTO s0.data".to_owned();
    for i in 1..=30 {
        sql_bad = format!("FROM s{i} IN ({sql_bad}) WHERE s{i}.f{i} == 1 PROJECT INTO s{i}");
    }
    let q3 = session.parse(&sql_bad).unwrap();
    assert!(matches!(
        session.run_static_analysis(q3),
        Err(crate::error::Error::Analysis(
            crate::error::AnalysisError::TypeMismatch(_, _, _, _)
        ))
    ));
}

#[test]
fn test_type_nesting_depth_cap_prevents_stack_overflow() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    let deep_access = format!(
        "FROM e IN events WHERE e.data{} == 1 PROJECT INTO {{ id: e.id }}",
        ".a".repeat(80)
    );
    let q = session.parse(&deep_access).unwrap();
    assert!(matches!(
        session.run_static_analysis(q),
        Err(Error::Analysis(AnalysisError::RecursionLimitExceeded(_, _)))
    ));

    fn balanced_and(preds: &[String]) -> String {
        if preds.len() == 1 {
            return preds[0].clone();
        }
        let mid = preds.len() / 2;
        format!(
            "({} AND {})",
            balanced_and(&preds[..mid]),
            balanced_and(&preds[mid..])
        )
    }

    let sources: String = (0..=16)
        .map(|i| format!("FROM e{i} IN events "))
        .collect::<String>();
    let preds: Vec<String> = (0..16)
        .map(|i| format!("e{i}.data{} == e{}.data", ".a".repeat(10), i + 1))
        .collect();
    let chained = format!(
        "{sources}WHERE {} PROJECT INTO {{ id: e0.id }}",
        balanced_and(&preds)
    );
    let q_chained = session.parse(&chained).unwrap();
    assert!(matches!(
        session.run_static_analysis(q_chained),
        Err(Error::Analysis(AnalysisError::RecursionLimitExceeded(_, _)))
    ));
}

#[test]
fn test_pure_expect_unification_and_composite_null_rejection() {
    let mut session = Session::builder().use_stdlib().build();

    for bad_query in [
        "FROM e IN events WHERE { a: NULL } == { a: 1 } PROJECT INTO e",
        "FROM e IN events WHERE { a: 1 } == { a: NULL } PROJECT INTO e",
        "FROM e IN events WHERE [{ a: NULL }, { a: 1 }][0].a == 1 PROJECT INTO e",
        "FROM e IN events WHERE [{ a: NULL }] CONTAINS { a: 1 } PROJECT INTO e",
        "FROM e IN events WHERE [{ a: NULL }] == [{ a: 1 }] PROJECT INTO e",
        "FROM e IN events WHERE [NULL] == [1] PROJECT INTO e",
        "FROM e IN events WHERE [1] == [NULL] PROJECT INTO e",
        "FROM e IN events WHERE ([{ a: NULL }][0]) == { a: 1 } PROJECT INTO e",
        "FROM e IN events WHERE { a: 1 } == ([{ a: NULL }][0]) PROJECT INTO e",
    ] {
        let res = session
            .parse(bad_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(res.is_err(), "expected error for: {bad_query}");
    }

    for good_query in [
        "FROM e IN events WHERE { a: e.data.x } == { a: 1 } PROJECT INTO { x: e.data.x }",
        "FROM e IN events WHERE [{ a: e.data.x }] CONTAINS { a: 1 } PROJECT INTO { x: e.data.x }",
        "FROM e IN events WHERE [{ a: e.data.x }][0].a == 1 PROJECT INTO { x: e.data.x }",
        "FROM e IN events WHERE ({ r: { a: e.data.x } }).r == { a: 1 } PROJECT INTO { x: e.data.x }",
    ] {
        let typed = session
            .parse(good_query)
            .and_then(|q| session.run_static_analysis(q))
            .unwrap();
        let x_ref = session.arena().str_ref("x").unwrap();
        let Type::Record(rec) = typed.meta.project else {
            panic!("expected record projection");
        };
        assert_eq!(
            session.arena().get_type_rec(rec).get(&x_ref),
            Some(&Type::Number),
            "expected x: Number for {good_query}"
        );
    }
}

#[test]
fn test_multi_hop_fixpoint_convergence_beyond_eight_passes() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    let mut clauses = Vec::new();
    for i in 0..11 {
        clauses.push(format!("e.data.a{i} == e.data.a{}", i + 1));
    }
    clauses.push("e.data.a11 == 123".to_owned());
    clauses.push("e.data.a0 == e.data.b0".to_owned());
    for i in 0..11 {
        clauses.push(format!("e.data.b{i} == e.data.b{}", i + 1));
    }
    clauses.push("e.data.b11 == \"hello\"".to_owned());

    let query_str = format!(
        "FROM e IN events WHERE {} PROJECT INTO e",
        clauses.join(" AND ")
    );
    let q = session.parse(&query_str).unwrap();
    assert!(matches!(
        session.run_static_analysis(q),
        Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
    ));

    let mut order_clauses = Vec::new();
    for i in 0..9 {
        order_clauses.push(format!("e.data.x{i} == e.data.x{}", i + 1));
    }
    order_clauses.push("e.data.x9 == true".to_owned());
    let order_query = format!(
        "FROM e IN events WHERE {} ORDER BY e.data.x0 PROJECT INTO e",
        order_clauses.join(" AND ")
    );
    let q_order = session.parse(&order_query).unwrap();
    assert!(matches!(
        session.run_static_analysis(q_order),
        Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
    ));
}

#[test]
fn test_record_subtype_coercion_commutativity_and_preservation() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    // DateTime unified with Date yields supertype Date (no HOUR component).
    let q_hour = session
        .parse(
            "FROM e IN events WHERE HOUR([{ d: e.time }, { d: \"2026-01-01\" AS DATE }][1].d) == 0 PROJECT INTO e",
        )
        .unwrap();
    assert!(matches!(
        session.run_static_analysis(q_hour),
        Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
    ));

    // Date and Time have no common supertype, regardless of element order with DateTime.
    for incompatible in [
        "FROM e IN events PROJECT INTO { arr: [{ d: e.time }, { d: \"2026-01-01\" AS DATE }, { d: \"12:00:00\" AS TIME }] }",
        "FROM e IN events PROJECT INTO { arr: [{ d: \"2026-01-01\" AS DATE }, { d: e.time }, { d: \"12:00:00\" AS TIME }] }",
        "FROM e IN events PROJECT INTO { arr: [{ d: \"12:00:00\" AS TIME }, { d: \"2026-01-01\" AS DATE }, { d: e.time }] }",
    ] {
        let q = session.parse(incompatible).unwrap();
        assert!(matches!(
            session.run_static_analysis(q),
            Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
        ));
    }

    // Valid DateTime + Date array infers []{ d: Date } while preserving e.time: DateTime.
    let q_valid = session
        .parse(
            "FROM e IN events PROJECT INTO { arr: [{ d: e.time }, { d: \"2026-01-01\" AS DATE }], orig: e.time }",
        )
        .unwrap();
    let typed = session.run_static_analysis(q_valid).unwrap();
    let Type::Record(proj_rec) = typed.meta.project else {
        panic!("expected record");
    };
    let arr_key = session.arena().str_ref("arr").unwrap();
    let orig_key = session.arena().str_ref("orig").unwrap();
    let d_key = session.arena().str_ref("d").unwrap();
    assert_eq!(
        session.arena().get_type_rec(proj_rec).get(&orig_key),
        Some(&Type::DateTime)
    );
    let Some(&Type::Array(elem_ref)) = session.arena().get_type_rec(proj_rec).get(&arr_key) else {
        panic!("expected array");
    };
    let Type::Record(elem_rec) = session.arena().get_type(elem_ref) else {
        panic!("expected element record");
    };
    assert_eq!(
        session.arena().get_type_rec(elem_rec).get(&d_key),
        Some(&Type::Date)
    );
}

#[test]
fn test_analysis_expr_agg_cache_and_open_record_self_mutation() {
    use crate::error::AnalysisError;
    use crate::prelude::{Analysis, AnalysisOptions};

    let mut session = Session::builder().use_stdlib().build();
    let count_toks = session.tokenize("COUNT()").unwrap();
    let count_expr = Parser::new(session.arena_mut(), &count_toks)
        .parse_expr()
        .unwrap();

    // Reuse the session's stdlib options via a direct query check and standalone Analysis.
    let count_fn = session.arena().str_ref_no_case("count").unwrap();
    let mut opts = AnalysisOptions::default();
    let args = session.arena_mut().types.alloc_args(&[]);
    let res_ref = session.arena_mut().types.register_type(Type::Number);
    opts.default_scope.declare(
        count_fn,
        Type::App {
            args: crate::typing::FunArgs {
                values: args,
                needed: 0,
            },
            result: res_ref,
            aggregate: true,
        },
    );

    let mut analysis = Analysis::new(session.arena_mut(), &opts);
    let mut allow_ctx = AnalysisContext {
        allow_agg_func: true,
        use_agg_funcs: false,
    };
    assert_eq!(
        analysis
            .analyze_expr(&mut allow_ctx, count_expr, Type::Unspecified)
            .unwrap(),
        Type::Number
    );
    assert!(allow_ctx.use_agg_funcs);

    // Second call on cached expression with allow_agg_func = true must still propagate use_agg_funcs.
    let mut allow_ctx2 = AnalysisContext {
        allow_agg_func: true,
        use_agg_funcs: false,
    };
    assert!(
        analysis
            .analyze_expr(&mut allow_ctx2, count_expr, Type::Unspecified)
            .is_ok()
    );
    assert!(allow_ctx2.use_agg_funcs);

    // Call on cached expression with allow_agg_func = false must reject aggregate usage.
    let mut disallow_ctx = AnalysisContext {
        allow_agg_func: false,
        use_agg_funcs: false,
    };
    assert!(matches!(
        analysis.analyze_expr(&mut disallow_ctx, count_expr, Type::Unspecified),
        Err(AnalysisError::WrongAggFunUsage(_, _, _))
    ));

    // Self-mutating open record literal (`g == { a: 1, b: g.c }`) must fail key-set check.
    let q_self_mut = session
        .parse("FROM e IN events WHERE e.data.a == 1 AND e.data == { a: 1, b: e.data.c } PROJECT INTO e")
        .unwrap();
    assert!(matches!(
        session.run_static_analysis(q_self_mut),
        Err(crate::error::Error::Analysis(AnalysisError::TypeMismatch(
            _,
            _,
            _,
            _
        )))
    ));
}

#[test]
fn test_projected_null_ordering_and_subquery_order_by_rejected() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    for bad_query in [
        "FROM e IN events WHERE { a: NULL }.a < { b: NULL }.b PROJECT INTO e",
        "FROM e IN events WHERE [NULL][0] < [NULL][0] PROJECT INTO e",
        "FROM e IN events WHERE [NULL][0] < 5 PROJECT INTO e",
        "FROM sub IN (FROM e IN events PROJECT INTO { r: { a: NULL }, id: e.id }) ORDER BY sub.r.a PROJECT INTO sub",
        "FROM sub IN (FROM e IN events PROJECT INTO { a: NULL, id: e.id }) ORDER BY sub.a PROJECT INTO sub",
        "FROM sub IN (FROM e IN events PROJECT INTO { a: NULL, id: e.id }) WHERE sub.a < 5 PROJECT INTO sub",
    ] {
        let res = session
            .parse(bad_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(
            matches!(
                res,
                Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
            ),
            "expected TypeMismatch for: {bad_query}, got: {res:?}"
        );
    }
}

#[test]
fn test_fixpoint_terminates_on_unspecified_return_access_and_null_arrays() {
    let mut session = Session::builder().use_stdlib().build();

    for valid_query in [
        "FROM e IN events WHERE IF(e.id == \"1\", { a: 1 }, { a: 2 }).a == 1 PROJECT INTO e",
        "FROM e IN events GROUP BY e.type PROJECT INTO { a: UNIQUE(e.data).a }",
        "FROM e IN events WHERE [][0].a == 1 PROJECT INTO e",
        "FROM e IN events WHERE e.data.arr == [NULL] PROJECT INTO e",
        "FROM e IN events WHERE e.data.arr CONTAINS NULL PROJECT INTO e",
        "FROM e IN events WHERE [] CONTAINS NULL PROJECT INTO e",
        "FROM e IN events WHERE [NULL] CONTAINS NULL PROJECT INTO e",
    ] {
        let res = session
            .parse(valid_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(res.is_ok(), "expected Ok for: {valid_query}, got: {res:?}");
    }
}

#[test]
fn test_unconstrained_subquery_reverification_and_scalar_null_subqueries() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    for bad_query in [
        "FROM sub IN (FROM e IN events PROJECT INTO { a: e.data.x, b: e.data.x }) WHERE sub.a == 1 AND sub.b == \"hello\" PROJECT INTO sub",
        "FROM sub IN (FROM e IN events PROJECT INTO { items: [e.data], full: e.data }) WHERE sub.items[0] == { a: 1 } AND sub.full.extra == 2 PROJECT INTO sub",
        "FROM sub IN (FROM e IN events PROJECT INTO [NULL][e.data.idx]) WHERE sub + 1 == 2 PROJECT INTO { v: sub }",
        "FROM sub IN (FROM e IN events WHERE true PROJECT INTO [NULL][e.data.idx]) ORDER BY sub PROJECT INTO sub",
        "FROM sub IN (FROM e IN events WHERE true PROJECT INTO { a: NULL, id: e.id }.a) ORDER BY sub PROJECT INTO sub",
        "FROM sub IN (FROM e IN events WHERE true PROJECT INTO [NULL][e.data.idx]) WHERE sub < sub PROJECT INTO sub",
        "FROM sub IN (FROM e IN events PROJECT INTO ([NULL][e.data.idx])) WHERE sub.foo == 1 PROJECT INTO sub",
        "FROM sub IN (FROM e IN events PROJECT INTO [NULL][e.data.idx]) WHERE sub[0] == 1 PROJECT INTO sub",
        "FROM sub IN (FROM e IN events PROJECT INTO [NULL][e.data.idx]) WHERE sub CONTAINS 1 PROJECT INTO sub",
        "FROM s2 IN (FROM s1 IN (FROM e IN events PROJECT INTO [NULL][e.data.idx]) PROJECT INTO s1) ORDER BY s2 PROJECT INTO s2",
    ] {
        let res = session
            .parse(bad_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(
            matches!(res, Err(Error::Analysis(_))),
            "expected analysis error for: {bad_query}, got: {res:?}"
        );
    }

    // Existing open-record field refined with known-Null record field must mark field known-Null.
    let q_existing_null = session
        .parse("FROM e IN events WHERE e.data.a == NULL AND e.data == { a: NULL } ORDER BY e.data.a PROJECT INTO e")
        .unwrap();
    assert!(matches!(
        session.run_static_analysis(q_existing_null),
        Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
    ));
}

#[test]
fn test_composite_null_commutativity_contains_and_free_space_dedup_baseline() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    for bad_query in [
        "FROM e IN events WHERE [NULL] == [e.data.x] PROJECT INTO e",
        "FROM e IN events WHERE [e.data.x] == [NULL] PROJECT INTO e",
        "FROM e IN events WHERE { a: NULL } == { a: e.data.x } PROJECT INTO e",
        "FROM e IN events WHERE { a: e.data.x } == { a: NULL } PROJECT INTO e",
        "FROM e IN events PROJECT INTO { a: [[NULL], [e.data.x]] }",
        "FROM e IN events PROJECT INTO { a: [[e.data.x], [NULL]] }",
        "FROM e IN events PROJECT INTO { a: [{ x: NULL }, { x: e.data.x }] }",
        "FROM e IN events PROJECT INTO { a: [{ x: e.data.x }, { x: NULL }] }",
        "FROM e IN events PROJECT INTO { a: [NULL, e.data.x] }",
        "FROM e IN events PROJECT INTO { a: [e.data.x, NULL] }",
        "FROM e IN events WHERE [{ x: NULL }] CONTAINS { x: e.data.x } PROJECT INTO e",
        "FROM e IN events WHERE [{ x: e.data.x }] CONTAINS { x: NULL } PROJECT INTO e",
        "FROM e IN events WHERE [[NULL]] CONTAINS [e.data.x] PROJECT INTO e",
        "FROM e IN events WHERE [[e.data.x]] CONTAINS [NULL] PROJECT INTO e",
        "FROM e IN events WHERE [NULL] CONTAINS e.data.x PROJECT INTO e",
        "FROM e IN events WHERE [e.data.x] CONTAINS NULL PROJECT INTO e",
    ] {
        let res = session
            .parse(bad_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(
            matches!(
                res,
                Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
            ),
            "expected TypeMismatch for: {bad_query}, got: {res:?}"
        );
    }

    // Verify free_space after a [NULL] query does not evict baseline Type::Unspecified from dedup_types.
    let baseline_unspec = session.arena_mut().types.register_type(Type::Unspecified);
    let q_null = session
        .parse("FROM e IN events WHERE [NULL] == [NULL] PROJECT INTO e")
        .unwrap();
    assert!(session.run_static_analysis(q_null).is_ok());
    session.free_space();
    let post_free_unspec = session.arena_mut().types.register_type(Type::Unspecified);
    assert_eq!(baseline_unspec, post_free_unspec);
}

#[test]
fn test_diamond_record_dags_memoized_without_hang_or_oom() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    let mut preds = vec!["e.data.r0 == { x: 1 }".to_owned()];
    for k in 1..=15 {
        let prev = k - 1;
        preds.push(format!(
            "e.data.r{k} == {{ a: e.data.r{prev}, b: e.data.r{prev}, c: e.data.r{prev}, d: e.data.r{prev}, \
             f: e.data.r{prev}, g: e.data.r{prev}, h: e.data.r{prev}, i: e.data.r{prev} }}"
        ));
    }

    // 1. Valid diamond DAG query completes in milliseconds.
    let sql_ok = format!(
        "FROM e IN events WHERE {} PROJECT INTO {{ id: e.id }}",
        preds.join(" AND ")
    );
    let q_ok = session.parse(&sql_ok).unwrap();
    assert!(session.run_static_analysis(q_ok).is_ok());

    // 2. Subquery projecting diamond DAG (`alloc_type`) + parallel DAG unification (`unify_records`).
    let mut preds2 = vec!["e2.data.s0 == { x: 2 }".to_owned()];
    for k in 1..=12 {
        let prev = k - 1;
        preds2.push(format!(
            "e2.data.s{k} == {{ a: e2.data.s{prev}, b: e2.data.s{prev}, c: e2.data.s{prev}, d: e2.data.s{prev}, \
             f: e2.data.s{prev}, g: e2.data.s{prev}, h: e2.data.s{prev}, i: e2.data.s{prev} }}"
        ));
    }
    let sql_unify = format!(
        "FROM sub IN (FROM e IN events WHERE {} PROJECT INTO {{ dag: e.data.r12 }}) \
         FROM e2 IN events \
         WHERE {} AND sub.dag == e2.data.s12 \
         PROJECT INTO {{ id: e2.id }}",
        preds[..=12].join(" AND "),
        preds2.join(" AND ")
    );
    let q_unify = session.parse(&sql_unify).unwrap();
    assert!(session.run_static_analysis(q_unify).is_ok());

    // 3. Error formatting (`display_type`) on diamond DAG truncates cleanly without OOM.
    let sql_err = format!(
        "FROM e IN events WHERE {} AND e.data.r15 == 1 PROJECT INTO {{ id: e.id }}",
        preds.join(" AND ")
    );
    let q_err = session.parse(&sql_err).unwrap();
    assert!(matches!(
        session.run_static_analysis(q_err),
        Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
    ));
}

#[test]
fn test_default_scope_globals_sound_across_skip_top_and_subqueries() {
    use crate::error::AnalysisError;
    use crate::prelude::{Analysis, AnalysisOptions};

    let mut session = Session::builder().use_stdlib().build();
    let g = session.arena_mut().strings.alloc_no_case("g");
    let mut opts = AnalysisOptions {
        default_scope: session.global_scope().clone(),
        default_event_type: session.options.default_event_type,
        ..Default::default()
    };
    opts.default_scope.declare(g, Type::Unspecified);

    for bad_query in [
        // Case A: SKIP/TOP refine globals that conflict in WHERE.
        "FROM e IN events WHERE g.x == g.y SKIP g.x TOP IF(g.y == \"not_a_number\", 1, 2) PROJECT INTO { x: g.x, y: g.y, id: e.id }",
        // Case B: Subquery SKIP global conflicts with outer refinement.
        "FROM sub IN (FROM e IN events SKIP g.x PROJECT INTO { x: g.x, id: e.id }) WHERE sub.x == \"not_a_number\" PROJECT INTO sub",
        // Case C: Global shared across subquery and outer query cannot have conflicting types.
        "FROM sub IN (FROM e IN events WHERE g == 123 PROJECT INTO e) WHERE g == \"hello\" PROJECT INTO sub",
        // Outer refinement of globals re-verifies earlier subquery predicate on those globals.
        "FROM sub IN (FROM e IN events WHERE g.a == g.b PROJECT INTO e) WHERE g.a == \"hello\" AND g.b == 123 PROJECT INTO sub",
    ] {
        let q = session.parse(bad_query).unwrap();
        let mut analysis = Analysis::new(session.arena_mut(), &opts);
        let res = analysis.analyze_query(q);
        assert!(
            matches!(res, Err(AnalysisError::TypeMismatch(_, _, _, _))),
            "expected TypeMismatch for: {bad_query}, got: {res:?}"
        );
    }

    // Valid SKIP/TOP refinement updates projected global field types.
    let valid_q = session
        .parse("FROM e IN events WHERE g.x == g.y SKIP g.x PROJECT INTO { y: g.y, id: e.id }")
        .unwrap();
    let mut analysis = Analysis::new(session.arena_mut(), &opts);
    let typed = analysis.analyze_query(valid_q).unwrap();
    let Type::Record(proj_rec) = typed.meta.project else {
        panic!("expected record projection");
    };
    let y_key = session.arena().str_ref("y").unwrap();
    assert_eq!(
        session.arena().get_type_rec(proj_rec).get(&y_key),
        Some(&Type::Number)
    );
}

#[test]
fn test_subquery_reverification_propagates_sibling_projections_back_to_outer_query() {
    use crate::error::{AnalysisError, Error};
    use crate::prelude::{Analysis, AnalysisOptions};

    let mut session = Session::builder().use_stdlib().build();

    for bad_query in [
        // Reproducer A: Contradictory Number == String across aliased subquery fields.
        "FROM sub IN (FROM e IN events PROJECT INTO { a: e.data.x, b: e.data.x, c: e.data.y, d: e.data.y }) \
         WHERE sub.a == 123 AND sub.b == sub.c AND sub.d == \"hello\" PROJECT INTO sub",
        // Reproducer B1: ORDER BY Bool discovered via aliased subquery projection.
        "FROM sub IN (FROM e IN events PROJECT INTO { a: e.data.x, b: e.data.x }) \
         WHERE sub.a == true ORDER BY sub.b PROJECT INTO sub",
        // Reproducer B2: ORDER BY Null discovered via aliased record projection.
        "FROM sub IN (FROM e IN events PROJECT INTO { a: e.data.r, b: e.data.r.x }) \
         WHERE sub.a == { x: NULL } ORDER BY sub.b PROJECT INTO sub",
        // Multi-level nested subquery propagation.
        "FROM outer_sub IN (FROM mid IN (FROM e IN events PROJECT INTO { a: e.data.x, b: e.data.x }) PROJECT INTO mid) \
         WHERE outer_sub.a == true ORDER BY outer_sub.b PROJECT INTO outer_sub",
    ] {
        let res = session
            .parse(bad_query)
            .and_then(|q| session.run_static_analysis(q));
        assert!(
            matches!(
                res,
                Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
            ),
            "expected TypeMismatch for: {bad_query}, got: {res:?}"
        );
    }

    // Reproducer C: Outer Query<Typed>.meta.project reflects sibling field refinements from subquery.
    let q_proj = session
        .parse(
            "FROM sub IN (FROM e IN events PROJECT INTO { a: e.data.x, b: e.data.x }) \
             WHERE sub.a == 123 PROJECT INTO { b: sub.b }",
        )
        .unwrap();
    let typed = session.run_static_analysis(q_proj).unwrap();
    let Type::Record(proj_rec) = typed.meta.project else {
        panic!("expected record projection");
    };
    let b_key = session.arena().str_ref("b").unwrap();
    assert_eq!(
        session.arena().get_type_rec(proj_rec).get(&b_key),
        Some(&Type::Number)
    );

    // Scalar known-Null subquery projection discovered via global refinement.
    let g = session.arena_mut().strings.alloc_no_case("g");
    let mut opts = AnalysisOptions {
        default_scope: session.global_scope().clone(),
        default_event_type: session.options.default_event_type,
        ..Default::default()
    };
    opts.default_scope.declare(g, Type::Unspecified);

    let q_global_null = session
        .parse(
            "FROM sub IN (FROM e IN events WHERE g == e.data.r PROJECT INTO e.data.r.x) \
             WHERE g == { x: NULL } ORDER BY sub PROJECT INTO sub",
        )
        .unwrap();
    let mut analysis = Analysis::new(session.arena_mut(), &opts);
    assert!(matches!(
        analysis.analyze_query(q_global_null),
        Err(AnalysisError::TypeMismatch(_, _, _, _))
    ));
}

#[test]
fn test_standalone_analyze_expr_fixpoint_query_global_isolation_and_nested_agg() {
    use crate::error::AnalysisError;
    use crate::prelude::{Analysis, AnalysisOptions};

    let mut session = Session::builder().use_stdlib().build();
    let g = session.arena_mut().strings.alloc_no_case("g");
    let mut opts = AnalysisOptions {
        default_scope: session.global_scope().clone(),
        default_event_type: session.options.default_event_type,
        ..Default::default()
    };
    opts.default_scope.declare(g, Type::Unspecified);

    // 1. Single standalone analyze_expr call catches order-dependent contradictions via fixpoint.
    for bad_expr_str in [
        "g.x == g.y AND g.x == 1 AND g.y == \"bad\"",
        "g.x < g.y AND g.x == true AND g.y == [1, 2]",
        "g.r1.a < g.r2.a AND g.r1 == { a: NULL } AND g.r2 == { a: NULL }",
        "IF(g.x == g.y, g.x + 1, LEN(g.y)) == 0",
    ] {
        let toks = session.tokenize(bad_expr_str).unwrap();
        let expr = Parser::new(session.arena_mut(), &toks)
            .parse_expr()
            .unwrap();
        let mut analysis = Analysis::new(session.arena_mut(), &opts);
        let res = analysis.analyze_expr(&mut AnalysisContext::default(), expr, Type::Bool);
        assert!(
            matches!(res, Err(AnalysisError::TypeMismatch(_, _, _, _))),
            "expected TypeMismatch for: {bad_expr_str}, got: {res:?}"
        );
    }

    // 2. Sequential standalone analyze_expr calls invalidate cache after variable mutations.
    let toks_eq = session.tokenize("g.x == g.y").unwrap();
    let expr_eq = Parser::new(session.arena_mut(), &toks_eq)
        .parse_expr()
        .unwrap();
    let toks_mut = session.tokenize("g.x == 1 AND g.y == \"bad\"").unwrap();
    let expr_mut = Parser::new(session.arena_mut(), &toks_mut)
        .parse_expr()
        .unwrap();
    let mut seq_analysis = Analysis::new(session.arena_mut(), &opts);
    assert!(
        seq_analysis
            .analyze_expr(&mut AnalysisContext::default(), expr_eq, Type::Bool)
            .is_ok()
    );
    assert!(
        seq_analysis
            .analyze_expr(&mut AnalysisContext::default(), expr_mut, Type::Bool)
            .is_ok()
    );
    assert!(matches!(
        seq_analysis.analyze_expr(&mut AnalysisContext::default(), expr_eq, Type::Bool),
        Err(AnalysisError::TypeMismatch(_, _, _, _))
    ));

    // 3. Sequential top-level analyze_query calls on the same Analysis instance do not leak local_globals.
    let q1 = session
        .parse("FROM e IN events WHERE g == 123 PROJECT INTO e")
        .unwrap();
    let q2 = session
        .parse("FROM e IN events WHERE g == \"hello\" PROJECT INTO e")
        .unwrap();
    let mut query_analysis = Analysis::new(session.arena_mut(), &opts);
    assert!(query_analysis.analyze_query(q1).is_ok());
    assert!(query_analysis.analyze_query(q2).is_ok());

    // 4. Nested aggregate calls inside function arguments are rejected even in standalone analyze_expr.
    for nested_agg in ["SUM(COUNT())", "ABS(COUNT())"] {
        let toks = session.tokenize(nested_agg).unwrap();
        let expr = Parser::new(session.arena_mut(), &toks)
            .parse_expr()
            .unwrap();
        let mut agg_analysis = session.analysis();
        let mut ctx = AnalysisContext {
            allow_agg_func: true,
            use_agg_funcs: false,
        };
        assert!(
            matches!(
                agg_analysis.analyze_expr(&mut ctx, expr, Type::Number),
                Err(AnalysisError::WrongAggFunUsage(_, _, _))
            ),
            "expected WrongAggFunUsage for: {nested_agg}"
        );
    }
}

#[test]
fn test_cross_binding_record_aliasing_depth_cap_prevents_stack_overflow() {
    use crate::error::{AnalysisError, Error};

    fn balanced_and(preds: &[String]) -> String {
        if preds.len() == 1 {
            return preds[0].clone();
        }
        let mid = preds.len() / 2;
        format!(
            "({} AND {})",
            balanced_and(&preds[..mid]),
            balanced_and(&preds[mid..])
        )
    }

    let mut session = Session::builder().use_stdlib().build();
    let k = 40usize;
    let chain = ".a".repeat(40);

    let mut sources = String::new();
    for i in 0..=k {
        sources.push_str(&format!("FROM e{i} IN events "));
    }

    let mut preds = Vec::with_capacity(1 + 2 * k);
    preds.push(format!("e0.data{chain}.z == 1"));
    preds.push(format!("e1.data.s == e0.data{chain}"));
    preds.push(format!("e1.data.s{chain}.z == 1"));
    for i in 2..=k {
        let prev = i - 1;
        preds.push(format!("e{i}.data.s == e{prev}.data.s{chain}"));
        preds.push(format!("e{i}.data.s{chain}.z == 1"));
    }

    let sql = format!("{sources}WHERE {} PROJECT INTO e0", balanced_and(&preds));
    let query = session.parse(&sql).expect("valid query within AST limits");
    assert!(matches!(
        session.run_static_analysis(query),
        Err(Error::Analysis(AnalysisError::RecursionLimitExceeded(_, _)))
    ));
}

#[test]
fn test_array_element_subtype_commutativity_for_datetime_and_subject() {
    use crate::error::{AnalysisError, Error};

    let mut session = Session::builder().use_stdlib().build();

    // All permutations of [e.time, e.data.d, "2026-01-01" AS DATE] must infer e.data.d: Date
    // and reject HOUR(e.data.d) with TypeMismatch.
    for arr_expr in [
        "[\"2026-01-01\" AS DATE, e.data.d, e.time]",
        "[e.data.d, e.time, \"2026-01-01\" AS DATE]",
        "[e.time, e.data.d, \"2026-01-01\" AS DATE]",
        "[e.time, \"2026-01-01\" AS DATE, e.data.d]",
    ] {
        let bad_hour = format!(
            "FROM e IN events WHERE {arr_expr} CONTAINS (\"2026-01-01\" AS DATE) AND HOUR(e.data.d) == 0 PROJECT INTO {{ d: e.data.d }}"
        );
        let q = session.parse(&bad_hour).unwrap();
        assert!(
            matches!(
                session.run_static_analysis(q),
                Err(Error::Analysis(AnalysisError::TypeMismatch(_, _, _, _)))
            ),
            "expected TypeMismatch for: {bad_hour}"
        );
    }

    // All permutations of [e.subject, e.data.s, "hello"] must infer s: String while keeping orig: Subject.
    for arr_expr in [
        "[e.subject, e.data.s, \"hello\"]",
        "[\"hello\", e.data.s, e.subject]",
        "[e.data.s, e.subject, \"hello\"]",
        "[e.subject, \"hello\", e.data.s]",
    ] {
        let sql = format!(
            "FROM e IN events PROJECT INTO {{ arr: {arr_expr}, s: e.data.s, orig: e.subject }}"
        );
        let typed = session
            .parse(&sql)
            .and_then(|q| session.run_static_analysis(q))
            .unwrap();
        let Type::Record(proj_rec) = typed.meta.project else {
            panic!("expected record projection");
        };
        let s_key = session.arena().str_ref("s").unwrap();
        let orig_key = session.arena().str_ref("orig").unwrap();
        assert_eq!(
            session.arena().get_type_rec(proj_rec).get(&s_key),
            Some(&Type::String),
            "expected s: String for {sql}"
        );
        assert_eq!(
            session.arena().get_type_rec(proj_rec).get(&orig_key),
            Some(&Type::Subject),
            "expected orig: Subject for {sql}"
        );
    }
}

#[test]
fn test_aliased_deep_subquery_reverification_is_linear_and_parenthesized_group_order_work() {
    use crate::error::AnalysisError;
    use crate::prelude::{Analysis, AnalysisOptions};

    let mut session = Session::builder().use_stdlib().build();

    // 1. 40-level nested aliased subquery completes in linear time without O(2^K) blowup.
    let mut sql = "FROM s0 IN events PROJECT INTO { a: s0.data.a, h: s0.data.a }".to_owned();
    for i in 1..=40 {
        sql = format!("FROM s{i} IN ({sql}) PROJECT INTO {{ a: s{i}.a, h: s{i}.a }}");
    }
    let ok_sql = format!("FROM top_s IN ({sql}) WHERE top_s.a == 1 PROJECT INTO top_s");
    let q_ok = session.parse(&ok_sql).unwrap();
    let typed = session.run_static_analysis(q_ok).unwrap();
    let Type::Record(proj_rec) = typed.meta.project else {
        panic!("expected record projection");
    };
    let h_key = session.arena().str_ref("h").unwrap();
    assert_eq!(
        session.arena().get_type_rec(proj_rec).get(&h_key),
        Some(&Type::Number)
    );

    // Contradiction on h after 40 levels still caught immediately.
    let bad_sql = format!(
        "FROM top_s IN ({sql}) WHERE top_s.a == 1 AND top_s.h == \"bad\" PROJECT INTO top_s"
    );
    let q_bad = session.parse(&bad_sql).unwrap();
    assert!(matches!(
        session.run_static_analysis(q_bad),
        Err(crate::error::Error::Analysis(AnalysisError::TypeMismatch(
            _,
            _,
            _,
            _
        )))
    ));

    // 2. Parenthesized field/identifier chains in ORDER BY and GROUP BY succeed.
    for valid_paren_sql in [
        "FROM e IN events ORDER BY (e.time) DESC PROJECT INTO e",
        "FROM e IN events ORDER BY (e).time DESC PROJECT INTO e",
        "FROM e IN events GROUP BY (e.data.department) PROJECT INTO COUNT()",
        "FROM e IN events GROUP BY ((e).data).department PROJECT INTO COUNT()",
    ] {
        let q = session.parse(valid_paren_sql).unwrap();
        assert!(
            session.run_static_analysis(q).is_ok(),
            "expected Ok for: {valid_paren_sql}"
        );
    }

    // 3. Bare PROJECT INTO <global> reports ConstantExprInProjectIntoClause, not VariableUndeclared.
    let g = session
        .parse("FROM g IN events PROJECT INTO g")
        .unwrap()
        .sources[0]
        .binding
        .name;
    let mut opts = AnalysisOptions {
        default_scope: session.global_scope().clone(),
        default_event_type: session.options.default_event_type,
        ..Default::default()
    };
    opts.default_scope.declare(g, Type::Unspecified);

    for global_proj_sql in [
        "FROM e IN events WHERE g == 1 PROJECT INTO g",
        "FROM e IN events WHERE g == 1 PROJECT INTO (g)",
    ] {
        let q = session.parse(global_proj_sql).unwrap();
        let mut analysis = Analysis::new(session.arena_mut(), &opts);
        assert!(
            matches!(
                analysis.analyze_query(q),
                Err(AnalysisError::ConstantExprInProjectIntoClause(_, _))
            ),
            "expected ConstantExprInProjectIntoClause for: {global_proj_sql}"
        );
    }
}
