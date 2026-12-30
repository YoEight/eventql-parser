mod corpus;

use corpus::{
    ERROR_WORKLOADS, EXPR_WORKLOADS, ErrorStage, SCALE_ACCESS_DEPTHS, SCALE_PROJECTION_SIZES,
    SCALE_SUBQUERY_DEPTHS, SCALE_WHERE_SIZES, WORKLOADS, build_stdlib_session, gen_access_depth,
    gen_projection_fields, gen_subquery_depth, gen_where_predicates,
};
use criterion::{BatchSize, BenchmarkId, Criterion, Throughput, criterion_group, criterion_main};
use eventql_parser::Session;
use eventql_parser::prelude::Parser;
use std::hint::black_box;

const BATCH_ITERS: u64 = 64;
const LARGE_BATCH_ITERS: u64 = 16;

fn bench_stage_tokenize(c: &mut Criterion) {
    let mut group = c.benchmark_group("stage_tokenize");
    let session = build_stdlib_session();

    for workload in WORKLOADS {
        group.throughput(Throughput::Bytes(workload.query.len() as u64));
        group.bench_with_input(
            BenchmarkId::from_parameter(workload.id),
            workload.query,
            |b, query| {
                b.iter(|| {
                    let tokens = session
                        .tokenize(black_box(query))
                        .expect("benchmark workload must tokenize");
                    black_box(tokens)
                });
            },
        );
    }

    group.finish();
}

fn bench_stage_parse(c: &mut Criterion) {
    let mut group = c.benchmark_group("stage_parse");

    for workload in WORKLOADS {
        group.throughput(Throughput::Bytes(workload.query.len() as u64));
        group.bench_with_input(
            BenchmarkId::from_parameter(workload.id),
            workload.query,
            |b, query| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| {
                        let parsed = session
                            .parse(black_box(query))
                            .expect("benchmark workload must parse");
                        black_box(parsed)
                    },
                    BatchSize::NumIterations(BATCH_ITERS),
                );
            },
        );
    }

    group.finish();
}

fn bench_stage_analyze(c: &mut Criterion) {
    let mut group = c.benchmark_group("stage_analyze");

    for workload in WORKLOADS {
        group.throughput(Throughput::Bytes(workload.query.len() as u64));
        group.bench_with_input(
            BenchmarkId::from_parameter(workload.id),
            workload.query,
            |b, query| {
                b.iter_batched(
                    || {
                        let mut session = build_stdlib_session();
                        let raw = session
                            .parse(query)
                            .expect("benchmark workload must parse before analysis");
                        (session, raw)
                    },
                    |(mut session, raw)| {
                        let typed = session
                            .run_static_analysis(black_box(raw))
                            .expect("benchmark workload must pass static analysis");
                        black_box(typed)
                    },
                    BatchSize::NumIterations(BATCH_ITERS),
                );
            },
        );
    }

    group.finish();
}

fn bench_stage_full(c: &mut Criterion) {
    let mut group = c.benchmark_group("stage_full");

    for workload in WORKLOADS {
        group.throughput(Throughput::Bytes(workload.query.len() as u64));
        group.bench_with_input(
            BenchmarkId::from_parameter(workload.id),
            workload.query,
            |b, query| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| {
                        let raw = session
                            .parse(black_box(query))
                            .expect("benchmark workload must parse");
                        let typed = session
                            .run_static_analysis(raw)
                            .expect("benchmark workload must pass static analysis");
                        black_box(typed)
                    },
                    BatchSize::NumIterations(BATCH_ITERS),
                );
            },
        );
    }

    group.finish();
}

fn bench_expr_parse_only(c: &mut Criterion) {
    let mut group = c.benchmark_group("expr_parse_only");
    let tokenizer_session = build_stdlib_session();

    for workload in EXPR_WORKLOADS {
        let tokens = tokenizer_session
            .tokenize(workload.expr)
            .expect("expression workload must tokenize");
        group.throughput(Throughput::Bytes(workload.expr.len() as u64));
        group.bench_with_input(
            BenchmarkId::from_parameter(workload.id),
            &tokens,
            |b, tokens| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| {
                        let mut parser = Parser::new(session.arena_mut(), black_box(tokens));
                        let expr = parser.parse_expr().expect("expression workload must parse");
                        black_box(expr)
                    },
                    BatchSize::NumIterations(BATCH_ITERS),
                );
            },
        );
    }

    group.finish();
}

fn bench_scaling_suite(c: &mut Criterion) {
    {
        let mut group = c.benchmark_group("scale_where_predicates");
        for &n in SCALE_WHERE_SIZES {
            let query = gen_where_predicates(n);
            group.throughput(Throughput::Bytes(query.len() as u64));
            group.bench_with_input(BenchmarkId::from_parameter(n), &query, |b, query| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| {
                        let raw = session
                            .parse(black_box(query))
                            .expect("scaling where query must parse");
                        let typed = session
                            .run_static_analysis(raw)
                            .expect("scaling where query must analyze");
                        black_box(typed)
                    },
                    BatchSize::NumIterations(LARGE_BATCH_ITERS),
                );
            });
        }
        group.finish();
    }

    {
        let mut group = c.benchmark_group("scale_projection_fields");
        for &n in SCALE_PROJECTION_SIZES {
            let query = gen_projection_fields(n);
            group.throughput(Throughput::Bytes(query.len() as u64));
            group.bench_with_input(BenchmarkId::from_parameter(n), &query, |b, query| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| {
                        let raw = session
                            .parse(black_box(query))
                            .expect("scaling projection query must parse");
                        let typed = session
                            .run_static_analysis(raw)
                            .expect("scaling projection query must analyze");
                        black_box(typed)
                    },
                    BatchSize::NumIterations(LARGE_BATCH_ITERS),
                );
            });
        }
        group.finish();
    }

    {
        let mut group = c.benchmark_group("scale_access_depth");
        for &depth in SCALE_ACCESS_DEPTHS {
            let query = gen_access_depth(depth);
            group.throughput(Throughput::Bytes(query.len() as u64));
            group.bench_with_input(BenchmarkId::from_parameter(depth), &query, |b, query| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| {
                        let raw = session
                            .parse(black_box(query))
                            .expect("scaling access query must parse");
                        let typed = session
                            .run_static_analysis(raw)
                            .expect("scaling access query must analyze");
                        black_box(typed)
                    },
                    BatchSize::NumIterations(LARGE_BATCH_ITERS),
                );
            });
        }
        group.finish();
    }

    {
        let mut group = c.benchmark_group("scale_subquery_depth");
        for &depth in SCALE_SUBQUERY_DEPTHS {
            let query = gen_subquery_depth(depth);
            group.throughput(Throughput::Bytes(query.len() as u64));
            group.bench_with_input(BenchmarkId::from_parameter(depth), &query, |b, query| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| {
                        let raw = session
                            .parse(black_box(query))
                            .expect("scaling subquery query must parse");
                        let typed = session
                            .run_static_analysis(raw)
                            .expect("scaling subquery query must analyze");
                        black_box(typed)
                    },
                    BatchSize::NumIterations(LARGE_BATCH_ITERS),
                );
            });
        }
        group.finish();
    }
}

fn bench_session_lifecycle(c: &mut Criterion) {
    let mut group = c.benchmark_group("session_lifecycle");

    group.bench_function("init_empty", |b| {
        b.iter(|| black_box(Session::builder().build()));
    });

    group.bench_function("init_stdlib", |b| {
        b.iter(|| black_box(Session::builder().use_stdlib().build()));
    });

    let sample_query = WORKLOADS
        .iter()
        .find(|w| w.id == "simple_filter")
        .expect("simple_filter workload must exist")
        .query;

    group.throughput(Throughput::Elements(16));
    group.bench_function("cold_session_16_queries", |b| {
        b.iter(|| {
            for _ in 0..16 {
                let mut session = Session::builder().use_stdlib().build();
                let raw = session
                    .parse(black_box(sample_query))
                    .expect("sample query must parse");
                let typed = session
                    .run_static_analysis(raw)
                    .expect("sample query must analyze");
                black_box(typed);
            }
        });
    });

    group.bench_function("warm_session_16_queries", |b| {
        b.iter_batched(
            build_stdlib_session,
            |mut session| {
                for _ in 0..16 {
                    let raw = session
                        .parse(black_box(sample_query))
                        .expect("sample query must parse");
                    let typed = session
                        .run_static_analysis(raw)
                        .expect("sample query must analyze");
                    black_box(typed);
                    session.arena_mut().free_space();
                }
            },
            BatchSize::NumIterations(LARGE_BATCH_ITERS),
        );
    });

    group.finish();
}

fn bench_error_paths(c: &mut Criterion) {
    let mut group = c.benchmark_group("error_paths");

    for workload in ERROR_WORKLOADS {
        group.throughput(Throughput::Bytes(workload.query.len() as u64));
        group.bench_with_input(
            BenchmarkId::from_parameter(workload.id),
            workload,
            |b, workload| {
                b.iter_batched(
                    build_stdlib_session,
                    |mut session| match workload.stage {
                        ErrorStage::Lexer => {
                            let err = session
                                .tokenize(black_box(workload.query))
                                .expect_err("lexer error workload must fail");
                            black_box(err);
                        }
                        ErrorStage::Parser => {
                            let err = session
                                .parse(black_box(workload.query))
                                .expect_err("parser error workload must fail");
                            black_box(err);
                        }
                        ErrorStage::Analysis => {
                            let raw = session
                                .parse(black_box(workload.query))
                                .expect("analysis error workload must parse");
                            let err = session
                                .run_static_analysis(raw)
                                .expect_err("analysis error workload must fail");
                            black_box(err);
                        }
                    },
                    BatchSize::NumIterations(BATCH_ITERS),
                );
            },
        );
    }

    group.finish();
}

criterion_group!(
    benches,
    bench_stage_tokenize,
    bench_stage_parse,
    bench_stage_analyze,
    bench_stage_full,
    bench_expr_parse_only,
    bench_scaling_suite,
    bench_session_lifecycle,
    bench_error_paths
);
criterion_main!(benches);
