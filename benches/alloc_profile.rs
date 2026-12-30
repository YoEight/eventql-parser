mod corpus;

use corpus::{
    ERROR_WORKLOADS, EXPR_WORKLOADS, ErrorStage, SCALE_ACCESS_DEPTHS, SCALE_PROJECTION_SIZES,
    SCALE_SUBQUERY_DEPTHS, SCALE_WHERE_SIZES, WORKLOADS, build_stdlib_session, gen_access_depth,
    gen_projection_fields, gen_subquery_depth, gen_where_predicates,
};
use eventql_parser::Session;
use eventql_parser::prelude::Parser;
use std::alloc::{GlobalAlloc, Layout, System};
use std::env;
use std::fmt::Write as _;
use std::fs;
use std::hint::black_box;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

struct CountingAllocator;

static ACTIVE: AtomicBool = AtomicBool::new(false);
static ALLOC_COUNT: AtomicUsize = AtomicUsize::new(0);
static DEALLOC_COUNT: AtomicUsize = AtomicUsize::new(0);
static REALLOC_COUNT: AtomicUsize = AtomicUsize::new(0);
static TOTAL_BYTES: AtomicUsize = AtomicUsize::new(0);
static LIVE_BYTES: AtomicUsize = AtomicUsize::new(0);
static PEAK_LIVE_BYTES: AtomicUsize = AtomicUsize::new(0);

#[global_allocator]
static GLOBAL: CountingAllocator = CountingAllocator;

fn record_live_increase(delta: usize) {
    let live = LIVE_BYTES.fetch_add(delta, Ordering::Relaxed) + delta;
    PEAK_LIVE_BYTES.fetch_max(live, Ordering::Relaxed);
}

fn record_live_decrease(delta: usize) {
    let mut cur = LIVE_BYTES.load(Ordering::Relaxed);
    while let Err(actual) = LIVE_BYTES.compare_exchange_weak(
        cur,
        cur.saturating_sub(delta),
        Ordering::Relaxed,
        Ordering::Relaxed,
    ) {
        cur = actual;
    }
}

// SAFETY: `CountingAllocator` delegates every allocation, deallocation, and reallocation
// directly to `std::alloc::System` with identical `Layout` and pointer arguments, performing
// only lock-free atomic counter updates that never allocate.
unsafe impl GlobalAlloc for CountingAllocator {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        // SAFETY: Delegates directly to the system allocator with the caller-supplied layout.
        let ptr = unsafe { System.alloc(layout) };
        if !ptr.is_null() && ACTIVE.load(Ordering::Relaxed) {
            ALLOC_COUNT.fetch_add(1, Ordering::Relaxed);
            TOTAL_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
            record_live_increase(layout.size());
        }
        ptr
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        // SAFETY: Delegates directly to the system allocator with the caller-supplied layout.
        let ptr = unsafe { System.alloc_zeroed(layout) };
        if !ptr.is_null() && ACTIVE.load(Ordering::Relaxed) {
            ALLOC_COUNT.fetch_add(1, Ordering::Relaxed);
            TOTAL_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
            record_live_increase(layout.size());
        }
        ptr
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        if ACTIVE.load(Ordering::Relaxed) {
            DEALLOC_COUNT.fetch_add(1, Ordering::Relaxed);
            record_live_decrease(layout.size());
        }
        // SAFETY: Delegates directly to the system allocator with the caller-supplied pointer and layout.
        unsafe { System.dealloc(ptr, layout) };
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        // SAFETY: Delegates directly to the system allocator with the caller-supplied arguments.
        let new_ptr = unsafe { System.realloc(ptr, layout, new_size) };
        if !new_ptr.is_null() && ACTIVE.load(Ordering::Relaxed) {
            REALLOC_COUNT.fetch_add(1, Ordering::Relaxed);
            TOTAL_BYTES.fetch_add(new_size, Ordering::Relaxed);
            if new_size >= layout.size() {
                record_live_increase(new_size - layout.size());
            } else {
                record_live_decrease(layout.size() - new_size);
            }
        }
        new_ptr
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct AllocStats {
    allocs: usize,
    deallocs: usize,
    reallocs: usize,
    total_bytes: usize,
    peak_live_bytes: usize,
    retained_bytes: usize,
}

fn measure_allocs<R>(f: impl FnOnce() -> R) -> AllocStats {
    ALLOC_COUNT.store(0, Ordering::SeqCst);
    DEALLOC_COUNT.store(0, Ordering::SeqCst);
    REALLOC_COUNT.store(0, Ordering::SeqCst);
    TOTAL_BYTES.store(0, Ordering::SeqCst);
    LIVE_BYTES.store(0, Ordering::SeqCst);
    PEAK_LIVE_BYTES.store(0, Ordering::SeqCst);

    ACTIVE.store(true, Ordering::SeqCst);
    let result = black_box(f());
    ACTIVE.store(false, Ordering::SeqCst);

    let stats = AllocStats {
        allocs: ALLOC_COUNT.load(Ordering::SeqCst),
        deallocs: DEALLOC_COUNT.load(Ordering::SeqCst),
        reallocs: REALLOC_COUNT.load(Ordering::SeqCst),
        total_bytes: TOTAL_BYTES.load(Ordering::SeqCst),
        peak_live_bytes: PEAK_LIVE_BYTES.load(Ordering::SeqCst),
        retained_bytes: LIVE_BYTES.load(Ordering::SeqCst),
    };

    drop(result);
    stats
}

struct AllocEntry {
    group: String,
    id: String,
    input_bytes: usize,
    stats: AllocStats,
}

fn collect_workload_allocs(entries: &mut Vec<AllocEntry>) {
    for workload in WORKLOADS {
        let len = workload.query.len();

        let session = build_stdlib_session();
        let tok_stats = measure_allocs(|| {
            session
                .tokenize(black_box(workload.query))
                .expect("workload must tokenize")
        });
        entries.push(AllocEntry {
            group: "stage_tokenize".to_owned(),
            id: workload.id.to_owned(),
            input_bytes: len,
            stats: tok_stats,
        });

        let mut session = build_stdlib_session();
        let parse_stats = measure_allocs(|| {
            session
                .parse(black_box(workload.query))
                .expect("workload must parse")
        });
        entries.push(AllocEntry {
            group: "stage_parse".to_owned(),
            id: workload.id.to_owned(),
            input_bytes: len,
            stats: parse_stats,
        });

        let mut session = build_stdlib_session();
        let raw = session
            .parse(workload.query)
            .expect("workload must parse before analysis");
        let analyze_stats = measure_allocs(|| {
            session
                .run_static_analysis(black_box(raw))
                .expect("workload must pass static analysis")
        });
        entries.push(AllocEntry {
            group: "stage_analyze".to_owned(),
            id: workload.id.to_owned(),
            input_bytes: len,
            stats: analyze_stats,
        });

        let mut session = build_stdlib_session();
        let full_stats = measure_allocs(|| {
            let raw = session
                .parse(black_box(workload.query))
                .expect("workload must parse");
            session
                .run_static_analysis(raw)
                .expect("workload must pass static analysis")
        });
        entries.push(AllocEntry {
            group: "stage_full".to_owned(),
            id: workload.id.to_owned(),
            input_bytes: len,
            stats: full_stats,
        });
    }
}

fn collect_expr_allocs(entries: &mut Vec<AllocEntry>) {
    let tok_session = build_stdlib_session();
    for workload in EXPR_WORKLOADS {
        let tokens = tok_session
            .tokenize(workload.expr)
            .expect("expr workload must tokenize");
        let mut session = build_stdlib_session();
        let stats = measure_allocs(|| {
            let mut parser = Parser::new(session.arena_mut(), black_box(&tokens));
            parser.parse_expr().expect("expr workload must parse")
        });
        entries.push(AllocEntry {
            group: "expr_parse_only".to_owned(),
            id: workload.id.to_owned(),
            input_bytes: workload.expr.len(),
            stats,
        });
    }
}

fn measure_full_query(query: &str) -> AllocStats {
    let mut session = build_stdlib_session();
    measure_allocs(|| {
        let raw = session
            .parse(black_box(query))
            .expect("scaling query must parse");
        session
            .run_static_analysis(raw)
            .expect("scaling query must analyze")
    })
}

fn collect_scaling_allocs(entries: &mut Vec<AllocEntry>) {
    for &n in SCALE_WHERE_SIZES {
        let query = gen_where_predicates(n);
        entries.push(AllocEntry {
            group: "scale_where_predicates".to_owned(),
            id: n.to_string(),
            input_bytes: query.len(),
            stats: measure_full_query(&query),
        });
    }

    for &n in SCALE_PROJECTION_SIZES {
        let query = gen_projection_fields(n);
        entries.push(AllocEntry {
            group: "scale_projection_fields".to_owned(),
            id: n.to_string(),
            input_bytes: query.len(),
            stats: measure_full_query(&query),
        });
    }

    for &depth in SCALE_ACCESS_DEPTHS {
        let query = gen_access_depth(depth);
        entries.push(AllocEntry {
            group: "scale_access_depth".to_owned(),
            id: depth.to_string(),
            input_bytes: query.len(),
            stats: measure_full_query(&query),
        });
    }

    for &depth in SCALE_SUBQUERY_DEPTHS {
        let query = gen_subquery_depth(depth);
        entries.push(AllocEntry {
            group: "scale_subquery_depth".to_owned(),
            id: depth.to_string(),
            input_bytes: query.len(),
            stats: measure_full_query(&query),
        });
    }
}

fn collect_lifecycle_and_error_allocs(entries: &mut Vec<AllocEntry>) {
    entries.push(AllocEntry {
        group: "session_lifecycle".to_owned(),
        id: "init_empty".to_owned(),
        input_bytes: 0,
        stats: measure_allocs(|| Session::builder().build()),
    });

    entries.push(AllocEntry {
        group: "session_lifecycle".to_owned(),
        id: "init_stdlib".to_owned(),
        input_bytes: 0,
        stats: measure_allocs(build_stdlib_session),
    });

    let sample_query = WORKLOADS
        .iter()
        .find(|w| w.id == "simple_filter")
        .expect("simple_filter workload must exist")
        .query;

    entries.push(AllocEntry {
        group: "session_lifecycle".to_owned(),
        id: "cold_session_16_queries".to_owned(),
        input_bytes: sample_query.len() * 16,
        stats: measure_allocs(|| {
            for _ in 0..16 {
                let mut session = build_stdlib_session();
                let raw = session
                    .parse(black_box(sample_query))
                    .expect("sample query must parse");
                let typed = session
                    .run_static_analysis(raw)
                    .expect("sample query must analyze");
                black_box(typed);
            }
        }),
    });

    let mut warm_session = build_stdlib_session();
    entries.push(AllocEntry {
        group: "session_lifecycle".to_owned(),
        id: "warm_session_16_queries".to_owned(),
        input_bytes: sample_query.len() * 16,
        stats: measure_allocs(|| {
            for _ in 0..16 {
                let raw = warm_session
                    .parse(black_box(sample_query))
                    .expect("sample query must parse");
                let typed = warm_session
                    .run_static_analysis(raw)
                    .expect("sample query must analyze");
                black_box(typed);
                warm_session.arena_mut().free_space();
            }
        }),
    });

    for workload in ERROR_WORKLOADS {
        let stats = match workload.stage {
            ErrorStage::Lexer => {
                let session = build_stdlib_session();
                measure_allocs(|| {
                    session
                        .tokenize(black_box(workload.query))
                        .expect_err("lexer error workload must fail")
                })
            }
            ErrorStage::Parser => {
                let mut session = build_stdlib_session();
                measure_allocs(|| {
                    session
                        .parse(black_box(workload.query))
                        .expect_err("parser error workload must fail")
                })
            }
            ErrorStage::Analysis => {
                let mut session = build_stdlib_session();
                let raw = session
                    .parse(workload.query)
                    .expect("analysis error workload must parse");
                measure_allocs(|| {
                    session
                        .run_static_analysis(raw)
                        .expect_err("analysis error workload must fail")
                })
            }
        };

        entries.push(AllocEntry {
            group: "error_paths".to_owned(),
            id: workload.id.to_owned(),
            input_bytes: workload.query.len(),
            stats,
        });
    }
}

fn json_escape(input: &str) -> String {
    let mut escaped = String::with_capacity(input.len() + 2);
    escaped.push('"');
    for ch in input.chars() {
        match ch {
            '"' => escaped.push_str("\\\""),
            '\\' => escaped.push_str("\\\\"),
            '\n' => escaped.push_str("\\n"),
            '\r' => escaped.push_str("\\r"),
            '\t' => escaped.push_str("\\t"),
            c if c.is_control() => {
                let _ = write!(escaped, "\\u{:04x}", c as u32);
            }
            c => escaped.push(c),
        }
    }
    escaped.push('"');
    escaped
}

fn render_json(entries: &[AllocEntry]) -> String {
    let mut out = String::from("{\n  \"schema_version\": 1,\n  \"workloads\": [\n");
    for (idx, w) in WORKLOADS.iter().enumerate() {
        let comma = if idx + 1 < WORKLOADS.len() { "," } else { "" };
        let _ = writeln!(
            out,
            "    {{\"id\": {}, \"category\": {}, \"description\": {}, \"input_bytes\": {}}}{}",
            json_escape(w.id),
            json_escape(w.category),
            json_escape(w.description),
            w.query.len(),
            comma
        );
    }
    out.push_str("  ],\n  \"expr_workloads\": [\n");
    for (idx, w) in EXPR_WORKLOADS.iter().enumerate() {
        let comma = if idx + 1 < EXPR_WORKLOADS.len() {
            ","
        } else {
            ""
        };
        let _ = writeln!(
            out,
            "    {{\"id\": {}, \"description\": {}, \"input_bytes\": {}}}{}",
            json_escape(w.id),
            json_escape(w.description),
            w.expr.len(),
            comma
        );
    }
    out.push_str("  ],\n  \"error_workloads\": [\n");
    for (idx, w) in ERROR_WORKLOADS.iter().enumerate() {
        let comma = if idx + 1 < ERROR_WORKLOADS.len() {
            ","
        } else {
            ""
        };
        let _ = writeln!(
            out,
            "    {{\"id\": {}, \"description\": {}, \"input_bytes\": {}}}{}",
            json_escape(w.id),
            json_escape(w.description),
            w.query.len(),
            comma
        );
    }
    out.push_str("  ],\n  \"entries\": [\n");
    for (idx, entry) in entries.iter().enumerate() {
        let comma = if idx + 1 < entries.len() { "," } else { "" };
        let _ = writeln!(
            out,
            "    {{\"group\": {}, \"id\": {}, \"input_bytes\": {}, \"allocs\": {}, \"deallocs\": {}, \"reallocs\": {}, \"total_bytes\": {}, \"peak_live_bytes\": {}, \"retained_bytes\": {}}}{}",
            json_escape(&entry.group),
            json_escape(&entry.id),
            entry.input_bytes,
            entry.stats.allocs,
            entry.stats.deallocs,
            entry.stats.reallocs,
            entry.stats.total_bytes,
            entry.stats.peak_live_bytes,
            entry.stats.retained_bytes,
            comma
        );
    }
    out.push_str("  ]\n}\n");
    out
}

fn print_table(entries: &[AllocEntry]) {
    println!(
        "{:<28} {:<26} {:>7} {:>8} {:>8} {:>11} {:>11}",
        "Group", "Workload", "In (B)", "Allocs", "Reallocs", "Total (B)", "Peak (B)"
    );
    println!("{}", "-".repeat(106));
    for entry in entries {
        println!(
            "{:<28} {:<26} {:>7} {:>8} {:>8} {:>11} {:>11}",
            entry.group,
            entry.id,
            entry.input_bytes,
            entry.stats.allocs,
            entry.stats.reallocs,
            entry.stats.total_bytes,
            entry.stats.peak_live_bytes
        );
    }
}

fn main() {
    let mut output_path: Option<PathBuf> = None;
    let mut json_stdout = false;

    let mut args = env::args().skip(1);
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--output" | "-o" => {
                if let Some(path) = args.next() {
                    output_path = Some(PathBuf::from(path));
                }
            }
            "--json" => json_stdout = true,
            _ => {
                // Ignore Cargo/Criterion flags (e.g. `--bench`, `--save-baseline`, `--baseline`)
                // so `cargo bench` across all targets succeeds cleanly.
            }
        }
    }

    let mut entries = Vec::new();
    collect_workload_allocs(&mut entries);
    collect_expr_allocs(&mut entries);
    collect_scaling_allocs(&mut entries);
    collect_lifecycle_and_error_allocs(&mut entries);

    let json = render_json(&entries);

    if let Some(path) = output_path {
        if let Some(parent) = path.parent()
            && !parent.as_os_str().is_empty()
        {
            fs::create_dir_all(parent).expect("failed to create output directory");
        }
        fs::write(&path, &json).expect("failed to write allocation profile JSON");
    }

    if json_stdout {
        print!("{json}");
    } else {
        print_table(&entries);
    }
}
