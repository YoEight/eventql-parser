# EventQL Parser Benchmarks

This directory contains the performance benchmark and heap allocation profiling suite for `eventql-parser`.

## What Is Measured

| Benchmark Group | Purpose |
| --- | --- |
| `stage_tokenize` | Lexical analysis (`Session::tokenize`) across 7 representative EventQL workloads |
| `stage_parse` | Lexing + parsing (`Session::parse`) across the same workloads (report derives parse-only `parse - tokenize`) |
| `stage_analyze` | Static analysis (`Session::run_static_analysis`) on pre-parsed `Query<Raw>` ASTs |
| `stage_full` | End-to-end `parse` + `run_static_analysis` pipeline |
| `expr_parse_only` | Isolated `Parser::parse_expr` on pre-tokenized expression slices |
| `scale_where_predicates` | Full pipeline scaling with `4, 16, 64, 128` WHERE conjuncts |
| `scale_projection_fields` | Full pipeline scaling with `4, 16, 64, 128` PROJECT INTO record fields |
| `scale_access_depth` | Full pipeline scaling with `2, 8, 24` nested dot-access levels |
| `scale_subquery_depth` | Full pipeline scaling with `1, 3, 6` nested subquery levels |
| `session_lifecycle` | `Session` initialization (`init_empty`, `init_stdlib`) and cold vs. warm 16-query reuse |
| `error_paths` | Lexer, parser, and static analysis failure paths |
| `alloc_profile` | Deterministic heap allocation counts, reallocations, total bytes, and peak live bytes for every benchmark above |

## Running Locally

### Single-Ref Profiling Report

```bash
cargo bench --bench pipeline
cargo bench --bench alloc_profile -- --output target/bench-report/alloc-current.json
python3 scripts/bench_report.py \
  --alloc-current target/bench-report/alloc-current.json \
  --out-dir target/bench-report
```

Open `target/bench-report/report.html` for the interactive report (including inline SVG charts and links to Criterion's plots) or read `target/bench-report/report.md`.

For faster iteration while optimizing, pass shorter sampling flags or a regex filter:

```bash
cargo bench --bench pipeline -- --warm-up-time 1 --measurement-time 2 --sample-size 30
```

### Comparing Against a Local Baseline

1. On the baseline commit/branch:
   ```bash
   cargo bench --bench pipeline -- --save-baseline base
   cargo bench --bench alloc_profile -- --output target/bench-report/alloc-baseline.json
   ```
2. After applying changes:
   ```bash
   cargo bench --bench pipeline -- --baseline base
   cargo bench --bench alloc_profile -- --output target/bench-report/alloc-current.json
   python3 scripts/bench_report.py \
     --alloc-baseline target/bench-report/alloc-baseline.json \
     --alloc-current target/bench-report/alloc-current.json \
     --baseline-ref base \
     --target-ref working-tree \
     --out-dir target/bench-report
   ```

## GitHub Actions Workflow (`Benchmarks`)

Trigger `.github/workflows/benchmark.yml` manually from **Actions → Benchmarks → Run workflow**:

- **`baseline_ref`** (default `master`): Compares the selected branch/ref against `baseline_ref` on the **same runner** to avoid cross-machine noise. Leave empty for a single-ref profiling report.
- **`profile`**: `quick` (~2m), `standard` (~5m), or `thorough` (~10m).
- **`filter`**: Optional Criterion regex filter (e.g., `stage_tokenize` or `scale_`).
- **`regression_threshold`** (default `5`): Slowdown percentage threshold for statistically significant regressions.
- **`fail_on_regression`** (default `false`): Fail the job when any benchmark regresses past the threshold.

Results are published directly in the **GitHub Actions Job Summary** and uploaded as a downloadable `benchmark-report-<run_number>` artifact containing `report.html`, `report.md`, `report.json`, allocation JSONs, and full Criterion HTML plots.
