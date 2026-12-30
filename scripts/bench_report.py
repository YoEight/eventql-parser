#!/usr/bin/env python3
"""Generate comprehensive Markdown, HTML, and JSON benchmark reports for eventql-parser.

Reads Criterion JSON outputs (including optional baseline/change estimates) and
heap allocation profiler JSON outputs, computes derived per-stage breakdowns,
scaling linearity exponents, allocation amplification ratios, and automated
optimization insights.

Uses only the Python 3 standard library.
"""

from __future__ import annotations

import argparse
import datetime as dt
import html
import json
import math
import os
import platform
import subprocess
import sys
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any


WORKLOAD_ORDER = [
    "minimal",
    "simple_filter",
    "nested_fields_and_casts",
    "aggregation_group_having",
    "nested_subqueries",
    "heavy_comments_whitespace",
    "large_analytics_query",
]

SCALING_GROUPS = [
    ("scale_where_predicates", "WHERE Conjuncts", "predicates"),
    ("scale_projection_fields", "Projection Record Fields", "fields"),
    ("scale_access_depth", "Nested Dot-Access Depth", "levels"),
    ("scale_subquery_depth", "Nested Subquery Depth", "levels"),
]


@dataclass
class ChangeStats:
    mean_pct: float
    ci_lower_pct: float
    ci_upper_pct: float
    median_pct: float
    significant: bool
    status: str  # "regression", "improvement", "minor_slower", "minor_faster", "unchanged"


@dataclass
class BenchResult:
    group: str
    bench_id: str
    full_id: str
    directory: str
    mean_ns: float
    median_ns: float
    std_dev_ns: float
    ci_lower_ns: float
    ci_upper_ns: float
    throughput_bytes: int | None = None
    throughput_elements: int | None = None
    base_mean_ns: float | None = None
    base_median_ns: float | None = None
    change: ChangeStats | None = None

    @property
    def throughput_mib_s(self) -> float | None:
        if self.throughput_bytes and self.mean_ns > 0:
            bytes_per_sec = self.throughput_bytes / (self.mean_ns * 1e-9)
            return bytes_per_sec / (1024.0 * 1024.0)
        return None

    @property
    def queries_per_sec(self) -> float | None:
        if self.mean_ns > 0:
            return 1e9 / self.mean_ns
        return None


@dataclass
class AllocMetric:
    group: str
    bench_id: str
    input_bytes: int
    allocs: int
    deallocs: int
    reallocs: int
    total_bytes: int
    peak_live_bytes: int
    retained_bytes: int
    base_allocs: int | None = None
    base_reallocs: int | None = None
    base_total_bytes: int | None = None
    base_peak_live_bytes: int | None = None


@dataclass
class ReportData:
    generated_at: str
    target_ref: str
    baseline_ref: str | None
    rustc_version: str
    runner_info: str
    regression_threshold: float
    improvement_threshold: float
    benchmarks: dict[tuple[str, str], BenchResult] = field(default_factory=dict)
    allocs: dict[tuple[str, str], AllocMetric] = field(default_factory=dict)
    workload_meta: dict[str, dict[str, Any]] = field(default_factory=dict)
    expr_meta: dict[str, dict[str, Any]] = field(default_factory=dict)
    error_meta: dict[str, dict[str, Any]] = field(default_factory=dict)
    criterion_dir: Path = Path("target/criterion")


def fmt_time(ns: float | None) -> str:
    if ns is None:
        return "—"
    abs_ns = abs(ns)
    if abs_ns < 1_000:
        return f"{ns:.1f} ns"
    if abs_ns < 1_000_000:
        return f"{ns / 1_000:.2f} µs"
    if abs_ns < 1_000_000_000:
        return f"{ns / 1_000_000:.2f} ms"
    return f"{ns / 1_000_000_000:.3f} s"


def fmt_bytes(b: int | float | None) -> str:
    if b is None:
        return "—"
    val = float(b)
    if abs(val) < 1024:
        return f"{int(round(val)):,} B"
    if abs(val) < 1024 * 1024:
        return f"{val / 1024:.1f} KiB"
    return f"{val / (1024 * 1024):.2f} MiB"


def fmt_rate(qps: float | None) -> str:
    if qps is None:
        return "—"
    if qps >= 1_000_000:
        return f"{qps / 1_000_000:.2f}M/s"
    if qps >= 1_000:
        return f"{qps / 1_000:.1f}k/s"
    return f"{qps:.0f}/s"


def fmt_pct(pct: float, signed: bool = True) -> str:
    if signed:
        return f"{pct:+.2f}%"
    return f"{pct:.1f}%"


def fmt_int_delta(cur: int, base: int | None) -> str:
    if base is None:
        return f"{cur:,}"
    diff = cur - base
    if diff == 0:
        return f"{cur:,} (0)"
    return f"{cur:,} ({diff:+,})"


def fmt_bytes_delta(cur: int, base: int | None) -> str:
    if base is None:
        return fmt_bytes(cur)
    diff = cur - base
    if diff == 0:
        return f"{fmt_bytes(cur)} (0)"
    pct = (diff / base * 100.0) if base > 0 else 0.0
    sign = "+" if diff > 0 else "-"
    return f"{fmt_bytes(cur)} ({sign}{fmt_bytes(abs(diff))}, {pct:+.1f}%)"


def status_badge_md(change: ChangeStats | None) -> str:
    if change is None:
        return "—"
    if change.status == "regression":
        return f"🔴 **Regression** ({fmt_pct(change.mean_pct)})"
    if change.status == "improvement":
        return f"🟢 **Faster** ({fmt_pct(change.mean_pct)})"
    if change.status == "minor_slower":
        return f"🟡 Minor slower ({fmt_pct(change.mean_pct)})"
    if change.status == "minor_faster":
        return f"🔵 Minor faster ({fmt_pct(change.mean_pct)})"
    return f"⚪ Unchanged ({fmt_pct(change.mean_pct)})"


def classify_change(
    mean_ratio: float,
    ci_low_ratio: float,
    ci_high_ratio: float,
    median_ratio: float,
    reg_thresh: float,
    imp_thresh: float,
) -> ChangeStats:
    mean_pct = mean_ratio * 100.0
    ci_low_pct = ci_low_ratio * 100.0
    ci_high_pct = ci_high_ratio * 100.0
    median_pct = median_ratio * 100.0
    significant = ci_low_pct > 0.0 or ci_high_pct < 0.0

    if significant and mean_pct >= reg_thresh:
        status = "regression"
    elif significant and mean_pct <= -imp_thresh:
        status = "improvement"
    elif significant and mean_pct > 0.0:
        status = "minor_slower"
    elif significant and mean_pct < 0.0:
        status = "minor_faster"
    else:
        status = "unchanged"

    return ChangeStats(
        mean_pct=mean_pct,
        ci_lower_pct=ci_low_pct,
        ci_upper_pct=ci_high_pct,
        median_pct=median_pct,
        significant=significant,
        status=status,
    )


def load_criterion(
    criterion_dir: Path,
    baseline_name: str,
    reg_thresh: float,
    imp_thresh: float,
) -> dict[tuple[str, str], BenchResult]:
    results: dict[tuple[str, str], BenchResult] = {}
    if not criterion_dir.exists():
        return results

    for bench_json in sorted(criterion_dir.rglob("new/benchmark.json")):
        bench_dir = bench_json.parent.parent
        new_est_path = bench_dir / "new" / "estimates.json"
        if not new_est_path.exists():
            continue

        meta = json.loads(bench_json.read_text(encoding="utf-8"))
        new_est = json.loads(new_est_path.read_text(encoding="utf-8"))

        group = meta.get("group_id") or ""
        func_id = meta.get("function_id")
        val_str = meta.get("value_str")
        if func_id and val_str:
            bench_id = f"{func_id}/{val_str}"
        else:
            bench_id = str(val_str or func_id or bench_dir.name)

        throughput = meta.get("throughput") or {}
        tp_bytes = throughput.get("Bytes") if isinstance(throughput, dict) else None
        tp_elems = throughput.get("Elements") if isinstance(throughput, dict) else None

        mean_obj = new_est["mean"]
        median_obj = new_est["median"]
        std_dev_obj = new_est["std_dev"]
        ci = mean_obj["confidence_interval"]

        base_mean_ns: float | None = None
        base_median_ns: float | None = None
        change_stats: ChangeStats | None = None

        base_est_path = bench_dir / baseline_name / "estimates.json"
        if base_est_path.exists():
            base_est = json.loads(base_est_path.read_text(encoding="utf-8"))
            base_mean_ns = float(base_est["mean"]["point_estimate"])
            base_median_ns = float(base_est["median"]["point_estimate"])

        change_est_path = bench_dir / "change" / "estimates.json"
        if change_est_path.exists() and base_mean_ns is not None:
            ch = json.loads(change_est_path.read_text(encoding="utf-8"))
            ch_mean = ch["mean"]
            ch_ci = ch_mean["confidence_interval"]
            ch_med = ch["median"]
            change_stats = classify_change(
                float(ch_mean["point_estimate"]),
                float(ch_ci["lower_bound"]),
                float(ch_ci["upper_bound"]),
                float(ch_med["point_estimate"]),
                reg_thresh,
                imp_thresh,
            )

        rel_dir = str(bench_dir.relative_to(criterion_dir))
        results[(group, bench_id)] = BenchResult(
            group=group,
            bench_id=bench_id,
            full_id=meta.get("full_id") or f"{group}/{bench_id}",
            directory=rel_dir,
            mean_ns=float(mean_obj["point_estimate"]),
            median_ns=float(median_obj["point_estimate"]),
            std_dev_ns=float(std_dev_obj["point_estimate"]),
            ci_lower_ns=float(ci["lower_bound"]),
            ci_upper_ns=float(ci["upper_bound"]),
            throughput_bytes=int(tp_bytes) if tp_bytes is not None else None,
            throughput_elements=int(tp_elems) if tp_elems is not None else None,
            base_mean_ns=base_mean_ns,
            base_median_ns=base_median_ns,
            change=change_stats,
        )

    return results


def load_allocs(
    current_path: Path | None, baseline_path: Path | None
) -> tuple[
    dict[tuple[str, str], AllocMetric],
    dict[str, dict[str, Any]],
    dict[str, dict[str, Any]],
    dict[str, dict[str, Any]],
]:
    metrics: dict[tuple[str, str], AllocMetric] = {}
    workload_meta: dict[str, dict[str, Any]] = {}
    expr_meta: dict[str, dict[str, Any]] = {}
    error_meta: dict[str, dict[str, Any]] = {}

    if not current_path or not current_path.exists():
        return metrics, workload_meta, expr_meta, error_meta

    cur_data = json.loads(current_path.read_text(encoding="utf-8"))
    for w in cur_data.get("workloads", []):
        workload_meta[w["id"]] = w
    for w in cur_data.get("expr_workloads", []):
        expr_meta[w["id"]] = w
    for w in cur_data.get("error_workloads", []):
        error_meta[w["id"]] = w

    base_map: dict[tuple[str, str], dict[str, Any]] = {}
    if baseline_path and baseline_path.exists():
        base_data = json.loads(baseline_path.read_text(encoding="utf-8"))
        for e in base_data.get("entries", []):
            base_map[(e["group"], e["id"])] = e

    for e in cur_data.get("entries", []):
        key = (e["group"], e["id"])
        base = base_map.get(key)
        metrics[key] = AllocMetric(
            group=e["group"],
            bench_id=e["id"],
            input_bytes=int(e["input_bytes"]),
            allocs=int(e["allocs"]),
            deallocs=int(e["deallocs"]),
            reallocs=int(e["reallocs"]),
            total_bytes=int(e["total_bytes"]),
            peak_live_bytes=int(e["peak_live_bytes"]),
            retained_bytes=int(e["retained_bytes"]),
            base_allocs=int(base["allocs"]) if base else None,
            base_reallocs=int(base["reallocs"]) if base else None,
            base_total_bytes=int(base["total_bytes"]) if base else None,
            base_peak_live_bytes=int(base["peak_live_bytes"]) if base else None,
        )

    return metrics, workload_meta, expr_meta, error_meta


def compute_stage_breakdown(data: ReportData) -> list[dict[str, Any]]:
    rows: list[dict[str, Any]] = []
    seen = set()
    ordered_ids = list(WORKLOAD_ORDER)
    for grp, bid in data.benchmarks:
        if grp in ("stage_tokenize", "stage_parse", "stage_analyze", "stage_full") and bid not in ordered_ids:
            ordered_ids.append(bid)

    for wid in ordered_ids:
        tok = data.benchmarks.get(("stage_tokenize", wid))
        prs = data.benchmarks.get(("stage_parse", wid))
        ana = data.benchmarks.get(("stage_analyze", wid))
        ful = data.benchmarks.get(("stage_full", wid))
        if not any((tok, prs, ana, ful)) or wid in seen:
            continue
        seen.add(wid)

        tok_ns = tok.mean_ns if tok else None
        prs_ns = prs.mean_ns if prs else None
        ana_ns = ana.mean_ns if ana else None
        ful_ns = ful.mean_ns if ful else None

        parse_only_ns = (
            max(0.0, prs_ns - tok_ns)
            if (prs_ns is not None and tok_ns is not None)
            else None
        )

        sum_ns = sum(v for v in (tok_ns, parse_only_ns, ana_ns) if v is not None)
        tok_pct = (tok_ns / sum_ns * 100.0) if (tok_ns is not None and sum_ns > 0) else 0.0
        prs_pct = (parse_only_ns / sum_ns * 100.0) if (parse_only_ns is not None and sum_ns > 0) else 0.0
        ana_pct = (ana_ns / sum_ns * 100.0) if (ana_ns is not None and sum_ns > 0) else 0.0

        input_bytes = (
            (ful and ful.throughput_bytes)
            or (tok and tok.throughput_bytes)
            or (prs and prs.throughput_bytes)
            or (ana and ana.throughput_bytes)
            or data.workload_meta.get(wid, {}).get("input_bytes")
            or 0
        )

        a_tok = data.allocs.get(("stage_tokenize", wid))
        a_prs = data.allocs.get(("stage_parse", wid))
        a_ana = data.allocs.get(("stage_analyze", wid))
        a_ful = data.allocs.get(("stage_full", wid))

        parse_only_allocs = (
            max(0, a_prs.allocs - a_tok.allocs) if (a_prs and a_tok) else None
        )
        parse_only_bytes = (
            max(0, a_prs.total_bytes - a_tok.total_bytes) if (a_prs and a_tok) else None
        )

        rows.append(
            {
                "id": wid,
                "category": data.workload_meta.get(wid, {}).get("category", ""),
                "description": data.workload_meta.get(wid, {}).get("description", ""),
                "input_bytes": input_bytes,
                "tokenize_ns": tok_ns,
                "parse_total_ns": prs_ns,
                "parse_only_ns": parse_only_ns,
                "analyze_ns": ana_ns,
                "full_ns": ful_ns,
                "tok_pct": tok_pct,
                "parse_pct": prs_pct,
                "analyze_pct": ana_pct,
                "full_mib_s": ful.throughput_mib_s if ful else None,
                "full_qps": ful.queries_per_sec if ful else None,
                "full_change": ful.change if ful else None,
                "alloc_tok": a_tok,
                "alloc_parse": a_prs,
                "alloc_parse_only_count": parse_only_allocs,
                "alloc_parse_only_bytes": parse_only_bytes,
                "alloc_analyze": a_ana,
                "alloc_full": a_ful,
            }
        )
    return rows


def compute_scaling_analysis(data: ReportData) -> list[dict[str, Any]]:
    suites = []
    for group_id, title, unit in SCALING_GROUPS:
        points = []
        for (grp, bid), res in data.benchmarks.items():
            if grp != group_id:
                continue
            try:
                n = int(bid)
            except ValueError:
                continue
            alloc = data.allocs.get((grp, bid))
            points.append(
                {
                    "n": n,
                    "input_bytes": res.throughput_bytes or (alloc.input_bytes if alloc else 0),
                    "mean_ns": res.mean_ns,
                    "median_ns": res.median_ns,
                    "ns_per_item": res.mean_ns / n if n > 0 else 0.0,
                    "mib_s": res.throughput_mib_s,
                    "change": res.change,
                    "allocs": alloc.allocs if alloc else None,
                    "reallocs": alloc.reallocs if alloc else None,
                    "total_bytes": alloc.total_bytes if alloc else None,
                    "peak_live_bytes": alloc.peak_live_bytes if alloc else None,
                }
            )
        points.sort(key=lambda p: p["n"])
        if not points:
            continue

        exponent: float | None = None
        classification = "Insufficient data"
        if len(points) >= 2 and points[0]["mean_ns"] > 0 and points[-1]["n"] > points[0]["n"]:
            n_ratio = points[-1]["n"] / points[0]["n"]
            t_ratio = points[-1]["mean_ns"] / points[0]["mean_ns"]
            if t_ratio > 0 and n_ratio > 1:
                exponent = math.log(t_ratio) / math.log(n_ratio)
                if exponent <= 1.15:
                    classification = f"Linear (O(n^{exponent:.2f}))"
                elif exponent <= 1.45:
                    classification = f"Slightly super-linear (O(n^{exponent:.2f}))"
                else:
                    classification = f"Super-linear hotspot (O(n^{exponent:.2f}))"

        suites.append(
            {
                "group": group_id,
                "title": title,
                "unit": unit,
                "points": points,
                "exponent": exponent,
                "classification": classification,
            }
        )
    return suites


def compute_insights(
    data: ReportData,
    stage_rows: list[dict[str, Any]],
    scaling_suites: list[dict[str, Any]],
) -> list[dict[str, str]]:
    insights: list[dict[str, str]] = []

    # 1. Dominant pipeline stage across representative workloads
    valid_stages = [
        r
        for r in stage_rows
        if r["tokenize_ns"] is not None
        and r["parse_only_ns"] is not None
        and r["analyze_ns"] is not None
    ]
    if valid_stages:
        avg_tok = sum(r["tok_pct"] for r in valid_stages) / len(valid_stages)
        avg_prs = sum(r["parse_pct"] for r in valid_stages) / len(valid_stages)
        avg_ana = sum(r["analyze_pct"] for r in valid_stages) / len(valid_stages)
        stages_sorted = sorted(
            [("Lexing (`tokenize`)", avg_tok), ("Parsing (`parse - tokenize`)", avg_prs), ("Static Analysis (`run_static_analysis`)", avg_ana)],
            key=lambda x: x[1],
            reverse=True,
        )
        top_stage, top_pct = stages_sorted[0]
        insights.append(
            {
                "severity": "info",
                "title": f"Primary CPU time share: {top_stage} ({top_pct:.1f}% average)",
                "detail": (
                    f"Across {len(valid_stages)} representative queries, average stage time split is "
                    f"Lexing {avg_tok:.1f}% / Parsing {avg_prs:.1f}% / Static Analysis {avg_ana:.1f}%."
                ),
            }
        )

    # 2. Lexer Vec reallocation hotspot
    tok_reallocs = [
        (r["id"], r["alloc_tok"].reallocs, r["alloc_tok"].total_bytes, r["alloc_tok"].peak_live_bytes)
        for r in stage_rows
        if r["alloc_tok"] and r["alloc_tok"].reallocs >= 3
    ]
    if tok_reallocs:
        worst = max(tok_reallocs, key=lambda x: x[1])
        insights.append(
            {
                "severity": "opportunity",
                "title": f"Lexer token vector reallocates up to {worst[1]}× per query",
                "detail": (
                    f"On `{worst[0]}`, `tokenize` performs {worst[1]} reallocations ({fmt_bytes(worst[2])} total allocated "
                    f"for {fmt_bytes(worst[3])} peak live). Pre-sizing `Vec::with_capacity` from input length in `src/lexer.rs` "
                    f"would eliminate repeated buffer growth and copies."
                ),
            }
        )

    # 3. Allocation amplification & dominant allocating stage
    alloc_rows = [r for r in stage_rows if r["alloc_full"] and r["input_bytes"] > 0]
    if alloc_rows:
        worst_amp = max(
            alloc_rows,
            key=lambda r: r["alloc_full"].total_bytes / r["input_bytes"],
        )
        amp_ratio = worst_amp["alloc_full"].total_bytes / worst_amp["input_bytes"]
        total_full_allocs = sum(r["alloc_full"].allocs for r in alloc_rows)
        total_parse_only_allocs = sum(
            r["alloc_parse_only_count"] or 0 for r in alloc_rows
        )
        total_ana_allocs = sum(
            r["alloc_analyze"].allocs for r in alloc_rows if r["alloc_analyze"]
        )
        parse_share = (
            total_parse_only_allocs / total_full_allocs * 100.0 if total_full_allocs > 0 else 0.0
        )
        ana_share = (
            total_ana_allocs / total_full_allocs * 100.0 if total_full_allocs > 0 else 0.0
        )
        insights.append(
            {
                "severity": "opportunity",
                "title": f"Peak allocation amplification: {amp_ratio:.1f}× input size (`{worst_amp['id']}`)",
                "detail": (
                    f"`{worst_amp['id']}` ({worst_amp['input_bytes']} B input) allocates "
                    f"{fmt_bytes(worst_amp['alloc_full'].total_bytes)} across {worst_amp['alloc_full'].allocs} allocs "
                    f"+ {worst_amp['alloc_full'].reallocs} reallocs. Across the corpus, parse-only accounts for "
                    f"~{parse_share:.0f}% of alloc calls and static analysis ~{ana_share:.0f}%."
                ),
            }
        )

    # 4. Session init vs reuse overhead
    cold = data.benchmarks.get(("session_lifecycle", "cold_session_16_queries"))
    warm = data.benchmarks.get(("session_lifecycle", "warm_session_16_queries"))
    init_stdlib = data.benchmarks.get(("session_lifecycle", "init_stdlib"))
    a_cold = data.allocs.get(("session_lifecycle", "cold_session_16_queries"))
    a_warm = data.allocs.get(("session_lifecycle", "warm_session_16_queries"))
    if cold and warm and warm.mean_ns > 0:
        speedup = cold.mean_ns / warm.mean_ns
        detail = (
            f"Reusing a `Session` with `arena_mut().free_space()` across 16 queries is {speedup:.2f}× faster "
            f"({fmt_time(warm.mean_ns)} vs {fmt_time(cold.mean_ns)})"
        )
        if init_stdlib:
            detail += f"; single `use_stdlib().build()` takes {fmt_time(init_stdlib.mean_ns)}"
        if a_cold and a_warm:
            alloc_reduction = (1.0 - a_warm.allocs / a_cold.allocs) * 100.0 if a_cold.allocs else 0.0
            if a_warm.peak_live_bytes > a_cold.peak_live_bytes:
                peak_note = (
                    f"though peak live memory grows ({fmt_bytes(a_warm.peak_live_bytes)} vs "
                    f"{fmt_bytes(a_cold.peak_live_bytes)}) across reused queries."
                )
            else:
                peak_note = (
                    f"and lowers peak live memory ({fmt_bytes(a_warm.peak_live_bytes)} vs "
                    f"{fmt_bytes(a_cold.peak_live_bytes)}) with bounded arena reuse."
                )
            detail += (
                f" and cuts heap allocs by {alloc_reduction:.1f}% ({a_warm.allocs:,} vs {a_cold.allocs:,}), "
                f"{peak_note}"
            )
        else:
            detail += "."
        insights.append(
            {
                "severity": "opportunity",
                "title": f"Session reuse yields {speedup:.2f}× speedup over cold per-query sessions",
                "detail": detail,
            }
        )

    # 5. Scaling behavior flags
    for suite in scaling_suites:
        exp = suite["exponent"]
        if exp is None:
            continue
        if exp > 1.25:
            insights.append(
                {
                    "severity": "warning",
                    "title": f"Super-linear scaling in {suite['title']}: O(n^{exp:.2f})",
                    "detail": (
                        f"Per-item cost rises from {fmt_time(suite['points'][0]['ns_per_item'])} "
                        f"at n={suite['points'][0]['n']} to {fmt_time(suite['points'][-1]['ns_per_item'])} "
                        f"at n={suite['points'][-1]['n']}. Investigate quadratic loops or map/arena rehashing."
                    ),
                }
            )

    # 6. Comment & whitespace throughput comparison
    tok_comment = data.benchmarks.get(("stage_tokenize", "heavy_comments_whitespace"))
    tok_large = data.benchmarks.get(("stage_tokenize", "large_analytics_query"))
    if tok_comment and tok_large and tok_comment.throughput_mib_s and tok_large.throughput_mib_s:
        ratio = tok_comment.throughput_mib_s / tok_large.throughput_mib_s
        insights.append(
            {
                "severity": "info",
                "title": f"Comment-heavy lexing throughput: {tok_comment.throughput_mib_s:.1f} MiB/s ({ratio:.2f}× vs code-dense query)",
                "detail": (
                    f"`heavy_comments_whitespace` lexes at {tok_comment.throughput_mib_s:.1f} MiB/s "
                    f"vs {tok_large.throughput_mib_s:.1f} MiB/s on `large_analytics_query`."
                ),
            }
        )

    return insights


def bar_ascii(tok_pct: float, parse_pct: float, ana_pct: float, width: int = 20) -> str:
    if tok_pct + parse_pct + ana_pct <= 0.0:
        return "—"
    t = max(0, round(tok_pct / 100.0 * width))
    p = max(0, round(parse_pct / 100.0 * width))
    a = max(0, width - t - p)
    if t + p > width:
        p = max(0, width - t)
        a = 0
    return f"`{'█' * t}{'▓' * p}{'░' * a}`"


def render_markdown(
    data: ReportData,
    stage_rows: list[dict[str, Any]],
    scaling_suites: list[dict[str, Any]],
    insights: list[dict[str, str]],
) -> str:
    lines: list[str] = []
    has_baseline = any(b.change is not None for b in data.benchmarks.values())

    regressions = sorted(
        [b for b in data.benchmarks.values() if b.change and b.change.status == "regression"],
        key=lambda b: b.change.mean_pct if b.change else 0.0,
        reverse=True,
    )
    improvements = sorted(
        [b for b in data.benchmarks.values() if b.change and b.change.status == "improvement"],
        key=lambda b: b.change.mean_pct if b.change else 0.0,
    )

    alloc_regressions = [
        a
        for a in data.allocs.values()
        if a.base_allocs is not None
        and (a.allocs > a.base_allocs or (a.base_total_bytes is not None and a.total_bytes > a.base_total_bytes))
    ]

    lines.append("# EventQL Parser Performance Report")
    lines.append("")
    if has_baseline:
        if regressions:
            lines.append(
                f"> **Status: 🔴 {len(regressions)} regression(s) detected** "
                f"(threshold: `+{data.regression_threshold:.1f}%`, 95% CI excluding 0) | "
                f"**🟢 {len(improvements)} improvement(s)** | "
                f"**{len(data.benchmarks)} total benchmarks**"
            )
        else:
            lines.append(
                f"> **Status: ✅ No statistically significant regressions detected** "
                f"(threshold: `+{data.regression_threshold:.1f}%`) | "
                f"**🟢 {len(improvements)} improvement(s)** | "
                f"**{len(data.benchmarks)} total benchmarks**"
            )
    else:
        lines.append(
            f"> **Status: 📊 Single-ref profiling run** (no baseline comparison) | "
            f"**{len(data.benchmarks)} timing benchmarks** | **{len(data.allocs)} allocation profiles**"
        )
    lines.append("")

    # Metadata block
    lines.append("| Property | Value |")
    lines.append("| --- | --- |")
    lines.append(f"| Target Ref | `{data.target_ref}` |")
    if data.baseline_ref:
        lines.append(f"| Baseline Ref | `{data.baseline_ref}` |")
    lines.append(f"| Generated (UTC) | `{data.generated_at}` |")
    lines.append(f"| Rust Toolchain | `{data.rustc_version}` |")
    lines.append(f"| Runner / Host | `{data.runner_info}` |")
    lines.append("")

    # Regressions & Improvements highlight
    if has_baseline:
        lines.append("## Regression & Improvement Summary")
        lines.append("")
        if regressions:
            lines.append("### 🔴 Regressions")
            lines.append("")
            lines.append("| Benchmark | Baseline | Current | Change (95% CI) |")
            lines.append("| --- | ---: | ---: | --- |")
            for b in regressions:
                assert b.change is not None
                lines.append(
                    f"| `{b.full_id}` | {fmt_time(b.base_mean_ns)} | {fmt_time(b.mean_ns)} | "
                    f"**{fmt_pct(b.change.mean_pct)}** [{fmt_pct(b.change.ci_lower_pct)}, {fmt_pct(b.change.ci_upper_pct)}] |"
                )
            lines.append("")

        if improvements:
            lines.append("### 🟢 Improvements")
            lines.append("")
            lines.append("| Benchmark | Baseline | Current | Change (95% CI) |")
            lines.append("| --- | ---: | ---: | --- |")
            for b in improvements:
                assert b.change is not None
                lines.append(
                    f"| `{b.full_id}` | {fmt_time(b.base_mean_ns)} | {fmt_time(b.mean_ns)} | "
                    f"**{fmt_pct(b.change.mean_pct)}** [{fmt_pct(b.change.ci_lower_pct)}, {fmt_pct(b.change.ci_upper_pct)}] |"
                )
            lines.append("")

        if not regressions and not improvements:
            lines.append(
                f"All {len(data.benchmarks)} benchmarks are within ±{data.regression_threshold:.1f}% "
                f"of baseline (or within measurement noise)."
            )
            lines.append("")

        if alloc_regressions:
            lines.append("### 📦 Deterministic Allocation Increases vs Baseline")
            lines.append("")
            lines.append("| Benchmark | Allocs (Δ) | Reallocs (Δ) | Total Bytes (Δ) | Peak Live (Δ) |")
            lines.append("| --- | ---: | ---: | ---: | ---: |")
            for a in sorted(alloc_regressions, key=lambda x: x.total_bytes - (x.base_total_bytes or 0), reverse=True)[:15]:
                lines.append(
                    f"| `{a.group}/{a.bench_id}` | {fmt_int_delta(a.allocs, a.base_allocs)} | "
                    f"{fmt_int_delta(a.reallocs, a.base_reallocs)} | "
                    f"{fmt_bytes_delta(a.total_bytes, a.base_total_bytes)} | "
                    f"{fmt_bytes_delta(a.peak_live_bytes, a.base_peak_live_bytes)} |"
                )
            lines.append("")

    # Automated Optimization Insights
    if insights:
        lines.append("## Optimization Opportunities & Key Findings")
        lines.append("")
        icon_map = {"opportunity": "💡", "warning": "⚠️", "info": "ℹ️"}
        for item in insights:
            icon = icon_map.get(item["severity"], "•")
            lines.append(f"- {icon} **{item['title']}** — {item['detail']}")
        lines.append("")

    # Stage-by-stage breakdown
    if stage_rows:
        lines.append("## Pipeline Stage Breakdown (Where Time Goes)")
        lines.append("")
        lines.append(
            "Legend: `█` Lexing (`tokenize`) · `▓` Parsing (derived `parse - tokenize`) · "
            "`░` Static Analysis (`run_static_analysis`)"
        )
        lines.append("")
        header = "| Workload | Size | Lex (`tokenize`) | Parse (derived) | Analyze | Full Pipeline | Throughput | Split (Lex / Parse / Ana) |"
        sep = "| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |"
        if has_baseline:
            header += " Full Δ |"
            sep += " --- |"
        lines.append(header)
        lines.append(sep)
        for r in stage_rows:
            tp = f"{r['full_mib_s']:.1f} MiB/s ({fmt_rate(r['full_qps'])})" if r["full_mib_s"] else "—"
            split = (
                f"{bar_ascii(r['tok_pct'], r['parse_pct'], r['analyze_pct'], 15)} "
                f"{r['tok_pct']:.0f}% / {r['parse_pct']:.0f}% / {r['analyze_pct']:.0f}%"
            )
            row = (
                f"| `{r['id']}` | {r['input_bytes']} B | "
                f"{fmt_time(r['tokenize_ns'])} | {fmt_time(r['parse_only_ns'])} | "
                f"{fmt_time(r['analyze_ns'])} | **{fmt_time(r['full_ns'])}** | {tp} | {split} |"
            )
            if has_baseline:
                row += f" {status_badge_md(r['full_change'])} |"
            lines.append(row)
        lines.append("")

    # Heap allocation breakdown
    if any(r["alloc_full"] for r in stage_rows):
        lines.append("## Heap Allocation Breakdown (Where Memory Goes)")
        lines.append("")
        lines.append(
            "| Workload | Input | Lex (allocs / reallocs / bytes) | Parse-only (allocs / bytes) | "
            "Analyze (allocs / bytes) | Full Allocs | Full Bytes | Peak Live | Amp. |"
        )
        lines.append("| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |")
        for r in stage_rows:
            a_tok = r["alloc_tok"]
            a_ana = r["alloc_analyze"]
            a_ful = r["alloc_full"]
            if not a_ful:
                continue
            tok_col = (
                f"{a_tok.allocs} / {a_tok.reallocs} / {fmt_bytes(a_tok.total_bytes)}"
                if a_tok
                else "—"
            )
            prs_col = (
                f"{r['alloc_parse_only_count']} / {fmt_bytes(r['alloc_parse_only_bytes'])}"
                if r["alloc_parse_only_count"] is not None
                else "—"
            )
            ana_col = (
                f"{a_ana.allocs} / {fmt_bytes(a_ana.total_bytes)}" if a_ana else "—"
            )
            amp = f"{a_ful.total_bytes / r['input_bytes']:.1f}×" if r["input_bytes"] > 0 else "—"
            lines.append(
                f"| `{r['id']}` | {r['input_bytes']} B | {tok_col} | {prs_col} | {ana_col} | "
                f"{fmt_int_delta(a_ful.allocs, a_ful.base_allocs)} | "
                f"{fmt_bytes_delta(a_ful.total_bytes, a_ful.base_total_bytes)} | "
                f"{fmt_bytes(a_ful.peak_live_bytes)} | {amp} |"
            )
        lines.append("")

    # Scaling curves
    if scaling_suites:
        lines.append("## Scaling Characteristics")
        lines.append("")
        for suite in scaling_suites:
            lines.append(f"### {suite['title']} — {suite['classification']}")
            lines.append("")
            hdr = f"| N ({suite['unit']}) | Input | Full Time | Per Item | Throughput | Allocs / Reallocs | Total Bytes |"
            sep = "| ---: | ---: | ---: | ---: | ---: | ---: | ---: |"
            if has_baseline:
                hdr += " vs Baseline |"
                sep += " --- |"
            lines.append(hdr)
            lines.append(sep)
            for pt in suite["points"]:
                tp = f"{pt['mib_s']:.1f} MiB/s" if pt["mib_s"] else "—"
                al = f"{pt['allocs']:,} / {pt['reallocs']:,}" if pt["allocs"] is not None else "—"
                row = (
                    f"| {pt['n']} | {pt['input_bytes']} B | {fmt_time(pt['mean_ns'])} | "
                    f"{fmt_time(pt['ns_per_item'])} | {tp} | {al} | {fmt_bytes(pt['total_bytes'])} |"
                )
                if has_baseline:
                    row += f" {status_badge_md(pt['change'])} |"
                lines.append(row)
            lines.append("")

    # Isolated expr_parse_only, session_lifecycle, error_paths
    for group_id, title in [
        ("expr_parse_only", "Isolated Expression Parsing (`Parser::parse_expr`)"),
        ("session_lifecycle", "Session Lifecycle & Arena Reuse"),
        ("error_paths", "Error Paths"),
    ]:
        items = sorted(
            [b for (g, _), b in data.benchmarks.items() if g == group_id],
            key=lambda b: b.bench_id,
        )
        if not items:
            continue
        lines.append(f"## {title}")
        lines.append("")
        hdr = "| Benchmark | Mean | Median | Throughput | Allocs / Reallocs | Total Bytes |"
        sep = "| --- | ---: | ---: | ---: | ---: | ---: |"
        if has_baseline:
            hdr += " vs Baseline |"
            sep += " --- |"
        lines.append(hdr)
        lines.append(sep)
        for b in items:
            a = data.allocs.get((group_id, b.bench_id))
            if b.throughput_mib_s:
                tp = f"{b.throughput_mib_s:.1f} MiB/s"
            elif b.throughput_elements and b.mean_ns > 0:
                tp = fmt_rate(b.throughput_elements / (b.mean_ns * 1e-9))
            else:
                tp = fmt_rate(b.queries_per_sec)
            al = f"{a.allocs:,} / {a.reallocs:,}" if a else "—"
            tb = fmt_bytes(a.total_bytes) if a else "—"
            row = (
                f"| `{b.bench_id}` | {fmt_time(b.mean_ns)} | {fmt_time(b.median_ns)} | "
                f"{tp} | {al} | {tb} |"
            )
            if has_baseline:
                row += f" {status_badge_md(b.change)} |"
            lines.append(row)
        lines.append("")

    # Full Benchmark Index (collapsible in GitHub Job Summary)
    if data.benchmarks:
        lines.append("<details>")
        lines.append(f"<summary>Full Benchmark Table ({len(data.benchmarks)} benchmarks)</summary>")
        lines.append("")
        hdr = "| Benchmark | Mean | Median | Std Dev | Throughput |"
        sep = "| --- | ---: | ---: | ---: | ---: |"
        if has_baseline:
            hdr += " Baseline Mean | Change |"
            sep += " ---: | --- |"
        lines.append(hdr)
        lines.append(sep)
        for b in sorted(data.benchmarks.values(), key=lambda x: (x.group, x.bench_id)):
            tp = f"{b.throughput_mib_s:.1f} MiB/s" if b.throughput_mib_s else "—"
            row = (
                f"| `{b.full_id}` | {fmt_time(b.mean_ns)} | {fmt_time(b.median_ns)} | "
                f"±{fmt_time(b.std_dev_ns)} | {tp} |"
            )
            if has_baseline:
                row += f" {fmt_time(b.base_mean_ns)} | {status_badge_md(b.change)} |"
            lines.append(row)
        lines.append("")
        lines.append("</details>")
        lines.append("")

    return "\n".join(lines)


def svg_stage_bars(stage_rows: list[dict[str, Any]]) -> str:
    if not stage_rows:
        return ""
    row_h = 34
    label_w = 210
    bar_w = 460
    right_w = 190
    total_w = label_w + bar_w + right_w
    total_h = 38 + len(stage_rows) * row_h + 16

    parts = [
        f'<svg viewBox="0 0 {total_w} {total_h}" class="chart-svg" role="img" aria-label="Pipeline stage breakdown">',
        '<g font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12">',
        f'<rect x="{label_w}" y="8" width="12" height="12" rx="2" fill="#3b82f6"/>'
        f'<text x="{label_w + 18}" y="18" fill="currentColor">Lex (tokenize)</text>'
        f'<rect x="{label_w + 145}" y="8" width="12" height="12" rx="2" fill="#f59e0b"/>'
        f'<text x="{label_w + 163}" y="18" fill="currentColor">Parse (derived)</text>'
        f'<rect x="{label_w + 300}" y="8" width="12" height="12" rx="2" fill="#10b981"/>'
        f'<text x="{label_w + 318}" y="18" fill="currentColor">Static Analysis</text>',
    ]

    for idx, r in enumerate(stage_rows):
        y = 38 + idx * row_h
        w_tok = bar_w * (r["tok_pct"] / 100.0)
        w_prs = bar_w * (r["parse_pct"] / 100.0)
        w_ana = (
            max(0.0, bar_w - w_tok - w_prs)
            if r["analyze_pct"] > 0.0
            else 0.0
        )
        wid = html.escape(r["id"])
        summary = f"{fmt_time(r['full_ns'])} ({r['tok_pct']:.0f}/{r['parse_pct']:.0f}/{r['analyze_pct']:.0f}%)"
        parts.append(
            f'<text x="{label_w - 10}" y="{y + 16}" text-anchor="end" fill="currentColor">{wid}</text>'
            f'<rect x="{label_w}" y="{y + 3}" width="{w_tok:.1f}" height="18" fill="#3b82f6">'
            f'<title>Lex: {fmt_time(r["tokenize_ns"])} ({r["tok_pct"]:.1f}%)</title></rect>'
            f'<rect x="{label_w + w_tok:.1f}" y="{y + 3}" width="{w_prs:.1f}" height="18" fill="#f59e0b">'
            f'<title>Parse: {fmt_time(r["parse_only_ns"])} ({r["parse_pct"]:.1f}%)</title></rect>'
            f'<rect x="{label_w + w_tok + w_prs:.1f}" y="{y + 3}" width="{w_ana:.1f}" height="18" fill="#10b981">'
            f'<title>Analyze: {fmt_time(r["analyze_ns"])} ({r["analyze_pct"]:.1f}%)</title></rect>'
            f'<text x="{label_w + bar_w + 10}" y="{y + 16}" fill="currentColor" opacity="0.85">{html.escape(summary)}</text>'
        )

    parts.append("</g></svg>")
    return "\n".join(parts)


def svg_scaling_chart(suite: dict[str, Any]) -> str:
    pts = suite["points"]
    if len(pts) < 2:
        return ""
    w, h = 420, 210
    pad_l, pad_r, pad_t, pad_b = 64, 24, 20, 38
    plot_w = w - pad_l - pad_r
    plot_h = h - pad_t - pad_b

    max_n = max(p["n"] for p in pts)
    max_t = max(p["mean_ns"] for p in pts) or 1.0

    def x_pos(n: int) -> float:
        return pad_l + (n / max_n) * plot_w

    def y_pos(t: float) -> float:
        return pad_t + plot_h - (t / max_t) * plot_h

    poly = " ".join(f"{x_pos(p['n']):.1f},{y_pos(p['mean_ns']):.1f}" for p in pts)
    # Reference linear line anchored at first point
    lin_t_end = pts[0]["mean_ns"] * (max_n / pts[0]["n"]) if pts[0]["n"] > 0 else max_t
    lin_y_end = max(pad_t, y_pos(min(lin_t_end, max_t)))

    parts = [
        f'<svg viewBox="0 0 {w} {h}" class="scale-svg" role="img" aria-label="{html.escape(suite["title"])}">',
        '<g font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="11">',
        f'<line x1="{pad_l}" y1="{pad_t}" x2="{pad_l}" y2="{pad_t + plot_h}" stroke="currentColor" opacity="0.3"/>',
        f'<line x1="{pad_l}" y1="{pad_t + plot_h}" x2="{pad_l + plot_w}" y2="{pad_t + plot_h}" stroke="currentColor" opacity="0.3"/>',
        f'<line x1="{x_pos(pts[0]["n"]):.1f}" y1="{y_pos(pts[0]["mean_ns"]):.1f}" '
        f'x2="{x_pos(max_n):.1f}" y2="{lin_y_end:.1f}" stroke="#94a3b8" stroke-dasharray="4 4" stroke-width="1.5"/>',
        f'<polyline fill="none" stroke="#3b82f6" stroke-width="2.5" points="{poly}"/>',
        f'<text x="{pad_l - 6}" y="{pad_t + 8}" text-anchor="end" fill="currentColor" opacity="0.75">{html.escape(fmt_time(max_t))}</text>',
        f'<text x="{pad_l - 6}" y="{pad_t + plot_h}" text-anchor="end" fill="currentColor" opacity="0.75">0</text>',
    ]
    for p in pts:
        cx, cy = x_pos(p["n"]), y_pos(p["mean_ns"])
        parts.append(
            f'<circle cx="{cx:.1f}" cy="{cy:.1f}" r="4" fill="#3b82f6">'
            f'<title>n={p["n"]}: {fmt_time(p["mean_ns"])} ({fmt_time(p["ns_per_item"])}/item)</title></circle>'
            f'<text x="{cx:.1f}" y="{pad_t + plot_h + 16}" text-anchor="middle" fill="currentColor" opacity="0.75">{p["n"]}</text>'
        )
    parts.append(
        f'<text x="{pad_l + plot_w / 2:.1f}" y="{h - 4}" text-anchor="middle" fill="currentColor" opacity="0.7">'
        f'{html.escape(suite["unit"])} (dashed = ideal O(n))</text>'
    )
    parts.append("</g></svg>")
    return "\n".join(parts)


def badge_html(change: ChangeStats | None) -> str:
    if change is None:
        return '<span class="badge neutral">—</span>'
    cls = {
        "regression": "reg",
        "improvement": "imp",
        "minor_slower": "warn",
        "minor_faster": "info",
        "unchanged": "neutral",
    }[change.status]
    ci = f"[{fmt_pct(change.ci_lower_pct)}, {fmt_pct(change.ci_upper_pct)}]"
    return f'<span class="badge {cls}" title="95% CI {html.escape(ci)}">{html.escape(fmt_pct(change.mean_pct))}</span>'


def render_html(
    data: ReportData,
    stage_rows: list[dict[str, Any]],
    scaling_suites: list[dict[str, Any]],
    insights: list[dict[str, str]],
) -> str:
    has_baseline = any(b.change is not None for b in data.benchmarks.values())
    regressions = [b for b in data.benchmarks.values() if b.change and b.change.status == "regression"]
    improvements = [b for b in data.benchmarks.values() if b.change and b.change.status == "improvement"]

    status_class = "status-ok"
    status_text = "Single-Ref Profiling Report"
    if has_baseline:
        if regressions:
            status_class = "status-reg"
            status_text = f"{len(regressions)} Regression(s) Detected"
        else:
            status_class = "status-ok"
            status_text = "No Regressions Detected"

    insights_html = "".join(
        f'<div class="insight insight-{html.escape(i["severity"])}">'
        f'<strong>{html.escape(i["title"])}</strong><p>{html.escape(i["detail"])}</p></div>'
        for i in insights
    )

    stage_table_rows = []
    for r in stage_rows:
        tp = f"{r['full_mib_s']:.1f} MiB/s" if r["full_mib_s"] else "—"
        a_ful = r["alloc_full"]
        alloc_str = f"{a_ful.allocs:,} / {a_ful.reallocs:,}" if a_ful else "—"
        bytes_str = fmt_bytes(a_ful.total_bytes) if a_ful else "—"
        amp_str = (
            f"{a_ful.total_bytes / r['input_bytes']:.1f}×"
            if (a_ful and r["input_bytes"] > 0)
            else "—"
        )
        diff_td = f"<td>{badge_html(r['full_change'])}</td>" if has_baseline else ""
        stage_table_rows.append(
            f"<tr>"
            f"<td><code>{html.escape(r['id'])}</code><div class=\"sub\">{html.escape(r['description'])}</div></td>"
            f"<td class=\"num\">{r['input_bytes']} B</td>"
            f"<td class=\"num\">{html.escape(fmt_time(r['tokenize_ns']))}</td>"
            f"<td class=\"num\">{html.escape(fmt_time(r['parse_only_ns']))}</td>"
            f"<td class=\"num\">{html.escape(fmt_time(r['analyze_ns']))}</td>"
            f"<td class=\"num\"><strong>{html.escape(fmt_time(r['full_ns']))}</strong></td>"
            f"<td class=\"num\">{html.escape(tp)}</td>"
            f"<td class=\"num\">{html.escape(alloc_str)}</td>"
            f"<td class=\"num\">{html.escape(bytes_str)}</td>"
            f"<td class=\"num\">{html.escape(amp_str)}</td>"
            f"{diff_td}"
            f"</tr>"
        )

    scaling_cards = []
    for s in scaling_suites:
        rows_html = "".join(
            f"<tr><td class=\"num\">{p['n']}</td><td class=\"num\">{p['input_bytes']} B</td>"
            f"<td class=\"num\">{html.escape(fmt_time(p['mean_ns']))}</td>"
            f"<td class=\"num\">{html.escape(fmt_time(p['ns_per_item']))}</td>"
            f"<td class=\"num\">{p['allocs'] if p['allocs'] is not None else '—'}</td>"
            f"<td class=\"num\">{html.escape(fmt_bytes(p['total_bytes']))}</td>"
            + (f"<td>{badge_html(p['change'])}</td>" if has_baseline else "")
            + "</tr>"
            for p in s["points"]
        )
        scaling_cards.append(
            f'<div class="card">'
            f'<h3>{html.escape(s["title"])}</h3>'
            f'<p class="sub">{html.escape(s["classification"])}</p>'
            f'{svg_scaling_chart(s)}'
            f'<table><thead><tr><th>N</th><th>Input</th><th>Full</th><th>Per Item</th><th>Allocs</th><th>Bytes</th>'
            + ("<th>Δ</th>" if has_baseline else "")
            + f'</tr></thead><tbody>{rows_html}</tbody></table></div>'
        )

    all_rows = []
    for b in sorted(data.benchmarks.values(), key=lambda x: (x.group, x.bench_id)):
        a = data.allocs.get((b.group, b.bench_id))
        tp = f"{b.throughput_mib_s:.1f} MiB/s" if b.throughput_mib_s else "—"
        criterion_plot = f"criterion/{html.escape(b.directory)}/report/index.html"
        all_rows.append(
            f"<tr>"
            f'<td><code>{html.escape(b.full_id)}</code> '
            f'<a class="plot-link" href="{criterion_plot}" title="Open Criterion plots">plots</a></td>'
            f'<td class="num">{html.escape(fmt_time(b.mean_ns))}</td>'
            f'<td class="num">{html.escape(fmt_time(b.median_ns))}</td>'
            f'<td class="num">±{html.escape(fmt_time(b.std_dev_ns))}</td>'
            f'<td class="num">{html.escape(tp)}</td>'
            f'<td class="num">{a.allocs if a else "—"}</td>'
            f'<td class="num">{html.escape(fmt_bytes(a.total_bytes)) if a else "—"}</td>'
            + (
                f'<td class="num">{html.escape(fmt_time(b.base_mean_ns))}</td>'
                f'<td>{badge_html(b.change)}</td>'
                if has_baseline
                else ""
            )
            + "</tr>"
        )

    return f"""<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8"/>
<meta name="viewport" content="width=device-width, initial-scale=1"/>
<title>EventQL Parser Performance Report</title>
<style>
  :root {{
    color-scheme: light dark;
    --bg: #0f172a;
    --surface: #1e293b;
    --border: #334155;
    --text: #e2e8f0;
    --muted: #94a3b8;
    --accent: #3b82f6;
  }}
  @media (prefers-color-scheme: light) {{
    :root {{
      --bg: #f8fafc;
      --surface: #ffffff;
      --border: #e2e8f0;
      --text: #0f172a;
      --muted: #64748b;
    }}
  }}
  * {{ box-sizing: border-box; }}
  body {{
    margin: 0; padding: 28px 20px 60px;
    font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif;
    background: var(--bg); color: var(--text); line-height: 1.5;
  }}
  .container {{ max-width: 1240px; margin: 0 auto; }}
  header {{ display: flex; flex-wrap: wrap; justify-content: space-between; align-items: center; gap: 16px; margin-bottom: 24px; }}
  h1 {{ margin: 0; font-size: 1.75rem; }}
  h2 {{ margin: 32px 0 12px; font-size: 1.25rem; border-bottom: 1px solid var(--border); padding-bottom: 6px; }}
  h3 {{ margin: 0 0 4px; font-size: 1.05rem; }}
  .meta {{ color: var(--muted); font-size: 0.9rem; }}
  .status-pill {{ padding: 8px 14px; border-radius: 999px; font-weight: 600; font-size: 0.9rem; }}
  .status-ok {{ background: rgba(16,185,129,0.18); color: #10b981; border: 1px solid rgba(16,185,129,0.4); }}
  .status-reg {{ background: rgba(239,68,68,0.18); color: #ef4444; border: 1px solid rgba(239,68,68,0.4); }}
  .kpis {{ display: grid; grid-template-columns: repeat(auto-fit, minmax(190px, 1fr)); gap: 12px; margin-bottom: 24px; }}
  .kpi {{ background: var(--surface); border: 1px solid var(--border); border-radius: 10px; padding: 14px 16px; }}
  .kpi-label {{ font-size: 0.8rem; color: var(--muted); text-transform: uppercase; letter-spacing: 0.04em; }}
  .kpi-val {{ font-size: 1.4rem; font-weight: 700; margin-top: 4px; }}
  .card {{ background: var(--surface); border: 1px solid var(--border); border-radius: 10px; padding: 16px; overflow-x: auto; }}
  .grid-2 {{ display: grid; grid-template-columns: repeat(auto-fit, minmax(460px, 1fr)); gap: 16px; }}
  .insights {{ display: grid; gap: 10px; }}
  .insight {{ background: var(--surface); border: 1px solid var(--border); border-left: 4px solid var(--accent); border-radius: 8px; padding: 12px 14px; }}
  .insight-opportunity {{ border-left-color: #f59e0b; }}
  .insight-warning {{ border-left-color: #ef4444; }}
  .insight p {{ margin: 4px 0 0; color: var(--muted); font-size: 0.92rem; }}
  table {{ width: 100%; border-collapse: collapse; font-size: 0.88rem; margin-top: 8px; }}
  th, td {{ padding: 8px 10px; border-bottom: 1px solid var(--border); text-align: left; vertical-align: top; }}
  th {{ color: var(--muted); font-weight: 600; white-space: nowrap; }}
  td.num {{ text-align: right; font-variant-numeric: tabular-nums; white-space: nowrap; }}
  .sub {{ color: var(--muted); font-size: 0.78rem; margin-top: 2px; }}
  code {{ font-family: ui-monospace, SFMono-Regular, Menlo, monospace; font-size: 0.85em; }}
  .badge {{ display: inline-block; padding: 2px 8px; border-radius: 999px; font-weight: 600; font-size: 0.78rem; white-space: nowrap; }}
  .badge.reg {{ background: rgba(239,68,68,0.18); color: #ef4444; }}
  .badge.imp {{ background: rgba(16,185,129,0.18); color: #10b981; }}
  .badge.warn {{ background: rgba(245,158,11,0.18); color: #f59e0b; }}
  .badge.info {{ background: rgba(59,130,246,0.18); color: #3b82f6; }}
  .badge.neutral {{ background: rgba(148,163,184,0.16); color: var(--muted); }}
  .chart-svg {{ width: 100%; max-width: 860px; height: auto; display: block; }}
  .scale-svg {{ width: 100%; max-width: 460px; height: auto; display: block; margin: 8px 0; }}
  .search {{ width: 100%; max-width: 340px; padding: 8px 12px; border-radius: 8px; border: 1px solid var(--border); background: var(--bg); color: var(--text); margin-bottom: 10px; }}
  .plot-link {{ font-size: 0.75rem; margin-left: 6px; color: var(--accent); text-decoration: none; }}
  .plot-link:hover {{ text-decoration: underline; }}
</style>
</head>
<body>
<div class="container">
  <header>
    <div>
      <h1>EventQL Parser Performance Report</h1>
      <div class="meta">
        Target: <code>{html.escape(data.target_ref)}</code>
        {f' · Baseline: <code>{html.escape(data.baseline_ref)}</code>' if data.baseline_ref else ''}
        · {html.escape(data.rustc_version)} · {html.escape(data.runner_info)} · {html.escape(data.generated_at)}
      </div>
    </div>
    <div class="status-pill {status_class}">{html.escape(status_text)}</div>
  </header>

  <section class="kpis">
    <div class="kpi"><div class="kpi-label">Benchmarks</div><div class="kpi-val">{len(data.benchmarks)}</div></div>
    <div class="kpi"><div class="kpi-label">Allocation Profiles</div><div class="kpi-val">{len(data.allocs)}</div></div>
    <div class="kpi"><div class="kpi-label">Regressions (≥+{data.regression_threshold:.0f}%)</div><div class="kpi-val">{len(regressions) if has_baseline else "—"}</div></div>
    <div class="kpi"><div class="kpi-label">Improvements (≤-{data.improvement_threshold:.0f}%)</div><div class="kpi-val">{len(improvements) if has_baseline else "—"}</div></div>
  </section>

  <h2>Optimization Opportunities &amp; Key Findings</h2>
  <section class="insights">{insights_html}</section>

  <h2>Pipeline Stage Breakdown</h2>
  <section class="card">
    {svg_stage_bars(stage_rows)}
    <table>
      <thead>
        <tr>
          <th>Workload</th><th>Input</th><th>Lex</th><th>Parse (derived)</th><th>Analyze</th>
          <th>Full</th><th>Throughput</th><th>Allocs / Reallocs</th><th>Total Bytes</th><th>Amp.</th>
          {'<th>Full Δ</th>' if has_baseline else ''}
        </tr>
      </thead>
      <tbody>{''.join(stage_table_rows)}</tbody>
    </table>
  </section>

  <h2>Scaling Characteristics</h2>
  <section class="grid-2">{''.join(scaling_cards)}</section>

  <h2>All Benchmarks</h2>
  <section class="card">
    <input class="search" type="search" id="benchFilter" placeholder="Filter benchmarks by group or name..." oninput="filterBenchmarks()"/>
    <table id="allBenchTable">
      <thead>
        <tr>
          <th>Benchmark</th><th>Mean</th><th>Median</th><th>Std Dev</th><th>Throughput</th>
          <th>Allocs</th><th>Total Bytes</th>
          {'<th>Baseline</th><th>Δ</th>' if has_baseline else ''}
        </tr>
      </thead>
      <tbody>{''.join(all_rows)}</tbody>
    </table>
  </section>
</div>
<script>
function filterBenchmarks() {{
  const q = document.getElementById('benchFilter').value.toLowerCase();
  const rows = document.querySelectorAll('#allBenchTable tbody tr');
  for (const row of rows) {{
    row.style.display = row.textContent.toLowerCase().includes(q) ? '' : 'none';
  }}
}}
</script>
</body>
</html>
"""


def render_json_summary(
    data: ReportData,
    stage_rows: list[dict[str, Any]],
    scaling_suites: list[dict[str, Any]],
    insights: list[dict[str, str]],
) -> dict[str, Any]:
    regressions = [
        {
            "full_id": b.full_id,
            "base_mean_ns": b.base_mean_ns,
            "mean_ns": b.mean_ns,
            "change_pct": b.change.mean_pct if b.change else None,
        }
        for b in data.benchmarks.values()
        if b.change and b.change.status == "regression"
    ]
    improvements = [
        {
            "full_id": b.full_id,
            "base_mean_ns": b.base_mean_ns,
            "mean_ns": b.mean_ns,
            "change_pct": b.change.mean_pct if b.change else None,
        }
        for b in data.benchmarks.values()
        if b.change and b.change.status == "improvement"
    ]

    return {
        "schema_version": 1,
        "generated_at": data.generated_at,
        "target_ref": data.target_ref,
        "baseline_ref": data.baseline_ref,
        "rustc_version": data.rustc_version,
        "runner_info": data.runner_info,
        "regression_threshold_pct": data.regression_threshold,
        "summary": {
            "total_benchmarks": len(data.benchmarks),
            "total_alloc_profiles": len(data.allocs),
            "regression_count": len(regressions),
            "improvement_count": len(improvements),
        },
        "regressions": regressions,
        "improvements": improvements,
        "insights": insights,
        "stage_breakdown": [
            {
                "id": r["id"],
                "input_bytes": r["input_bytes"],
                "tokenize_ns": r["tokenize_ns"],
                "parse_only_ns": r["parse_only_ns"],
                "analyze_ns": r["analyze_ns"],
                "full_ns": r["full_ns"],
                "tok_pct": round(r["tok_pct"], 2),
                "parse_pct": round(r["parse_pct"], 2),
                "analyze_pct": round(r["analyze_pct"], 2),
                "full_mib_s": round(r["full_mib_s"], 2) if r["full_mib_s"] else None,
                "full_allocs": r["alloc_full"].allocs if r["alloc_full"] else None,
                "full_total_bytes": r["alloc_full"].total_bytes if r["alloc_full"] else None,
                "full_peak_live_bytes": r["alloc_full"].peak_live_bytes if r["alloc_full"] else None,
            }
            for r in stage_rows
        ],
        "scaling": [
            {
                "group": s["group"],
                "title": s["title"],
                "exponent": round(s["exponent"], 3) if s["exponent"] is not None else None,
                "classification": s["classification"],
                "points": [
                    {
                        "n": p["n"],
                        "input_bytes": p["input_bytes"],
                        "mean_ns": p["mean_ns"],
                        "ns_per_item": p["ns_per_item"],
                        "allocs": p["allocs"],
                        "total_bytes": p["total_bytes"],
                    }
                    for p in s["points"]
                ],
            }
            for s in scaling_suites
        ],
        "benchmarks": {
            b.full_id: {
                "group": b.group,
                "id": b.bench_id,
                "mean_ns": b.mean_ns,
                "median_ns": b.median_ns,
                "std_dev_ns": b.std_dev_ns,
                "throughput_bytes": b.throughput_bytes,
                "throughput_mib_s": b.throughput_mib_s,
                "base_mean_ns": b.base_mean_ns,
                "change": (
                    {
                        "mean_pct": b.change.mean_pct,
                        "ci_lower_pct": b.change.ci_lower_pct,
                        "ci_upper_pct": b.change.ci_upper_pct,
                        "significant": b.change.significant,
                        "status": b.change.status,
                    }
                    if b.change
                    else None
                ),
            }
            for b in sorted(data.benchmarks.values(), key=lambda x: x.full_id)
        },
    }


def detect_rustc_version() -> str:
    try:
        out = subprocess.check_output(["rustc", "--version"], text=True, stderr=subprocess.DEVNULL)
        return out.strip()
    except Exception:
        return "unknown"


def detect_runner_info() -> str:
    return f"{platform.system()} {platform.machine()} ({os.cpu_count() or '?'} CPUs)"


def main() -> int:
    parser = argparse.ArgumentParser(description="Generate comprehensive eventql-parser benchmark reports.")
    parser.add_argument("--criterion-dir", type=Path, default=Path("target/criterion"))
    parser.add_argument("--alloc-current", type=Path, default=None)
    parser.add_argument("--alloc-baseline", type=Path, default=None)
    parser.add_argument("--baseline-name", type=str, default="base")
    parser.add_argument("--out-dir", type=Path, default=Path("target/bench-report"))
    parser.add_argument("--regression-threshold", type=float, default=5.0)
    parser.add_argument("--improvement-threshold", type=float, default=5.0)
    parser.add_argument("--fail-on-regression", action="store_true")
    parser.add_argument("--target-ref", type=str, default="local")
    parser.add_argument("--baseline-ref", type=str, default=None)
    parser.add_argument("--rustc-version", type=str, default=None)
    parser.add_argument("--runner-info", type=str, default=None)
    parser.add_argument("--summary-out", type=Path, default=None)
    args = parser.parse_args()

    benchmarks = load_criterion(
        args.criterion_dir,
        args.baseline_name,
        args.regression_threshold,
        args.improvement_threshold,
    )
    allocs, workload_meta, expr_meta, error_meta = load_allocs(
        args.alloc_current,
        args.alloc_baseline,
    )

    if not benchmarks and not allocs:
        print(
            f"Error: No Criterion results found in {args.criterion_dir} and no allocation data provided.",
            file=sys.stderr,
        )
        return 1

    data = ReportData(
        generated_at=dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%d %H:%M:%S UTC"),
        target_ref=args.target_ref,
        baseline_ref=args.baseline_ref or None,
        rustc_version=args.rustc_version or detect_rustc_version(),
        runner_info=args.runner_info or detect_runner_info(),
        regression_threshold=args.regression_threshold,
        improvement_threshold=args.improvement_threshold,
        benchmarks=benchmarks,
        allocs=allocs,
        workload_meta=workload_meta,
        expr_meta=expr_meta,
        error_meta=error_meta,
        criterion_dir=args.criterion_dir,
    )

    stage_rows = compute_stage_breakdown(data)
    scaling_suites = compute_scaling_analysis(data)
    insights = compute_insights(data, stage_rows, scaling_suites)

    md_content = render_markdown(data, stage_rows, scaling_suites, insights)
    html_content = render_html(data, stage_rows, scaling_suites, insights)
    json_summary = render_json_summary(data, stage_rows, scaling_suites, insights)

    args.out_dir.mkdir(parents=True, exist_ok=True)
    md_path = args.out_dir / "report.md"
    html_path = args.out_dir / "report.html"
    json_path = args.out_dir / "report.json"

    md_path.write_text(md_content, encoding="utf-8")
    html_path.write_text(html_content, encoding="utf-8")
    json_path.write_text(json.dumps(json_summary, indent=2) + "\n", encoding="utf-8")

    if args.summary_out:
        args.summary_out.parent.mkdir(parents=True, exist_ok=True)
        with args.summary_out.open("a", encoding="utf-8") as fh:
            fh.write(md_content)
            fh.write("\n")

    print(f"Generated benchmark report:")
    print(f"  Markdown: {md_path}")
    print(f"  HTML:     {html_path}")
    print(f"  JSON:     {json_path}")

    reg_count = json_summary["summary"]["regression_count"]
    if args.fail_on_regression and reg_count > 0:
        print(
            f"Failing build: {reg_count} statistically significant regression(s) >= +{args.regression_threshold:.1f}%.",
            file=sys.stderr,
        )
        return 2

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
