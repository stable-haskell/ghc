#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Analyze NoFib input-size scaling across ``fast``, ``norm``, and ``slow``.

Compares two or three ``scripts/run_nofib.py`` JSON summaries (e.g. ``--fast``,
``--norm``, ``--slow``) and ranks programs by superlinear JVM scaling relative
to Native GHC:

1. **Raw ratio progression:** ``R_fast``, ``R_norm``, ``R_slow`` where
   ``R_s = jvm_median_ms(s) / native_median_ms(s)``. Programs dominated by
   fixed JVM cold-start cost see ``R_s`` *decrease* from ``fast -> norm -> slow``;
   programs with superlinear RTS/heap/GC behavior see ``R_s`` *increase*.
2. **Startup-cancelled marginal slope:** for pairs with meaningful native work
   growth (``native(hi) - native(lo) >= min_delta_ms``), computes
   ``marginal_ratio = (jvm(hi) - jvm(lo)) / (native(hi) - native(lo))``, which
   cancels the fixed cold-process startup offset on both sides.
3. **Scaling amplification:** ``amp = (jvm(hi) / jvm(lo)) / (native(hi) / native(lo))``.
"""
from __future__ import annotations

import argparse
import json
import math
import sys
from pathlib import Path


def _clean_ms(value: object) -> float | None:
    """Finite positive millisecond timing, else None (fail closed).

    Only genuine ``int``/``float`` timings enter scaling ratios: ``bool``
    is refused outright (``True`` would otherwise fabricate ``1.0`` ms
    medians and ratios), and non-finite ``inf``/``-inf``/``nan`` never
    enter a ratio (``nan`` already failed the ``> 0`` comparison, but
    ``inf`` passed it and leaked ``inf`` ratios into the report).
    """
    if isinstance(value, bool):
        return None
    if not isinstance(value, (int, float)):
        return None
    if not math.isfinite(value) or value <= 0:
        return None
    return float(value)


def _load_ok(path: Path | None) -> dict[str, dict]:
    if path is None:
        return {}
    try:
        raw = path.read_text(encoding="utf-8")
    except OSError as exc:
        raise ValueError(f"cannot read NoFib JSON {path}: {exc}") from None
    try:
        data = json.loads(raw)
    except ValueError as exc:
        raise ValueError(f"invalid NoFib JSON {path}: {exc}") from None
    if not isinstance(data, dict):
        raise ValueError(
            f"invalid NoFib JSON {path}: top level must be an object")
    rows = data.get("results") or data.get("benchmarks") or []
    if not isinstance(rows, list):
        raise ValueError(
            f"invalid NoFib JSON {path}: 'results' must be a list")
    out: dict[str, dict] = {}
    for r in rows:
        if not isinstance(r, dict):
            continue
        status = str(r.get("status", ""))
        nat = r.get("native_ms_median")
        if nat is None:
            nat = r.get("native_median_ms")
        jvm = r.get("jvm_ms_median")
        if jvm is None:
            jvm = r.get("jvm_median_ms")
        nat_ms = _clean_ms(nat)
        jvm_ms = _clean_ms(jvm)
        if status.startswith("ok") and nat_ms is not None and jvm_ms is not None:
            bname = r.get("benchmark") or r.get("name") or ""
            key = f"{r.get('category', '')}/{bname}".strip("/")
            out[key] = {
                "native_ms": nat_ms,
                "jvm_ms": jvm_ms,
                "ratio": jvm_ms / nat_ms,
                "args": r.get("args", []),
            }
    return out


def compute_scaling_rows(
    fast: dict[str, dict],
    norm: dict[str, dict],
    slow: dict[str, dict],
    *,
    min_native_delta_ms: float = 25.0,
) -> list[dict]:
    # Single-pass O(N) union of the three result maps (no intermediate
    # set copies/union); deterministic sorted order preserved.
    union: dict[str, None] = {}
    for mapping in (fast, norm, slow):
        for key in mapping:
            if key not in union:
                union[key] = None
    names = sorted(union)
    rows: list[dict] = []
    get_fast = fast.get
    get_norm = norm.get
    get_slow = slow.get
    for name in names:
        f = get_fast(name)
        n = get_norm(name)
        s = get_slow(name)
        lo = f or n
        hi = s or n
        amp = None
        marginal = None
        nat_scale = None
        jvm_scale = None
        if lo is not None and hi is not None and lo is not hi:
            nat_scale = hi["native_ms"] / lo["native_ms"]
            jvm_scale = hi["jvm_ms"] / lo["jvm_ms"]
            if nat_scale > 0:
                amp = jvm_scale / nat_scale
            d_nat = hi["native_ms"] - lo["native_ms"]
            d_jvm = hi["jvm_ms"] - lo["jvm_ms"]
            if d_nat >= min_native_delta_ms:
                marginal = d_jvm / d_nat
        rows.append({
            "benchmark": name,
            "fast": f,
            "norm": n,
            "slow": s,
            "native_scale": nat_scale,
            "jvm_scale": jvm_scale,
            "amplification": amp,
            "marginal_ratio": marginal,
        })
    rows.sort(
        key=lambda x: (
            -(x["marginal_ratio"] if x["marginal_ratio"] is not None else -1e9),
            -(x["amplification"] if x["amplification"] is not None else -1e9),
            x["benchmark"],
        )
    )
    return rows


def render_markdown(rows: list[dict]) -> str:
    lines = [
        "# NoFib Input-Size Scaling & Superlinearity Report (`fast` vs `norm` vs `slow`)",
        "",
        "| Benchmark | `fast` (nat / jvm / ratio) | `norm` (nat / jvm / ratio) | `slow` (nat / jvm / ratio) | Nat Scale | JVM Scale | Amp (`JVM/Nat`) | Marginal `ΔJVM/ΔNat` |",
        "| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |",
    ]

    def _fmt_cell(c: dict | None) -> str:
        if c is None:
            return "—"
        return f"`{c['native_ms']:.0f}ms` / `{c['jvm_ms']:.0f}ms` (`{c['ratio']:.2f}x`)"

    for r in rows:
        ns = f"`{r['native_scale']:.2f}x`" if r["native_scale"] is not None else "—"
        js = f"`{r['jvm_scale']:.2f}x`" if r["jvm_scale"] is not None else "—"
        amp = f"`{r['amplification']:.2f}x`" if r["amplification"] is not None else "—"
        marg = f"**`{r['marginal_ratio']:.2f}x`**" if r["marginal_ratio"] is not None else "—"
        lines.append(
            f"| `{r['benchmark']}` | {_fmt_cell(r['fast'])} | {_fmt_cell(r['norm'])} | {_fmt_cell(r['slow'])} | {ns} | {js} | {amp} | {marg} |"
        )
    lines.append("")
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--fast", type=Path, default=None, help="fast NoFib JSON")
    ap.add_argument("--norm", type=Path, default=None, help="norm NoFib JSON")
    ap.add_argument("--slow", type=Path, default=None, help="slow NoFib JSON")
    ap.add_argument("--min-native-delta-ms", type=float, default=25.0)
    ap.add_argument("--out-md", type=Path, default=None)
    ap.add_argument("--out-json", type=Path, default=None)
    args = ap.parse_args()
    if args.fast is None and args.norm is None and args.slow is None:
        print("analyze_nofib_scaling: at least one of "
              "--fast/--norm/--slow is required", file=sys.stderr)
        return 2
    if (not math.isfinite(args.min_native_delta_ms)
            or args.min_native_delta_ms <= 0):
        print("analyze_nofib_scaling: --min-native-delta-ms must be "
              f"a finite positive number, got {args.min_native_delta_ms!r}",
              file=sys.stderr)
        return 2
    try:
        fast = _load_ok(args.fast)
        norm = _load_ok(args.norm)
        slow = _load_ok(args.slow)
    except ValueError as exc:
        print(f"analyze_nofib_scaling: {exc}", file=sys.stderr)
        return 2

    rows = compute_scaling_rows(
        fast,
        norm,
        slow,
        min_native_delta_ms=args.min_native_delta_ms,
    )
    md = render_markdown(rows)
    if args.out_md:
        args.out_md.parent.mkdir(parents=True, exist_ok=True)
        args.out_md.write_text(md, encoding="utf-8")
    else:
        print(md)
    if args.out_json:
        args.out_json.parent.mkdir(parents=True, exist_ok=True)
        args.out_json.write_text(json.dumps({"rows": rows}, indent=2) + "\n", encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
