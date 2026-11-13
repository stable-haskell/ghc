#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""JDK 25 Project Leyden AOT-cache workflow for dynamic JVM-GHC JARs (W15-4).

Two-step JEP 483/514/515 workflow on a dynamically linked executable JAR:

  1. record:  ``java -XX:AOTMode=record -XX:AOTConfiguration=<out>/app.aotconf -jar <jar>``
  2. create:  ``java -XX:AOTMode=create -XX:AOTConfiguration=<out>/app.aotconf -XX:AOTCache=<out>/app.aot -jar <jar>``
  3. run:     ``java -XX:AOTCache=<out>/app.aot -jar <jar>`` (timed, N forks)
  4. compare: N timed baseline forks (``java -jar <jar>``) vs N cached forks.

Python here is repository validation/orchestration tooling (INV-COMP-006):
never a dependency of a shipped compiler, launcher, or generated program.
All outputs go to an explicitly owned directory outside the repository.

Safety: argv lists only (never ``shell=True``); cache/configuration paths
are validated single tokens (no whitespace/NUL/shell metacharacters, no
``..`` segments, conventional ``.aot``/``.aotconf`` suffixes) mirroring
``ghcjvm.rts.Reexec``; the bench campaign needs no script change for this
(``--jvm-extra-flags`` already forwards ``-XX:AOT*`` before ``-jar``).
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

_SAFE_CHARS = re.compile(r"^[A-Za-z0-9_@%+=:,./-]+$")
_SHELL_CHARS = set(";&|$`'\"\\(){}[]<>*?!~#^")


def require_outside_repo(out: Path) -> Path:
    """Raw evidence must live outside the worktree."""
    root = ROOT.resolve()
    candidate = out.resolve()
    if candidate == root or root in candidate.parents:
        raise ValueError(f"--out must be outside the repository: {out}")
    candidate.mkdir(parents=True, exist_ok=True)
    return candidate


def check_safe_path_token(value: str, suffix: str) -> str:
    """Fail-closed single-token path validation (mirrors Reexec)."""
    if not value or len(value) > 4096:
        raise ValueError(f"refused AOT path (empty/overlong): {value!r}")
    if not value.endswith(suffix) or len(value) <= len(suffix):
        raise ValueError(f"refused AOT path (want *{suffix}): {value!r}")
    if ".." in value:
        raise ValueError(f"refused AOT path (.. segment): {value!r}")
    if any(c.isspace() or ord(c) < 0x20 or ord(c) == 0x7F for c in value):
        raise ValueError(f"refused AOT path (whitespace/control): {value!r}")
    if any(c in _SHELL_CHARS for c in value) or "=" in value:
        raise ValueError(f"refused AOT path (shell char): {value!r}")
    if not _SAFE_CHARS.match(value):
        raise ValueError(f"refused AOT path (charset): {value!r}")
    return value


def run_jvm(
    java: str,
    flags: list[str],
    jar: Path,
    jar_args: list[str],
    jvm_flags: list[str],
    timeout_s: float,
) -> dict:
    """One fresh JVM fork; returns wall_ns, exit code, stdout/stderr bytes."""
    for flag in jvm_flags:
        if not flag or any(c.isspace() or ord(c) < 0x20 for c in flag):
            raise ValueError(f"refused JVM flag: {flag!r}")
        if flag in ("-jar", "-cp", "-classpath") or flag.startswith("-Xbootclasspath"):
            raise ValueError(f"refused JVM flag (jar/classpath surgery): {flag!r}")
    argv = [java, *flags, *jvm_flags, "-jar", str(jar), *jar_args]
    start = time.perf_counter_ns()
    try:
        proc = subprocess.run(
            argv,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout_s,
        )
    except subprocess.TimeoutExpired as exc:
        raise SystemExit(
            f"JVM fork timed out after {timeout_s}s: {argv}"
        ) from exc
    end = time.perf_counter_ns()
    return {
        "argv": argv,
        "wall_ns": end - start,
        "exit_code": proc.returncode,
        "stdout": proc.stdout,
        "stderr": proc.stderr,
    }


def median(values: list[int]) -> int:
    ordered = sorted(values)
    mid = len(ordered) // 2
    if len(ordered) % 2 == 1:
        return ordered[mid]
    return (ordered[mid - 1] + ordered[mid]) // 2


def main() -> int:
    parser = argparse.ArgumentParser(
        description="JDK 25 Leyden record → create → cached-run on a JVM-GHC JAR."
    )
    parser.add_argument("--jar", type=Path, required=True, help="executable JAR")
    parser.add_argument("--out", type=Path, required=True, help="owned dir OUTSIDE the repo")
    parser.add_argument("--java", default="java", help="java binary")
    parser.add_argument("--forks", type=int, default=5, help="timed forks per leg")
    parser.add_argument("--timeout", type=float, default=300.0, help="per-fork timeout seconds")
    parser.add_argument("--jar-arg", action="append", default=[], help="repeatable program arg")
    parser.add_argument("--jvm-flag", action="append", default=[],
                        help="repeatable JVM flag placed before -jar (e.g. -Dkey=value)")
    args = parser.parse_args()

    jar = args.jar
    if not jar.is_file():
        print(f"REFUSED: --jar is not a file: {jar}", file=sys.stderr)
        return 2
    try:
        out = require_outside_repo(args.out)
    except ValueError as exc:
        print(f"REFUSED: {exc}", file=sys.stderr)
        return 2

    aotconf = out / "app.aotconf"
    aotcache = out / "app.aot"
    check_safe_path_token(str(aotconf), ".aotconf")
    check_safe_path_token(str(aotcache), ".aot")

    record_flags = ["-XX:AOTMode=record", f"-XX:AOTConfiguration={aotconf}"]
    create_flags = [
        "-XX:AOTMode=create",
        f"-XX:AOTConfiguration={aotconf}",
        f"-XX:AOTCache={aotcache}",
    ]
    use_flags = [f"-XX:AOTCache={aotcache}"]

    print(f"[leyden] record: {' '.join(record_flags)} -jar {jar}")
    record = run_jvm(args.java, record_flags, jar, args.jar_arg, args.jvm_flag, args.timeout)
    if record["exit_code"] != 0:
        print(f"[leyden] FAIL record exit={record['exit_code']}", file=sys.stderr)
        print(record["stderr"].decode("utf-8", "replace")[-2000:], file=sys.stderr)
        return 1
    if not aotconf.is_file() or aotconf.stat().st_size == 0:
        print("[leyden] FAIL record produced no configuration", file=sys.stderr)
        return 1
    print(f"[leyden] configuration bytes={aotconf.stat().st_size}")

    print(f"[leyden] create: {' '.join(create_flags)} -jar {jar}")
    create = run_jvm(args.java, create_flags, jar, args.jar_arg, args.jvm_flag, args.timeout)
    if create["exit_code"] != 0:
        print(f"[leyden] FAIL create exit={create['exit_code']}", file=sys.stderr)
        print(create["stderr"].decode("utf-8", "replace")[-2000:], file=sys.stderr)
        return 1
    if not aotcache.is_file() or aotcache.stat().st_size == 0:
        print("[leyden] FAIL create produced no AOT cache", file=sys.stderr)
        return 1
    print(f"[leyden] cache bytes={aotcache.stat().st_size}")

    print(f"[leyden] baseline: {args.forks} cold forks (no AOT flags)")
    baseline = [
        run_jvm(args.java, [], jar, args.jar_arg, args.jvm_flag, args.timeout)
        for _ in range(args.forks)
    ]
    print(f"[leyden] cached: {args.forks} cold forks ({use_flags[0]})")
    cached = [
        run_jvm(args.java, use_flags, jar, args.jar_arg, args.jvm_flag, args.timeout)
        for _ in range(args.forks)
    ]

    for sample in baseline + cached:
        if sample["exit_code"] != 0:
            print(f"[leyden] FAIL fork exit={sample['exit_code']}: {sample['argv']}",
                  file=sys.stderr)
            return 1
    reference = baseline[0]["stdout"]
    for sample in baseline[1:] + cached:
        if sample["stdout"] != reference:
            print("[leyden] FAIL stdout mismatch between baseline and cached runs",
                  file=sys.stderr)
            return 1

    base_ns = [s["wall_ns"] for s in baseline]
    cached_ns = [s["wall_ns"] for s in cached]
    base_med, cached_med = median(base_ns), median(cached_ns)
    speedup = base_med / cached_med if cached_med > 0 else float("nan")

    # Observed (not asserted): did HotSpot actually map the archive? Log
    # formats vary by build; `-Xlog:aot` logs to stdout by default, so scan
    # both streams. Report the observation without gating on it.
    probe = run_jvm(args.java, [*use_flags, "-Xlog:aot"], jar, args.jar_arg, args.jvm_flag, args.timeout)
    log_text = (probe["stdout"] + probe["stderr"]).decode("utf-8", "replace").lower()
    mapped = ("mapped static" in log_text
              or "opened aot cache" in log_text
              or "using aot" in log_text)

    report = {
        "jar": str(jar),
        "java": args.java,
        "forks": args.forks,
        "configuration_bytes": aotconf.stat().st_size,
        "cache_bytes": aotcache.stat().st_size,
        "baseline_wall_ns": base_ns,
        "cached_wall_ns": cached_ns,
        "baseline_median_ns": base_med,
        "cached_median_ns": cached_med,
        "speedup_median": speedup,
        "stdout_bytes": len(reference),
        "aot_cache_observed_mapped": mapped,
    }
    (out / "leyden_report.json").write_text(json.dumps(report, indent=2))
    print(f"[leyden] baseline median={base_med / 1e6:.1f}ms "
          f"cached median={cached_med / 1e6:.1f}ms "
          f"speedup={speedup:.3f}x stdout={len(reference)}B "
          f"aot_mapped={mapped}")
    print(f"[leyden] report: {out / 'leyden_report.json'}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
