#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""JDK 25 Project Leyden AOT-cache workflows for JVM-GHC programs.

Two workflows share this module (Wave 15-4 per-program, Wave 19-5 shared):

Per-program (W15-4 CLI below): two-step JEP 483/514/515 workflow on a
dynamically linked executable JAR. Every leg shares one in-process
launch prefix (``-Xrs -Dghcjvm.reexec.xrs=true``,
``--enable-native-access=ALL-UNNAMED``, the compact-headers polarity),
so record/create/use observe the identical VM configuration and the
baseline-vs-cached A/B isolates the AOT dimension:

  1. record:  ``java <prefix> -XX:AOTMode=record -XX:AOTConfiguration=<out>/app.aotconf -jar <jar>``
  2. create:  ``java <prefix> -XX:AOTMode=create -XX:AOTConfiguration=<out>/app.aotconf -XX:AOTCache=<out>/app.aot -jar <jar>``
  3. run:     ``java <prefix> -XX:AOTCache=<out>/app.aot -jar <jar>`` (timed, N forks)
  4. compare: N timed baseline forks (``java <prefix> -jar <jar>``) vs N cached forks.

Shared RTS+``boot-archive`` cache (W19-5 library API below, Wave 35D
training shape, SLICE F slim recording): the cache is recorded ONCE per
suite over a content-hashed shared JAR (RTS classes + ``boot-archive`` +
``bcprov``) with the ``ghcjvm.rts.Main --train-boot-core`` training
entrypoint — the RTS turn plus verification/definition of only the core
Prelude boot classes through the real ``Loader`` path (the shared JAR
itself still carries every ``hs/*`` class for uncached on-demand load)
— then every downstream program runs with the appended ``-cp`` prefix
(``-cp <shared.jar>:<program.jar>
-Dghcjvm.app.jar=<program.jar> ghcjvm.rts.JarMain``), which HotSpot maps
against the same cache with zero per-program training overhead. The cache
key hashes ``java -fullversion`` + the shared-JAR sha256 + the object
header flag polarity (``-XX:+UseCompactObjectHeaders`` MUST match between
``record``/``create`` and use), so a JDK or RTS/boot swap resolves to a
different (absent) cache and falls back gracefully to uncached runs.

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
import os
import re
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

_SAFE_CHARS = re.compile(r"^[A-Za-z0-9_@%+=:,./-]+$")
_SHELL_CHARS = set(";&|$`'\"\\(){}[]<>*?!~#^")

# Note [B3 leyden single-pass validation]:
# Fixed membership tuples become frozensets (``in`` is O(1), never an
# O(width) scan), and every multi-pass character scan over one value
# folds into a single left-to-right pass: ``check_safe_path_token``
# records the first violation per class in one pass and reports in
# the historical class-priority order (whitespace/control, then shell
# char, then charset), so every refusal string is unchanged;
# ``leyden_cli_prefix`` computes the compact-headers presence once
# instead of rescanning ``extra`` per polarity branch; and
# ``ensure_shared_cache`` probes a ``train_set`` copy instead of
# rescanning the flag list per polarity/grant append. Iteration order
# of every emitted argv/prefix list is unchanged.
_HEX_DIGITS = frozenset("0123456789abcdef")
_AFFIRMATIVE_VALUES = frozenset(("1", "true", "yes"))
_REFUSED_JVM_FLAGS = frozenset(("-jar", "-cp", "-classpath"))
_LAYOUT_EXACT_FLAGS = frozenset((
    "-XX:+UseCompressedOops",
    "-XX:-UseCompressedOops",
    "-XX:+UseCompressedClassPointers",
    "-XX:-UseCompressedClassPointers",
))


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
    # See Note [B3 leyden single-pass validation]: one pass records the
    # first violation per class; reporting keeps the historical class
    # priority (whitespace/control wins over shell char regardless of
    # position, exactly like the old sequential ``any`` scans).
    bad_space = bad_shell = False
    for c in value:
        if not bad_space and (c.isspace() or ord(c) < 0x20 or ord(c) == 0x7F):
            bad_space = True
        elif not bad_shell and (c in _SHELL_CHARS or c == "="):
            bad_shell = True
        if bad_space and bad_shell:
            break
    if bad_space:
        raise ValueError(f"refused AOT path (whitespace/control): {value!r}")
    if bad_shell:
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
        # See Note [B3 leyden single-pass validation].
        if flag in _REFUSED_JVM_FLAGS or flag.startswith("-Xbootclasspath"):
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


def leyden_cli_prefix(jvm_flags: list[str] | None = None) -> list[str]:
    """In-process launch prefix for the per-program CLI legs.

    Every leg (record, create, baseline, cached, probe) carries the same
    prefix so the A/B isolates the AOT dimension: ``-Xrs`` plus the
    in-process Reexec marker (no genuine re-exec mid-training), the
    pinned native-access grant archived into the cache (mirroring
    :data:`AOT_NATIVE_ACCESS`), and the compact-object-headers polarity
    matching :func:`_compact_headers_enabled` (an explicit user polarity
    in ``jvm_flags`` is honored, never duplicated).
    """
    extra = list(jvm_flags or [])
    prefix = ["-Xrs", "-Dghcjvm.reexec.xrs=true", AOT_NATIVE_ACCESS]
    # See Note [B3 leyden single-pass validation]: one ``any`` scan,
    # shared by both polarity branches, instead of one scan per branch.
    has_compact = any("UseCompactObjectHeaders" in flag for flag in extra)
    if _compact_headers_enabled(extra):
        if not has_compact:
            prefix.append("-XX:+UseCompactObjectHeaders")
    elif not has_compact:
        prefix.append("-XX:-UseCompactObjectHeaders")
    return prefix


# Note [Leyden CLI cache proof parsing]: JDK 25 HotSpot reports a
# successful load of the requested archive as, in order, ``trying to
# map <path>``, ``Opened AOT cache <path>.``, one or more
# ``Mapped static region #N ...`` lines, an optional late
# ``Unmapping region #N ... (Bitmap)`` cleanup (the bitmap region is
# released after heap loading on both Temurin and GraalVM 25 while the
# cache stays in use), and finally ``Using AOT-linked classes: true
# ...``. The parser below is a strict chronology over exactly those
# case-sensitive messages for exactly the requested path: a mapped or
# opened line for another archive, any mapped/using/unmapping event
# before its predecessor, a duplicate ``trying``/``Opened``, a
# warning/error or fallback phrase after ``trying``, ``Using ...:
# false``, unmapping of any non-Bitmap region, a second Bitmap
# unmapping of the same region, or any decisive event after the
# terminal ``Using ...: true`` line all fail closed. Benign
# informational ``[aot]`` lines (module/heap diagnostics) are ignored.
_AOT_MAPPED_RE = re.compile(
    r"^Mapped static\s+region #(\d+) at base 0x[0-9a-fA-F]+ top 0x[0-9a-fA-F]+ \(([^)]+)\)$"
)
_AOT_UNMAPPING_RE = re.compile(
    r"^Unmapping region #(\d+) at base 0x[0-9a-fA-F]+ \(([^)]+)\)$"
)
_AOT_REJECTION_PHRASES = (
    "continuing without",
    "not usable",
    "Failed to map",
    "failed to map",
    "cannot be loaded",
    "loading failed",
    "too old to load",
    "Using AOT-linked classes: false",
)


def _aot_proof_mapped(log_text: str, cache_path: object) -> bool:
    """Whether ``log_text`` proves the requested archive mapped, in order.

    Only the JVM diagnostics log parsed here counts; program stdout
    and stderr are never consulted. Path and keyword matching are
    exact and case-sensitive (no substring/suffix acceptance). See
    Note [Leyden CLI cache proof parsing].
    """
    path = str(cache_path)
    state = 0  # 0=start, 1=trying seen, 2=opened, 3=using-true (terminal)
    mapped_count = 0
    mapped_regions: dict[int, str] = {}
    for line in log_text.splitlines():
        if "[aot] " not in line:
            continue
        msg = line.split("[aot] ", 1)[1]
        if state >= 1 and (
            "[warning][aot]" in line
            or "[error][aot]" in line
            or any(phrase in msg for phrase in _AOT_REJECTION_PHRASES)
        ):
            return False
        if msg == f"trying to map {path}":
            if state != 0:
                return False
            state = 1
            continue
        if msg.startswith("trying to map "):
            return False
        if msg == f"Opened AOT cache {path}.":
            if state != 1:
                return False
            state = 2
            continue
        if msg.startswith("Opened AOT cache "):
            return False
        mapped_match = _AOT_MAPPED_RE.match(msg)
        if mapped_match:
            if state != 2:
                return False
            mapped_regions[int(mapped_match.group(1))] = mapped_match.group(2)
            mapped_count += 1
            continue
        if msg.startswith("Mapped static"):
            return False
        unmapping_match = _AOT_UNMAPPING_RE.match(msg)
        if unmapping_match:
            if state != 2 or unmapping_match.group(2) != "Bitmap":
                return False
            region = int(unmapping_match.group(1))
            if mapped_regions.get(region) != "Bitmap":
                return False
            del mapped_regions[region]
            continue
        if msg.startswith("Unmapping region"):
            return False
        if msg.startswith("Using AOT-linked classes: true"):
            if state != 2 or mapped_count < 1:
                return False
            state = 3
            continue
        if msg.startswith("Using AOT-linked classes:"):
            return False
    return state == 3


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

    if args.forks < 1:
        print("REFUSED: --forks must be >= 1", file=sys.stderr)
        return 2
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

    # In-process launch prefix shared by every leg (record, create,
    # baseline, cached, probe): without it the launcher re-execs with
    # Reexec.withJitDefaults (compact headers enabled) while the parent
    # JVM loads the configuration with the opposite polarity, so create
    # (and use) can never map what record trained.
    prefix = leyden_cli_prefix(args.jvm_flag)
    record_flags = [*prefix, "-XX:AOTMode=record", f"-XX:AOTConfiguration={aotconf}"]
    create_flags = [
        *prefix,
        "-XX:AOTMode=create",
        f"-XX:AOTConfiguration={aotconf}",
        f"-XX:AOTCache={aotcache}",
    ]
    use_flags = [*prefix, f"-XX:AOTCache={aotcache}"]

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

    # Note [Leyden CLI cache proof]: HotSpot silently runs uncached when a
    # cache is stale/incompatible and may map a different/default archive,
    # so no timing below may be attributed to the requested cache until a
    # discarded proof fork shows the JVM itself mapping it. The proof
    # fork routes JVM ``aot`` diagnostics to a fresh private log file
    # (``-Xlog:aot:<file>``), separate from the program's stdout and
    # stderr, and only that file is parsed (see Note [Leyden CLI cache
    # proof parsing] and :func:`_aot_proof_mapped`): program output on
    # either stream therefore cannot supply or corrupt the proof, and
    # program stdout stays byte-exact for the comparison below. This
    # separation is diagnostic hygiene, not a security boundary: a
    # program running as the same user could in principle write to the
    # log path, so the proof must never be treated as one.
    proof_dir = Path(tempfile.mkdtemp(prefix="proof-", dir=out))
    proof_log = proof_dir / "aot.log"
    probe_flag = f"-Xlog:aot:{proof_log}"
    probe = run_jvm(args.java, [*use_flags, probe_flag], jar,
                    args.jar_arg, args.jvm_flag, args.timeout)
    try:
        proof_log.chmod(0o600)
        log_text = proof_log.read_text(encoding="utf-8", errors="replace")
    except OSError:
        log_text = ""
    if probe["exit_code"] != 0:
        print(f"[leyden] FAIL proof fork exit={probe['exit_code']}: {probe['argv']}",
              file=sys.stderr)
        print(log_text[-2000:], file=sys.stderr)
        print(probe["stderr"].decode("utf-8", "replace")[-2000:], file=sys.stderr)
        return 1
    mapped = _aot_proof_mapped(log_text, aotcache)
    if not mapped:
        print("[leyden] FAIL requested AOT cache not observed mapped "
              "(stale/default/skipped); refusing to time or claim a speedup",
              file=sys.stderr)
        print(log_text[-2000:], file=sys.stderr)
        print(probe["stderr"].decode("utf-8", "replace")[-2000:], file=sys.stderr)
        return 1

    print(f"[leyden] baseline: {args.forks} cold forks (same prefix, no AOT flags)")
    baseline = [
        run_jvm(args.java, prefix, jar, args.jar_arg, args.jvm_flag, args.timeout)
        for _ in range(args.forks)
    ]
    print(f"[leyden] cached: {args.forks} cold forks ({use_flags[-1]})")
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
    for sample in [probe, *baseline[1:], *cached]:
        if sample["stdout"] != reference:
            print("[leyden] FAIL stdout mismatch between baseline and cached runs",
                  file=sys.stderr)
            return 1

    base_ns = [s["wall_ns"] for s in baseline]
    cached_ns = [s["wall_ns"] for s in cached]
    base_med, cached_med = median(base_ns), median(cached_ns)
    speedup = base_med / cached_med if cached_med > 0 else float("nan")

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


# ---------------------------------------------------------------------------
# Wave 19-5 shared RTS+boot-archive Leyden cache (library API).
# ---------------------------------------------------------------------------
#
# Used by ``scripts/run_nofib.py`` (whole-process nofib), the cold-e2e bench
# (``scripts/run_native_vs_jvm_bench.py``) via
# :mod:`benchmarks/harness/compile_adapters.py`, and the thin launcher
# (through the ``GHC_JVM_AOT_CACHE`` / ``GHC_JVM_SHARED_JAR`` environment
# contract mirrored in ``ghcjvm_launcher.c`` and ``ghcjvm.rts.Reexec``).
#
# Content-hash key = ``SHA256("ghc-jvm-shared-leyden-v1" + NUL +
# java -fullversion + NUL + shared-JAR sha256 + NUL + compact-bit)``.
# The compact-headers bit is load-bearing: HotSpot refuses to map a cache
# whose ``UseCompactObjectHeaders`` polarity differs from the runtime ones
# (verified on Temurin 25.0.3), so record/create and use MUST agree.

#: Environment contract (mirrors ``Reexec`` + ``ghcjvm_launcher.c``).
AOT_CACHE_ENV = "GHC_JVM_AOT_CACHE"
AOT_SHARED_ENV = "GHC_JVM_SHARED_JAR"
AOT_DISABLE_ENV = "GHC_JVM_NO_AOT"
AOT_CACHE_DIR_ENV = "GHC_JVM_AOT_CACHE_DIR"
AOT_PROPERTY_OFF = "-Dghcjvm.aot=false"

#: Cache training entrypoint (Wave 35D cold-e2e default, SLICE F slim):
#: the RTS turn plus only the core Prelude classes through
#: ``AppClassLoader`` (the full ``--train-boot`` defining every ``hs/*``
#: class archived a ~125 MiB ``.aot`` with 472-666ms ``Create VM``; the
#: slim turn archives ~19-30 MiB with ``Create VM`` under 90ms while every
#: uncached class loads from the unchanged shared jar on demand).
AOT_TRAIN_MAIN = "ghcjvm.rts.Main"
#: Training args for :data:`AOT_TRAIN_MAIN` (no program; prints the
#: ``aot-warmup-ok`` marker and refuses loudly without core boot classes).
#: The ``--train-boot`` full-boot turn remains available in
#: ``ghcjvm.rts.Main`` (diagnostics, comparisons) but is no longer the
#: recording default.
AOT_TRAIN_ARGS = ["--train-boot-core"]
#: Warm-JIT RTS-only training entrypoint: archives Tier-4 C2 profiles for
#: ``Dispatcher``, ``RtsSwitchPoints``, and ``BigNatOps`` without preloading
#: all 207 un-executed ``hs/*`` boot classes (and zero-invocation JEP 515
#: MDOs / 207-subclass ``Code`` CHA) into ``AppClassLoader``.
AOT_WARMUP_MAIN = "ghcjvm.rts.AotWarmupMain"
AOT_WARMUP_ARGS: list[str] = []
#: Program entrypoint for cached ``-cp`` launches.
AOT_JAR_MAIN = "ghcjvm.rts.JarMain"

#: Native access grant pinned at record/create AND every use. HotSpot
#: archives ``jdk.module.enable.native.access`` into the cache and refuses
#: to map when the use-time value differs (verified on Temurin 25.0.3), so
#: both sides MUST carry the identical grant (every packaged/campaign
#: launch does).
AOT_NATIVE_ACCESS = "--enable-native-access=ALL-UNNAMED"

#: AOT diagnostics routing pinned on every cached launch. HotSpot reports
#: cache-load failures through Unified Logging (``stdout`` by default),
#: which would pollute the program's byte-exact stdout on any graceful
#: fallback; routing the ``aot`` tag to ``stderr`` keeps stdout clean
#: while preserving the mapping proof in captured stderr.
AOT_LOG_STDERR = "-Xlog:aot:stderr"

#: Key domain separator (bump when the training workload changes shape).
#: v7: v6 minus the ``AotWarmupMain`` apply/condy-dispatch training turn
#: (reverted: training ``Apply.applyVoid`` on a single monomorphic
#: receiver poisoned C2 speculation on warm IO benchmarks), so stale v6
#: caches trained with that turn invalidate.
#: v8: v7 plus the ``AotWarmupMain`` packed-``Info`` decode training turn
#: (``Info.initPackedInfos`` both modes), so stale v7 caches missing the
#: packed-decode profile invalidate.
#: v9: v8 plus the ``Main.trainLinkerWarmup`` fast-link loop
#: (``linkRootFast`` x20 on the emitted image plus one deferred demand
#: wave), so stale v8 caches missing the fast-link/wave profile
#: invalidate.
#: v10: v9 plus the v4 wired-image fill/arg ``Info`` shapes (deferred
#: ``FUNC``/``CAF`` references resolve through lazy proxies/cells), so
#: stale v9 caches missing the lazy-proxy/cell profile invalidate.
#: v11 (SLICE F): v10 with the slim ``--train-boot-core`` recording turn
#: (RTS turn plus core Prelude classes only) replacing the full-boot
#: ``--train-boot`` (every ``hs/*`` class), so stale v10 full-boot caches
#: (``~125 MiB``, ``472-666ms Create VM``) invalidate in favor of slim
#: caches (``~19-30 MiB``, ``Create VM`` under ``90ms``).
SHARED_KEY_DOMAIN = "ghc-jvm-shared-leyden-v11"
#: Warm-JIT RTS-only key domain (no ``hs/*`` boot classes in ``shared.jar``).
SHARED_WARM_KEY_DOMAIN = "ghc-jvm-shared-leyden-warm-v1"

#: Fixed ZIP timestamp for deterministic shared-JAR bytes.
_SHARED_ZIP_DATE = (1980, 1, 1, 0, 0, 0)

#: Dependency entries kept from ``bcprov`` (mirrors
#: ``ExecutableJarAssembler.depRaws``): library classes, multi-release
#: versioned classes, and service registrations. Manifest, stale signing
#: material, and module descriptors are skipped.
_DEP_KEEP_PREFIXES = ("org/bouncycastle/", "META-INF/versions/", "META-INF/services/")


def _aot_env_disabled() -> bool:
    """Whether :env:`GHC_JVM_NO_AOT` disables the AOT dimension."""
    value = os.environ.get(AOT_DISABLE_ENV, "").strip().lower()
    # See Note [B3 leyden single-pass validation].
    return value in _AFFIRMATIVE_VALUES


def _compact_headers_enabled(extra_jvm_flags: list[str] | None = None) -> bool:
    """Whether the shared cache must train with compact object headers.

    Default on (mirroring ``Reexec.withJitDefaults``): ``GHCJVM_NO_COMPACT_HEADERS=1``
    (also ``true``/``yes``) or an explicit ``-XX:-UseCompactObjectHeaders``
    polarity opts out.
    """
    # See Note [B3 leyden single-pass validation].
    if os.environ.get("GHCJVM_NO_COMPACT_HEADERS", "").strip().lower() in _AFFIRMATIVE_VALUES:
        return False
    for flag in extra_jvm_flags or []:
        if flag == "-XX:-UseCompactObjectHeaders":
            return False
    return True


def _aot_property_disabled(extra_jvm_flags: list[str] | None = None) -> bool:
    """Whether ``-Dghcjvm.aot=false`` is explicitly selected."""
    return AOT_PROPERTY_OFF in (extra_jvm_flags or [])


def aot_dimension_disabled(extra_jvm_flags: list[str] | None = None) -> bool:
    """Graceful opt-out: env ``GHC_JVM_NO_AOT`` or ``-Dghcjvm.aot=false``."""
    return _aot_env_disabled() or _aot_property_disabled(extra_jvm_flags)


def is_graal_java(java: str) -> bool:
    """Whether ``java`` identifies as a GraalVM runtime.

    Identity only — it no longer implies "no AOTCache": GraalVM 25+
    ships the HotSpot Leyden JEP 483/514/515 CLI (verified on GraalVM CE
    25.0.2: record/create/map with byte-identical program output), so
    callers gate on :func:`leyden_aot_supported`, never on this alone.
    """
    try:
        proc = subprocess.run(
            [java, "-version"],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=30.0,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return False
    combined = f"{proc.stdout or ''}\n{proc.stderr or ''}".lower()
    return proc.returncode == 0 and "graal" in combined


#: Per-``java`` cache for :func:`leyden_aot_supported` (one probe fork per
#: binary per process; campaigns resolve the suite cache once).
_AOT_SUPPORT_CACHE: dict[str, bool] = {}


def leyden_aot_supported(java: str) -> bool:
    """Whether ``java`` can train and map a Leyden ``-XX:AOTCache``.

    Non-GraalVM runtimes keep the historical behavior (assumed capable;
    training still fails closed on a genuinely incapable JDK). GraalVM
    runtimes are probed once for the Leyden record CLI: GraalVM 25+
    accepts ``-XX:AOTMode=record`` (JEP 483/514/515); older GraalVM
    builds print ``Unrecognized VM option`` and stay on the uncached
    fallback. Unknown/probe failures fail safe to ``False``.
    """
    if java in _AOT_SUPPORT_CACHE:
        return _AOT_SUPPORT_CACHE[java]
    supported = _probe_leyden_aot(java)
    _AOT_SUPPORT_CACHE[java] = supported
    return supported


def _probe_leyden_aot(java: str) -> bool:
    """One-fork Leyden CLI probe (``False`` on any doubt)."""
    if not is_graal_java(java):
        return True
    try:
        proc = subprocess.run(
            [java, "-XX:AOTMode=record", "-version"],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=30.0,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return False
    combined = f"{proc.stdout or ''}\n{proc.stderr or ''}".lower()
    if "unrecognized" in combined:
        return False
    return (
        "aotmode" in combined
        or "aotconfiguration" in combined
        or "aotcacheoutput" in combined
    )


def java_fullversion(java: str, timeout_s: float = 60.0) -> str:
    """The ``java -fullversion`` line (empty string when unresolvable)."""
    try:
        proc = subprocess.run(
            [java, "-fullversion"],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=timeout_s,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return ""
    if proc.returncode != 0:
        return ""
    return f"{proc.stdout or ''}{proc.stderr or ''}".strip()


def sha256_file(path: Path, *, chunk_bytes: int = 1 << 20) -> str:
    """Hex SHA256 of a file (fail-closed on missing/unreadable input)."""
    import hashlib

    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        while True:
            chunk = handle.read(chunk_bytes)
            if not chunk:
                break
            digest.update(chunk)
    return digest.hexdigest()


def default_cache_dir() -> Path:
    """Owned cache root: ``GHC_JVM_AOT_CACHE_DIR`` or ``~/.cache/ghc-jvm/aot``."""
    override = os.environ.get(AOT_CACHE_DIR_ENV, "").strip()
    if override:
        return Path(override)
    xdg = os.environ.get("XDG_CACHE_HOME", "").strip()
    if xdg:
        return Path(xdg) / "ghc-jvm" / "aot"
    return Path.home() / ".cache" / "ghc-jvm" / "aot"


def _layout_flags(extra_jvm_flags: list[str] | None = None) -> list[str]:
    """Sorted unique collector / oop-encoding flags that alter CDS/AOT layout.

    HotSpot archives ``UseCompressedOops`` / ``UseCompressedClassPointers`` /
    collector-specific barrier shapes (e.g. ``-XX:+UseZGC`` disables
    compressed oops) into the ``.aot`` cache and refuses to map when the
    runtime collector/pointer mode differs.
    """
    selected: set[str] = set()
    for flag in extra_jvm_flags or []:
        if not isinstance(flag, str):
            continue
        if (
            (flag.startswith(("-XX:+Use", "-XX:-Use")) and flag.endswith("GC"))
            or flag.startswith("-Dghcjvm.")
            # See Note [B3 leyden single-pass validation].
            or flag in _LAYOUT_EXACT_FLAGS
        ):
            selected.add(flag)
    return sorted(selected)


def shared_cache_key(
    java: str,
    shared_jar: Path,
    *,
    compact: bool,
    extra_jvm_flags: list[str] | None = None,
    training_profile: str = "cold",
) -> str:
    """Content-hash key binding JDK identity + shared-JAR bytes + headers/GC.

    The JDK fingerprint is the full ``java -fullversion`` text (a JDK swap
    resolves to a different, absent key and falls back gracefully); the
    ``compact`` bit mirrors ``-XX:+UseCompactObjectHeaders`` and ``layout``
    binds any collector/compressed-oops override (such as ``-XX:+UseZGC``).
    """
    import hashlib

    if training_profile not in ("cold", "warm"):
        raise ValueError(f"unsupported AOT training_profile: {training_profile!r}")
    domain = SHARED_WARM_KEY_DOMAIN if training_profile == "warm" else SHARED_KEY_DOMAIN
    fingerprint = java_fullversion(java)
    if not fingerprint:
        raise ValueError(f"cannot fingerprint JDK for AOT key: {java!r}")
    jar_hash = sha256_file(shared_jar)
    parts = [
        domain,
        fingerprint,
        jar_hash,
        "compact=1" if compact else "compact=0",
    ]
    layout = _layout_flags(extra_jvm_flags)
    if layout:
        parts.append("layout=" + ",".join(layout))
    payload = "\0".join(parts)
    return hashlib.sha256(payload.encode("utf-8")).hexdigest()


def shared_jar_path(cache_dir: Path, key: str) -> Path:
    """Canonical shared-JAR path for ``key`` (validated hex token)."""
    # See Note [B3 leyden single-pass validation].
    if not key or len(key) != 64 or any(c not in _HEX_DIGITS for c in key):
        raise ValueError(f"refused AOT key (want 64 lowercase hex chars): {key!r}")
    return cache_dir / f"ghc-jvm-shared-{key}.jar"


def shared_aot_path(cache_dir: Path, key: str) -> Path:
    """Canonical shared ``.aot`` path for ``key``."""
    # See Note [B3 leyden single-pass validation].
    if not key or len(key) != 64 or any(c not in _HEX_DIGITS for c in key):
        raise ValueError(f"refused AOT key (want 64 lowercase hex chars): {key!r}")
    return cache_dir / f"ghc-jvm-shared-{key}.aot"


def _deterministic_info(name: str) -> "zipfile.ZipInfo":
    import zipfile

    info = zipfile.ZipInfo(filename=name, date_time=_SHARED_ZIP_DATE)
    info.compress_type = zipfile.ZIP_DEFLATED
    info.external_attr = 0o644 << 16
    return info


def _read_dep_entries(bcprov_jar: Path) -> dict[str, bytes]:
    """Filtered ``bcprov`` entries (mirror ``depRaws``)."""
    import zipfile

    kept: dict[str, bytes] = {}
    with zipfile.ZipFile(bcprov_jar) as jar:
        for item in jar.infolist():
            if item.is_dir():
                continue
            name = item.filename
            if name == "META-INF/MANIFEST.MF":
                continue
            if name == "module-info.class" or name.endswith("/module-info.class"):
                continue
            lower = name.lower()
            if name.startswith("META-INF/") and (
                name.endswith(".SF") or lower.endswith((".dsa", ".rsa", ".ec"))
            ):
                continue
            if not name.startswith(_DEP_KEEP_PREFIXES):
                continue
            kept[name] = jar.read(name)
    if not kept:
        raise ValueError(f"dependency jar contributes no classes: {bcprov_jar}")
    return kept


def _read_boot_entries(boot_archive_jar: Path) -> dict[str, bytes]:
    """Boot-archive entries minus the manifest (mirror ``bootRaws``)."""
    import zipfile

    entries: dict[str, bytes] = {}
    with zipfile.ZipFile(boot_archive_jar) as jar:
        for item in jar.infolist():
            if item.is_dir() or item.filename == "META-INF/MANIFEST.MF":
                continue
            entries[item.filename] = jar.read(item.filename)
    if not entries:
        raise ValueError(f"boot archive contributes no entries: {boot_archive_jar}")
    return entries


def _read_rts_entries(rts_source: Path) -> dict[str, bytes]:
    """RTS entries from a classes directory or an RTS jar."""
    import zipfile

    entries: dict[str, bytes] = {}
    if rts_source.is_dir():
        for path in sorted(rts_source.rglob("*")):
            if path.is_file():
                entries[path.relative_to(rts_source).as_posix()] = path.read_bytes()
    elif rts_source.is_file() and rts_source.suffix == ".jar":
        with zipfile.ZipFile(rts_source) as jar:
            for item in jar.infolist():
                if item.is_dir() or item.filename == "META-INF/MANIFEST.MF":
                    continue
                entries[item.filename] = jar.read(item.filename)
    else:
        raise ValueError(f"RTS source is neither a classes dir nor a jar: {rts_source}")
    if not entries:
        raise ValueError(f"RTS source contributes no entries: {rts_source}")
    return entries


def _encode_boot_digests(boot_entries: dict[str, bytes]) -> bytes:
    """Encode sorted ``hs/**`` SHA-256 digests for ``WiredImage`` (v4).

    Wave 35D v4 keys are exact ZIP entry paths for BOTH ``hs/**/*.class``
    and ``hs/**/*.link.json`` so ``Linker`` verifies a wired row's class,
    manifest, and companion bytes with zero inflation from the program jar.
    """
    import hashlib
    import struct

    rows: list[tuple[bytes, bytes]] = []
    for name in sorted(boot_entries):
        if not name.startswith("hs/"):
            continue
        # See Note [B3 leyden single-pass validation]: one C-level
        # suffix scan instead of two.
        if not name.endswith((".class", ".link.json")):
            continue
        key_utf8 = name.encode("utf-8")
        if len(key_utf8) > 0xFFFF:
            raise ValueError(f"boot entry name too long: {name}")
        rows.append((key_utf8, hashlib.sha256(boot_entries[name]).digest()))
    buf = bytearray(b"GJBD\x00\x00\x00\x01")
    buf.extend(struct.pack(">I", len(rows)))
    for key_utf8, sha in rows:
        buf.extend(struct.pack(">H", len(key_utf8)))
        buf.extend(key_utf8)
        buf.extend(sha)
    return bytes(buf)


def assemble_shared_jar(
    rts_source: Path,
    boot_archive_jar: Path,
    bcprov_jar: Path,
    out_path: Path,
    *,
    include_boot: bool = True,
) -> Path:
    """Assemble the deterministic shared RTS[+boot]+bcprov JAR (atomic write).

    Layout mirrors :mod:`ExecutableJarAssembler`: every entry is kept under
    its own path (duplicate paths across sources refuse); the manifest is
    minimal with no ``Main-Class`` (the shared JAR is only ever the
    ``-cp`` prefix, never ``-jar`` — executing it refuses loudly).
    When ``include_boot=False`` (``training_profile="warm"``), ``hs/**`` and
    ``boot-digests.bin`` are omitted so warm-JIT benchmarks load only their
    pruned reachable ``hs/*`` classes with unpolluted MDOs and narrow CHA.
    Returns ``out_path``.
    """
    import zipfile

    sources: list[tuple[str, dict[str, bytes]]] = [
        ("rts", _read_rts_entries(rts_source)),
    ]
    boot_entries: dict[str, bytes] | None = None
    if include_boot:
        boot_entries = _read_boot_entries(boot_archive_jar)
        sources.append(("boot", boot_entries))
    sources.append(("dep", _read_dep_entries(bcprov_jar)))
    entries: dict[str, bytes] = {}
    for source_name, source_entries in sources:
        for name, data in source_entries.items():
            if name in entries:
                raise ValueError(
                    f"duplicate zip entry across shared-jar sources: {name!r} ({source_name})"
                )
            entries[name] = data
    boot_digests_entry = "META-INF/ghcjvm/boot-digests.bin"
    if boot_entries is not None:
        entries[boot_digests_entry] = _encode_boot_digests(boot_entries)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    tmp_path = out_path.with_name(out_path.name + ".tmp")
    manifest = b"Manifest-Version: 1.0\r\nCreated-By: ghc-jvm-leyden-shared\r\n\r\n"
    with zipfile.ZipFile(tmp_path, "w") as jar:
        stored = zipfile.ZipInfo(filename="META-INF/MANIFEST.MF", date_time=_SHARED_ZIP_DATE)
        stored.compress_type = zipfile.ZIP_STORED
        stored.external_attr = 0o644 << 16
        jar.writestr(stored, manifest)
        for name in sorted(entries):
            info = _deterministic_info(name)
            if name == boot_digests_entry:
                info.compress_type = zipfile.ZIP_STORED
            jar.writestr(info, entries[name])
    tmp_path.replace(out_path)
    return out_path


def _acquire_cache_lock(lock_path: Path):
    """Best-effort exclusive file lock (POSIX ``flock``; no-op fallback)."""
    import contextlib

    @contextlib.contextmanager
    def _locked():
        try:
            import fcntl
        except ImportError:  # pragma: no cover - POSIX-only environments
            yield
            return
        lock_path.parent.mkdir(parents=True, exist_ok=True)
        with open(lock_path, "w", encoding="utf-8") as handle:
            try:
                fcntl.flock(handle.fileno(), fcntl.LOCK_EX)
            except OSError:
                pass
            try:
                yield
            finally:
                try:
                    fcntl.flock(handle.fileno(), fcntl.LOCK_UN)
                except OSError:
                    pass

    return _locked()


def _check_aot_usable(aot_path: Path) -> bool:
    try:
        return aot_path.is_file() and aot_path.stat().st_size > 0
    except OSError:
        return False


def ensure_shared_cache(
    java: str,
    shared_jar: Path,
    cache_dir: Path,
    *,
    extra_jvm_flags: list[str] | None = None,
    timeout_s: float = 600.0,
    training_profile: str = "cold",
) -> Path:
    """Build (once, atomically) and return the shared ``.aot`` cache path.

    No-op fast path when the content-hashed cache already exists. Record
    and create both train ``ghcjvm.rts.Main --train-boot-core`` for
    ``"cold"`` (or ``ghcjvm.rts.AotWarmupMain`` for ``"warm"``) on
    exactly ``-cp <shared.jar>`` with the compact-headers
    polarity baked into the key, so use-time flags MUST match (the argv
    builders below enforce this). Concurrent processes serialize on a
    lockfile; the final cache lands via temp file + atomic rename so
    readers never observe a torn cache. Raises on training failure
    (fail-closed: a broken training run never masquerades as a usable
    cache).
    """
    extra = list(extra_jvm_flags or [])
    compact = _compact_headers_enabled(extra)
    key = shared_cache_key(
        java, shared_jar, compact=compact, extra_jvm_flags=extra,
        training_profile=training_profile,
    )
    aot_path = shared_aot_path(cache_dir, key)
    if _check_aot_usable(aot_path):
        return aot_path
    cache_dir.mkdir(parents=True, exist_ok=True)
    lock_path = cache_dir / f"ghc-jvm-shared-{key}.lock"
    with _acquire_cache_lock(lock_path):
        if _check_aot_usable(aot_path):
            return aot_path
        # Caller ergonomics ride along, but the compact-headers polarity is
        # pinned to the key and the native-access grant is pinned outright:
        # record/create and every use observe the same object headers and
        # module access (HotSpot maps nothing otherwise — verified). A
        # conflicting caller grant fails closed instead of training a cache
        # that could never map.
        for flag in extra:
            if flag.startswith("--enable-native-access=") and flag != AOT_NATIVE_ACCESS:
                raise ValueError(
                    f"refused conflicting native-access grant for AOT training: {flag!r} "
                    f"(want {AOT_NATIVE_ACCESS})"
                )
        train_flags = list(extra)
        # See Note [B3 leyden single-pass validation]: one set copy
        # probes all three appends in O(1) each instead of rescanning
        # the flag list per append; ``train_flags`` order is unchanged.
        train_set = set(train_flags)
        if compact and "-XX:+UseCompactObjectHeaders" not in train_set:
            train_flags.append("-XX:+UseCompactObjectHeaders")
            train_set.add("-XX:+UseCompactObjectHeaders")
        if not compact and "-XX:-UseCompactObjectHeaders" not in train_set:
            train_flags.append("-XX:-UseCompactObjectHeaders")
            train_set.add("-XX:-UseCompactObjectHeaders")
        if AOT_NATIVE_ACCESS not in train_set:
            train_flags.append(AOT_NATIVE_ACCESS)
            train_set.add(AOT_NATIVE_ACCESS)
        tmp_conf = aot_path.with_name(aot_path.name + ".aotconf.tmp")
        tmp_aot = aot_path.with_name(aot_path.name + ".tmp")
        for stale in (tmp_conf, tmp_aot):
            try:
                stale.unlink()
            except OSError:
                pass
        train_main = AOT_WARMUP_MAIN if training_profile == "warm" else AOT_TRAIN_MAIN
        train_args = AOT_WARMUP_ARGS if training_profile == "warm" else AOT_TRAIN_ARGS
        prefix = [java, *train_flags]
        record = [*prefix,
                  "-XX:AOTMode=record",
                  f"-XX:AOTConfiguration={tmp_conf}",
                  "-cp", str(shared_jar), train_main, *train_args]
        _run_training(record, timeout_s, "record", expect_marker=True)
        if not _check_aot_usable(tmp_conf):
            raise RuntimeError(f"Leyden record produced no configuration: {tmp_conf}")
        create = [*prefix,
                  "-XX:AOTMode=create",
                  f"-XX:AOTConfiguration={tmp_conf}",
                  f"-XX:AOTCache={tmp_aot}",
                  "-cp", str(shared_jar), train_main, *train_args]
        # Create mode assembles the archive from the recorded
        # configuration (HotSpot reports creation on stdout instead of
        # running the training main), so only exit 0 + artifact count.
        _run_training(create, timeout_s, "create", expect_marker=False)
        if not _check_aot_usable(tmp_aot):
            raise RuntimeError(f"Leyden create produced no AOT cache: {tmp_aot}")
        tmp_aot.replace(aot_path)
        try:
            tmp_conf.unlink()
        except OSError:
            pass
        return aot_path


def _run_training(
    argv: list[str], timeout_s: float, phase: str, *,
    expect_marker: bool = True,
) -> None:
    """Run one training fork; fail closed on timeout/exit/stdout mismatch.

    The ``record`` fork executes the training main (``aot-warmup-ok``
    required); the ``create`` fork assembles the archive from the recorded
    configuration (exit 0 + artifact required, marker not printed).
    """
    try:
        proc = subprocess.run(
            argv,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout_s,
        )
    except subprocess.TimeoutExpired as exc:
        raise RuntimeError(f"Leyden {phase} timed out after {timeout_s}s: {argv}") from exc
    if proc.returncode != 0:
        tail = (proc.stderr or b"").decode("utf-8", "replace")[-2000:]
        raise RuntimeError(f"Leyden {phase} exit={proc.returncode}: {tail}")
    if expect_marker and b"aot-warmup-ok" not in (proc.stdout or b""):
        tail = (proc.stderr or b"").decode("utf-8", "replace")[-2000:]
        raise RuntimeError(f"Leyden {phase} missing aot-warmup-ok: {tail}")


def resolve_shared_cache(
    java: str,
    shared_jar: Path,
    cache_dir: Path,
    *,
    extra_jvm_flags: list[str] | None = None,
    training_profile: str = "cold",
) -> Path | None:
    """Return the usable shared ``.aot`` path, or None (graceful fallback).

    None (zero warnings) when AOT is disabled (``GHC_JVM_NO_AOT`` /
    ``-Dghcjvm.aot=false``), when ``java`` lacks Leyden support (pre-25
    GraalVM per :func:`leyden_aot_supported` — preserves
    ``INV-COMP-003``), when explicit user ``-XX:AOT*`` flags own the
    dimension, or when no cache was built for this exact JDK +
    shared-JAR + header configuration (fingerprint mismatch included).
    """
    extra = list(extra_jvm_flags or [])
    if aot_dimension_disabled(extra):
        return None
    if any(
        flag.startswith("-XX:AOTCache=")
        or flag.startswith("-XX:AOTConfiguration=")
        or flag.startswith("-XX:AOTMode=")
        for flag in extra
    ):
        return None
    if not leyden_aot_supported(java):
        return None
    try:
        compact = _compact_headers_enabled(extra)
        key = shared_cache_key(
            java, shared_jar, compact=compact, extra_jvm_flags=extra,
            training_profile=training_profile,
        )
    except (ValueError, OSError):
        return None
    candidate = shared_aot_path(cache_dir, key)
    return candidate if _check_aot_usable(candidate) else None


def cached_program_argv(
    java: str,
    shared_jar: Path,
    program_jar: Path,
    aot_path: Path,
    *,
    jvm_flags: list[str] | None = None,
    profile_flags: list[str] | None = None,
    program_args: list[str] | None = None,
    tmpdir: str | None = None,
    main: str = AOT_JAR_MAIN,
) -> list[str]:
    """Launch argv mapping the shared cache (appended ``-cp`` prefix).

    ``jvm_flags`` (ergonomics + validated extras, heap included) splice
    before the cache flag; ``-XX:AOTCache`` + ``-cp <shared>:<program>``
    + ``-Dghcjvm.app.jar=<program>`` + ``JarMain`` replace ``-jar``.
    ``JarMain`` locates entry metadata and user modules in the program JAR
    via ``-Dghcjvm.app.jar`` even though its own classes load from the
    shared JAR first on the classpath.
    """
    argv: list[str] = [java, "-Xrs", "-Dghcjvm.reexec.xrs=true"]
    if tmpdir is not None:
        argv.append(f"-Djava.io.tmpdir={tmpdir}")
    argv += list(profile_flags or [])
    argv += [AOT_NATIVE_ACCESS]
    argv += list(jvm_flags or [])
    argv += [
        f"-XX:AOTCache={aot_path}",
        # Cache diagnostics to stderr: a graceful-fallback refusal must
        # never pollute the program's byte-exact stdout (verified).
        AOT_LOG_STDERR,
        "-Xlog:cds*=warning:stderr",
        "-Xlog:aot*=warning:stderr",
        "-cp", f"{shared_jar}{os.pathsep}{program_jar}",
        f"-Dghcjvm.app.jar={program_jar}",
        main,
        *(program_args or []),
    ]
    return argv


def launcher_env_for_aot(aot_path: Path, shared_jar: Path) -> dict[str, str]:
    """Environment for thin-launcher shared-cache mode (plus cache dir)."""
    return {AOT_CACHE_ENV: str(aot_path), AOT_SHARED_ENV: str(shared_jar)}


if __name__ == "__main__":
    raise SystemExit(main())
