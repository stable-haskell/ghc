#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Tier 5 extended real-world Haskell benchmark suite runner (Section 12).

Modes:

- ``--mode list``: print the runnable Tier 5 families (id, layer, path,
  variants) honoring ``--layer``, ``--family``/``--families`` and
  ``--include-blocked``. Blocked families (``aeson-megaparsec``) are
  hidden by default and shown as ``blocked-pending-pin-approval`` only
  when explicitly queried.
- ``--mode validate-manifest``: schema- and consistency-check
  ``benchmarks/suite/tier5/manifest.json`` against every ``bench.json``
  (exit 0 when valid, exit 1 with diagnostics otherwise).
- ``--mode measure``: fail-closed ``< 2.0x`` sequencing gate. Reads
  ``docs/reports/perf-history.json`` (latest snapshot, warm and cold cell
  ratios) and refuses (exit 2) with a diagnostic listing every existing
  suite cell ``>= 2.0x`` or missing data. Tier-5 measurement campaigns
  must NOT run until the existing suite reaches ``< 2.0x`` across the
  board. This mode performs no compilation and no timing.
- ``--mode oracle-smoke``: functional compilation + single small-scale
  parameter verification with the pinned native GHC 9.14 oracle. Each
  selected runnable family (every variant of multi-variant families such
  as ``alex-happy-parsec-frontends`` and ``bytestring-json-parsec``) is
  compiled with ``-O1 -Wall -Werror`` (plus per-family ``ghc_flags`` from
  ``bench.json``, e.g. ``-package ghc``) and run twice with smoke-scale
  parameters; the runner checks exit 0, a deterministic ``checksum`` line,
  and byte-identical stdout across runs. Selection honors ``--layer``
  (``1``, ``2``, ``all``), ``--family``/``--families``, and
  ``--variants``. Zero wall-clock performance claims are recorded.
  ``aeson-megaparsec`` is reported as
  ``skipped-pending-pin-approval``, never as a pass.
- ``--mode smoke``: differential native-vs-JVM smoke parity
  (INV-TEST-004). Each selected runnable family is compiled from the
  SAME canonical ``.hs`` sources with both the native oracle
  (``--ghc``) and ``jvm-unknown-java25-ghc`` (``--jvm-ghc``), then
  both binaries run the smoke-scale workload across ``--seeds``
  (default ``11,23``); a record passes only on byte-identical
  stdout per seed plus matching ``checksum`` lines. JVM builds that
  die on modules outside the JVM boot closure are recorded as
  ``blocked-jvm-package-gap`` with the driver diagnostic -- never a
  pass, never silent. Zero wall-clock performance claims are
  recorded; the ``< 2.0x`` sequencing gate is untouched (it lives
  exclusively in ``--mode measure``).

Compilation note: the shared ``benchmarks/harness/BenchmarkHarness.hs``
(which this slice must not modify) carries one grandfathered
``-Wunused-local-binds`` warning (``dts``, GHC-40910) under the pinned
GHC 9.14 ``-Wall``. Family builds therefore add the single demotion
``-Wno-error=unused-local-binds`` while keeping ``-O1 -Wall -Werror`` in
argv, and additionally FAIL any build whose ``warning:`` output references
``tier5/`` sources, so Tier 5 workload code itself stays warning-free.

All scratch build/run outputs live under the required external ``--out``
directory (refused when inside the repository). Children run argv-style
with process-group cleanup. Python is repository validation/orchestration
tooling (INV-COMP-006): it never becomes a dependency of a shipped
compiler, launcher, daemon, or generated program.

Exit status: 0 success; 1 build/run/smoke mismatch failure; 2 usage error
or ``--mode measure`` gate refusal.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import signal
import subprocess
import sys
from pathlib import Path

TOOL = "run_tier5_suite.py"

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
)
DEFAULT_PERF_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"
TIER5_MANIFEST = ROOT / "benchmarks" / "suite" / "tier5" / "manifest.json"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
TIER5_DIR = ROOT / "benchmarks" / "suite" / "tier5"

GATE_RATIO = 2.0
CHECKSUM_RE = re.compile(r"^checksum (\d+)$", re.MULTILINE)

# Note [B3 tier5 single-pass flag/package probes]: the allowed-flag set
# was rebuilt on every ``check_ghc_flags`` call and the package-name
# pattern recompiled on every flag pair; both are hoisted once with
# byte-identical matching and refusal messages.
_GHC_FLAG_ALLOWED = frozenset({"-package", "-hidden-package", "-expose-package"})
_GHC_PKG_NAME_RE = re.compile(r"[A-Za-z][A-Za-z0-9_-]*")


class UsageError(Exception):
    pass


class GateRefused(Exception):
    def __init__(self, snapshot_id: str, violations: list[str]) -> None:
        self.snapshot_id = snapshot_id
        self.violations = violations
        lines = [
            f"tier5 measurement gate REFUSED on snapshot '{snapshot_id}':",
            f"  {len(violations)} existing-suite cell(s) violate the < 2.0x rule.",
            "  Do NOT run Tier-5 measurement campaigns until the existing",
            "  benchmark suite reaches < 2.0x across the board.",
        ]
        for v in violations:
            lines.append(f"  - {v}")
        super().__init__("\n".join(lines))


def load_perf_history(path: Path) -> dict:
    try:
        with open(path, encoding="utf-8") as fh:
            return json.load(fh)
    except FileNotFoundError as exc:
        raise UsageError(f"perf-history not found: {path}") from exc
    except json.JSONDecodeError as exc:
        raise UsageError(f"perf-history is not valid JSON: {path}: {exc}") from exc


def check_measure_gate(history: dict) -> tuple[str, list[str]]:
    """Return (latest snapshot id, violations). Empty violations admit."""
    snapshots = history.get("snapshots")
    if not snapshots:
        raise UsageError("perf-history has no snapshots; cannot verify < 2.0x")
    latest = snapshots[-1]
    snapshot_id = str(latest.get("id", "<unknown>"))
    cells = latest.get("cells") or {}
    if not cells:
        raise UsageError(f"snapshot '{snapshot_id}' has no cells; cannot verify < 2.0x")
    violations: list[str] = []
    for name in sorted(cells):
        cell = cells[name] or {}
        for key, label in (("warm_ratio", "warm"), ("cold_ratio", "cold")):
            ratio = cell.get(key)
            if ratio is None:
                violations.append(f"{name} {label}: missing data (fail closed)")
            elif not isinstance(ratio, (int, float)):
                violations.append(f"{name} {label}: non-numeric ratio {ratio!r} (fail closed)")
            elif ratio >= GATE_RATIO:
                violations.append(f"{name} {label}: ratio {ratio:.4f} >= {GATE_RATIO}")
    return snapshot_id, violations


def load_tier5_manifest() -> dict:
    try:
        with open(TIER5_MANIFEST, encoding="utf-8") as fh:
            return json.load(fh)
    except FileNotFoundError as exc:
        raise UsageError(f"tier5 manifest not found: {TIER5_MANIFEST}") from exc


def family_bench(family: dict) -> dict | None:
    """Load a family's bench.json; None when blocked-pending-pin-approval."""
    if family.get("status") == "blocked-pending-pin-approval":
        return None
    path = TIER5_DIR / family["path"] / "bench.json"
    try:
        with open(path, encoding="utf-8") as fh:
            return json.load(fh)
    except FileNotFoundError as exc:
        raise UsageError(f"bench.json not found for family {family.get('id')}: {path}") from exc


def runnable_families(manifest: dict, only: list[str] | None = None) -> list[tuple[dict, dict | None]]:
    # Note [B3 tier5 single-pass family filter]: the ``only`` allow-list
    # was scanned linearly per family (O(F*O)); it is materialized once
    # as a set so the selection walk probes O(1) per family with
    # identical order and refusal messages.
    only_set = set(only) if only else None
    out: list[tuple[dict, dict | None]] = []
    for family in manifest.get("families", []):
        fid = family.get("id", "")
        if only_set is not None and fid not in only_set:
            continue
        out.append((family, family_bench(family)))
    if only_set is not None:
        known = {f.get("id") for f in manifest.get("families", [])}
        for fid in only or []:
            if fid not in known:
                raise UsageError(f"unknown tier5 family: {fid}")
    return out


def normalize_layer(raw: str | None) -> str:
    if raw in (None, "all"):
        return "all"
    if raw in ("1", "2"):
        return raw
    raise UsageError(f"--layer must be one of 1, 2, all (got {raw!r})")


def select_families(
    manifest: dict,
    layer: str | None = None,
    only: list[str] | None = None,
    include_blocked: bool = False,
) -> list[tuple[dict, dict | None]]:
    """Layer- and family-filtered selection.

    Blocked families are dropped unless ``include_blocked`` is set (in
    which case they are returned with ``bench=None`` and reported as
    skipped-pending-pin-approval, never built). Unknown ids and bad
    layers are usage errors.
    """
    want = normalize_layer(layer)
    # Note [B3 tier5 single-pass family filter]: see
    # ``runnable_families``; the same O(F*O) linear allow-list scan is
    # hoisted to one set for the selection walk below.
    only_set = set(only) if only else None
    if only_set is not None:
        known = {f.get("id") for f in manifest.get("families", [])}
        for fid in only or []:
            if fid not in known:
                raise UsageError(f"unknown tier5 family: {fid}")
    out: list[tuple[dict, dict | None]] = []
    for family in manifest.get("families", []):
        fid = family.get("id", "")
        if only_set is not None and fid not in only_set:
            continue
        if want != "all" and str(family.get("layer", "")) != want:
            continue
        bench = family_bench(family)
        if bench is None and not include_blocked:
            continue
        out.append((family, bench))
    return out


def validate_tier5_manifest(manifest: dict) -> list[str]:
    """Return a list of manifest/bench.json problems; empty means valid."""
    errors: list[str] = []
    if manifest.get("schema") != "ghcjvm-native-jvm-suite-manifest-v1":
        errors.append(f"unexpected schema: {manifest.get('schema')!r}")
    families = manifest.get("families", [])
    seen: set[str] = set()
    for family in families:
        fid = family.get("id", "")
        if not fid:
            errors.append("family with empty id")
            continue
        if fid in seen:
            errors.append(f"duplicate family id: {fid}")
        seen.add(fid)
        if family.get("tier") != 5:
            errors.append(f"{fid}: tier must be 5 (got {family.get('tier')!r})")
        layer = family.get("layer")
        if layer not in (1, 2):
            errors.append(f"{fid}: layer must be 1 or 2 (got {layer!r})")
        path = family.get("path", "")
        if not path or not str(path).startswith(f"layer{layer}/"):
            errors.append(f"{fid}: path {path!r} does not match layer {layer}")
        src_dir = TIER5_DIR / str(path)
        if not src_dir.is_dir():
            errors.append(f"{fid}: missing directory {src_dir}")
            continue
        if family.get("status") == "blocked-pending-pin-approval":
            if family.get("variants"):
                errors.append(f"{fid}: blocked family must have empty variants")
            continue
        bench = family_bench(family)
        if bench is None:
            errors.append(f"{fid}: runnable family has no bench.json")
            continue
        if bench.get("id") != fid:
            errors.append(f"{fid}: bench.json id mismatch ({bench.get('id')!r})")
        if bench.get("tier") != 5:
            errors.append(f"{fid}: bench.json tier must be 5")
        variants = bench.get("variants")
        if not isinstance(variants, list) or not variants or not all(isinstance(v, str) for v in variants):
            errors.append(f"{fid}: bench.json variants must be a non-empty string list")
        params = bench.get("parameters")
        smoke = bench.get("smoke_parameters")
        if not isinstance(params, dict) or not params:
            errors.append(f"{fid}: bench.json parameters must be a non-empty map")
            params = {}
        if not isinstance(smoke, dict) or not smoke:
            errors.append(f"{fid}: bench.json smoke_parameters must be a non-empty map")
            smoke = {}
        for key, sval in smoke.items():
            if key not in params:
                errors.append(f"{fid}: smoke parameter {key!r} missing from parameters")
            elif isinstance(sval, (int, float)) and isinstance(params[key], (int, float)):
                if not sval < params[key]:
                    errors.append(f"{fid}.{key}: smoke value {sval!r} is not smaller than full {params[key]!r}")
        deps = bench.get("dependencies")
        if not isinstance(deps, list) or not deps:
            errors.append(f"{fid}: bench.json dependencies must be a non-empty list")
        for mod in bench.get("modules", ["Main.hs"]):
            if not (src_dir / mod).is_file():
                errors.append(f"{fid}: listed module missing: {path}/{mod}")
        if not (src_dir / "Main.hs").is_file():
            errors.append(f"{fid}: missing Main.hs in {path}")
        try:
            check_ghc_flags(bench.get("ghc_flags"), fid)
        except UsageError as exc:
            errors.append(str(exc))
    return errors


def check_ghc_flags(flags: object, family_id: str) -> list[str]:
    """Validate per-family ``ghc_flags`` from bench.json.

    Only extra package/module affordances are allowed: ``-package <name>``
    pairs and ``-hidden-package``/``-expose-package`` pairs, with plain
    Haskell package names. Anything else is a usage error so the shared
    ``-O1 -Wall -Werror`` baseline can never be weakened (INV-TEST-003).
    """
    if flags is None:
        return []
    if not isinstance(flags, list) or not all(isinstance(f, str) for f in flags):
        raise UsageError(f"family {family_id}: ghc_flags must be a list of strings")
    out: list[str] = []
    i = 0
    while i < len(flags):
        flag = flags[i]
        if flag not in _GHC_FLAG_ALLOWED:
            raise UsageError(f"family {family_id}: ghc_flags entry not allowed: {flag!r}")
        if i + 1 >= len(flags):
            raise UsageError(f"family {family_id}: ghc_flags {flag!r} is missing its package name")
        name = flags[i + 1]
        if not _GHC_PKG_NAME_RE.fullmatch(name):
            raise UsageError(f"family {family_id}: ghc_flags bad package name: {name!r}")
        out += [flag, name]
        i += 2
    return out


def compile_argv(
    ghc: Path,
    family: dict,
    obj_dir: Path,
    exe: Path,
    bench: dict | None = None,
) -> list[str]:
    src_dir = TIER5_DIR / family["path"]
    argv = [
        str(ghc),
        "-O1",
        "-Wall",
        "-Werror",
        # Single documented demotion: the untouchable shared harness has
        # one grandfathered -Wunused-local-binds warning (dts, GHC-40910).
        # Tier-5 sources must still be warning-free (enforced by log scan).
        "-Wno-error=unused-local-binds",
        "-threaded",
        "-rtsopts",
        f"-i{TIER5_DIR}",
        f"-i{HARNESS_DIR}",
        f"-i{src_dir}",
        "--make",
        "-outputdir",
        str(obj_dir),
        str(src_dir / "Main.hs"),
        "-o",
        str(exe),
    ]
    if bench:
        # Insert before "--make": keeps "-outputdir <dir>" adjacent.
        argv[10:10] = check_ghc_flags(bench.get("ghc_flags"), str(family.get("id", "?")))
    return argv


def smoke_argv(exe: Path, bench: dict, variant: str, seed: int) -> list[str]:
    argv = [
        str(exe),
        "--smoke",
        "true",
        "--warmup",
        "0",
        "--iterations",
        "1",
        "--seed",
        str(seed),
    ]
    for key in sorted(bench.get("smoke_parameters", {})):
        argv += [f"--{key}", str(bench["smoke_parameters"][key])]
    if variant != "default":
        argv += ["--variant", variant]
    return argv


def validate_smoke_output(stdout: str) -> int:
    """Return the checksum; raise ValueError when the oracle is absent."""
    match = CHECKSUM_RE.search(stdout)
    if not match:
        raise ValueError("smoke stdout has no deterministic 'checksum N' line")
    return int(match.group(1))


def run_child(
    argv: list[str], timeout_s: int, cwd: Path | None = None
) -> tuple[int, str, str]:
    proc = subprocess.Popen(
        argv,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
        cwd=str(cwd) if cwd is not None else None,
    )
    try:
        stdout, stderr = proc.communicate(timeout=timeout_s)
        return proc.returncode, stdout, stderr
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass
        stdout, stderr = proc.communicate()
        raise TimeoutError(f"child timed out after {timeout_s}s: {argv[0]}")


def compile_family(ghc: Path, family: dict, bench: dict | None, out: Path, timeout_s: int) -> Path:
    fid = family["id"]
    obj_dir = out / "obj" / fid
    obj_dir.mkdir(parents=True, exist_ok=True)
    bin_dir = out / "bin"
    bin_dir.mkdir(parents=True, exist_ok=True)
    exe = bin_dir / fid
    argv = compile_argv(ghc, family, obj_dir, exe, bench)
    code, stdout, stderr = run_child(argv, timeout_s)
    log = stdout + stderr
    if code != 0:
        raise RuntimeError(f"compile {fid} failed (exit {code}):\n{log}")
    bad = [line for line in log.splitlines() if "warning:" in line and "tier5/" in line]
    if bad:
        raise RuntimeError(f"compile {fid} emitted tier5 warnings:\n" + "\n".join(bad))
    return exe


def smoke_family(exe: Path, bench: dict, variant: str, timeout_s: int) -> int:
    outs: list[str] = []
    for seed in (11, 11):
        code, stdout, stderr = run_child(smoke_argv(exe, bench, variant, seed), timeout_s)
        if code != 0:
            raise RuntimeError(f"smoke {exe.name}/{variant} seed {seed} exit {code}:\n{stderr}")
        outs.append(stdout)
    if outs[0] != outs[1]:
        raise RuntimeError(f"smoke {exe.name}/{variant} stdout not deterministic across runs")
    return validate_smoke_output(outs[0])


# Compiler flavors for ``jvm-unknown-java25-ghc`` (see INV-COMP-003).
#
# - ``installed-wrapper``: the Python install-tree driver
#   (``scripts/jvm_unknown_java25_ghc.py`` installed into
#   ``<prefix>/bin``). It forwards GHC flags (``-Wall``,
#   ``-Werror``, ``-threaded``, ``-rtsopts``, ``-package``) to the
#   pinned GHC frontend, which validates them loudly.
# - ``native-cli``: the self-contained Haskell driver
#   (``.build/native-cli/bin/jvm-unknown-java25-ghc``). It accepts
#   only its own small flag surface (``-O0/-O1/-O2``,
#   ``-optPARG``, ``-iDIR``, ``-o OUT``) and refuses GHC-only flags
#   with ``exit 2: unknown flag``.
# - ``unknown``: the ``--help`` probe failed or matched neither
#   shape. Callers keep the legacy ``installed-wrapper`` argv (the
#   mode was designed for it) so a genuine compile error still
#   surfaces verbatim instead of being silently reshaped.
JVM_FLAVOR_WRAPPER = "installed-wrapper"
JVM_FLAVOR_NATIVE_CLI = "native-cli"
JVM_FLAVOR_UNKNOWN = "unknown"

_JVM_FLAVOR_CACHE: dict[str, str] = {}

def jvm_compiler_flavor(jvm_ghc: Path, timeout_s: int = 30) -> str:
    """Classify a ``jvm-unknown-java25-ghc`` driver via ``--help``.

    The probe is read-only (no compilation) and cached per path.
    ``unknown`` covers missing/unusable drivers and unrecognized
    help text; it never invents a flavor. Genuine compile errors
    are untouched: flavor only selects which argv shape is built,
    never filters driver diagnostics.
    """
    key = str(jvm_ghc)
    cached = _JVM_FLAVOR_CACHE.get(key)
    if cached is not None:
        return cached
    flavor = JVM_FLAVOR_UNKNOWN
    try:
        code, stdout, stderr = run_child([key, "--help"], timeout_s)
        if code == 0:
            text = stdout + stderr
            is_wrapper = ("-fno-link" in text) or ("--timings" in text)
            is_native = ("-optPARG" in text) or ("[--daemon" in text)
            if is_native and not is_wrapper:
                flavor = JVM_FLAVOR_NATIVE_CLI
            elif is_wrapper and not is_native:
                flavor = JVM_FLAVOR_WRAPPER
    except (OSError, TimeoutError):
        flavor = JVM_FLAVOR_UNKNOWN
    _JVM_FLAVOR_CACHE[key] = flavor
    return flavor


def jvm_compile_argv(
    jvm_ghc: Path,
    family: dict,
    jar: Path,
    bench: dict | None = None,
    flavor: str = JVM_FLAVOR_WRAPPER,
) -> list[str]:
    """Argv compiling one Tier 5 family with ``jvm-unknown-java25-ghc``.

    The driver takes a single entry source (module ``Main``) and
    resolves sibling imports ``ghc --make``-style through ``-i``
    include paths, so every import directory of the canonical
    closure rides as a *joined* ``-i<dir>`` token (a lone ``-i``
    never consumes its neighbour, which would leak a directory
    into the driver's source positionals). ``--make``
    is deliberately absent: the driver owns make-closure semantics.

    ``installed-wrapper`` (default, legacy) keeps the full native
    baseline: ``-O1 -Wall -Werror`` plus the shared-harness
    ``-Wno-error=unused-local-binds`` demotion; ``-threaded`` and
    ``-rtsopts`` ride verbatim for the frontend (accepted, inert
    under ``-no-link``); per-family ``-package`` pairs ride through
    ``check_ghc_flags`` exactly like the native path.

    ``native-cli`` emits only flags that driver accepts (``-O1``,
    joined ``-i`` dirs, entry source, ``-o`` jar). GHC-only flags
    and per-family ``-package`` pairs are dropped because that
    driver has no such surface -- families needing them then fail
    with the backend's own genuine missing-module diagnostic,
    never with a reshaped usage error and never silently.
    """
    src_dir = TIER5_DIR / family["path"]
    if flavor == JVM_FLAVOR_NATIVE_CLI:
        return [
            str(jvm_ghc),
            "-O1",
            f"-i{TIER5_DIR}",
            f"-i{HARNESS_DIR}",
            f"-i{src_dir}",
            str(src_dir / "Main.hs"),
            "-o",
            str(jar),
        ]
    argv = [
        str(jvm_ghc),
        "-O1",
        "-Wall",
        "-Werror",
        "-Wno-error=unused-local-binds",
        "-threaded",
        "-rtsopts",
        f"-i{TIER5_DIR}",
        f"-i{HARNESS_DIR}",
        f"-i{src_dir}",
        str(src_dir / "Main.hs"),
        "-o",
        str(jar),
    ]
    if bench:
        # Insert package pairs before the entry source.
        argv[10:10] = check_ghc_flags(bench.get("ghc_flags"), str(family.get("id", "?")))
    return argv


def compile_family_jvm(
    jvm_ghc: Path,
    family: dict,
    bench: dict | None,
    out: Path,
    timeout_s: int,
    flavor: str = JVM_FLAVOR_WRAPPER,
) -> Path:
    """Compile one family with the JVM toolchain; fail closed with a reason."""
    fid = family["id"]
    work = out / "work-jvm" / fid
    work.mkdir(parents=True, exist_ok=True)
    bin_dir = out / "bin-jvm"
    bin_dir.mkdir(parents=True, exist_ok=True)
    jar = bin_dir / f"{fid}.jar"
    argv = jvm_compile_argv(jvm_ghc, family, jar, bench, flavor)
    code, stdout, stderr = run_child(argv, timeout_s, cwd=work)
    log = stdout + stderr
    if code != 0:
        lowered = log.lower()
        if (
            "could not find module" in lowered
            or "unknown package" in lowered
            or "unknown module" in lowered
            or "not in boot" in lowered
            or "hidden package" in lowered
        ):
            raise RuntimeError(f"JVM-BACKEND-PACKAGE-GAP {fid}:\n{log}")
        raise RuntimeError(f"jvm compile {fid} failed (exit {code}):\n{log}")
    return jar


def smoke_compare(
    native_exe: Path,
    jar: Path,
    java: str,
    bench: dict,
    variant: str,
    seeds: list[int],
    timeout_s: int,
) -> tuple[int, int]:
    """Run native and JVM builds across seeds; require byte-identical stdout.

    Returns ``(native_checksum, jvm_checksum)`` (equal by construction).
    Raises ``RuntimeError``/``ValueError`` on any exit-code, checksum, or
    cross-toolchain mismatch -- never a silent pass.
    """
    fid = native_exe.name
    native_outs: dict[int, str] = {}
    for seed in seeds:
        code, stdout, stderr = run_child(smoke_argv(native_exe, bench, variant, seed), timeout_s)
        if code != 0:
            raise RuntimeError(f"smoke {fid}/{variant} native seed {seed} exit {code}:\n{stderr}")
        native_outs[seed] = stdout
    # Native determinism on the first seed (mirrors --mode oracle-smoke).
    code, redo, stderr = run_child(
        smoke_argv(native_exe, bench, variant, seeds[0]), timeout_s
    )
    if code != 0:
        raise RuntimeError(f"smoke {fid}/{variant} native rerun exit {code}:\n{stderr}")
    if redo != native_outs[seeds[0]]:
        raise RuntimeError(f"smoke {fid}/{variant} native stdout not deterministic across runs")
    jvm_outs: dict[int, str] = {}
    for seed in seeds:
        code, stdout, stderr = run_child(
            [java, "-jar", str(jar), *smoke_argv(native_exe, bench, variant, seed)[1:]],
            timeout_s,
        )
        if code != 0:
            raise RuntimeError(f"smoke {fid}/{variant} jvm seed {seed} exit {code}:\n{stderr}")
        jvm_outs[seed] = stdout
    for seed in seeds:
        if jvm_outs[seed] != native_outs[seed]:
            raise RuntimeError(
                f"smoke {fid}/{variant} seed {seed}: JVM stdout differs from native "
                f"(native {len(native_outs[seed])} bytes, jvm {len(jvm_outs[seed])} bytes)"
            )
    native_sum = validate_smoke_output(native_outs[seeds[0]])
    jvm_sum = validate_smoke_output(jvm_outs[seeds[0]])
    if native_sum != jvm_sum:
        raise RuntimeError(
            f"smoke {fid}/{variant}: checksum mismatch native={native_sum} jvm={jvm_sum}"
        )
    return native_sum, jvm_sum


def resolve_out(raw: str) -> Path:
    out = Path(raw).resolve()
    try:
        out.relative_to(ROOT)
        raise UsageError(f"--out must be outside the repository root ({ROOT}): {raw}")
    except ValueError:
        pass
    out.mkdir(parents=True, exist_ok=True)
    return out


def cmd_measure(args: argparse.Namespace) -> int:
    history = load_perf_history(Path(args.perf_history))
    snapshot_id, violations = check_measure_gate(history)
    if violations:
        print(str(GateRefused(snapshot_id, violations)), file=sys.stderr)
        return 2
    print(f"tier5 measurement gate ADMITTED on snapshot '{snapshot_id}': all cells < 2.0x.")
    print("NOTE: measurement campaign wiring is future work; this mode only enforces the gate.")
    return 0


def cmd_list(args: argparse.Namespace) -> int:
    manifest = load_tier5_manifest()
    only = sorted(set(args.family or []) | set(args.families or [])) or None
    fams = select_families(manifest, args.layer, only, args.include_blocked)
    for family, bench in fams:
        fid = family["id"]
        if bench is None:
            print(f"FAMILY {fid} layer={family.get('layer')} path={family.get('path')} status=blocked-pending-pin-approval")
        else:
            variants = bench.get("variants", ["default"]) or ["default"]
            print(f"FAMILY {fid} layer={family.get('layer')} path={family.get('path')} variants={','.join(variants)}")
    print(f"tier5 families: {len(fams)} record(s)")
    return 0


def cmd_validate_manifest(args: argparse.Namespace) -> int:
    _ = args
    manifest = load_tier5_manifest()
    errors = validate_tier5_manifest(manifest)
    if errors:
        for err in errors:
            print(f"manifest INVALID: {err}", file=sys.stderr)
        print(f"tier5 manifest INVALID: {len(errors)} problem(s)", file=sys.stderr)
        return 1
    print(f"tier5 manifest OK: {len(manifest.get('families', []))} families validated")
    return 0


def cmd_oracle_smoke(args: argparse.Namespace) -> int:
    ghc = Path(args.ghc)
    if not ghc.is_file():
        raise UsageError(f"--ghc not found: {ghc}")
    out = resolve_out(args.out)
    manifest = load_tier5_manifest()
    only = sorted(set(args.family or []) | set(args.families or [])) or None
    fams = select_families(manifest, args.layer, only, args.include_blocked)
    results: list[dict] = []
    failed = 0
    for family, bench in fams:
        fid = family["id"]
        if bench is None:
            print(f"SKIP {fid} skipped-pending-pin-approval")
            results.append({"id": fid, "status": "skipped-pending-pin-approval"})
            continue
        variants = bench.get("variants", ["default"]) or ["default"]
        if args.variants:
            wanted = [v for v in variants if v in args.variants]
            if not wanted:
                print(f"SKIP {fid} no matching --variants")
                results.append({"id": fid, "status": "skipped-no-matching-variant"})
                continue
            variants = wanted
        try:
            exe = compile_family(ghc, family, bench, out, args.timeout)
        except (RuntimeError, TimeoutError) as exc:
            print(f"FAIL {fid} compile: {exc}", file=sys.stderr)
            results.append({"id": fid, "status": "compile-failed"})
            failed += 1
            continue
        for variant in variants:
            try:
                checksum = smoke_family(exe, bench, variant, args.timeout)
            except (RuntimeError, TimeoutError, ValueError) as exc:
                print(f"FAIL {fid}/{variant}: {exc}", file=sys.stderr)
                results.append({"id": fid, "variant": variant, "status": "smoke-failed"})
                failed += 1
                continue
            print(f"PASS {fid}/{variant} (oracle-smoke, checksum {checksum})")
            results.append({"id": fid, "variant": variant, "status": "pass", "checksum": checksum})
    with open(out / "tier5-smoke-results.json", "w", encoding="utf-8") as fh:
        json.dump({"mode": "oracle-smoke", "results": results}, fh, indent=2, sort_keys=True)
        fh.write("\n")
    if failed:
        print(f"tier5 oracle-smoke: {failed} failure(s)", file=sys.stderr)
        return 1
    print(f"tier5 oracle-smoke: all {len(results)} record(s) ok (zero timing claims recorded)")
    return 0


def parse_seeds(raw: str | None) -> list[int]:
    if raw is None:
        return [11, 23]
    try:
        seeds = [int(tok) for tok in raw.split(",") if tok.strip() != ""]
    except ValueError:
        raise UsageError(f"--seeds must be a comma-separated integer list (got {raw!r})")
    if not seeds or any(s < 0 for s in seeds):
        raise UsageError(f"--seeds must be a non-empty list of non-negative ints (got {raw!r})")
    return seeds


def resolve_jvm_ghc(raw: str | None) -> Path:
    if not raw:
        raise UsageError("--jvm-ghc is required for --mode smoke")
    import shutil as _shutil

    found = _shutil.which(raw) if "/" not in raw else raw
    path = Path(found) if found else Path(raw)
    if not path.is_file() or not os.access(path, os.X_OK):
        raise UsageError(f"--jvm-ghc not executable: {raw}")
    return path


def resolve_java(raw: str) -> str:
    import shutil as _shutil

    found = _shutil.which(raw) if "/" not in raw else (raw if Path(raw).is_file() else None)
    if found is None:
        raise UsageError(f"--java not found: {raw}")
    return found


def cmd_smoke(args: argparse.Namespace) -> int:
    """Differential native-vs-JVM smoke parity (INV-TEST-004).

    Every selected runnable family is compiled from the SAME
    canonical ``.hs`` sources with the native oracle and with
    ``jvm-unknown-java25-ghc``, then both binaries run the
    smoke-scale workload across ``--seeds``. A record passes only
    on byte-identical stdout per seed plus matching ``checksum``
    lines; any mismatch, missing checksum, or non-zero exit fails
    closed. JVM builds that die on modules outside the JVM boot
    closure are recorded as ``blocked-jvm-package-gap`` with the
    driver diagnostic (never a pass, never silent). This mode
    records zero timing claims and never touches the ``< 2.0x``
    sequencing gate enforced by ``--mode measure``.
    """
    ghc = Path(args.ghc)
    if not ghc.is_file():
        raise UsageError(f"--ghc not found: {ghc}")
    jvm_ghc = resolve_jvm_ghc(args.jvm_ghc)
    flavor = jvm_compiler_flavor(jvm_ghc, args.timeout)
    java = resolve_java(args.java)
    seeds = parse_seeds(args.seeds)
    out = resolve_out(args.out)
    manifest = load_tier5_manifest()
    only = sorted(set(args.family or []) | set(args.families or [])) or None
    fams = select_families(manifest, args.layer, only, args.include_blocked)
    results: list[dict] = []
    failed = 0
    for family, bench in fams:
        fid = family["id"]
        if bench is None:
            print(f"SKIP {fid} skipped-pending-pin-approval")
            results.append({"id": fid, "status": "skipped-pending-pin-approval"})
            continue
        variants = bench.get("variants", ["default"]) or ["default"]
        if args.variants:
            wanted = [v for v in variants if v in args.variants]
            if not wanted:
                print(f"SKIP {fid} no matching --variants")
                results.append({"id": fid, "status": "skipped-no-matching-variant"})
                continue
            variants = wanted
        try:
            exe = compile_family(ghc, family, bench, out, args.timeout)
        except (RuntimeError, TimeoutError) as exc:
            print(f"FAIL {fid} native compile: {exc}", file=sys.stderr)
            results.append({"id": fid, "status": "native-compile-failed"})
            failed += 1
            continue
        try:
            jar = compile_family_jvm(jvm_ghc, family, bench, out, args.timeout, flavor)
        except (RuntimeError, TimeoutError) as exc:
            text = str(exc)
            status = (
                "blocked-jvm-package-gap"
                if text.startswith("JVM-BACKEND-PACKAGE-GAP")
                else "jvm-compile-failed"
            )
            print(f"FAIL {fid} {status}: {exc}", file=sys.stderr)
            results.append({"id": fid, "status": status})
            failed += 1
            continue
        for variant in variants:
            try:
                native_sum, jvm_sum = smoke_compare(
                    exe, jar, java, bench, variant, seeds, args.timeout
                )
            except (RuntimeError, TimeoutError, ValueError) as exc:
                print(f"FAIL {fid}/{variant}: {exc}", file=sys.stderr)
                results.append({"id": fid, "variant": variant, "status": "smoke-mismatch"})
                failed += 1
                continue
            print(f"PASS {fid}/{variant} (differential-smoke, checksum {native_sum})")
            results.append(
                {
                    "id": fid,
                    "variant": variant,
                    "status": "pass",
                    "native_checksum": native_sum,
                    "jvm_checksum": jvm_sum,
                    "seeds": seeds,
                }
            )
    with open(out / "tier5-differential-smoke-results.json", "w", encoding="utf-8") as fh:
        json.dump({"mode": "smoke", "results": results}, fh, indent=2, sort_keys=True)
        fh.write("\n")
    if failed:
        print(f"tier5 differential-smoke: {failed} failure(s)", file=sys.stderr)
        return 1
    print(f"tier5 differential-smoke: all {len(results)} record(s) ok (zero timing claims recorded)")
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog=TOOL, description="Tier 5 suite runner: <2.0x gate, manifest validation, listing, oracle smoke, and differential smoke.")
    parser.add_argument("--mode", choices=["measure", "oracle-smoke", "smoke", "list", "validate-manifest"], required=True)
    parser.add_argument("--out", default=None, help="External scratch directory (required for oracle-smoke/smoke; must be outside the repo).")
    parser.add_argument("--ghc", default=str(DEFAULT_GHC))
    parser.add_argument("--jvm-ghc", default=None, help="jvm-unknown-java25-ghc binary (required for --mode smoke).")
    parser.add_argument("--java", default="java", help="java launcher for --mode smoke jars (default: java on PATH).")
    parser.add_argument("--seeds", default="11,23", help="Comma-separated smoke seeds for --mode smoke (default: 11,23).")
    parser.add_argument("--perf-history", default=str(DEFAULT_PERF_HISTORY))
    parser.add_argument("--families", nargs="*", default=None, help="Subset of family ids to select (default: all).")
    parser.add_argument("--family", action="append", default=None, help="Select one family id (repeatable; merges with --families).")
    parser.add_argument("--layer", choices=["1", "2", "all"], default="all", help="Restrict selection to a layer (default: all).")
    parser.add_argument("--variants", nargs="*", default=None, help="Restrict multi-variant families to these variants.")
    parser.add_argument("--include-blocked", action="store_true", help="Include blocked families (reported as skipped-pending-pin-approval, never built).")
    parser.add_argument("--timeout", type=int, default=600)
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        if args.mode == "measure":
            return cmd_measure(args)
        if args.mode == "list":
            return cmd_list(args)
        if args.mode == "validate-manifest":
            return cmd_validate_manifest(args)
        if not args.out:
            raise UsageError(f"--out is required for --mode {args.mode}")
        if args.mode == "smoke":
            return cmd_smoke(args)
        return cmd_oracle_smoke(args)
    except UsageError as exc:
        print(f"{TOOL}: usage error: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
