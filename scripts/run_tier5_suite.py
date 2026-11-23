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
    out: list[tuple[dict, dict | None]] = []
    for family in manifest.get("families", []):
        fid = family.get("id", "")
        if only and fid not in only:
            continue
        out.append((family, family_bench(family)))
    if only:
        known = {f.get("id") for f in manifest.get("families", [])}
        for fid in only:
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
    if only:
        known = {f.get("id") for f in manifest.get("families", [])}
        for fid in only:
            if fid not in known:
                raise UsageError(f"unknown tier5 family: {fid}")
    out: list[tuple[dict, dict | None]] = []
    for family in manifest.get("families", []):
        fid = family.get("id", "")
        if only and fid not in only:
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
    allowed = {"-package", "-hidden-package", "-expose-package"}
    out: list[str] = []
    i = 0
    while i < len(flags):
        flag = flags[i]
        if flag not in allowed:
            raise UsageError(f"family {family_id}: ghc_flags entry not allowed: {flag!r}")
        if i + 1 >= len(flags):
            raise UsageError(f"family {family_id}: ghc_flags {flag!r} is missing its package name")
        name = flags[i + 1]
        if not re.fullmatch(r"[A-Za-z][A-Za-z0-9_-]*", name):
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


def run_child(argv: list[str], timeout_s: int) -> tuple[int, str, str]:
    proc = subprocess.Popen(
        argv,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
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


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog=TOOL, description="Tier 5 suite runner: <2.0x gate, manifest validation, listing, and oracle smoke.")
    parser.add_argument("--mode", choices=["measure", "oracle-smoke", "list", "validate-manifest"], required=True)
    parser.add_argument("--out", default=None, help="External scratch directory (required for oracle-smoke; must be outside the repo).")
    parser.add_argument("--ghc", default=str(DEFAULT_GHC))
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
            raise UsageError("--out is required for --mode oracle-smoke")
        return cmd_oracle_smoke(args)
    except UsageError as exc:
        print(f"{TOOL}: usage error: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
