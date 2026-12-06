#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Apply conformance mutant patches in scratch exports and assert check-jvm RED.

Layout (mirrors ``scripts/rts_mutations``)::

    conformance/mutants/<feature>/<name>.patch
    conformance/mutants/<feature>/MIN   # optional integer; default 1 if any
                                        # patches exist or feature is selected

Each patch is applied to a scratch copy of ``jvm/`` under
``BUILD_ROOT/conformance-mutants/<feature>/<name>/``. Production sources are
never modified. Mutated jars are built into that scratch ``BUILD_ROOT``, then
``run_conformance.py --check-jvm --features <feature>`` runs.

A kill requires **both**:
  - ≥1 check-jvm **result row** on stdout matching
    ``<case> <level>: DIFFERENT (``
  - process exit status **1**

All-``same`` (exit 0), exit 0 with DIFFERENT, free-text DIFFERENT in
previews/stderr, empty filters that match nothing, and zero mutants without
``--allow-empty`` all **fail**. Patches may only touch
``jvm/(rts|compiler)/src/**``.
"""
from __future__ import annotations

import argparse
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MUTANTS_ROOT = ROOT / "conformance" / "mutants"

# Anchored check-jvm result rows on stdout only (CM-2).
_RESULT_ROW_RE = re.compile(
    r"^(\S+) (\S+): (same|DIFFERENT) \(", re.M
)
_PLUS_HEADER_RE = re.compile(r"^\+\+\+ b/(.+)$", re.M)
_ALLOW_PATH_RE = re.compile(r"^jvm/(rts|compiler)/src/")

# Note [B3 Python Tooling Perf]
# Single-pass O(N) mutant accounting: per-feature mutant counts are
# tallied in one scan and per-feature MIN files are read once per
# process (memoized), so ``--require-min`` validation no longer
# re-reads the same MIN file per mutant. Kill verdicts, log bytes,
# and exit codes are unchanged.
# See Note [B3 Python Tooling Perf].

# Per-feature MIN floor cache: MIN files are read once per process.
_MIN_CACHE: dict[str, int] = {}


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        if not p.is_absolute():
            p = ROOT / p
        return p.resolve()
    return (ROOT / ".build").resolve()


def discover_mutants(
    *, feature: str | None = None, only: str | None = None
) -> list[tuple[str, str, Path]]:
    """Return sorted (feature, name, patch_path) triples."""
    if not MUTANTS_ROOT.is_dir():
        return []
    out: list[tuple[str, str, Path]] = []
    for feat_dir in sorted(p for p in MUTANTS_ROOT.iterdir() if p.is_dir()):
        feat = feat_dir.name
        if feat.startswith(".") or feat == "__pycache__":
            continue
        if feature is not None and feat != feature:
            continue
        for patch in sorted(feat_dir.glob("*.patch")):
            name = patch.stem
            if only is not None and name != only:
                continue
            out.append((feat, name, patch))
    return out


def feature_min(feature: str) -> int:
    """Per-feature minimum mutant count (CM-1). File MIN overrides default 1."""
    cached = _MIN_CACHE.get(feature)
    if cached is not None:
        return cached
    path = MUTANTS_ROOT / feature / "MIN"
    if path.is_file():
        text = path.read_text().strip().splitlines()[0].strip()
        value = int(text)
    else:
        value = 1
    _MIN_CACHE[feature] = value
    return value


def parse_result_rows(stdout: str) -> tuple[int, int]:
    """Return (same_count, different_count) from check-jvm stdout rows."""
    same = different = 0
    for m in _RESULT_ROW_RE.finditer(stdout or ""):
        if m.group(3) == "same":
            same += 1
        else:
            different += 1
    return same, different


def red_ok(stdout: str, stderr: str, returncode: int) -> bool:
    """True iff ≥1 DIFFERENT result row on stdout AND exit status 1 (CM-2)."""
    _ = stderr  # stderr must not contribute kill tokens
    if returncode != 1:
        return False
    _, different = parse_result_rows(stdout or "")
    return different >= 1


def red_status(stdout: str, stderr: str, returncode: int) -> str:
    """Classify outcome for logging: RED-ok / UNEXPECTED / ERROR."""
    same, different = parse_result_rows(stdout or "")
    if returncode not in (0, 1):
        return "ERROR"
    if "Traceback" in (stderr or "") and different == 0:
        return "ERROR"
    if different >= 1 and returncode == 0:
        return "ERROR"  # inconsistent: DIFFERENT implies check-jvm rc 1
    if red_ok(stdout, stderr, returncode):
        return "RED-ok"
    return "UNEXPECTED"


def patch_targets(patch_text: str) -> list[str]:
    return _PLUS_HEADER_RE.findall(patch_text)


def validate_patch(patch: Path) -> None:
    """Refuse empty patches and paths outside jvm/(rts|compiler)/src (CM-4)."""
    text = patch.read_text()
    if not text.strip():
        raise SystemExit(f"conformance-mutation {patch}: empty patch refused")
    targets = patch_targets(text)
    if not targets:
        raise SystemExit(
            f"conformance-mutation {patch}: no +++ b/ targets (empty/invalid)"
        )
    bad = [t for t in targets if not _ALLOW_PATH_RE.match(t)]
    if bad:
        raise SystemExit(
            f"conformance-mutation {patch}: path allowlist jvm/(rts|compiler)/src "
            f"refused: {bad}"
        )


def _copy_jvm(dst_jvm: Path) -> None:
    if dst_jvm.exists():
        shutil.rmtree(dst_jvm)
    shutil.copytree(ROOT / "jvm", dst_jvm)


def _apply_patch(export_root: Path, patch: Path) -> None:
    r = subprocess.run(
        ["patch", "-p1", "--forward", "--batch", "-i", str(patch)],
        cwd=export_root,
        capture_output=True,
        text=True,
    )
    if r.returncode != 0:
        sys.stderr.write(r.stdout + r.stderr)
        raise SystemExit(f"patch failed for {patch}")


def _build_mutated_jars(export_root: Path, mut_build: Path) -> None:
    """Compile rts+compiler jars from the scratch export into mut_build."""
    scripts_dir = str(ROOT / "scripts")
    if scripts_dir not in sys.path:
        sys.path.insert(0, scripts_dir)
    from jvm_module_build_fast import compile_module  # type: ignore

    prev = os.environ.get("BUILD_ROOT")
    os.environ["BUILD_ROOT"] = str(mut_build)
    try:
        mut_build.mkdir(parents=True, exist_ok=True)
        compile_module(
            name="rts",
            src=export_root / "jvm" / "rts" / "src",
            out_rel="jvm/rts",
            jar_name="ghc-jvm-rts.jar",
        )
        compile_module(
            name="compiler",
            src=export_root / "jvm" / "compiler" / "src",
            out_rel="jvm/compiler",
            classpath=[mut_build / "jvm" / "rts"],
            jar_name="ghc-jvm-compiler.jar",
        )
    finally:
        if prev is None:
            os.environ.pop("BUILD_ROOT", None)
        else:
            os.environ["BUILD_ROOT"] = prev


def _link_frontend(mut_build: Path, host_build: Path) -> None:
    """Reuse the host frontend binary; only jars are mutant-specific."""
    host_fe = host_build / "frontend"
    if not (host_fe / "bin" / "ghc-jvm-frontend").exists():
        raise SystemExit(
            f"conformance-mutation-check: missing frontend under {host_fe}; "
            "run make frontend"
        )
    dest = mut_build / "frontend"
    if dest.exists() or dest.is_symlink():
        if dest.is_symlink() or dest.is_file():
            dest.unlink()
        else:
            shutil.rmtree(dest)
    os.symlink(host_fe, dest)


def run_check_jvm(feature: str, mut_build: Path) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["BUILD_ROOT"] = str(mut_build)
    return subprocess.run(
        [
            sys.executable,
            str(ROOT / "scripts" / "run_conformance.py"),
            "--check-jvm",
            "--features",
            feature,
            "--no-adapters",
            "--jobs",
            "1",
        ],
        cwd=ROOT,
        capture_output=True,
        text=True,
        env=env,
    )


def run_one(
    feature: str,
    name: str,
    patch: Path,
    *,
    evidence: Path | None,
    host_build: Path,
    check_jvm_fn=None,
) -> None:
    validate_patch(patch)
    scratch = host_build / "conformance-mutants" / feature / name
    if scratch.exists():
        shutil.rmtree(scratch)
    scratch.mkdir(parents=True)
    export_root = scratch / "export"
    export_root.mkdir()
    mut_build = scratch / "build"
    try:
        _copy_jvm(export_root / "jvm")
        _apply_patch(export_root, patch)
        _build_mutated_jars(export_root, mut_build)
        _link_frontend(mut_build, host_build)
        runner = check_jvm_fn or run_check_jvm
        proc = runner(feature, mut_build)
        same, different = parse_result_rows(proc.stdout or "")
        status = red_status(proc.stdout or "", proc.stderr or "", proc.returncode)
        summary = (
            f"### conformance-mutation {feature}/{name} -> "
            f"rc={proc.returncode} same={same} DIFFERENT={different} {status}"
        )
        print(summary)
        log_body = (
            (proc.stdout or "")
            + (proc.stderr or "")
            + f"\n{summary}\nexit={proc.returncode}\n"
        )
        if evidence is not None:
            evidence.mkdir(parents=True, exist_ok=True)
            (evidence / f"{feature}__{name}.log").write_text(log_body)
            (evidence / f"{feature}__{name}.rc").write_text(
                str(proc.returncode) + "\n"
            )
        if status != "RED-ok":
            sys.stderr.write(log_body)
            raise SystemExit(
                f"conformance-mutation {feature}/{name}: need ≥1 DIFFERENT "
                f"result row and exit=1 (saw same={same} DIFFERENT={different} "
                f"exit={proc.returncode} status={status})"
            )
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--evidence", type=Path, help="directory for per-mutant logs")
    p.add_argument("--feature", help="only mutants under this feature")
    p.add_argument("--only", help="only this mutant name (stem)")
    p.add_argument(
        "--allow-empty",
        action="store_true",
        help="permit zero mutants (governor dry-run only; default FAIL)",
    )
    p.add_argument(
        "--require-min",
        type=int,
        default=None,
        help="override minimum mutant count (default: per-feature MIN or 1)",
    )
    p.add_argument(
        "--list",
        action="store_true",
        help="list discovered mutants and exit 0",
    )
    args = p.parse_args(argv)

    mutants = discover_mutants(feature=args.feature, only=args.only)
    if args.list:
        for feat, name, path in mutants:
            print(f"{feat}/{name}\t{path.relative_to(ROOT)}")
        print(f"conformance-mutation-check: listed {len(mutants)}")
        return 0

    # CM-1: typo / empty selection fails unless --allow-empty.
    if not mutants:
        if args.feature is not None or args.only is not None:
            raise SystemExit(
                f"conformance-mutation-check: no mutants matched "
                f"feature={args.feature!r} only={args.only!r} (typo or missing)"
            )
        if args.allow_empty:
            print(
                "conformance-mutation-check: 0 mutants (--allow-empty); OK"
            )
            return 0
        raise SystemExit(
            "conformance-mutation-check: 0 mutants under conformance/mutants/ "
            "(refuse vacuous pass; use --allow-empty only for governor dry-run)"
        )

    # CM-1: per-feature minimum.
    by_feat: dict[str, int] = {}
    for feat, _name, _path in mutants:
        by_feat[feat] = by_feat.get(feat, 0) + 1
    for feat, n in by_feat.items():
        need = args.require_min if args.require_min is not None else feature_min(feat)
        if n < need:
            raise SystemExit(
                f"conformance-mutation-check: feature {feat!r} has {n} mutants, "
                f"need ≥{need} (see conformance/mutants/{feat}/MIN)"
            )

    evidence = args.evidence
    if evidence is not None and not evidence.is_absolute():
        evidence = ROOT / evidence

    host = build_root()
    for feat, name, patch in mutants:
        run_one(feat, name, patch, evidence=evidence, host_build=host)
    print(f"conformance-mutation-check: {len(mutants)} mutants RED-ok")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
