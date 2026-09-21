#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Apply conformance mutant patches in scratch exports and assert check-jvm RED.

Layout (mirrors ``scripts/rts_mutations``)::

    conformance/mutants/<feature>/<name>.patch

Each patch is applied to a scratch copy of ``jvm/`` under
``BUILD_ROOT/conformance-mutants/<feature>/<name>/``. Production sources are
never modified. Mutated jars are built into that scratch ``BUILD_ROOT``, then
``run_conformance.py --check-jvm --features <feature>`` runs. A mutant that
leaves every case ``same`` **fails** this target; at least one ``DIFFERENT``
(or a non-zero check-jvm exit with a ``DIFFERENT`` line) is required. The
check-jvm process exit status is always recorded as ``exit=<rc>``.
"""
from __future__ import annotations

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MUTANTS_ROOT = ROOT / "conformance" / "mutants"

# Imported lazily so unit tests can stub without a JDK.
_DIFFERENT_RE = re.compile(r"\bDIFFERENT\b")
_SAME_RE = re.compile(r"\bsame\b")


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


def red_ok(stdout: str, stderr: str, returncode: int) -> bool:
    """True iff check-jvm output proves at least one case differed."""
    text = (stdout or "") + (stderr or "")
    if _DIFFERENT_RE.search(text):
        return True
    # Vacuous all-same (rc 0) must fail. REFUSED-only / empty also fail.
    _ = returncode  # recorded by caller; not sufficient alone
    return False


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
    # Local import: keeps module importable without javac for pure unit tests.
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
        out = (proc.stdout or "") + (proc.stderr or "")
        log_body = out + f"\nexit={proc.returncode}\n"
        if evidence is not None:
            evidence.mkdir(parents=True, exist_ok=True)
            (evidence / f"{feature}__{name}.log").write_text(log_body)
            (evidence / f"{feature}__{name}.rc").write_text(
                str(proc.returncode) + "\n"
            )
        ok = red_ok(proc.stdout or "", proc.stderr or "", proc.returncode)
        status = "RED-ok" if ok else "UNEXPECTED"
        print(
            f"### conformance-mutation {feature}/{name} -> "
            f"rc={proc.returncode} {status}"
        )
        if not ok:
            sys.stderr.write(log_body)
            same_n = len(_SAME_RE.findall(out))
            diff_n = len(_DIFFERENT_RE.findall(out))
            raise SystemExit(
                f"conformance-mutation {feature}/{name}: need ≥1 DIFFERENT "
                f"(saw same={same_n} DIFFERENT={diff_n}); exit={proc.returncode}"
            )
    finally:
        # Restore = discard scratch (production never patched).
        shutil.rmtree(scratch, ignore_errors=True)


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--evidence", type=Path, help="directory for per-mutant logs")
    p.add_argument("--feature", help="only mutants under this feature")
    p.add_argument("--only", help="only this mutant name (stem)")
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

    if not mutants:
        print("conformance-mutation-check: 0 mutants (no patches under conformance/mutants/)")
        return 0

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
