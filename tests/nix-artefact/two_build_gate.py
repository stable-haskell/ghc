#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0026: deterministic two-build gate for the ghc-internal artefact.

Builds nix/ghc-internal-artefact.nix twice from the same pinned inputs
(flake.lock ghc-src rev x current platform) with ``nix build --offline``
and requires byte-identical outputs. The second build passes ``--rebuild``
so Nix itself re-executes the builder; the script additionally compares
NAR hashes (``nix hash path``) and an independent recursive tree hash.

Every nix invocation runs argv-style under ``timeout``. Offline only:
``--offline`` is unconditional and the only flake inputs read are the
locked nixpkgs tree and the ghc-src rev.

Usage:
    python3 tests/nix-artefact/two_build_gate.py [--root DIR] [--evidence PATH]
    python3 tests/nix-artefact/two_build_gate.py --self-test   # prove the gate has teeth

Gate receipts (build out-links) live under BUILD_ROOT, never inside
tests/: $BUILD_ROOT/nix-artefact-gate/ when BUILD_ROOT (or --build-root)
is set, else a directory under the OS temp dir. tests/ stays read-only.

Exit 0: outputs identical (or self-test red correctly detected).
Exit 1: mismatch / blind comparator. Exit 2: infrastructure failure.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import resource
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REV_RE = re.compile(r"[0-9a-f]{40}\Z")
# NX-5 core builds all of ghc-internal (~5 min on aarch64-darwin); the
# pre-X0 shell needed seconds. Per-build timeout for `nix build`.
DEFAULT_TIMEOUT = 1200

DERIVATION = "nix/ghc-internal-artefact.nix"

GATE_SUBDIR = "nix-artefact-gate"


def resolve_build_dir(root: Path, cli_arg: str | None) -> Path:
    """NX-3: gate receipts go under BUILD_ROOT, never inside tests/.

    Precedence: --build-root flag, $BUILD_ROOT env, else the OS temp dir.
    A dedicated GATE_SUBDIR keeps receipts from colliding with siblings.
    Refuses any directory inside root/tests/ (fail-closed).
    """
    raw = cli_arg or os.environ.get("BUILD_ROOT")
    base = Path(raw).expanduser() if raw else Path(tempfile.gettempdir())
    build_dir = (base / GATE_SUBDIR).resolve()
    tests_dir = (root / "tests").resolve()
    if build_dir == tests_dir or tests_dir in build_dir.parents:
        raise RuntimeError(
            f"refusing BUILD_ROOT inside tests/: {build_dir} (root={root})"
        )
    build_dir.mkdir(parents=True, exist_ok=True)
    return build_dir


def build_expr(root: Path, rev: str) -> str:
    # Absolute root path on purpose: this worktree is not a flake output
    # yet (governor wires one at integration), so the derivation file is
    # read from the checkout while nixpkgs + rev come from the lock.
    # The oracle binding replicates flake.nix (Goal 0022 / ADR 0010):
    # builtins.storePath of the manifest's nix_output_path.
    nix_file = (root / DERIVATION).as_posix()
    manifest = (root / "artifacts" / "native-ghc" / "manifest.json").as_posix()
    return (
        "let f = builtins.getFlake (toString " + nix_lit(root.as_posix()) + "); "
        "pkgs = import f.inputs.nixpkgs { system = builtins.currentSystem; }; "
        "in pkgs.callPackage " + nix_lit(nix_file)
        + " { ghcPin = " + nix_lit(rev)
        + "; ghcSrc = f.inputs.\"ghc-src\""
        + "; frontend = f.packages.${builtins.currentSystem}.ghc-jvm-frontend"
        + "; oracle = builtins.storePath (builtins.fromJSON (builtins.readFile "
        + nix_lit(manifest) + ")).nix_output_path; }"
    )


def selftest_expr(root: Path) -> str:
    return (
        "let f = builtins.getFlake (toString " + nix_lit(root.as_posix()) + "); "
        "pkgs = import f.inputs.nixpkgs { system = builtins.currentSystem; }; "
        "in pkgs.stdenvNoCC.mkDerivation { name = \"nondeterminism-probe\"; "
        "dontUnpack = true; dontConfigure = true; dontInstall = true; "
        "buildPhase = ''mkdir -p \"$out\"; date +%s%N > \"$out/probe\"; "
        "echo $RANDOM >> \"$out/probe\"''; }"
    )


def nix_lit(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def run_nix(args: list[str], timeout_s: int) -> subprocess.CompletedProcess[str]:
    argv = ["timeout", str(timeout_s), "nix"] + args
    return subprocess.run(argv, capture_output=True, text=True, timeout=timeout_s + 30)


def tree_hash(path: Path) -> tuple[str, int, int]:
    """Independent recursive hash: sorted relpaths + sizes + file bytes."""
    h = hashlib.sha256()
    nfiles = 0
    nbytes = 0
    entries: list[tuple[str, Path]] = []
    for dirpath, dirnames, filenames in os.walk(path):
        dirnames.sort()
        for name in sorted(filenames):
            full = Path(dirpath) / name
            entries.append((full.relative_to(path).as_posix(), full))
    for rel, full in sorted(entries):
        if full.is_symlink():
            h.update(b"L\0" + rel.encode() + b"\0" + os.readlink(full).encode() + b"\0")
            nfiles += 1
        elif full.is_file():
            data = full.read_bytes()
            h.update(b"F\0" + rel.encode() + b"\0" + str(len(data)).encode() + b"\0" + data)
            nfiles += 1
            nbytes += len(data)
        # Skip anything else (sockets/fifos must not appear in $out).
    # Record directory set too, so empty jstg//classes/ shapes are compared.
    for dirpath, dirnames, _ in os.walk(path):
        for name in sorted(dirnames):
            rel = (Path(dirpath) / name).relative_to(path).as_posix()
            h.update(b"D\0" + rel.encode() + b"\0")
    return (h.hexdigest(), nfiles, nbytes)


def maxrss_bytes() -> int:
    ru = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
    if sys.platform == "darwin":
        return int(ru)  # macOS reports bytes
    return int(ru) * 1024  # Linux reports KiB


def nar_hash(path: str, timeout_s: int) -> str:
    proc = run_nix(["hash", "path", path], timeout_s)
    if proc.returncode != 0:
        raise RuntimeError(f"nix hash path failed: {proc.stderr.strip()}")
    return proc.stdout.strip()


def build_once(expr: str, out_link: Path, timeout_s: int, rebuild: bool) -> str:
    args = ["build", "--offline", "--impure", "--max-jobs", "1", "--expr", expr]
    if rebuild:
        args.append("--rebuild")
    args += ["--no-link", "--print-out-paths"]
    proc = run_nix(args, timeout_s)
    if proc.returncode != 0:
        raise RuntimeError(
            f"nix build{' --rebuild' if rebuild else ''} failed "
            f"(exit {proc.returncode}):\n{proc.stderr.strip()[-3000:]}"
        )
    lines = [line for line in proc.stdout.splitlines() if line.startswith("/nix/store/")]
    if not lines:
        raise RuntimeError(f"nix build printed no store path: {proc.stdout!r}")
    out_link.write_text(lines[0] + "\n")
    return lines[0]


def read_pinned_rev(root: Path) -> str:
    lock = json.loads((root / "flake.lock").read_text())
    rev = lock["nodes"]["ghc-src"]["locked"]["rev"]
    if not REV_RE.match(rev):
        raise RuntimeError(f"flake.lock ghc-src rev is not 40-hex: {rev!r}")
    return rev


def main() -> int:
    ap = argparse.ArgumentParser(description="Goal 0026 two-build determinism gate.")
    ap.add_argument("--root", default=None, help="repo root (default: inferred)")
    ap.add_argument("--evidence", default=None, help="write JSON evidence to PATH")
    ap.add_argument("--build-root", default=None,
                    help="receipt dir parent (default: $BUILD_ROOT or OS temp dir)")
    ap.add_argument("--timeout", type=int, default=DEFAULT_TIMEOUT)
    ap.add_argument("--self-test", action="store_true",
                    help="build a deliberately nondeterministic probe twice and "
                    "require the comparator to report a mismatch")
    args = ap.parse_args()

    root = Path(args.root).resolve() if args.root else Path(__file__).resolve().parents[2]
    try:
        build_dir = resolve_build_dir(root, args.build_root)
    except (OSError, RuntimeError) as exc:
        print(f"INFRA-FAIL: cannot resolve gate receipt dir: {exc}")
        return 2
    evidence: dict[str, object] = {"self_test": args.self_test,
                                   "build_dir": str(build_dir)}

    try:
        rev = read_pinned_rev(root)
    except (OSError, KeyError, json.JSONDecodeError) as exc:
        print(f"INFRA-FAIL: cannot read pinned ghc-src rev from flake.lock: {exc}")
        return 2
    evidence["ghc_pin"] = rev

    if args.self_test:
        return self_test(root, args.timeout, build_dir)

    expr = build_expr(root, rev)
    rss_before = maxrss_bytes()
    t0 = time.monotonic()
    try:
        out1 = build_once(expr, build_dir / "build1.out-link", args.timeout, rebuild=False)
        t1 = time.monotonic()
        out2 = build_once(expr, build_dir / "build2.out-link", args.timeout, rebuild=True)
        t2 = time.monotonic()
    except RuntimeError as exc:
        print(f"GATE-FAIL: {exc}")
        return 1
    wall_total = t2 - t0
    peak_rss = maxrss_bytes() - rss_before

    try:
        nar1 = nar_hash(out1, args.timeout)
        nar2 = nar_hash(out2, args.timeout)
    except RuntimeError as exc:
        print(f"GATE-FAIL: {exc}")
        return 1
    tree1, nfiles1, nbytes1 = tree_hash(Path(out1))
    tree2, nfiles2, nbytes2 = tree_hash(Path(out2))

    evidence.update({
        "build1_out": out1, "build2_out": out2,
        "nar1": nar1, "nar2": nar2,
        "tree_sha256_1": tree1, "tree_sha256_2": tree2,
        "files": nfiles1, "output_bytes": nbytes1,
        "wall_s": round(wall_total, 1),
        "wall_build1_s": round(t1 - t0, 1), "wall_build2_rebuild_s": round(t2 - t1, 1),
        "peak_rss_child_bytes": peak_rss,
    })

    # Positive content checks on the artefact manifest.
    try:
        manifest = json.loads((Path(out1) / "manifests" / "artefact.json").read_text())
    except OSError as exc:
        print(f"GATE-FAIL: artefact.json unreadable: {exc}")
        return 1
    jstg_docs = sorted((Path(out1) / "jstg").glob("*.jstg.json")) if (Path(out1) / "jstg").is_dir() else []
    checks = [
        ("shell marker off", manifest.get("shell") is False),
        ("ghc_pin matches lock", manifest.get("ghc_pin") == rev),
        ("jstg/ holds the module set",
         len(jstg_docs) == manifest.get("jstg_modules") and len(jstg_docs) >= 200),
        ("Base doc present", (Path(out1) / "jstg" / "GHC.Internal.Base.jstg.json").is_file()),
        ("classes/ present", (Path(out1) / "classes").is_dir()),
        ("modules.txt matches docs",
         (Path(out1) / "manifests" / "modules.txt").is_file()
         and len((Path(out1) / "manifests" / "modules.txt").read_text().split()) == len(jstg_docs)),
    ]
    evidence["manifest"] = manifest

    identical = (
        out1 == out2 and nar1 == nar2 and tree1 == tree2
        and nfiles1 == nfiles2 and nbytes1 == nbytes2
    )
    failed_checks = [name for name, ok in checks if not ok]

    print(f"build_dir={build_dir}")
    print(f"build1_out={out1}")
    print(f"build2_out={out2}")
    print(f"nar1={nar1}")
    print(f"nar2={nar2}")
    print(f"tree_sha256_1={tree1}")
    print(f"tree_sha256_2={tree2}")
    print(f"files={nfiles1} output_bytes={nbytes1}")
    print(f"wall_s={wall_total:.1f} peak_rss_child_bytes={peak_rss}")
    for name, ok in checks:
        print(f"check[{name}]={'ok' if ok else 'FAIL'}")
    if args.evidence:
        Path(args.evidence).write_text(json.dumps(evidence, indent=2, sort_keys=True) + "\n")
        print(f"evidence={args.evidence}")

    if not identical:
        print("RESULT: MISMATCH")
        return 1
    if failed_checks:
        print(f"RESULT: CHECKS-FAILED {failed_checks}")
        return 1
    print("RESULT: IDENTICAL")
    return 0


def self_test(root: Path, timeout_s: int, build_dir: Path) -> int:
    """Red-team the comparator: a nondeterministic probe MUST mismatch.

    NX-3: probe receipts live in a unique tempfile dir under the gate
    build dir (no fixed /tmp paths, never inside tests/).
    """
    expr = selftest_expr(root)
    with tempfile.TemporaryDirectory(prefix="selftest-", dir=str(build_dir)) as tmp:
        link1 = Path(tmp) / "probe1.out-link"
        link2 = Path(tmp) / "probe2.out-link"
        try:
            out1 = build_once(expr, link1, timeout_s, rebuild=False)
        except RuntimeError as exc:
            print(f"SELF-TEST INFRA-FAIL on first probe build: {exc}")
            return 2
        try:
            out2 = build_once(expr, link2, timeout_s, rebuild=True)
        except RuntimeError as exc:
            # Expected shape: Nix --rebuild refuses to overwrite the
            # input-addressed path with differing bytes.
            if "differ" in str(exc):
                print("SELF-TEST: RED-DETECTED (nix --rebuild reported differing output)")
                print(f"probe_out={out1}")
                return 0
            print(f"SELF-TEST AMBIGUOUS (rebuild failed without a differ signal): {exc}")
            return 2
        tree1, _, _ = tree_hash(Path(out1))
        tree2, _, _ = tree_hash(Path(out2))
        if out1 == out2 and tree1 == tree2:
            print("SELF-TEST FAILED: comparator blind, probe builds compared identical")
            return 1
        print("SELF-TEST: RED-DETECTED (probe hashes differ as required)")
        print(f"probe_tree_1={tree1}")
        print(f"probe_tree_2={tree2}")
        return 0


if __name__ == "__main__":
    sys.exit(main())
