#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""demo_bootlib_index: build + validate the demo boot-library snapshot.

The demo driver compiles the user's source fresh every run and links it
against a prebuilt, validated boot-library closure (``base`` ``IO`` /
``Prelude`` JSTG documents). This tool installs that closure as a
snapshot directory ``DIR`` holding ``DIR/docs/<basename>`` copies plus
``DIR/bootlib.index.json``, and re-verifies it on demand. A missing,
changed, unvalidated, or main-program document fails closed; the driver
then refuses instead of substituting any cached program artifact.

Every document in the closure must be a library document that the
existing JSTG validator (``python -m jstg2``) accepts. A sha256 match
alone is never validation: ``build`` runs the validator over each
installed copy's bytes and refuses on any validator failure.

Index file schema (schema 1). A JSON object with exactly these keys::

    {
      "schema": 1,
      "profile": {"ghc_version": "<pinned GHC version>",
                  "ghc_src": "<pinned GHC source path>",
                  "frontend": "<pinned frontend tool path>",
                  "frontend_sha256": "<hex sha256 of the tool file>",
                  "jstg_abi": "<pinned JSTG ABI>"},
      "docs": [{"path": "<doc path relative to the index parent>",
                "sha256": "<hex sha256 of the installed doc bytes>"},
               ...]
    }

``build`` copies every docs-list entry into ``DIR/docs/<basename>``,
runs ``python -m jstg2`` over every installed copy (working directory
``--jstg2-home`` when given, else the repository root), refuses any
doc whose JSTG declares module ``Main`` (inspected from the real
``module`` JSON field; a doc carrying the ``:Main.main`` root-main
entry binder is likewise a main-program document), refuses any doc
whose ``profile.jstg_abi`` or ``producer.ghc`` differs from the pinned
``--jstg-abi`` / ``--ghc-version``, and writes the index. Stored doc
paths are relative to the index file's parent directory, so an
installed tree validates after a plain copy to ``PREFIX``.

``validate`` re-verifies per-doc presence and sha256 (relative paths
resolved against the index parent), and requires ``schema == 1``, a
non-empty docs list, and all profile keys present. Exit 0 means valid,
1 means invalid; it never raises.

Usage:
  demo_bootlib_index.py build --docs-list LIST --snapshot-dir DIR \\
      --ghc-version V --ghc-src PATH --frontend PATH --jstg-abi ABI \\
      [--out INDEX] [--jstg2-home DIR]
  demo_bootlib_index.py validate --index INDEX
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
from pathlib import Path

SCHEMA = 1
PROFILE_KEYS = ("ghc_version", "ghc_src", "frontend", "frontend_sha256", "jstg_abi")

# This script lives at <repo>/scripts/demo_bootlib_index.py; the jstg2
# package lives at <repo>/jstg2 and runs as `python -m jstg2` from <repo>.
REPO_ROOT = Path(__file__).resolve().parent.parent


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _run_jstg_validator(doc: Path, jstg2_home: str | None) -> tuple[bool, str]:
    """Accept a doc only when `python -m jstg2 DOC` exits 0 on its bytes."""
    try:
        proc = subprocess.run(
            [sys.executable, "-m", "jstg2", str(doc)],
            cwd=jstg2_home or REPO_ROOT,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=300,
        )
    except (OSError, subprocess.SubprocessError) as exc:
        return False, f"validator did not run: {exc}"
    if proc.returncode != 0:
        report = proc.stdout.strip() or f"exit {proc.returncode}"
        return False, f"validator refused (rc={proc.returncode}): {report}"
    return True, ""


def _main_program_reason(doc: object) -> str | None:
    """Why a parsed JSTG document is a main-program document, else None.

    Inspects actual JSTG fields: the document ``module`` (``Main`` in a
    program unit is the program module, spec JSTG-V2 §2/V3.2) and the
    top-level binder identities (the ``:Main.main`` root-main entry GHC
    inserts into the main module).
    """
    if not isinstance(doc, dict):
        return None
    module = doc.get("module")
    if isinstance(module, dict) and module.get("name") == "Main":
        return 'module.name is "Main"'
    bindings = doc.get("bindings")
    if not isinstance(bindings, list):
        return None
    for item in bindings:
        if not isinstance(item, dict):
            continue
        if item.get("kind") == "string":
            binders = [item.get("binder")]
        else:
            binds = item.get("binds")
            if not isinstance(binds, list):
                continue
            binders = [b.get("binder") for b in binds if isinstance(b, dict)]
        for binder in binders:
            if not isinstance(binder, dict):
                continue
            ident = binder.get("id")
            if (
                isinstance(ident, dict)
                and ident.get("entity") == "binding"
                and ident.get("unit") == "main"
                and ident.get("module") == ":Main"
                and ident.get("name") == "main"
                and ident.get("ns") == "v"
                and "ord" not in ident
                and "parent" not in ident
            ):
                return "root-main binder :Main.main present"
    return None


def _refuse(message: str) -> int:
    print(f"demo_bootlib_index: {message}", file=sys.stderr)
    return 2


def build(args: argparse.Namespace) -> int:
    try:
        names = [
            line.strip()
            for line in Path(args.docs_list).read_text(encoding="utf-8").splitlines()
            if line.strip()
        ]
    except OSError as exc:
        return _refuse(f"docs list unreadable: {exc}")
    if not names:
        return _refuse("docs list is empty; refusing empty library")
    frontend = Path(args.frontend)
    if not frontend.is_file():
        return _refuse(f"frontend tool missing: {args.frontend}")
    try:
        frontend_sha = _sha256(frontend)
    except OSError as exc:
        return _refuse(f"frontend tool unreadable: {exc}")
    snapshot = Path(args.snapshot_dir)
    docs_dir = snapshot / "docs"
    try:
        docs_dir.mkdir(parents=True, exist_ok=True)
    except OSError as exc:
        return _refuse(f"cannot create {docs_dir}: {exc}")
    out = (
        Path(args.out)
        if getattr(args, "out", None)
        else (snapshot / "bootlib.index.json")
    )
    # Pass 1: install every doc.
    installed: list[tuple[str, Path]] = []
    copied: list[Path] = []
    for name in names:
        src = Path(name)
        if not src.is_file():
            return _refuse(f"doc missing: {name}")
        dest = docs_dir / src.name
        if dest.exists():
            if dest.resolve() == src.resolve():
                installed.append((name, dest))
                continue
            return _refuse(f"basename collision in {docs_dir}: {src.name}")
        try:
            shutil.copyfile(src, dest)
        except OSError as exc:
            return _refuse(f"cannot install {name}: {exc}")
        copied.append(dest)
        installed.append((name, dest))

    def fail(message: str) -> int:
        # A refused build leaves no index and no installed copies behind.
        for stale in copied:
            try:
                stale.unlink()
            except OSError:
                pass
        return _refuse(message)

    # Pass 2: validate every installed copy with the existing validator.
    failures: list[str] = []
    for name, dest in installed:
        ok, report = _run_jstg_validator(dest.resolve(), args.jstg2_home)
        if not ok:
            failures.append(f"{name}: {report}")
    if failures:
        for stale in copied:
            try:
                stale.unlink()
            except OSError:
                pass
        for failure in failures:
            print(f"demo_bootlib_index: {failure}", file=sys.stderr)
        return 2
    # Pass 3: refuse main-program documents and pin mismatches, record hashes.
    rows = []
    for name, dest in installed:
        try:
            parsed = json.loads(dest.read_bytes().decode("utf-8"))
        except (OSError, ValueError) as exc:
            return fail(f"{name}: doc unreadable after validation: {exc}")
        reason = _main_program_reason(parsed)
        if reason is not None:
            return fail(f"{name}: main-program document refused ({reason})")
        profile = parsed.get("profile") if isinstance(parsed, dict) else None
        abi = profile.get("jstg_abi") if isinstance(profile, dict) else None
        if abi != args.jstg_abi:
            return fail(
                f"{name}: profile.jstg_abi {abi!r} != pinned {args.jstg_abi!r}"
            )
        producer = parsed.get("producer") if isinstance(parsed, dict) else None
        ghc = producer.get("ghc") if isinstance(producer, dict) else None
        if ghc != args.ghc_version:
            return fail(f"{name}: producer.ghc {ghc!r} != pinned {args.ghc_version!r}")
        try:
            rel = os.path.relpath(dest.resolve(), out.resolve().parent)
        except (OSError, ValueError) as exc:
            return fail(f"{name}: cannot relativize against index: {exc}")
        rows.append({"path": rel, "sha256": _sha256(dest)})
    index = {
        "schema": SCHEMA,
        "profile": {
            "ghc_version": args.ghc_version,
            "ghc_src": args.ghc_src,
            "frontend": args.frontend,
            "frontend_sha256": frontend_sha,
            "jstg_abi": args.jstg_abi,
        },
        "docs": rows,
    }
    try:
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(
            json.dumps(index, indent=1, sort_keys=True) + "\n", encoding="utf-8"
        )
    except OSError as exc:
        return _refuse(f"cannot write {out}: {exc}")
    print(f"demo_bootlib_index: wrote {out} ({len(rows)} docs)")
    return 0


def _invalid(message: str) -> None:
    print(f"demo_bootlib_index: INVALID {message}", file=sys.stderr)


def validate(args: argparse.Namespace) -> int:
    try:
        return _validate(args)
    except Exception as exc:  # never a traceback: invalid, not a crash
        _invalid(f"{args.index}: {exc}")
        return 1


def _validate(args: argparse.Namespace) -> int:
    try:
        index = json.loads(Path(args.index).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        _invalid(f"index unreadable: {exc}")
        return 1
    if not isinstance(index, dict) or index.get("schema") != SCHEMA:
        _invalid(f"unknown schema (want {SCHEMA})")
        return 1
    profile = index.get("profile")
    if not isinstance(profile, dict) or any(
        k not in profile for k in PROFILE_KEYS
    ):
        _invalid("profile keys missing")
        return 1
    rows = index.get("docs")
    if not isinstance(rows, list) or not rows:
        _invalid("empty docs list")
        return 1
    base = Path(args.index).resolve().parent
    bad = 0
    for row in rows:
        if not isinstance(row, dict):
            _invalid("malformed doc row")
            bad += 1
            continue
        label = str(row.get("path", "?"))
        candidate = Path(label)
        path = candidate if candidate.is_absolute() else (base / candidate)
        if not path.is_file():
            _invalid(f"{label} missing")
            bad += 1
            continue
        try:
            digest = _sha256(path)
        except OSError:
            _invalid(f"{label} unreadable")
            bad += 1
            continue
        if digest != row.get("sha256"):
            _invalid(f"{label} hash mismatch")
            bad += 1
    if bad:
        _invalid(f"{bad} of {len(rows)} docs bad")
        return 1
    print(f"demo_bootlib_index: valid ({len(rows)} docs)")
    return 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="demo_bootlib_index")
    sub = parser.add_subparsers(dest="cmd", required=True)
    b = sub.add_parser("build")
    b.add_argument("--docs-list", required=True)
    b.add_argument("--snapshot-dir", required=True)
    b.add_argument("--ghc-version", required=True)
    b.add_argument("--ghc-src", required=True)
    b.add_argument("--frontend", required=True)
    b.add_argument("--jstg-abi", required=True)
    b.add_argument("--out", default=None)
    b.add_argument("--jstg2-home", default=None)
    v = sub.add_parser("validate")
    v.add_argument("--index", required=True)
    args = parser.parse_args(argv)
    return build(args) if args.cmd == "build" else validate(args)


if __name__ == "__main__":
    sys.exit(main())
