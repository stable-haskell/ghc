#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Atomic per-module Java compile into BUILD_ROOT (W0.3).

Compiles a whole module into a staging directory beside the destination
(same filesystem), then renames into place. Scratch javac output uses the
process TMPDIR (never inside the tree under test). Never deletes a sibling
module root. Used by the *-fast Makefile targets; Nix derivations are the
gate path.
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def build_root() -> Path:
    """Absolute BUILD_ROOT (relative values resolve against the repo root)."""
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        if not p.is_absolute():
            p = ROOT / p
        return p.resolve()
    return (ROOT / ".build").resolve()


def java_home_bin(tool: str) -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / tool)
    return tool


def sorted_sources(src_root: Path) -> list[Path]:
    files = sorted(src_root.rglob("*.java"), key=lambda p: p.as_posix())
    if not files:
        raise SystemExit(f"no .java sources under {src_root}")
    return files


def atomic_replace_dir(content_src: Path, final: Path) -> None:
    """Replace ``final`` with a copy of ``content_src`` via same-FS rename.

    Staging uses ``mkdtemp`` under ``final.parent`` so concurrent installs do
    not share fixed ``*.building`` names (B3-6).
    """
    final.parent.mkdir(parents=True, exist_ok=True)
    staging = Path(tempfile.mkdtemp(prefix=f".{final.name}-stg-", dir=str(final.parent)))
    # mkdtemp created an empty dir; replace it with the copytree result.
    shutil.rmtree(staging)
    backup: Path | None = None
    try:
        shutil.copytree(content_src, staging)
        if final.exists():
            backup = Path(
                tempfile.mkdtemp(prefix=f".{final.name}-old-", dir=str(final.parent))
            )
            shutil.rmtree(backup)
            final.rename(backup)
        staging.rename(final)
        if backup is not None and backup.exists():
            shutil.rmtree(backup)
    except Exception:
        if staging.exists():
            shutil.rmtree(staging, ignore_errors=True)
        if backup is not None and backup.exists() and not final.exists():
            backup.rename(final)
        raise


def compile_module(
    *,
    name: str,
    src: Path,
    out_rel: str,
    classpath: list[Path] | None = None,
    jar_name: str | None = None,
) -> None:
    root = build_root()
    root.mkdir(parents=True, exist_ok=True)
    final = root / out_rel
    scratch = Path(tempfile.mkdtemp(prefix=f"ghc-jvm-{name}-build-"))
    try:
        classes = scratch / "classes"
        classes.mkdir()
        sources = sorted_sources(src)
        cmd = [
            java_home_bin("javac"),
            "--release",
            "25",
            "-Xlint:all",
            "-Werror",
            "-d",
            str(classes),
        ]
        if classpath:
            cmd.extend(["-cp", os.pathsep.join(str(p) for p in classpath)])
        cmd.extend(str(p) for p in sources)
        subprocess.run(cmd, check=True)
        if jar_name:
            jar_path = scratch / jar_name
            class_files = sorted(classes.rglob("*.class"), key=lambda p: p.as_posix())
            jar_cmd = [
                java_home_bin("jar"),
                "--create",
                "--no-manifest",
                "--date=2000-01-01T00:00:00Z",
                "--file",
                str(jar_path),
            ]
            rels = [c.relative_to(classes).as_posix() for c in class_files]
            subprocess.run(jar_cmd + rels, cwd=str(classes), check=True)
            jars_dir = root / "jvm"
            jars_dir.mkdir(parents=True, exist_ok=True)
            dest_jar = jars_dir / jar_name
            # B3R-6: unique staging name (same pattern as class-tree mkdtemp).
            fd, tmp_name = tempfile.mkstemp(
                prefix=f".{jar_name}-", suffix=".tmp", dir=str(jars_dir)
            )
            os.close(fd)
            tmp_jar = Path(tmp_name)
            try:
                shutil.copy2(jar_path, tmp_jar)
                os.replace(tmp_jar, dest_jar)
            except Exception:
                tmp_jar.unlink(missing_ok=True)
                raise
        atomic_replace_dir(classes, final)
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument(
        "module", choices=("rts", "compiler", "rts-test", "compiler-test")
    )
    args = p.parse_args(argv)
    if args.module == "rts":
        compile_module(
            name="rts",
            src=ROOT / "jvm" / "rts" / "src",
            out_rel="jvm/rts",
            jar_name="ghc-jvm-rts.jar",
        )
    elif args.module == "compiler":
        rts = build_root() / "jvm" / "rts"
        if not rts.is_dir():
            raise SystemExit("compiler-build-fast requires rts-build-fast first")
        compile_module(
            name="compiler",
            src=ROOT / "jvm" / "compiler" / "src",
            out_rel="jvm/compiler",
            classpath=[rts],
            jar_name="ghc-jvm-compiler.jar",
        )
    elif args.module == "rts-test":
        rts = build_root() / "jvm" / "rts"
        if not rts.is_dir():
            raise SystemExit("rts-test-build-fast requires rts-build-fast first")
        compile_module(
            name="rts-test",
            src=ROOT / "jvm" / "rts" / "test",
            out_rel="jvm/rts-test",
            classpath=[rts],
        )
    else:
        rts = build_root() / "jvm" / "rts"
        compiler = build_root() / "jvm" / "compiler"
        if not rts.is_dir() or not compiler.is_dir():
            raise SystemExit(
                "compiler-test-build-fast requires rts-build-fast and "
                "compiler-build-fast first"
            )
        compile_module(
            name="compiler-test",
            src=ROOT / "jvm" / "compiler" / "test",
            out_rel="jvm/compiler-test",
            classpath=[rts, compiler],
            jar_name="ghc-jvm-compiler-test.jar",
        )
    print(f"{args.module}-build-fast: ok under {build_root()}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
