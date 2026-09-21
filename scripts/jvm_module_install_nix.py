#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Install Nix-built JVM module outputs into BUILD_ROOT atomically (W0.3)."""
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


def atomic_replace_dir(content_src: Path, final: Path) -> None:
    """Replace ``final`` with a copy of ``content_src`` via same-FS rename.

    Staging uses ``mkdtemp`` under ``final.parent`` so concurrent installs do
    not share fixed ``*.building`` names (B3-6).
    """
    final.parent.mkdir(parents=True, exist_ok=True)
    staging = Path(tempfile.mkdtemp(prefix=f".{final.name}-stg-", dir=str(final.parent)))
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


def nix_build(attr: str, out_link: Path) -> Path:
    out_link.parent.mkdir(parents=True, exist_ok=True)
    if out_link.exists() or out_link.is_symlink():
        out_link.unlink()
    cmd = [
        "nix",
        "build",
        f".#{attr}",
        "--offline",
        "--max-jobs",
        "1",
        "-o",
        str(out_link),
    ]
    subprocess.run(cmd, cwd=str(ROOT), check=True)
    return out_link.resolve()


def install_module(attr: str, class_rel: str, jar_name: str) -> None:
    root = build_root()
    link = root / "nix-results" / attr
    store = nix_build(attr, link)
    classes = store / "classes"
    jar = store / "lib" / jar_name
    if not classes.is_dir() or not jar.is_file():
        raise SystemExit(f"unexpected nix output layout under {store}")
    atomic_replace_dir(classes, root / class_rel)
    jars_dir = root / "jvm"
    jars_dir.mkdir(parents=True, exist_ok=True)
    dest_jar = jars_dir / jar_name
    # B3R-6: unique staging name so concurrent make -j installs cannot tear
    # a shared ``*.jar.tmp``.
    fd, tmp_name = tempfile.mkstemp(
        prefix=f".{jar_name}-", suffix=".tmp", dir=str(jars_dir)
    )
    os.close(fd)
    tmp = Path(tmp_name)
    try:
        shutil.copy2(jar, tmp)
        os.replace(tmp, dest_jar)
    except Exception:
        tmp.unlink(missing_ok=True)
        raise
    print(f"{attr}: installed under {root}")


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("module", choices=("rts", "compiler", "rts-test", "compiler-test"))
    args = p.parse_args(argv)
    if args.module == "rts":
        install_module("ghc-jvm-rts", "jvm/rts", "ghc-jvm-rts.jar")
    elif args.module == "compiler":
        install_module("ghc-jvm-compiler", "jvm/compiler", "ghc-jvm-compiler.jar")
    elif args.module == "rts-test":
        install_module("ghc-jvm-rts-test", "jvm/rts-test", "ghc-jvm-rts-test.jar")
    else:
        install_module(
            "ghc-jvm-compiler-test", "jvm/compiler-test", "ghc-jvm-compiler-test.jar"
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
