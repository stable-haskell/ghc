#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Install Nix-built JVM module outputs into BUILD_ROOT atomically (W0.3).

Gate path is ``nix build --offline``. When the module derivation's closure is
not realised on the host (Darwin stdenv bootstrap / temurin pinned to an
unrealised nixpkgs slice), fall back LOUDLY to the pinned-dev-shell javac
path (``jvm_module_build_fast``) and write a marker under BUILD_ROOT so the
gate log cannot hide the stopgap. Follow-up: pin nixpkgs or share the
dev-shell JDK so the Nix path realises offline (GATE-NOTE attempt 3).
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# Imported lazily in fallback to keep this script's cold path light.
FAST = ROOT / "scripts" / "jvm_module_build_fast.py"

BANNER = """
************************************************************************
*** W0.3 STOPGAP: nix build --offline of {attr} FAILED
*** Falling back to scripts/jvm_module_build_fast.py ({module})
*** using JAVA_HOME={java_home}
*** Marker: {marker}
*** This is NOT the wave-plan gate path. Name the follow-up to pin
*** nixpkgs / share the dev-shell JDK so offline realisation succeeds.
************************************************************************
"""


def build_root() -> Path:
    """Absolute BUILD_ROOT (relative values resolve against the repo root)."""
    # Note [B3 scripts path guard]: the scripts-dir entry is inserted
    # once (mirroring ``jvm_module_build_fast``). The old unconditional
    # ``insert(0, ...)`` prepended a duplicate on every call, growing
    # ``sys.path`` without bound across repeated installs in one
    # process and slowing every subsequent import scan; the resolved
    # root is unchanged.
    scripts_dir = str(ROOT / "scripts")
    if scripts_dir not in set(sys.path):
        sys.path.insert(0, scripts_dir)
    import build_root_guard

    return build_root_guard.resolve_build_root(ROOT)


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
        # Never attempt source builds: if the out path is not already in the
        # store, fail immediately and take the LOUD *-fast stopgap. With
        # --max-jobs 1, Darwin hosts without the temurin/stdenv closure spent
        # tens of minutes bootstrapping stdenv before hitting bmake 404
        # (GATE attempt 3/4).
        "--max-jobs",
        "0",
        "-o",
        str(out_link),
    ]
    subprocess.run(cmd, cwd=str(ROOT), check=True)
    return out_link.resolve()


def _write_fallback_marker(attr: str, module: str, detail: str) -> Path:
    root = build_root()
    root.mkdir(parents=True, exist_ok=True)
    marker = root / f"W0.3-NIX-OFFLINE-FALLBACK-{attr}.txt"
    marker.write_text(
        f"attr={attr}\nmodule={module}\n"
        f"JAVA_HOME={os.environ.get('JAVA_HOME', '')}\n"
        f"detail={detail}\n",
        encoding="utf-8",
    )
    return marker


def _fallback_fast(module: str, attr: str, detail: str) -> None:
    marker = _write_fallback_marker(attr, module, detail)
    java_home = os.environ.get("JAVA_HOME", "")
    msg = BANNER.format(
        attr=attr, module=module, java_home=java_home, marker=marker
    )
    print(msg, file=sys.stderr, flush=True)
    print(msg, flush=True)
    # Re-invoke the fast builder as a subprocess so its argv/main stay sole owner.
    subprocess.run(
        [sys.executable, str(FAST), module],
        cwd=str(ROOT),
        check=True,
    )


def _clear_fallback_marker(attr: str) -> None:
    """Remove a stale offline-fallback marker after a successful Nix install.

    Markers are sticky by design while the stopgap is in use, but a later
    successful ``nix build --offline`` must clear its own attr's marker so
    ``nix-gate-path-check`` does not stay falsely red (G4).
    """
    marker = build_root() / f"W0.3-NIX-OFFLINE-FALLBACK-{attr}.txt"
    if marker.is_file():
        marker.unlink()
        print(f"{attr}: cleared stale fallback marker {marker}")


def install_module(attr: str, class_rel: str, jar_name: str, module: str) -> None:
    root = build_root()
    link = root / "nix-results" / attr
    try:
        store = nix_build(attr, link)
    except (subprocess.CalledProcessError, FileNotFoundError) as exc:
        _fallback_fast(module, attr, f"{type(exc).__name__}: {exc}")
        return
    _clear_fallback_marker(attr)
    classes = store / "classes"
    jar = store / "lib" / jar_name
    if not classes.is_dir() or not jar.is_file():
        raise SystemExit(f"unexpected nix output layout under {store}")
    atomic_replace_dir(classes, root / class_rel)
    jars_dir = root / "jvm"
    jars_dir.mkdir(parents=True, exist_ok=True)
    dest_jar = jars_dir / jar_name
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
        install_module("ghc-jvm-rts", "jvm/rts", "ghc-jvm-rts.jar", "rts")
    elif args.module == "compiler":
        install_module(
            "ghc-jvm-compiler", "jvm/compiler", "ghc-jvm-compiler.jar", "compiler"
        )
    elif args.module == "rts-test":
        install_module("ghc-jvm-rts-test", "jvm/rts-test", "ghc-jvm-rts-test.jar", "rts-test")
    else:
        install_module(
            "ghc-jvm-compiler-test",
            "jvm/compiler-test",
            "ghc-jvm-compiler-test.jar",
            "compiler-test",
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
