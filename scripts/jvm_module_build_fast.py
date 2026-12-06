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
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
# Note [B3 scripts path probe]: membership probes a set copy of
# ``sys.path`` so the check is O(1) instead of an O(len(sys.path))
# list scan on every import; the inserted entry is unchanged.
if str(ROOT / "scripts") not in set(sys.path):
    sys.path.insert(0, str(ROOT / "scripts"))
import build_root_guard  # noqa: E402

# Pinned Bouncy Castle provider (Goal 0024 MD5 bridge). Same artifact as
# nix/bcprov-1.83.nix (fetchurl pin + sha); materialized at BUILD_ROOT/deps.
BCPROV_JAR_NAME = "bcprov-jdk18on-1.83.jar"
BCPROV_SHA256_HEX = "82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb"
BCPROV_NIX_ATTR = "bcprov-jdk18on-1-83"


def bcprov_jar(root: Path) -> Path:
    """Verified provider jar, materializing the declared artifact if needed.

    Uses BUILD_ROOT/deps when the pinned bytes are already there; otherwise
    tries one offline ``nix build .#bcprov-jdk18on-1-83`` (realised store
    only, never a network fetch) and copies the verified bytes into deps.
    Fails loud with placement instructions; never silently builds RTS
    without the provider FingerprintMd5 imports.
    """
    import hashlib

    dest = root / "deps" / BCPROV_JAR_NAME
    if dest.is_file():
        digest = hashlib.sha256(dest.read_bytes()).hexdigest()
        if digest == BCPROV_SHA256_HEX:
            return dest
        raise SystemExit(
            f"{dest} exists but sha256 {digest} != pinned {BCPROV_SHA256_HEX}; "
            "remove it or restore the pinned artifact"
        )
    link = root / "nix-results" / BCPROV_NIX_ATTR
    try:
        link.parent.mkdir(parents=True, exist_ok=True)
        if link.exists() or link.is_symlink():
            link.unlink()
        subprocess.run(
            ["nix", "build", f".#{BCPROV_NIX_ATTR}", "--offline",
             "--max-jobs", "0", "-o", str(link)],
            cwd=str(ROOT), check=True,
        )
        digest = hashlib.sha256(link.resolve().read_bytes()).hexdigest()
        if digest != BCPROV_SHA256_HEX:
            raise SystemExit(
                f"nix-built {BCPROV_NIX_ATTR} sha256 {digest} != pinned "
                f"{BCPROV_SHA256_HEX}")
        dest.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(link.resolve(), dest)
        return dest
    except (subprocess.CalledProcessError, FileNotFoundError, OSError) as exc:
        raise SystemExit(
            f"pinned {BCPROV_JAR_NAME} missing under {root / 'deps'} and "
            f"offline nix materialization failed ({exc}); place the pinned "
            f"artifact (sha256 {BCPROV_SHA256_HEX}, see nix/bcprov-1.83.nix) "
            f"at {dest}") from exc


def build_root() -> Path:
    """Absolute BUILD_ROOT (relative values resolve against the repo root)."""
    return build_root_guard.resolve_build_root(ROOT)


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
        # Resource bound, not a speedup claim: direct launcher argv. Never via
        # JDK_JAVAC_OPTIONS — the pinned javac rejects -J flags from that env
        # (error: invalid flag: -J-Xmx1g); -J is launcher-handled (Option.java).
        cmd = [
            java_home_bin("javac"),
            "-J-Xmx1g",
            "-J-XX:ActiveProcessorCount=4",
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
            # Pinned jar launcher forwards -J to its JVM (verified: bogus
            # -J flag reaches JVM startup); same direct-argv bounding.
            jar_cmd = [
                java_home_bin("jar"),
                "-J-Xmx256m",
                "-J-XX:ActiveProcessorCount=4",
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
        "module",
        choices=("rts", "compiler", "validator", "rts-test", "compiler-test"),
    )
    args = p.parse_args(argv)
    if args.module == "rts":
        compile_module(
            name="rts",
            src=ROOT / "jvm" / "rts" / "src",
            out_rel="jvm/rts",
            classpath=[bcprov_jar(build_root())],
            jar_name="ghc-jvm-rts.jar",
        )
    elif args.module == "validator":
        compile_module(
            name="validator",
            src=ROOT / "jvm" / "validator" / "src",
            out_rel="jvm/validator",
            jar_name="ghc-jvm-validator.jar",
        )
    elif args.module == "compiler":
        rts = build_root() / "jvm" / "rts"
        validator = build_root() / "jvm" / "validator"
        if not rts.is_dir():
            raise SystemExit("compiler-build-fast requires rts-build-fast first")
        if not validator.is_dir():
            raise SystemExit("compiler-build-fast requires validator-build-fast first")
        compile_module(
            name="compiler",
            src=ROOT / "jvm" / "compiler" / "src",
            out_rel="jvm/compiler",
            classpath=[rts, validator],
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
            classpath=[rts, bcprov_jar(build_root())],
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
