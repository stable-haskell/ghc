#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC8 re-run: a Core plugin rewrite is present in exported adapter STG.

Exit codes are DISTINCT so a missing compiler cannot read as a pass:

    0  demonstrated (plugin arm has the rewrite; no-plugin control does not)
    2  the compiler exists and the demonstration FAILED
    3  the overlay compiler is not built -- NOT a pass, nothing was measured

The no-plugin control is mandatory. A with-plugin dump alone is not AC8.
This is not ac8_rerun.py (that script measures AC1: post-unarise hook).
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
# When this file lives in the main checkout, the overlay binary is under
# .worktrees/0002-overlay/. When it lives in that worktree itself, the
# binary is .cache/ghc-overlay/... relative to the worktree root.
_GHC_CANDIDATES = (
    REPO / ".worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc",
    REPO / ".cache/ghc-overlay/src/_build/dist/bin/ghc",
)
PLUGIN_DIR = Path(__file__).resolve().parent / "plugin"
PLUGIN_HS = PLUGIN_DIR / "Ac8Marker.hs"
TARGET_HS = PLUGIN_DIR / "Ac8Target.hs"
PLUGIN_MOD = "Ac8Marker"
HEADER = "GHC-JVM-ADAPTER-STG:"
TOKEN = "424242#"


def overlay_ghc() -> Path:
    for cand in _GHC_CANDIDATES:
        if cand.is_file():
            return cand
    return _GHC_CANDIDATES[0]


def compile(ghc: Path, args: list[str], dest: Path) -> int:
    proc = subprocess.run(
        [str(ghc), *args],
        capture_output=True,
        text=True,
    )
    dest.write_text(proc.stdout + proc.stderr, encoding="utf-8")
    print(f"{dest.name}: exit={proc.returncode} bytes={dest.stat().st_size}")
    return proc.returncode


def main() -> int:
    ghc = overlay_ghc()
    if not ghc.is_file():
        try:
            shown = ghc.relative_to(REPO)
        except ValueError:
            shown = ghc
        # Overlay build removed 2026-09-29; see notes/overlay-ghc-loss-2026-09-29.md.
        print(f"overlay GHC missing: no overlay compiler at {shown}")
        print("AC8 plugin: NOTHING MEASURED (exit 3 is not a pass)")
        return 3
    if not PLUGIN_HS.is_file() or not TARGET_HS.is_file():
        print(f"NOT AVAILABLE: plugin fixture missing under {PLUGIN_DIR}")
        print("AC8 plugin: NOTHING MEASURED (exit 3 is not a pass)")
        return 3

    ver = subprocess.run([str(ghc), "--version"], capture_output=True, text=True)
    print(f"compiler: {ver.stdout.strip()}")

    with tempfile.TemporaryDirectory() as td:
        work = Path(td)
        plugin_src = work / PLUGIN_HS.name
        target_src = work / TARGET_HS.name
        shutil.copy2(PLUGIN_HS, plugin_src)
        shutil.copy2(TARGET_HS, target_src)

        plugin_odir = work / "plugin-odir"
        plugin_odir.mkdir()
        rc = compile(
            ghc,
            [
                "-O0",
                "-c",
                "-fforce-recomp",
                "-dsuppress-uniques",
                "-package",
                "ghc",
                "-outputdir",
                str(plugin_odir),
                str(plugin_src),
            ],
            work / "plugin-compile.log",
        )
        if rc != 0:
            print(work.joinpath("plugin-compile.log").read_text(), file=sys.stderr)
            print("AC8 plugin FAILED: plugin did not compile")
            return 2

        with_odir = work / "with-odir"
        with_odir.mkdir()
        # Plugin .hi/.o must sit in the same outputdir GHC searches for -fplugin.
        for extra in plugin_odir.iterdir():
            shutil.copy2(extra, with_odir / extra.name)
        with_log = work / "with-plugin.log"
        rc = compile(
            ghc,
            [
                "-O0",
                "-c",
                "-fforce-recomp",
                "-dsuppress-uniques",
                "-package",
                "ghc",
                "-fplugin=" + PLUGIN_MOD,
                "-ddump-adapter-stg",
                "-i" + str(with_odir),
                "-outputdir",
                str(with_odir),
                str(target_src),
            ],
            with_log,
        )
        if rc != 0:
            print(with_log.read_text(), file=sys.stderr)
            print("AC8 plugin FAILED: with-plugin compile exit non-zero")
            return 2

        without_log = work / "without-plugin.log"
        rc = compile(
            ghc,
            [
                "-O0",
                "-c",
                "-fforce-recomp",
                "-dsuppress-uniques",
                "-ddump-adapter-stg",
                "-outputdir",
                str(work / "without-odir"),
                str(target_src),
            ],
            without_log,
        )
        if rc != 0:
            print(without_log.read_text(), file=sys.stderr)
            print("AC8 plugin FAILED: without-plugin compile exit non-zero")
            return 2

        with_text = with_log.read_text(encoding="utf-8")
        without_text = without_log.read_text(encoding="utf-8")
        if HEADER not in with_text:
            print(f"AC8 plugin FAILED: with-plugin dump missing {HEADER!r}")
            return 2
        if HEADER not in without_text:
            print(f"AC8 plugin FAILED: without-plugin dump missing {HEADER!r}")
            return 2

        with_body = with_text.split(HEADER, 1)[1]
        without_body = without_text.split(HEADER, 1)[1]
        with_has = TOKEN in with_body
        without_has = TOKEN in without_body
        print(f"with-plugin token {TOKEN!r} present={with_has}")
        print(f"without-plugin token {TOKEN!r} present={without_has}")
        if not with_has:
            print("AC8 plugin FAILED: rewrite not present in with-plugin adapter STG")
            return 2
        if without_has:
            print(
                "AC8 plugin FAILED: no-plugin control also contains the rewrite; "
                "the demonstration cannot fail"
            )
            return 2

    print("AC8: Core plugin rewrite is present in exported STG; absent without -fplugin")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
