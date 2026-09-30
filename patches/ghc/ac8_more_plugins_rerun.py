#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC8 re-run: typechecker plugin STG rewrite, and frontend pipeline replacement.

Exit codes:

    0  typechecker control holds AND the frontend plugin's Core rewrite is
       present in the adapter dump and absent without --frontend (the
       header is present)
    2  the compiler exists and the demonstration FAILED
    3  the overlay compiler is not built -- NOT a pass, nothing was measured

This is not ac8_plugin_rerun.py (Core) and not ac8_rerun.py (AC1 hook).
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
_GHC_CANDIDATES = (
    REPO / ".worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc",
    REPO / ".cache/ghc-overlay/src/_build/dist/bin/ghc",
)
PLUGIN_DIR = Path(__file__).resolve().parent / "plugin"
HEADER = "GHC-JVM-ADAPTER-STG:"
TC_TOKEN = "434343##"
FE_TOKEN = "AC8-FRONTEND-RW-RAN"
#: The Core rewrite the frontend plugin installs, seen in the adapter dump.
FE_REWRITE = "515151#"


def overlay_ghc() -> Path:
    for cand in _GHC_CANDIDATES:
        if cand.is_file():
            return cand
    return _GHC_CANDIDATES[0]


def compile(ghc: Path, args: list[str], dest: Path, cwd: Path | None = None) -> int:
    proc = subprocess.run(
        [str(ghc), *args],
        capture_output=True,
        text=True,
        cwd=cwd,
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
        print("AC8 more-plugins: NOTHING MEASURED (exit 3 is not a pass)")
        return 3

    needed = [
        PLUGIN_DIR / "Ac8TcPlugin.hs",
        PLUGIN_DIR / "Ac8TcDefs.hs",
        PLUGIN_DIR / "Ac8TcTarget.hs",
        PLUGIN_DIR / "Ac8FrontendRw.hs",
        PLUGIN_DIR / "Ac8FrontendTarget.hs",
    ]
    missing = [p for p in needed if not p.is_file()]
    if missing:
        print(f"NOT AVAILABLE: fixture missing {missing}")
        print("AC8 more-plugins: NOTHING MEASURED (exit 3 is not a pass)")
        return 3

    ver = subprocess.run([str(ghc), "--version"], capture_output=True, text=True)
    print(f"compiler: {ver.stdout.strip()}")

    with tempfile.TemporaryDirectory() as td:
        work = Path(td)
        for src in needed:
            shutil.copy2(src, work / src.name)

        defs_odir = work / "defs"
        defs_odir.mkdir()
        rc = compile(
            ghc,
            [
                "-O0", "-c", "-fforce-recomp", "-dsuppress-uniques",
                "-outputdir", str(defs_odir),
                str(work / "Ac8TcDefs.hs"),
            ],
            work / "tc-defs.log",
        )
        if rc != 0:
            print(work.joinpath("tc-defs.log").read_text(), file=sys.stderr)
            print("AC8 more-plugins FAILED: Ac8TcDefs did not compile")
            return 2

        plug_odir = work / "tc-plugin"
        plug_odir.mkdir()
        rc = compile(
            ghc,
            [
                "-O0", "-c", "-fforce-recomp", "-dsuppress-uniques",
                "-package", "ghc",
                "-outputdir", str(plug_odir),
                str(work / "Ac8TcPlugin.hs"),
            ],
            work / "tc-plugin-compile.log",
        )
        if rc != 0:
            print(work.joinpath("tc-plugin-compile.log").read_text(), file=sys.stderr)
            print("AC8 more-plugins FAILED: Ac8TcPlugin did not compile")
            return 2

        with_odir = work / "tc-with"
        with_odir.mkdir()
        for extra in list(defs_odir.iterdir()) + list(plug_odir.iterdir()):
            shutil.copy2(extra, with_odir / extra.name)
        with_log = work / "tc-with-plugin.log"
        rc = compile(
            ghc,
            [
                "-O0", "-c", "-fforce-recomp", "-dsuppress-uniques",
                "-package", "ghc",
                "-fplugin=Ac8TcPlugin",
                "-ddump-adapter-stg",
                "-i" + str(with_odir),
                "-outputdir", str(with_odir),
                str(work / "Ac8TcTarget.hs"),
            ],
            with_log,
        )
        if rc != 0:
            print(with_log.read_text(), file=sys.stderr)
            print("AC8 more-plugins FAILED: tc with-plugin compile exit non-zero")
            return 2

        without_odir = work / "tc-without"
        without_odir.mkdir()
        for extra in defs_odir.iterdir():
            shutil.copy2(extra, without_odir / extra.name)
        without_log = work / "tc-without-plugin.log"
        rc = compile(
            ghc,
            [
                "-O0", "-c", "-fforce-recomp", "-dsuppress-uniques",
                "-ddump-adapter-stg",
                "-i" + str(without_odir),
                "-outputdir", str(without_odir),
                str(work / "Ac8TcTarget.hs"),
            ],
            without_log,
        )
        if rc != 0:
            print(without_log.read_text(), file=sys.stderr)
            print("AC8 more-plugins FAILED: tc without-plugin compile exit non-zero")
            return 2

        with_text = with_log.read_text(encoding="utf-8")
        without_text = without_log.read_text(encoding="utf-8")
        if HEADER not in with_text or HEADER not in without_text:
            print("AC8 more-plugins FAILED: tc dump missing adapter header")
            return 2
        with_body = with_text.split(HEADER, 1)[1]
        without_body = without_text.split(HEADER, 1)[1]
        with_has = TC_TOKEN in with_body
        without_has = TC_TOKEN in without_body
        print(f"tc with-plugin token {TC_TOKEN!r} present={with_has}")
        print(f"tc without-plugin token {TC_TOKEN!r} present={without_has}")
        if not with_has:
            print("AC8 more-plugins FAILED: tc rewrite not in with-plugin adapter STG")
            return 2
        if without_has:
            print("AC8 more-plugins FAILED: tc no-plugin control also has the rewrite")
            return 2

        fe_odir = work / "frontend"
        fe_odir.mkdir()
        shutil.copy2(work / "Ac8FrontendRw.hs", fe_odir / "Ac8FrontendRw.hs")
        shutil.copy2(work / "Ac8FrontendTarget.hs", fe_odir / "Ac8FrontendTarget.hs")
        rc = compile(
            ghc,
            [
                "-O0", "-c", "-fforce-recomp", "-package", "ghc",
                str(fe_odir / "Ac8FrontendRw.hs"),
            ],
            work / "frontend-plugin-compile.log",
            cwd=fe_odir,
        )
        if rc != 0:
            print(work.joinpath("frontend-plugin-compile.log").read_text(), file=sys.stderr)
            print("AC8 more-plugins FAILED: Ac8FrontendRw did not compile")
            return 2

        fe_log = work / "frontend-plugin.log"
        rc = compile(
            ghc,
            [
                "--frontend", "Ac8FrontendRw",
                "-package", "ghc",
                "-ddump-adapter-stg",
                "-fforce-recomp",
                "Ac8FrontendTarget.hs",
            ],
            fe_log,
            cwd=fe_odir,
        )
        if rc != 0:
            print(fe_log.read_text(), file=sys.stderr)
            print("AC8 more-plugins FAILED: --frontend exit non-zero")
            return 2
        fe_text = fe_log.read_text(encoding="utf-8")
        print(f"frontend ran token {FE_TOKEN!r} present={FE_TOKEN in fe_text}")
        print(f"frontend adapter header present={HEADER in fe_text}")
        print(f"frontend rewrite token {FE_REWRITE!r} present={FE_REWRITE in fe_text}")
        # 2026-09-06 tenth AC10 review, finding 1. This arm used to REQUIRE the
        # adapter header to be ABSENT, on the false premise that a frontend
        # plugin cannot produce exported STG. The old fixture never called
        # GHC.load, so the absence was its own choice -- the arm asserted the
        # absence of output it had declined to generate, and could not fail.
        if FE_TOKEN not in fe_text:
            print("AC8 more-plugins FAILED: --frontend did not run Ac8FrontendRw")
            return 2
        if HEADER not in fe_text:
            print("AC8 more-plugins FAILED: --frontend produced no adapter STG")
            return 2
        if FE_REWRITE not in fe_text:
            print("AC8 more-plugins FAILED: frontend Core rewrite absent from STG")
            return 2

        fe_without = work / "frontend-without.log"
        rc = compile(
            ghc,
            [
                "-O0", "-c", "-fforce-recomp", "-dsuppress-uniques",
                "-ddump-adapter-stg",
                "-outputdir", str(work / "fe-without-odir"),
                str(work / "Ac8FrontendTarget.hs"),
            ],
            fe_without,
        )
        if rc != 0:
            print(fe_without.read_text(), file=sys.stderr)
            print("AC8 more-plugins FAILED: frontend control compile exit non-zero")
            return 2
        fe_wo = fe_without.read_text(encoding="utf-8")
        print(f"frontend control adapter header present={HEADER in fe_wo}")
        print(f"frontend control rewrite token {FE_REWRITE!r} "
              f"present={FE_REWRITE in fe_wo}")
        if HEADER not in fe_wo:
            print("AC8 more-plugins FAILED: frontend control has no adapter STG")
            return 2
        # The control that makes the frontend arm mean something: the SAME
        # target compiled WITHOUT --frontend must not carry the rewrite.
        # Without this the arm would pass on any module that happens to
        # contain the token.
        if FE_REWRITE in fe_wo:
            print("AC8 more-plugins FAILED: rewrite present without --frontend; "
                  "the frontend arm proves nothing")
            return 2

    print(
        "AC8: typechecker rewrite present with -fplugin, absent without; "
        "frontend Core rewrite present under --frontend, absent without"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
