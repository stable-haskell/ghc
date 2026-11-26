#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Standalone upstream ``testsuite/driver/runtests.py`` runner (zero Hadrian).

Invokes the UNMODIFIED upstream GHC testsuite driver completely independently
of Hadrian/Cabal: the compiler under test comes from ``TEST_HC`` (``-e
config.compiler=...``) plus ``GHC_PKG`` (``-e config.ghc_pkg=...``), the
testsuite tree from ``TOP``/``--top``, and results land in ``--junit`` XML
plus a ``--summary-file`` summary.  Typical use::

    TEST_HC=$HC GHC_PKG=$PKG TOP=$GHC_SRC/testsuite \\
      python3 scripts/run_upstream_runtests.py --ghc-src $GHC_SRC \\
        --only T10582 --dry-run

``--dry-run`` prints the exact driver argv without executing anything.
``--ingest-into <runs.json>`` converts the produced JUnit XML (+ summary)
into a pixel-matrix run store via
``testsuite_pixel_matrix.py ingest --from-runtests``.  Standard library only.
"""

from __future__ import annotations

import argparse
import os
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent
DEFAULT_CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"


def build_argv(args) -> list[str]:
    """Assemble the exact upstream driver argv; never touches Hadrian/Cabal."""
    ghc_src = Path(args.ghc_src)
    driver = ghc_src / "testsuite" / "driver" / "runtests.py"
    top = Path(args.top) if args.top else ghc_src / "testsuite"
    rootdirs = list(args.rootdir or []) or [str(ghc_src / "testsuite"
                                              / "tests")]
    argv = [sys.executable, "-B", "-u", str(driver),
            "--top", str(top)]
    for rootdir in rootdirs:
        argv += ["--rootdir", rootdir]
    argv += ["--way", args.way,
             "--threads", str(args.threads),
             "--junit", args.junit,
             "--summary-file", args.summary_file]
    for name in args.only or []:
        argv += ["--only", name]
    argv += ["-e", "config.compiler=%s" % args.hc,
             "-e", "config.ghc_pkg=%s" % args.ghc_pkg]
    if args.timeout is not None:
        argv += ["-e", "config.timeout=%d" % args.timeout]
    joined = " ".join(argv).lower()
    if "hadrian" in joined or "cabal" in joined:
        raise ValueError("driver argv must stay zero-Hadrian/Cabal-free")
    return argv


def parse_args(argv=None):
    parser = argparse.ArgumentParser(
        description="Run upstream testsuite/driver/runtests.py "
                    "with TEST_HC/GHC_PKG and no Hadrian.")
    parser.add_argument("--ghc-src", required=True,
                        help="GHC source tree (owns testsuite/driver/)")
    parser.add_argument("--hc", default=os.environ.get("TEST_HC"),
                        help="compiler under test (default: $TEST_HC)")
    parser.add_argument("--ghc-pkg", default=os.environ.get("GHC_PKG"),
                        help="ghc-pkg for the compiler (default: $GHC_PKG)")
    parser.add_argument("--top", default=os.environ.get("TOP"),
                        help="top of testsuite/ tree (default: $TOP or "
                             "<ghc-src>/testsuite)")
    parser.add_argument("--way", default="normal",
                        help="upstream way to run (default: normal)")
    parser.add_argument("--only-way", default=None,
                        help="deprecated alias for --way")
    parser.add_argument("--threads", type=int, default=8,
                        help="driver threads (default: 8)")
    parser.add_argument("--rootdir", action="append", default=None,
                        help="root of tree containing tests "
                             "(repeatable; default: <ghc-src>/testsuite/tests)")
    parser.add_argument("--junit", default="junit.xml",
                        help="JUnit XML output (default: junit.xml)")
    parser.add_argument("--summary-file", default="summary.txt",
                        help="human-readable summary output "
                             "(default: summary.txt)")
    parser.add_argument("--only", action="append", default=[],
                        help="just this test (repeatable)")
    parser.add_argument("--timeout", type=int, default=None,
                        help="per-test timeout seconds (-e config.timeout=)")
    parser.add_argument("--dry-run", action="store_true",
                        help="print the driver argv without executing it")
    parser.add_argument("--ingest-into", default=None, metavar="RUNS_JSON",
                        help="pixel-matrix run store to write after the run")
    parser.add_argument("--catalog", default=str(DEFAULT_CATALOG),
                        help="testsuite catalog for --ingest-into")
    parser.add_argument("--target", default="jvm",
                        help="matrix target label for --ingest-into")
    parser.add_argument("--commit", default="UNKNOWN",
                        help="implementation commit for --ingest-into")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    args = parse_args(argv)
    if args.only_way is not None:
        if args.way != "normal":
            raise SystemExit("--way and --only-way conflict; use one")
        args.way = args.only_way
    if not args.hc:
        raise SystemExit("no compiler: pass --hc or set $TEST_HC")
    if not args.ghc_pkg:
        raise SystemExit("no ghc-pkg: pass --ghc-pkg or set $GHC_PKG")
    driver = Path(args.ghc_src) / "testsuite" / "driver" / "runtests.py"
    if not driver.is_file():
        raise SystemExit("no upstream driver at %s" % driver)
    if args.threads is not None and args.threads < 1:
        raise SystemExit("--threads must be >= 1")
    argv = build_argv(args)
    if args.dry_run:
        print(" ".join(argv))
        return 0
    env = dict(os.environ)
    env["TEST_HC"] = args.hc
    env["GHC_PKG"] = args.ghc_pkg
    proc = subprocess.run(argv, env=env, check=False)
    if args.ingest_into:
        ingest = [sys.executable, str(HERE / "testsuite_pixel_matrix.py"),
                  "ingest", "--catalog", args.catalog,
                  "--from-runtests", args.junit,
                  "--target", args.target, "--way", args.way,
                  "--commit", args.commit, "--out", args.ingest_into]
        if Path(args.summary_file).is_file():
            ingest[7:7] = ["--runtests-summary", args.summary_file]
        res = subprocess.run(ingest, check=False)
        if res.returncode != 0:
            return res.returncode
    return proc.returncode


if __name__ == "__main__":
    sys.exit(main())
