#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic concurrent cleanup_shadow vs in-flight @rsp reproducer.

Proves live nix/optp_out_stable.py cleanup_shadow can unlink another
invocation's unique shadow rsp, and that oracle GHC 9.14 then panics
processArgs: no arg yet. Does not edit the live helper.
"""
from __future__ import annotations

import importlib.util
import os
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
HELPER = ROOT / "nix/optp_out_stable.py"
ORACLE_GHC = Path(
    "/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14/bin/ghc"
)


def load_helper():
    spec = importlib.util.spec_from_file_location("optp_live", HELPER)
    if spec is None or spec.loader is None:
        raise SystemExit("cannot load live helper")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def main() -> int:
    if not ORACLE_GHC.is_file():
        print("SKIP: oracle GHC missing", ORACLE_GHC, file=sys.stderr)
        return 2
    m = load_helper()
    with tempfile.TemporaryDirectory() as td:
        out = Path(td) / "out"
        cwd = Path(td) / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = out / "stage2" / "autogen" / "cabal_macros.h"
        macros.parent.mkdir(parents=True)
        macros.write_bytes(b"#define X 1\n")
        (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
        orig = cwd / "in.rsp"
        orig.write_text(
            m.escape_args(
                [
                    "-optP-include",
                    "-optP" + str(macros),
                    "-c",
                    "Dummy.hs",
                ]
            ),
            encoding="utf-8",
        )
        created: list[str] = []
        ghc_argv = m.ghc_argv_after_transform(
            ["@" + str(orig)],
            str(out),
            str(cwd),
            had_response_file=True,
            created=created,
        )
        assert ghc_argv[0] == m.OBJDET
        assert ghc_argv[1].startswith("@")
        rsp_rel = ghc_argv[1][1:]
        rsp_abs = cwd / rsp_rel
        if not rsp_abs.is_file():
            print("FAIL: expected in-flight rsp missing before cleanup", file=sys.stderr)
            return 1
        # Invocation B finishes and cleanup_shadows the shared tree.
        m.cleanup_shadow(str(cwd))
        if rsp_abs.exists():
            print(
                "FAIL: cleanup_shadow did not unlink sibling rsp "
                "(race window closed unexpectedly)",
                file=sys.stderr,
            )
            return 1
        print("FACT: cleanup_shadow unlinked sibling in-flight rsp:", rsp_rel)
        proc = subprocess.run(
            [str(ORACLE_GHC), "@" + rsp_rel, "--numeric-version"],
            cwd=str(cwd),
            capture_output=True,
            text=True,
        )
        combined = (proc.stdout or "") + (proc.stderr or "")
        print("EXIT:", proc.returncode)
        print(combined)
        if "processArgs: no arg yet" not in combined:
            print("FAIL: expected processArgs panic", file=sys.stderr)
            return 1
        print("PROOF: missing sibling rsp → processArgs: no arg yet")
        return 0


if __name__ == "__main__":
    raise SystemExit(main())
