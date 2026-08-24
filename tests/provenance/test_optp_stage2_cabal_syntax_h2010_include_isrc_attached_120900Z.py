#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""120900Z: -isrc include must stay attached -i{abs} under shadow exec_cwd."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T120900Z-0020-p-det-optp-stage2-cabal-syntax-h2010-include-isrc-attached"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = "2208328dc62b90141be29b01c4c03c8f71e0d6bf88d85d0f68717b283ea77a9b"
LIVE_SHA = "8e49b028d10595fe9f91bda06b0fdba9a389988567e90a38aca8d2327f2819fe"
CWD = "/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax"
GHC = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_isrc_att_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _h2010_topology():
    td = tempfile.TemporaryDirectory(prefix="optp-isrc-att-")
    root = Path(td.name)
    store = root / "nix/store"
    src_pkg = store / "capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax"
    (src_pkg / "src").mkdir(parents=True)
    (src_pkg / "src" / "M.hs").write_text("module M where\n", encoding="utf-8")
    os.chmod(src_pkg, stat.S_IRUSR | stat.S_IXUSR)
    out_root = store / "4kanp7za1rnp5gy7ydm32nmhv1sshaba-ghc-jvm-native-oracle-9.14"
    out_pkg = out_root / "stage2/store/host/aarch64-apple-darwin/lib/Cabal-syntax-3.17.0.0"
    out_pkg.mkdir(parents=True)
    macros = out_pkg / "cabal_macros.h"
    macros.write_bytes(b"#define X 1\n")
    build = (
        out_root
        / "stage2/build/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0/build"
    )
    for d in ("out", "odir", "hidir", "hiedir", "stub", "autogen", "pkgdb", "pkgdb2"):
        (build / d).mkdir(parents=True)
    cwd = str(src_pkg.resolve())
    out = str(out_root)
    argv = [
        "-package-env=-",
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir",
        str(build / "out"),
        "-odir",
        str(build / "odir"),
        "-hidir",
        str(build / "hidir"),
        "-hiedir",
        str(build / "hiedir"),
        "-stubdir",
        str(build / "stub"),
        "-i",
        "-isrc",
        "-i",
        str(build / "autogen"),
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "Cabal-syntax-3.17.0.0-inplace",
        "-hide-all-packages",
        "-no-user-package-db",
        "-package-db",
        str(build / "pkgdb"),
        "-package-db",
        str(build / "pkgdb2"),
        "-XHaskell2010",
        "Distribution.Compat.Prelude",
    ]
    exec_cwd = str((build / "out").resolve())
    return td, cwd, out, argv, exec_cwd


class IncludeIsrcAttachedFailFirstTests(unittest.TestCase):
    def test_base_separate_i_src_in_rsp(self) -> None:
        base = _load(BASE)
        td, cwd, out, argv, _exec_cwd = _h2010_topology()
        try:
            created: list[str] = []
            base.ghc_argv_after_transform(
                argv, out, cwd, had_response_file=True, created=created
            )
            rsp = next(
                Path(c)
                for c in created
                if Path(c).is_file() and Path(c).name.startswith("ghc")
            )
            toks = base.unescape_args(rsp.read_text(encoding="utf-8"))
            sep = [
                i
                for i, t in enumerate(toks)
                if t == "-i" and i + 1 < len(toks) and toks[i + 1].endswith("/src")
            ]
            self.assertEqual(len(sep), 1, toks)
        finally:
            td.cleanup()

    def test_live_attached_i_src_offline_ghc(self) -> None:
        if not Path(GHC).is_file():
            self.skipTest("pinned ghc not available")
        td, cwd, out, argv, exec_cwd = _h2010_topology()
        try:
            src_abs = str((Path(cwd) / "src").resolve())
            rsp = Path(td.name) / "live.rsp"
            live = _load(LIVE)
            rsp.write_text(live.escape_args(["--make", "-no-hs-main", "-i" + src_abs, "M"]))
            proc = subprocess.run(
                [GHC, "@" + str(rsp)],
                cwd=exec_cwd,
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        finally:
            td.cleanup()

    def test_live_rsp_uses_attached_i_src(self) -> None:
        live = _load(LIVE)
        td, cwd, out, argv, _exec_cwd = _h2010_topology()
        try:
            created: list[str] = []
            live.ghc_argv_after_transform(
                argv, out, cwd, had_response_file=True, created=created
            )
            rsp = next(
                Path(c)
                for c in created
                if Path(c).is_file() and Path(c).name.startswith("ghc")
            )
            toks = live.unescape_args(rsp.read_text(encoding="utf-8"))
            i_src = [t for t in toks if t.startswith("-i") and t.endswith("/src")]
            self.assertEqual(len(i_src), 1, toks)
            self.assertTrue(i_src[0].startswith("-i/"), i_src)
            sep = [
                i
                for i, t in enumerate(toks)
                if t == "-i" and i + 1 < len(toks) and toks[i + 1].endswith("/src")
            ]
            self.assertEqual(sep, [], toks)
        finally:
            td.cleanup()

    def test_live_attached_isrc_offline(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-isrc", "--make"], CWD)
        self.assertEqual(len(out), 2)
        self.assertTrue(out[0].startswith("-i/"), out)
        self.assertTrue(out[0].endswith("/src"), out)


class IncludeIsrcAttachedEvidenceTests(unittest.TestCase):
    def test_pins_and_evidence(self) -> None:
        self.assertEqual(hashlib.sha256(BASE.read_bytes()).hexdigest(), BASE_SHA)
        self.assertEqual(hashlib.sha256(LIVE.read_bytes()).hexdigest(), LIVE_SHA)
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["live_helper_sha256"], LIVE_SHA)


if __name__ == "__main__":
    unittest.main()
