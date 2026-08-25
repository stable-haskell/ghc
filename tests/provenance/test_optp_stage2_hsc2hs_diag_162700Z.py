#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""162700Z: opt-in hsc2hs diagnostic capture (no semantic rewrite)."""
from __future__ import annotations

import concurrent.futures
import hashlib
import importlib.util
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T162700Z-0020-p-det-optp-stage2-hsc2hs-diag-wire-16"
)
SCHEMA_KEYS = frozenset(
    {
        "schema",
        "initial_cwd",
        "expanded_input_argv",
        "branch",
        "order",
        "source_dirs",
        "transformed_output_argv",
        "exec_cwd",
        "orig_rsp_sha256",
        "rewritten_rsp_sha256",
        "i_classification",
        "ghc_returncode",
        "rewritten_rsp_preserved",
    }
)


def _load():
    spec = importlib.util.spec_from_file_location("optp_hsc2hs_diag", LIVE)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _clear_diag_env() -> None:
    os.environ.pop("GHC_JVM_OPTP_HSC2HS_DIAG", None)
    os.environ.pop("GHC_JVM_OPTP_HSC2HS_DIAG_DIR", None)


class Hsc2hsDiagTests(unittest.TestCase):
    def setUp(self) -> None:
        _clear_diag_env()
        self.m = _load()

    def tearDown(self) -> None:
        _clear_diag_env()

    def test_off_by_default(self) -> None:
        self.assertFalse(self.m.hsc2hs_diag_enabled())
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_OPTP_HSC2HS_DIAG_DIR"] = td
            self.m.emit_hsc2hs_diag(
                initial_cwd=str(Path(td) / "hsc2hs-pkg"),
                out=td,
                user=["-isrc"],
                expanded=["-i", "-isrc", "-i/build/hsc2hs-tmp", "-no-link"],
                branch="cabal_make",
                order=2,
                source_dirs=[td],
                transformed=["-fobject-determinism", "-isrc"],
                exec_cwd=None,
                created=[],
                ghc_rc=1,
            )
            self.assertEqual(list(Path(td).glob("hsc2hs-diag-*.json")), [])

    def test_hsc2hs_only_gating(self) -> None:
        os.environ["GHC_JVM_OPTP_HSC2HS_DIAG"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_OPTP_HSC2HS_DIAG_DIR"] = td
            other = Path(td) / "other-pkg"
            other.mkdir()
            self.m.emit_hsc2hs_diag(
                initial_cwd=str(other),
                out=td,
                user=["--make", "-no-link", "Main"],
                expanded=["--make", "-no-link", "Main"],
                branch="cabal_make",
                order=2,
                source_dirs=[],
                transformed=["-fobject-determinism", "--make"],
                exec_cwd=None,
                created=[],
                ghc_rc=1,
            )
            self.assertEqual(list(Path(td).glob("hsc2hs-diag-*.json")), [])
            hsc = Path(td) / "hsc2hs-src"
            hsc.mkdir()
            (hsc / "hsc2hs.cabal").write_text("name: hsc2hs\n", encoding="utf-8")
            self.m.emit_hsc2hs_diag(
                initial_cwd=str(hsc),
                out=td,
                user=["-i", "-isrc", "-no-link"],
                expanded=["-i", "-isrc", "-i/tmp/hsc2hs-build", "-no-link"],
                branch="cabal_make",
                order=2,
                source_dirs=[str(hsc)],
                transformed=["-fobject-determinism", "@x"],
                exec_cwd=None,
                created=[],
                ghc_rc=1,
            )
            files = list(Path(td).glob("hsc2hs-diag-*.json"))
            self.assertEqual(len(files), 1)

    def test_i_classification_cabal_rendered(self) -> None:
        classified = self.m.classify_i_tokens(
            ["-i", "-isrc", "-i/build/hsc2hs", "-i/autogen", "-no-link"]
        )
        self.assertEqual(classified[0]["kind"], "bare_reset")
        self.assertEqual(classified[1]["kind"], "attached")
        self.assertEqual(classified[1]["token"], "-isrc")
        self.assertEqual(classified[2]["kind"], "attached")
        self.assertEqual(classified[3]["kind"], "attached")

    def test_schema_and_rsp_preserve_on_failure(self) -> None:
        os.environ["GHC_JVM_OPTP_HSC2HS_DIAG"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_OPTP_HSC2HS_DIAG_DIR"] = td
            shadow = Path(td) / ".p-det-optp-out-stable"
            shadow.mkdir()
            rsp = shadow / "ghc.deadbeef.rsp"
            body = b"-isrc\n-no-link\n"
            rsp.write_bytes(body)
            hsc = Path(td) / "pkg-hsc2hs"
            hsc.mkdir()
            self.m.emit_hsc2hs_diag(
                initial_cwd=str(hsc),
                out=td,
                user=["@" + str(Path(td) / "orig.rsp")],
                expanded=["-i", "-isrc", "-i" + str(hsc / "build"), "-no-link"],
                branch="cabal_make",
                order=2,
                source_dirs=[str(hsc)],
                transformed=["-fobject-determinism", "@rel"],
                exec_cwd=str(hsc),
                created=[str(rsp)],
                ghc_rc=1,
            )
            records = list(Path(td).glob("hsc2hs-diag-*.json"))
            fails = list(Path(td).glob("hsc2hs-diag-*.rsp.fail"))
            self.assertEqual(len(records), 1)
            self.assertEqual(len(fails), 1)
            self.assertEqual(fails[0].read_bytes(), body)
            data = json.loads(records[0].read_text(encoding="utf-8"))
            self.assertTrue(SCHEMA_KEYS.issubset(data))
            self.assertEqual(data["schema"], "OptPHsc2hsDiag v1")
            self.assertEqual(data["ghc_returncode"], 1)
            self.assertEqual(
                data["rewritten_rsp_sha256"],
                hashlib.sha256(body).hexdigest(),
            )
            self.assertIsNotNone(data["rewritten_rsp_preserved"])
            # success must not preserve
            before = len(list(Path(td).glob("*.rsp.fail")))
            self.m.emit_hsc2hs_diag(
                initial_cwd=str(hsc),
                out=td,
                user=[],
                expanded=["-i", "-isrc"],
                branch="cabal_make",
                order=2,
                source_dirs=[],
                transformed=[],
                exec_cwd=None,
                created=[str(rsp)],
                ghc_rc=0,
            )
            self.assertEqual(len(list(Path(td).glob("*.rsp.fail"))), before)

    def test_concurrency_unique_records(self) -> None:
        os.environ["GHC_JVM_OPTP_HSC2HS_DIAG"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_OPTP_HSC2HS_DIAG_DIR"] = td
            hsc = Path(td) / "hsc2hs-tmp"
            hsc.mkdir()

            def one(i: int) -> None:
                self.m.emit_hsc2hs_diag(
                    initial_cwd=str(hsc),
                    out=td,
                    user=[],
                    expanded=["-i", "-isrc", f"-i/build/{i}"],
                    branch="cabal_make",
                    order=2,
                    source_dirs=[],
                    transformed=[f"-token-{i}"],
                    exec_cwd=None,
                    created=[],
                    ghc_rc=1,
                )

            with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
                list(pool.map(one, range(24)))
            files = list(Path(td).glob("hsc2hs-diag-*.json"))
            self.assertEqual(len(files), 24)
            digests = {f.read_bytes() for f in files}
            self.assertGreaterEqual(len(digests), 1)

    def test_main_off_leaves_semantics_untouched_smoke(self) -> None:
        """Diag off: helper still runs; no diag files for non-enabled env."""
        with tempfile.TemporaryDirectory() as td:
            ghc = Path(td) / "fake-ghc"
            ghc.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            ghc.chmod(0o755)
            cwd = Path(td) / "cwd"
            cwd.mkdir()
            out = Path(td) / "out"
            out.mkdir()
            env = os.environ.copy()
            env.pop("GHC_JVM_OPTP_HSC2HS_DIAG", None)
            env["GHC_JVM_OPTP_HSC2HS_DIAG_DIR"] = str(out / "hsc2hs-diag")
            proc = subprocess.run(
                [
                    sys_executable(),
                    str(LIVE),
                    "--real-ghc",
                    str(ghc),
                    "--out",
                    str(out),
                    "--",
                    "--numeric-version",
                ],
                cwd=str(cwd),
                env=env,
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0)
            diag = out / "hsc2hs-diag"
            if diag.is_dir():
                self.assertEqual(list(diag.glob("*.json")), [])

    def test_evidence_decision_present(self) -> None:
        self.assertTrue((EV / "decision.json").is_file())
        data = json.loads((EV / "decision.json").read_text(encoding="utf-8"))
        self.assertTrue(data["diagnostic_only"])
        self.assertFalse(data["semantic_validation"])
        self.assertFalse(data["source_discovery_change"])
        self.assertFalse(data["bare_i_fix"])


def sys_executable() -> str:
    import sys

    return sys.executable


if __name__ == "__main__":
    unittest.main()
