#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""170000Z/174500Z: wire-16 bare -i reset + -isrc/ absolutize (fixed).

Wire 16 FACT: production argv is bare ``-i`` then attached ``-isrc/``
(trailing slash), ``-no-link``, ``h2010_library_make`` → ``exec_cwd`` =
hsc2hs-tmp. Pre-fix helper consumed ``-isrc/`` as a separate ``-i`` value
and left it relative → GHC-82272.

Post-fix: bare ``-i`` is GHC import-path reset when followed by a flag
(or alone); attached ``-isrc/`` absolutizes against package cwd. Separate
``-i`` DIR (non-dash next token) and unrelated separate-value flags retained.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T162700Z-0020-p-det-optp-stage2-hsc2hs-diag-wire-16"
)
CAP_JSON = EV / "captured" / (
    "hsc2hs-diag-35497-1787645792323796000-9e6b9f27.json"
)
CAP_RSP = EV / "captured" / (
    "hsc2hs-diag-35497-1787645792318236000-57b1e365.rsp.fail"
)
JSON_SHA = (
    "6c7dc6cb587096eccebab249f48041dad558ca7caa6821546ae0c0ff6fd86ccd"
)
RSP_SHA = (
    "5cf6f2297cc1620a8f0280fd64704a6c02f7c348bc56f031f6bd33617c753ee9"
)
HELPER_SHA_PREFIX = "88f79035"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load():
    spec = importlib.util.spec_from_file_location("optp_wire16_bare_i", LIVE)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _i_tokens(argv: list[str]) -> list[str]:
    return [a for a in argv if a == "-i" or a.startswith("-i")]


class Wire16CaptureIntegrityTests(unittest.TestCase):
    def test_preserved_capture_hashes(self) -> None:
        self.assertTrue(CAP_JSON.is_file())
        self.assertTrue(CAP_RSP.is_file())
        self.assertEqual(_sha256(CAP_JSON), JSON_SHA)
        self.assertEqual(_sha256(CAP_RSP), RSP_SHA)

    def test_capture_fields_match_analysis(self) -> None:
        data = json.loads(CAP_JSON.read_text(encoding="utf-8"))
        self.assertEqual(data["schema"], "OptPHsc2hsDiag v1")
        self.assertEqual(data["branch"], "h2010_library_make")
        self.assertEqual(data["order"], 4)
        self.assertEqual(data["ghc_returncode"], 1)
        self.assertTrue(data["initial_cwd"].endswith("-source"))
        self.assertTrue(data["exec_cwd"].endswith("hsc2hs-tmp"))
        i_seq = data["expanded_input_argv"]
        idx = i_seq.index("-i")
        self.assertEqual(i_seq[idx + 1], "-isrc/")
        self.assertIn("-no-link", i_seq)
        rsp_lines = CAP_RSP.read_text(encoding="utf-8").splitlines()
        self.assertIn("-isrc/", rsp_lines)


class BareICabalShapeFixedTests(unittest.TestCase):
    def setUp(self) -> None:
        self.m = _load()
        self.helper_sha = _sha256(LIVE)
        self.assertTrue(
            self.helper_sha.startswith(HELPER_SHA_PREFIX),
            msg=self.helper_sha,
        )

    def test_bare_reset_then_absolutize_isrc_slash(self) -> None:
        """Former expectedFailure — wire-16 production shape."""
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "dddd-source"
            src = pkg / "src"
            src.mkdir(parents=True)
            (src / "Main.hs").write_text("module Main where\n", encoding="utf-8")
            (src / "C.hs").write_text("module C where\n", encoding="utf-8")
            tmp = Path(td) / "hsc2hs-tmp"
            tmp.mkdir()
            cwd = os.path.realpath(str(pkg))
            out = self.m.absolutize_non_optp_path_args(
                [
                    "-i",
                    "-isrc/",
                    "-i" + os.path.realpath(str(tmp)),
                    "-no-link",
                    "src/Main.hs",
                    "C",
                ],
                cwd,
            )
            toks = _i_tokens(out)
            self.assertEqual(toks[0], "-i")
            self.assertEqual(toks[1], "-i" + os.path.realpath(str(src)))
            self.assertEqual(toks[2], "-i" + os.path.realpath(str(tmp)))
            self.assertNotIn("-isrc/", out)
            self.assertIn("C", out)

    def test_bare_reset_then_attached_isrc_no_slash(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "bbbb-source"
            src = pkg / "src"
            src.mkdir(parents=True)
            cwd = os.path.realpath(str(pkg))
            out = self.m.absolutize_non_optp_path_args(
                ["-i", "-isrc", "-no-link", "Main"], cwd
            )
            self.assertEqual(
                _i_tokens(out),
                ["-i", "-i" + os.path.realpath(str(src))],
            )

    def test_attached_isrc_slash_without_bare_reset(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "cccc-source"
            src = pkg / "src"
            src.mkdir(parents=True)
            cwd = os.path.realpath(str(pkg))
            out = self.m.absolutize_non_optp_path_args(
                ["-isrc/", "-no-link", "Main"], cwd
            )
            self.assertEqual(
                _i_tokens(out),
                ["-i" + os.path.realpath(str(src))],
            )

    def test_bare_reset_alone_at_end(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            cwd = os.path.realpath(td)
            out = self.m.absolutize_non_optp_path_args(["--make", "-i"], cwd)
            self.assertEqual(out, ["--make", "-i"])

    def test_bare_reset_before_unrelated_flag(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            cwd = os.path.realpath(td)
            out = self.m.absolutize_non_optp_path_args(
                ["-i", "-O", "-no-link"], cwd
            )
            self.assertEqual(out, ["-i", "-O", "-no-link"])

    def test_separate_i_value_still_consumes_non_dash(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "eeee-source"
            src = pkg / "src"
            src.mkdir(parents=True)
            cwd = os.path.realpath(str(pkg))
            rel = "src"
            out = self.m.absolutize_non_optp_path_args(
                ["-i", rel, "-no-link"], cwd
            )
            self.assertEqual(
                _i_tokens(out),
                ["-i" + os.path.realpath(str(src))],
            )

    def test_unrelated_separate_odir_still_consumes(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "ffff-source"
            src = pkg / "src"
            src.mkdir(parents=True)
            build = pkg / "build"
            build.mkdir()
            cwd = os.path.realpath(str(pkg))
            out = self.m.absolutize_non_optp_path_args(
                ["-i", "-isrc/", "-odir", "build", "-no-link"], cwd
            )
            self.assertEqual(out[0], "-i")
            self.assertTrue(out[1].startswith("-i") and out[1].endswith("/src"))
            self.assertEqual(out[2], "-odir")
            self.assertEqual(out[3], os.path.realpath(str(build)))

    def test_ordering_bare_then_multiple_attached(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "gggg-source"
            src = pkg / "src"
            src.mkdir(parents=True)
            tmp = Path(td) / "tmp"
            auto = Path(td) / "autogen"
            tmp.mkdir()
            auto.mkdir()
            cwd = os.path.realpath(str(pkg))
            out = self.m.absolutize_non_optp_path_args(
                [
                    "-i",
                    "-isrc/",
                    "-i" + os.path.realpath(str(tmp)),
                    "-i" + os.path.realpath(str(auto)),
                    "-no-link",
                ],
                cwd,
            )
            self.assertEqual(
                _i_tokens(out),
                [
                    "-i",
                    "-i" + os.path.realpath(str(src)),
                    "-i" + os.path.realpath(str(tmp)),
                    "-i" + os.path.realpath(str(auto)),
                ],
            )


if __name__ == "__main__":
    unittest.main()
