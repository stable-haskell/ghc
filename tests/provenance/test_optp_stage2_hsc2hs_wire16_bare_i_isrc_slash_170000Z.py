#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""170000Z: characterize wire-16 Cabal bare -i + -isrc/ absolutize seam.

Wire 16 FACT: production expanded argv is bare ``-i`` then attached
``-isrc/`` (trailing slash), ``-no-link``, initial_cwd = package *-source,
branch h2010_library_make → exec_cwd = hsc2hs-tmp. Live
``absolutize_non_optp_path_args`` leaves relative ``-isrc/``, so GHC looks
under hsc2hs-tmp/src (absent) → GHC-82272.

Characterization asserts current broken live behavior. Fail-first
``expectedFailure`` records the post-fix contract; do not flip until the
bare-``-i`` fix slice lands. No discover / semantic fix in this file.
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
HELPER_SHA_PREFIX = "304a7447"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load():
    spec = importlib.util.spec_from_file_location("optp_wire16_char", LIVE)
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
        self.assertEqual(len(data["source_dirs"]), 1)
        self.assertTrue(data["source_dirs"][0].endswith("hsc2hs-tmp"))
        i_seq = data["expanded_input_argv"]
        idx = i_seq.index("-i")
        self.assertEqual(i_seq[idx + 1], "-isrc/")
        self.assertIn("-no-link", i_seq)
        self.assertNotIn("-no-hs-main", i_seq)
        classified = data["i_classification"]
        self.assertEqual(classified[0]["kind"], "bare_reset")
        self.assertEqual(classified[1]["kind"], "attached")
        self.assertEqual(classified[1]["token"], "-isrc/")
        rsp_lines = CAP_RSP.read_text(encoding="utf-8").splitlines()
        self.assertIn("-i", rsp_lines)
        self.assertIn("-isrc/", rsp_lines)
        self.assertTrue(
            any(x.endswith("/src/Main.hs") for x in rsp_lines)
        )
        self.assertIn("C", rsp_lines)


class BareICabalShapeCharacterizationTests(unittest.TestCase):
    """Live helper still exhibits the wire-16 production seam."""

    def setUp(self) -> None:
        self.m = _load()
        self.assertTrue(_sha256(LIVE).startswith(HELPER_SHA_PREFIX))

    def test_bare_i_plus_isrc_slash_leaves_relative(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "aaaa-source"
            src = pkg / "src"
            src.mkdir(parents=True)
            (src / "Main.hs").write_text("module Main where\n", encoding="utf-8")
            (src / "C.hs").write_text("module C where\n", encoding="utf-8")
            tmp = Path(td) / "hsc2hs-tmp"
            tmp.mkdir()
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            cwd = os.path.realpath(str(pkg))
            argv = [
                "-i",
                "-isrc/",
                "-i" + os.path.realpath(str(tmp)),
                "-i" + os.path.realpath(str(autogen)),
                "-no-link",
                "src/Main.hs",
                "C",
            ]
            out = self.m.absolutize_non_optp_path_args(argv, cwd)
            self.assertEqual(_i_tokens(out)[:2], ["-i", "-isrc/"])
            self.assertIn("C", out)
            main = [a for a in out if a.endswith("Main.hs")]
            self.assertEqual(len(main), 1)
            self.assertTrue(os.path.isabs(main[0]))

    def test_bare_i_plus_isrc_no_slash_accidentally_absolutizes(self) -> None:
        """161600Z offline used -isrc; shorthand path masks the consume bug."""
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
                ["-i" + os.path.realpath(str(src))],
            )

    def test_without_bare_i_isrc_slash_absolutizes(self) -> None:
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


class BareICabalShapeFailFirstTests(unittest.TestCase):
    """Desired contract after the bare-i fix slice (not applied yet)."""

    def setUp(self) -> None:
        self.m = _load()

    @unittest.expectedFailure
    def test_desired_bare_reset_then_absolutize_isrc_slash(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pkg = Path(td) / "dddd-source"
            src = pkg / "src"
            src.mkdir(parents=True)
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


if __name__ == "__main__":
    unittest.main()
