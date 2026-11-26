# SPDX-License-Identifier: Apache-2.0
"""Worker source-binding regression: the sidecar binds the compiled source.

`lower_worker` hashes a Haskell source file into the worker sidecar as
`source_sha256`. The only source this script can prove the frontend
consumed is the file passed explicitly on the frontend command line.
Binding any other file (even a same-directory namesake) would vouch for
bytes the frontend never read. These legs pin that rule without tool
builds: the exact historical counterexample (supplied A.hs declaring
`module Main` beside an untouched Main.hs) refuses, a sibling-import
document refuses, and the genuine single-source layout binds the exact
compiled bytes through a stub encoder.
"""
from __future__ import annotations

import hashlib
import io
import sys
import tempfile
import types
import unittest
from contextlib import redirect_stderr
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

T1 = "(irv0 0 $wplusOne (param 0) (const 1) (add 0 1))"
A_SOURCE = "module Main where\nmain :: IO ()\nmain = putStrLn \"from A\"\n"
MAIN_SOURCE = "module Main where\nmain :: IO ()\nmain = putStrLn \"untouched\"\n"
HELPER_SOURCE = "module Helper where\nh :: Int\nh = 1\n"


def make_args(tmp: Path, spec: str, enc: str) -> types.SimpleNamespace:
    return types.SimpleNamespace(worker_lowering=spec, t1_encoder_bin=enc, timeout=30)


def write_encoder(path: Path) -> None:
    path.write_text("#!/bin/sh\nprintf '%s\\n' '" + T1 + "'\n", encoding="utf-8")
    path.chmod(0o755)


def run_lower(args: types.SimpleNamespace, tmp: Path, src: Path, docs: list[str]) -> tuple[int, str]:
    err = io.StringIO()
    with redirect_stderr(err):
        rc = ghc_jvm.lower_worker(args, tmp, src, docs)
    return rc, err.getvalue()


class WorkerSourceBinding(unittest.TestCase):
    def test_decoy_filename_refuses(self) -> None:
        """A.hs declaring `module Main` beside Main.hs: Main is refused."""
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            srcdir = tmp / "src"
            srcdir.mkdir()
            a_hs = srcdir / "A.hs"
            a_hs.write_text(A_SOURCE, encoding="utf-8")
            (srcdir / "Main.hs").write_text(MAIN_SOURCE, encoding="utf-8")
            doc = tmp / "Main.jstg.json"
            doc.write_text("{}", encoding="utf-8")
            enc = tmp / "enc"
            enc.write_text("#!/bin/sh\nexit 3\n", encoding="utf-8")
            enc.chmod(0o755)
            args = make_args(tmp, "Main=main:WorkerOk:entry:v", str(enc))
            rc, err = run_lower(args, tmp, a_hs, [str(doc)])
            self.assertEqual(rc, 1)
            self.assertIn("is not the compiled source", err)

    def test_sibling_import_document_refuses(self) -> None:
        """Helper.jstg.json reached via import: mapping unproven, refuses."""
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            srcdir = tmp / "src"
            srcdir.mkdir()
            main_hs = srcdir / "Main.hs"
            main_hs.write_text(MAIN_SOURCE, encoding="utf-8")
            (srcdir / "Helper.hs").write_text(HELPER_SOURCE, encoding="utf-8")
            doc = tmp / "Helper.jstg.json"
            doc.write_text("{}", encoding="utf-8")
            enc = tmp / "enc"
            enc.write_text("#!/bin/sh\nexit 3\n", encoding="utf-8")
            enc.chmod(0o755)
            args = make_args(tmp, "Helper=main:Helper:entry:v", str(enc))
            rc, err = run_lower(args, tmp, main_hs, [str(doc)])
            self.assertEqual(rc, 1)
            self.assertIn("is not the compiled source", err)

    def test_genuine_source_binds_exact_bytes(self) -> None:
        """The compiled file itself binds with its exact hash via stub encoder."""
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            srcdir = tmp / "src"
            srcdir.mkdir()
            main_hs = srcdir / "Main.hs"
            main_hs.write_text(MAIN_SOURCE, encoding="utf-8")
            doc = tmp / "Main.jstg.json"
            doc_bytes = b'{"module":{"name":"Main"}}'
            doc.write_bytes(doc_bytes)
            enc = tmp / "enc"
            write_encoder(enc)
            args = make_args(tmp, "Main=main:Main:entry:v", str(enc))
            rc, _ = run_lower(args, tmp, main_hs.resolve(), [str(doc)])
            self.assertEqual(rc, 0)
            import json

            sidecar = json.loads((tmp / "Main.worker.json").read_text(encoding="utf-8"))
            self.assertEqual(sidecar["source_sha256"], hashlib.sha256(MAIN_SOURCE.encode()).hexdigest())
            self.assertEqual(sidecar["doc_sha256"], hashlib.sha256(doc_bytes).hexdigest())

    def test_missing_encoder_bin_refuses_with_flag_name(self) -> None:
        """No encoder binary: usage refusal names the --t1-encoder-bin flag."""
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            src = tmp / "Main.hs"
            src.write_text(MAIN_SOURCE, encoding="utf-8")
            args = types.SimpleNamespace(worker_lowering="Main=main:Main:entry:v",
                                         t1_encoder_bin=str(tmp / "absent-enc"),
                                         timeout=30)
            rc, err = run_lower(args, tmp, src, [])
            self.assertEqual(rc, 2)
            self.assertIn("--t1-encoder-bin", err)


if __name__ == "__main__":
    unittest.main()
