#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w264-05 resumable-IR pipe triad (INV-QUAL-007).

Regression: before this slice ``mstg-opt`` (MstgPipeMain) refused
``--from-mstg``, required an explicit ``--in-format`` for binary
re-entry, wrote a file literally named ``-`` for ``-o -``, and had no
``-ddump-mstg``/``--dump-bmstg`` dump; UnifiedInTreePipeline refused
``--from-mstg``/stdin names and had no binary dump. So
``ghc | ghc | ghc`` over ``.bmstg`` could not compose.
Positive (+): text seed --out-format=bmstg == p1|p2|p3 chained bytes
(binary->text->binary, ``--from-mstg`` auto-detect), dumps on stderr
keep stdout clean, ``-o -`` is stdout, file --from-mstg re-entry.
Negative (-): truncated / bad-version / trailing / garbage / empty
streams are refused with nonzero exit and empty stdout.
"""
from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
JSTG = ROOT / "native-hs" / "jstg"
MAGIC = b"BMSTG\x03\x00\x00"
SEED = (
    '(mstg 3 (module "probe" "Probe" "jvm25" "3.0") (header) (advisory)'
    ' (datacons) (tycons) (externals) (items (bind-group f (binds'
    ' (bind (binder (ident "probe" "Probe" "v" "f" - -) (reps) t)'
    ' (thunk (lit (number "int" "42"))))))))\n'
).encode()


def _ghc_cmd(args):
    ghc = shutil.which("ghc")
    if ghc:
        return [ghc, *args]
    return ["nix", "develop", "--offline", "--command", "ghc", *args]


class ResumablePipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls._tmp = tempfile.TemporaryDirectory(prefix="w264-pipes-")
        tmp = Path(cls._tmp.name)
        cls.bin = tmp / "mstg-opt"
        proc = subprocess.run(
            _ghc_cmd(["--make", "-O1", "-Wall", "-Werror", "-hide-all-packages",
                      "-package", "base", "-package", "bytestring",
                      "-package", "containers", "-i" + str(MSTG),
                      "-i" + str(JSTG), "-main-is", "Main",
                      str(MSTG / "MstgPipeMain.hs"),
                      "-outputdir", str(tmp / "obj"), "-o", str(cls.bin)]),
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        if proc.returncode != 0:
            raise AssertionError("MstgPipeMain -Wall -Werror build failed:\n"
                                 + (proc.stdout + proc.stderr)[-4000:])

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def run_pipe(self, args, data):
        return subprocess.run([str(self.bin), *args], input=data,
                              capture_output=True, timeout=60)

    def test_pipe_composition_equals_single_shot(self):
        single = self.run_pipe(["--passes=", "--out-format=bmstg"], SEED)
        self.assertEqual(single.returncode, 0, single.stderr)
        self.assertTrue(single.stdout.startswith(MAGIC))
        p1 = self.run_pipe(["--passes=", "--out-format=bmstg"], SEED)
        p2 = self.run_pipe(["--from-mstg", "--passes=", "--out-format=mstg"],
                           p1.stdout)
        p3 = self.run_pipe(["--from-mstg", "-", "--passes=",
                            "--out-format=bmstg"], p2.stdout)
        for stage in (p2, p3):
            self.assertEqual(stage.returncode, 0, stage.stderr)
        self.assertEqual(p3.stdout, single.stdout)  # exact idempotence
        again = self.run_pipe(["--from-mstg", "-", "--passes=",
                               "--out-format=bmstg"], p3.stdout)
        self.assertEqual(again.stdout, single.stdout)

    def test_dump_flags_keep_stdout_clean(self):
        for flag in ("-ddump-mstg", "--dump-mstg"):
            r = self.run_pipe(["--from-mstg", flag, "--passes=",
                               "--out-format=bmstg"], SEED)
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertTrue(r.stdout.startswith(MAGIC))
            self.assertIn(b"(mstg\n", r.stderr)
            self.assertIn(b'"42"', r.stderr)
        r = self.run_pipe(["--from-mstg", "-ddump-bmstg", "--passes=",
                           "--out-format=mstg"], SEED)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertTrue(r.stderr.startswith(MAGIC), r.stderr[:80])

    def test_stdout_dash_and_file_reentry(self):
        direct = self.run_pipe(["--passes=", "--out-format=bmstg"], SEED)
        dashed = self.run_pipe(["--passes=", "--out-format=bmstg", "-o", "-"],
                               SEED)
        self.assertEqual(dashed.returncode, 0, dashed.stderr)
        self.assertEqual(dashed.stdout, direct.stdout)
        self.assertFalse((ROOT / "-").exists())
        self.assertFalse(Path("-").exists())
        with tempfile.TemporaryDirectory() as td:
            f = Path(td) / "x.bmstg"
            w = self.run_pipe(["--passes=", "-o", str(f)], SEED)
            self.assertEqual(w.returncode, 0, w.stderr)
            self.assertEqual(w.stdout, b"")
            r = self.run_pipe(["--from-mstg=" + str(f), "--passes=",
                               "--out-format=bmstg"], b"")
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertEqual(r.stdout, direct.stdout)

    def test_corrupt_streams_refused(self):
        good = self.run_pipe(["--passes=", "--out-format=bmstg"], SEED).stdout
        bad_version = bytearray(good)
        bad_version[5] = 4
        cases = {
            "empty": b"",
            "garbage": b"not an mstg stream\n",
            "truncated": good[:-3],
            "bad-version": bytes(bad_version),
            "trailing": good + b"\x00",
            "bad-magic": b"XXXX" + good[4:],
        }
        for name, data in cases.items():
            with self.subTest(case=name):
                r = self.run_pipe(["--from-mstg", "--passes="], data)
                self.assertNotEqual(r.returncode, 0, name)
                self.assertEqual(r.stdout, b"", name)

    def test_unified_intree_surface(self):
        unified = (MSTG / "UnifiedInTreePipeline.hs").read_text()
        codec = (MSTG / "MstgCodec.hs").read_text()
        for needle in ("--from-mstg", "itoDumpBmstg", "decodeResumableBytes",
                       "encodeResumableBytes"):
            self.assertIn(needle, unified)
        self.assertIn("thawAny", codec)
        self.assertIn("thawAny", unified)


if __name__ == "__main__":
    unittest.main()
