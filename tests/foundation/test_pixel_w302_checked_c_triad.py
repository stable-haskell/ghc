#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave-302 triad: T21556 checked-C companions beyond PrimFFI.
Regression: T21556_lib.c/T21556b_c.c ``hello`` companions (both
``ccall unsafe :: CInt -> IO ()``) had no manifest row. They alone fit
every pinned axis: ``void hello(int)``, unsafe lane, CInt reps, one
symbol. (+): nix pins hashes, Python binds, compiler runs exact
stdout. (-): pointer/float/multi/RTS/safe-void files, mutated
source, float signature, ambient binding all refuse. E2E skips if absent.
"""
from __future__ import annotations
import hashlib, json, os, re, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture)
INDEX_ENV, PINNED = "GHC_JVM_TEST_C_INDEX", \
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"
FIXTURES = (("T21556a.hs", "T21556_lib.c", b"hello 43\n"),
            ("T21556b.hs", "T21556b_c.c", b"world 42\n"))
UNDECLARED = ("T1288_c.c", "CCallConv_c.c", "cloneStackLib.c",
              "T16650a_c.c", "T12134_c.c", "ffi023_c.c")


def corpus():
    for n in ("GHC_SRC", "GHC_PINNED_SRC"):
        if os.environ.get(n):
            return Path(os.environ[n])
    return Path(PINNED) if Path(PINNED).is_dir() else None


def nix_rows():
    text = (ROOT / "nix/pixel-c-companions.nix").read_text()
    return {src: (d, s, g) for _t, src, d, s, g in re.findall(
        r'imageStem = "([^"]+)";.*?sources = \{\s*"([^"]+)" = "([0-9a-f]{64})".*?'
        r'symbols = \{\s*"([^"]+)" = "([^"]+)"', text, re.S)}


def parsed_rows(rows):
    fixture_order = {f[1]: idx for idx, f in enumerate(FIXTURES)}
    libs = [{"sources": {n: d}, "image": n[:-2] + ".dylib",
             "sha256": f"{fixture_order[n]:064x}",
             "symbols": {s: g}} for n, (d, s, g) in rows.items()
            if n in fixture_order]
    return cc.parse_index(json.dumps({"version": 1, "libraries": libs},
        sort_keys=True, separators=(",", ":")).encode())


def binding(src_name, mutate=False):
    rows, src_dir = nix_rows(), corpus() / "testsuite/tests/rts/linker/T21556"
    data = (src_dir / src_name).read_bytes() + (b"\n/* x */\n" if mutate else b"")
    with tempfile.TemporaryDirectory() as td:
        Path(td, src_name).write_bytes(data)
        old = os.getcwd(); os.chdir(td)
        try:
            return cc.binding_for_libraries(parsed_rows(rows), src_name)
        finally:
            os.chdir(old)


class PureLaneTriad(unittest.TestCase):
    def test_regression_rows_pinned_and_bind(self):
        self.assertIsNotNone(corpus(), "pinned corpus absent")
        rows = nix_rows()
        src_dir = corpus() / "testsuite/tests/rts/linker/T21556"
        for idx, (_hs, c_name, _o) in enumerate(FIXTURES):
            with self.subTest(c=c_name):
                self.assertIn(c_name, rows, "no nix row (fail-before)")
                digest, sym, sig = rows[c_name]
                self.assertEqual(sym, "hello"); self.assertEqual(sig, "int32->void")
                self.assertEqual(hashlib.sha256(
                    (src_dir / c_name).read_bytes()).hexdigest(), digest)
                self.assertEqual(binding(c_name), f"{idx:064x}:hello:int32->void")

    def test_negative_undeclared_mutated_ambient_refused(self):
        parsed, nix = parsed_rows(nix_rows()), \
            (ROOT / "nix/pixel-c-companions.nix").read_text()
        for name in UNDECLARED:
            with self.subTest(undeclared=name):
                self.assertNotIn('"%s"' % name, nix)
                with self.assertRaises(cc.CheckedCError):
                    cc.binding_for_libraries(parsed, name)
        with self.assertRaises(cc.CheckedCError):
            binding("T21556_lib.c", mutate=True)
        with self.assertRaises(cc.CheckedCError):
            cc.validate_signature("double->void")
        with self.assertRaises(cc.CheckedCError):
            cc.binding_for("T21556_lib.c", {"GHC_JVM_CHECKED_C_BINDING":
                           "0" * 64 + ":hello:int32->void"})


class EndToEndTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        cls.src_dir = (corpus() or Path("/nonexistent")) / \
            "testsuite/tests/rts/linker/T21556"
        cls.index = os.environ.get(INDEX_ENV)
        if not cls.src_dir.is_dir() or not cls.index \
                or not Path(cls.index).is_file():
            raise unittest.SkipTest("need pinned corpus + manifest env")
        super().setUpClass()
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}

    def _compile(self, land, tokens):
        return subprocess.run([str(self.ghc), "--make", "--target=jvm",
            "--rts-abi=production", "--boot-jar",
            str(self.libexec / "boot.jar"), "--entry", "main", "-o",
            "out.jar", *tokens], cwd=land, env=self.child, timeout=600,
            capture_output=True)

    def _stage(self, name, hs_name, c_name, mutate=False):
        land = self.workdir(name)
        for n in (hs_name, c_name):
            data = (self.src_dir / n).read_bytes()
            (land / n).write_bytes(data + b"\n/* x */\n"
                                   if mutate and n.endswith(".c") else data)
        return land

    def test_positive_both_fixtures_exact_stdout(self):
        for hs_name, c_name, expected in FIXTURES:
            with self.subTest(fixture=hs_name):
                land = self._stage("w302-" + hs_name, hs_name, c_name)
                res = self._compile(land, [hs_name, c_name])
                self.assertEqual(res.returncode, 0, res.stderr[-2000:])
                run = self.run_jar(land / "out.jar")
                self.assertEqual((run.returncode, run.stdout, run.stderr),
                                 (0, expected, b""))

    def test_negative_mutated_source_refused_no_jar(self):
        land = self._stage("w302-bad", "T21556a.hs", "T21556_lib.c", True)
        self.assertNotEqual(self._compile(
            land, ["T21556a.hs", "T21556_lib.c"]).returncode, 0)
        self.assertEqual(list(land.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
