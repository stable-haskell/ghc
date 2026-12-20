#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: safe-void checked-C call under a busy peer thread.

Regression: pinned ``ffi/should_run/T19237`` -- a ``forever (putStr "")``
busy peer forked beside 100000 safe ``ccall`` void calls
(``expect_999 :: Int# -> IO ()`` fed 999# through an unboxed-tuple
``baz``/``bar`` chain, C helper ``T19237_c.c``) -- must complete
exactly (exit 0, empty stdout/stderr; the C helper only prints on
mismatch, then exits 1).  Pre-fix the checked safe-void call lost the
competition against the busy writer so badly that the real 100000-call
program hit the testsuite timeout (measured slope: 1000 extra calls
with the peer cost ~4.1s/4.9s more than without on Temurin/GraalVM,
main samples concentrated in the empty writer).  This smoke stages
the pinned Haskell with only the literal repetition count bounded
(100000 -> 1000, guarded); the exact unmodified upstream program
remains the Pixel runner's obligation.  No wall-time assertion is
made anywhere: completion is judged semantically (exact bytes) under
the fixture sandbox's 120 s ``run_program`` timeout only, on both
pinned JVMs (Temurin and GraalVM, ``-Xverify:all``).

Positive (+): the same pinned definition at 200 calls with observable
completion IO (``putStrLn "done-200"`` after the loop), with no busy
peer (fork line removed) and with the busy peer kept, prints exactly
``done-200\\n`` on both JVMs: the peer neither starves nor corrupts
the main thread's safe-void calls or its IO.

Negative (-): forged pinned-index signatures for ``expect_999`` that
the checked-C ABI cannot represent -- unsigned lanes in the
void-result grammar (``uint32->void``, ``uint64->void``) and an
out-of-range arity (nine ``int32`` parameters, void-result cap is
eight) -- refuse fail-closed at compile time with no jar, on the
forged ``GHC_JVM_TEST_C_INDEX`` copy only.

Runs use the installed compiler (``InstalledCompilerFixture``) and
the real pinned ``T19237_c.c`` helper proven against the manifest
row's source sha256.  Skipped (never faked) when the env-resolved
``GHC_SRC`` corpus, ``GHC_JVM_TEST_C_INDEX`` manifest row, or
installed assets are absent.
"""
from __future__ import annotations

import hashlib
import json
import os
import subprocess
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
HS_NAME = "T19237.hs"
C_NAME = "T19237_c.c"
SYMBOL = "expect_999"
REGRESSION_REPS = 1000
POSITIVE_REPS = 200
POSITIVE_STDOUT = b"done-200\n"
FORK_LINE = '  _ <- forkIO $ forever $ putStr ""\n'


def _corpus() -> Path | None:
    for name in ("GHC_SRC", "GHC_PINNED_SRC"):
        if os.environ.get(name):
            return Path(os.environ[name])
    return None


def _manifest_path() -> Path | None:
    for name in (INDEX_ENV, "G37_TEST_C_INDEX"):
        if os.environ.get(name):
            return Path(os.environ[name])
    return None


class SafeVoidCompetitionTriad(InstalledCompilerFixture):
    """Installed-compiler proof of T19237 safe-void completion."""

    @classmethod
    def setUpClass(cls):
        cls.corpus = _corpus()
        cls.index = _manifest_path()
        if cls.corpus is None or cls.index is None or not cls.index.is_file():
            raise unittest.SkipTest(
                "need env-resolved GHC_SRC/GHC_PINNED_SRC corpus and "
                f"{INDEX_ENV} pinned manifest")
        root = cls.corpus / "testsuite/tests/ffi/should_run"
        if not (root / HS_NAME).is_file() or not (root / C_NAME).is_file():
            raise unittest.SkipTest("pinned T19237 corpus incomplete")
        cls.hs_text = (root / HS_NAME).read_text(encoding="utf-8")
        cls.c_bytes = (root / C_NAME).read_bytes()
        if "replicateM_ 100000 (baz (# #))" not in cls.hs_text \
                or FORK_LINE not in cls.hs_text:
            raise unittest.SkipTest("pinned T19237 definition drifted")
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.row = None
        for lib in cls.manifest["libraries"]:
            if C_NAME in lib["sources"]:
                cls.row = lib
        if cls.row is None or set(cls.row["symbols"]) != {SYMBOL}:
            raise unittest.SkipTest("manifest has no T19237_c.c row")
        cls.sig = cls.row["symbols"][SYMBOL]
        if not cls.sig.endswith("->void") or \
                cls.row["sources"][C_NAME] != hashlib.sha256(
                    cls.c_bytes).hexdigest():
            raise unittest.SkipTest("T19237 manifest row drifted")
        super().setUpClass()
        # The sandboxed JVM rechecks the pinned image independently.
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}
        _native, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

    # -- staging / compile / run helpers ---------------------------------
    def _stage(self, name, hs_text):
        land = self.workdir(name)
        (land / HS_NAME).write_text(hs_text, encoding="utf-8")
        (land / C_NAME).write_bytes(self.c_bytes)
        return land

    def _bounded(self, reps, peer=True, observable=False):
        """Pinned text with only the guarded literal changes applied."""
        hs, count = re_subn_once(
            self.hs_text, "replicateM_ 100000 (baz (# #))",
            f"replicateM_ {reps} (baz (# #))")
        self.assertEqual(count, 1)
        if observable:
            hs, count = re_subn_once(
                hs, f"replicateM_ {reps} (baz (# #))",
                f'replicateM_ {reps} (baz (# #))\n  putStrLn "done-{reps}"')
            self.assertEqual(count, 1)
        if not peer:
            hs, count = re_subn_once(hs, FORK_LINE, "")
            self.assertEqual(count, 1)
        return hs

    def _compile(self, land, env=None):
        if self.hits.exists():
            self.hits.unlink()
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", str(self.libexec / "boot.jar")), "--entry", "main",
                "-o", "out.jar", HS_NAME, C_NAME]
        res = subprocess.run(argv, cwd=land, env=env or self.child,
                             timeout=600, capture_output=True)
        self.assertFalse(
            self.hits.exists(),
            f"poisoned tool: {self.hits.read_text() if self.hits.exists() else ''}")
        return res

    def _runs_exact_both(self, land, expected: bytes):
        jar = land / "out.jar"
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0)
        for java in self.vms:
            cmd = [str(java), "-Xverify:all", "-Xmx256m",
                   "--enable-native-access=ALL-UNNAMED",
                   f"-Djava.io.tmpdir={self.cwd}",
                   "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
                   "-jar", str(jar)]
            res = self.run_program(cmd)
            self.assertEqual(
                (res.returncode, res.stdout, res.stderr),
                (0, expected, b""),
                f"{java}: rc={res.returncode} {res.stderr[-1000:]!r}")

    def _refused(self, land, res):
        self.assertNotEqual(res.returncode, 0,
                            res.stdout[-1000:] + res.stderr[-1000:])
        self.assertEqual(list(land.rglob("*.jar")), [],
                         "refused compile left a jar")

    # -- triad -------------------------------------------------------------
    def test_regression_t19237_busy_peer_bounded_exact(self):
        hs = self._bounded(REGRESSION_REPS)
        # Only the literal count differs from the pinned upstream text;
        # the exact 100000-call definition stays with the Pixel runner.
        self.assertEqual(
            hs.replace(f"replicateM_ {REGRESSION_REPS} (baz (# #))",
                       "replicateM_ 100000 (baz (# #))", 1),
            self.hs_text)
        land = self._stage("regression", hs)
        res = self._compile(land)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self._runs_exact_both(land, b"")

    def test_positive_no_peer_and_peer_observable_io(self):
        for peer in (False, True):
            with self.subTest(peer=peer):
                hs = self._bounded(POSITIVE_REPS, peer=peer,
                                   observable=True)
                land = self._stage(f"positive-{peer}", hs)
                res = self._compile(land)
                self.assertEqual(res.returncode, 0, res.stderr[-2000:])
                self._runs_exact_both(land, POSITIVE_STDOUT)

    def test_negative_unsigned_argument_to_pinned_signed_export(self):
        source = self._bounded(POSITIVE_REPS).replace(
            "expect_999 :: Int# -> IO ()", "expect_999 :: Word# -> IO ()"
        ).replace("expect_999 (bar c)", "expect_999 (int2Word# (bar c))")
        land = self._stage("negative-unsigned", source)
        result = self._compile(land)
        self._refused(land, result)
        self.assertIn(b"expect_999", result.stderr)
        self.assertIn(b"word", result.stderr)

    def test_negative_untrusted_manifest_refused(self):
        forged_sigs = {
            "unsigned-void-lane": "uint32->void",
            "uint64-lane": "uint64->void",
            "arity-out-of-range": ",".join(["int32"] * 9) + "->void",
        }
        for tag, bad_sig in forged_sigs.items():
            with self.subTest(case=tag, sig=bad_sig):
                self.assertNotEqual(bad_sig, self.sig)
                forged = json.loads(json.dumps(self.manifest))
                for lib in forged["libraries"]:
                    if C_NAME in lib["sources"]:
                        lib["symbols"][SYMBOL] = bad_sig
                land = self._stage(f"negative-{tag}",
                                   self._bounded(POSITIVE_REPS))
                forged_index = land / "forged-index.json"
                forged_index.write_text(json.dumps(forged),
                                        encoding="utf-8")
                env = {**self.child, INDEX_ENV: str(forged_index)}
                self._refused(land, self._compile(land, env=env))


def re_subn_once(text, old, new):
    count = text.count(old)
    return text.replace(old, new, 1), count


if __name__ == "__main__":
    unittest.main()
