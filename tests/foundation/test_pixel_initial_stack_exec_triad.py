#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: ``-k``/``-ki`` initial stack size, live on both routes.

Regression: upstream ``stack002`` runs with the exact bracket
``+RTS -K32m -k4m -RTS`` and no output, but the testsuite target
wrapper refused every ``-k`` shape as an unsupported chunk request,
and the packaged route never turned the parsed size into the
scheduled fiber's initial stack.  The exact program below is the
upstream ``stack001.hs`` body (``stack002.hs`` includes it) with the
exact upstream flags and output (empty stdout, exit 0).

Positive: upstream ``T5993`` runs ``+RTS -k8 -RTS`` (8 bytes, the
minimum legal size) and prints ``Hello World!``; a ``GHC.RTS.Flags``
probe reads ``initialStkSize`` in pinned 8-byte words (default 128,
``-k4m``/``-ki4m`` 524288, ``-k8`` 1, ``-k16m`` 2097152) through the
production JarMain compiler, and the wrapper maps the same valid
``-k``/``-ki`` brackets instead of refusing them.  The chunk pair
``-kc``/``-kb`` keeps its existing split: recorded and readable on
the JarMain route (``-kc1k`` 128 words, ``-kb100`` 12 words), still
refused by the wrapper.

Negative: malformed (``-k``, ``-ki``, ``-kabc``, ``-k4x``, ``-k-1``),
tiny (<8 bytes: ``-k0``..``-k7``) and enormous (>16 MiB: ``-k17m``,
``-ki17m``, ``-k1g``) refuse before main on both routes -- nonzero
exit, empty stdout (the payload never runs), token named.  The
native oracle agrees on the malformed/tiny refusals and on every
explicit positive read; the 16 MiB ceiling is this target's
scheduled-fiber bound, so native parity is not asserted there.
Skipped (never faked) when installed fixture assets are absent;
native legs skip without PINNED_GHC.
"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

import ghc_testsuite_target_wrapper as wrapper  # noqa: E402

from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

INIT_PROBE = (
    "module Main where\n"
    "import GHC.RTS.Flags (getGCFlags, initialStkSize, stkChunkSize,\n"
    "  stkChunkBufferSize)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  f <- getGCFlags\n"
    '  putStrLn ("initialStkSize=" ++ show (initialStkSize f))\n'
    '  putStrLn ("stkChunkSize=" ++ show (stkChunkSize f))\n'
    '  putStrLn ("stkChunkBufferSize=" ++ show (stkChunkBufferSize f))\n'
)
# Exact upstream stack001.hs body (stack002.hs is `#include "stack001.hs"`).
STACK002_PROG = (
    "module Main where\n"
    "\n"
    "import Control.Concurrent\n"
    "import Control.Exception\n"
    "\n"
    "main = do\n"
    "  -- stack will grow as we evaluate the expression, and then shrink again\n"
    "  evaluate $ foldr (+) 0 [1..200000]\n"
    "  threadDelay 10 -- allow stack to shrink back to its smallest size\n"
)
# Exact upstream T5993.hs.
T5993_PROG = (
    "import Control.Concurrent\n"
    "main = do\n"
    "  m <- newEmptyMVar\n"
    '  forkIO $ putStrLn "Hello World!" >> putMVar m ()\n'
    "  takeMVar m\n"
)
MALFORMED = ("-k", "-ki", "-kabc", "-kiabc", "-k4x", "-k-1", "-ki-1")
TINY = ("-k0", "-k1", "-k7", "-ki0", "-ki7")
ENORMOUS = ("-k17m", "-ki17m", "-k1g", "-k16777217")
REFUSED_TOKENS = MALFORMED + TINY + ENORMOUS


def _expected(initial=128, chunk=4096, buf=128) -> bytes:
    return (f"initialStkSize={initial}\n"
            f"stkChunkSize={chunk}\n"
            f"stkChunkBufferSize={buf}\n").encode()


def _refused_detail(args) -> str:
    with unittest.TestCase().assertRaises(wrapper.Refused) as ctx:
        wrapper.translate_rts_args(list(args), keep_rts_terminator=True)
    return str(ctx.exception)


def _native_ghc() -> Path | None:
    for name in ("GHC_JVM_NATIVE_GHC", "PINNED_GHC"):
        value = os.environ.get(name)
        if value and Path(value).is_file():
            return Path(value)
    return None


class InitialStackWrapperTriad(unittest.TestCase):
    """Wrapper route: valid -k/-ki map; bad sizes and -kc/-kb refuse."""

    def test_regression_stack002_bracket_maps_both_controls(self):
        opts, rest = wrapper.translate_rts_args(
            ["+RTS", "-K32m", "-k4m", "-RTS"], keep_rts_terminator=True)
        self.assertEqual(opts, ["-Dghcjvm.rts.stackLimit=4194304"])
        self.assertEqual(rest, ["+RTS", "-k4m", "-RTS"])

    def test_positive_size_spellings_reach_jarmain(self):
        for tok in ("-k8", "-ki8", "-k1k", "-ki1k", "-k8k", "-k1m", "-ki4m",
                    "-k1048576", "-k16m", "-ki16m"):
            with self.subTest(tok=tok):
                args = ["+RTS", tok, "-RTS"]
                self.assertEqual(wrapper.translate_rts_args(
                    args, keep_rts_terminator=True), ([], args))

    def test_negative_bad_sizes_refuse_with_token(self):
        for tok in MALFORMED:
            with self.subTest(tok=tok):
                self.assertIn(tok, _refused_detail(["+RTS", tok, "-RTS"]))

    def test_negative_chunk_pair_still_refused(self):
        # -kc/-kb stay unsupported on the wrapper route even now
        # that the initial size itself is honored.
        for tok in ("-kc1k", "-kb100", "-kc", "-kb"):
            with self.subTest(tok=tok):
                self.assertIn(tok, _refused_detail(["+RTS", tok, "-RTS"]))


class InitialStackExecTriad(InstalledCompilerFixture):
    """JarMain route: real jars read initialStkSize; bad sizes refuse."""

    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            raise unittest.SkipTest(
                "set GHC_JVM_TESTSUITE_BOOT_JAR to the combined Pixel archive")
        cls.jars = {}
        for name, src in (("init", INIT_PROBE), ("stack002", STACK002_PROG),
                          ("t5993", T5993_PROG)):
            land = cls.cwd / f"initial-{name}"
            land.mkdir()
            (land / "Main.hs").write_text(src, encoding="utf-8")
            argv = [str(cls.ghc), "--make", "--target=jvm",
                    "--rts-abi=production", "--boot-jar", str(boot),
                    "-rtsopts", "--entry", "main", "-o", "out.jar", "Main.hs"]
            res = subprocess.run(argv, cwd=land, env=cls.child,
                                 capture_output=True, timeout=900)
            if res.returncode != 0:
                raise AssertionError(
                    f"{name} probe refused: "
                    + res.stderr[-2000:].decode("utf-8", "replace"))
            jar = land / "out.jar"
            if not jar.is_file():
                raise AssertionError(f"{name} probe left no jar")
            cls.jars[name] = jar
        cls._native_exes = None

    def _run_exact(self, jar, args, expected: bytes):
        res = self.run_jar(jar, *args)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, expected, b""), res.stderr[-1000:])
        return res

    def test_regression_stack002_exact_flags_and_output(self):
        self._run_exact(self.jars["stack002"],
                        ("+RTS", "-K32m", "-k4m", "-RTS"), b"")

    def test_positive_t5993_hello_world_at_minimum_size(self):
        for tok in ("-k8", "-ki8"):
            with self.subTest(tok=tok):
                self._run_exact(self.jars["t5993"],
                                ("+RTS", tok, "-RTS"), b"Hello World!\n")

    def test_positive_initial_stk_size_reads(self):
        jar = self.jars["init"]
        self._run_exact(jar, (), _expected())
        cases = [(("-k4m",), _expected(initial=524288)),
                 (("-ki4m",), _expected(initial=524288)),
                 (("-k8",), _expected(initial=1)),
                 (("-ki1k",), _expected(initial=128)),
                 (("-k1m",), _expected(initial=131072)),
                 (("-k16m",), _expected(initial=2097152))]
        for (tok,), want in cases:
            with self.subTest(tok=tok):
                self._run_exact(jar, ("+RTS", tok, "-RTS"), want)

    def test_positive_chunk_pair_reads_preserved_on_jarmain(self):
        # The -kc/-kb acknowledgement predates scheduled-fiber sizing
        # (stack003 shapes) and keeps its recorded reads here.
        self._run_exact(self.jars["init"],
                        ("+RTS", "-kc1k", "-kb100", "-RTS"),
                        _expected(chunk=128, buf=12))

    def test_negative_bad_sizes_refuse_before_main(self):
        jar = self.jars["init"]
        for tok in REFUSED_TOKENS:
            with self.subTest(tok=tok):
                args = ["+RTS", tok, "-RTS"]
                if tok in TINY + ENORMOUS:
                    # The production wrapper delegates the range check to JarMain.
                    opts, args = wrapper.translate_rts_args(args, keep_rts_terminator=True)
                    self.assertEqual(opts, [])
                res = self.run_jar(jar, *args)
                self.assertNotEqual(res.returncode, 0, res.stdout)
                self.assertEqual(res.stdout, b"", res.stderr[-500:])
                self.assertIn(tok.encode(), res.stderr)

    def test_negative_enormous_size_payload_not_run(self):
        # The T5993 payload prints only if main actually runs.
        res = self.run_jar(self.jars["t5993"], "+RTS", "-k17m", "-RTS")
        self.assertNotEqual(res.returncode, 0, res.stdout)
        self.assertEqual(res.stdout, b"")

    def _native_exe(self, name, src) -> str:
        if type(self)._native_exes is not None and name in type(self)._native_exes:
            return type(self)._native_exes[name]
        native = _native_ghc()
        if native is None:
            raise unittest.SkipTest("set PINNED_GHC to the native oracle")
        land = self.workdir(f"initial-native-{name}")
        (land / "Main.hs").write_text(src, encoding="utf-8")
        res = subprocess.run([str(native), "-rtsopts", "Main.hs", "-o", "probe"],
                             cwd=land, capture_output=True, timeout=600)
        self.assertEqual(res.returncode, 0, res.stderr[-1000:])
        if type(self)._native_exes is None:
            type(self)._native_exes = {}
        exe = str(land / "probe")
        type(self)._native_exes[name] = exe
        return exe

    def test_positive_native_oracle_agrees_on_sizes(self):
        exe = self._native_exe("init", INIT_PROBE)
        jar = self.jars["init"]
        legs = [(), ("+RTS", "-k8", "-RTS"), ("+RTS", "-k4m", "-RTS"),
                ("+RTS", "-ki4m", "-RTS"), ("+RTS", "-k16m", "-RTS"),
                ("+RTS", "-kc1k", "-kb100", "-RTS")]
        for args in legs:
            with self.subTest(args=args):
                got = self.run_program([exe, *args])
                want = self.run_jar(jar, *args)
                self.assertEqual(got.returncode, 0, got.stderr[-500:])
                self.assertEqual((want.returncode, want.stdout),
                                 (0, got.stdout), want.stderr[-500:])
        # Native agrees on the malformed/tiny refusals (pinned
        # decodeSize minimum is one 8-byte word for -k/-ki).
        for tok in ("-k", "-kabc", "-k0", "-k7", "-ki0"):
            with self.subTest(tok=tok):
                bad = self.run_program([exe, "+RTS", tok, "-RTS"])
                self.assertNotEqual(bad.returncode, 0, bad.stdout)
                self.assertEqual(bad.stdout, b"")
        t5993 = self._native_exe("t5993", T5993_PROG)
        nat = self.run_program([t5993, "+RTS", "-k8", "-RTS"])
        self.assertEqual((nat.returncode, nat.stdout), (0, b"Hello World!\n"))


if __name__ == "__main__":
    unittest.main()
