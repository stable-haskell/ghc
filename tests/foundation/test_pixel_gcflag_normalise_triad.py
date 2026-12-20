#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pinned ``normaliseRtsOpts`` + bare ``-s`` statsFile.

Regression: the JVM ``getGCFlags`` getters
reported raw parser values, so observable post-parse normalisation in
pinned ``RtsFlags.c:normaliseRtsOpts`` was missing and bare
``-s``/``-S``/``-t`` reported a non-null ``statsFile``:

* ``-A16m`` (>=16 MiB minAllocArea) forces nurseryChunkSize to 4 MiB
  (1024 blocks of 4096 B), overriding even an explicit ``-n``;
* ``-M16m -H32m`` bumps maxHeapSize up to the heap-size suggestion;
* ``-A32m -M16m`` clamps minAllocAreaSize down to maxHeapSize;
* ``-V0`` / bare ``-V`` (tickInterval 0) zeroes idleGCDelayTime;
* bare ``-s`` opens no file: pinned statsFile is NULL, i.e.
  ``Nothing``, with giveStats=SummaryGCStats (``-S``/``-t``/``-sstderr``
  likewise Nothing; ``-s<file>`` is ``Just "<filepath>"`` and a later
  ``-T`` changes giveStats but not the opened statsFile).

Positive: each family above plus alternate valid spellings below the
normalisation thresholds (``-A4m -n1m``, ``-M64m -H32m``, ``-A8m -M16m``,
``-I0.5``, ``-T``, ``-s<file>``).  Every leg runs the real installed
jar and, when PINNED_GHC is present, the native oracle binary; both
stdout streams and return codes must match exactly.  Stats stderr
(bare ``-s`` summary at exit, normalise warnings for ``-M``/``-H`` and
``-A``/``-M``) is allowed and not compared.

Negative: ``-A16x``, ``-Mxyz``, ``-H32x``, bare ``-n`` and ``-Vabc``
refuse before main on the JVM (nonzero, empty stdout, token named on
stderr); the native oracle also refuses nonzero with empty stdout.
Skipped (never faked) when installed fixture assets are absent.
"""
from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

PROBE = (
    "module Main where\n"
    "import GHC.RTS.Flags (getGCFlags, statsFile, giveStats, GiveGCStats(..), maxHeapSize,\n"
    "  heapSizeSuggestion, minAllocAreaSize, nurseryChunkSize,\n"
    "  idleGCDelayTime)\n"
    "mode :: GiveGCStats -> String\n"
    'mode NoGCStats = "NoGCStats"\n'
    'mode CollectGCStats = "CollectGCStats"\n'
    'mode OneLineGCStats = "OneLineGCStats"\n'
    'mode SummaryGCStats = "SummaryGCStats"\n'
    'mode VerboseGCStats = "VerboseGCStats"\n'
    "main :: IO ()\n"
    "main = do\n"
    "  f <- getGCFlags\n"
    '  putStrLn ("statsFile=" ++ show (statsFile f))\n'
    '  putStrLn ("giveStats=" ++ mode (giveStats f))\n'
    '  putStrLn ("maxHeapSize=" ++ show (maxHeapSize f))\n'
    '  putStrLn ("heapSizeSuggestion=" ++ show (heapSizeSuggestion f))\n'
    '  putStrLn ("minAllocAreaSize=" ++ show (minAllocAreaSize f))\n'
    '  putStrLn ("nurseryChunkSize=" ++ show (nurseryChunkSize f))\n'
    '  putStrLn ("idleGCDelayTime=" ++ show (idleGCDelayTime f))\n'
)
# Pinned defaults in BLOCK_SIZE=4096 blocks / nanoseconds.
DEFAULTS = {
    "statsFile": "Nothing",
    "giveStats": "NoGCStats",
    "maxHeapSize": 0,
    "heapSizeSuggestion": 0,
    "minAllocAreaSize": 1024,  # 4 MiB
    "nurseryChunkSize": 0,
    "idleGCDelayTime": 300_000_000,  # 300 ms
}
JUST_FILE = 'Just "<filepath>"'


def expected(**overrides) -> bytes:
    fields = {**DEFAULTS, **overrides}
    return "".join(f"{k}={v}\n" for k, v in fields.items()).encode()


def _native_ghc() -> Path | None:
    for name in ("GHC_JVM_NATIVE_GHC", "PINNED_GHC"):
        value = os.environ.get(name)
        if value and Path(value).is_file():
            return Path(value)
    return None


class GcFlagNormaliseTriad(InstalledCompilerFixture):
    """Installed proof of normaliseRtsOpts + bare -s statsFile."""

    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            raise unittest.SkipTest(
                "set GHC_JVM_TESTSUITE_BOOT_JAR to the combined Pixel archive")
        land = cls.cwd / "gcflag-normalise-probe"
        land.mkdir()
        (land / "Main.hs").write_text(PROBE, encoding="utf-8")
        argv = [str(cls.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar", str(boot),
                "-rtsopts", "--entry", "main", "-o", "out.jar", "Main.hs"]
        res = subprocess.run(argv, cwd=land, env=cls.child,
                             capture_output=True, timeout=900)
        if res.returncode != 0:
            raise AssertionError(
                "gcflag-normalise probe refused: "
                + res.stderr[-2000:].decode("utf-8", "replace"))
        cls.jar = land / "out.jar"
        if not cls.jar.is_file():
            raise AssertionError("gcflag-normalise probe left no jar")
        cls._native_exe = None

    def _native(self) -> str | None:
        if type(self)._native_exe is not None:
            return type(self)._native_exe
        native = _native_ghc()
        if native is None:
            return None
        land = self.workdir("gcflag-normalise-native")
        (land / "Main.hs").write_text(PROBE, encoding="utf-8")
        res = subprocess.run([str(native), "-rtsopts", "Main.hs", "-o", "probe"],
                             cwd=land, capture_output=True, timeout=600)
        self.assertEqual(res.returncode, 0, res.stderr[-1000:])
        type(self)._native_exe = str(land / "probe")
        return type(self)._native_exe

    def _check_both(self, args, want: bytes):
        # Stats/normalise stderr is expected on some legs; stdout and
        # rc must match the parsed pinned values and the native oracle.
        rts = ("+RTS", *args, "-RTS")
        got = self.run_jar(self.jar, *rts)
        self.assertEqual(got.returncode, 0, got.stderr[-1000:])
        self.assertEqual(got.stdout, want, got.stderr[-1000:])
        exe = self._native()
        if exe is None:
            return
        nat = self.run_program([exe, *rts])
        self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        self.assertEqual(got.stdout, nat.stdout)

    def test_regression_a16m_overrides_explicit_n(self):
        want = expected(minAllocAreaSize=4096, nurseryChunkSize=1024)
        for args in (("-A16m", "-n1m"), ("-n8m", "-A16m"), ("-A16m",)):
            with self.subTest(args=args):
                self._check_both(args, want)

    def test_regression_m_bumped_to_h_suggestion(self):
        want = expected(maxHeapSize=8192, heapSizeSuggestion=8192)
        for args in (("-M16m", "-H32m"), ("-H32m", "-M16m")):
            with self.subTest(args=args):
                self._check_both(args, want)

    def test_regression_a_clamped_to_m(self):
        # Clamp to 16 MiB (4096 blocks) also reaches the -A>=16m
        # nursery rule, so nurseryChunkSize becomes 1024.
        self._check_both(("-A32m", "-M16m"),
                         expected(maxHeapSize=4096, minAllocAreaSize=4096,
                                  nurseryChunkSize=1024))

    def test_regression_v0_zeroes_idle_delay(self):
        for args in (("-V0",), ("-V",), ("-I0.5", "-V0"), ("-V0", "-I0.5")):
            with self.subTest(args=args):
                self._check_both(args, expected(idleGCDelayTime=0))

    def test_regression_bare_s_statsfile_is_nothing(self):
        cases = [
            (("-s",), expected(giveStats="SummaryGCStats")),
            (("-S",), expected(giveStats="VerboseGCStats")),
            (("-t",), expected(giveStats="OneLineGCStats")),
            (("-sstderr",), expected(giveStats="SummaryGCStats")),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self._check_both(args, want)

    def test_positive_alternate_valid_spellings(self):
        cases = [
            ((), expected()),
            (("-A4m", "-n1m"), expected(nurseryChunkSize=256)),
            (("-M64m", "-H32m"),
             expected(maxHeapSize=16384, heapSizeSuggestion=8192)),
            (("-A8m", "-M16m"),
             expected(maxHeapSize=4096, minAllocAreaSize=2048)),
            (("-I0.5",), expected(idleGCDelayTime=500_000_000)),
            (("-T",), expected(giveStats="CollectGCStats")),
            (("-sgcstats-out.txt",),
             expected(statsFile=JUST_FILE, giveStats="SummaryGCStats")),
            (("-sgcstats-out.txt", "-T"),
             expected(statsFile=JUST_FILE, giveStats="CollectGCStats")),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self._check_both(args, want)

    def test_positive_native_oracle_agrees_on_regression_cases(self):
        if self._native() is None:
            raise unittest.SkipTest("set PINNED_GHC to the native oracle")
        self._check_both(("-A16m", "-n1m"),
                         expected(minAllocAreaSize=4096, nurseryChunkSize=1024))
        self._check_both(("-s",), expected(giveStats="SummaryGCStats"))

    def test_negative_invalid_flags_refuse_before_main(self):
        exe = self._native()
        for tok in ("-A16x", "-Mxyz", "-H32x", "-n", "-Vabc"):
            with self.subTest(tok=tok):
                got = self.run_jar(self.jar, "+RTS", tok, "-RTS")
                self.assertNotEqual(got.returncode, 0, got.stdout)
                self.assertEqual(got.stdout, b"", got.stderr[-500:])
                if tok == "-Vabc":
                    # parseDouble reports this option by name, like RtsFlags.c.
                    self.assertEqual(got.stderr, b"out: bad value for -V\n")
                else:
                    self.assertIn(tok.encode(), got.stderr)
                if exe is not None:
                    nat = self.run_program([exe, "+RTS", tok, "-RTS"])
                    self.assertNotEqual(nat.returncode, 0, nat.stdout)
                    self.assertEqual(nat.stdout, b"")


if __name__ == "__main__":
    unittest.main()
