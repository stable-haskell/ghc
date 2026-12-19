#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 rep-poly identity lane transfer triad (becdd5b6a).

Regression: the exact upstream ``RepPolyWrappedVar2`` expression
``foo = unsafeCoerce# @IntRep @AddrRep`` (testsuite/tests/rep-poly)
inlines in STG to the identity ``\\v -> v`` with an ``IntRep``
formal and an ``AddrRep`` result.  Pre-fix the installed compiler
refused it, exactly as recorded for the upstream test:

    ghc: refusing: production-rts: variable lane mismatch v
    (production closure lowering: ...) in main:RepPolyWrappedVar2.foo

``foo`` below is that expression verbatim; ``NOINLINE`` and the
use in ``main`` only retain it as its own closure (the upstream
body-root shape), they do not change the expression.  The value
reaches ``foo`` from argv (never a source constant) and returns
through the reverse identity, so a dropped or folded transfer
prints the wrong value.

Positive (+): every proved 64-bit machine-word rep transfers
across the word/addr pair -- ``int`` (regression), ``int64`` and
``word64`` to ``addr``, ``word`` both ways, and ``addr`` to
``int``/``int64``/``word64`` -- printing the exact argv value on
each line, including a value above 2^32 so a truncating or
sign-extending transfer cannot pass.
The emitted class must carry both bit-preserving carriers the
transfer uses, ``Addr.pure`` (word -> addr) and the ``Addr.token``
field (addr -> word), proved by ``javap`` rather than by name
presence in a source file.

Negative (-): the same body-root identity at unproved reps keeps
the fail-closed ``variable lane mismatch`` refusal and emits no
jar: ``float``/``double``/``int32``/``word16`` formals to ``addr``,
``addr`` to ``float``/``int32``, and ``int`` <-> boxed ``lifted``.
Only a proved 64-bit word rep transfers.
"""
import unittest
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

# One argv-derived Int# feeds every identity closure, so no line
# can be a folded constant.  Each transfer is a separate NOINLINE
# binding: its STG body is the body-root identity the lane
# transfer admits (or refuses, in the negative programs below).
POSITIVE = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
import System.Environment (getArgs)
{-# NOINLINE foo #-}
foo = unsafeCoerce# @IntRep @AddrRep
{-# NOINLINE revInt #-}
revInt :: Addr# -> Int#
revInt = unsafeCoerce# @AddrRep @IntRep
{-# NOINLINE revI64 #-}
revI64 :: Addr# -> Int64#
revI64 = unsafeCoerce# @AddrRep @Int64Rep
{-# NOINLINE fwd64 #-}
fwd64 :: Int64# -> Addr#
fwd64 = unsafeCoerce# @Int64Rep @AddrRep
{-# NOINLINE fwdW64 #-}
fwdW64 :: Word64# -> Addr#
fwdW64 = unsafeCoerce# @Word64Rep @AddrRep
{-# NOINLINE revW64 #-}
revW64 :: Addr# -> Word64#
revW64 = unsafeCoerce# @AddrRep @Word64Rep
{-# NOINLINE fwdW #-}
fwdW :: Word# -> Addr#
fwdW = unsafeCoerce# @WordRep @AddrRep
{-# NOINLINE revW #-}
revW :: Addr# -> Word#
revW = unsafeCoerce# @AddrRep @WordRep
num :: String -> Int
num = foldl (\\a c -> a * 10 + (fromEnum c - 48)) 0
at :: Int -> Int#
at (I# i) = i
main :: IO ()
main = do
  args <- getArgs
  case args of
    [s] -> do
      let n = at (num s)
      print (I# (revInt (foo n)))
      print (I# (revInt (fwd64 (intToInt64# n))))
      print (I# (word2Int# (word64ToWord# (revW64 (fwdW64 (wordToWord64# (int2Word# n)))))))
      print (I# (word2Int# (revW (fwdW (int2Word# n)))))
      print (I# (revInt (int2Addr# n)))
      print (I# (int64ToInt# (revI64 (foo n))))
    _ -> putStrLn "usage-rep-identity"
"""

# Each negative is the same body-root identity shape at a rep the
# transfer must refuse, so the whole module fails closed before a
# jar exists.  The consumer in main only proves the binding is
# reachable; the refusal comes from lowering the identity itself.
NEGATIVE_FLOAT2ADDR = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE fooF #-}
fooF = unsafeCoerce# @FloatRep @AddrRep
main :: IO ()
main = print (I# (addr2Int# (fooF 1.0#)))
"""

NEGATIVE_DOUBLE2ADDR = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE fooD #-}
fooD = unsafeCoerce# @DoubleRep @AddrRep
main :: IO ()
main = print (I# (addr2Int# (fooD 1.0##)))
"""

NEGATIVE_INT32_2ADDR = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE foo32 #-}
foo32 = unsafeCoerce# @Int32Rep @AddrRep
main :: IO ()
main = print (I# (addr2Int# (foo32 (intToInt32# 42#))))
"""

NEGATIVE_WORD16_2ADDR = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE foo16 #-}
foo16 = unsafeCoerce# @Word16Rep @AddrRep
main :: IO ()
main = print (I# (addr2Int# (foo16 (wordToWord16# (int2Word# 42#)))))
"""

NEGATIVE_ADDR2FLOAT = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE revF #-}
revF = unsafeCoerce# @AddrRep @FloatRep
main :: IO ()
main = print (I# (double2Int# (float2Double# (revF (int2Addr# 42#)))))
"""

NEGATIVE_ADDR2INT32 = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE rev32 #-}
rev32 = unsafeCoerce# @AddrRep @Int32Rep
main :: IO ()
main = print (I# (int32ToInt# (rev32 (int2Addr# 42#))))
"""

NEGATIVE_WORD2LIFTED = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE fooL #-}
fooL :: Int# -> Int
fooL = unsafeCoerce# @IntRep @LiftedRep
main :: IO ()
main = print (fooL 42#)
"""

NEGATIVE_LIFTED2WORD = """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Exts
{-# NOINLINE fooL2 #-}
fooL2 :: Int -> Int#
fooL2 = unsafeCoerce# @LiftedRep @IntRep
main :: IO ()
main = print (I# (fooL2 (I# 42#)))
"""

NEGATIVES = [
    ("float2addr", NEGATIVE_FLOAT2ADDR),
    ("double2addr", NEGATIVE_DOUBLE2ADDR),
    ("int32-2addr", NEGATIVE_INT32_2ADDR),
    ("word16-2addr", NEGATIVE_WORD16_2ADDR),
    ("addr2float", NEGATIVE_ADDR2FLOAT),
    ("addr2int32", NEGATIVE_ADDR2INT32),
    ("word2lifted", NEGATIVE_WORD2LIFTED),
    ("lifted2word", NEGATIVE_LIFTED2WORD),
]


class RepIdentityTriad(InstalledCompilerFixture):
    def _build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def _refuse(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        res = self.compile(self.ghc, args, "app.jar", land, ok=False)
        self.assertIn(b"variable lane mismatch", res.stderr, res.stderr[-2000:])

    def _javap_lines(self, jar, land):
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(
                z.read("hs/main/Main.class"))
        res = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return res.stdout.decode()

    def _check_positive(self, name, argv):
        jar, land = self._build(name, POSITIVE)
        r = self.run_jar(jar, argv)
        expected = (argv + "\n").encode() * 6
        self.assertEqual((r.returncode, r.stdout, r.stderr),
                         (0, expected, b""))
        text = self._javap_lines(jar, land)
        # Both carriers of the proved 64-bit transfer are emitted:
        # Addr.pure for word -> addr, Addr.token for addr -> word.
        self.assertIn("ghcjvm/rts/Addr.pure:(J)Lghcjvm/rts/Addr;", text)
        self.assertIn("ghcjvm/rts/Addr.token:J", text)
        return jar, land

    def test_regression_upstream_int2addr_identity(self):
        # Exact upstream RepPolyWrappedVar2 expression, value from
        # argv: pre-fix this refused with "variable lane mismatch v"
        # in main:RepPolyWrappedVar2.foo (see module docstring).
        self._check_positive("regression-rep-identity", "42")

    def test_positive_64bit_word_boundary_values(self):
        # Same argv-fed transfers at further values, so none of the
        # six lines can be a baked-in constant: int/int64/word/
        # word64 -> addr and addr -> int/int64/word/word64 all
        # print it.  5000000001 exceeds 2^32 (and stays below
        # 2^63, so every line prints it verbatim): a transfer that
        # truncated to 32 bits or sign-extended from 32 bits would
        # print a different value, which 42 and 7 cannot detect.
        self._check_positive("positive-rep-identity", "7")
        self._check_positive("positive-rep-identity-wide", "5000000001")

    def test_negative_unproved_reps_refused(self):
        for name, src in NEGATIVES:
            with self.subTest(name=name):
                self._refuse("negative-" + name, src)


if __name__ == "__main__":
    unittest.main()
