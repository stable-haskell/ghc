#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check recursive joins in installed -O1 output and the real bignum archive.

The profiled subtraction loop builds, seals and immediately saturates
a recursive PAP on each entry. A promoted entry dispatches captures and
arguments to a worker through Fiber.next. Its recursive edge can go
through a continuation for the carry and write. Follow actual info
indices so unrelated methods cannot supply missing edges.

The small subtraction fixture checks wraparound, borrow, empty and
singleton bounds. The canonical show workload covers the boot class
with an independent decimal digit sum. A partial application passed to
a higher-order function must retain its escaping function value.
"""

import re
import unittest
import zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
from tests.foundation import test_goal0037_production_settled_loop_triad as settled

ROOT = Path(__file__).resolve().parents[2]
CANONICAL_MAIN = ROOT / "benchmarks/suite/tier2/bignum-arith-show/Main.hs"
CANONICAL_HARNESS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

HS_CORE = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
{-# NOINLINE build0 #-}
build0 :: State# RealWorld -> (# State# RealWorld, ByteArray# #)
build0 s0 = case newByteArray# 0# s0 of
  (# s1, m #) -> unsafeFreezeByteArray# m s1
{-# NOINLINE build1 #-}
build1 :: Word# -> State# RealWorld -> (# State# RealWorld, ByteArray# #)
build1 w0 s0 = case newByteArray# 8# s0 of
  (# s1, m #) -> case writeWordArray# m 0# w0 s1 of
    s2 -> unsafeFreezeByteArray# m s2
{-# NOINLINE build3 #-}
build3 :: Word# -> Word# -> Word# -> State# RealWorld -> (# State# RealWorld, ByteArray# #)
build3 w0 w1 w2 s0 = case newByteArray# 24# s0 of
  (# s1, m #) -> case writeWordArray# m 0# w0 s1 of
    s2 -> case writeWordArray# m 1# w1 s2 of
      s3 -> case writeWordArray# m 2# w2 s3 of
        s4 -> unsafeFreezeByteArray# m s4
{-# NOINLINE build4 #-}
build4 :: Word# -> Word# -> Word# -> Word# -> State# RealWorld -> (# State# RealWorld, ByteArray# #)
build4 w0 w1 w2 w3 s0 = case newByteArray# 32# s0 of
  (# s1, m #) -> case writeWordArray# m 0# w0 s1 of
    s2 -> case writeWordArray# m 1# w1 s2 of
      s3 -> case writeWordArray# m 2# w2 s3 of
        s4 -> case writeWordArray# m 3# w3 s4 of
          s5 -> unsafeFreezeByteArray# m s5
{-# NOINLINE pack1 #-}
pack1 :: ByteArray# -> Int# -> Int#
pack1 froz fb = word2Int# (indexWordArray# froz 0#) *# 10# +# fb
{-# NOINLINE pack3 #-}
pack3 :: ByteArray# -> Int# -> Int#
pack3 froz fb = ((word2Int# (indexWordArray# froz 0#) *# 1000#
                  +# word2Int# (indexWordArray# froz 1#)) *# 1000#
                  +# word2Int# (indexWordArray# froz 2#)) *# 10# +# fb
{-# NOINLINE pack4 #-}
pack4 :: ByteArray# -> Int# -> Int#
pack4 froz fb = (((word2Int# (indexWordArray# froz 0#) *# 1000#
                    +# word2Int# (indexWordArray# froz 1#)) *# 1000#
                    +# word2Int# (indexWordArray# froz 2#)) *# 1000#
                    +# word2Int# (indexWordArray# froz 3#)) *# 10# +# fb
"""

SUBINTO = """{-# NOINLINE subInto #-}
subInto :: ByteArray# -> Word# -> State# RealWorld -> (# State# RealWorld, Int#, ByteArray# #)
subInto src carry0 s0 = case newByteArray# (sizeofByteArray# src) s0 of
  (# s1, dst #) ->
    let sz = uncheckedIShiftRL# (sizeofByteArray# src) 3#
        go carry i s = case i >=# sz of
          1# -> (# s, word2Int# carry #)
          _ -> case subWordC# (indexWordArray# src i) carry of
            (# l, c #) -> case writeWordArray# dst i l s of
              s' -> go (int2Word# c) (i +# 1#) s'
    in case go carry0 0# s1 of
         (# s2, fb #) -> case unsafeFreezeByteArray# dst s2 of
           (# s3, froz #) -> (# s3, fb, froz #)
"""

REGRESSION = HS_CORE + SUBINTO + """{-# NOINLINE runA #-}
runA :: State# RealWorld -> Int#
runA s0 = case build3 10## 20## 30## s0 of
  (# s1, src #) -> case subInto src 1## s1 of
    (# _, fb, froz #) -> pack3 froz fb
main :: IO ()
main = print (I# (runRW# runA))
"""

POSITIVE = HS_CORE + SUBINTO + """{-# NOINLINE runB #-}
runB :: State# RealWorld -> Int#
runB s0 = case build3 1## 0## 5## s0 of
  (# s1, src #) -> case subInto src 2## s1 of
    (# _, fb, froz #) -> pack3 froz fb
{-# NOINLINE runN4 #-}
runN4 :: State# RealWorld -> Int#
runN4 s0 = case build4 5## 5## 5## 5## s0 of
  (# s1, src #) -> case subInto src 1## s1 of
    (# _, fb, froz #) -> pack4 froz fb
{-# NOINLINE runN1 #-}
runN1 :: State# RealWorld -> Int#
runN1 s0 = case build1 0## s0 of
  (# s1, src #) -> case subInto src 1## s1 of
    (# _, fb, froz #) -> pack1 froz fb
{-# NOINLINE runN0 #-}
runN0 :: State# RealWorld -> Int#
runN0 s0 = case build0 s0 of
  (# s1, src #) -> case subInto src 1## s1 of
    (# _, fb, _ #) -> fb
main :: IO ()
main = do
  print (I# (runRW# runB))
  print (I# (runRW# runN4))
  print (I# (runRW# runN1))
  print (I# (runRW# runN0))
"""

NEGATIVE = HS_CORE + """{-# NOINLINE escaped #-}
escaped :: ByteArray# -> MutableByteArray# RealWorld -> Int# -> Word# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
escaped src dst sz carry0 i0 s0 = go carry0 i0 s0
  where
    go carry i s = case i >=# sz of
      1# -> (# s, word2Int# carry #)
      _ -> case subWordC# (indexWordArray# src i) carry of
        (# l, c #) -> case writeWordArray# dst i l s of
          s' -> go (int2Word# c) (i +# 1#) s'
{-# NOINLINE drive #-}
drive :: (Int# -> State# RealWorld -> (# State# RealWorld, Int# #)) -> State# RealWorld -> (# State# RealWorld, Int# #)
drive step s = step 0# s
{-# NOINLINE runNeg #-}
runNeg :: State# RealWorld -> Int#
runNeg s0 = case build3 10## 20## 30## s0 of
  (# s1, src #) -> case newByteArray# 24# s1 of
    (# s2, dst #) ->
      let step = escaped src dst 3# 1##
      in case drive step s2 of
           (# s3, fb #) -> case unsafeFreezeByteArray# dst s3 of
             (# _, froz #) -> pack3 froz fb
main :: IO ()
main = print (I# (runRW# runNeg))
"""


def model_pack(words, carry0):
    # Independent subWordC# model: per word, diff wraps mod 2^64 and the
    # borrow becomes the next carry; pack via word2Int# (signed wrap).
    dst, carry = [], carry0
    for x in words:
        dst.append(((x - carry + (1 << 63)) % (1 << 64)) - (1 << 63))
        carry = 1 if x < carry else 0
    packed = 0
    for w in dst:
        packed = packed * 1000 + w
    return packed * 10 + carry


def canonical_output(bits, seed_base):
    # BenchmarkHarness at --warmup 0 --iterations 1: the single seed is
    # seedFor seed_base 0 = 1 + ((seed_base + 104729*0) mod 2147483646)
    # (Haskell `mod`, hence the non-negative residue); the show kernel
    # folds the decimal digits of 2^bits + seed; the checksum line is
    # maskResult (mix 0 result) with mix at Word64 width:
    # (1664525*0 + result + 1013904223) mod 2^64, masked to 31 bits.
    seed = 1 + seed_base % 2147483646
    result = sum(int(ch) for ch in str((1 << bits) + seed))
    checksum = (result + 1013904223) & 0x7FFFFFFF
    return f"{seed} {result}\nchecksum {checksum}\n".encode()


def _seg_text(seg):
    return "\n".join(seg)


def _push_int(seg, i):
    m = re.search(r"\biconst_(\d+)\b", seg[i])
    if m:
        return int(m.group(1))
    m = re.search(r"\b(?:bipush|sipush)\s+(-?\d+)", seg[i])
    if m:
        return int(m.group(1))
    m = re.search(r"\bldc(?:_w)?\s+#\d+\s*//\s*int\s+(-?\d+)", seg[i])
    return int(m.group(1)) if m else None


def _infos_targets(seg, marker):
    # The jump uses "this.infos[constant]" immediately before the
    # field store or call. Ignore unrelated array loads in the method.
    for i, line in enumerate(seg):
        if (i >= 3 and marker in line and "aaload" in seg[i - 1]
                and ("putfield" in line or "invokevirtual" in line)
                and "Field infos:" in seg[i - 3]):
            value = _push_int(seg, i - 2)
            if value is not None:
                yield value


def _knot(seg):
    return any(name in _seg_text(seg) for name in (
        "Pap.unsafeSharingEnv", "Pap.seal", "Apply.apply"))


def join_cycles(lines, *, canonical=False):
    segments = settled.SettledLoopTriadTest._segments(lines)
    methods = {}
    for seg in segments:
        m = re.search(r"\bb(\d+)(?:\$direct|\$sdirect)?\s*\(", seg[0])
        if m:
            methods.setdefault(int(m.group(1)), []).append(seg)

    def targets(seg):
        return set(_infos_targets(seg, "Fiber.next:"))

    def loops(worker, target):
        if _knot(worker) or "ByteArrayOps.indexWord" not in _seg_text(worker):
            return False
        if "$direct" not in _seg_text(worker):
            return False
        if target in targets(worker):
            return True
        for label in _infos_targets(worker, "Fiber.pushContinuation:"):
            for cont in methods.get(label, []):
                if (not _knot(cont) and "ByteArrayOps.writeWord" in _seg_text(cont)
                        and target in targets(cont)):
                    return True
        return False

    cycles = set()
    for entry in segments:
        text = _seg_text(entry)
        if ("ByteArrayOps.sizeof" not in text or _knot(entry)
                or "Fiber.w:" not in text or "Fiber.r:" not in text):
            continue
        if canonical and "ByteArrayOps.indexWord" not in text:
            continue
        if not any("putfield" in line and "Fiber.next" in line
                   and any("Fiber.fuel" in ln for ln in entry[i:i + 30])
                   for i, line in enumerate(entry)):
            continue
        for target in targets(entry):
            if any(worker is not entry and loops(worker, target)
                   for worker in methods.get(target, [])):
                cycles.add((entry[0], target))
    return cycles


def knot_methods(lines, *markers):
    return sum(all(marker in _seg_text(seg) for marker in (
        "Pap.unsafeSharingEnv", *markers))
        for seg in settled.SettledLoopTriadTest._segments(lines))


class ProductionRecursiveJoinTriadTest(InstalledCompilerFixture):
    def _compile(self, name, staged):
        land = self.workdir(name)
        for fname, data in staged:
            (land / fname).write_bytes(data)
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", f"-i{land}", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def _javap(self, jar, land, entry, dotted):
        clsdir = land / ("cls-" + dotted.replace(".", "_"))
        dest = clsdir / entry
        dest.parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            dest.write_bytes(z.read(entry))
        res = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m", "-J-XX:ActiveProcessorCount=2",
            "-J-XX:-UsePerfData", "-c", "-p", "-cp", str(clsdir), dotted,
        ])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return [ln.strip() for ln in res.stdout.decode().splitlines()]

    def _main_lines(self, jar, land):
        return self._javap(jar, land, "hs/main/Main.class", "hs.main.Main")

    def _check(self, name, src, expected_stdout):
        jar, land = self._compile(name, [("Main.hs", src.encode())])
        r = self.run_jar(jar)
        self.assertEqual((r.returncode, r.stdout, r.stderr),
                         (0, expected_stdout, b""))
        return jar, land

    def test_regression_recursive_worker_receives_captures(self):
        expected = f"{model_pack([10, 20, 30], 1)}\n".encode()
        jar, land = self._check("regression-recursive-join", REGRESSION,
                                expected)
        self._check_join(self._main_lines(jar, land))

    def _check_join(self, lines):
        self.assertTrue(join_cycles(lines))
        self.assertEqual(knot_methods(lines, "ByteArrayOps.sizeof"), 0)
        self.assertEqual(knot_methods(lines, "ByteArrayOps.indexWord", "Apply.apply"), 0)

    def test_positive_bounds_and_canonical_exact(self):
        expected = b"".join(
            f"{v}\n".encode() for v in (
                model_pack([1, 0, 5], 2), model_pack([5, 5, 5, 5], 1),
                model_pack([0], 1), 1))
        jar, land = self._check("positive-recursive-join", POSITIVE,
                                expected)
        self._check_join(self._main_lines(jar, land))
        cjar, cland = self._compile(
            "recursive-join-canonical",
            [("Main.hs", CANONICAL_MAIN.read_bytes()),
             ("BenchmarkHarness.hs", CANONICAL_HARNESS.read_bytes())])
        self.assertEqual((cland / "Main.hs").read_bytes(),
                         CANONICAL_MAIN.read_bytes())
        self.assertEqual((cland / "BenchmarkHarness.hs").read_bytes(),
                         CANONICAL_HARNESS.read_bytes())
        for bits, seed in ((64, 41), (128, 7)):
            r = self.run_jar(cjar, "--variant", "show", "--bits",
                             str(bits), "--seed", str(seed),
                             "--iterations", "1", "--warmup", "0")
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, canonical_output(bits, seed), b""))
        native = self._javap(
            cjar, cland,
            "hs/ghc-internal/GHC/Internal/Bignum/Backend/Native.class",
            "hs.ghc-internal.GHC.Internal.Bignum.Backend.Native")
        cycles = join_cycles(native, canonical=True)
        self.assertTrue(cycles)
        # Follow the actual loop targets. Under the old lowering a
        # continuation separates the borrow calculation and the write.
        targets = {target for _, target in cycles}
        fused = set()
        for seg in settled.SettledLoopTriadTest._segments(native):
            match = re.search(r"\bb(\d+)\$direct\(", seg[0])
            if match and int(match.group(1)) in targets:
                text = _seg_text(seg)
                if ("Fiber.pushContinuation:" not in text and
                        all(op in text for op in ("ByteArrayOps.indexWord",
                                                  "Long.compareUnsigned",
                                                  "ByteArrayOps.writeWord"))):
                    fused.add(int(match.group(1)))
        self.assertEqual(fused, targets, "carry still returns through a continuation")
        self.assertEqual(knot_methods(native, "ByteArrayOps.indexWord", "ByteArrayOps.sizeof"), 0)

    def test_negative_escaped_partial_worker_declines(self):
        expected = f"{model_pack([10, 20, 30], 1)}\n".encode()
        jar, land = self._check("negative-recursive-join", NEGATIVE,
                                expected)
        lines = self._main_lines(jar, land)
        self.assertEqual(len(join_cycles(lines)), 0)
        self.assertEqual(knot_methods(lines, "ByteArrayOps.indexWord", "ByteArrayOps.sizeof"), 0)


if __name__ == "__main__":
    unittest.main()
