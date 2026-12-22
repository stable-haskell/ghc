#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Counted ``BS.pack`` live installed-path triad (real bytestring payload).

A counted producer ``BS.pack [payloadByte seed i j | j <- [0..31]]``
(the per-record payload shape of the Suite bytestring-builder
record) packs through ``$wunsafePackLenBytes`` over a ``$wlenAcc``
count of the very list being packed.  The counted-pack lowering
may then skip the cons spine in the *caller's* class and stage
bytes directly through
``ghcjvm/rts/ByteArrayOps.writeWord8 (Lghcjvm/rts/ByteArray;JJ)V``.

Regression: on a compiler without that emitter the caller's
``hs/main/Main.class`` carries no such linkage (the ordinary
pack loop lives in the bytestring classes of the boot jar), so
every linkage assertion below fails there.  Positive (+): the
32-byte payload over many seeds including ``Int`` overflow, zero
records, the 256-byte direct pack, and a ``Builder`` record
stream (``word64LE``/``word32LE``/``byteString`` materialised to
a strict ``ByteString``) -- all byte-compared against native
pinned GHC on Temurin and GraalVM under ``-Xverify:all``, with a
Python ``int`` oracle for the payload rows (no fixed goldens).

Negative (-): an append spine, a live passthrough-indexed head
and a raising head link no counted emitter yet stay exact (the
raising head fails nonzero after its marker line, identically on
native and both JVMs); a 600-byte counted producer exceeds the
512 cap and links no emitter yet stays exact; a same-length
spoof of the ``writeWord8`` endpoint in ``Main.class`` is refused
by both JVMs (nonzero, empty stdout).

Requires the installed fixture environment of
``test_goal0037_two_products_live_triad`` plus
``GHC_JVM_BYTESTRING_BOOT_JAR``: an explicit path to a
bytestring-0.12.2.0-closure boot jar (real package, e.g. one
containing ``Data/ByteString.class``).  Skips when absent, like
the other installed tests; no path is hardcoded here.
"""
import os
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
BS_JAR_ENV = "GHC_JVM_BYTESTRING_BOOT_JAR"
NAME = b"writeWord8"
SPOOF = b"writeWord9"
LINK = ("Method ghcjvm/rts/ByteArrayOps.writeWord8:"
        "(Lghcjvm/rts/ByteArray;JJ)V")
MIN_INT, MAX_INT = -(2**63), 2**63 - 1

MAIN_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import qualified Data.ByteString as BS
import Data.List (foldl')
import Data.Word (Word8)
import System.Environment (getArgs)

payloadByte :: Int -> Int -> Int -> Word8
payloadByte seed i j = fromIntegral ((seed + i * 37 + j * 101) `mod` 251)

payload :: Int -> Int -> BS.ByteString
payload seed i = BS.pack [payloadByte seed i j | j <- [0 .. 31]]

sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

showBytes :: BS.ByteString -> String
showBytes = show . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("pack" : seeds : recordss : _) -> do
      let seed = read seeds :: Int
          records = read recordss :: Int
      putStrLn ("canary seed=" ++ show seed ++ " records=" ++ show records)
      mapM_ (\\i -> let p = payload seed i
                    in putStrLn ("rec " ++ show i
                                 ++ " len=" ++ show (BS.length p)
                                 ++ " sum=" ++ show (sumBytes p)
                                 ++ " bytes=" ++ showBytes p))
            [0 .. records - 1]
    ("pack256" : _) -> do
      let p = BS.pack [0 .. 255]
      putStrLn ("pack256 len=" ++ show (BS.length p)
                ++ " sum=" ++ show (sumBytes p))
    _ -> putStrLn "usage"
"""

NEG_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import qualified Data.ByteString as BS
import Data.List (foldl')
import Data.Word (Word8)
import System.Environment (getArgs)

payloadByte :: Int -> Int -> Int -> Word8
payloadByte seed i j = fromIntegral ((seed + i * 37 + j * 101) `mod` 251)

sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : seeds : _) -> do
      let seed = read seeds :: Int
      case mode of
        "append" -> do
          let p = BS.pack ([payloadByte seed 0 j | j <- [0 .. 31]] ++ [0])
          putStrLn ("append len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p)
                    ++ " bytes=" ++ show (BS.unpack p))
        "live" -> do
          let src = [payloadByte seed 0 j | j <- [0 .. 31]]
              p = BS.pack [src !! j | j <- [0 .. 31]]
          putStrLn ("live len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p)
                    ++ " bytes=" ++ show (BS.unpack p))
        "raise" -> do
          putStrLn "start"
          let p = BS.pack [if j == 5 then error "raise5"
                           else payloadByte seed 0 j | j <- [0 .. 31]]
          print (sumBytes p)
        _ -> putStrLn "usage"
    _ -> putStrLn "usage"
"""

OVER_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import qualified Data.ByteString as BS
import Data.List (foldl')
import Data.Word (Word8)
import System.Environment (getArgs)

payloadByte :: Int -> Int -> Int -> Word8
payloadByte seed i j = fromIntegral ((seed + i * 37 + j * 101) `mod` 251)

sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    (seeds : _) -> do
      let seed = read seeds :: Int
          p = BS.pack [payloadByte seed 0 j | j <- [0 .. 599]]
      putStrLn ("over len=" ++ show (BS.length p)
                ++ " sum=" ++ show (sumBytes p))
    _ -> putStrLn "usage"
"""

BUILDER_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits (shiftL, (.|.))
import Data.List (foldl')
import Data.Word (Word32, Word64, Word8)
import System.Environment (getArgs)

payloadByte :: Int -> Int -> Int -> Word8
payloadByte seed i j = fromIntegral ((seed + i * 37 + j * 101) `mod` 251)

encodeRecord :: Int -> Int -> BB.Builder
encodeRecord seed i =
  BB.word64LE wid <> BB.word32LE tag <> BB.byteString payload
  where
    wid = fromIntegral (seed + i * 1000003) :: Word64
    tag = fromIntegral ((seed + i) `mod` 65521) :: Word32
    payload = BS.pack [payloadByte seed i j | j <- [0 .. 31]]

sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    (seeds : recordss : _) -> do
      let seed = read seeds :: Int
          records = read recordss :: Int
          stream = BL.toStrict
            (BB.toLazyByteString
               (mconcat [encodeRecord seed i | i <- [0 .. records - 1]]))
          w0 = foldl' (\\acc k -> acc .|. fromIntegral (BS.index stream k)
                                   `shiftL` (8 * k)) 0 [0 .. 7 :: Int]
                 :: Word64
      putStrLn ("canary seed=" ++ show seed ++ " records=" ++ show records)
      putStrLn ("stream len=" ++ show (BS.length stream)
                ++ " sum=" ++ show (sumBytes stream)
                ++ " first16=" ++ show (take 16 (BS.unpack stream))
                ++ " w0=" ++ show w0)
    _ -> putStrLn "usage"
"""


def wrap64(n):
    return ((n + 2**63) % 2**64) - 2**63


def payload_bytes(seed, i, count=32):
    return [wrap64(seed + i * 37 + j * 101) % 251 for j in range(count)]


def hs_list(bs):
    return "[" + ",".join(str(b) for b in bs) + "]"


def pack_expected(seed, records):
    lines = [f"canary seed={seed} records={records}"]
    for i in range(records):
        bs = payload_bytes(seed, i)
        lines.append(f"rec {i} len=32 sum={sum(bs)} bytes={hs_list(bs)}")
    return ("\n".join(lines) + "\n").encode()


# (seed, records) for the counted 32-byte payload, incl. overflow.
PACK_ROWS = [
    (0, 0),
    (3, 1),
    (81, 2),
    (-5287, 3),
    (MAX_INT, 1),
    (MIN_INT, 2),
    (2**62, 1),
    (-1, 3),
]
# (seed, records) for the Builder stream (native-compared only).
BUILDER_ROWS = [(42, 2), (81, 3), (-5287, 1), (MAX_INT, 1)]


class CountedPackFixture(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        raw = os.environ.get(BS_JAR_ENV, "")
        if not raw:
            raise unittest.SkipTest(f"set {BS_JAR_ENV} to the "
                                    "bytestring-0.12.2.0-closure boot jar")
        cls.bs_jar = Path(raw)
        if not cls.bs_jar.is_file():
            raise unittest.SkipTest(f"missing {BS_JAR_ENV}: {cls.bs_jar}")
        try:
            with zipfile.ZipFile(cls.bs_jar) as z:
                names = z.namelist()
        except zipfile.BadZipFile:
            raise unittest.SkipTest(f"{BS_JAR_ENV} is not a jar: {cls.bs_jar}")
        if not any(n.endswith("Data/ByteString.class") for n in names):
            raise unittest.SkipTest(
                f"{BS_JAR_ENV} has no Data.ByteString class: {cls.bs_jar}")
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)
        cls._jars = {}

    def _jar(self, name, src):
        if name in self._jars:
            return self._jars[name]
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.bs_jar),
                "--entry", "main", "-package", "bytestring", "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        self._jars[name] = (land / "app.jar", land)
        return self._jars[name]

    def _main_lines(self, jar, land, tag="cls"):
        clsdir = land / tag
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(
                z.read("hs/main/Main.class"))
        res = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return [ln.strip() for ln in res.stdout.decode().splitlines()]

    def _assert_linkage(self, jar, land, present):
        lines = self._main_lines(jar, land, tag="cls" if present else "clsneg")
        found = any(LINK in ln for ln in lines)
        if present:
            self.assertTrue(found,
                            f"no counted-pack linkage {LINK!r} in Main")
        else:
            self.assertFalse(found,
                             f"counted-pack linkage {LINK!r} in Main")

    def _run_vm(self, java, jar, *args):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar), *args]
        return self.run_program(cmd)

    def _run_native(self, land, *args):
        native = land / "native_app"
        if not native.is_file():
            comp = subprocess.run(
                [str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
                cwd=land, timeout=300, capture_output=True,
                env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
            self.assertTrue(native.is_file())
        return self.run_program([str(native), *args])

    def _check_exact(self, land, jar, argv, want_stdout):
        want = (0, want_stdout, b"")
        for java in self.vms:
            r = self._run_vm(java, jar, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                             f"{argv}: {java}: {r.stderr[-1000:]!r}")
        r = self._run_native(land, *argv)
        self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                         f"{argv}: native")


class CountedPackLiveTriad(CountedPackFixture):
    def test_regression_counted_payload_linkage_and_oracle(self):
        # Failing-first without the counted-pack emitter: no
        # ByteArrayOps.writeWord8 linkage in the caller's Main.
        jar, land = self._jar("main", MAIN_SRC)
        self._assert_linkage(jar, land, present=True)
        for seed, records in PACK_ROWS:
            argv = ("pack", str(seed), str(records))
            self._check_exact(land, jar, argv, pack_expected(seed, records))

    def test_positive_pack256_and_builder_stream(self):
        jar, land = self._jar("main", MAIN_SRC)
        self._assert_linkage(jar, land, present=True)
        want256 = (b"pack256 len=256 sum="
                   + str(sum(range(256))).encode() + b"\n")
        self._check_exact(land, jar, ("pack256",), want256)
        bjar, bland = self._jar("builder", BUILDER_SRC)
        self._assert_linkage(bjar, bland, present=True)
        for seed, records in BUILDER_ROWS:
            argv = (str(seed), str(records))
            native = self._run_native(bland, *argv)
            self.assertEqual((native.returncode, native.stderr), (0, b""),
                             f"builder {argv}: native "
                             f"{native.stderr[-1000:]!r}")
            for java in self.vms:
                r = self._run_vm(java, bjar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr),
                                 (0, native.stdout, b""),
                                 f"builder {argv}: {java}")

    def test_negative_wrong_spine_live_and_raising_heads(self):
        jar, land = self._jar("neg", NEG_SRC)
        self._assert_linkage(jar, land, present=False)
        for mode in ("append", "live"):
            bs = payload_bytes(81, 0)
            if mode == "append":
                bs = bs + [0]
            want = (f"{mode} len={len(bs)} sum={sum(bs)} "
                    f"bytes={hs_list(bs)}\n").encode()
            self._check_exact(land, jar, (mode, "81"), want)
        native = self._run_native(land, "raise", "81")
        self.assertNotEqual(native.returncode, 0,
                            f"native raise ran: {native.stdout!r}")
        for java in self.vms:
            r = self._run_vm(java, jar, "raise", "81")
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: raising head ran: {r.stdout!r}")
            self.assertEqual(r.stdout, native.stdout,
                             f"raise stdout vs native: {java}")

    def test_negative_over_cap_counted_producer_declines(self):
        jar, land = self._jar("over", OVER_SRC)
        self._assert_linkage(jar, land, present=False)
        for seed in (3, MAX_INT, -5287):
            want = (f"over len=600 "
                    f"sum={sum(payload_bytes(seed, 0, 600))}\n").encode()
            self._check_exact(land, jar, (str(seed),), want)

    def test_negative_spoofed_endpoint_refused(self):
        jar, land = self._jar("main", MAIN_SRC)
        bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, \
                zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertIn(NAME, data)
                    data = data.replace(NAME, SPOOF)
                zout.writestr(item, data)
        for java in self.vms:
            r = self._run_vm(java, bad, "pack", "3", "1")
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"",
                             f"{java}: spoofed jar printed output")


if __name__ == "__main__":
    unittest.main()
