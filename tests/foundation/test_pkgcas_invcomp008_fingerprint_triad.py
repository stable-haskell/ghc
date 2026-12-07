# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 P0: INV-COMP-008 fingerprint inclusion.

``native-hs/mstg/PkgCasFormat.hs`` carries the CAS-schema half of the
INV-COMP-008 cache key (``pkgCasSchemaVersion`` / ``pkgCasSchemaTag`` /
``pkgCasKnownFlags``) and ``native-hs/mstg/PkgCasUnitLoader.hs`` stamps
that tag into every opened pack's ``UnitAbi`` (so ``resolveUnitPacks``
fails closed on any compiler/RTS/codegen/CAS-schema skew) and refuses
corrupt headers with unknown flag bits or a non-zero reserved target
byte at ``0x6F``.

Positive (+): a minimal valid unit built by ``PkgCasWriter.buildPkgCas``
opens via ``openUnitPack`` with the schema tag stamped into its ABI, a
pinned symbol resolves, and same-ABI packs resolve dependencies-first.

Negative (-): truncated prefixes, bad magic, bad version, unknown
header flag bits (with the auth digest repaired, so only the new
flags check can fire), a non-zero reserved target byte (auth
repaired), a total-size mismatch, and an ABI-skewed closure all fail
closed (``Left``) with zero crashes or hangs (hard timeout).

Regression: identical inputs build byte-identical packs, two opens of
those bytes carry equal ``UnitAbi`` values (including the schema tag),
and resolution order is stable across permuted input order.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PKG_CAS = ROOT / "native-hs" / "mstg"
LOADER = PKG_CAS / "PkgCasUnitLoader.hs"
FORMAT = PKG_CAS / "PkgCasFormat.hs"

PROBE_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.Word (Word8)
import PkgCasFormat
import PkgCasHash (sha256, toHexLower)
import PkgCasUnitLoader
import PkgCasWriter (buildPkgCas)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

mkHash :: String -> B.ByteString
mkHash = sha256 . utf8Encode

mkUnit :: String -> PkgCasUnit
mkUnit uid =
  PkgCasUnit
    { puUnitId = uid
    , puWireHash = mkHash "wire:jstg-2.2"
    , puCallHash = mkHash "call:v1"
    , puRtsHash = mkHash "rts:0.4"
    , puIfaceHash = mkHash ("iface:" ++ uid)
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = [ModuleSpec "mini" "Lib" 1 0 0]
    , puSccs =
        [ SccSpec "mini" "Lib" "f" NsValue KindValue 1 False
            0 0 0 1 0 0 [] [] 0 []
            (utf8Encode "type:f") (utf8Encode "bcore:f")
            (mkHash "sem:f") (mkHash "mstg:f") Nothing
        ]
    , puReexports = []
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }

patchByte :: B.ByteString -> Int -> Word8 -> B.ByteString
patchByte bytes off val =
  B.take off bytes `B.append` B.singleton val `B.append` B.drop (off + 1) bytes

patchU16 :: B.ByteString -> Int -> Int -> B.ByteString
patchU16 bytes off val =
  B.take off bytes
    `B.append` B.pack [fromIntegral val, fromIntegral (val `div` 256)]
    `B.append` B.drop (off + 2) bytes

-- | Recompute the header+TOC digest over patched bytes so the auth
-- prefix agrees again; the only remaining defect is the patched
-- field itself. Returns the original bytes when the header does
-- not decode (caller treats that as an environment failure, not
-- a refusal verdict).
repairAuth :: B.ByteString -> B.ByteString
repairAuth bytes = case getU32le bytes 0x78 of
  Left _ -> bytes
  Right _ -> case getU32le bytes 0x7C of
    Left _ -> bytes
    Right tl ->
      let hdr = B.take 128 bytes
          tocLen = fromIntegral tl :: Int
          tocRaw = B.take tocLen (B.drop 192 bytes)
          want = 128 + 64 + tocLen
       in if B.length bytes < want
            then bytes
            else
              let fresh = sha256 (hdr `B.append` tocRaw)
                  tail32 = B.take 32 (B.drop 160 bytes)
               in B.take 128 bytes `B.append` fresh `B.append` tail32
                    `B.append` B.drop 192 bytes

expectRefused :: String -> Either PkgCasError a -> IO ()
expectRefused label result = case result of
  Left err -> putStrLn ("minus: " ++ label ++ "=refused (" ++ pceReason err ++ ")")
  Right _ -> do
    hPutStrLn stderr ("ACCEPTED (must refuse): " ++ label)
    putStrLn ("minus: " ++ label ++ "=ACCEPTED")
    exitFailure

main :: IO ()
main = do
  good <- case buildPkgCas (mkUnit "mini-1.0.0") of
    Left err -> do
      hPutStrLn stderr ("build failed: " ++ show err)
      exitFailure
    Right (bytes, _) -> return bytes
  -- Plus leg: open, schema stamp, lookup, resolve.
  pack <- case openUnitPack good of
    Left err -> do
      hPutStrLn stderr ("plus open failed: " ++ show err)
      exitFailure
    Right pack -> return pack
  if abiCasSchema (upAbi pack) == pkgCasSchemaTag
    then putStrLn "plus: schema-stamped"
    else do
      hPutStrLn stderr "plus: schema tag missing from UnitAbi"
      exitFailure
  case lookupUnitSymbol pack "mini" "Lib" "f" NsValue of
    Right (Just _) -> putStrLn "plus: lookup-hit"
    other -> do
      hPutStrLn stderr ("plus lookup failed: " ++ show other)
      exitFailure
  pack2 <- case buildPkgCas (mkUnit "mini-2.0.0") of
    Left err -> do
      hPutStrLn stderr ("build2 failed: " ++ show err)
      exitFailure
    Right (bytes2, _) -> case openUnitPack bytes2 of
      Left err2 -> do
        hPutStrLn stderr ("plus open2 failed: " ++ show err2)
        exitFailure
      Right p -> return p
  case resolveUnitPacks [pack, pack2] of
    Right ordered ->
      if map upUnitId ordered == ["mini-1.0.0", "mini-2.0.0"]
        then putStrLn "plus: resolve-ok"
        else do
          hPutStrLn stderr "plus: unexpected resolve order"
          exitFailure
    Left err -> do
      hPutStrLn stderr ("plus resolve failed: " ++ show err)
      exitFailure
  -- Minus leg: every corruption fails closed.
  let total = B.length good
  expectRefused "magic" (openUnitPack (patchByte good 0 0))
  expectRefused "version" (openUnitPack (patchU16 good 8 999))
  mapM_
    (\n -> expectRefused ("trunc" ++ show n) (openUnitPack (B.take n good)))
    [0, 1, 64, 127, 128, 191, 192, 193, total - 1]
  expectRefused "flags-reserved" (openUnitPack (repairAuth (patchU16 good 10 0x8000)))
  expectRefused "target-reserved" (openUnitPack (repairAuth (patchByte good 111 1)))
  expectRefused "total-mismatch" (openUnitPack (patchByte good 112 7))
  skewed <- case buildPkgCas ((mkUnit "mini-3.0.0") { puWireHash = mkHash "wire:other" }) of
    Left err -> do
      hPutStrLn stderr ("skew build failed: " ++ show err)
      exitFailure
    Right (bytes3, _) -> case openUnitPack bytes3 of
      Left err3 -> do
        hPutStrLn stderr ("skew open failed: " ++ show err3)
        exitFailure
      Right p -> return p
  expectRefused "abi-skew" (resolveUnitPacks [pack, skewed])
  putStrLn "minus: all-refused"
  -- Regression leg: byte identity, ABI equality, order stability.
  goodAgain <- case buildPkgCas (mkUnit "mini-1.0.0") of
    Left err -> do
      hPutStrLn stderr ("rebuild failed: " ++ show err)
      exitFailure
    Right (bytes, _) -> return bytes
  if good == goodAgain
    then putStrLn "regression: identical=True"
    else do
      hPutStrLn stderr "regression: rebuild differs"
      exitFailure
  packAgain <- case openUnitPack goodAgain of
    Left err -> do
      hPutStrLn stderr ("reopen failed: " ++ show err)
      exitFailure
    Right p -> return p
  if upAbi pack == upAbi packAgain
    then putStrLn "regression: schema-equal=True"
    else do
      hPutStrLn stderr "regression: ABI differs across identical bytes"
      exitFailure
  orderFwd <- case resolveUnitPacks [pack, pack2] of
    Left err -> do
      hPutStrLn stderr ("regression resolve fwd: " ++ show err)
      exitFailure
    Right o -> return (map upUnitId o)
  orderRev <- case resolveUnitPacks [pack2, pack] of
    Left err -> do
      hPutStrLn stderr ("regression resolve rev: " ++ show err)
      exitFailure
    Right o -> return (map upUnitId o)
  if orderFwd == orderRev
    then putStrLn "regression: order-stable=True"
    else do
      hPutStrLn stderr "regression: order depends on input order"
      exitFailure
  putStrLn ("regression: digest=" ++ toHexLower (sha256 good))
"""


def _ghc() -> str | None:
    return shutil.which("ghc")


def _compile_probe(out_dir: Path, main_hs: Path, exe: Path) -> subprocess.CompletedProcess[str]:
    ghc = _ghc()
    assert ghc is not None
    out_dir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [
            ghc, "--make", "-Wall", "-Werror",
            "-inative-hs/mstg",
            str(main_hs),
            "-odir", str(out_dir),
            "-hidir", str(out_dir),
            "-o", str(exe),
            *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
        ],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=600,
    )


class FingerprintSourcesTest(unittest.TestCase):
    """Structural contract: schema tag, flag mask, ABI binding, refusals."""

    def test_format_exports_schema_key(self) -> None:
        text = FORMAT.read_text(encoding="utf-8")
        for symbol in (
            "pkgCasSchemaVersion",
            "pkgCasSchemaTag",
            "pkgCasKnownFlags",
            "Note [PkgCas INV-COMP-008 Fingerprint Inclusion]",
        ):
            self.assertIn(symbol, text)

    def test_loader_binds_schema_and_refuses_corrupt_header(self) -> None:
        text = LOADER.read_text(encoding="utf-8")
        self.assertIn("abiCasSchema", text)
        self.assertIn("pkgCasSchemaTag", text)
        self.assertIn("pkgCasKnownFlags", text)
        self.assertIn("unknown header flag bits", text)
        self.assertIn("non-zero target reserved byte", text)
        for forbidden in ("head ", "tail ", "fromJust", " !! ", "read "):
            self.assertFalse(
                any(
                    line.lstrip().startswith("import ")
                    and forbidden.strip() in line
                    for line in text.splitlines()
                ),
                "loader must not grow partial imports",
            )

    def test_no_partial_indexing_operators(self) -> None:
        for path in (LOADER, FORMAT):
            for line in path.read_text(encoding="utf-8").splitlines():
                stripped = line.split("--")[0]
                self.assertNotIn("fromJust", stripped)
                if "!!" in stripped:
                    self.assertIn("0x", stripped, "unexpected !! in %s" % path.name)


class FingerprintProbeCompileTest(unittest.TestCase):
    """The probe (and therefore both touched modules) builds -Wall -Werror."""

    def test_compiles_wall_werror(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: probe compile deferred")
        with tempfile.TemporaryDirectory(prefix="pkgcas-008-build-") as tmp:
            main_hs = Path(tmp) / "Main008.hs"
            main_hs.write_text(PROBE_HS, encoding="utf-8")
            proc = _compile_probe(Path(tmp) / "obj", main_hs, Path(tmp) / "probe008")
            self.assertEqual(
                proc.returncode, 0,
                "ghc --make -Wall -Werror failed:\n%s\n%s" % (proc.stdout, proc.stderr),
            )
            leftovers = [p for p in PKG_CAS.iterdir() if p.suffix in (".o", ".hi")]
            self.assertEqual(leftovers, [])


class FingerprintProbeRunTest(unittest.TestCase):
    """Live + / - / regression legs through the real loader and writer."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: probe run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-008-run-")
        main_hs = Path(cls._tmp.name) / "Main008.hs"
        main_hs.write_text(PROBE_HS, encoding="utf-8")
        proc = _compile_probe(
            Path(cls._tmp.name) / "obj", main_hs, Path(cls._tmp.name) / "probe008"
        )
        assert proc.returncode == 0, proc.stderr[-4000:]
        cls._exe = Path(cls._tmp.name) / "probe008"

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run(self) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self._exe)],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=300,
        )

    def test_plus_leg_schema_stamped(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("plus: schema-stamped", proc.stdout)
        self.assertIn("plus: lookup-hit", proc.stdout)
        self.assertIn("plus: resolve-ok", proc.stdout)

    def test_minus_leg_all_refused(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        for label in (
            "magic=refused",
            "version=refused",
            "flags-reserved=refused",
            "target-reserved=refused",
            "total-mismatch=refused",
            "abi-skew=refused",
        ):
            self.assertIn("minus: " + label, proc.stdout)
        self.assertIn("minus: all-refused", proc.stdout)

    def test_regression_leg_stable(self) -> None:
        first = self._run()
        second = self._run()
        self.assertEqual(first.returncode, 0, first.stderr[-4000:])
        self.assertEqual(second.returncode, 0, second.stderr[-4000:])
        for marker in (
            "regression: identical=True",
            "regression: schema-equal=True",
            "regression: order-stable=True",
        ):
            self.assertIn(marker, first.stdout)

        def _digest(out: str) -> str:
            for line in out.splitlines():
                if line.startswith("regression: digest="):
                    return line
            raise AssertionError("missing digest marker")

        self.assertEqual(_digest(first.stdout), _digest(second.stdout))


if __name__ == "__main__":
    unittest.main()
