# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified .pkg-cas unit loading + -dynamic-too epoch GC (w190-12).

``native-hs/mstg/PkgCasUnitLoader.hs`` binds every opened pack's
``UnitAbi`` to the full INV-COMP-008 epoch (wire/call/rts digests,
backend/bits/purity codes, CAS-schema tag) and ``resolveUnitPacks``
fails closed with an attributed ``epoch drift: <field>`` diagnostic on
any single-component drift -- a deterministic cache miss, never a
stale-artefact reuse. ``PkgCasDynamicTooCheck.hs`` proves the three
``-dynamic-too`` way views still share one canonical interface hash
across an epoch boundary, and ``PkgCasP1CutoverCheck.hs`` proves the
full six-component buildable epoch matrix (plus the schema tag via
``epochMismatch``) misses deterministically.

Positive (+): a minimal unit opens with the schema tag stamped, a
pinned symbol resolves, same-epoch packs resolve dependencies-first,
and all three way views share the canonical interface hash.

Negative (-): wire/call/rts/backend/bits/purity drift each fail closed
at resolution with the attributed field, the schema tag names
``cas-schema`` via ``epochMismatch``, an unknown way tag and a
corrupt WAY table fail closed, and truncated/magic-corrupt bytes refuse.

Regression: identical inputs build byte-identical packs, two opens
carry equal ``UnitAbi`` values (including the schema tag), resolution
order is stable across permuted input order, and the digest is stable
across runs.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PKG_CAS = ROOT / "native-hs" / "mstg"
LOADER = PKG_CAS / "PkgCasUnitLoader.hs"
DT_CHECK = PKG_CAS / "PkgCasDynamicTooCheck.hs"
P1_CHECK = PKG_CAS / "PkgCasP1CutoverCheck.hs"

PROBE_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.List (isInfixOf)
import Data.Word (Word8, Word32, Word64)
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
            (mkHash ("sem:f:" ++ uid)) (mkHash ("mstg:f:" ++ uid)) Nothing
        ]
    , puReexports = []
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }

expectRefused :: String -> Either PkgCasError a -> IO ()
expectRefused label result = case result of
  Left err -> putStrLn ("minus: " ++ label ++ "=refused (" ++ pceReason err ++ ")")
  Right _ -> do
    hPutStrLn stderr ("ACCEPTED (must refuse): " ++ label)
    putStrLn ("minus: " ++ label ++ "=ACCEPTED")
    exitFailure

expectDrift :: String -> UnitPack -> UnitPack -> IO ()
expectDrift field good bad = do
  if epochMismatch (upAbi good) (upAbi bad) /= Just field
    then do
      hPutStrLn stderr ("drift misnamed: " ++ field)
      exitFailure
    else case resolveUnitPacks [good, bad] of
      Left err ->
        if ("epoch drift: " ++ field) `isInfixOf` pceReason err
          then putStrLn ("minus: epoch-" ++ field ++ "=refused")
          else do
            hPutStrLn stderr ("drift misattributed: " ++ pceReason err)
            exitFailure
      Right _ -> do
        hPutStrLn stderr ("drift unexpectedly resolved: " ++ field)
        exitFailure

patchBytes :: B.ByteString -> Word64 -> B.ByteString -> B.ByteString
patchBytes bytes off newBytes =
  let o = fromIntegral off :: Int
      n = B.length newBytes
   in B.take o bytes `B.append` newBytes `B.append` B.drop (o + n) bytes

findTocIndex :: B.ByteString -> Word32 -> Either PkgCasError Int
findTocIndex bytes tag = do
  sc32 <- getU32le bytes 0x78
  go (fromIntegral sc32) 0
  where
    go sc i
      | i >= sc = Left (pkgCasCorrupt "w190-toc" 0 0 "section entry missing")
      | otherwise = do
          t <- getU32le bytes (tocBase + fromIntegral i * tocEntrySize)
          if t == tag then Right i else go sc (i + 1)

resignWayPatch :: B.ByteString -> Word64 -> Word64 -> Word64 -> B.ByteString -> Either PkgCasError B.ByteString
resignWayPatch bytes wayOff wayLen relOff newBytes = do
  idx <- findTocIndex bytes tagWAY
  tocLen <- getU32le bytes 0x7C
  let patched = patchBytes bytes (wayOff + relOff) newBytes
  checkRange "w190-patch" (fromIntegral (B.length patched)) wayOff wayLen
  let secBody = B.take (fromIntegral wayLen) (B.drop (fromIntegral wayOff) patched)
      toc = B.take (fromIntegral tocLen) (B.drop (fromIntegral tocBase) patched)
      tocFixed = patchBytes toc (fromIntegral idx * tocEntrySize + 32) (sha256 secBody)
      hdr = B.take (fromIntegral headerSize) patched
      authOld = B.take (fromIntegral authSize) (B.drop (fromIntegral headerSize) patched)
      authFixed = sha256 (hdr `B.append` tocFixed) `B.append` B.drop 32 authOld
      rest = B.drop (fromIntegral (headerSize + authSize) + fromIntegral tocLen) patched
  return (hdr `B.append` authFixed `B.append` tocFixed `B.append` rest)

patchByte :: B.ByteString -> Int -> Word8 -> B.ByteString
patchByte bytes off val =
  B.take off bytes `B.append` B.singleton val `B.append` B.drop (off + 1) bytes

main :: IO ()
main = do
  good <- case buildPkgCas (mkUnit "mini-1.0.0") of
    Left err -> do
      hPutStrLn stderr ("build failed: " ++ show err)
      exitFailure
    Right (bytes, _) -> return bytes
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
  case (resolveWayView pack WayNormal, resolveWayView pack WayDyn, resolveWayView pack WayProf) of
    (Right normal, Right dyn, Right prof) ->
      if wvIface normal == upIface pack && wvIface dyn == upIface pack && wvIface prof == upIface pack
        then putStrLn "plus: way-iface-shared"
        else do
          hPutStrLn stderr "plus: way views disagree on interface hash"
          exitFailure
    _ -> do
      hPutStrLn stderr "plus: way view resolution failed"
      exitFailure
  -- Minus leg: every epoch drift is a deterministic miss, never reuse.
  withSkewed "wire" (\u -> u { puWireHash = mkHash "wire:other" }) pack expectDrift
  withSkewed "call" (\u -> u { puCallHash = mkHash "call:other" }) pack expectDrift
  withSkewed "rts" (\u -> u { puRtsHash = mkHash "rts:other" }) pack expectDrift
  withSkewed "backend" (\u -> u { puBackend = 2 }) pack expectDrift
  withSkewed "bits" (\u -> u { puBits = 4 }) pack expectDrift
  withSkewed "purity" (\u -> u { puPurity = 2 }) pack expectDrift
  if epochMismatch (upAbi pack) ((upAbi pack) { abiCasSchema = mkHash "pkg-cas-schema:other" }) == Just "cas-schema"
    then putStrLn "minus: epoch-cas-schema=refused"
    else do
      hPutStrLn stderr "minus: schema drift misnamed"
      exitFailure
  expectRefused "magic" (openUnitPack (patchByte good 0 0))
  expectRefused "trunc" (openUnitPack (B.take 0 good))
  case resolveWayViewByCode pack 9 of
    Left _ -> putStrLn "minus: badway=refused"
    Right _ -> do
      hPutStrLn stderr "minus: unknown way tag accepted"
      exitFailure
  let (wayOff, wayLen) = unitWayRange pack
  case resignWayPatch good wayOff wayLen 16 (renderBuilder (putU32le 0)) of
    Left err -> do
      hPutStrLn stderr ("minus corrupt patch failed: " ++ show err)
      exitFailure
    Right bad -> case openUnitPack bad of
      Left err
        | pceSection err == "mem-WAY" -> putStrLn "minus: corrupt-way=refused"
        | otherwise -> do
            hPutStrLn stderr ("minus: corrupt way misattributed: " ++ show err)
            exitFailure
      Right _ -> do
        hPutStrLn stderr "minus: corrupt way table accepted"
        exitFailure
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

withSkewed :: String -> (PkgCasUnit -> PkgCasUnit) -> UnitPack -> (String -> UnitPack -> UnitPack -> IO ()) -> IO ()
withSkewed field skew good k =
  let unit = (skew (mkUnit "skew-epoch")) { puUnitId = "skew-" ++ field }
   in case buildPkgCas unit of
        Left err -> do
          hPutStrLn stderr ("skew build failed: " ++ field ++ " " ++ show err)
          exitFailure
        Right (badBytes, _) -> case openUnitPack badBytes of
          Left err -> do
            hPutStrLn stderr ("skew open failed: " ++ field ++ " " ++ show err)
            exitFailure
          Right bad -> k field good bad
"""


def _ghc() -> str | None:
    import re as _re

    try:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
    except OSError:
        text = ""
    match = _re.search(r"^PINNED_GHC\s*\?=\s*(\S+)", text, _re.M)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


def _compile_probe(out_dir: Path, main_hs: Path, exe: Path) -> subprocess.CompletedProcess[str]:
    ghc = _ghc()
    assert ghc is not None
    out_dir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [
            ghc, "--make", "-Wall", "-Werror",
            "-inative-hs/mstg",
            *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
            str(main_hs),
            "-odir", str(out_dir),
            "-hidir", str(out_dir),
            "-o", str(exe),
        ],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=600,
    )


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in (LOADER, DT_CHECK, P1_CHECK):
            self.assertTrue(path.is_file(), "missing owned file: " + str(path))


class EpochRegressionTokens(unittest.TestCase):
    def test_loader_epoch_note_and_api(self) -> None:
        text = LOADER.read_text(encoding="utf-8")
        for token in (
            "Note [PkgCas Epoch Drift Cache Miss]",
            "sameEpoch",
            "epochMismatch",
            "epoch drift: ",
            "import qualified Data.List (foldl')",
            "Data.List.foldl'",
        ):
            self.assertIn(token, text, "regression leg missing: " + token)

    def test_loader_kahn_fold_is_strict(self) -> None:
        text = LOADER.read_text(encoding="utf-8")
        self.assertNotIn("= foldl dec", text, "Kahn indegree fold must be strict foldl'")
        self.assertIn("Data.List.foldl' dec", text)

    def test_checks_carry_epoch_legs(self) -> None:
        dt = DT_CHECK.read_text(encoding="utf-8")
        p1 = P1_CHECK.read_text(encoding="utf-8")
        for token in ("epochLeg", "dt-epoch: drift=refused shared-iface=1"):
            self.assertIn(token, dt, "dynamic-too epoch leg missing: " + token)
        for token in (
            "epochVariants",
            "epochLeg",
            "p1-epoch: wire=refused call=refused rts=refused backend=refused bits=refused purity=refused schema=refused",
        ):
            self.assertIn(token, p1, "cutover epoch leg missing: " + token)


class EpochPositiveLegs(unittest.TestCase):
    def test_same_epoch_resolves_and_ways_share_iface(self) -> None:
        text = LOADER.read_text(encoding="utf-8")
        self.assertIn("sameEpoch", text)
        self.assertIn("resolveUnitPacks", text)
        self.assertIn("resolveWayView", text)
        self.assertIn("wvIface", text)

    def test_no_partial_indexing_operators(self) -> None:
        for path in (LOADER, DT_CHECK, P1_CHECK):
            for line in path.read_text(encoding="utf-8").splitlines():
                stripped = line.split("--")[0]
                self.assertNotIn("fromJust", stripped, "partial in " + path.name)
                if "!!" in stripped:
                    self.assertIn("0x", stripped, "unexpected !! in " + path.name)


class EpochNegativeLegs(unittest.TestCase):
    def test_attributed_epoch_refusal(self) -> None:
        text = LOADER.read_text(encoding="utf-8")
        self.assertIn('"epoch drift: "', text)
        self.assertIn('"mem-resolve"', text)

    def test_way_projection_refusals(self) -> None:
        text = LOADER.read_text(encoding="utf-8")
        for token in ("unknown way tag", "way not projected", '"mem-WAY"'):
            self.assertIn(token, text, "negative (-) leg missing: " + token)


class LiveGhcTriad(unittest.TestCase):
    """Compile the probe -Wall -Werror and run the + / - / regression legs."""

    def test_wall_werror_clean(self) -> None:
        if _ghc() is None:
            self.skipTest("no pinned GHC on PATH: strict compile deferred")
        with tempfile.TemporaryDirectory(prefix="w190-12-build-") as tmp:
            main_hs = Path(tmp) / "MainW190.hs"
            main_hs.write_text(PROBE_HS, encoding="utf-8")
            proc = _compile_probe(Path(tmp) / "obj", main_hs, Path(tmp) / "probe190")
            self.assertEqual(
                proc.returncode, 0,
                "ghc --make -Wall -Werror failed:\n%s\n%s" % (proc.stdout, proc.stderr),
            )
            leftovers = [p for p in PKG_CAS.iterdir() if p.suffix in (".o", ".hi")]
            self.assertEqual(leftovers, [])

    def test_probe_triad_markers(self) -> None:
        if _ghc() is None:
            self.skipTest("no pinned GHC on PATH: live probe deferred")
        with tempfile.TemporaryDirectory(prefix="w190-12-run-") as tmp:
            main_hs = Path(tmp) / "MainW190.hs"
            main_hs.write_text(PROBE_HS, encoding="utf-8")
            build = _compile_probe(Path(tmp) / "obj", main_hs, Path(tmp) / "probe190")
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            exe = Path(tmp) / "probe190"
            first = subprocess.run(
                [str(exe)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300,
            )
            second = subprocess.run(
                [str(exe)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300,
            )
            self.assertEqual(first.returncode, 0, first.stderr[-4000:])
            self.assertEqual(second.returncode, 0, second.stderr[-4000:])
            for marker in (
                "plus: schema-stamped",
                "plus: lookup-hit",
                "plus: resolve-ok",
                "plus: way-iface-shared",
                "minus: epoch-wire=refused",
                "minus: epoch-call=refused",
                "minus: epoch-rts=refused",
                "minus: epoch-backend=refused",
                "minus: epoch-bits=refused",
                "minus: epoch-purity=refused",
                "minus: epoch-cas-schema=refused",
                "minus: badway=refused",
                "minus: corrupt-way=refused",
                "minus: all-refused",
                "regression: identical=True",
                "regression: schema-equal=True",
                "regression: order-stable=True",
            ):
                self.assertIn(marker, first.stdout, "probe marker missing: " + marker)

            def _digest(out: str) -> str:
                for line in out.splitlines():
                    if line.startswith("regression: digest="):
                        return line
                raise AssertionError("missing digest marker")

            self.assertEqual(_digest(first.stdout), _digest(second.stdout))


if __name__ == "__main__":
    unittest.main()

