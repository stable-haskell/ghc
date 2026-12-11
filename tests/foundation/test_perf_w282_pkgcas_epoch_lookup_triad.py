# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w282, Phase-2 perf): INV-COMP-008 epoch precheck.
``epochOfPackBytes``/``checkEpochsAgree`` run only the shared 128 B header
parse, so multi-unit loads refuse epoch drift before hashing sections or
deserialising string/slot indexes; stacked winners are Set-backed (was
quadratic). Writer renders the fingerprint prefix once per batch
(``casSourceKeyWithFpBytes``) and store/load reuse the derived key; keys
stay byte-identical. Plus: header epoch == opened ABI, agreeing batches,
prefix/DAG keys equal the unshared forms, stacked shadowing. Minus:
drift, truncation, bad magic, ABI skew fail closed. Regression:
byte-identical rebuilds and stable epochs/plan keys across runs.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
LOADER, WRITER = MSTG / "PkgCasUnitLoader.hs", MSTG / "PkgCasWriter.hs"
PROBE_HS = r"""module Main (main) where
import qualified Data.ByteString as B
import Data.List (find)
import PkgCasFormat
import PkgCasHash (sha256, toHexLower)
import PkgCasUnitLoader
import PkgCasWriter
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
mkHash :: String -> B.ByteString
mkHash = sha256 . utf8Encode
mkUnit :: String -> PkgCasUnit
mkUnit uid = PkgCasUnit { puUnitId = uid, puWireHash = mkHash "wire:v1"
  , puCallHash = mkHash "call:v1", puRtsHash = mkHash "rts:0.4"
  , puIfaceHash = mkHash ("iface:" ++ uid), puBackend = 1, puBits = 8
  , puPurity = 1, puPureProfile = False, puIndefinite = False
  , puModules = [ModuleSpec "mini" "Lib" 1 0 0]
  , puSccs = [SccSpec "mini" "Lib" "f" NsValue KindValue 1 False
      0 0 0 1 0 0 [] [] 0 [] (utf8Encode "type:f") (utf8Encode "bcore:f")
      (mkHash "sem:f") (mkHash "mstg:f") Nothing]
  , puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
die :: String -> IO b
die msg = do hPutStrLn stderr msg; exitFailure
must :: Show e => String -> Either e a -> IO a
must label r = case r of
  Left e -> die (label ++ " failed: " ++ show e)
  Right v -> return v
refused :: String -> Either PkgCasError a -> IO ()
refused label r = case r of
  Left e -> putStrLn ("minus: " ++ label ++ "=refused (" ++ pceReason e ++ ")")
  Right _ -> die ("ACCEPTED (must refuse): " ++ label)
main :: IO ()
main = do
  b1 <- must "build1" (fst <$> buildPkgCas (mkUnit "mini-1"))
  b2 <- must "build2" (fst <$> buildPkgCas (mkUnit "mini-2"))
  bS <- must "buildS" (fst <$> buildPkgCas ((mkUnit "mini-3") { puWireHash = mkHash "wire:other" }))
  b1d <- must "build1d" (fst <$> buildPkgCas ((mkUnit "mini-1") { puIfaceHash = mkHash "iface:dup" }))
  p1 <- must "open1" (openUnitPack b1)
  p2 <- must "open2" (openUnitPack b2)
  p1d <- must "open1d" (openUnitPack b1d)
  pS <- must "openS" (openUnitPack bS)
  e1 <- must "epoch1" (epochOfPackBytes b1)
  if e1 == upAbi p1 then putStrLn "plus: epoch-eq-abi" else die "plus: header epoch != opened ABI"
  must "agree" (checkEpochsAgree [b1, b2]); putStrLn "plus: agree-ok"
  let fp = mkCasFingerprint "ghc-9.14" "rts-0.4" "jvm-frame"
  if casSourceKeyWithFpBytes (casFingerprintBytes fp) "U" (utf8Encode "src") [mkHash "d"]
       == casSourceKey fp "U" (utf8Encode "src") [mkHash "d"]
    then putStrLn "plus: prefix-key-eq" else die "plus: prefix-shared key differs"
  plans <- must "plan" (planCasDag fp "jvm-jar" [CasDagSpec "A" (utf8Encode "a") [], CasDagSpec "B" (utf8Encode "b") ["A"]])
  let keyOf u = cdpKey <$> find (\p -> cdpUnitId p == u) plans
  case (keyOf "A", keyOf "B") of
    (Just ka, Just kb) | kb == casTargetKey fp "jvm-jar" "B" (utf8Encode "b") [ka] ->
          putStrLn "plus: dag-key-eq"
    _ -> die "plus: dag key != casTargetKey"
  stacked <- must "stacked" (resolveStackedUnitPacks [[p1], [p1d, p2]])
  let okStacked = case stacked of
        (s : _) -> map upUnitId stacked == ["mini-1", "mini-2"] && upIface s == upIface p1
        [] -> False
  if okStacked then putStrLn "plus: stacked-shadow-ok" else die "plus: stacked winners wrong"
  refused "epoch-drift" (checkEpochsAgree [b1, bS])
  refused "truncated" (epochOfPackBytes (B.take 64 b1))
  refused "bad-magic" (epochOfPackBytes (B.cons 0 (B.drop 1 b1)))
  refused "abi-skew" (resolveUnitPacks [p1, pS])
  putStrLn "minus: all-refused"
  b1' <- must "rebuild" (fst <$> buildPkgCas (mkUnit "mini-1"))
  e1' <- must "epoch1'" (epochOfPackBytes b1')
  plans' <- must "replan" (planCasDag fp "jvm-jar" [CasDagSpec "A" (utf8Encode "a") [], CasDagSpec "B" (utf8Encode "b") ["A"]])
  if b1 == b1' && e1 == e1' && map cdpKey plans == map cdpKey plans'
    then putStrLn "regression: stable=True" else die "regression: unstable output"
  putStrLn ("regression: digest=" ++ toHexLower (sha256 b1))
"""
def _compile(tmp: Path) -> subprocess.CompletedProcess[str]:
    main_hs = tmp / "MainW282.hs"; main_hs.write_text(PROBE_HS, encoding="utf-8")
    return subprocess.run([shutil.which("ghc"), "--make", "-O1", "-Wall", "-Werror",
        "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
        "-inative-hs/mstg", str(main_hs), "-odir", str(tmp / "o"), "-hidir", str(tmp / "o"),
        "-o", str(tmp / "probe"), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, timeout=600)
class SourceContractTest(unittest.TestCase):
    def test_loader_epoch_precheck_and_set_winners(self) -> None:
        t = LOADER.read_text(encoding="utf-8")
        for s in ("parseMemHeader", "epochOfPackBytes", "checkEpochsAgree",
                  "Note [PkgCas Header Epoch Precheck]", "Set.notMember"):
            self.assertIn(s, t)
        self.assertNotIn("`notElem`", t); self.assertIn("mhAbi <$> parseMemHeader bytes", t)
    def test_writer_prefix_shared_once_per_batch(self) -> None:
        t = WRITER.read_text(encoding="utf-8")
        for s in ("casSourceKeyWithFpBytes", "casFingerprintBytes tfp",
                  "renderMetaDag fp unitId bmstg hi key depKeys"):
            self.assertIn(s, t)
        self.assertNotIn("casKeyHex (casSourceKey", t)
        self.assertNotIn("renderMetaDag fp unitId bmstg hi (casSourceKey", t)
    def test_triad_size_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
class ProbeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("ghc") is None: raise unittest.SkipTest("no ghc on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w282-")
        proc = _compile(Path(cls._tmp.name))
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-4000:]
        cls._exe = Path(cls._tmp.name) / "probe"
    @classmethod
    def tearDownClass(cls) -> None: cls._tmp.cleanup()
    def _run(self) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self._exe)], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300)
    def test_no_stray_objects(self) -> None:
        self.assertEqual([p for p in MSTG.iterdir() if p.suffix in (".o", ".hi")], [])
    def test_plus_leg(self) -> None:
        p = self._run(); self.assertEqual(p.returncode, 0, p.stderr[-4000:])
        for m in ("plus: epoch-eq-abi", "plus: agree-ok", "plus: prefix-key-eq",
                  "plus: dag-key-eq", "plus: stacked-shadow-ok"): self.assertIn(m, p.stdout)
    def test_minus_leg(self) -> None:
        p = self._run(); self.assertEqual(p.returncode, 0, p.stderr[-4000:])
        for m in ("minus: epoch-drift=refused", "minus: truncated=refused",
                  "minus: bad-magic=refused", "minus: abi-skew=refused",
                  "minus: all-refused"): self.assertIn(m, p.stdout)
        self.assertIn("epoch drift: wire (pack 1)", p.stdout)
    def test_regression_leg(self) -> None:
        a, b = self._run(), self._run(); self.assertEqual(a.returncode, 0, a.stderr[-4000:])
        self.assertIn("regression: stable=True", a.stdout)
        dig = lambda o: [l for l in o.splitlines() if l.startswith("regression: digest=")][0]
        self.assertEqual(dig(a.stdout), dig(b.stdout))
if __name__ == "__main__": unittest.main()
