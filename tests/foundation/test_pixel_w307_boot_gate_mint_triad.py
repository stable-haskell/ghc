# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w307): boot gate/mint/receipt/census/atomic audit.
Regression: per-document gate bypassed the batch duplicate-path refusal
(pure + files entries); reuse accepted duplicated deps/bindings when both
sides agreed; receipt parser accepted duplicate top-level keys (first
wins) and "." bindings resolving to the index dir; profile control bytes
passed parse+mint; AtomicOutput published a symlink-replaced staging
path; mint accepted Infinity timeout/cpu and duplicate flags (last wins).
Positive legs keep valid contracts exact; negative legs refuse corrupt
stamps/profiles/trailing commas/mismatches/vacuous reuse fail-closed."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
FIXTURES = str(DRIVER / "fixtures-boot")
PROBE_SRC = r"""
module Main (main) where
import AtomicOutput (withAtomicOutput)
import BootEnvelopeCensus (Census (..), CensusLimits (..), census)
import BootNativeGate (BootNativeContext (..), BootNativeDocument (..), BootNativeReceipt (..), bootNativeCapMax, bootNativeValidatorId, checkBootReuse, gateAutomaticBoot, gateAutomaticBootFiles)
import BootNativeReceipt (PersistedBootNativeReceipt (..), mintPersistedReceipt, parseBootNativeReceipt, renderBootNativeReceiptJson)
import BoundedInput (BoundedInput (..))
import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.List (isInfixOf, sort)
import qualified Data.ByteString as BS
import InstalledResources (schemaSha256)
import Jstg.Json (parseJson)
import System.Directory (createDirectory, createFileLink, listDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (exitFailure)
check :: String -> Bool -> IO ()
check n ok = unless ok (putStrLn ("FAIL " ++ n) >> exitFailure) >> putStrLn ("ok " ++ n)
shaA :: String; shaB :: String; shaC :: String
shaA = replicate 64 'a'; shaB = replicate 64 'b'; shaC = replicate 64 'c'
stubHash :: BS.ByteString -> String
stubHash bs = "stub:" ++ show (BS.unpack bs)
isL :: Either a b -> Bool
isL (Left _) = True; isL _ = False
main :: IO ()
main = do
  args <- getArgs
  let dir = case args of (d:_) -> d; [] -> "."
      fix = case args of (_:f:_) -> f; _ -> "."
      validText = fix ++ "/valid-boot-doc.json"
  schemaText <- readFile (fix ++ "/valid-boot-schema.json")
  schema <- case parseJson schemaText of Right v -> pure v; Left e -> ioError (userError e)
  docText <- readFile validText; docBytes <- BS.readFile validText
  let snap = BoundedInput docBytes docText (BS.length docBytes)
      ctx = BootNativeContext schema bootNativeCapMax bootNativeValidatorId "tool" "profile" [shaC, shaB]
      entry = (validText, stubHash docBytes)
      doc = BootNativeDocument validText (stubHash docBytes) snap
      persisted = PersistedBootNativeReceipt bootNativeCapMax bootNativeValidatorId "tool" "profile" schemaSha256 shaA shaB "{\"type\": \"object\"}" [shaC] [("docs/a.json", shaA)]
      rendered = renderBootNativeReceiptJson persisted
      dupKeyText = "{\n  \"cap\": 1," ++ drop 2 rendered
      limits = CensusLimits 1000000 1000000 1000000 100 1000 1000000 1000000
      dupCtx = ctx { nativeContextDependencies = [shaC, shaC] }
      dupBind = [(validText, stubHash docBytes), (validText, shaA)]
      hasher bs = pure (Right (stubHash bs))
  check "positive/gate-validates" (gateAutomaticBoot ctx [doc] == BootNativeValidated ctx [(validText, stubHash docBytes)])
  r1 <- gateAutomaticBootFiles hasher ctx [entry]
  check "positive/gate-files-validates" (r1 == BootNativeValidated ctx [entry])
  check "positive/receipt-roundtrip" (parseBootNativeReceipt "r" rendered == Right persisted)
  check "positive/census-duplicate-keys-counted" (case census limits "{\"a\":1,\"a\":2}" of Right c -> cObjectKeys c == 2; Left _ -> False)
  check "regression/gate-pure-duplicate-path-refused" (case gateAutomaticBoot ctx [doc, doc] of BootNativeRefused rs -> "duplicate" `isInfixOf` unlines rs; _ -> False)
  r2 <- gateAutomaticBootFiles hasher ctx [entry, entry]
  check "regression/gate-files-duplicate-path-refused" (case r2 of BootNativeRefused rs -> "duplicate" `isInfixOf` unlines rs; _ -> False)
  check "regression/reuse-duplicate-deps-refuse" (not (checkBootReuse (BootNativeValidated dupCtx [entry]) dupCtx [entry]))
  check "regression/reuse-duplicate-bindings-refuse" (not (checkBootReuse (BootNativeValidated ctx dupBind) ctx dupBind))
  check "regression/parse-duplicate-top-key-refused" (isL (parseBootNativeReceipt "r" dupKeyText))
  check "regression/parse-dot-binding-refused" (isL (parseBootNativeReceipt "r" (renderBootNativeReceiptJson (persisted { persistedDocs = [(".", shaA)] }))))
  check "regression/mint-dot-binding-refused" (isL (mintPersistedReceipt "/idx" (BootNativeValidated ctx [("/idx", shaA)]) "{\"t\":1}" shaA shaB))
  check "negative/parse-profile-control-refused" (isL (parseBootNativeReceipt "r" (renderBootNativeReceiptJson (persisted { persistedProfile = "a\nb" }))))
  check "negative/mint-profile-control-refused" (isL (mintPersistedReceipt "/idx" (BootNativeValidated (ctx { nativeContextProfile = "a\nb" }) [("/idx/a.json", shaA)]) "{\"t\":1}" shaA shaB))
  check "negative/census-trailing-comma-refused" (isL (census limits "{\"a\":1,}"))
  check "negative/reuse-empty-deps-refuse" (not (checkBootReuse (BootNativeValidated (ctx { nativeContextDependencies = [] }) [entry]) (ctx { nativeContextDependencies = [] }) [entry]))
  r3 <- gateAutomaticBootFiles hasher ctx [(validText, "stub:stale")]
  check "negative/gate-files-digest-mismatch-refused" (case r3 of BootNativeRefused _ -> True; _ -> False)
  createDirectory (dir ++ "/atomic")
  let adir = dir ++ "/atomic"; victim = adir ++ "/victim.txt"; final = adir ++ "/out.jar"
  writeFile victim "VICTIM"
  r4 <- try (withAtomicOutput final (\st -> removeFile st >> createFileLink victim st)) :: IO (Either SomeException ())
  leftovers <- listDirectory adir; vcontent <- readFile victim
  check "regression/atomic-symlink-staging-refused" (isL r4 && sort leftovers == ["victim.txt"] && vcontent == "VICTIM")
  _ <- withAtomicOutput (adir ++ "/good.jar") (\st -> writeFile st "GOOD")
  gcontent <- readFile (adir ++ "/good.jar")
  check "positive/atomic-content-exact" (gcontent == "GOOD")
  putStrLn "w307probe DONE"
"""
FLAGS = ["--make", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package", "directory", "-package", "filepath", "-package", "text", "-package", "unix", "-inative-hs/driver", "-inative-hs/jstg"]
_CACHE: dict[str, str] = {}
def _env() -> dict[str, str]:
    clean = {k: v for k, v in os.environ.items() if k != "GHCRTS" and not k.startswith("GHC_JVM_")}
    return {**clean, "PINNED_GHC": os.environ.get("PINNED_GHC", "/Users/angerman/.ghcup/bin/ghc-9.14.1")}
def _out() -> str:
    if "out" in _CACHE: return _CACHE["out"]
    ghc = _env()["PINNED_GHC"]
    if not Path(ghc).exists():
        ghc = shutil.which("ghc") or ""
    if not ghc: raise unittest.SkipTest("no GHC available")
    tmp = Path(tempfile.mkdtemp(prefix="w307-boot-gate-"))
    (tmp / "W307Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
    (tmp / "scratch").mkdir()
    cmd = [ghc, *FLAGS, str(tmp / "W307Probe.hs"), "-outputdir", str(tmp / "obj"), "-o", str(tmp / "probe")]
    proc = subprocess.run(cmd, cwd=ROOT, env=_env(), stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0: raise AssertionError("build rc=%d:\n%s" % (proc.returncode, proc.stderr.decode("utf-8", "replace")[-3000:]))
    run = subprocess.run([str(tmp / "probe"), str(tmp / "scratch"), FIXTURES], cwd=ROOT, env=_env(), stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120, check=False)
    out = run.stdout.decode("utf-8", "replace") + run.stderr.decode("utf-8", "replace")
    _CACHE["out"] = out
    if run.returncode != 0 or "w307probe DONE" not in out: raise AssertionError("probe rc=%d:\n%s" % (run.returncode, out))
    return out
class W307BootGateMintTriad(unittest.TestCase):
    def _legs(self, names: tuple[str, ...]) -> None:
        out = _out()
        for leg in names: self.assertIn("ok " + leg, out)

    def test_regression_legs(self) -> None:
        self._legs(("regression/gate-pure-duplicate-path-refused", "regression/gate-files-duplicate-path-refused", "regression/reuse-duplicate-deps-refuse", "regression/reuse-duplicate-bindings-refuse", "regression/parse-duplicate-top-key-refused", "regression/parse-dot-binding-refused", "regression/mint-dot-binding-refused", "regression/atomic-symlink-staging-refused"))
        mint = (DRIVER / "BootNativeMint.hs").read_text(encoding="utf-8")
        self.assertIn("isInfinite", mint); self.assertIn("duplicate flag", mint)

    def test_positive_legs(self) -> None:
        self._legs(("positive/gate-validates", "positive/gate-files-validates", "positive/receipt-roundtrip", "positive/census-duplicate-keys-counted", "positive/atomic-content-exact"))

    def test_negative_legs(self) -> None:
        self._legs(("negative/parse-profile-control-refused", "negative/mint-profile-control-refused", "negative/census-trailing-comma-refused", "negative/reuse-empty-deps-refuse", "negative/gate-files-digest-mismatch-refused"))


def _mint_tool() -> Path:
    root = Path(os.environ.get("BUILD_ROOT") or ROOT / ".build")
    tool = root / "native-cli" / "bin" / "boot-native-mint"
    if not tool.is_file() or not os.access(tool, os.X_OK):
        raise unittest.SkipTest(
            f"missing {tool}; run make boot-native-mint-build with the same BUILD_ROOT"
        )
    return tool


class W307BootNativeMintDuplicateNumericTriad(unittest.TestCase):
    def _run(self, args: list[str]) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(_mint_tool()), *args], capture_output=True, timeout=30, text=True
        )

    def _assert_usage(self, proc: subprocess.CompletedProcess[str], why: str) -> None:
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertEqual(proc.stdout, "")
        self.assertEqual(
            proc.stderr,
            "usage: boot-native-mint --home H --java J --supervisor S "
            f"--sha256sum E --out O [--timeout T] [--cpu C]: {why}\n",
        )

    def test_regression_duplicate_numeric_flags(self) -> None:
        cases = [
            (["--timeout", "5", "--timeout", "6"], "duplicate flag: --timeout"),
            (["--timeout", "60", "--timeout", "60"], "duplicate flag: --timeout"),
            (["--cpu", "5", "--cpu", "6"], "duplicate flag: --cpu"),
            (["--cpu", "60", "--cpu", "60"], "duplicate flag: --cpu"),
            (["--timeout", "5", "--cpu", "5", "--timeout", "7"], "duplicate flag: --timeout"),
            (["--home", "/nonexistent/h", "--java", "/nonexistent/j", "--supervisor", "/nonexistent/s", "--sha256sum", "/nonexistent/e", "--out", "/nonexistent/o", "--cpu", "5", "--cpu", "6"], "duplicate flag: --cpu"),
        ]
        for args, why in cases:
            with self.subTest(args=args):
                self._assert_usage(self._run(args), why)

    def test_positive_single_numeric_flags_fall_through(self) -> None:
        missing = "missing required flag (want --home H --java J --supervisor S --sha256sum E --out O)"
        cases = [
            [],
            ["--timeout", "5"],
            ["--timeout", "60"],
            ["--cpu", "5"],
            ["--timeout", "5", "--cpu", "6.5"],
            ["--home", "--timeout", "--timeout", "5"],
            ["--home", "--cpu", "--cpu", "5"],
        ]
        for args in cases:
            with self.subTest(args=args):
                self._assert_usage(self._run(args), missing)

    def test_positive_both_numeric_with_required_flags_preio_refusal(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w307-mint-nohome-") as td:
            base = Path(td)
            home = base / "no-such-home"
            java = home / "bin" / "java"
            out = base / "no-such-out"
            args = [
                "--home", str(home), "--java", str(java),
                "--supervisor", str(base / "no-supervisor"),
                "--sha256sum", str(base / "no-sha256sum"), "--out", str(out),
                "--timeout", "5", "--cpu", "6.5",
            ]
            proc = self._run(args)
            self.assertEqual(proc.returncode, 1, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "boot-native-mint: refusing: --java is missing (got " + str(java) + ")\n")
            self.assertFalse(home.exists())
            self.assertFalse(out.exists())
            self.assertEqual(list(base.iterdir()), [])

    def test_negative_numeric_and_preserved_refusals(self) -> None:
        cases = [
            (["--timeout", "-1"], "--timeout must be a positive finite number (got -1)"),
            (["--timeout", "0"], "--timeout must be a positive finite number (got 0)"),
            (["--timeout", "NaN"], "--timeout must be a positive finite number (got NaN)"),
            (["--timeout", "Infinity"], "--timeout must be a positive finite number (got Infinity)"),
            (["--cpu", "-2"], "--cpu must be a positive finite number (got -2)"),
            (["--cpu", "NaN"], "--cpu must be a positive finite number (got NaN)"),
            (["--cpu", "Infinity"], "--cpu must be a positive finite number (got Infinity)"),
            (["--timeout"], "unknown or unpaired flag: --timeout"),
            (["--cpu"], "unknown or unpaired flag: --cpu"),
            (["--timeout", "5", "--timeout"], "unknown or unpaired flag: --timeout"),
            (["--bogus", "1"], "unknown or unpaired flag: --bogus"),
        ]
        for args, why in cases:
            with self.subTest(args=args):
                self._assert_usage(self._run(args), why)
        for flag in ["--home", "--java", "--supervisor", "--sha256sum", "--out"]:
            with self.subTest(args=[flag, "a", flag, "b"]):
                self._assert_usage(self._run([flag, "a", flag, "b"]), "duplicate flag: " + flag)


if __name__ == "__main__":
    unittest.main()
