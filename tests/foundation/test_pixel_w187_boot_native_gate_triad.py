# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel boot-native-gate stamp slice (w187-07).

The persisted/gate boot-native receipt stamp (nine strict bindings: cap,
validator, tool, profile, schema hash, index hash, frontend hash, ordered
dependency snapshots, ordered document bindings) was not validated
strictly at every trust boundary, and the receipt module could not even
compile under its own strict recipe:

* ``BootNativeReceipt.hs`` imported ``Data.Set`` (hidden ``containers``
  package), so ``native-boot-native-receipt-check-build`` failed with
  ``Could not load module 'Data.Set'`` under ``-hide-all-packages`` on
  both GHC 9.8.4 and 9.14; ``parseDecimal`` also called a bare ``foldl'``
  that only resolves via the 9.14 Prelude. The fix is base-only: strict
  ``Data.List.foldl'`` seen-list probes with the qualified spelling, so
  both compilers stay ``-Wall -Werror`` clean.
* The stamp was partial/stale-tolerant: the parser accepted duplicated
  dependency snapshots, the minter copied the live context unchecked
  (empty/out-of-range/malformed bindings minted), reuse accepted vacuous
  stamps (empty snapshots or bindings on both sides reused with zero
  documents bound), and the validation core double-validated duplicated
  document paths in one batch. The fix fails closed at parse, mint,
  reuse and validation, falling back to full validation.

Triad map (INV-QUAL-007):

* regression: the exact previously-accepted shapes now refuse -- the
  strict recipe build failed before (``Data.Set`` hidden) and passes
  after; a receipt carrying a duplicated dependency snapshot parsed
  before and refuses now; a partial context (empty/malformed/duplicated
  snapshots, out-of-range cap, foreign validator) minted before and
  refuses now; an empty in-memory stamp reused before and refuses now;
  a duplicated document batch validated before and refuses now
  (``BootSemantic ... "duplicate"``); the pre-change tree carries none
  of the fix markers;
* positive (``+``): valid stamps keep their exact contracts -- parse/
  render round-trip is the identity, a minted receipt re-parses, exact
  reuse accepts, the empty batch validates vacuously, the empty index
  still gates vacuously, the stamp key list holds exactly the nine
  bindings, and the maintained checks stay green (``BootNativeReceiptCheck``
  38 legs, ``BootNativeGateCheck``, ``BootValidationCheck --controls``
  16 checks);
* negative (``-``): corrupt stamps refuse fail-closed -- duplicated/
  empty/malformed dependency snapshots at parse and mint, out-of-range
  cap, foreign validator, empty/control-carrying tool, empty profile,
  malformed binding digests, vacuous or drifted reuse, and duplicated
  validation batches.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003) and
no test name is special-cased (INV-QUAL-006). The Haskell probe below is
generated into a temp dir at test time (the owned-paths rule forbids
adding ``native-hs`` test sources) and compiled with the recipe-exact
strict flags.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
JSTG = ROOT / "native-hs" / "jstg"
FIXTURES = DRIVER / "fixtures-boot"

RECEIPT_HS = DRIVER / "BootNativeReceipt.hs"
GATE_HS = DRIVER / "BootNativeGate.hs"
VALIDATION_HS = DRIVER / "BootValidation.hs"
OWNED = (
    "native-hs/driver/BootNativeGate.hs",
    "native-hs/driver/BootNativeReceipt.hs",
    "native-hs/driver/BootValidation.hs",
)

RECEIPT_CHECK_MAIN = DRIVER / "BootNativeReceiptCheck.hs"
GATE_CHECK_MAIN = DRIVER / "BootNativeGateCheck.hs"
VALIDATION_CHECK_MAIN = DRIVER / "BootValidationCheck.hs"

# Fix markers the pre-change tree lacks: at least one entry per owned file.
RECEIPT_MARKERS = (
    "import qualified Data.List (foldl')",
    "hasDuplicateDependencies",
    "duplicate dependency snapshot; refusing",
    "no dependency snapshots",
    "bootNativeReceiptStampKeys",
)
GATE_MARKERS = (
    "partial stamp never reuses",
    "not (null (nativeContextDependencies context))",
)
VALIDATION_MARKERS = (
    "firstDuplicatePath",
    '"duplicate"',
)

# Markers of the seeded defect that must be gone post-fix.
DEFECT_MARKERS = (
    "import qualified Data.Set as Set",
    "Set.fromList",
    "Set.notMember",
)

# The nine strict stamp bindings, in contract order.
STAMP_KEYS = [
    "cap", "validator", "tool", "profile",
    "schema_sha256", "index_sha256", "frontend_sha256",
    "dependencies", "docs",
]

PINNED_STORE_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

BASE_FLAGS = [
    "--make", "-Wall", "-Werror", "-threaded", "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "directory",
    "-package", "filepath",
    "-package", "text",
]
RECEIPT_FLAGS = BASE_FLAGS + ["-package", "unix"]
INCLUDE_FLAGS = ["-inative-hs/driver", "-inative-hs/jstg"]


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=ROOT, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "git %s rc=%d: %s" % (" ".join(args), proc.returncode,
                                  proc.stderr.decode("utf-8", "replace")[-1000:]))
    return proc.stdout.decode("utf-8", "replace")


def _pre_change_base() -> str:
    """Pre-fix base for the regression comparison.

    While the fix is uncommitted the committed ``HEAD`` is exactly the
    buggy content, so it is the base. Once committed, ``HEAD`` names the
    fix, so the base is the parent of the earliest commit introducing
    the fix marker (full pickaxe output, earliest entry first).
    """
    dirty = _git("status", "--short", "--", *OWNED).strip()
    if dirty:
        return "HEAD"
    revs = _git("log", "--reverse", "--format=%H",
                "-S", "hasDuplicateDependencies", "--",
                "native-hs/driver/BootNativeReceipt.hs").split()
    if not revs:
        raise AssertionError(
            "pickaxe found no commit introducing hasDuplicateDependencies")
    return revs[0] + "^"


def _show_at(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def ghc_binary() -> str:
    # job-1646: pathlib stat probes raise PermissionError when a
    # candidate's parent dir is unreadable; fail closed to the next probe.
    pinned = os.environ.get("PINNED_GHC")
    try:
        if pinned and Path(pinned).exists():
            return pinned
        if Path(PINNED_STORE_GHC).exists():
            return PINNED_STORE_GHC
    except OSError:
        pass
    found = shutil.which("ghc")
    if found is not None:
        return found
    ghcup = Path(os.path.expanduser("~/.ghcup/bin/ghc"))
    try:
        if ghcup.exists():
            return str(ghcup)
    except OSError:
        pass
    raise unittest.SkipTest("no GHC available (PINNED_GHC/store/PATH/ghcup)")


_TMP: str | None = None


def _tmp() -> Path:
    global _TMP
    if _TMP is None:
        _TMP = tempfile.mkdtemp(prefix="w187-boot-native-gate-")
    return Path(_TMP)


_BUILT: dict[str, Path] = {}


def _build(name: str, main: Path, flags: list[str],
           extra: list[str] | None = None) -> Path:
    """Build one check binary with recipe-exact flags; cache per session."""
    if name in _BUILT:
        return _BUILT[name]
    ghc = ghc_binary()
    tmp = _tmp()
    objdir = tmp / (name + "-obj")
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / name
    cmd = [ghc, *flags, *INCLUDE_FLAGS, *(extra or []),
           str(main), "-outputdir", str(objdir), "-o", str(binary)]
    proc = subprocess.run(cmd, cwd=ROOT, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s strict -Wall -Werror build rc=%d:\\n%s\\n%s"
            % (name, proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-3000:],
               proc.stderr.decode("utf-8", "replace")[-3000:]))
    _BUILT[name] = binary
    return binary


def _run(binary: Path, args: list[str]) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), *args], cwd=ROOT, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


# ---------------------------------------------------------------------------
# Generated Haskell probe (not a repo file): exercises the strict stamp
# contract directly against the owned modules. Compiled with the union of
# the recipe package sets (still base-only: no containers), so it also
# proves the modules need no hidden package.
# ---------------------------------------------------------------------------

PROBE_SRC = r"""-- W187 boot native gate stamp probe (generated at test time, not a repo file).
module Main (main) where

import BootNativeGate
  ( BootNativeContext (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , bootNativeValidatorId
  , checkBootReuse
  , gateAutomaticBoot
  )
import BootNativeReceipt
  ( PersistedBootNativeReceipt (..)
  , bootNativeReceiptStampKeys
  , mintPersistedReceipt
  , parseBootNativeReceipt
  , renderBootNativeReceiptJson
  )
import BootValidation (BootFailure (..), validateBootTexts)
import Control.Monad (unless)
import Data.List (isInfixOf)
import InstalledResources (schemaSha256)
import Jstg.Json (JVal (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

shaA :: String
shaA = replicate 64 'a'

shaB :: String
shaB = replicate 64 'b'

shaC :: String
shaC = replicate 64 'c'

shaD :: String
shaD = replicate 64 'd'

schemaText :: String
schemaText = "{\"type\": \"object\"}"

validCtx :: BootNativeContext
validCtx = BootNativeContext
  { nativeContextSchema = JObj []
  , nativeContextCap = bootNativeCapMax
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = "/nix/store/java-home/bin/java"
  , nativeContextProfile = "[(\"source_profile\", \"stable-ghc-9.14\")]"
  , nativeContextDependencies = [shaC, shaD]
  }

validBindings :: [(FilePath, String)]
validBindings = [("/idx/a.jstg.json", shaA), ("/idx/b.jstg.json", shaB)]

validPersisted :: PersistedBootNativeReceipt
validPersisted = PersistedBootNativeReceipt
  { persistedCap = bootNativeCapMax
  , persistedValidator = bootNativeValidatorId
  , persistedTool = "/nix/store/java-home/bin/java"
  , persistedProfile = "[(\"source_profile\", \"stable-ghc-9.14\")]"
  , persistedSchemaSha256 = schemaSha256
  , persistedIndexSha256 = shaA
  , persistedFrontendSha256 = shaB
  , persistedSchemaText = schemaText
  , persistedDependencies = [shaC, shaD]
  , persistedDocs = [("docs/a.jstg.json", shaA), ("docs/b.jstg.json", shaB)]
  }

isRefusalWith :: String -> Either String a -> Bool
isRefusalWith _ (Right _) = False
isRefusalWith needle (Left why) = needle `isInfixOf` why

isDupRefusal :: Either BootFailure () -> Bool
isDupRefusal (Left (BootSemantic path stage _)) =
  path == "a" && stage == "duplicate"
isDupRefusal _ = False

isValidUnit :: Either BootFailure () -> Bool
isValidUnit (Right ()) = True
isValidUnit _ = False

type Leg = (String, Bool)

positiveLegs :: [Leg]
positiveLegs =
  [ ("positive/parse-round-trip-identity",
      parseBootNativeReceipt "rec" (renderBootNativeReceiptJson validPersisted)
        == Right validPersisted)
  , ("positive/mint-valid-mints",
      case mintPersistedReceipt "/idx" (BootNativeValidated validCtx validBindings)
             schemaText shaA shaB of
        Right minted ->
          parseBootNativeReceipt "rec" (renderBootNativeReceiptJson minted)
            == Right minted
        Left _ -> False)
  , ("positive/reuse-exact-accepts",
      checkBootReuse (BootNativeValidated validCtx validBindings)
        validCtx validBindings)
  , ("positive/empty-batch-validates",
      isValidUnit (validateBootTexts (JObj []) []))
  , ("positive/stamp-keys-are-nine",
      bootNativeReceiptStampKeys
        == ["cap", "validator", "tool", "profile"
           , "schema_sha256", "index_sha256", "frontend_sha256"
           , "dependencies", "docs"])
  , ("positive/empty-index-gates-vacuously",
      gateAutomaticBoot validCtx [] == BootNativeValidated validCtx [])
  ]

negativeLegs :: [Leg]
negativeLegs =
  [ ("negative/mint-empty-deps-refuses",
      isRefusalWith "no dependency snapshots"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated (validCtx { nativeContextDependencies = [] })
            validBindings)
          schemaText shaA shaB))
  , ("negative/mint-malformed-dep-refuses",
      isRefusalWith "malformed"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated (validCtx { nativeContextDependencies = ["xyz"] })
            validBindings)
          schemaText shaA shaB))
  , ("negative/mint-cap-refuses",
      isRefusalWith "cap"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated (validCtx { nativeContextCap = bootNativeCapMax + 1 })
            validBindings)
          schemaText shaA shaB))
  , ("negative/mint-validator-refuses",
      isRefusalWith "validator"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated
            (validCtx { nativeContextValidator = "other-validator" })
            validBindings)
          schemaText shaA shaB))
  , ("negative/mint-tool-refuses",
      isRefusalWith "tool"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated (validCtx { nativeContextTool = "" })
            validBindings)
          schemaText shaA shaB))
  , ("negative/mint-profile-refuses",
      isRefusalWith "profile"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated (validCtx { nativeContextProfile = "" })
            validBindings)
          schemaText shaA shaB))
  , ("negative/mint-binding-digest-refuses",
      isRefusalWith "digest malformed"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated validCtx [("/idx/a.jstg.json", "zzz")])
          schemaText shaA shaB))
  , ("negative/reuse-partial-bindings-refuse",
      not (checkBootReuse (BootNativeValidated validCtx []) validCtx []))
  , ("negative/reuse-stale-tool-refuses",
      not (checkBootReuse (BootNativeValidated validCtx validBindings)
            (validCtx { nativeContextTool = "/other/java" }) validBindings))
  , ("negative/reuse-stale-digest-refuses",
      not (checkBootReuse (BootNativeValidated validCtx validBindings)
            validCtx [("/idx/a.jstg.json", shaC), ("/idx/b.jstg.json", shaB)]))
  ]

regressionLegs :: [Leg]
regressionLegs =
  [ ("regression/parse-duplicate-deps-refuses",
      isRefusalWith "duplicate"
        (parseBootNativeReceipt "rec"
          (renderBootNativeReceiptJson
            (validPersisted { persistedDependencies = [shaC, shaC] }))))
  , ("regression/mint-duplicate-deps-refuses",
      isRefusalWith "duplicate"
        (mintPersistedReceipt "/idx"
          (BootNativeValidated
            (validCtx { nativeContextDependencies = [shaC, shaC] })
            validBindings)
          schemaText shaA shaB))
  , ("regression/reuse-partial-deps-refuse",
      let emptyDeps = validCtx { nativeContextDependencies = [] }
      in not (checkBootReuse (BootNativeValidated emptyDeps validBindings)
                emptyDeps validBindings))
  , ("regression/duplicate-batch-refuses",
      isDupRefusal
        (validateBootTexts (JObj []) [("a", "nul"), ("a", "nul")]))
  ]

main :: IO ()
main = do
  let legs = positiveLegs ++ negativeLegs ++ regressionLegs
  mapM_ (\(name, ok) ->
    putStrLn ((if ok then "ok w187: " else "FAIL w187: ") ++ name)) legs
  let bad = [name | (name, ok) <- legs, not ok]
  unless (null bad) $ do
    mapM_ (hPutStrLn stderr) bad
    exitFailure
  putStrLn "w187probe DONE"
"""

POSITIVE_LEGS = (
    "positive/parse-round-trip-identity",
    "positive/mint-valid-mints",
    "positive/reuse-exact-accepts",
    "positive/empty-batch-validates",
    "positive/stamp-keys-are-nine",
    "positive/empty-index-gates-vacuously",
)

NEGATIVE_LEGS = (
    "negative/mint-empty-deps-refuses",
    "negative/mint-malformed-dep-refuses",
    "negative/mint-cap-refuses",
    "negative/mint-validator-refuses",
    "negative/mint-tool-refuses",
    "negative/mint-profile-refuses",
    "negative/mint-binding-digest-refuses",
    "negative/reuse-partial-bindings-refuse",
    "negative/reuse-stale-tool-refuses",
    "negative/reuse-stale-digest-refuses",
)

REGRESSION_LEGS = (
    "regression/parse-duplicate-deps-refuses",
    "regression/mint-duplicate-deps-refuses",
    "regression/reuse-partial-deps-refuse",
    "regression/duplicate-batch-refuses",
)


def _probe_binary() -> Path:
    """Compile the generated probe once with strict base-only flags."""
    if "probe" in _BUILT:
        return _BUILT["probe"]
    ghc = ghc_binary()
    tmp = _tmp()
    src = tmp / "W187BootNativeGateProbe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    objdir = tmp / "probe-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "w187-probe"
    cmd = [ghc, *RECEIPT_FLAGS, *INCLUDE_FLAGS, str(src),
           "-outputdir", str(objdir), "-o", str(binary)]
    proc = subprocess.run(cmd, cwd=ROOT, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe strict -Wall -Werror build rc=%d:\\n%s\\n%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-3000:],
               proc.stderr.decode("utf-8", "replace")[-3000:]))
    _BUILT["probe"] = binary
    return binary


def _probe_oks() -> list[str]:
    proc = _run(_probe_binary(), [])
    out = (proc.stdout.decode("utf-8", "replace")
           if isinstance(proc.stdout, bytes) else proc.stdout)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d:\\n%s\\n%s"
            % (proc.returncode, out[-3000:],
               proc.stderr.decode("utf-8", "replace")[-1500:]))
    oks = [ln.split("ok w187: ", 1)[1]
           for ln in out.splitlines() if ln.startswith("ok w187: ")]
    fails = [ln for ln in out.splitlines() if ln.startswith("FAIL w187: ")]
    if fails:
        raise AssertionError("probe FAIL lines: %s" % fails[:5])
    if "w187probe DONE" not in out:
        raise AssertionError(
            "probe summary missing:\\n%s" % out[-2000:])
    return oks


class Regression(unittest.TestCase):
    """Regression: the exact pre-fix shapes fail before, pass after."""

    def test_pre_change_tree_lacks_fix_markers(self) -> None:
        base = _pre_change_base()
        markers = RECEIPT_MARKERS + GATE_MARKERS + VALIDATION_MARKERS
        for rel in OWNED:
            old = _show_at(base, rel)
            present = [m for m in markers if m in old]
            self.assertEqual(
                present, [],
                "pre-change base %s %s must carry no w187 fix marker "
                "(present=%s)" % (base, rel, present))
        tree = "".join(Path(ROOT / rel).read_text(encoding="utf-8")
                       for rel in OWNED)
        absent = [m for m in markers if m not in tree]
        self.assertEqual(absent, [], "post-fix tree lacks markers: %s" % absent)

    def test_seeded_defect_markers_gone(self) -> None:
        tree = "".join(Path(ROOT / rel).read_text(encoding="utf-8")
                       for rel in OWNED)
        present = [m for m in DEFECT_MARKERS if m in tree]
        self.assertEqual(present, [],
                         "seeded defect markers survive: %s" % present)

    def test_foldl_prime_qualified_everywhere(self) -> None:
        receipt = RECEIPT_HS.read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", receipt)
        for i, line in enumerate(receipt.splitlines(), 1):
            if line.lstrip().startswith("import "):
                continue
            code = line.split("--", 1)[0].replace("Data.List.foldl'", "")
            self.assertNotIn(
                "foldl'", code,
                "bare foldl' at %s:%d breaks GHC 9.8.4: %s"
                % (RECEIPT_HS, i, line.strip()))
        for path in (GATE_HS, VALIDATION_HS):
            for i, line in enumerate(
                    path.read_text(encoding="utf-8").splitlines(), 1):
                if line.lstrip().startswith("import "):
                    continue
                code = line.split("--", 1)[0].replace("Data.List.foldl'", "")
                self.assertNotIn(
                    "foldl'", code,
                    "bare foldl' at %s:%d breaks GHC 9.8.4" % (path, i))

    def test_strict_recipe_build_has_no_hidden_package(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for target in ("native-boot-native-receipt-check-build",
                       "native-boot-native-gate-check-build",
                       "native-boot-validation-check-build"):
            block = text.split(target + ":")[1].split("\n\n")[0]
            self.assertIn("-Wall -Werror", block,
                          "%s lost strict flags" % target)
            self.assertNotIn("-package containers", block,
                             "%s must stay base-only" % target)

    def test_probe_regression_legs(self) -> None:
        oks = _probe_oks()
        missing = [name for name in REGRESSION_LEGS if name not in oks]
        self.assertEqual(missing, [],
                         "regression legs missing: %s" % missing)
        extra = [name for name in oks
                 if name.startswith("regression/")
                 and name not in REGRESSION_LEGS]
        self.assertEqual(extra, [], "unlisted regression legs: %s" % extra)


class Positive(unittest.TestCase):
    """Positive (+): valid stamps keep their exact contracts, checks green."""

    def test_nine_stamp_keys_contract(self) -> None:
        self.assertEqual(len(STAMP_KEYS), 9)
        receipt = RECEIPT_HS.read_text(encoding="utf-8")
        for key in STAMP_KEYS:
            self.assertIn('"%s"' % key, receipt,
                          "stamp key %s missing from receipt module" % key)
        match = re.search(
            r"bootNativeReceiptStampKeys\s*=\s*\[(.*?)\]",
            receipt, re.DOTALL)
        self.assertIsNotNone(match, "bootNativeReceiptStampKeys not found")
        listed = re.findall(r'"([^"]+)"', match.group(1))
        self.assertEqual(listed, STAMP_KEYS,
                         "stamp key list drifted: %s" % listed)

    def test_maintained_receipt_check_green(self) -> None:
        binary = _build("w187-receipt-check", RECEIPT_CHECK_MAIN,
                        RECEIPT_FLAGS)
        proc = _run(binary, [])
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "receipt check rc=%d: %s"
                         % (proc.returncode, out[-2000:]))
        self.assertIn("boot-native-receipt-check: 38 legs passed", out)

    def test_maintained_gate_check_green(self) -> None:
        binary = _build("w187-gate-check", GATE_CHECK_MAIN, BASE_FLAGS,
                        ["-main-is", "Main"])
        proc = _run(binary, [str(FIXTURES)])
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "gate check rc=%d: %s%s"
                         % (proc.returncode, out[-2000:],
                            proc.stderr.decode("utf-8",
                                               "replace")[-1000:]))
        self.assertIn("BootNativeGateCheck: automatic-boot gate checks passed",
                      out)

    def test_maintained_validation_check_green(self) -> None:
        binary = _build("w187-validation-check", VALIDATION_CHECK_MAIN,
                        BASE_FLAGS)
        proc = _run(binary, ["--controls"])
        err = proc.stderr.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "validation check rc=%d: %s" % (proc.returncode,
                                                          err[-2000:]))
        self.assertIn("BootValidationCheck: 16 checks passed", err)

    def test_probe_positive_legs(self) -> None:
        oks = _probe_oks()
        missing = [name for name in POSITIVE_LEGS if name not in oks]
        self.assertEqual(missing, [],
                         "positive legs missing: %s" % missing)


class Negative(unittest.TestCase):
    """Negative (-): partial and stale stamps refuse fail-closed."""

    def test_probe_negative_legs(self) -> None:
        oks = _probe_oks()
        missing = [name for name in NEGATIVE_LEGS if name not in oks]
        self.assertEqual(missing, [],
                         "negative legs missing: %s" % missing)

    def test_probe_leg_inventory_complete(self) -> None:
        oks = _probe_oks()
        expected = set(POSITIVE_LEGS) | set(NEGATIVE_LEGS) | set(REGRESSION_LEGS)
        self.assertEqual(set(oks), expected,
                         "probe leg inventory drifted: extra=%s missing=%s"
                         % (sorted(set(oks) - expected),
                            sorted(expected - set(oks))))


if __name__ == "__main__":
    unittest.main()
