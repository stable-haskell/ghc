# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w182-08 stage-policy MHU hardening fold.

Defects (measured against ``native-hs/driver/StagePolicyIO.hs`` before
this slice). The IO staging layer accepted shapes the pure renderer
already refuses, and staged them instead of refusing:

* ``canonicalStagePaths ["/"]`` succeeded: the filesystem root passed
  the lexical gate (absolute, normalized) and canonicalized to
  itself, so a root read grant could widen over the whole tree
  through the subpath rule.
* ``validateWritableRoots []`` succeeded vacuously, and
  ``withStagedPolicy`` with any empty allowlist (no readable paths,
  no writable roots, or no executables) proceeded to O_EXCL-create a
  policy file and run the callback instead of refusing the vacuous
  allowlist.
* The rendered bytes were never envelope-checked: a corrupt renderer
  output (empty, truncated, unterminated, non-ASCII, or missing the
  deny-led header) materialized into the policy file unchallenged.

Fix (general, zero new flags, ``See Note [W194-10 Stage Policy MHU
Hardening]`` in ``StagePolicyIO.hs``). A shared lexical shape gate
(``validStagePathShape``: non-empty, NUL/control/non-ASCII-free,
bounded, absolute, normalized, never root, no trailing separator,
no ``..`` component) fronts ``canonicalStagePaths``; the traversal
and root shapes also refuse in the alias-tolerant read resolver;
empty allowlists refuse in ``withStagedPolicyWith`` and in
``validateWritableRoots``; and the rendered bytes must satisfy
``validPolicyEnvelope`` (ASCII-only, bounded, newline-terminated,
led by the deny-default header every renderer emits) before the
O_EXCL create. The deny-only fallback still satisfies the envelope,
so malformed-but-nonempty inputs stay confined rather than
unobservable.

Failing-first evidence: against the pre-fix revision the live probe
below goes red on the filesystem-root grant (``Right ["/"]``), the
vacuous writable set (``Right ()``), and the empty-allowlist staging
(callback runs under a staged policy); post-fix every leg is green
and the pre-existing ``StagePolicyIOCheck`` expectations (canonical
staging, alias grants, exclusive create, inode-pinned removal) are
unchanged.

Scope (``INV-TEST-001..004``): this triad pins the shape gate, the
missing-root refusals, and the envelope verdict plus their live
fail-closed behavior. Full campaign qualification of sandboxed
children stays with the OS-probe harness.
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

STAGE_POLICY_IO = ROOT / "native-hs" / "driver" / "StagePolicyIO.hs"

MHU_NOTE = "W194-10 Stage Policy MHU Hardening"

# Regression: the exact fail-closed verdicts the pre-fix code lacked.
# Each names a behavior the live probe asserts red-before/green-after.
REGRESSION_MARKERS = (
    "regression: empty readable allowlist refuses staging",
    "regression: empty writable allowlist refuses staging",
    "regression: empty executable allowlist refuses staging",
    "regression: empty writable set refuses validation",
    "regression: filesystem root refuses as a stage path",
    "regression: traversal path refuses as a stage path",
    "regression: corrupt envelope without deny-led header refuses",
    "regression: truncated envelope refuses",
    "regression: unterminated envelope refuses",
    "regression: non-ASCII envelope refuses",
)

# Positive (+): valid shapes and envelopes keep staging end to end.
POSITIVE_MARKERS = (
    "positive: real renderer output satisfies the envelope",
    "positive: deny-only fallback still satisfies the envelope",
    "positive: canonical scratch paths stage",
    "positive: owned 0700 root validates",
    "positive: happy staging hands a deny-led profile and removes it",
    "positive: valid shape accepts canonical paths",
)

# Negative (-): malformed, missing, or oversized inputs refuse loudly.
NEGATIVE_MARKERS = (
    "negative: loose-mode root refuses",
    "negative: regular file refuses as a writable root",
    "negative: missing root refuses",
    "negative: empty, NUL, relative, trailing, and control paths refuse",
    "negative: oversized envelope refuses",
    "negative: oversized path refuses",
)

# Source legs pinning the hardening in StagePolicyIO.hs itself.
REGRESSION_TOKENS = (
    "Note [" + MHU_NOTE + "]",
    "refusedAllowlistShape",
    "refusing to stage with missing allowlist roots",
    "rendered stage policy envelope is corrupt; refusing to stage",
    "stage path has a refused shape",
    "stage read path has a refused traversal/root shape",
)

POSITIVE_TOKENS = (
    "policyEnvelopeHeader",
    "validPolicyEnvelope",
    "validStagePathShape",
    "stagePolicyBytes dir rendered",
    "removeStagedPolicy pinned",
)

NEGATIVE_TOKENS = (
    "writable roots allowlist is empty",
    "isSuffixOf",
    "maxPolicyChars",
    "validStagePathShape path",
    "refusedAllowlistShape path",
)


def _pinned_ghc() -> str | None:
    # Prefer the repository-pinned compiler: the Makefile names an
    # absolute store path (with a `$(or ...)` fallback wrapper the
    # naive assignment regex cannot parse), and that pinned GHC is
    # what every Makefile check-build uses. Fall back to PATH.
    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    for candidate in re.findall(r"/nix/store/[A-Za-z0-9._-]+/bin/ghc[A-Za-z0-9._-]*", text):
        if Path(candidate).is_file():
            return candidate
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


def _link_flags(harness_src: str) -> list[str]:
    """Extra link flags for a Haskell harness.

    On Linux, harnesses that need OpenSSL must link ``libcrypto``
    explicitly (``-optl-lcrypto``); harnesses without OpenSSL get no
    extra flags. This probe uses no OpenSSL, so the helper returns [].
    """
    if sys.platform.startswith("linux") and re.search(
            r"(?i)\b(openssl|crypto|digest|sha\d*)\b", harness_src):
        return ["-optl-lcrypto"]
    return []


PROBE_HS = r"""
-- | W194-10 MHU probe: fail-closed stage-policy guards over owned
-- scratch directories only. No child process is started here: every
-- launch-shaped refusal is asserted as a value.
--
-- See Note [W194-10 Stage Policy MHU Hardening] in StagePolicyIO.
module Main (main) where

import CompilerPolicy (StageInputs (..), compilerPolicy, compilerPolicyWithDarwinRuntime)
import Control.Exception (bracket)
import Data.IORef (newIORef, readIORef, writeIORef)
import StagePolicyIO
  ( canonicalStagePaths
  , validPolicyEnvelope
  , validStagePathShape
  , validateWritableRoots
  , withStagedPolicy
  )
import System.Directory
  ( canonicalizePath
  , createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Exit (exitFailure)
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (catchIOError)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "ok " else "FAIL ") ++ label)
  pure ok

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

withScratch :: (FilePath -> IO a) -> IO a
withScratch use = do
  tmp <- getTemporaryDirectory
  pid <- getProcessID
  let root = tmp </> ("mhu-probe-" ++ show pid)
  bracket
    (do
      removeDirectoryRecursive root `catchIOError` \_ -> pure ()
      createDirectory root
      setFileMode root 0o700
      canonicalizePath root)
    (\canonical -> removeDirectoryRecursive canonical `catchIOError` \_ -> pure ())
    use

makeOwnedDir :: FilePath -> String -> IO FilePath
makeOwnedDir root name = do
  let path = root </> name
  createDirectory path
  setFileMode path 0o700
  canonicalizePath path

stagingInputs :: FilePath -> FilePath -> StageInputs
stagingInputs readable writable = StageInputs
  { readablePaths = [readable]
  , writableRoots = [writable]
  , allowedExecs = ["/bin/sh"]
  , pinnedEnv =
      [ ("PATH", readable)
      , ("LC_ALL", "C")
      , ("TMPDIR", writable)
      ]
  }

validRenderInputs :: FilePath -> FilePath -> StageInputs
validRenderInputs readable writable =
  (stagingInputs readable writable)
    { allowedExecs = ["/usr/bin/env", "/usr/bin/sandbox-exec", "/bin/sh"] }

main :: IO ()
main = withScratch $ \root -> do
  readable <- makeOwnedDir root "readable"
  writable <- makeOwnedDir root "writable"
  policydir <- makeOwnedDir root "policydir"
  subdir <- makeOwnedDir root "sub"
  plain <- do
    let path = root </> "plain"
    writeFile path ""
    canonicalizePath path
  let traversalMissing = readable </> ".." </> "escape"
      traversalExisting = subdir </> ".." </> "sub"
      oversizedPath = "/" ++ replicate 5000 'a'
      oversizedEnvelope =
        "(version 1)\n(deny default)\n" ++ replicate 4194304 'x' ++ "\n"

  ranEmpty <- newIORef False
  let markEmpty _ = writeIORef ranEmpty True >> pure ()
      base = stagingInputs readable writable
  emptyReadable <- withStagedPolicy policydir (base { readablePaths = [] }) markEmpty
  emptyWritable <- withStagedPolicy policydir (base { writableRoots = [] }) markEmpty
  emptyExecs <- withStagedPolicy policydir (base { allowedExecs = [] }) markEmpty
  emptyCallbackRan <- readIORef ranEmpty
  emptyPoliciesLeft <- listDirectory policydir

  emptyRoots <- validateWritableRoots []

  rootGrant <- canonicalStagePaths ["/"]
  traversalMissingGrant <- canonicalStagePaths [traversalMissing]
  traversalExistingGrant <- canonicalStagePaths [traversalExisting]
  canonicalHappy <- canonicalStagePaths [readable]
  trailingGrant <- canonicalStagePaths [writable ++ "/"]
  nulGrant <- canonicalStagePaths ["/tmp/\0evil"]
  relativeGrant <- canonicalStagePaths ["relative/path"]
  controlGrant <- canonicalStagePaths [readable ++ "\n"]
  missingGrant <- canonicalStagePaths [root </> "does-not-exist"]
  oversizedGrant <- canonicalStagePaths [oversizedPath]

  looseDir <- makeOwnedDir root "loose"
  setFileMode looseDir 0o755
  looseRefused <- validateWritableRoots [looseDir]
  fileRefused <- validateWritableRoots [plain]
  missingRootRefused <- validateWritableRoots [root </> "no-such-root"]
  ownedOk <- validateWritableRoots [writable]

  happyRan <- newIORef False
  happy <- withStagedPolicy policydir base $ \(eff, profile) -> do
    writeIORef happyRan True
    contents <- readFile profile
    entries <- listDirectory policydir
    pure ( take 2 (lines contents) == ["(version 1)", "(deny default)"]
           && entries == [takeFileName profile]
           && readable `elem` readablePaths eff
           && (length contents `seq` True) )
  happyCallbackRan <- readIORef happyRan
  happyCleaned <- listDirectory policydir

  let envelopeReal = validPolicyEnvelope
        (compilerPolicyWithDarwinRuntime (validRenderInputs readable writable))
      envelopeDenyOnly = validPolicyEnvelope
        (compilerPolicy (StageInputs [] [] [] []))
      envelopeEmpty = validPolicyEnvelope ""
      envelopeJunk = validPolicyEnvelope "junk\n"
      envelopeWrongVersion = validPolicyEnvelope "(version 2)\n(deny default)\n"
      envelopeTruncated = validPolicyEnvelope "(version 1)\n"
      envelopeUnterminated = validPolicyEnvelope "(version 1)\n(deny default)"
      envelopeNonAscii = validPolicyEnvelope "(version 1)\n(deny default)\n\xe9\n"
      envelopeOversized = validPolicyEnvelope oversizedEnvelope

  let shapeOk = validStagePathShape readable
      shapeRoot = validStagePathShape "/"
      shapeEmpty = validStagePathShape ""
      shapeRelative = validStagePathShape "relative/path"
      shapeTraversal = validStagePathShape traversalMissing
      shapeTrailing = validStagePathShape (readable ++ "/")
      shapeNul = validStagePathShape "/tmp/\0evil"
      shapeControl = validStagePathShape (readable ++ "\n")
      shapeNonAscii = validStagePathShape (readable ++ "\xe9")
      shapeOversized = validStagePathShape oversizedPath

  outcomes <- sequence
    [ check "regression: empty readable allowlist refuses staging"
        (isLeft emptyReadable)
    , check "regression: empty writable allowlist refuses staging"
        (isLeft emptyWritable)
    , check "regression: empty executable allowlist refuses staging"
        (isLeft emptyExecs && not emptyCallbackRan && null emptyPoliciesLeft)
    , check "regression: empty writable set refuses validation"
        (isLeft emptyRoots)
    , check "regression: filesystem root refuses as a stage path"
        (isLeft rootGrant && not shapeRoot)
    , check "regression: traversal path refuses as a stage path"
        (isLeft traversalMissingGrant && isLeft traversalExistingGrant
          && not shapeTraversal)
    , check "regression: corrupt envelope without deny-led header refuses"
        (not envelopeJunk && not envelopeWrongVersion && not envelopeEmpty)
    , check "regression: truncated envelope refuses"
        (not envelopeTruncated)
    , check "regression: unterminated envelope refuses"
        (not envelopeUnterminated)
    , check "regression: non-ASCII envelope refuses"
        (not envelopeNonAscii)
    , check "positive: real renderer output satisfies the envelope"
        envelopeReal
    , check "positive: deny-only fallback still satisfies the envelope"
        envelopeDenyOnly
    , check "positive: canonical scratch paths stage"
        (canonicalHappy == Right [readable])
    , check "positive: owned 0700 root validates"
        (ownedOk == Right ())
    , check "positive: happy staging hands a deny-led profile and removes it"
        (case happy of { Right ok -> ok; Left _ -> False }
          && happyCallbackRan && null happyCleaned)
    , check "positive: valid shape accepts canonical paths"
        (shapeOk && not shapeEmpty && not shapeRelative)
    , check "negative: loose-mode root refuses"
        (isLeft looseRefused)
    , check "negative: regular file refuses as a writable root"
        (isLeft fileRefused)
    , check "negative: missing root refuses"
        (isLeft missingRootRefused && isLeft missingGrant)
    , check "negative: empty, NUL, relative, trailing, and control paths refuse"
        (isLeft nulGrant && isLeft relativeGrant && isLeft controlGrant
          && isLeft trailingGrant
          && not shapeNul && not shapeControl && not shapeTrailing)
    , check "negative: oversized envelope refuses"
        (not envelopeOversized)
    , check "negative: oversized path refuses"
        (isLeft oversizedGrant && not shapeOversized && not shapeNonAscii)
    ]
  if and outcomes
    then hPutStrLn stderr "mhu-probe: all legs passed"
    else exitFailure
"""


def _load_lint():
    import importlib.util

    path = ROOT / "scripts" / "lint_ghc_quality.py"
    spec = importlib.util.spec_from_file_location("lint_ghc_quality", path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = mod
    spec.loader.exec_module(mod)
    return mod


class MhuFiles(unittest.TestCase):
    def test_slice_file_present(self) -> None:
        """The hardened stage-policy IO module exists."""
        self.assertTrue(STAGE_POLICY_IO.is_file(),
                        "missing slice file: " + str(STAGE_POLICY_IO))

    def test_regression_tokens_present(self) -> None:
        """Fail-closed verdicts are in place (See Note [W194-10 ...])."""
        src = STAGE_POLICY_IO.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, src, "regression leg missing: " + token)

    def test_positive_tokens_present(self) -> None:
        """Envelope and staging spine are in place."""
        src = STAGE_POLICY_IO.read_text(encoding="utf-8")
        for token in POSITIVE_TOKENS:
            self.assertIn(token, src, "positive (+) leg missing: " + token)

    def test_negative_tokens_present(self) -> None:
        """Refusal vocabulary is in place."""
        src = STAGE_POLICY_IO.read_text(encoding="utf-8")
        for token in NEGATIVE_TOKENS:
            self.assertIn(token, src, "negative (-) leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no new CLI option literals."""
        flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                               STAGE_POLICY_IO.read_text(encoding="utf-8")))
        self.assertEqual(flags, set(), "new flag literal: %r" % (flags,))

    def test_note_defined_once_and_cross_referenced(self) -> None:
        """The MHU Note is defined exactly once and See-referenced."""
        src = STAGE_POLICY_IO.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", src)
        self.assertEqual(len(re.findall(r"Note \[" + re.escape(MHU_NOTE) + r"\]",
                                        bare)), 1,
                         "MHU Note must be defined exactly once")
        flat = re.sub(r"\s+", " ", re.sub(r"--", " ", src))
        self.assertIn("See Note [" + MHU_NOTE + "]", flat,
                      "missing See-reference to the MHU Note")

    def test_new_code_introduces_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on the owned file."""
        lint = _load_lint()
        findings, _ = lint.lint_roots(
            [ROOT / "native-hs" / "driver"],
            only_paths=["native-hs/driver/StagePolicyIO.hs"])
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling",
                                   "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_linux_crypto_link_flag_rule(self) -> None:
        """CAS/OpenSSL links carry -optl-lcrypto on Linux only."""
        want = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []
        self.assertEqual(_link_flags("import OpenSSL"), want)
        self.assertEqual(_link_flags(PROBE_HS), [])


class MhuLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: MHU run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w182-mhu-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "mhu-probe"
        probe = tmp / "MhuProbe.hs"
        probe.write_text(PROBE_HS, encoding="utf-8")
        build = subprocess.run(
            [_pinned_ghc(), "--make", "-Wall", "-Werror",
             "-hide-all-packages",
             "-package", "base", "-package", "directory",
             "-package", "filepath", "-package", "unix",
             "-package", "containers",
             "-inative-hs/driver", "-inative-hs/jstg",
             str(probe),
             "-outputdir", str(cls._obj), "-o", str(cls._exe)]
            + _link_flags(PROBE_HS),
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        proc = subprocess.run(
            [str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=120)
        assert proc.returncode == 0, (
            "MHU probe failed:\n%s\n%s"
            % (proc.stdout[-2000:], proc.stderr[-4000:]))
        cls.output = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_regression_legs_green(self) -> None:
        """Fail-closed verdicts hold live (red pre-fix, green post-fix)."""
        for marker in REGRESSION_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn("ok " + marker, self.output,
                              "regression leg not green: " + marker)

    def test_positive_legs_green(self) -> None:
        """Valid shapes and envelopes keep staging end to end."""
        for marker in POSITIVE_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn("ok " + marker, self.output,
                              "positive (+) leg not green: " + marker)

    def test_negative_legs_green(self) -> None:
        """Malformed, missing, or oversized inputs refuse loudly."""
        for marker in NEGATIVE_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn("ok " + marker, self.output,
                              "negative (-) leg not green: " + marker)

    def test_no_probe_failures(self) -> None:
        """The probe reports zero FAIL lines."""
        self.assertNotIn("FAIL ", self.output)
        self.assertIn("mhu-probe: all legs passed", self.output)


if __name__ == "__main__":
    unittest.main()

