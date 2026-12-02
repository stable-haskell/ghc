#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Hs MSTG/ghcd deep-audit triad (INV-QUAL-004 / INV-QUAL-007).

Lane audit of the totality posture of ``native-hs/mstg/`` +
``native-hs/ghcd/`` (pinned GHC 9.14 ``-fno-code -Wall -Werror -j2``
with ``SDKROOT`` exported, zero partial Prelude functions in the
repaired set, fail-closed binary/hex/decimal decoding, canonical
``Note [...]`` cross-references via
``scripts/lint_ghc_quality.py``):

* R1 (new ``native-hs/mstg/MstgTotal.hs``): total ``indexList`` /
  ``lastMay`` / ``snocView`` / ``hexDigitChar`` helpers behind a new
  ``Note [Total indexing over guarded lists]``. Out-of-range or
  malformed input yields ``Nothing`` instead of throwing.
* R2 (``MstgEval.hs``): ``readDecimal`` used partial ``read`` (2
  sites, mirroring the already-repaired ``MstgOpt.readDecimalLit``
  precedent); now a total ``digitsValue`` fold. The selector
  ``vals !! field`` is now a total ``indexList`` lookup that fails
  closed with ``throwE``.
* R3 (``MstgCodec.hs``): ``scanNumber`` used partial ``read``; now a
  total ``digitsValue`` fold. The ``hexDigit`` 16-cell table lookup
  (``!!``) is now total via ``hexDigitChar``.
* R4 (``ArtifactAbi.hs``, ``MstgPipeMain.hs``,
  ``JvmClosureLower.hs``, ``UnifiedGhcdDaemon.hs``): ``hexDigit`` /
  ``hexDigits`` / ``hexOf`` 16-cell table lookups (``!!`` over
  div/mod/masked nibbles) are now total via ``hexDigitChar`` with an
  unreachable ``'?'`` backstop.
* R5 (``MstgBridge.hs`` ×2, ``MiscompileBisector.hs`` ×2,
  ``MstgToJvmClass.hs`` ×6, ``JvmProductionLower.hs`` ×7,
  ``UnifiedMstgPhasePipe.hs`` ×1): every remaining ``!!`` is now a
  total ``indexList`` lookup. ``Either``/``Fresh`` contexts fail
  closed with ``Left``; pure element builders keep their ``length``
  guards and degrade to the pre-existing ``else`` value.
* R6 (``PureThParser.hs``, ``InTreeMstgPipeline.hs``): the
  ``last``/``init`` pair over the non-empty foreign header (now
  ``snocView``) and the ``last alts`` default-alternative check (now
  ``lastMay``) are total; both keep the exact reachable behavior.

Deliberately untouched (pinned by
``test_mstg_core_audit_triad.py::test_positive_last_sites_are_nonempty_guarded``,
which this lane must not weaken): the nine guarded ``last`` sites in
``StgToMstgDriver.hs`` (2), ``StgMultiTargetDriver.hs`` (2),
``InTreeMstgPipeline.hs`` (3), ``JvmProductionLower.hs`` (1) and
``MstgToJvmClass.hs`` (1). ``ghcd/`` needed no repair (the earlier
``GhcdMcpMain`` fail-closed lane left zero partials there).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix idioms (``xs !! i``, ``last``,
  ``init``, ``read``) reproduced against the pre-change git image and
  flagged by the gate; the post-change tree carries the total forms.
  The pre-change image resolves mechanically: the parent of the
  commit introducing ``Note [Total indexing over guarded lists]``
  (``git log --reverse --format=%H %P -S <marker>`` without ``-n 1``,
  falling back to ``HEAD`` while uncommitted).
* positive (+): the real repaired modules typecheck clean under pinned
  GHC 9.14 ``-fno-code -Wall -Werror -Wincomplete-uni-patterns
  -Wincomplete-record-updates -j2``; a pinned-GHC probe drives the
  real ``MstgTotal`` helpers plus real ``freezeBinary``/``thawBinary``,
  ``freezeText``/``thawText`` and ``toHex``/``fromHex`` round trips
  over boundary inputs; the linter reports zero dangling/duplicate
  Notes.
* negative (-): the gate still flags scratch ``!!``/``last``/``read``
  probes (teeth); the old primitives crash on out-of-range input while
  the new totals return ``Nothing``; truncated/garbage
  ``.bmstg``/``.mstg``/hex inputs fail closed with ``Left`` (zero
  throws).

Out of scope (reported, not edited): 9 pinned guarded ``last``
needles (above); 2266 legacy silent-catchall ``_ ->`` audit items
(the repaired ``_ ->`` backstops are sampled fail-closed, and GHC
``-Wincomplete-uni-patterns``/``-Wincomplete-record-updates``, run
above, is the exhaustiveness proof); 12 advisory cabal ``flags``
items (``-O1 -Wall -Werror`` without the extended warning set is the
documented build line in both cabal comments); sibling-owned missing
modules (``LinkMetadata``, ``JarWriter``, ``JstgToCil``,
``CilDllWriter``, ``NativeHsCpp``, ``NativeUnlit``,
``GhcJvm.Frontend.Paths``) that keep five edited units from linking
standalone in this worktree (verified instead via scratch-stub
typechecks for ``MstgToJvmClass``, ``JvmProductionLower``,
``MiscompileBisector`` and ``UnifiedMstgPhasePipe``); the
pre-existing ``GhcdMcpHs.hs:584`` type mismatch, which is untouched by
this lane and unrelated to totality.
"""

from __future__ import annotations

import importlib.util
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
GHCD = ROOT / "native-hs" / "ghcd"

MARKER = "Total indexing over guarded lists"

# Files this lane repaired to zero partials (plus the new helper).
FOCUS_ZERO = [
    "MstgTotal.hs",
    "MstgEval.hs",
    "MstgCodec.hs",
    "ArtifactAbi.hs",
    "MstgBridge.hs",
    "MiscompileBisector.hs",
    "MstgPipeMain.hs",
    "JvmClosureLower.hs",
    "PureThParser.hs",
    "UnifiedMstgPhasePipe.hs",
    "UnifiedGhcdDaemon.hs",
]

# Guarded `last` sites pinned by test_mstg_core_audit_triad.py: must stay.
PINNED_LASTS = {
    "InTreeMstgPipeline.hs": [
        'last ("-O0" :',
        "last (user : users)",
        "last tops",
    ],
    "JvmProductionLower.hs": ["let (off, op) = last placed"],
    "MstgToJvmClass.hs": ["(chosenType, chosenTmp) = last"],
    "StgMultiTargetDriver.hs": ['last ("-O0" :', "last linkFlags"],
    "StgToMstgDriver.hs": ['last ("-O0" :', "last linkFlags"],
}

# Exact pre-fix idioms (all scanner-flagged before the repair).
OLD_GUARDED_INDEX = (
    "f pts i | i >= 0 && i < length pts -> pts !! i\n"
    "        | otherwise = 0\n"
)
OLD_LAST_INIT = "g (x : xs) = (init (x : xs), last (x : xs))\n"
OLD_READ = 'h s = read s :: Int\n'

# Exact post-fix forms.
NEW_INDEXLIST_DEF = "indexList :: [a] -> Int -> Maybe a"
NEW_NOTE_DEF = "-- Note [Total indexing over guarded lists]"
NEW_SNOC_USE = "case snocView wordsBefore of"
NEW_LASTMAY_USE = "case lastMay alts of"
NEW_HEXDIGIT_USE = "case hexDigitChar"

STRICT_FLAGS = [
    "-fno-code",
    "-Wall",
    "-Werror",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-j2",
]

COMPILE_SUBSET = [
    "MstgTotal.hs",
    "MstgEval.hs",
    "MstgCodec.hs",
    "ArtifactAbi.hs",
    "MstgBridge.hs",
    "MstgPipeMain.hs",
    "JvmClosureLower.hs",
    "PureThParser.hs",
]

POSITIVE_PROBE = r"""module Main where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec
import MstgTotal
import ArtifactAbi (toHex, fromHex)
import System.Exit (exitFailure)
emptyMod :: MstgModule
emptyMod = MstgModule "u" "M" "t" "1" [] [] [] [] [] []
isAgreed :: Bool
isAgreed = and
  [ indexList [1, 2, 3 :: Int] i
      == (if i >= 0 && i < 3 then Just ([1, 2, 3 :: Int] !! i) else Nothing)
  | i <- [-1 .. 4]
  ]
main :: IO ()
main = do
  let roundTrips =
        thawBinary (freezeBinary emptyMod) == Right emptyMod
        && thawText (freezeText emptyMod) == Right emptyMod
        && fromHex (toHex (BS.pack [0 .. 255])) == Right (BS.pack [0 .. 255])
  let totals =
        lastMay [1, 2, 3 :: Int] == Just 3
        && lastMay ([] :: [Int]) == Nothing
        && snocView [1, 2, 3 :: Int] == Just ([1, 2], 3)
        && snocView ([] :: [Int]) == Nothing
        && hexDigitChar 0 == Just '0'
        && hexDigitChar 15 == Just 'f'
        && hexDigitChar 16 == Nothing
        && hexDigitChar (-1) == Nothing
        && isAgreed
  if roundTrips && totals then putStrLn "POSITIVE-OK" else exitFailure
"""

NEGATIVE_PROBE = r"""module Main where
import qualified Data.ByteString as BS
import Control.Exception (SomeException, evaluate, try)
import MstgCodec (thawBinary, thawText)
import ArtifactAbi (fromHex)
import System.Exit (exitFailure)
isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
main :: IO ()
main = do
  outcome <- try (evaluate (and
    [ isLeft (fromHex "0")
    , isLeft (fromHex "zz")
    , isLeft (fromHex "12x4")
    , isLeft (thawBinary BS.empty)
    , isLeft (thawBinary (BS.pack [0x42, 0x4D, 0x53]))
    , isLeft (thawBinary (BS.pack (replicate 64 0x41)))
    , isLeft (thawText BS.empty)
    , isLeft (thawText (BS.pack [0x28, 0x75, 0x6e]))
    , isLeft (thawText (BS.pack [0xFF, 0xFE]))
    ])) :: IO (Either SomeException Bool)
  case outcome of
    Right True -> putStrLn "FAIL-CLOSED"
    _ -> exitFailure
"""


def _load_lint():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", ROOT / "scripts" / "lint_ghc_quality.py"
    )
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load_lint()


def _ghc() -> str:
    import glob as _glob

    cands = sorted(
        _glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _sdk_env() -> dict:
    env = dict(__import__("os").environ)
    if not env.get("SDKROOT"):
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=60,
        )
        sdk = proc.stdout.strip()
        if sdk:
            env["SDKROOT"] = sdk
    return env


def _prefix_commit() -> str:
    """Parent of the commit introducing MARKER; HEAD while uncommitted."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P",
         "-S", MARKER, "--", "native-hs/mstg/MstgTotal.hs"],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120,
    )
    lines = [ln for ln in proc.stdout.splitlines() if ln.strip()]
    if not lines:
        return "HEAD"
    parts = lines[0].split()
    if len(parts) < 2:
        return "HEAD"
    return parts[1]


def _show(rev: str, rel: str) -> str:
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120,
    )
    if proc.returncode != 0:
        raise unittest.SkipTest(f"cannot show {rev}:{rel}")
    return proc.stdout


def _probe_build_and_run(name: str, src: str) -> subprocess.CompletedProcess:
    tmp = Path(tempfile.mkdtemp(prefix="mstg-deep-"))
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    build = subprocess.run(
        [_ghc(), "--make", "-Wall", "-Werror", "-j2",
         "-inative-hs/mstg", "-inative-hs/jstg", str(probe),
         "-outputdir", str(tmp / "out"), "-o", str(tmp / name)],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=600, env=_sdk_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            "%s probe must build:\n%s" % (name, build.stderr[-3000:])
        )
    return subprocess.run(
        [str(tmp / name)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, env=_sdk_env(),
    )


class AuditRegressionTest(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_focus_files_have_no_partials(self) -> None:
        findings, _ = lint.lint_roots([MSTG / f for f in FOCUS_ZERO])
        partials = [f for f in findings if f["rule"] == "partial"]
        self.assertEqual(partials, [],
                         "partial uses remain: %r" % (partials,))

    def test_pinned_last_needles_intact(self) -> None:
        for name, needles in PINNED_LASTS.items():
            text = (MSTG / name).read_text(encoding="utf-8")
            for needle in needles:
                self.assertIn(needle, text, f"{name}: {needle}")

    def test_old_guarded_index_is_scanner_flagged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="mstg-deep-") as tmp:
            probe = Path(tmp) / "OldIdx.hs"
            probe.write_text(
                "module OldIdx where\n" + OLD_GUARDED_INDEX,
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertIn(
                (2, "!!"),
                {(f["line"], f["name"]) for f in findings
                 if f["rule"] == "partial"},
                "gate must flag the old guarded-!! idiom",
            )

    def test_old_last_init_read_are_scanner_flagged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="mstg-deep-") as tmp:
            probe = Path(tmp) / "OldLast.hs"
            probe.write_text(
                "module OldLast where\n" + OLD_LAST_INIT + OLD_READ,
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            names = {f["name"] for f in findings
                     if f["rule"] == "partial"}
            for want in ("last", "init", "read"):
                self.assertIn(want, names,
                              "gate must flag the old %s idiom" % want)

    def test_total_helpers_present_and_old_forms_gone(self) -> None:
        total = (MSTG / "MstgTotal.hs").read_text(encoding="utf-8")
        for name in ("indexList", "lastMay", "snocView", "hexDigitChar"):
            self.assertIn(name, total, "helper %s missing" % name)
        for name in FOCUS_ZERO[1:]:
            text = (MSTG / name).read_text(encoding="utf-8")
            self.assertNotIn("!!", text, "textual !! remains in %s" % name)
        self.assertIn(NEW_SNOC_USE,
                      (MSTG / "PureThParser.hs").read_text(encoding="utf-8"))
        self.assertIn(NEW_LASTMAY_USE,
                      (MSTG / "InTreeMstgPipeline.hs").read_text(
                          encoding="utf-8"))
        self.assertIn(NEW_HEXDIGIT_USE,
                      (MSTG / "MstgCodec.hs").read_text(encoding="utf-8"))
        jvm = (MSTG / "MstgToJvmClass.hs").read_text(encoding="utf-8")
        self.assertNotIn("split !! idx", jvm)
        self.assertNotIn("tmpSlots !! idx", jvm)
        self.assertNotIn("fields !! idx", jvm)
        prod = (MSTG / "JvmProductionLower.hs").read_text(encoding="utf-8")
        self.assertNotIn("args !! 0", prod)
        self.assertNotIn("args !! 1", prod)
        pipe = (MSTG / "UnifiedMstgPhasePipe.hs").read_text(encoding="utf-8")
        self.assertNotIn("tagged !! idx", pipe)
        self.assertNotIn("last alts", (MSTG / "InTreeMstgPipeline.hs")
                         .read_text(encoding="utf-8"))

    def test_prefix_commit_shows_old_idioms(self) -> None:
        pre = _prefix_commit()
        old_codec = _show(pre, "native-hs/mstg/MstgCodec.hs")
        self.assertIn('"0123456789abcdef" !! d', old_codec,
                      "pre-image must carry the old hexDigit idiom")
        old_eval = _show(pre, "native-hs/mstg/MstgEval.hs")
        self.assertIn("Just (read text)", old_eval,
                      "pre-image must carry the old read idiom")
        new_codec = (MSTG / "MstgCodec.hs").read_text(encoding="utf-8")
        self.assertNotIn('"0123456789abcdef" !! d', new_codec)
        new_eval = (MSTG / "MstgEval.hs").read_text(encoding="utf-8")
        self.assertNotIn("Just (read text)", new_eval)

    def test_note_defined_and_gate_clean(self) -> None:
        total = (MSTG / "MstgTotal.hs").read_text(encoding="utf-8")
        self.assertIn(NEW_NOTE_DEF, total, "Note definition missing")
        self.assertIn(NEW_INDEXLIST_DEF, total)
        findings, _ = lint.lint_roots([MSTG, GHCD])
        bad = [f for f in findings
               if f["rule"] in ("note-dangling", "note-duplicate")]
        self.assertEqual(bad, [], "Note xrefs broken: %r" % (bad,))


_INDEX_PREAMBLE = (
    "let indexList xs i = if i < 0 then Nothing else case drop i xs of"
    " { (y : _) -> Just y; [] -> Nothing }"
    " ; oldIdx xs i = if i >= 0 && i < length xs then Just (xs !! i)"
    " else Nothing"
)

_TOTAL_PREAMBLE = (
    "let lastMay xs = case reverse xs of { (y : _) -> Just y; [] -> Nothing }"
    " ; snocView xs = case reverse xs of"
    " { (l : rs) -> Just (reverse rs, l); [] -> Nothing }"
)


class AuditPositiveTest(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_indexlist_matches_guarded_indexing(self) -> None:
        expr = (
            _INDEX_PREAMBLE
            + " in (and [oldIdx xs i == indexList xs i"
              " | xs <- [[], [7 :: Int], [1, 2, 3]]"
              ", i <- [-2, -1, 0, 1, 2, 3, 99]]"
              ", indexList [1, 2, 3 :: Int] 1,"
              " indexList [1, 2, 3 :: Int] 2)"
        )
        proc = subprocess.run(
            [_ghc(), "-e", expr], cwd=str(ROOT),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300, env=_sdk_env(),
        )
        self.assertEqual(proc.returncode, 0,
                         "index probe failed:\n%s" % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(), "(True,Just 2,Just 3)")

    def test_last_init_hexdigit_totals(self) -> None:
        expr = (
            _TOTAL_PREAMBLE
            + " ; hexDigitChar n = case n of"
              " { 0 -> Just '0'; 1 -> Just '1'; 2 -> Just '2'"
              "; 3 -> Just '3'; 4 -> Just '4'; 5 -> Just '5'"
              "; 6 -> Just '6'; 7 -> Just '7'; 8 -> Just '8'"
              "; 9 -> Just '9'; 10 -> Just 'a'; 11 -> Just 'b'"
              "; 12 -> Just 'c'; 13 -> Just 'd'; 14 -> Just 'e'"
              "; 15 -> Just 'f'; _ -> Nothing }"
            + " in (and [(init xs, last xs) == pair"
              " | xs <- [[1 :: Int], [1, 2, 3]]"
              ", let Just pair = snocView xs]"
              ", lastMay [1, 2, 3 :: Int]"
              ", snocView [9 :: Int]"
              ", map hexDigitChar [0, 9, 15])"
        )
        proc = subprocess.run(
            [_ghc(), "-e", expr], cwd=str(ROOT),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300, env=_sdk_env(),
        )
        self.assertEqual(proc.returncode, 0,
                         "total probe failed:\n%s" % proc.stderr[-2000:])
        self.assertEqual(
            proc.stdout.strip(),
            "(True,Just 3,Just ([],9),[Just '0',Just '9',Just 'f'])",
        )

    def test_repaired_subset_wall_werror_clean(self) -> None:
        with tempfile.TemporaryDirectory(prefix="mstg-deep-") as tmp:
            proc = subprocess.run(
                [_ghc(), *STRICT_FLAGS, "-inative-hs/mstg",
                 "-inative-hs/jstg", "--make",
                 *(str(MSTG / f) for f in COMPILE_SUBSET),
                 "-outputdir", tmp],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=600,
                env=_sdk_env(),
            )
        self.assertEqual(proc.returncode, 0,
                         "repaired subset not clean:\n%s"
                         % proc.stderr[-3000:])

    def test_roundtrip_and_helper_probe(self) -> None:
        run = _probe_build_and_run("posprobe", POSITIVE_PROBE)
        self.assertEqual(run.returncode, 0,
                         "round-trip probe failed:\n%s" % run.stderr[-2000:])
        self.assertEqual(run.stdout.strip(), "POSITIVE-OK")


class AuditNegativeTest(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_scanner_flags_bare_partials(self) -> None:
        with tempfile.TemporaryDirectory(prefix="mstg-deep-") as tmp:
            probe = Path(tmp) / "Evil.hs"
            probe.write_text(
                "module Evil where\n"
                "f xs = last xs\n"
                "g xs = head xs !! 0\n"
                "h s = read s\n",
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            names = {f["name"] for f in findings
                     if f["rule"] == "partial"}
            for want in ("last", "head", "!!", "read"):
                self.assertIn(want, names,
                              "gate must flag partial %s" % want)

    def test_indexlist_refuses_out_of_range(self) -> None:
        old = subprocess.run(
            [_ghc(), "-e", "let f xs i = xs !! i in f [1, 2, 3 :: Int] 9"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300, env=_sdk_env(),
        )
        self.assertNotEqual(old.returncode, 0,
                            "direct partial !! must crash on out-of-range")
        new = subprocess.run(
            [_ghc(), "-e",
             _INDEX_PREAMBLE
             + " in (indexList [1, 2, 3 :: Int] 9"
               ", indexList [1, 2, 3 :: Int] (-1)"
               ", indexList ([] :: [Int]) 0)"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300, env=_sdk_env(),
        )
        self.assertEqual(new.returncode, 0,
                         "total indexList must not crash:\n%s"
                         % new.stderr[-2000:])
        self.assertEqual(new.stdout.strip(), "(Nothing,Nothing,Nothing)")

    def test_lastmay_empty_and_read_garbage(self) -> None:
        old_last = subprocess.run(
            [_ghc(), "-e", "let f xs = last xs in f ([] :: [Int])"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300, env=_sdk_env(),
        )
        self.assertNotEqual(old_last.returncode, 0,
                            "direct partial last must crash on empty")
        old_read = subprocess.run(
            [_ghc(), "-e", 'read "12x" :: Int'],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300, env=_sdk_env(),
        )
        self.assertNotEqual(old_read.returncode, 0,
                            "direct partial read must throw on garbage")
        new = subprocess.run(
            [_ghc(), "-e",
             _TOTAL_PREAMBLE
             + " in (lastMay ([] :: [Int]), snocView ([] :: [Int]))"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300, env=_sdk_env(),
        )
        self.assertEqual(new.returncode, 0,
                         "total tails must not crash:\n%s"
                         % new.stderr[-2000:])
        self.assertEqual(new.stdout.strip(), "(Nothing,Nothing)")

    def test_truncated_inputs_fail_closed(self) -> None:
        run = _probe_build_and_run("negprobe", NEGATIVE_PROBE)
        self.assertEqual(run.returncode, 0,
                         "truncated inputs must fail closed:\n%s"
                         % run.stderr[-2000:])
        self.assertEqual(run.stdout.strip(), "FAIL-CLOSED")


if __name__ == "__main__":
    unittest.main()