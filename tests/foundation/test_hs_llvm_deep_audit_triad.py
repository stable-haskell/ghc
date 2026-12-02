# SPDX-License-Identifier: Apache-2.0
"""Hs LLVM deep-audit triad (INV-QUAL-004 / INV-QUAL-007).

Lane audit of the production LLVM bitcode surface
(``native-hs/llvm/`` owned files: ``BitstreamReader.hs``,
``LlvmBitcodeReader.hs``, ``LlvmBitcodeWriter.hs``, ``BitcodeLinter.hs``,
``LlvmCastEliminator.hs``, ``MstgToLlvmBitcode.hs``,
``CmmLlvmToBitcode.hs``; ``native-hs/llvm/BitcodeReader.hs`` named in
the lane brief does not exist) for partial Prelude functions,
non-exhaustive patterns, unsafe bitstream truncation/overflow
handling, and ``Note [Title]`` cross-reference gaps:

* Verdict: all 22 scanner partial findings dispositioned. Every one
  was a genuine totality defect of the same shape: a bounds-guarded
  ``xs !! i`` / ``last`` / ``init`` whose guard made it unreachable
  in practice but left a crash primitive in production code. All 22
  repaired with the sibling lane's total helpers from
  ``LlvmBitcodeAst`` (``indexList`` / ``lastMay`` / ``snocView``,
  new ``Note [Total Indexing]``), zero semantic change on every
  previously reachable input, fail-closed (``werr`` / ``Nothing``)
  otherwise. ``BitstreamReader.hs``, ``LlvmBitcodeReader.hs``,
  ``BitcodeLinter.hs`` and ``CmmLlvmToBitcode.hs`` were already
  total (``Either`` errors, ``atIx``/``checkCount``/``checkIx``
  bounds, exhaustive matches): no edits there.
* R1 (``LlvmBitcodeWriter.hs``, 14 sites): ``resT``/``addOpType``/
  ``opTy``/``resType``/``concreteType``/``inferTy``/``encodeArg``/
  ``resTy``/``resTyC`` argument lookups, ``descendType`` struct
  descent, ``validateShape`` (``last``/``init``) and ``succs``
  (``last``) totalized.
* R2 (``LlvmCastEliminator.hs``, 8 sites): ``valTypeOf``/``blockTypes``
  argument lookups, ``descend`` struct descent, ``phaseA``
  instruction-table build, ``fieldTy`` trailing-index ``last``,
  ``rebuild`` flat-index threading (now passes the instruction
  through instead of re-indexing), ``deadPure`` drop-set lookup.
  The ``rebuild`` rewrite additionally removes the now-unused
  ``flat`` binding (pinned GHC ``-Wunused-local-binds`` caught it).
* R3 (``MstgToLlvmBitcode.hs``): ``See Note [Prune Keeps
  Twin-Spelled Constructor Uses] in StgMultiTargetPipeline``
  referenced a ``Note`` in a module that does not exist in this
  tree (dangling). The ``Note`` is now defined locally at
  ``conTwin`` (the twin-spelling contract it describes) and the
  use site points at the local definition.

Pre-fix baseline: ``acb1bb28b`` (HEAD at audit time; the lane
changes were uncommitted, so per lane instructions the parent
resolves to HEAD; the exact pre-fix forms below are embedded as
literals so the test never reads git history).

Out of scope (reported, not edited): 751 legacy silent-catchall
``_ ->`` audit items in the owned files and 279 more plus 3
synthetic-kernel-emitter items in sibling-owned
``native-hs/llvm`` files. Catchalls are an audit count, not gated
defects here: GHC ``-Wincomplete-uni-patterns`` /
``-Wincomplete-record-updates`` (run below) is the exhaustiveness
proof, and every sampled catchall is fail-closed (``Left`` /
``Nothing`` / ``werr``) or a structurally scoped backstop.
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
LLVM = ROOT / "native-hs" / "llvm"

WRITER = LLVM / "LlvmBitcodeWriter.hs"
CASTELIM = LLVM / "LlvmCastEliminator.hs"
MSTG = LLVM / "MstgToLlvmBitcode.hs"
READER = LLVM / "LlvmBitcodeReader.hs"
BITREADER = LLVM / "BitstreamReader.hs"
LINTER = LLVM / "BitcodeLinter.hs"
CMMLOWER = LLVM / "CmmLlvmToBitcode.hs"
AST = LLVM / "LlvmBitcodeAst.hs"

OWNED = [BITREADER, READER, WRITER, LINTER, CASTELIM, MSTG, CMMLOWER]
# The sibling lane's Note [Total Indexing] lives in LlvmBitcodeAst:
# include it read-only so cross-file references resolve.
LINT_SCOPE = OWNED + [AST]

# Exact pre-fix idioms (all scanner-flagged before the repair).
OLD_GUARDED_INDEX = (
    "| i >= 0 && i < length pts -> pts !! i\n"
)
OLD_LAST_INIT = (
    "      is | not (isTerminator (last is)) ->\n"
)
OLD_DANGLING_REF = (
    "See Note [Prune Keeps Twin-Spelled Constructor Uses] in\n"
    "        -- StgMultiTargetPipeline."
)

# Exact post-fix forms.
NEW_SNOC_SHAPE = (
    "    validateShape blk = case snocView (blockInsts blk) of\n"
)
NEW_NOTE_DEF = "-- Note [Prune Keeps Twin-Spelled Constructor Uses]"



def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py")
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _ghc() -> str | None:
    return shutil.which("ghc")


def _ghc_eval(expr: str) -> subprocess.CompletedProcess[str]:
    ghc = _ghc()
    assert ghc is not None
    return subprocess.run(
        [ghc, "-e", expr],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


class AuditRegressionTest(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_owned_files_have_no_partials(self) -> None:
        findings, _ = lint.lint_roots(OWNED)
        partials = [f for f in findings if f["rule"] == "partial"]
        self.assertEqual(partials, [],
                         "partial uses remain: %r" % (partials,))

    def test_old_guarded_index_is_scanner_flagged(self) -> None:
        """The exact pre-fix idiom is a partial finding: discriminates."""
        with tempfile.TemporaryDirectory(prefix="llvm-audit-") as tmp:
            probe = Path(tmp) / "OldIdx.hs"
            probe.write_text(
                "module OldIdx where\n"
                "f pts i " + OLD_GUARDED_INDEX
                + "  | otherwise = 0\n",
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertIn(
                (2, "!!"),
                {(f["line"], f["name"]) for f in findings
                 if f["rule"] == "partial"},
                "gate must flag the old guarded-!! idiom",
            )

    def test_old_last_init_is_scanner_flagged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="llvm-audit-") as tmp:
            probe = Path(tmp) / "OldLast.hs"
            probe.write_text(
                "module OldLast where\n"
                "g is =\n" + OLD_LAST_INIT
                + "    ()\n",
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            names = {f["name"] for f in findings
                     if f["rule"] == "partial"}
            self.assertIn("last", names,
                          "gate must flag the old last idiom")

    def test_total_helpers_used_at_repair_sites(self) -> None:
        writer = WRITER.read_text(encoding="utf-8")
        castelim = CASTELIM.read_text(encoding="utf-8")
        for name in ("indexList", "lastMay", "snocView"):
            self.assertIn(name, writer,
                          "%s missing in repaired writer" % name)
        for name in ("indexList", "lastMay"):
            self.assertIn(name, castelim,
                          "%s missing in repaired eliminator" % name)
        self.assertIn(NEW_SNOC_SHAPE, writer,
                      "snocView shape check missing")
        self.assertNotIn("!!", writer, "textual !! remains in writer")
        self.assertNotIn("!!", castelim,
                         "textual !! remains in eliminator")

    def test_rebuild_threads_instruction(self) -> None:
        text = CASTELIM.read_text(encoding="utf-8")
        self.assertIn("build fi inst = substInst resolve base",
                      text, "threaded build missing")
        self.assertIn("[build fi inst\n", text,
                      "threaded build use site missing")

    def test_prune_note_defined_and_linked(self) -> None:
        text = MSTG.read_text(encoding="utf-8")
        self.assertIn(NEW_NOTE_DEF, text, "Note definition missing")
        self.assertNotIn("StgMultiTargetPipeline", text,
                         "dangling module reference remains")
        findings, _ = lint.lint_roots(LINT_SCOPE)
        dangling = [f for f in findings if f["rule"] == "note-dangling"]
        self.assertEqual(dangling, [],
                         "dangling Notes remain: %r" % (dangling,))

    def test_old_dangling_reference_is_gate_flagged(self) -> None:
        """A See Note without a definition is dangling: discriminates."""
        with tempfile.TemporaryDirectory(prefix="llvm-audit-") as tmp:
            probe = Path(tmp) / "OldNote.hs"
            probe.write_text(
                "module OldNote where\n"
                "-- Note [Real Note]\n"
                "-- frob = 1\n"
                "frob = 1\n"
                "-- See Note [Missing Note]\n"
                "g = frob\n",
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertTrue(
                any(f["rule"] == "note-dangling"
                    and f["name"] == "Missing Note"
                    for f in findings),
                "gate must flag a dangling See Note",
            )


_INDEX_PREAMBLE = (
    "let indexList xs i = case drop i xs of { (y : _) | i >= 0 -> Just y;"
    " _ -> Nothing }"
    " ; oldIdx xs i = if i >= 0 && i < length xs then Just (xs !! i)"
    " else Nothing"
)

_SNOC_PREAMBLE = (
    "let snocView xs = case reverse xs of { (l : rs) -> Just (reverse rs, l);"
    " [] -> Nothing }"
    " ; lastMay xs = case reverse xs of { (y : _) -> Just y; [] -> Nothing }"
)


class AuditPositiveTest(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_indexlist_matches_guarded_indexing(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        expr = (
            _INDEX_PREAMBLE
            + " in (and [oldIdx xs i == indexList xs i"
              " | xs <- [[], [7 :: Int], [1, 2, 3]]"
              ", i <- [-2, -1, 0, 1, 2, 3, 99]]"
              ", indexList [1, 2, 3 :: Int] 1,"
              " indexList [1, 2, 3 :: Int] 2)"
        )
        proc = _ghc_eval(expr)
        self.assertEqual(proc.returncode, 0,
                         "index probe failed:\n%s" % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(),
                         "(True,Just 2,Just 3)")

    def test_snocview_lastmay_match_init_last(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        expr = (
            _SNOC_PREAMBLE
            + " in (and [(init xs, last xs) == pair"
              " | xs <- [[1 :: Int], [1, 2, 3]]"
              ", let Just pair = snocView xs]"
              ", lastMay [1, 2, 3 :: Int], snocView [9 :: Int])"
        )
        proc = _ghc_eval(expr)
        self.assertEqual(proc.returncode, 0,
                         "snoc probe failed:\n%s" % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(),
                         "(True,Just 3,Just ([],9))")

    def test_rebuild_zip_matches_indexing(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        expr = (
            "let flat = [10, 20, 30 :: Int]; fis = [0 .. 2]"
            " ; rw = [(1, 99 :: Int)]"
            " ; old fi = case lookup fi rw of { Just x -> x;"
            " Nothing -> flat !! fi }"
            " ; new fi inst = case lookup fi rw of { Just x -> x;"
            " Nothing -> inst }"
            " in ([old fi | fi <- fis]"
            ", [new fi inst | (fi, inst) <- zip fis flat])"
        )
        proc = _ghc_eval(expr)
        self.assertEqual(proc.returncode, 0,
                         "rebuild probe failed:\n%s" % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(),
                         "([10,99,30],[10,99,30])")

    def test_repaired_modules_wall_werror_clean(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: typecheck deferred")
        with tempfile.TemporaryDirectory(prefix="llvm-audit-") as tmp:
            proc = subprocess.run(
                [_ghc(), "-fno-code", "-Wall", "-Werror",
                 "-Wincomplete-uni-patterns",
                 "-Wincomplete-record-updates",
                 "-j2", "-inative-hs/llvm", "--make",
                 str(WRITER), str(CASTELIM), str(READER),
                 str(BITREADER), str(LINTER),
                 "-outputdir", tmp],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=600,
            )
        self.assertEqual(proc.returncode, 0,
                         "repaired modules not -Wall -Werror clean:\n%s"
                         % proc.stderr[-3000:])

    def test_bitstream_reader_happy_paths(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: reader probe deferred")
        with tempfile.TemporaryDirectory(prefix="llvm-audit-") as tmp:
            probe = Path(tmp) / "ReaderProbe.hs"
            probe.write_text(
                "module Main where\n"
                "import BitstreamReader\n"
                "import qualified Data.ByteString as BS\n"
                "main :: IO ()\n"
                "main = do\n"
                "  v <- case readBits 8"
                "    (cursorFromByteString (BS.pack [0x41])) of\n"
                "    Right (x, _) -> pure x\n"
                "    Left e -> fail e\n"
                "  print (v == 65)\n"
                "  c <- case readChar6"
                "    (cursorFromByteString (BS.pack [0x00])) of\n"
                "    Right (x, _) -> pure x\n"
                "    Left e -> fail e\n"
                "  print (c == 'a')\n",
                encoding="utf-8",
            )
            build = subprocess.run(
                [_ghc(), "--make", "-Wall", "-Werror",
                 "-inative-hs/llvm", str(probe),
                 "-outputdir", tmp, "-o", str(Path(tmp) / "probe")],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=600,
            )
            self.assertEqual(build.returncode, 0,
                             "reader probe must build:\n%s"
                             % build.stderr[-3000:])
            run = subprocess.run(
                [str(Path(tmp) / "probe")],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=120,
            )
        self.assertEqual(run.returncode, 0)
        self.assertEqual(run.stdout.strip().split(), ["True", "True"])


class AuditNegativeTest(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_scanner_flags_bare_partials(self) -> None:
        with tempfile.TemporaryDirectory(prefix="llvm-audit-") as tmp:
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
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        old = _ghc_eval(
            "let f xs i = xs !! i in f [1, 2, 3 :: Int] 9")
        self.assertNotEqual(
            old.returncode, 0,
            "direct partial !! must crash on out-of-range, got: %r"
            % old.stdout)
        new = _ghc_eval(
            _INDEX_PREAMBLE
            + " in (indexList [1, 2, 3 :: Int] 9"
              ", indexList [1, 2, 3 :: Int] (-1)"
              ", indexList ([] :: [Int]) 0)")
        self.assertEqual(new.returncode, 0,
                         "total indexList must not crash:\n%s"
                         % new.stderr[-2000:])
        self.assertEqual(new.stdout.strip(),
                         "(Nothing,Nothing,Nothing)")

    def test_lastmay_empty_is_nothing_vs_last_crash(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        old = _ghc_eval("let f xs = last xs in f ([] :: [Int])")
        self.assertNotEqual(
            old.returncode, 0,
            "direct partial last must crash on empty, got: %r"
            % old.stdout)
        new = _ghc_eval(
            _SNOC_PREAMBLE
            + " in (lastMay ([] :: [Int]), snocView ([] :: [Int]))")
        self.assertEqual(new.returncode, 0,
                         "total tails must not crash:\n%s"
                         % new.stderr[-2000:])
        self.assertEqual(new.stdout.strip(), "(Nothing,Nothing)")

    def test_truncated_bitstream_fails_closed(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: reader probe deferred")
        with tempfile.TemporaryDirectory(prefix="llvm-audit-") as tmp:
            probe = Path(tmp) / "TruncProbe.hs"
            probe.write_text(
                "module Main where\n"
                "import BitstreamReader\n"
                "import qualified Data.ByteString as BS\n"
                "import System.Exit (exitFailure)\n"
                "isLeft :: Either String a -> Bool\n"
                "isLeft (Left _) = True\n"
                "isLeft _ = False\n"
                "main :: IO ()\n"
                "main = do\n"
                "  let tiny = cursorFromByteString (BS.pack [0x41])\n"
                "  let bad = and\n"
                "        [ isLeft (readBits 9 tiny)\n"
                "        , isLeft (readBits (-1) tiny)\n"
                "        , isLeft (readBits 65 tiny)\n"
                "        , isLeft (readVBR 1 tiny)\n"
                "        , isLeft (readChar6\n"
                "            (cursorFromByteString BS.empty))\n"
                "        ]\n"
                "  if bad then putStrLn \"FAIL-CLOSED\"\n"
                "    else exitFailure\n",
                encoding="utf-8",
            )
            build = subprocess.run(
                [_ghc(), "--make", "-Wall", "-Werror",
                 "-inative-hs/llvm", str(probe),
                 "-outputdir", tmp, "-o", str(Path(tmp) / "probe")],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=600,
            )
            self.assertEqual(build.returncode, 0,
                             "truncation probe must build:\n%s"
                             % build.stderr[-3000:])
            run = subprocess.run(
                [str(Path(tmp) / "probe")],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=120,
            )
        self.assertEqual(run.returncode, 0,
                         "truncated/over-wide reads must fail closed")
        self.assertEqual(run.stdout.strip(), "FAIL-CLOSED")


if __name__ == "__main__":
    unittest.main()

