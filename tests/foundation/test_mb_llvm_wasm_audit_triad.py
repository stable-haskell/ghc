#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the mb-llvm-wasm audit lane.

Owned scope: ``native-hs/llvm/`` files edited by this lane
(``LlvmBitcodeAst``, ``Adr0033FastccS390xCheck``, ``BitcodeLinter``,
``BitcodeOpt``, ``MstgLlvmMultiLink``, ``MstgToLlvmBitcode``).
``LlvmBitcodeWriter.hs``/``LlvmCastEliminator.hs`` belong to another
lane (pinned untouched by ``test_llvm_phaseb_audit_triad``),
``LlvmPhaseB*`` is pinned by the same suite, and
``CmmLlvmToBitcode``/``LlvmBitcodeDriver`` need a GHC-API source tree
to typecheck. There is no ``native-hs/wasm/`` directory in this tree;
the canonical WasmGC backend lives in ``native-hs/wasmgc/`` (owned by
sibling lanes), so the wasm half of this lane is an audit verdict:
the existing WasmGC foundation triads keep passing unmodified.

Defects fixed in this lane (all in owned files):

* D1 (partial indexing): 32 ``Prelude.!!``/``last``/``init`` uses are
  now total via ``indexList``/``lastMay``/``snocView`` (new helpers in
  ``LlvmBitcodeAst``, see Note [Total Indexing]). Every rewrite is
  behavior-identical on reachable inputs and fail-closed
  (``Nothing``/kept-default/loud ``error`` bottom) otherwise.
* D2 (one-sided guard): the GOT-trampoline call-site rewrite only
  checked ``trampIdxArg t < length cargs``; a negative index argument
  would have thrown ``Prelude.!!`` instead of refusing the rewrite.
  The guard is now two-sided with a total lookup.
* D3 (Note graph): 147 same-file duplicate ``Note`` definitions in
  ``MstgToLlvmBitcode.hs`` (lowercase ``(see Note ...)`` mentions and
  bare ``Note [T]`` continuation lines). Every repeat is now a
  canonical single-line ``See Note [T]``; each title keeps exactly one
  underlined definition.
* D4 (silent wildcards on extensible IR sums): ``isEffectInst``,
  ``isTerminator``, ``instLabels``, ``constsInVal``,
  ``constGlobals``/``constLaunders``/``constRedundant``,
  ``isPtrDest``/``isPtrOperand`` (linter), ``refsInVal``,
  ``refsInConst`` (optimizer), ``valRefs``/``constRefs`` (multi-linker)
  enumerate every ``LlvmInst``/``LlvmValue``/``LlvmType``/``LlvmConst``
  constructor with no wildcard, so a future constructor fails the
  ``-Wall -Werror`` gate until it is classified.

Audit verdict (no edit, pinned by the positive tests below): every
remaining standalone ``_ ->`` in the owned scope is fail-closed
(``Left``/``lowerFail``/``foreignRefuse``/documented ``error``
bottoms), a generic-fallback lowering (``lowerVal``), a
correct-negative predicate (``isSelfTail``/``exprNeedsCap`` over
``AstExpr``, which is owned by another lane), or a resolution-attempt
``Maybe``. The two ``BitcodeSexpr`` display fallbacks (struct-shape
void elements, non-function callee parameter sites) have no failure
channel and roundtrip tests pin their behavior; failure-channel
``Either``/``M`` paths there already refuse loudly.

Triad layout (INV-QUAL-007):

* regression: the pre-fix sources carry partial-Prelude uses in the
  owned set, 147 duplicate Notes in the emitter, the one-sided
  trampoline guard, and wildcard classifiers; the fixed sources carry
  none. Each assertion fails on the pre-fix tree.
* positive (+): valid in-range lookups resolve exactly as before
  (``argTs``/struct slots/overflow lanes), every owned module builds
  ``-Wall -Werror`` clean, and rewritten ``checkTerm`` still flags
  empty/unterminated blocks while accepting terminated ones.
* negative (-): negative and out-of-range indices resolve to
  ``Nothing`` (never a ``Prelude.!!`` crash, exit 0), every ``See
  Note`` reference in the owned set resolves to exactly one
  definition, and no new lint class appears on edited files.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
MSTG = ROOT / "native-hs" / "mstg"
JSTG = ROOT / "native-hs" / "jstg"
SCRIPTS = ROOT / "scripts"

OWNED = (
    "LlvmBitcodeAst.hs",
    "Adr0033FastccS390xCheck.hs",
    "BitcodeLinter.hs",
    "BitcodeOpt.hs",
    "MstgLlvmMultiLink.hs",
    "MstgToLlvmBitcode.hs",
)

LINT_RULES = (
    "partial",
    "note-dangling",
    "note-duplicate",
    "synthetic-kernel-emitter",
    "flags",
)


def _load_lint():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", SCRIPTS / "lint_ghc_quality.py"
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = mod
    spec.loader.exec_module(mod)
    return mod


def _ghc():
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def _owned_findings():
    # Scope the lint like the codegen audit does: owned files are
    # checked with sibling trees visible, so the one Note whose
    # definition lives in ``native-hs/mstg/`` (a scoping artifact of
    # linting ``llvm/`` alone, pinned by the codegen triad) resolves.
    lint = _load_lint()
    findings, _ = lint.lint_roots([LLVM, MSTG])
    return [f for f in findings if Path(f["path"]).name in OWNED]


def _func_span(path: Path, marker: str) -> list[str]:
    lines = path.read_text(encoding="utf-8").splitlines()
    start = next(i for i, l in enumerate(lines) if marker in l)
    span = []
    for line in lines[start:]:
        if span and re.match(r"^[A-Za-z]", line):
            break
        span.append(line)
    return span


PROBE = """\
module Main (main) where

import LlvmBitcodeAst
import BitcodeLinter (lintModule)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("PROBE-FAIL: " ++ msg) >> exitFailure

mkFunc :: [LlvmBlock] -> LlvmFunc
mkFunc body = LlvmFunc
  { funName = "probe"
  , funLinkage = LInternal
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = TyVoid
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just body
  }

mkMod :: LlvmFunc -> LlvmModule
mkMod f = LlvmModule "" "" "" [] [] [f] False

main :: IO ()
main = do
  if indexList ["a", "b"] 1 /= Just "b" then failWith "indexList hit" else pure ()
  if indexList ["a", "b"] 2 /= (Nothing :: Maybe String)
    then failWith "indexList over-range" else pure ()
  if indexList ["a", "b"] (-1) /= (Nothing :: Maybe String)
    then failWith "indexList negative" else pure ()
  if lastMay [1, 2 :: Int] /= Just 2 then failWith "lastMay hit" else pure ()
  if lastMay ([] :: [Int]) /= Nothing then failWith "lastMay empty" else pure ()
  if snocView [1, 2 :: Int] /= Just ([1], 2)
    then failWith "snocView hit" else pure ()
  if snocView ([] :: [Int]) /= Nothing
    then failWith "snocView empty" else pure ()
  putStrLn "index-helpers: total"
  let good = mkMod (mkFunc [LlvmBlock "entry" [IFence AOSeqCst SyncSystem, IRet Nothing]])
      noTerm = mkMod (mkFunc [LlvmBlock "entry" [IFence AOSeqCst SyncSystem]])
      empty = mkMod (mkFunc [LlvmBlock "entry" []])
      showIssues = show . lintModule
  if "LintBadTerminator" `isInfixOf` showIssues good
    then failWith "terminated block flagged"
    else putStrLn "valid-clean: no LintBadTerminator"
  if not ("LintBadTerminator" `isInfixOf` showIssues noTerm)
    then failWith "unterminated block missed"
    else putStrLn "unterminated-flagged: yes"
  if not ("LintBadTerminator" `isInfixOf` showIssues empty)
    then failWith "empty block missed"
    else putStrLn "empty-flagged: yes"
  putStrLn "PROBE-OK"
"""


def _run_probe() -> subprocess.CompletedProcess:
    """Compile and run the totality/behavior probe; needs GHC."""
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
    with tempfile.TemporaryDirectory() as tmp:
        tmpdir = Path(tmp)
        src = tmpdir / "MbAuditProbe.hs"
        src.write_text(PROBE, encoding="utf-8")
        objdir = tmpdir / "obj"
        objdir.mkdir()
        binary = tmpdir / "probe"
        build = subprocess.run(
            [
                ghc, "--make", "-j2", "-O0",
                "-inative-hs/llvm", str(src),
                "-outputdir", str(objdir), "-o", str(binary),
            ],
            capture_output=True, text=True, timeout=280, cwd=str(ROOT),
        )
        if build.returncode != 0:
            raise AssertionError(
                "probe build failed:\n" + build.stdout + build.stderr
            )
        return subprocess.run(
            [str(binary)], capture_output=True, text=True, timeout=120
        )


class RegressionTest(unittest.TestCase):
    def test_total_helpers_defined(self):
        text = (LLVM / "LlvmBitcodeAst.hs").read_text(encoding="utf-8")
        for token in (
            "Note [Total Indexing]",
            "indexList :: [a] -> Int -> Maybe a",
            "lastMay :: [a] -> Maybe a",
            "snocView :: [a] -> Maybe ([a], a)",
        ):
            self.assertIn(token, text, "missing helper: " + token)

    def test_no_partials_owned(self):
        partials = [f for f in _owned_findings() if f["rule"] == "partial"]
        self.assertEqual(partials, [])

    def test_no_duplicate_notes_emitter(self):
        dups = [
            f for f in _owned_findings()
            if f["rule"] == "note-duplicate"
            and Path(f["path"]).name == "MstgToLlvmBitcode.hs"
        ]
        self.assertEqual(dups, [])

    def test_trampoline_two_sided_guard(self):
        text = (LLVM / "BitcodeOpt.hs").read_text(encoding="utf-8")
        self.assertIn("trampIdxArg t >= 0", text)

    def test_effect_classifiers_enumerated(self):
        cases = (
            ("BitcodeOpt.hs", "isEffectInst i = case i of"),
            ("BitcodeLinter.hs", "isTerminator i = case i of"),
            ("BitcodeLinter.hs", "instLabels i = case i of"),
        )
        for name, marker in cases:
            span = _func_span(LLVM / name, marker)
            wilds = [l for l in span if re.match(r"^\s*_\s*->", l)]
            self.assertEqual(wilds, [], name + " keeps a wildcard: %r" % wilds)


class PositiveBehaviorTest(unittest.TestCase):
    def test_owned_modules_wall_werror_clean(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir()
            for name in OWNED:
                target = LLVM / name
                proc = subprocess.run(
                    [
                        ghc, "--make", "-j2", "-fno-code",
                        "-Wall", "-Werror", "-Wcompat",
                        "-Wincomplete-uni-patterns",
                        "-Wincomplete-record-updates",
                        "-inative-hs/llvm", "-inative-hs/jstg",
                        str(target), "-outputdir", str(objdir),
                    ],
                    capture_output=True, text=True, timeout=280,
                    cwd=str(ROOT),
                )
                self.assertEqual(
                    proc.returncode, 0,
                    name + " not -Wall -Werror clean:\n"
                    + proc.stdout + proc.stderr,
                )

    def test_total_helpers_probe(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("index-helpers: total", proc.stdout)
        self.assertIn("PROBE-OK", proc.stdout)

    def test_checkterm_probe(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("valid-clean: no LintBadTerminator", proc.stdout)
        self.assertIn("unterminated-flagged: yes", proc.stdout)
        self.assertIn("empty-flagged: yes", proc.stdout)


class NegativeRefusalTest(unittest.TestCase):
    def test_index_refusals_probe(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("PROBE-FAIL", proc.stderr)
        self.assertIn("PROBE-OK", proc.stdout)

    def test_no_new_lint_classes(self):
        bad = [f for f in _owned_findings() if f["rule"] in LINT_RULES]
        self.assertEqual(bad, [])

    def test_total_indexing_note_defined_once(self):
        text = (LLVM / "LlvmBitcodeAst.hs").read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
        self.assertEqual(
            len(re.findall(r"Note \[Total Indexing\]", bare)), 1,
            "Note [Total Indexing] must be defined exactly once",
        )

    def test_see_note_refs_resolve(self):
        refs = set()
        for name in OWNED:
            for line in (LLVM / name).read_text(encoding="utf-8").splitlines():
                stripped = line.lstrip()
                if not stripped.startswith("--"):
                    continue
                for m in re.finditer(
                    r"See\s+Note\s*\[([^\]\n]+)\]", stripped
                ):
                    refs.add(m.group(1).strip())
        defined = set()
        roots = [r for r in (LLVM, MSTG, JSTG) if r.is_dir()]
        hss: list[Path] = []
        for root in roots:
            hss.extend(root.glob("*.hs"))
        for hs in hss:
            for line in hs.read_text(encoding="utf-8").splitlines():
                stripped = line.lstrip()
                if not stripped.startswith("--"):
                    continue
                redacted = re.sub(
                    r"See\s+Note\s*\[[^\]\n]+\]", "", stripped
                )
                for m in re.finditer(r"Note\s*\[([^\]\n]+)\]", redacted):
                    defined.add(m.group(1).strip())
        for title in sorted(refs):
            self.assertIn(title, defined, "dangling See Note [%s]" % title)


if __name__ == "__main__":
    unittest.main()
