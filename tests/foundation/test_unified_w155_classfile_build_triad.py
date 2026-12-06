# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the unified-w155
classfile build regression (``$MAKE native-classfile-writer-check-build``
red on ``master``).

Defect (``686a39e45`` perf slice, ``O(N log N)`` atom/codegen sweep):
1. ``native-hs/codegen/PureCompilerDaemon.hs`` placed the new
   ``Note [B3 Codegen Atoms Perf]`` plus the ``nubOrdB3`` definition
   between ``import`` lines (definition ahead of
   ``import qualified Data.Map.Strict as Map``), so GHC stops with
   ``[GHC-58481] parse error on input 'import'``.
2. ``native-hs/codegen/StockTestsuiteHc.hs`` did the same ahead of
   ``import Data.Maybe``; ``native-hs/codegen/MstgToRv64Atoms.hs``
   (four helpers ahead of ``import Rv64BinaryEncode``) and
   ``native-hs/codegen/MultiArchNativeCompiler.hs``
   (``isLoaderPrivateB3`` ahead of ``import Rv64ElfEmit``) carry the
   identical layout defect from the same commit.
3. ``native-hs/codegen/PureSourceToJar.hs`` dedented the ``Right docs ->``
   alternative (6 spaces) out of its ``case parseJstgDocsPure ... of``
   block (8 spaces), reattaching it to the outer ``case labeledDocs of``
   over a list scrutinee: ``[GHC-83865]`` type mismatch.
4. ``native-hs/mstg/MstgToJvmClass.hs`` cites
   ``See Note [Emitted-Class Verification Gate]`` whose home is
   ``native-hs/mstg/JvmEmitVerify.hs``; the single-file lint leg of
   ``tests.foundation.test_unified_w149_phase_b1_driver_triad``
   (``DriverFilesPresent.test_lowerer_edit_adds_no_lint_debt``) can never
   resolve a cross-file ``See``, so it reports
   ``('note-dangling', 'Emitted-Class Verification Gate')`` only in the
   single-file run and the shape comparison fails.

Root cause: edits inserted top-level definitions and a comment line
inside regions where Haskell layout is significant (the import block,
a ``case`` alternative column), and a caller used the machine-checked
``See Note [...]`` incantation for a note homed in another file.

Fix (general, owned paths only): move each ``Note`` + helper block
below its module's full import block (the ``Data.Set`` import stays in
the block: ``nubOrdB3`` in the daemon and the hc driver, four helpers
in the rv64 atoms, ``isLoaderPrivateB3`` in the multi-arch compiler);
re-indent ``Right docs ->`` to the inner-alternative column; rephrase
the caller comment to name the gate home without the
``See Note [...]`` pattern (the note keeps its single home in
``JvmEmitVerify.hs``, still referenced 7x from the gate file itself).

Scope (INV-TEST-001..004): only ``native-hs/codegen/``,
``native-hs/mstg/``, and this file change. No upstream ``.T`` file,
golden, threshold, or normalizer is touched; no assertion is weakened.

* regression: the pinned pre-change blobs (loaded via ``git show``, no
  checkout) carry each exact failing-first shape (definition ahead of
  imports, dedented alternative, dangling single-file ``See``); the
  current tree carries none of them;
* positive (``+``): both helpers are defined exactly once below their
  import blocks with all ``See`` references resolving; the caller still
  names the gate home; ``$MAKE native-classfile-writer-check-build``
  and ``$MAKE native-classfile-writer-check`` pass end to end;
* negative (``-``): minimal scratch modules mirroring the import
  sandwich and the dedented alternative are refused by GHC; a scratch
  ``See`` to a nonexistent note still dangles (the gate is not
  neutered); the w149 debt comparison is shape-equal.

Execution note: structural and lint legs are in-process (milliseconds).
The GHC scratch legs need the pinned GHC 9.14 and skip without it.
The ``make`` legs run the repo's own build (minutes) and skip when the
toolchain is absent.

Verified outcome (2026-12-07, this worktree): ``check-build`` passes;
the full ``check`` stops at the pre-existing catch-stm bound-CLI leg
(the plan/ REF lane declines the ``newTVar#`` scrutinee in
``CatchStmEntry.$wentrySuccess``; reproduced with the prebuilt
boot-archive frontend and module-envelope alone, no owned code in the
path). That refusal predates this slice (validator logic from
``1770cd430f``, fixture leg from ``3327d1d16e``) and is owned by the
plan/envelope lane, so it stays explicit here instead of being worked
around from the codegen side.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
MSTG = ROOT / "native-hs" / "mstg"
DAEMON = CODEGEN / "PureCompilerDaemon.hs"
HC = CODEGEN / "StockTestsuiteHc.hs"
JAR = CODEGEN / "PureSourceToJar.hs"
RV64 = CODEGEN / "MstgToRv64Atoms.hs"
MULTI = CODEGEN / "MultiArchNativeCompiler.hs"
LOWER = MSTG / "MstgToJvmClass.hs"
GATE = MSTG / "JvmEmitVerify.hs"

# Pre-change revisions. The classfile breakages ride the B3 perf slice;
# the dangling caller ``See`` rides the Phase B1 gate wiring still
# present at the parent of this slice. Regression legs load both via
# ``git show`` and assert the exact failing-first shape.
_PRE_CHANGE_B3 = "686a39e4563c344a0f844743da2b0a9b29f816d1"
_PRE_CHANGE_GATE_CALLER = "f50d3407a45ef77818aedbc0d50f0878fbb0e5e5"

_GATE_TITLE = "Emitted-Class Verification Gate"
_B3_TITLE = "B3 Codegen Atoms Perf"

_KNOWN_MAKE = Path(
    "/nix/store/531m4zdgqpmqnfqi19y3lj4rnkr98yy0-gnumake-4.4.1/bin/make")
_KNOWN_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc")
_KNOWN_JAVA_HOME = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")


def _run(argv, cwd, timeout=120, env=None):
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd), capture_output=True,
        text=True, timeout=timeout, env=env)


def _blob(rev: str, path: Path) -> str:
    rel = str(path.relative_to(ROOT))
    proc = _run(["git", "show", "%s:%s" % (rev, rel)], cwd=ROOT)
    assert proc.returncode == 0, "git show failed: " + proc.stderr[-500:]
    return proc.stdout


def _import_lines(text: str) -> list[int]:
    return [i for i, line in enumerate(text.splitlines())
            if line.startswith("import ") or line.startswith("import\t")
            or line == "import"]


def _ghc() -> str | None:
    env = os.environ.get("PINNED_GHC")
    if env and Path(env).is_file():
        return env
    if _KNOWN_GHC.is_file():
        return str(_KNOWN_GHC)
    found = shutil.which("ghc")
    if found:
        return found
    return None


def _make() -> str | None:
    env = os.environ.get("MAKE")
    if env and Path(env).is_file():
        return env
    if _KNOWN_MAKE.is_file():
        return str(_KNOWN_MAKE)
    found = shutil.which("gmake")
    if found:
        return found
    return None


def _java_home() -> str | None:
    env = os.environ.get("JAVA_HOME")
    if env and (Path(env) / "bin" / "java").is_file():
        return env
    if (_KNOWN_JAVA_HOME / "bin" / "java").is_file():
        return str(_KNOWN_JAVA_HOME)
    return None


def _lint():
    sys.path.insert(0, str(ROOT / "scripts"))
    try:
        import lint_ghc_quality as lint
    finally:
        sys.path.remove(str(ROOT / "scripts"))
    return lint


class BuildRegression(unittest.TestCase):
    """Failing-first shapes from the pinned pre-change revisions."""

    def test_daemon_def_ahead_of_imports_pre(self) -> None:
        text = _blob(_PRE_CHANGE_B3, DAEMON)
        def_no = text.index("nubOrdB3 = go Set.empty")
        map_no = text.index("import qualified Data.Map.Strict as Map")
        self.assertLess(
            text[:def_no].count("\n"), text[:map_no].count("\n"),
            "pre-change daemon must define nubOrdB3 ahead of an import")

    def test_daemon_imports_first_post(self) -> None:
        text = DAEMON.read_text(encoding="utf-8")
        imports = _import_lines(text)
        self.assertGreater(len(imports), 10, "import block must survive")
        def_no = next(i for i, line in enumerate(text.splitlines())
                      if line.startswith("nubOrdB3 = "))
        self.assertGreater(
            def_no, max(imports),
            "nubOrdB3 must sit below the full import block")

    def test_hc_def_ahead_of_imports_pre(self) -> None:
        text = _blob(_PRE_CHANGE_B3, HC)
        def_no = text.index("nubOrdB3 = go Set.empty")
        maybe_no = text.index("import Data.Maybe (isJust, isNothing)")
        self.assertLess(
            text[:def_no].count("\n"), text[:maybe_no].count("\n"),
            "pre-change hc driver must define nubOrdB3 ahead of an import")

    def test_hc_imports_first_post(self) -> None:
        text = HC.read_text(encoding="utf-8")
        imports = _import_lines(text)
        self.assertGreater(len(imports), 10, "import block must survive")
        def_no = next(i for i, line in enumerate(text.splitlines())
                      if line.startswith("nubOrdB3 = "))
        self.assertGreater(
            def_no, max(imports),
            "nubOrdB3 must sit below the full import block")

    def test_rv64_helpers_ahead_of_imports_pre(self) -> None:
        text = _blob(_PRE_CHANGE_B3, RV64)
        def_no = text.index("nubOrdB3 = go Set.empty")
        imp_no = text.index("import Rv64BinaryEncode")
        self.assertLess(
            text[:def_no].count("\n"), text[:imp_no].count("\n"),
            "pre-change rv64 atoms must define nubOrdB3 ahead of an import")

    def test_rv64_helpers_below_imports_post(self) -> None:
        text = RV64.read_text(encoding="utf-8")
        imports = _import_lines(text)
        for name in ("nubOrdB3 = ", "nubLastB3 = ", "sortNubB3 = ",
                     "reachSetB3 edges = "):
            def_no = next(i for i, line in enumerate(text.splitlines())
                          if line.startswith(name))
            self.assertGreater(
                def_no, max(imports),
                "rv64 helper %r must sit below the full import block" % name)

    def test_multicompiler_filter_ahead_of_imports_pre(self) -> None:
        text = _blob(_PRE_CHANGE_B3, MULTI)
        def_no = text.index(
            "isLoaderPrivateB3 e = e == ghcEntryGotSymbol")
        imp_no = text.index("import Rv64ElfEmit (emitRv64Elf)")
        self.assertLess(
            text[:def_no].count("\n"), text[:imp_no].count("\n"),
            "pre-change multi-arch compiler must define the filter "
            "ahead of an import")

    def test_multicompiler_filter_below_imports_post(self) -> None:
        text = MULTI.read_text(encoding="utf-8")
        imports = _import_lines(text)
        def_no = next(i for i, line in enumerate(text.splitlines())
                      if line.startswith("isLoaderPrivateB3 e = "))
        self.assertGreater(
            def_no, max(imports),
            "isLoaderPrivateB3 must sit below the full import block")

    def test_jar_dedented_alternative_pre(self) -> None:
        text = _blob(_PRE_CHANGE_B3, JAR)
        self.assertIn(
            "\n      Right docs -> case any (\\(modName, _) -> "
            'modName == "Main") docs of',
            text, "pre-change jar must carry the dedented alternative")

    def test_jar_alternative_aligned_post(self) -> None:
        text = JAR.read_text(encoding="utf-8")
        self.assertIn(
            "\n        Right docs -> case any (\\(modName, _) -> "
            'modName == "Main") docs of',
            text, "fixed jar must align Right docs with the inner column")
        self.assertNotIn(
            "\n      Right docs ->", text,
            "no 6-space Right docs alternative may remain")

    def test_lower_note_dangles_pre(self) -> None:
        lint = _lint()
        with tempfile.TemporaryDirectory(prefix="w155-lint-") as tmp:
            base = Path(tmp) / "MstgToJvmClass.hs"
            base.write_text(
                _blob(_PRE_CHANGE_GATE_CALLER, LOWER), encoding="utf-8")
            findings, _ = lint.lint_roots([base])
        names = [(f["rule"], f["name"]) for f in findings]
        self.assertIn(
            ("note-dangling", _GATE_TITLE), names,
            "pre-change caller See must dangle in single-file lint")

    def test_lower_note_clean_post(self) -> None:
        lint = _lint()
        old, _ = lint.lint_roots([LOWER])
        new, _ = lint.lint_roots([GATE, LOWER])
        shape = lambda fs: sorted(
            (f["rule"], f["name"]) for f in fs
            if Path(f["path"]).name == "MstgToJvmClass.hs")
        self.assertEqual(
            shape(new), shape(old),
            "caller wiring must add no lint debt")
        self.assertNotIn(
            ("note-dangling", _GATE_TITLE), shape(old),
            "fixed caller must be single-file lint clean")


class BuildPositive(unittest.TestCase):
    """The repaired tree builds, verifies, and keeps its references."""

    def test_helpers_defined_once_below_imports(self) -> None:
        cases = {DAEMON: (("nubOrdB3", True),),
                 HC: (("nubOrdB3", True),),
                 RV64: (("nubOrdB3", True), ("nubLastB3", True),
                        (("sortNubB3", True)), (("reachSetB3", True))),
                 MULTI: (("isLoaderPrivateB3", False),)}
        for path, names in cases.items():
            text = path.read_text(encoding="utf-8")
            lines = text.splitlines()
            imports = _import_lines(text)
            self.assertGreater(len(imports), 5, str(path))
            for name, needs_set in names:
                sigs = [l for l in lines
                        if l.startswith(name + " :: ")]
                defs = [l for l in lines
                        if l.startswith(name + " = ")
                        or l.startswith(name + " edges = ")
                        or l.startswith(name + " e = ")]
                self.assertEqual(len(sigs), 1, "%s %s" % (path, name))
                self.assertEqual(len(defs), 1, "%s %s" % (path, name))
                self.assertGreater(
                    lines.index(defs[0]), max(imports),
                    "%s %s" % (path, name))
                if needs_set:
                    self.assertIn(
                        "import qualified Data.Set as Set", text,
                        "%s %s" % (path, name))

    def test_b3_notes_resolve_in_file(self) -> None:
        lint = _lint()
        findings, _ = lint.lint_roots([DAEMON, HC, JAR, RV64, MULTI])
        bad = [(f["path"], f["name"]) for f in findings
               if f["rule"] == "note-dangling"
               and f["name"] in (_B3_TITLE,
                                 "HsCodegenCompileSpeed linear module checks",
                                 "HsCodegenCompileSpeed linear argv parsing",
                                 "HsCodegenCompileSpeed allocation-free "
                                 "artifact keys")]
        self.assertEqual(bad, [], "B3/HsCodegen notes must resolve")

    def test_caller_still_names_gate_home(self) -> None:
        text = LOWER.read_text(encoding="utf-8")
        self.assertIn(_GATE_TITLE, text, "caller must keep naming the gate")
        self.assertIn("JvmEmitVerify", text, "caller must name the home")
        self.assertNotIn(
            "See Note [%s]" % _GATE_TITLE, text,
            "caller must not use the single-file-unresolvable incantation")

    def test_make_classfile_writer_check_build(self) -> None:
        make = _make()
        ghc = _ghc()
        if make is None or ghc is None:
            self.skipTest("needs GNU make and pinned GHC 9.14")
        env = dict(os.environ)
        env["PINNED_GHC"] = ghc
        java_home = _java_home()
        if java_home is not None:
            env["JAVA_HOME"] = java_home
        proc = _run([make, "native-classfile-writer-check-build"],
                    cwd=ROOT, timeout=900, env=env)
        self.assertEqual(
            proc.returncode, 0,
            "check-build failed:\n" + proc.stderr[-3000:])

    def test_make_classfile_writer_check(self) -> None:
        make = _make()
        ghc = _ghc()
        java_home = _java_home()
        if make is None or ghc is None or java_home is None:
            self.skipTest("needs GNU make, pinned GHC 9.14, Temurin 25")
        env = dict(os.environ)
        env["PINNED_GHC"] = ghc
        env["JAVA_HOME"] = java_home
        proc = _run([make, "native-classfile-writer-check"],
                    cwd=ROOT, timeout=1500, env=env)
        self.assertEqual(
            proc.returncode, 0,
            "check failed:\n" + proc.stderr[-3000:])


class BuildNegative(unittest.TestCase):
    """The old shapes fail closed; the lint gate still bites."""

    _SANDWICH = """module ImportSandwich (sortTwo) where

import Data.List (sort)

sortTwo :: [Int] -> [Int]
sortTwo = sort

import Data.Maybe (isJust)

hasJust :: Maybe Int -> Bool
hasJust = isJust
"""

    _DEDENTED = """module CaseDedent (findMain) where

findMain :: [(String, Int)] -> Either String Int
findMain labeled = case labeled of
  [] -> Left "empty"
  _ -> case lookup "Main" labeled of
    Nothing -> Left "missing"
    -- short-circuit comment, exactly like the regression
  Just n -> Right n
"""

    _ALIGNED = """module CaseAligned (findMain) where

findMain :: [(String, Int)] -> Either String Int
findMain labeled = case labeled of
  [] -> Left "empty"
  _ -> case lookup "Main" labeled of
    Nothing -> Left "missing"
    -- short-circuit comment, exactly like the fix
    Just n -> Right n
"""

    def _ghc_file(self, module: str, body: str, *flags: str):
        ghc = _ghc()
        if ghc is None:
            self.skipTest("needs pinned GHC 9.14")
        tmp = tempfile.mkdtemp(prefix="w155-ghc-")
        self.addCleanup(shutil.rmtree, tmp, True)
        src = Path(tmp) / (module + ".hs")
        src.write_text(body, encoding="utf-8")
        return _run([ghc, "-fno-code", *flags, str(src)],
                    cwd=tmp, timeout=180)

    def test_import_sandwich_refused(self) -> None:
        proc = self._ghc_file("ImportSandwich", self._SANDWICH)
        self.assertNotEqual(
            proc.returncode, 0, "definition between imports must not parse")
        self.assertIn("parse error", proc.stderr,
                      "GHC must name the parse error:\n" + proc.stderr[-800:])

    def test_dedented_alternative_refused(self) -> None:
        proc = self._ghc_file("CaseDedent", self._DEDENTED)
        self.assertNotEqual(
            proc.returncode, 0, "dedented alternative must not typecheck")
        self.assertIn("Just", proc.stderr,
                      "GHC must blame the stray alternative:\n"
                      + proc.stderr[-800:])

    def test_aligned_alternative_compiles(self) -> None:
        proc = self._ghc_file(
            "CaseAligned", self._ALIGNED,
            "-Wall", "-Werror", "-hide-all-packages", "-package", "base")
        self.assertEqual(
            proc.returncode, 0,
            "aligned alternative must compile -Wall -Werror clean:\n"
            + proc.stderr[-1500:])

    def test_linter_still_catches_real_dangle(self) -> None:
        lint = _lint()
        with tempfile.TemporaryDirectory(prefix="w155-lint-") as tmp:
            probe = Path(tmp) / "Probe.hs"
            probe.write_text(
                "module Probe (x) where\n\n"
                "-- See Note [No Such Note Anywhere].\n"
                "x :: Int\nx = 1\n",
                encoding="utf-8")
            findings, _ = lint.lint_roots([probe])
        self.assertIn(
            ("note-dangling", "No Such Note Anywhere"),
            [(f["rule"], f["name"]) for f in findings],
            "the lint gate must still catch genuine dangling Sees")


if __name__ == "__main__":
    unittest.main()
