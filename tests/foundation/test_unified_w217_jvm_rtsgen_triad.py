# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 217 totality audit across the JVM
lowering slice (Goal 0037 unified-ghc-single-binary).

Owned paths ONLY: ``native-hs/mstg/JvmProductionLower.hs``,
``native-hs/mstg/JvmPureRtsGen.hs``, ``native-hs/mstg/MstgToJvmClass.hs``.

Audit contract (static legs, no toolchain needed): every owned module
compiles under the strict set (``-Wall -Werror -Wcompat``
``-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities``
``-Wredundant-constraints``) on GHC 9.8.4 and GHC 9.14, carries an
explicit export list, calls zero partial Prelude names, and refuses
out-of-contract inputs with ``Left`` (``Maybe``-``Nothing`` for the
internal lookups), fail closed, never a crash.

Regression: the pre-fix text carried two partial ``last``
projections (``encodeCMethod`` end-offset, ``cStdoutOp`` reference
projection), one lazy ``foldl`` (``hexDoubleToWord``) plus one
``Foldable.foldl'`` (``probeBootArchiveJvm`` buckets) with no
version-compatible qualified spelling, and four ``error`` bottoms
(``binOp``/``shiftOp`` catch-alls, both ``shortOrWide`` slot-overflow
arms). The static legs below fail on that text (exact pre-fix
reproducer: the ``last``/``foldl``/``error`` tokens the audit
removed) and pin the byte-level consequence (the GHC 9.8.4 + 9.14
strict typechecks and the live probe markers).

Positive (+): valid boundary inputs across the audited paths -- all
16 embedded RTS classes assemble and self-check (this executes the
total ``shortOrWide`` encoder in ``JvmPureRtsGen`` over every slot
form), every class carries a readable pool count, the branching RTS
classes carry ``StackMapTable``, a 6*7 production kernel lowers end
to end through the total ``binOp`` table, the kernel primop table
covers the binop/shift/convert lanes, and module/class naming stays
under ``mstg/prod``.

Negative (-): malformed inputs fail closed deterministically --
a binder-less module, an unsupported primop, a multi-argument entry,
a truncated class file, and an unknown class lookup are all refused
loudly (``Left`` markers, no silent miscompilation, zero crashes).

Live legs compile a generated probe (written to a tempdir, never
committed) with the strict set, ``-outputdir`` inside the tempdir,
then run it and require every marker above. Zero ``.hi``/``.o``
files may remain under ``native-hs/``.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is broken
in the current environment (ghcup bindists inside ``nix develop``)
transparently gets toolchain-program repair (``-pgmP``/``-pgmc``/
``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the strict
warning set itself is identical everywhere, and a compiler that stays
red even repaired is skipped as unusable.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
MSTG = ROOT / "native-hs" / "mstg"

OWNED = [
    MSTG / "JvmProductionLower.hs",
    MSTG / "JvmPureRtsGen.hs",
    MSTG / "MstgToJvmClass.hs",
]

OWNED_FOLDL_USERS = [
    MSTG / "JvmProductionLower.hs",
    MSTG / "MstgToJvmClass.hs",
]

OWNED_NAMES = {
    "JvmProductionLower.hs": "JvmProductionLower",
    "JvmPureRtsGen.hs": "JvmPureRtsGen",
    "MstgToJvmClass.hs": "MstgToJvmClass",
}

# The exact strict set the audit certifies (mirrors the task statement
# and the live probe below).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

INCLUDE_FLAGS = [
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/driver",
    "-inative-hs/jstg",
]


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if _code_of(raw).strip()
    ]


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
ERROR_RE = re.compile(r"(?<![\w'.])error(?![\w'])")
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
FOLDABLE_FOLDL_RE = re.compile(r"Foldable\.foldl'")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _error_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if ERROR_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            continue
        if "Data.List.foldl'" in code:
            continue
        if FOLDABLE_FOLDL_RE.search(code):
            hits.append("%s:%d: Foldable.foldl': %s"
                        % (path.name, lineno, code.strip()[:120]))
        if BARE_FOLDL_RE.search(code):
            hits.append("%s:%d: bare foldl': %s"
                        % (path.name, lineno, code.strip()[:120]))
        if LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: lazy foldl: %s"
                        % (path.name, lineno, code.strip()[:120]))
    return hits


class UnifiedW217Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All three audited modules exist at their owned paths."""
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing owned module: " + str(path))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[path.name])
                             + r"\s*\(")

    def test_qualified_foldl_spelling(self) -> None:
        """Strict left folds use the 9.8.4/9.14-compatible qualified spelling.

        ``JvmPureRtsGen`` carries no accumulation loop, so its repair
        is the ``Either`` totalization below rather than a fold; the
        two modules that do fold import the qualified spelling.
        """
        for path in OWNED_FOLDL_USERS:
            text = path.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')", text,
                          "qualified foldl' import missing in " + path.name)
        bad: list[str] = []
        for path in OWNED:
            bad.extend(_fold_hits(path))
        self.assertEqual(bad, [], "non-qualified folds: %r" % (bad,))

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across the three modules (static scan)."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_zero_error_bottoms(self) -> None:
        """Zero ``error`` crash sites: every refusal is ``Left``/``Nothing``."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_error_hits(path))
        self.assertEqual(hits, [], "error bottoms: %r" % (hits,))

    def test_lint_partial_and_flags_clean(self) -> None:
        """The repo linter reports no partial/flag/synthetic findings on slice."""
        findings, _ = lint.lint_roots(OWNED)
        bad = [item for item in findings
               if item["rule"] in ("partial", "flags",
                                   "synthetic-kernel-emitter")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_fail_closed_markers(self) -> None:
        """Refusal evidence per module: ``Either``-``Left`` fail-closed sites."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]", text)
            self.assertGreater(len(sites), 1,
                               "too few refusal sites in " + path.name)
        lower = (MSTG / "JvmProductionLower.hs").read_text(encoding="utf-8")
        for marker in ("no binop for", "no shiftop for",
                       "has no top-level bindings"):
            self.assertIn(marker, lower,
                            "fail-closed marker missing: " + marker)
        pure = (MSTG / "JvmPureRtsGen.hs").read_text(encoding="utf-8")
        self.assertIn("refuses: local slot overflow", pure,
                      "total shortOrWide refusal missing in JvmPureRtsGen.hs")
        bridge = (MSTG / "MstgToJvmClass.hs").read_text(encoding="utf-8")
        for marker in ("refuses: local slot overflow",
                       "needs one string argument",
                       "lastMay"):
            self.assertIn(marker, bridge,
                            "fail-closed marker missing: " + marker)


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup fallbacks."""
    cands: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    # job-1646: exists() raises PermissionError when a candidate's parent
    # dir is unreadable; fail closed to the next candidate.
    try:
        if pinned and Path(pinned).exists():
            cands.append(pinned)
    except OSError:
        pass
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    pinned984 = os.environ.get("PINNED_GHC_984")
    try:
        if pinned984 and Path(pinned984).exists():
            cands.append(pinned984)
    except OSError:
        pass
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ("9.14.1", "9.14.0", "9.8.4"):
        probe = home / ver / "bin" / ("ghc-" + ver)
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the next candidate.
        try:
            if probe.is_file():
                cands.append(str(probe))
        except OSError:
            continue
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", proc.stdout)
    return match.group(0) if match else "unknown"


_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment (ghcup bindists inside ``nix
# develop``, where the C toolchain is ``cc``/``cpp`` wrappers and GHC
# forwards ``-Werror`` to the preprocessor, turning the wrapper's
# ``-L`` notices into hard errors). Warning set untouched: these
# flags only select which preprocessor/compiler/assembler/linker
# programs run, and ``-optP-Qunused-arguments`` only silences the
# driver's unused-argument notices under the forwarded ``-Werror``.
_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w217-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    if subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    retry = [ghc, "--make", "-fno-code", "-v0", *_PGM_REPAIR,
             "-c", str(src), "-outputdir", str(objdir)]
    if subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(_PGM_REPAIR)
        return list(_PGM_REPAIR)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _usable_families() -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        repair = _repair_flags_for(binary)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def _strict_typecheck(testcase: unittest.TestCase, ghc: str,
                      repair: list[str], paths: list[Path], objdir: Path,
                      tag: str) -> None:
    """Typecheck owned modules under the strict set (no code; tempdir outdir)."""
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *repair,
               *INCLUDE_FLAGS, "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s typecheck failed for %s:\n%s" % (tag, path.name,
                                                       proc.stderr[-4000:]))


class UnifiedW217Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")

    def test_strict_typecheck_all_families(self) -> None:
        """All three modules typecheck strict-clean on every GHC family present."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair, OWNED,
                    Path(tempfile.mkdtemp(prefix="w217-strict-"))
                    / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc984_strict_compile(self) -> None:
        """The 9.8 leg: the qualified spelling is 9.8-compatible.

        Pre-fix, ``Foldable.foldl'`` was strict but unqualified-portable
        only by accident of scope; the certified spelling is the
        version-compatible ``import qualified Data.List (foldl')``,
        which this leg pins on GHC 9.8.4.
        """
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_typecheck(self, binary, repair, OWNED,
                          Path(tempfile.mkdtemp(prefix="w217-strict98-"))
                          / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """The pinned-toolchain leg: the same spelling compiles strict-clean
        on GHC 9.14 with zero ``last``/``error``/bare-fold tokens."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_typecheck(self, binary, repair, OWNED,
                          Path(tempfile.mkdtemp(prefix="w217-strict914-"))
                          / "strict914-obj", "GHC-9.14")


# The live probe is generated into a tempdir at runtime (never committed):
# it links the three audited modules under the strict set and runs the
# INV-QUAL-007 triad end to end (pure-Haskell, no ``java`` involved).
PROBE_HS = r'''
-- W217 live probe: strict-flags linkage + triad over the audited JVM
-- lowering slice (JvmProductionLower, JvmPureRtsGen, MstgToJvmClass).
-- Generated into a tempdir by the gating test
-- (tests/foundation/test_unified_w217_jvm_rtsgen_triad.py); never committed.
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import JvmProductionLower
  ( ProductionProgram (..)
  , kernelCoverage
  , lowerProductionModule
  , productionJar
  , productionMainClass
  , supportedKernelPrimops
  )
import JvmPureRtsGen (pureRtsClasses, rtsSelfCheck)
import MstgAst
  ( MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRhs (..)
  )
import MstgToJvmClass
  ( JvmProgram (..)
  , classFilePoolCount
  , hasStackMapTable
  , jvmClassBytes
  , sanitize
  )

ident :: String -> MstgIdent
ident name = MstgIdent Nothing Nothing "v" name Nothing Nothing

binder :: String -> MstgBinder
binder name = MstgBinder (ident name) [] Nothing

kernelBody :: [MstgArg] -> MstgOp -> MstgExpr
kernelBody args op = MOp op args [] Nothing

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds = MstgModule
  { mstgUnit = "w217"
  , mstgName = name
  , mstgTarget = "jvm"
  , mstgJstgVersion = "3.0"
  , mstgHeader = []
  , mstgAdvisory = []
  , mstgDataCons = []
  , mstgTyCons = []
  , mstgExternals = []
  , mstgItems = [MBindGroup False binds]
  }

-- 6 * 7 straight-line kernel through the total 'binOp' table.
goodKernel :: MstgModule
goodKernel = mkModule "Kernel"
  [ MstgBind (binder "main")
      (MThunk (kernelBody
        [ MLitArg (NumberLit "int" "6")
        , MLitArg (NumberLit "int" "7")
        ] (MPrimOp "*#")))
  ]

emptyModule :: MstgModule
emptyModule = (mkModule "Empty" []) { mstgItems = [] }

badPrimModule :: MstgModule
badPrimModule = mkModule "BadPrim"
  [ MstgBind (binder "main")
      (MThunk (kernelBody
        [ MLitArg (NumberLit "int" "1") ] (MPrimOp "bogusPrim#")))
  ]

multiArgModule :: MstgModule
multiArgModule = mkModule "MultiArg"
  [ MstgBind (binder "main")
      (MClosure "" "" [] [binder "x", binder "y"]
        (MLit (NumberLit "int" "1")) Nothing Nothing)
  ]

main :: IO ()
main = do
  -- Positive: all 16 embedded RTS classes assemble (total shortOrWide
  -- encodes every slot form across the whole corpus).
  putStrLn ("MARK classes=" ++ show (length pureRtsClasses))
  putStrLn ("MARK selfcheck=" ++ show (and (map snd rtsSelfCheck)))
  -- Positive: every class carries a readable, positive pool count.
  let poolCounts = [classFilePoolCount bytes | (_, bytes) <- pureRtsClasses]
      poolOk = [n | Right n <- poolCounts]
  putStrLn ("MARK poolcount=" ++ show (length poolOk)
    ++ " allpos=" ++ show (not (null poolOk) && all (> 0) poolOk))
  -- Positive: the branching RTS classes carry StackMapTable.
  let findCls name = fromMaybe BS.empty (lookup name pureRtsClasses)
  putStrLn ("MARK smt-thunk="
    ++ show (hasStackMapTable (findCls "bridge/rt/Thunk")))
  putStrLn ("MARK smt-pap=" ++ show (hasStackMapTable (findCls "bridge/rt/Pap")))
  -- Positive: the 6*7 kernel lowers end to end through the total
  -- binOp table, and names the mstg/prod class.
  case lowerProductionModule goodKernel "main" of
    Right prog -> do
      putStrLn ("MARK kernel=ok main=" ++ productionMainClass goodKernel
        ++ " classes=" ++ show (length (prodClasses prog)))
      case productionJar prog of
        Right jar -> putStrLn ("MARK jarbytes=" ++ show (BS.length jar))
        Left err -> putStrLn ("MARK jar=FAIL " ++ take 120 err)
    Left err -> putStrLn ("MARK kernel=FAIL " ++ take 200 err)
  -- Positive: primop table covers the binop/shift/convert lanes and the
  -- coverage boundary names the kernel grammar.
  let want = ["+#", "*#", "uncheckedShiftL#", "int2Word#", "not#", "negateInt#"]
  putStrLn ("MARK primops=" ++ show (all (`elem` supportedKernelPrimops) want))
  putStrLn ("MARK coverage=" ++ show ("straight-line" `isInfixOf` kernelCoverage))
  putStrLn ("MARK sanitize=" ++ show (not (null (sanitize "Main"))))
  -- Negative: binder-less module refused (fail closed, no crash).
  case lowerProductionModule emptyModule "main" of
    Left _ -> putStrLn "MARK empty=refused"
    Right _ -> putStrLn "MARK empty=UNEXPECTED-OK"
  -- Negative: unsupported primop refused.
  case lowerProductionModule badPrimModule "main" of
    Left _ -> putStrLn "MARK badprim=refused"
    Right _ -> putStrLn "MARK badprim=UNEXPECTED-OK"
  -- Negative: multi-argument entry refused.
  case lowerProductionModule multiArgModule "main" of
    Left _ -> putStrLn "MARK multiarg=refused"
    Right _ -> putStrLn "MARK multiarg=UNEXPECTED-OK"
  -- Negative: truncated class file refused by the pool-count reader.
  case classFilePoolCount (BS.pack [0xCA, 0xFE]) of
    Left _ -> putStrLn "MARK poolcount-short=refused"
    Right _ -> putStrLn "MARK poolcount-short=UNEXPECTED-OK"
  -- Negative: unknown class lookup refused.
  case jvmClassBytes (JvmProgram "m" []) "nope" of
    Left _ -> putStrLn "MARK unknownclass=refused"
    Right _ -> putStrLn "MARK unknownclass=UNEXPECTED-OK"
  -- Naming boundary: the production class lives under mstg/prod.
  putStrLn ("MARK prodprefix="
    ++ show (isPrefixOf "mstg/prod/" (productionMainClass goodKernel)
      && isSuffixOf "Kernel" (productionMainClass goodKernel)))
'''

_PROBE_CACHE: dict[str, Path] = {}


def _probe_binary_once(testcase: unittest.TestCase) -> Path:
    """Build the strict-flags probe once per session into a session tempdir.

    Every live leg executes the same binary; the build (flags,
    ``-outputdir`` inside the tempdir) is identical either way.
    """
    families = _usable_families()
    if not families:
        testcase.skipTest("no usable GHC here: probe legs deferred")
    if "9.14" in families:
        ghc, repair = families["9.14"]
    else:
        ghc, repair = families[sorted(families)[0]]
    key = ghc + "|" + ",".join(repair)
    cached = _PROBE_CACHE.get(key)
    if cached is not None and cached.is_file():
        return cached
    tmp = Path(tempfile.mkdtemp(prefix="w217-jvm-rtsgen-"))
    probe = tmp / "ProbeW217.hs"
    probe.write_text(PROBE_HS, encoding="utf-8")
    objdir = tmp / "obj"
    bindir = tmp / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    binary = bindir / "probe-w217"
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *repair,
        *INCLUDE_FLAGS,
        "-main-is", "Main", str(probe),
        "-outputdir", str(objdir), "-o", str(binary),
    ]
    build = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                           text=True, timeout=590)
    testcase.assertEqual(build.returncode, 0,
                         "strict probe build failed:\n" + build.stderr[-4000:])
    _PROBE_CACHE[key] = binary
    return binary


def _probe_output(testcase: unittest.TestCase) -> str:
    binary = _probe_binary_once(testcase)
    proc = subprocess.run([str(binary)], cwd=str(binary.parent.parent),
                          capture_output=True, text=True, timeout=300)
    testcase.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
    return proc.stdout + proc.stderr


class UnifiedW217Probe(unittest.TestCase):

    def test_live_regression_markers(self) -> None:
        """The repaired paths answer live: kernel, RTS corpus, SMT carriers."""
        output = _probe_output(self)
        for marker in ("MARK kernel=ok", "MARK jarbytes=",
                       "MARK classes=16", "MARK selfcheck=True",
                       "MARK smt-thunk=True", "MARK smt-pap=True"):
            self.assertIn(marker, output,
                          "live regression marker missing: " + marker
                          + "\n" + output[-3000:])
        self.assertNotIn("=FAIL", output,
                         "a live leg failed:\n" + output[-3000:])

    def test_live_positive_markers(self) -> None:
        """Valid boundary inputs behave: pool counts, primop lanes, naming."""
        output = _probe_output(self)
        for marker in ("MARK poolcount=16 allpos=True",
                       "MARK primops=True",
                       "MARK coverage=True",
                       "MARK sanitize=True",
                       "MARK prodprefix=True"):
            self.assertIn(marker, output,
                          "live positive marker missing: " + marker
                          + "\n" + output[-3000:])
        self.assertIn("MARK kernel=ok main=mstg/prod/Kernel",
                      output,
                      "kernel naming drifted:\n" + output[-3000:])

    def test_live_negative_markers(self) -> None:
        """Malformed inputs fail closed: five deterministic refusals."""
        output = _probe_output(self)
        for marker in ("MARK empty=refused",
                       "MARK badprim=refused",
                       "MARK multiarg=refused",
                       "MARK poolcount-short=refused",
                       "MARK unknownclass=refused"):
            self.assertIn(marker, output,
                          "live negative marker missing: " + marker
                          + "\n" + output[-3000:])
        self.assertNotIn("UNEXPECTED-OK", output,
                         "a refusal leg lowered unexpectedly")

    def test_no_artifacts_under_native_hs(self) -> None:
        """Zero .hi/.o files remain under native-hs/ (outputdir discipline)."""
        _probe_output(self)
        leftovers = sorted(
            str(p) for p in list((ROOT / "native-hs").rglob("*.hi"))
            + list((ROOT / "native-hs").rglob("*.o")))
        self.assertEqual(leftovers, [], "stray artifacts: %r" % (leftovers,))


if __name__ == "__main__":
    unittest.main()
