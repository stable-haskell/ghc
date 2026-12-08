#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w239 unified-declscc-cli-tail strict totality audit.

Across the eight owned modules of the DeclScc/native-cli tail-totality
slice (Goal 0005, INV-QUAL-004):

* ``native-hs/declscc/DeclSccToMstg.hs``
* ``native-hs/declscc/DeclSccBootWaveBridge.hs``
* ``native-hs/declscc/GhcParserExtractor.hs``
* ``native-hs/declscc/WorkStealingDriver.hs``
* ``native-hs/declscc/DeclSccAbiCasStore.hs``
* ``native-hs/declscc/UnitSymbolResolver.hs``
* ``native-hs/native-cli/EnvelopeMain.hs``
* ``native-hs/native-cli/PipelineTiming.hs``

Audit outcome (this wave): the owned surface is already total -- zero
banned partial Prelude calls (``head``/``tail``/``init``/``last``/
``fromJust``/``!!``/bare ``read``/``maximum``/``minimum``/
``undefined``) in code position, zero lazy ``foldl`` (the single owned
fold is the strict ``Map.foldl'`` action counter), and the only
``error`` bottoms are four guarded internal invariants that never fire
on reachable inputs (``mustLookup``/``slotAt``/hash-failure in
``WorkStealingDriver``, ``selectMethod`` in ``UnitSymbolResolver``).
Every ``Note [...]`` comment is preserved byte-identically. No
``.hs`` file is modified by this wave; the triad pins the audit so
any future partial regresses the gate.

This triad pins:

* regression: source-level totality (no banned partials, no lazy
  folds, exact ``error``-invariant set, byte-identical ``Note``
  titles), working-tree owned bytes identical to the pinned tree,
  and strict dual-GHC builds warning-clean;
* positive: live behavior of the audited paths (cyclic even/odd unit
  compiles with file-split-invariant ``H_sem``, 207-node boot waves,
  total ``declAbiClassOf`` over all eight ``Decl`` constructors,
  exact envelope-CLI pure-function verdicts, exact timing lines);
* negative: fail-closed refusal of malformed inputs (dangling refs,
  duplicate modules, regrouped waves, unknown edits/lanes,
  truncated envelopes, duplicate/clobbering triples, epoch mismatch,
  half-bound epochs).

Pinned revision: ``dac28315aa630cf89a46034008876d041f1cba20``. Every
git expectation is resolved from that revision explicitly -- never
from ``HEAD`` -- so the gate keeps judging the audited tree even
after later commits land.

Known pre-existing finding (outside the owned paths, reported not
fixed): ``native-hs/plan/ModuleEnvelope.hs`` uses the bare
``Data.List.foldl'`` (available only on base >= 4.20), so the
``EnvelopeMain`` dependency closure cannot typecheck under GHC 9.8.4.
The gate pins this as an external-only diagnostic (zero diagnostics
may reference owned paths) instead of weakening the owned 9.8.4
requirement.

Strict checks use ``-fno-code``: every asserted warning fires during
rename/typecheck, so no codegen products are needed and the gate
stays crisp. All ``-outputdir``/``-hidir``/``-odir`` products live in
one shared ``tempfile`` directory per GHC, and the suite asserts ZERO
``.hi``/``.o`` strays under ``native-hs/``.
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

PINNED = "dac28315aa630cf89a46034008876d041f1cba20"

OWNED = [
    "native-hs/declscc/DeclSccToMstg.hs",
    "native-hs/declscc/DeclSccBootWaveBridge.hs",
    "native-hs/declscc/GhcParserExtractor.hs",
    "native-hs/declscc/WorkStealingDriver.hs",
    "native-hs/declscc/DeclSccAbiCasStore.hs",
    "native-hs/declscc/UnitSymbolResolver.hs",
    "native-hs/native-cli/EnvelopeMain.hs",
    "native-hs/native-cli/PipelineTiming.hs",
]

# Owned files whose full dependency closure is strict-clean under
# GHC 9.8.4. EnvelopeMain is excluded here only because its
# non-owned dependency ModuleEnvelope.hs needs base >= 4.20; it is
# covered by test_ghc984_envelope_failure_is_external_only.
OWNED_984_CLEAN = [p for p in OWNED if p != "native-hs/native-cli/EnvelopeMain.hs"]

REQUIRED_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-fno-code",
]

INCLUDES = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/codegen",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/llvm",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
]

PACKAGES = [
    "-package", "ghc",
    "-package", "ghc-boot",
    "-package", "containers",
]

# Banned partials in code position: partial Prelude projections,
# bare read, maximum/minimum, undefined, lazy foldl (foldl' allowed),
# and the !! index operator.
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|maximum|minimum|undefined)\b"
    r"|(?<![\w'])read\b"
    r"|(?<![\w'])foldl(?!')"
    r"|(?<![\w'!])!!(?![\w'!=])"
)

# The four guarded internal invariants: the complete set of bare
# ``error`` bottoms in owned code. Any addition regresses this gate.
ERROR_INVARIANTS = {
    ("native-hs/declscc/WorkStealingDriver.hs",
     'Nothing -> error "WorkStealingDriver: internal invariant violated (dangling reference)"'),
    ("native-hs/declscc/WorkStealingDriver.hs",
     'Nothing -> error "runParallel: slot index out of range"'),
    ("native-hs/declscc/WorkStealingDriver.hs",
     'Left e -> error ("WorkStealingDriver: hash failure: " ++ e)'),
    ("native-hs/declscc/UnitSymbolResolver.hs",
     'Nothing -> error "selectMethod: not a method"'),
}


def safe_isfile(path: str) -> bool:
    try:
        return Path(path).is_file()
    except OSError:
        return False


def find_ghc(version: str) -> str | None:
    """Resolve ``ghc-<version>``; every probe is OSError-guarded."""
    override = os.environ.get("W239_GHC_" + version.replace(".", ""))
    if override and safe_isfile(override):
        return override
    found = shutil.which("ghc-" + version)
    if found and safe_isfile(found):
        return found
    home = os.environ.get("HOME", "")
    if home:
        cand = str(Path(home) / ".ghcup" / "bin" / ("ghc-" + version))
        if safe_isfile(cand):
            return cand
    try:
        store = Path("/nix/store")
        if not store.is_dir():
            return None
        cands = sorted(store.glob("ghc-" + version + "/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    return None


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def strip_comments(src: str) -> str:
    """Drop block/line comments but keep string literals intact."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    return "\n".join(re.sub(r"--.*$", "", line)
                     for line in src.splitlines())


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def git(args: list[str], timeout: int = 120) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", "-C", str(ROOT), *args],
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def resolve_tool(names: list[str]) -> str | None:
    for name in names:
        found = shutil.which(name)
        if found and safe_isfile(found):
            return found
    return None


def ensure_gcc(env: dict[str, str], tmp: Path) -> dict[str, str]:
    """Provide a working ``gcc`` for GHC's CPP/link phases.

    Some shells (notably ``nix develop`` on macOS) leave only the
    Apple ``/usr/bin/gcc`` shim; expose the devshell ``cc``/``clang``
    under the ``gcc`` name in a tempdir shim so GHC's toolchain
    probing succeeds unchanged.
    """
    if resolve_tool(["gcc"]) is not None:
        return env
    cc = resolve_tool(["cc", "clang"])
    if cc is None:
        return env
    shim = tmp / "shim"
    try:
        shim.mkdir(parents=True, exist_ok=True)
        link = shim / "gcc"
        try:
            if not link.is_symlink() and not link.exists():
                os.symlink(cc, link)
        except OSError:
            pass
    except OSError:
        return env
    env = dict(env)
    env["PATH"] = str(shim) + ":" + env.get("PATH", "")
    return env


class PinnedRevisionTest(unittest.TestCase):
    """Regression: the audit judges the pinned tree, never HEAD."""

    def test_pinned_revision_exists(self) -> None:
        proc = git(["cat-file", "-t", PINNED])
        self.assertEqual(proc.returncode, 0, proc.stdout)
        self.assertEqual(proc.stdout.strip(), "commit")

    def test_owned_files_match_pinned_tree(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                proc = git(["show", PINNED + ":" + rel])
                self.assertEqual(proc.returncode, 0, proc.stdout)
                try:
                    working = (ROOT / rel).read_text(encoding="utf-8")
                except OSError as exc:
                    self.fail("cannot read %s: %s" % (rel, exc))
                self.assertEqual(working, proc.stdout,
                                 "owned file drifted from " + PINNED)


class SourceTotalityTest(unittest.TestCase):
    """Regression: already-total source shapes pinned at the source level."""

    def test_no_banned_partials_in_code(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                text = (ROOT / rel).read_text(encoding="utf-8")
                clean = strip_noise(text)
                self.assertEqual(PARTIAL.findall(clean), [],
                                 "partial Prelude call in " + rel)

    def test_scanner_ignores_comments_and_strings(self) -> None:
        # Negative control: the scanner itself must not flag prose.
        sample = (
            '-- head receipt, tail of the list\n'
            'x = "init last fromJust" ++ readFile f\n'
            'y = lsScope -- foldl over binders\n'
        )
        self.assertEqual(PARTIAL.findall(strip_noise(sample)), [])
        # ... while still catching a real partial in code position.
        self.assertEqual(PARTIAL.findall(strip_noise("ys = tail xs\n")),
                         ["tail"])

    def test_no_lazy_foldl(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                text = (ROOT / rel).read_text(encoding="utf-8")
                clean = strip_noise(text).replace("Map.foldl'", "")
                for i, line in enumerate(clean.splitlines(), 1):
                    if line.strip().startswith("import"):
                        continue
                    self.assertNotIn("foldl'", line,
                                     "bare foldl' at %s:%d" % (rel, i))
                    self.assertNotRegex(
                        line, r"(?<![\w'])foldl(?!')",
                        "lazy foldl at %s:%d" % (rel, i))

    def test_no_unqualified_datalist_foldl_import(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                text = (ROOT / rel).read_text(encoding="utf-8")
                self.assertNotRegex(
                    text, r"(?m)^import (qualified )?Data\.List.*foldl'",
                    "Data.List foldl' import in " + rel)

    def test_strict_fold_stays_map_qualified(self) -> None:
        text = (ROOT / "native-hs/declscc/DeclSccAbiCasStore.hs").read_text(
            encoding="utf-8")
        self.assertIn("import Data.Map.Strict (Map)", text)
        self.assertIn("Map.foldl'", text)

    def test_error_bottoms_are_exact_invariants(self) -> None:
        # Comment-only stripping: string literals stay intact so the
        # invariant messages themselves are pinned, not just their
        # shapes.
        found: set[tuple[str, str]] = set()
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            for line in strip_comments(text).splitlines():
                if re.search(r"(?<![\w'])error\b", line):
                    found.add((rel, line.strip()))
        self.assertEqual(found, ERROR_INVARIANTS)

    def test_fail_closed_shapes_present(self) -> None:
        pins = {
            "native-hs/declscc/DeclSccAbiCasStore.hs": [
                "truncated u32 prefix",
                "unknown backend lane",
            ],
            "native-hs/declscc/DeclSccBootWaveBridge.hs": [
                "regroups the canonical waves",
                "inverts the canonical wave order",
                "missing lowering hash",
            ],
            "native-hs/declscc/UnitSymbolResolver.hs": [
                "duplicate modules",
                "duplicate constructor",
                "unknown class",
            ],
            "native-hs/declscc/WorkStealingDriver.hs": [
                "work-stealing lane failed",
            ],
            "native-hs/native-cli/EnvelopeMain.hs": [
                "daemon serve-surface tokens",
                "half-bound epoch pair",
                "--out must not overlap",
            ],
        }
        for rel, needles in pins.items():
            text = (ROOT / rel).read_text(encoding="utf-8")
            for needle in needles:
                with self.subTest(path=rel, needle=needle):
                    self.assertIn(needle, text)

    def test_note_comments_preserved(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                working = (ROOT / rel).read_text(encoding="utf-8")
                proc = git(["show", PINNED + ":" + rel])
                self.assertEqual(proc.returncode, 0, proc.stdout)
                want = sorted(re.findall(r"Note \[([^\]]+)\]", proc.stdout))
                got = sorted(re.findall(r"Note \[([^\]]+)\]", working))
                self.assertNotEqual(want, [],
                                    "pinned tree carries no Note in " + rel)
                self.assertEqual(got, want,
                                 "Note comments changed in " + rel)


class StrictDualGhcBuildTest(unittest.TestCase):
    """Regression: owned files compile warning-clean on both GHCs.

    Every asserted warning fires during rename/typecheck, so
    ``-fno-code`` keeps the gate crisp without 221-module codegen.
    One shared ``-outputdir`` per GHC is reused across the checks.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc984 = find_ghc("9.8.4")
        cls.ghc914 = find_ghc("9.14.1")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w239-declscc-cli-tail-"))
        cls.env = ensure_gcc(dict(os.environ), cls.tmp)
        cls.strict914: subprocess.CompletedProcess[str] | None = None
        cls.strict984: subprocess.CompletedProcess[str] | None = None
        cls.envelope984: subprocess.CompletedProcess[str] | None = None
        if cls.ghc914 is not None:
            obj = cls.tmp / "obj-914"
            obj.mkdir(parents=True, exist_ok=True)
            cls.strict914 = run(
                [cls.ghc914, *REQUIRED_FLAGS, *INCLUDES, *PACKAGES,
                 *OWNED,
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env, timeout=1200)
        if cls.ghc984 is not None:
            obj = cls.tmp / "obj-984"
            obj.mkdir(parents=True, exist_ok=True)
            cls.strict984 = run(
                [cls.ghc984, *REQUIRED_FLAGS, *INCLUDES, *PACKAGES,
                 *OWNED_984_CLEAN,
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env, timeout=1200)
            # The EnvelopeMain closure under 9.8.4: must fail (the
            # pre-existing non-owned ModuleEnvelope.hs foldl'
            # incompatibility) with zero diagnostics in owned files.
            cls.envelope984 = run(
                [cls.ghc984, *REQUIRED_FLAGS, *INCLUDES, *PACKAGES,
                 *OWNED,
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env, timeout=1200)

    def test_both_ghcs_resolved(self) -> None:
        self.assertIsNotNone(self.ghc984, "GHC 9.8.4 not found")
        self.assertIsNotNone(self.ghc914, "GHC 9.14.1 not found")

    def test_strict_ghc914_all_owned(self) -> None:
        self.assertIsNotNone(self.strict914)
        assert self.strict914 is not None
        self.assertEqual(self.strict914.returncode, 0,
                         self.strict914.stdout[-6000:])

    def test_strict_ghc984_declscc_and_timing(self) -> None:
        self.assertIsNotNone(self.strict984)
        assert self.strict984 is not None
        self.assertEqual(self.strict984.returncode, 0,
                         self.strict984.stdout[-6000:])

    def test_ghc984_envelope_failure_is_external_only(self) -> None:
        self.assertIsNotNone(self.envelope984)
        assert self.envelope984 is not None
        self.assertNotEqual(self.envelope984.returncode, 0,
                            "expected the pre-existing 9.8.4 closure "
                            "failure; update this gate if ModuleEnvelope "
                            "was fixed")
        owned_hits = [
            line for line in self.envelope984.stdout.splitlines()
            if re.search(r"native-hs/(declscc|native-cli)/\S+\.hs:\d+",
                         line)]
        self.assertEqual(owned_hits, [],
                         "9.8.4 diagnostics reference owned files: %r"
                         % owned_hits[:5])
        self.assertIn("ModuleEnvelope.hs", self.envelope984.stdout)
        self.assertIn("foldl'", self.envelope984.stdout)

    def test_no_stray_products_under_native_hs(self) -> None:
        strays = []
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            try:
                strays += [str(p) for p in (ROOT / "native-hs").rglob(
                    "*" + suffix)]
            except OSError:
                pass
        self.assertEqual(strays, [])


PROBE_DECL_SCC = r'''import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import SurfaceSyntax
import UnitSymbolResolver
import DeclSccGraph
import DeclSccToMstg
import WorkStealingDriver
import DeclSccBootWaveBridge
import DeclSccWaveScheduler (waveLevels)
import DeclSccAbiCasStore (loadEntryFromDiskBytes)
import GhcParserExtractor (declAbiClassOf, DeclAbiClass (..))
import qualified Data.ByteString as B

mkUnit :: String -> String -> [Module]
mkUnit modA modB =
  [ Module modA Nothing [ImportDecl False False modB Nothing False Nothing]
    [ DSig "evenN" (TFun (TCon "Int") (TCon "Bool"))
    , DVal "evenN" [([PVar "n"], EIf (EInfix "==" (EVar Nothing "n") (ELit (LInt 0))) (ELit (LBool True)) (EApp (EVar Nothing "oddN") (EInfix "-" (EVar Nothing "n") (ELit (LInt 1)))))]
    ]
  , Module modB Nothing [ImportDecl False False modA Nothing False Nothing]
    [ DSig "oddN" (TFun (TCon "Int") (TCon "Bool"))
    , DVal "oddN" [([PVar "n"], EIf (EInfix "==" (EVar Nothing "n") (ELit (LInt 0))) (ELit (LBool False)) (EApp (EVar Nothing "evenN") (EInfix "-" (EVar Nothing "n") (ELit (LInt 1)))))]
    ]
  ]

danglingUnit :: [Module]
danglingUnit =
  [ Module "D" Nothing []
    [ DVal "f" [([PVar "x"], EApp (EVar Nothing "noSuchFn") (EVar Nothing "x"))] ]
  ]

dupUnits :: [Module]
dupUnits = [Module "M" Nothing [] [], Module "M" Nothing [] []]

allDecls :: [Decl]
allDecls =
  [ DData "T" [] [ConDecl "C" []]
  , DNewtype "N" [] (ConDecl "MkN" [TCon "Int"])
  , DTypeSyn "S" [] (TCon "Int")
  , DClass "C" ["a"] [("m", TFun (TCon "Int") (TCon "Bool"))]
  , DInst "C" (TCon "Int") [("m", [([PVar "x"], EVar Nothing "x")])]
  , DSig "s" (TCon "Int")
  , DVal "v" [([], ELit (LInt 1))]
  , DSplice "sp"
  ]

main :: IO ()
main = do
  case (compileModules (mkUnit "Even" "Odd"), compileModules (mkUnit "A" "B")) of
    (Right u1, Right u2) -> do
      putStrLn ("SCHEMES:" ++ show (Map.size (duSchemes u1)))
      putStrLn ("VALUESCCS:" ++ show (duValueSccCount u1))
      let hOf u = case duFullSccs u of (scc:_) -> canonicalSccHash (duResolved u) scc; [] -> "none"
          h1 = hOf u1; h2 = hOf u2
      putStrLn ("HSEMLEN:" ++ show (length h1))
      putStrLn ("SPLITINV:" ++ show (h1 == h2))
    other -> putStrLn ("COMPILE_FAIL:" ++ show other)
  case compileModules danglingUnit of
    Left _ -> putStrLn "DANGLING:LEFT"
    Right _ -> putStrLn "DANGLING:RIGHT"
  case resolveUnit dupUnits of
    Left _ -> putStrLn "DUPMOD:LEFT"
    Right _ -> putStrLn "DUPMOD:RIGHT"
  putStrLn ("ABICLASS:" ++ show (map declAbiClassOf allDecls))
  case planBootWaves of
    Left e -> putStrLn ("WAVES_FAIL:" ++ e)
    Right plan -> do
      putStrLn ("WAVES:" ++ show bootNodeCount ++ ":" ++ show (length (waveLevels plan)))
      case renderBootBlob plan bootAbiHashes207 of
        Left e2 -> putStrLn ("BLOB_FAIL:" ++ e2)
        Right blob -> putStrLn ("BLOB_BYTES:" ++ show (length blob))
      let lvls = waveLevels plan
      case lvls of
        (w1:w2:rest) -> case lowerWaveParallel plan bootAbiHashes207 ((w1 ++ w2) : rest) of
          Left _ -> putStrLn "REGROUP:LEFT"
          Right _ -> putStrLn "REGROUP:RIGHT"
        _ -> putStrLn "REGROUP:SKIP"
      case applyBootEdit BootBodyEdit "Pkg00.d00" bootAbiRecords207 of
        Left e3 -> putStrLn ("EDIT_FAIL:" ++ e3)
        Right recs2 -> case planBootInvalidation bootGraph207 bootAbiRecords207 recs2 of
          Left e4 -> putStrLn ("INV_FAIL:" ++ e4)
          Right cone -> putStrLn ("CONE:" ++ show (Set.toList cone))
      case applyBootEdit BootBodyEdit "No.Such" bootAbiRecords207 of
        Left _ -> putStrLn "EDIT_UNKNOWN:LEFT"
        Right _ -> putStrLn "EDIT_UNKNOWN:RIGHT"
      case verifyBootReexports of
        Left e5 -> putStrLn ("REEXPORT_FAIL:" ++ e5)
        Right pulled -> putStrLn ("REEXPORT:" ++ show (Set.toList pulled))
  case loadEntryFromDiskBytes B.empty of
    Left _ -> putStrLn "TRUNC:LEFT"
    Right _ -> putStrLn "TRUNC:RIGHT"
  case loadEntryFromDiskBytes (B.pack [1,2,3]) of
    Left _ -> putStrLn "TRUNC3:LEFT"
    Right _ -> putStrLn "TRUNC3:RIGHT"
  putStrLn "PROBE_DONE"
'''

ENVELOPE_EXPR = (
    'putStrLn ("DAEMON_CLEAN:" ++ show (hasEnvelopeDaemonToken '
    '["--doc", "a", "--source", "b"])) >> '
    'putStrLn ("DAEMON_FLAG:" ++ show (hasEnvelopeDaemonToken '
    '["--daemon"])) >> '
    'putStrLn ("DAEMON_VALUEPOS:" ++ show (hasEnvelopeDaemonToken '
    '["--doc", "--daemon"])) >> '
    'putStrLn ("ZIP_DUP_SRC:" ++ either (const "LEFT") (const "RIGHT") '
    '(zipTriples ["x", "y"] ["a", "a"] ["p", "q"])) >> '
    'putStrLn ("ZIP_DUP_DOC:" ++ either (const "LEFT") (const "RIGHT") '
    '(zipTriples ["a", "a"] ["x", "y"] ["p", "q"])) >> '
    'putStrLn ("ZIP_DUP_OUT:" ++ either (const "LEFT") (const "RIGHT") '
    '(zipTriples ["x", "y"] ["a", "b"] ["p", "p"])) >> '
    'putStrLn ("ZIP_MISMATCH:" ++ either (const "LEFT") (const "RIGHT") '
    '(zipTriples ["x", "y"] ["a"] ["p", "q"])) >> '
    'putStrLn ("ZIP_CLOBBER:" ++ either (const "LEFT") (const "RIGHT") '
    '(zipTriples ["a"] ["b"] ["a"])) >> '
    'putStrLn ("ZIP_OK:" ++ show (length (either (const []) id '
    '(zipTriples ["a"] ["b"] ["c"])))) >> '
    'putStrLn ("PARSE_MIN:" ++ show (either (const "LEFT") (const "RIGHT") '
    '(parseArgs ["--doc", "a", "--source", "b", "--out", "c", '
    '"--sha256sum", "s"]))) >> '
    'putStrLn ("PARSE_EMPTY:" ++ show (either (const "LEFT") '
    '(const "RIGHT") (parseArgs []))) >> '
    'putStrLn ("PARSE_UNKNOWN:" ++ show (either (const "LEFT") '
    '(const "RIGHT") (parseArgs ["--bogus"]))) >> '
    'putStrLn ("EPOCH_MATCH:" ++ show (checkEnvelopeEpochs '
    '(Config [] Nothing "s" (Just "e") (Just "e") (Just "b") '
    '(Just "b")))) >> '
    'putStrLn ("EPOCH_MISMATCH:" ++ show (either (const "LEFT") '
    '(const "RIGHT") (checkEnvelopeEpochs (Config [] Nothing "s" '
    '(Just "e1") (Just "e2") (Just "b") (Just "b"))))) >> '
    'putStrLn ("EPOCH_HALF:" ++ show (either (const "LEFT") '
    '(const "RIGHT") (checkEnvelopeEpochs (Config [] Nothing "s" '
    '(Just "e") Nothing (Just "b") (Just "b"))))) >> '
    'putStrLn ("DUPS_T:" ++ show (hasDups ["a", "a"])) >> '
    'putStrLn ("DUPS_F:" ++ show (hasDups ["a", "b"]))'
)

TIMING_EXPR = (
    'putStrLn (renderTimingEvent (TimingBegin SchemaBinding 7)) >> '
    'putStrLn (renderTimingEvent (TimingEnd Pruning 9 2 Returned))'
)


class BehaviorProbeTest(unittest.TestCase):
    """Positive/negative live behavior of the audited total paths."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc914 = find_ghc("9.14.1")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w239-declscc-probe-"))
        cls.env = ensure_gcc(dict(os.environ), cls.tmp)
        cls.declscc_out = ""
        cls.envelope_out = ""
        cls.timing_out = ""
        if cls.ghc914 is None:
            return
        probe = cls.tmp / "probe_declscc.hs"
        try:
            probe.write_text(PROBE_DECL_SCC, encoding="utf-8")
        except OSError:
            return
        proc = run(
            [cls.ghc914, "-e", "main",
             *INCLUDES, *PACKAGES, str(probe)],
            cls.env, timeout=900)
        cls.declscc_out = proc.stdout
        proc = run(
            [cls.ghc914, "-e", ENVELOPE_EXPR,
             *INCLUDES, "native-hs/native-cli/EnvelopeMain.hs"],
            cls.env, timeout=900)
        cls.envelope_out = proc.stdout
        proc = run(
            [cls.ghc914, "-e", TIMING_EXPR,
             "-inative-hs/native-cli",
             "native-hs/native-cli/PipelineTiming.hs"],
            cls.env, timeout=600)
        cls.timing_out = proc.stdout

    def require_probe(self) -> None:
        self.assertIsNotNone(self.ghc914, "GHC 9.14.1 not found")
        self.assertIn("PROBE_DONE", self.declscc_out,
                      self.declscc_out[-4000:])

    def lines(self, out: str) -> dict[str, str]:
        got: dict[str, str] = {}
        for line in out.splitlines():
            if ":" in line:
                tag, _, value = line.partition(":")
                got.setdefault(tag, value)
        return got

    def test_positive_cyclic_unit_compiles(self) -> None:
        self.require_probe()
        got = self.lines(self.declscc_out)
        self.assertEqual(got.get("SCHEMES"), "2")
        self.assertEqual(got.get("VALUESCCS"), "1")

    def test_positive_hsem_split_invariant(self) -> None:
        self.require_probe()
        got = self.lines(self.declscc_out)
        self.assertEqual(got.get("HSEMLEN"), "64")
        self.assertEqual(got.get("SPLITINV"), "True")

    def test_positive_abi_class_total(self) -> None:
        self.require_probe()
        got = self.lines(self.declscc_out)
        self.assertEqual(
            got.get("ABICLASS"),
            "[AbiInterface,AbiInterface,AbiInterface,AbiInterface,"
            "AbiInterface,AbiInterface,AbiBody,AbiInterface]")

    def test_positive_boot_waves(self) -> None:
        self.require_probe()
        got = self.lines(self.declscc_out)
        self.assertEqual(got.get("WAVES"), "207:111")
        self.assertEqual(got.get("BLOB_BYTES"), "16415")
        self.assertEqual(got.get("CONE"), '["Pkg00.d00"]')
        self.assertEqual(got.get("REEXPORT"), '["Main:Main.main"]')

    def test_positive_envelope_pure_verdicts(self) -> None:
        self.require_probe()
        got = self.lines(self.envelope_out)
        self.assertEqual(got.get("DAEMON_CLEAN"), "False")
        self.assertEqual(got.get("DAEMON_FLAG"), "True")
        self.assertEqual(got.get("DAEMON_VALUEPOS"), "True")
        self.assertEqual(got.get("ZIP_OK"), "1")
        self.assertEqual(got.get("PARSE_MIN"), '"RIGHT"')
        self.assertEqual(got.get("EPOCH_MATCH"), "Right ()")
        self.assertEqual(got.get("DUPS_T"), "True")
        self.assertEqual(got.get("DUPS_F"), "False")

    def test_positive_timing_rendering_exact(self) -> None:
        self.assertIsNotNone(self.ghc914, "GHC 9.14.1 not found")
        self.assertIn("timing: BEGIN schema-binding monotonic_ns=7",
                      self.timing_out)
        self.assertIn("timing: END pruning monotonic_ns=9 elapsed_ns=2 "
                      "outcome=returned", self.timing_out)

    def test_negative_dangling_and_duplicates_refused(self) -> None:
        self.require_probe()
        got = self.lines(self.declscc_out)
        self.assertEqual(got.get("DANGLING"), "LEFT")
        self.assertEqual(got.get("DUPMOD"), "LEFT")

    def test_negative_wave_and_edit_refusals(self) -> None:
        self.require_probe()
        got = self.lines(self.declscc_out)
        self.assertEqual(got.get("REGROUP"), "LEFT")
        self.assertEqual(got.get("EDIT_UNKNOWN"), "LEFT")

    def test_negative_truncated_envelopes_refused(self) -> None:
        self.require_probe()
        got = self.lines(self.declscc_out)
        self.assertEqual(got.get("TRUNC"), "LEFT")
        self.assertEqual(got.get("TRUNC3"), "LEFT")

    def test_negative_envelope_operand_refusals(self) -> None:
        self.require_probe()
        got = self.lines(self.envelope_out)
        self.assertEqual(got.get("ZIP_DUP_SRC"), "LEFT")
        self.assertEqual(got.get("ZIP_DUP_DOC"), "LEFT")
        self.assertEqual(got.get("ZIP_DUP_OUT"), "LEFT")
        self.assertEqual(got.get("ZIP_MISMATCH"), "LEFT")
        self.assertEqual(got.get("ZIP_CLOBBER"), "LEFT")
        self.assertEqual(got.get("PARSE_EMPTY"), '"LEFT"')
        self.assertEqual(got.get("PARSE_UNKNOWN"), '"LEFT"')
        self.assertEqual(got.get("EPOCH_MISMATCH"), '"LEFT"')
        self.assertEqual(got.get("EPOCH_HALF"), '"LEFT"')


if __name__ == "__main__":
    unittest.main()
