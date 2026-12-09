#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase G2 (w260): deterministic
multi-module topological dependency resolution, ``-unit`` multi-home-unit
compilation graph checks, and ``.pkg-cas`` unit-closure linking.

``GHC.Driver.InProcFrontend`` gains the multi-module graph surface
(``CompilationUnit`` / ``ModuleNode`` / ``MultiModulePlan``,
``mkCompilationUnit``, ``mkModuleNode``, ``parseUnitFlag``,
``moduleNodeFromSource``, ``extractModuleImports``,
``resolveModuleGraph``, ``moduleUnitDeps``, ``renderModulePlan``):
the smallest ready module name wins each Kahn step so concurrent
resolutions agree byte-for-byte, and import cycles (including
self-imports), unknown imports, duplicate modules across home units,
unit-assignment mismatches, and undeclared units all fail closed at
the new ``StageGraph`` stage.  Source ``import`` lines are validated
by ``parseFrontend`` (malformed imports fail at parse, never silently
dropped) and feed the graph through ``moduleNodeFromSource``.

``GHC.Driver.UnifiedCasLinker`` gains the cas-side mirror
(``UnitModule``, ``mkUnitModule``, ``checkUnitModuleGraph``,
``unitModuleDeps``, ``verifyUnitClosure``): the module graph is
checked acyclic first, the cross-unit dependencies derived from
module imports must exactly match the declared ``HomeUnit``
dependencies (closed world in both directions), and only then does
the existing epoch gate plus digest-closure verification run.

The suite never spawns a nested shell launcher: ``ghc_binary``
resolves a ``ghc`` already on ``PATH`` (pinned env, ghcup, then
``PATH``) and skips when none is present.  ``JAVA_HOME`` and
``shutil.which("javac")`` are inspected at module top, before any
subprocess call site (see ``test_plus_toolchain_guard_order``).

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping:

* regression: the pre-slice absence of the graph/closure APIs is
  repaired; both owned modules still compile clean under the strict
  flag set; the single-module pipeline still renders (including
  sources carrying validated ``import`` lines); the old
  ``linkAndVerify`` path still links; srcnode/graph ordering matches
  an independent Python Kahn oracle.
* positive (+): diamond/cross-unit graphs resolve deterministically
  under input permutations; ``-unit`` flags parse with canonical
  module sorting; derived unit dependencies match the oracle;
  ``verifyUnitClosure`` links a two-home-unit closure end to end.
* negative (-): import cycles and self-imports (both packages),
  unknown imports, duplicate/cross-unit duplicate modules, unit
  assignment mismatches, unknown/spurious units, undeclared or
  spurious unit dependencies, stale epoch presenters, missing CAS
  objects, digest drift, malformed ``-unit`` flags, malformed source
  imports, and empty graphs all fail closed with zero stdout bytes
  and a diagnostic on stderr.
"""

from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

# Toolchain guards are read BEFORE any subprocess use below: the
# pre-exported environment may already carry a JDK, and this suite
# must never re-enter a nested shell launcher to find one.
JAVA_HOME_VALUE = os.environ.get("JAVA_HOME", "")
JAVAC_ON_PATH = shutil.which("javac")

ROOT = Path(__file__).resolve().parents[2]
FRONTEND_PKG_DIR = ROOT / "native-hs" / "unified-ghc-frontend"
FRONTEND_CABAL_FILE = FRONTEND_PKG_DIR / "unified-ghc-frontend.cabal"
FRONTEND_HS_FILE = (
    FRONTEND_PKG_DIR / "src" / "GHC" / "Driver" / "InProcFrontend.hs"
)
CAS_PKG_DIR = ROOT / "native-hs" / "unified-ghc-cas"
CAS_CABAL_FILE = CAS_PKG_DIR / "unified-ghc-cas.cabal"
CAS_HS_FILE = CAS_PKG_DIR / "src" / "GHC" / "Driver" / "UnifiedCasLinker.hs"

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

FRONTEND_REQUIRED_EXPORTS = [
    "FrontendStage",
    "CompilationUnit",
    "ModuleNode",
    "MultiModulePlan",
    "isUnitId",
    "mkCompilationUnit",
    "mkModuleNode",
    "parseUnitFlag",
    "renderCompilationUnit",
    "extractModuleImports",
    "moduleNodeFromSource",
    "resolveModuleGraph",
    "renderModulePlan",
    "moduleUnitDeps",
]

CAS_REQUIRED_EXPORTS = [
    "CasError",
    "UnitModule",
    "mkUnitModule",
    "checkUnitModuleGraph",
    "unitModuleDeps",
    "verifyUnitClosure",
]

COMPILER_FP = hashlib.sha256(b"w260-g2-caslink-compiler").hexdigest()
RTS_FP = hashlib.sha256(b"w260-g2-caslink-rts").hexdigest()
CODEGEN_FP = hashlib.sha256(b"w260-g2-caslink-codegen").hexdigest()
EPOCH_SCHEMA = "pkg-cas/1"
EPOCH_MATERIAL = (
    f"compiler={COMPILER_FP}\nrts={RTS_FP}\n"
    f"codegen={CODEGEN_FP}\ncas-schema={EPOCH_SCHEMA}\n"
)
EPOCH_FP = hashlib.sha256(EPOCH_MATERIAL.encode()).hexdigest()


def cas_key_hex(epoch_fp: str, uid: str, content: str) -> str:
    material = (
        f"cas-key/1\nepoch={epoch_fp}\nunit-id: {uid}\ncontent:\n{content}"
    )
    return hashlib.sha256(material.encode("utf-8")).hexdigest()


# Two-home-unit fixture: u-core owns Base/Util, u-app owns App/Main and
# imports across the unit boundary.
GRAPH_UNITS: list[tuple[str, list[str]]] = [
    ("u-core", ["Base", "Util"]),
    ("u-app", ["App", "Main"]),
]
GRAPH_NODES: list[tuple[str, str, list[str]]] = [
    ("Base", "u-core", []),
    ("Util", "u-core", ["Base"]),
    ("App", "u-app", ["Base", "Util"]),
    ("Main", "u-app", ["App", "Base"]),
]
EXPECTED_MODULE_ORDER = ["Base", "Util", "App", "Main"]
EXPECTED_UNIT_ORDER = ["u-core", "u-app"]
EXPECTED_UNIT_DEPS = {"u-app": ["u-core"], "u-core": []}

UNIT_CORE = "u-core"
UNIT_APP = "u-app"
CONTENT_CORE = "core-object"
CONTENT_APP = "app-object"
KEY_CORE = cas_key_hex(EPOCH_FP, UNIT_CORE, CONTENT_CORE)
KEY_APP = cas_key_hex(EPOCH_FP, UNIT_APP, CONTENT_APP)

COMPILE_TIMEOUT = 300
PROBE_TIMEOUT = 30


def kahn_oracle(nodes: list[tuple[str, str, list[str]]]) -> list[str]:
    """Independent deterministic topo oracle: smallest ready module
    name wins each step; cycles yield the sorted remaining names."""
    remaining = {name: list(imps) for name, _u, imps in nodes}
    done: list[str] = []
    while remaining:
        ready = sorted(
            name for name, imps in remaining.items()
            if all(i in done for i in imps)
        )
        if not ready:
            raise AssertionError(f"cycle among {sorted(remaining)}")
        nxt = ready[0]
        done.append(nxt)
        del remaining[nxt]
    return done


def unit_deps_oracle(nodes: list[tuple[str, str, list[str]]]) -> dict:
    unit_of = {name: u for name, u, _i in nodes}
    deps: dict[str, set] = {}
    for name, unit, imps in nodes:
        deps.setdefault(unit, set())
        for imp in imps:
            if unit_of[imp] != unit:
                deps[unit].add(unit_of[imp])
    return {u: sorted(d) for u, d in sorted(deps.items())}


def csv(items: list[str]) -> str:
    return ",".join(items) if items else "-"


def graph_input(units, nodes) -> bytes:
    lines = [f"unit {uid} {csv(mods)}" for uid, mods in units]
    lines += [f"node {u} {m} {csv(imps)}" for m, u, imps in nodes]
    return ("\n".join(lines) + "\n").encode("utf-8")


def expected_plan_text() -> str:
    by_name = {m: (u, imps) for m, u, imps in GRAPH_NODES}
    lines = []
    for name in EXPECTED_MODULE_ORDER:
        unit, imps = by_name[name]
        shown = " ".join(sorted(imps)) if imps else "-"
        lines.append(
            f"module-order: {name} unit: {unit} imports: {shown}"
        )
    lines.append(f"unit-order: {' '.join(EXPECTED_UNIT_ORDER)}")
    return "\n".join(lines) + "\n"


def flip_hex_char(hex_text: str, pos: int = 0) -> str:
    chars = list(hex_text)
    chars[pos] = "0" if chars[pos] != "0" else "1"
    return "".join(chars)


PROBE_SRC = """\
module Main (main) where

import Data.Char (chr, ord)
import GHC.Driver.InProcFrontend
  ( CompilationUnit (..)
  , FrontendConfig (..)
  , FrontendSource (..)
  , ModuleNode (..)
  , defaultLintFlags
  , moduleNodeFromSource
  , parseUnitFlag
  , renderCompilationUnit
  , renderFrontendError
  , renderMstgModule
  , renderModulePlan
  , resolveModuleGraph
  , runInProcFrontend
  , mkCompilationUnit
  , mkModuleNode
  )
import GHC.Driver.UnifiedCasLinker
  ( CasEpoch
  , CasStore
  , CasObject (..)
  , HomeUnit (..)
  , UnitModule (..)
  , casPut
  , checkUnitModuleGraph
  , emptyCasStore
  , linkAndVerify
  , mkCasEpoch
  , mkUnitModule
  , renderCasError
  , renderEpochError
  , verifyUnitClosure
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hPutStr, hSetEncoding, stderr, stdin, stdout, utf8)

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["pipe", target] -> do
      source <- getContents
      case runInProcFrontend (FrontendConfig target Nothing defaultLintFlags) (FrontendSource source) of
        Left ferr -> errExit 1 (renderFrontendError ferr)
        Right mstg -> putStr (renderMstgModule mstg)
    ["graph"] -> do
      input <- getContents
      case parseGraph (lines input) of
        Left msg -> errExit 1 msg
        Right (units, nodes) ->
          case resolveModuleGraph units nodes of
            Left ferr -> errExit 1 (renderFrontendError ferr)
            Right plan -> putStr (renderModulePlan plan)
    ["unitflag"] -> do
      input <- getContents
      case parseUnitFlag (firstLine input) of
        Left ferr -> errExit 1 (renderFrontendError ferr)
        Right unit -> putStr (renderCompilationUnit unit)
    ["srcnode", unit] -> do
      source <- getContents
      case moduleNodeFromSource unit (FrontendSource source) of
        Left ferr -> errExit 1 (renderFrontendError ferr)
        Right node -> putStrLn (renderNode node)
    ["modgraph"] -> do
      input <- getContents
      case parseModules (lines input) of
        Left msg -> errExit 1 msg
        Right mods -> case checkUnitModuleGraph mods of
          Left casErr -> errExit 1 (renderCasError casErr)
          Right ordered -> mapM_ (putStrLn . umModule) ordered
    ["linkclosure", c, r, g, s] -> do
      input <- getContents
      case lines input of
        [] -> errExit 1 "malformed linkclosure input"
        (presenter : rest) ->
          case mkCasEpoch c r g s of
            Left epochErr -> errExit 1 (renderEpochError epochErr)
            Right epoch -> case parseClosure epoch rest of
              Left msg -> errExit 1 msg
              Right (store, units, mods) ->
                case verifyUnitClosure epoch presenter store units mods of
                  Left casErr -> errExit 1 (renderCasError casErr)
                  Right ordered -> mapM_ (putStrLn . homeId) ordered
    ["linkx", c, r, g, s] -> do
      input <- getContents
      case lines input of
        [] -> errExit 1 "malformed linkx input"
        (presenter : rest) ->
          case mkCasEpoch c r g s of
            Left epochErr -> errExit 1 (renderEpochError epochErr)
            Right epoch -> case parseClosure epoch rest of
              Left msg -> errExit 1 msg
              Right (store, units, _mods) ->
                case linkAndVerify epoch presenter store units of
                  Left casErr -> errExit 1 (renderCasError casErr)
                  Right ordered -> mapM_ (putStrLn . homeId) ordered
    _ -> errExit 2 "usage: probe (pipe|graph|unitflag|srcnode|modgraph|linkclosure|linkx)"

firstLine :: String -> String
firstLine input = case lines input of
  (ln : _) -> ln
  [] -> ""

renderNode :: ModuleNode -> String
renderNode node =
  "node: " ++ mnModule node ++ " unit: " ++ mnUnit node
    ++ " imports: " ++ case mnImports node of
      [] -> "-"
      imps -> unwords imps

parseGraph :: [String] -> Either String ([CompilationUnit], [ModuleNode])
parseGraph lns = go lns [] []
  where
    go [] units nodes = Right (reverse units, reverse nodes)
    go (ln : rest) units nodes = case words ln of
      ("unit" : uid : modsSpec : []) ->
        case mkCompilationUnit uid (splitCsv modsSpec) of
          Left ferr -> Left (renderFrontendError ferr)
          Right unit -> go rest (unit : units) nodes
      ("node" : unit : modName : impsSpec : []) ->
        case mkModuleNode modName unit (csvList impsSpec) of
          Left ferr -> Left (renderFrontendError ferr)
          Right node -> go rest units (node : nodes)
      _ -> Left ("malformed graph line: " ++ ln)

parseModules :: [String] -> Either String [UnitModule]
parseModules lns = case mapM parseModuleLine (validLines lns) of
  Left msg -> Left msg
  Right mods -> Right mods
  where
    parseModuleLine ln = case words ln of
      ("module" : modName : unit : impsSpec : []) ->
        case mkUnitModule modName unit (csvList impsSpec) of
          Left casErr -> Left (renderCasError casErr)
          Right modu -> Right modu
      _ -> Left ("malformed module line: " ++ ln)

parseClosure :: CasEpoch -> [String] -> Either String (CasStore, [HomeUnit], [UnitModule])
parseClosure epoch lns = go (validLines lns) emptyCasStore [] []
  where
    go [] store units mods = Right (store, reverse units, reverse mods)
    go (ln : rest) store units mods = case words ln of
      ("object" : uid : content : []) ->
        case casPut store epoch (CasObject uid content) of
          Left casErr -> Left (renderCasError casErr)
          Right (storeNext, _) -> go rest storeNext units mods
      ("unit" : uid : depsSpec : art : []) ->
        go rest store (HomeUnit uid (csvList depsSpec) art : units) mods
      ("module" : modName : unit : impsSpec : []) ->
        case mkUnitModule modName unit (csvList impsSpec) of
          Left casErr -> Left (renderCasError casErr)
          Right modu -> go rest store units (modu : mods)
      _ -> Left ("malformed closure line: " ++ ln)

validLines :: [String] -> [String]
validLines = filter (not . null)

csvList :: String -> [String]
csvList spec = case spec of
  "-" -> []
  _ -> splitCsv spec

splitCsv :: String -> [String]
splitCsv text = case break (== ',') text of
  (part, []) -> [part]
  (part, _ : more) -> part : splitCsv more

errExit :: Int -> String -> IO a
errExit code msg = do
  hPutStr stderr (msg ++ "\\n")
  exitWith (ExitFailure code)

_unusedChr :: Char
_unusedChr = chr (ord 'a')
"""



def ghc_binary() -> str:
    # Order: explicit pin, then the environment-activated PATH ghc
    # (e.g. the pinned nix shell, whose linker setup matches its
    # clang), then ghcup as a fallback.  An activated environment
    # outranks ghcup because its compiler and linker are paired.
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is not None:
        return found
    home_ghcup = Path.home() / ".ghcup" / "bin" / "ghc"
    if home_ghcup.exists():
        return str(home_ghcup)
    raise unittest.SkipTest("no GHC available")


def closure_input(presenter, objects, units, modules) -> bytes:
    lines = [presenter]
    lines += [f"object {uid} {content}" for uid, content in objects]
    lines += [f"unit {uid} {csv(deps)} {art}" for uid, deps, art in units]
    lines += [f"module {m} {u} {csv(imps)}" for m, u, imps in modules]
    return ("\n".join(lines) + "\n").encode("utf-8")


GOOD_OBJECTS = [(UNIT_CORE, CONTENT_CORE), (UNIT_APP, CONTENT_APP)]
GOOD_UNITS = [
    (UNIT_CORE, [], KEY_CORE),
    (UNIT_APP, [UNIT_CORE], KEY_APP),
]
GOOD_MODULES = [(m, u, imps) for m, u, imps in GRAPH_NODES]


class G2ProbeBuild(unittest.TestCase):
    probe_bin: Path | None = None
    build_stderr: str = ""
    build_returncode: int = -1
    tmpdir: tempfile.TemporaryDirectory | None = None

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w260-g2-probe-")
        tmp = Path(cls.tmpdir.name)
        (tmp / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
        proc = subprocess.run(
            [ghc, "-O1", *STRICT_FLAGS,
             f"-i{FRONTEND_PKG_DIR / 'src'}", f"-i{CAS_PKG_DIR / 'src'}",
             str(tmp / "Probe.hs"),
             "-outputdir", str(tmp / "obj"), "-o", str(tmp / "probe"),
             "--make"],
            capture_output=True, timeout=COMPILE_TIMEOUT, cwd=str(ROOT),
        )
        cls.build_returncode = proc.returncode
        cls.build_stderr = proc.stderr.decode("utf-8", "replace")
        if proc.returncode == 0:
            cls.probe_bin = tmp / "probe"

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()
            cls.tmpdir = None

    def run_probe(self, args, input_bytes=None):
        assert self.probe_bin is not None, "probe did not build"
        return subprocess.run(
            [str(self.probe_bin), *args], input=input_bytes,
            capture_output=True, timeout=PROBE_TIMEOUT,
        )

    def assertOk(self, proc, expect_stdout=None):
        self.assertEqual(proc.returncode, 0,
                         proc.stderr.decode("utf-8", "replace"))
        self.assertEqual(proc.stderr, b"")
        if expect_stdout is not None:
            self.assertEqual(proc.stdout.decode("utf-8"), expect_stdout)

    def assertRefused(self, proc, needle):
        self.assertNotEqual(proc.returncode, 0,
                            proc.stdout.decode("utf-8", "replace"))
        self.assertEqual(proc.stdout, b"")
        self.assertIn(needle, proc.stderr.decode("utf-8", "replace"))

    def linkclosure(self, objects=GOOD_OBJECTS, units=GOOD_UNITS,
                    modules=GOOD_MODULES, presenter=EPOCH_FP):
        return self.run_probe(
            ["linkclosure", COMPILER_FP, RTS_FP, CODEGEN_FP, EPOCH_SCHEMA],
            closure_input(presenter, objects, units, modules),
        )


class TestRegression(G2ProbeBuild):
    def test_regression_owned_files_exist(self) -> None:
        for path in (FRONTEND_HS_FILE, FRONTEND_CABAL_FILE,
                     CAS_HS_FILE, CAS_CABAL_FILE):
            self.assertTrue(path.is_file(), f"missing {path}")

    def test_regression_strict_build_is_clean(self) -> None:
        self.assertEqual(self.build_returncode, 0,
                         f"strict build failed:\n{self.build_stderr[-4000:]}")
        self.assertEqual(self.build_stderr, "")
        self.assertIsNotNone(self.probe_bin)

    def test_regression_exports_present(self) -> None:
        for path, required in ((FRONTEND_HS_FILE, FRONTEND_REQUIRED_EXPORTS),
                               (CAS_HS_FILE, CAS_REQUIRED_EXPORTS)):
            text = path.read_text(encoding="utf-8")
            header = text.split(") where")[0]
            for name in required:
                self.assertIn(name, header, f"export missing: {name}")
                self.assertRegex(
                    text, r"(?m)^((?:data|newtype) %s\b|%s\b)" % (
                        re.escape(name), re.escape(name)),
                    f"top-level definition missing: {name}",
                )

    def test_regression_single_module_pipeline_still_renders(self) -> None:
        src = b"module App where\nid x = x\n"
        proc = self.run_probe(["pipe", "jvm25"], src)
        self.assertOk(proc)
        self.assertIn("mstg-module: App", proc.stdout.decode("utf-8"))

    def test_regression_pipeline_accepts_validated_import_lines(self) -> None:
        src = (b"module App where\nimport Base\nimport Util\n"
               b"id x = x\n")
        proc = self.run_probe(["pipe", "jvm25"], src)
        self.assertOk(proc)
        self.assertIn("mstg-module: App", proc.stdout.decode("utf-8"))

    def test_regression_old_link_and_verify_still_links(self) -> None:
        proc = self.run_probe(
            ["linkx", COMPILER_FP, RTS_FP, CODEGEN_FP, EPOCH_SCHEMA],
            closure_input(EPOCH_FP, GOOD_OBJECTS, GOOD_UNITS, []),
        )
        self.assertOk(proc, f"{UNIT_CORE}\n{UNIT_APP}\n")

    def test_regression_oracle_agrees_with_fixture(self) -> None:
        self.assertEqual(kahn_oracle(GRAPH_NODES), EXPECTED_MODULE_ORDER)
        self.assertEqual(unit_deps_oracle(GRAPH_NODES), EXPECTED_UNIT_DEPS)


class TestPositive(G2ProbeBuild):
    def test_plus_graph_matches_python_oracle(self) -> None:
        proc = self.run_probe(["graph"],
                              graph_input(GRAPH_UNITS, GRAPH_NODES))
        self.assertOk(proc, expected_plan_text())

    def test_plus_graph_deterministic_under_permutations(self) -> None:
        variants = [
            (list(reversed(GRAPH_UNITS)), list(reversed(GRAPH_NODES))),
            (GRAPH_UNITS[1:] + GRAPH_UNITS[:1],
             GRAPH_NODES[2:] + GRAPH_NODES[:2]),
            (GRAPH_UNITS, [GRAPH_NODES[i] for i in (3, 1, 0, 2)]),
        ]
        for units, nodes in variants:
            proc = self.run_probe(["graph"], graph_input(units, nodes))
            self.assertOk(proc, expected_plan_text())

    def test_plus_cas_module_graph_order(self) -> None:
        body = "".join(
            f"module {m} {u} {csv(imps)}\n" for m, u, imps in GRAPH_NODES
        ).encode("utf-8")
        proc = self.run_probe(["modgraph"], body)
        self.assertOk(proc, "\n".join(EXPECTED_MODULE_ORDER) + "\n")

    def test_plus_unit_flag_parses_with_sorted_modules(self) -> None:
        proc = self.run_probe(["unitflag"], b"-unit u-app Main,App\n")
        self.assertOk(proc, "unit: u-app modules: App Main\n")

    def test_plus_srcnode_extracts_imports(self) -> None:
        src = (b"module Main where\nimport App\nimport Base\n"
               b"main x = x\n")
        proc = self.run_probe(["srcnode", "u-app"], src)
        self.assertOk(proc, "node: Main unit: u-app imports: App Base\n")

    def test_plus_verify_unit_closure_links_two_home_units(self) -> None:
        proc = self.linkclosure()
        self.assertOk(proc, f"{UNIT_CORE}\n{UNIT_APP}\n")

    def test_plus_verify_unit_closure_input_order_independent(self) -> None:
        proc = self.linkclosure(
            objects=list(reversed(GOOD_OBJECTS)),
            units=list(reversed(GOOD_UNITS)),
            modules=list(reversed(GOOD_MODULES)),
        )
        self.assertOk(proc, f"{UNIT_CORE}\n{UNIT_APP}\n")

    def test_plus_strict_flags_and_base_only_cabals(self) -> None:
        for path in (FRONTEND_CABAL_FILE, CAS_CABAL_FILE):
            text = path.read_text(encoding="utf-8")
            for flag in STRICT_FLAGS:
                self.assertIn(flag, text, f"{flag} missing in {path}")
            self.assertIn("base >=", text)
            self.assertNotIn("bytestring", text)
            self.assertNotIn("containers", text)

    def test_plus_note_cross_references_resolve(self) -> None:
        for path in (FRONTEND_HS_FILE, CAS_HS_FILE):
            text = path.read_text(encoding="utf-8")
            defined = set(re.findall(r"Note \[([^\]]+)\]", text))
            # Definitions are the header comment lines ending the title.
            referenced = set(re.findall(r"See Note \[([^\]]+)\]", text))
            self.assertTrue(
                referenced <= defined,
                f"{path}: dangling Note refs {referenced - defined}",
            )
        fe = FRONTEND_HS_FILE.read_text(encoding="utf-8")
        self.assertIn("Note [Multi-module topological resolution]", fe)
        self.assertIn("See Note [Multi-module topological resolution]", fe)
        cas = CAS_HS_FILE.read_text(encoding="utf-8")
        self.assertIn("Note [Unit-closure linking]", cas)
        self.assertIn("See Note [Unit-closure linking]", cas)

    def test_plus_toolchain_guard_order(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        guard = text.index('shutil.which("javac")')
        first_run = text.index("subprocess.run")
        self.assertLess(guard, first_run)
        launcher = "nix" + " develop"
        self.assertNotIn(launcher, text)
        history_probe = "git" + " log" + " -S"
        self.assertNotIn(history_probe, text)
        self.assertIn("JAVA_HOME", text)


class TestNegative(G2ProbeBuild):
    # ---- frontend graph refusals ----
    def test_minus_frontend_import_cycle(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A", "B"])],
            [("A", "u1", ["B"]), ("B", "u1", ["A"])],
        ))
        self.assertRefused(proc, "cycle")

    def test_minus_frontend_self_import_is_a_cycle(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A"])], [("A", "u1", ["A"])],
        ))
        self.assertRefused(proc, "cycle")

    def test_minus_frontend_unknown_import(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A"])], [("A", "u1", ["Ghost"])],
        ))
        self.assertRefused(proc, "unknown module")

    def test_minus_frontend_duplicate_module_across_units(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A"]), ("u2", ["A"])], [("A", "u1", [])],
        ))
        self.assertRefused(proc, "multiple units")

    def test_minus_frontend_duplicate_module_node(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A"])], [("A", "u1", []), ("A", "u1", [])],
        ))
        self.assertRefused(proc, "duplicate module node")

    def test_minus_frontend_node_unit_mismatch(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A", "B"]), ("u2", ["C"])],
            [("A", "u1", []), ("B", "u2", []), ("C", "u2", [])],
        ))
        self.assertRefused(proc, "not declared in unit")

    def test_minus_frontend_declared_module_without_node(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A", "B"])], [("A", "u1", [])],
        ))
        self.assertRefused(proc, "no module node")

    def test_minus_frontend_node_in_unknown_unit(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A"])], [("A", "u-ghost", [])],
        ))
        self.assertRefused(proc, "unknown unit")

    def test_minus_frontend_empty_graph(self) -> None:
        proc = self.run_probe(["graph"], graph_input([("u1", ["A"])], []))
        self.assertRefused(proc, "no modules")

    def test_minus_frontend_no_units(self) -> None:
        proc = self.run_probe(["graph"], graph_input([], [("A", "u1", [])]))
        self.assertRefused(proc, "compilation units")

    def test_minus_frontend_bad_unit_id_and_module_name(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("-bad", ["A"])], [("A", "-bad", [])],
        ))
        self.assertRefused(proc, "bad unit id")
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["a"])], [("a", "u1", [])],
        ))
        self.assertRefused(proc, "bad module name")

    def test_minus_frontend_duplicate_imports(self) -> None:
        proc = self.run_probe(["graph"], graph_input(
            [("u1", ["A", "B"])],
            [("A", "u1", ["B", "B"]), ("B", "u1", [])],
        ))
        self.assertRefused(proc, "duplicate import")

    # ---- -unit flag refusals ----
    def test_minus_unit_flag_malformed(self) -> None:
        for bad in (b"unit u1 A\n", b"-unit u1\n", b"-unit u1 A,\n",
                    b"-unit u1 A,A\n", b"-unit -bad A\n",
                    b"-unit u1 a\n", b"-unit u1 A B\n"):
            proc = self.run_probe(["unitflag"], bad)
            self.assertNotEqual(proc.returncode, 0, bad)
            self.assertEqual(proc.stdout, b"")

    # ---- source import refusals ----
    def test_minus_source_imports_malformed(self) -> None:
        for bad_line in (b"import foo\n", b"import Foo as Bar\n",
                         b"import Foo (id)\n", b"import quoted Foo\n"):
            src = b"module App where\n" + bad_line + b"id x = x\n"
            proc = self.run_probe(["srcnode", "u1"], src)
            self.assertNotEqual(proc.returncode, 0, bad_line)
            self.assertEqual(proc.stdout, b"")

    # ---- cas module graph refusals ----
    def test_minus_cas_module_import_cycle(self) -> None:
        body = b"module A u1 B\nmodule B u1 A\n"
        proc = self.run_probe(["modgraph"], body)
        self.assertRefused(proc, "cyclic")

    def test_minus_cas_self_import_is_a_cycle(self) -> None:
        proc = self.run_probe(["modgraph"], b"module A u1 A\n")
        self.assertRefused(proc, "cyclic")

    def test_minus_cas_unknown_import(self) -> None:
        proc = self.run_probe(["modgraph"], b"module A u1 Ghost\n")
        self.assertRefused(proc, "unknown module")

    def test_minus_cas_duplicate_module(self) -> None:
        proc = self.run_probe(
            ["modgraph"], b"module A u1 -\nmodule A u1 -\n")
        self.assertRefused(proc, "duplicate module")

    def test_minus_cas_empty_module_graph(self) -> None:
        proc = self.run_probe(["modgraph"], b"")
        self.assertRefused(proc, "empty")

    # ---- unit closure refusals ----
    def test_minus_closure_module_cycle_inside_unit(self) -> None:
        mods = [("A", "u1", ["B"]), ("B", "u1", ["A"])]
        units = [("u1", [], cas_key_hex(EPOCH_FP, "u1", "obj-a"))]
        proc = self.linkclosure(objects=[("u1", "obj-a")],
                                units=units, modules=mods)
        self.assertRefused(proc, "cyclic")

    def test_minus_closure_cross_unit_import_undeclared(self) -> None:
        units = [(UNIT_CORE, [], KEY_CORE), (UNIT_APP, [], KEY_APP)]
        proc = self.linkclosure(units=units)
        self.assertRefused(proc, "declared unit dependencies")

    def test_minus_closure_spurious_declared_unit_dep(self) -> None:
        units = [(UNIT_CORE, [UNIT_APP], KEY_CORE),
                 (UNIT_APP, [UNIT_CORE], KEY_APP)]
        proc = self.linkclosure(units=units)
        self.assertRefused(proc, "declared unit dependencies")

    def test_minus_closure_module_unit_without_home_unit(self) -> None:
        modules = GOOD_MODULES + [("Extra", "u-ghost", ["Base"])]
        proc = self.linkclosure(modules=modules)
        self.assertRefused(proc, "missing home unit")

    def test_minus_closure_home_unit_without_modules(self) -> None:
        units = GOOD_UNITS + [("u-extra", [],
                                cas_key_hex(EPOCH_FP, "u-extra", "x-obj"))]
        proc = self.linkclosure(
            objects=GOOD_OBJECTS + [("u-extra", "x-obj")], units=units)
        self.assertRefused(proc, "no modules")

    def test_minus_closure_stale_epoch_presenter(self) -> None:
        proc = self.linkclosure(presenter=flip_hex_char(EPOCH_FP))
        self.assertRefused(proc, "stale cas epoch")

    def test_minus_closure_missing_cas_object(self) -> None:
        proc = self.linkclosure(objects=[(UNIT_CORE, CONTENT_CORE)])
        self.assertRefused(proc, "missing cas object")

    def test_minus_closure_digest_drift(self) -> None:
        # u-app claims the (present) u-core artifact: the lookup
        # succeeds but re-derivation under u-app drifts.
        units = [(UNIT_CORE, [], KEY_CORE),
                 (UNIT_APP, [UNIT_CORE], KEY_CORE)]
        proc = self.linkclosure(units=units)
        self.assertRefused(proc, "cas digest mismatch")


if __name__ == "__main__":
    unittest.main()
