#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase I (w262-07): real boot
``package.conf.d`` parsing, ``-package`` unit-closure resolution with
topological ordering, C FFI object/library link-plan extraction in
``UnifiedPkgDb.hs``, and daemon worker epoch validation in
``UnifiedDaemon.hs`` (``INV-COMP-006/007/008``).

Triad mapping:

* regression: before this slice ``parseConf`` rejected genuine boot
  ``.conf`` files (indented continuation lines, comma-separated
  ``exposed-modules`` with ``from`` re-exports, ``${pkgroot}`` library
  dirs, quoted paths), ``resolveVisibility`` returned no transitive
  dependency closure, no link-plan extraction existed, and no worker
  epoch gate existed. The regression legs pin those exact absences:
  source assertions for the new symbols plus a live parse of a
  boot-shaped ``.conf`` corpus that the old parser refused.
* positive (+): boot-shaped confs parse to unit ids/deps/modules/
  library fields; a concatenated package db parses as a set with
  duplicate refusal; ``-hide-all-packages -package containers``
  resolves the full transitive closure dependencies-first; exposed
  modules flatten in topological unit order; C objects, ``-L`` and
  ``-l`` (joined and separate), frameworks and ``-Wl,`` flags extract
  into a canonical link plan; merging the closure contributes
  ``HS*`` libraries, extra libraries and expanded ``${pkgroot}``
  dirs in static-link order; a well-formed worker pool at the active
  fingerprint and generation validates.
* negative (-): unknown package/unit, dangling dependency, cycle,
  duplicate unit id, malformed conf (bad line, duplicate key),
  dangling ``-L``/``-l``/``-framework`` operands, empty library
  name, unknown link flag or bare operand, and worker failures
  (stale/malformed fingerprint, duplicate worker id, stale
  generation, empty id, negative generation) all fail closed with
  exit 1, zero stdout bytes, and a diagnostic on stderr.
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

ROOT = Path(__file__).resolve().parents[2]
PKG_DIR = ROOT / "native-hs" / "unified-ghc-pkgdb"
HS_FILE = PKG_DIR / "src" / "GHC" / "Driver" / "UnifiedPkgDb.hs"
DAEMON_FILE = (
    ROOT / "native-hs" / "unified-ghc" / "src" / "GHC" / "Driver"
    / "UnifiedDaemon.hs"
)
CABAL_FILE = PKG_DIR / "unified-ghc-pkgdb.cabal"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities",
    "-Wredundant-constraints", "-Wmissing-export-lists",
]

COMPILER_FP = hashlib.sha256(b"w262-pkgdb-compiler").hexdigest()
RTS_FP = hashlib.sha256(b"w262-pkgdb-rts").hexdigest()
SCHEMA = "pkg-cas/1"
EPOCH_FP = hashlib.sha256(
    f"compiler={COMPILER_FP}\nrts={RTS_FP}\ncas-schema={SCHEMA}\n".encode()
).hexdigest()

UID_PRIM = "ghc-prim-0.11.0-aaaa"
UID_RTS = "rts-1.0.2"
UID_BASE = "base-4.19.2.0-bbbb"
UID_CONTAINERS = "containers-0.6.8-cccc"

# Boot-shaped confs: indented continuations, comma module lists with a
# `from` re-export, ${pkgroot} dirs, a quoted haddock path (ignored key).
CONF_PRIM = (
    "name: ghc-prim\n"
    "version: 0.11.0\n"
    "id: ghc-prim-0.11.0-aaaa\n"
    "key: ghc-prim-0.11.0-aaaa\n"
    "license: BSD-3-Clause\n"
    "maintainer:\n"
    "    GHC Team <ghc-team@example.org>\n"
    "exposed: True\n"
    "exposed-modules:\n"
    "    GHC.Prim, GHC.Types\n"
    "import-dirs: ${pkgroot}/../lib/ghc-prim\n"
    "library-dirs: ${pkgroot}/../lib/ghc-prim\n"
    "hs-libraries: HSghc-prim-0.11.0-aaaa\n"
    "depends:\n"
    "\n"
    "haddock-interfaces: \"${pkgroot}/share/doc/ghc-prim.haddock\"\n"
)
CONF_RTS = (
    "name: rts\n"
    "version: 1.0.2\n"
    "id: rts-1.0.2\n"
    "key: rts-1.0.2\n"
    "exposed: True\n"
    "exposed-modules: Rts\n"
    "library-dirs: ${pkgroot}/../lib/rts\n"
    "extra-libraries: m dl\n"
    "frameworks: CoreFoundation\n"
    "depends:\n"
)
CONF_BASE = (
    "name: base\n"
    "version: 4.19.2.0\n"
    "id: base-4.19.2.0-bbbb\n"
    "key: base-4.19.2.0-bbbb\n"
    "synopsis: Core data structures\n"
    "description:\n"
    "    Core types and operations,\n"
    "    plus a second line.\n"
    "\n"
    "exposed: True\n"
    "exposed-modules:\n"
    "    Data.List, Data.Maybe,\n"
    "    GHC.Num.BigNat from ghc-bignum-1.3-8ce1:GHC.Num.BigNat\n"
    "library-dirs:\n"
    "    ${pkgroot}/../lib/base-4.19.2.0-bbbb\n"
    "    /opt/extra/lib\n"
    "hs-libraries: HSbase-4.19.2.0-bbbb\n"
    "extra-libraries: iconv\n"
    "depends: ghc-prim-0.11.0-aaaa rts-1.0.2\n"
)
CONF_CONTAINERS = (
    "name: containers\n"
    "version: 0.6.8\n"
    "id: containers-0.6.8-cccc\n"
    "depends: base-4.19.2.0-bbbb ghc-prim-0.11.0-aaaa\n"
    "exposed: False\n"
    "exposed-modules: Data.Map\n"
)
SAMPLE_DB = [CONF_PRIM, CONF_RTS, CONF_BASE, CONF_CONTAINERS]

COMPILE_TIMEOUT = 300
PROBE_TIMEOUT = 30

PROBE_SRC = r"""module Main (main) where

import GHC.Driver.UnifiedDaemon
  ( WorkerBinding
  , activeDaemonEpoch
  , activeDaemonEpochFingerprint
  , mkWorkerBinding
  , renderWorkerEpochError
  , validateWorkerPool
  , workerId
  )
import GHC.Driver.UnifiedPkgDb
  ( PkgUnit
  , linkPlanForUnits
  , mkPkgEpoch
  , parseLinkArgs
  , parsePackageDb
  , renderLinkPlan
  , renderPkgDbError
  , resolveClosureAndValidate
  , topoOrderedModules
  , unitDepends
  , unitExtraLibraries
  , unitFrameworks
  , unitHsLibraries
  , unitId
  , unitLibraryDirs
  , unitModules
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hPutStr, hSetEncoding, stderr, stdin, stdout, utf8)
import Data.List (intercalate)

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["worker-fp"] -> putStrLn activeDaemonEpochFingerprint
    ("workers" : genTok : specs) -> do
      expectedGen <- case reads genTok of
        [(n, "")] -> return n
        _ -> errExit 1 "bad generation"
      bindings <- mapM mkBinding specs
      case validateWorkerPool activeDaemonEpoch expectedGen bindings of
        Left werr -> errExit 1 (renderWorkerEpochError werr)
        Right pool -> mapM_ (putStrLn . workerId) pool
    ["parse-db"] -> do
      input <- getContents
      case parsePackageDb input of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right units -> mapM_ printUnit units
    ["modules"] -> do
      input <- getContents
      case parsePackageDb input of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right units -> case topoOrderedModules units of
          Left dbErr -> errExit 1 (renderPkgDbError dbErr)
          Right pairs -> mapM_ (\(u, m) -> putStrLn (u ++ ":" ++ m)) pairs
    ("link" : "--" : linkArgs) ->
      case parseLinkArgs linkArgs of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right plan -> putStrLn (unwords (renderLinkPlan plan))
    ("linkunits" : pkgroot : compiler : rts : schema : "--" : linkArgs) -> do
      input <- getContents
      case lines input of
        (presenter : argLine : rest) ->
          case mkPkgEpoch compiler rts schema of
            Left epochErr -> errExit 1 (show epochErr)
            Right epoch -> case parsePackageDb (unlines rest) of
              Left dbErr -> errExit 1 (renderPkgDbError dbErr)
              Right units ->
                case resolveClosureAndValidate epoch presenter
                     (words argLine) units of
                  Left dbErr -> errExit 1 (renderPkgDbError dbErr)
                  Right closure -> case parseLinkArgs linkArgs of
                    Left dbErr -> errExit 1 (renderPkgDbError dbErr)
                    Right plan ->
                      putStrLn (unwords
                        (renderLinkPlan
                          (linkPlanForUnits pkgroot closure plan)))
        _ -> errExit 1 "malformed linkunits input"
    ("closure" : compiler : rts : schema : []) -> do
      input <- getContents
      case lines input of
        (presenter : argLine : rest) ->
          case mkPkgEpoch compiler rts schema of
            Left epochErr -> errExit 1 (show epochErr)
            Right epoch -> case parsePackageDb (unlines rest) of
              Left dbErr -> errExit 1 (renderPkgDbError dbErr)
              Right units ->
                case resolveClosureAndValidate epoch presenter
                     (words argLine) units of
                  Left dbErr -> errExit 1 (renderPkgDbError dbErr)
                  Right closure -> mapM_ (putStrLn . unitId) closure
        _ -> errExit 1 "malformed closure input"
    _ -> errExit 2 "usage: probe (worker-fp|workers|parse-db|modules|link|linkunits|closure)"

mkBinding :: String -> IO WorkerBinding
mkBinding spec = case break (== ':') spec of
  (wid, ':' : fields) -> case break (== ':') fields of
    (fp, ':' : genTok) -> case reads genTok of
      [(n, "")] -> case mkWorkerBinding wid fp n of
        Left werr -> errExit 1 (renderWorkerEpochError werr)
        Right binding -> return binding
      _ -> errExit 1 "bad worker generation"
    _ -> errExit 1 "malformed worker spec"
  _ -> errExit 1 "malformed worker spec"

printUnit :: PkgUnit -> IO ()
printUnit unit = putStrLn (intercalate "|"
  [ unitId unit
  , intercalate "," (unitDepends unit)
  , intercalate "," (unitModules unit)
  , intercalate "," (unitLibraryDirs unit)
  , intercalate "," (unitHsLibraries unit)
  , intercalate "," (unitExtraLibraries unit)
  , intercalate "," (unitFrameworks unit)
  ])

errExit :: Int -> String -> IO a
errExit code msg = do
  hPutStr stderr (msg ++ "\n")
  exitWith (ExitFailure code)
"""


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    home = Path.home() / ".ghcup" / "bin" / "ghc"
    if home.exists():
        return str(home)
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def db_text(confs: list[str]) -> str:
    return "\n---\n".join(c.rstrip("\n") for c in confs) + "\n"


def code_lines(text: str) -> list[str]:
    return [
        line for line in text.splitlines()
        if not line.lstrip().startswith("--")
    ]


class ProbeBuild(unittest.TestCase):
    probe_bin: Path | None = None
    build_stderr: str = ""
    build_returncode: int = -1
    tmpdir: tempfile.TemporaryDirectory | None = None

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w262-probe-")
        tmp = Path(cls.tmpdir.name)
        (tmp / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
        proc = subprocess.run(
            [
                ghc, "-O1", *STRICT_FLAGS,
                "-i" + str(PKG_DIR / "src"),
                "-i" + str(ROOT / "native-hs" / "unified-ghc" / "src"),
                str(tmp / "Probe.hs"),
                "-outputdir", str(tmp / "obj"), "-o", str(tmp / "probe"),
                "--make",
            ],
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

    def run_probe(self, args: list[str], input_bytes: bytes | None = None,
                  env: dict | None = None) -> subprocess.CompletedProcess:
        assert self.probe_bin is not None, "probe did not build"
        run_env = dict(os.environ)
        if env is not None:
            run_env.update(env)
        return subprocess.run(
            [str(self.probe_bin), *args], input=input_bytes,
            capture_output=True, timeout=PROBE_TIMEOUT, env=run_env,
        )

    def closure(self, arg_line: str, confs: list[str],
                presenter: str = EPOCH_FP) -> subprocess.CompletedProcess:
        payload = f"{presenter}\n{arg_line}\n{db_text(confs)}"
        return self.run_probe(
            ["closure", COMPILER_FP, RTS_FP, SCHEMA],
            input_bytes=payload.encode("utf-8"),
        )

    def assert_refused(self, proc: subprocess.CompletedProcess,
                       hint: bytes = b"") -> None:
        self.assertEqual(proc.returncode, 1, proc.stdout)
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", "refusal gave no diagnostic")
        if hint:
            self.assertIn(hint, proc.stderr)

    def worker_fp(self) -> str:
        proc = self.run_probe(["worker-fp"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout.decode("utf-8").strip()


class TestW262Regression(ProbeBuild):
    """Regression: boot-shaped confs and new APIs the pre-slice lacked."""

    def test_regression_new_symbols_present(self) -> None:
        pkg = HS_FILE.read_text(encoding="utf-8")
        for name in ("parsePackageDb", "resolveUnitClosure",
                     "resolveClosureAndValidate", "topoOrderedModules",
                     "LinkPlan", "parseLinkArgs", "renderLinkPlan",
                     "linkPlanForUnits", "expandPkgRoot",
                     "unitLibraryDirs", "unitHsLibraries",
                     "unitExtraLibraries", "unitFrameworks"):
            self.assertIn(name, pkg, f"missing symbol: {name}")
        daemon = DAEMON_FILE.read_text(encoding="utf-8")
        for name in ("WorkerBinding", "WorkerEpochError",
                     "mkWorkerBinding", "validateWorkerBinding",
                     "validateWorkerPool", "renderWorkerEpochError"):
            self.assertIn(name, daemon, f"missing symbol: {name}")

    def test_regression_strict_build_is_clean(self) -> None:
        self.assertEqual(
            self.build_returncode, 0,
            f"strict build failed:\n{self.build_stderr[-4000:]}",
        )
        self.assertEqual(self.build_stderr, "")

    def test_regression_boot_conf_with_continuations_parses(self) -> None:
        # The pre-slice parser refused indented continuation lines and
        # comma/`from` module lists found in real boot .conf files.
        proc = self.run_probe(
            ["parse-db"], input_bytes=db_text([CONF_BASE]).encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        line = proc.stdout.decode("utf-8").strip()
        self.assertTrue(line.startswith(UID_BASE + "|"), line)

    def test_regression_sources_hadrian_free_and_no_scripting(self) -> None:
        for path in (HS_FILE, DAEMON_FILE):
            text = path.read_text(encoding="utf-8")
            for match in re.finditer(r"hadrian", text, re.IGNORECASE):
                ctx = text[max(0, match.start() - 8):match.end() + 8]
                self.assertIn("hadrian-free", ctx.lower(), f"{path}: {ctx!r}")
            code = "\n".join(code_lines(text))
            self.assertIsNone(
                re.search(r"System\.Process|createProcess|readProcess", code),
                f"subprocess token in {path}")
            self.assertIsNone(
                re.search(r"python", code, re.IGNORECASE),
                f"scripting-runtime token in {path}")
        self.assertIn("base", CABAL_FILE.read_text(encoding="utf-8"))

    def test_regression_note_references_resolve(self) -> None:
        for path in (HS_FILE, DAEMON_FILE):
            text = path.read_text(encoding="utf-8")
            seen = set(re.findall(r"See Note \[(.+?)\]", text))
            defined = set(re.findall(r"(?<!See )Note \[(.+?)\]", text))
            for note in seen:
                self.assertIn(note, defined, f"{path}: dangling {note}")


class TestW262Positive(ProbeBuild):
    """Positive (+): boot parsing, closure, link plan, worker pool."""

    def test_plus_parse_db_extracts_boot_fields(self) -> None:
        proc = self.run_probe(
            ["parse-db"], input_bytes=db_text(SAMPLE_DB).encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        rows = {}
        for line in proc.stdout.decode("utf-8").splitlines():
            fields = line.split("|")
            rows[fields[0]] = fields[1:]
        self.assertEqual(rows[UID_BASE][0], f"{UID_PRIM},{UID_RTS}")
        self.assertEqual(
            rows[UID_BASE][1], "Data.List,Data.Maybe,GHC.Num.BigNat")
        self.assertEqual(
            rows[UID_BASE][2],
            "${pkgroot}/../lib/base-4.19.2.0-bbbb,/opt/extra/lib")
        self.assertEqual(rows[UID_BASE][3], "HSbase-4.19.2.0-bbbb")
        self.assertEqual(rows[UID_BASE][4], "iconv")
        self.assertEqual(rows[UID_RTS][4], "m,dl")
        self.assertEqual(rows[UID_RTS][5], "CoreFoundation")
        self.assertEqual(rows[UID_PRIM][1], "GHC.Prim,GHC.Types")

    def test_plus_closure_pulls_transitive_deps_dependencies_first(self) -> None:
        proc = self.closure("-hide-all-packages -package containers",
                            SAMPLE_DB)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(),
            [UID_PRIM, UID_RTS, UID_BASE, UID_CONTAINERS],
        )

    def test_plus_closure_default_includes_hidden_deps_of_exposed(self) -> None:
        proc = self.closure("", SAMPLE_DB)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # containers is hidden and nothing names it: excluded, but the
        # exposed units keep their full transitive dependency closure.
        self.assertEqual(
            proc.stdout.decode("utf-8").split(),
            [UID_PRIM, UID_RTS, UID_BASE],
        )

    def test_plus_modules_flatten_in_topo_unit_order(self) -> None:
        proc = self.run_probe(
            ["modules"], input_bytes=db_text(SAMPLE_DB).encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        pairs = proc.stdout.decode("utf-8").split()
        self.assertLess(pairs.index(f"{UID_PRIM}:GHC.Prim"),
                        pairs.index(f"{UID_BASE}:Data.List"))
        self.assertLess(pairs.index(f"{UID_BASE}:Data.List"),
                        pairs.index(f"{UID_CONTAINERS}:Data.Map"))
        self.assertIn(f"{UID_BASE}:GHC.Num.BigNat", pairs)

    def test_plus_link_plan_extraction_canonical_order(self) -> None:
        proc = self.run_probe(["link", "--", "main.o", "-L/opt/lib", "-lm",
                               "-L", "/usr/lib", "-lfoo", "-framework",
                               "CoreFoundation", "extra.a",
                               "-Wl,-rpath,/x"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(),
            ["main.o", "extra.a", "-L/opt/lib", "-L/usr/lib",
             "-lm", "-lfoo", "-framework", "CoreFoundation",
             "-Wl,-rpath,/x"],
        )

    def test_plus_link_plan_for_units_merges_in_static_order(self) -> None:
        payload = f"{EPOCH_FP}\n-package base\n{db_text(SAMPLE_DB)}"
        proc = self.run_probe(
            ["linkunits", "/pkgroot", COMPILER_FP, RTS_FP, SCHEMA,
             "--", "main.o", "-lm"],
            input_bytes=payload.encode("utf-8"),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(),
            ["main.o",
             "-L/pkgroot/../lib/ghc-prim",
             "-L/pkgroot/../lib/rts",
             "-L/pkgroot/../lib/base-4.19.2.0-bbbb",
             "-L/opt/extra/lib",
             "-lHSbase-4.19.2.0-bbbb", "-lHSghc-prim-0.11.0-aaaa",
             "-lm", "-liconv", "-lm", "-ldl",
             "-framework", "CoreFoundation"],
        )

    def test_plus_worker_pool_validates(self) -> None:
        fp = self.worker_fp()
        proc = self.run_probe(
            ["workers", "3", f"w1:{fp}:3", f"w2:{fp}:3"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").split(), ["w1", "w2"])

    def test_plus_probe_runs_without_scripting_tools_on_path(self) -> None:
        env = {"PATH": "/nonexistent-w262-dir"}
        proc = self.run_probe(
            ["link", "--", "a.o", "-lz"], env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").split(),
                         ["a.o", "-lz"])


class TestW262Negative(ProbeBuild):
    """Negative (-): every refusal fails closed with exit 1, no stdout."""

    def test_minus_unknown_package_fails_closed(self) -> None:
        self.assert_refused(
            self.closure("-hide-all-packages -package nosuch", SAMPLE_DB),
            b"unknown package")

    def test_minus_unknown_unit_id_fails_closed(self) -> None:
        self.assert_refused(
            self.closure("-hide-all-packages -package-id nope-1.0-x",
                         SAMPLE_DB),
            b"unknown unit id")

    def test_minus_dangling_dependency_fails_closed(self) -> None:
        conf = (
            "name: orphan\nversion: 1.0\nid: orphan-1.0-eeee\n"
            "depends: missing-9.9-ffff\nexposed: True\n"
            "exposed-modules: Orphan\n"
        )
        self.assert_refused(self.closure("", [conf]),
                            b"dangling unit dependency")

    def test_minus_cycle_fails_closed(self) -> None:
        a = ("name: ca\nversion: 1.0\nid: ca-1.0-eeee\n"
             "depends: cb-1.0-ffff\nexposed: True\nexposed-modules: Ca\n")
        b = ("name: cb\nversion: 1.0\nid: cb-1.0-ffff\n"
             "depends: ca-1.0-eeee\nexposed: True\nexposed-modules: Cb\n")
        self.assert_refused(self.closure("", [a, b]),
                            b"cyclic unit dependencies")

    def test_minus_duplicate_unit_id_in_db_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-db"],
            input_bytes=db_text([CONF_BASE, CONF_BASE]).encode("utf-8"))
        self.assert_refused(proc, b"duplicate unit id")

    def test_minus_stale_epoch_fails_closed(self) -> None:
        self.assert_refused(
            self.closure("", SAMPLE_DB, presenter="0" * 64),
            b"stale package-db epoch")

    def test_minus_bad_conf_line_and_duplicate_key_fail_closed(self) -> None:
        proc = self.run_probe(
            ["parse-db"], input_bytes=b"name base\n")
        self.assert_refused(proc, b"malformed package-db entry")
        dup = (b"name: x\nname: y\nversion: 1.0\nid: x-1.0-aaaa\n")
        self.assert_refused(
            self.run_probe(["parse-db"], input_bytes=dup),
            b"malformed package-db entry")

    def test_minus_continuation_without_field_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-db"], input_bytes=b"    orphan continuation\n")
        self.assert_refused(proc, b"malformed package-db entry")

    def test_minus_link_dangling_operands_fail_closed(self) -> None:
        for args, hint in (
            (["a.o", "-L"], b"bad link argument"),
            (["a.o", "-l"], b"bad link argument"),
            (["a.o", "-framework"], b"bad link argument"),
            (["a.o", "-L", "-lm"], b"bad link argument"),
            (["a.o", "-l", "-lm"], b"bad link argument"),
        ):
            self.assert_refused(
                self.run_probe(["link", "--", *args]), hint)

    def test_minus_link_unknown_flag_and_operand_fail_closed(self) -> None:
        for args in (["a.o", "-z"], ["a.o", "mystery.txt"], ["-l"],
                     ["a.o", "--bogus"]):
            self.assert_refused(
                self.run_probe(["link", "--", *args]), b"bad link argument")

    def test_minus_worker_stale_and_malformed_fail_closed(self) -> None:
        fp = self.worker_fp()
        self.assert_refused(
            self.run_probe(["workers", "3", f"w1:{'0' * 64}:3"]),
            b"stale")
        self.assert_refused(
            self.run_probe(["workers", "3", "w1:not-hex:3"]),
            b"malformed")
        self.assert_refused(
            self.run_probe(["workers", "3", f"w1:{fp.upper()}:3"]),
            b"stale")

    def test_minus_worker_duplicate_and_stale_generation_fail_closed(self) -> None:
        fp = self.worker_fp()
        self.assert_refused(
            self.run_probe(["workers", "3", f"w1:{fp}:3", f"w1:{fp}:3"]),
            b"duplicate worker")
        self.assert_refused(
            self.run_probe(["workers", "3", f"w1:{fp}:2"]),
            b"stale generation")

    def test_minus_worker_bad_id_and_generation_fail_closed(self) -> None:
        fp = self.worker_fp()
        self.assert_refused(
            self.run_probe(["workers", "3", f":{fp}:3"]), b"malformed")
        self.assert_refused(
            self.run_probe(["workers", "3", f"w1:{fp}:-1"]), b"malformed")
        self.assert_refused(
            self.run_probe(["workers", "3", f"w1:{fp}:x"]), b"generation")


if __name__ == "__main__":
    unittest.main()
