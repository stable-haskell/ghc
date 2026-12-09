#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase D2 (w257-09): in-process GHC frontend driver triad.

``native-hs/unified-ghc-frontend`` exposes ``GHC.Driver.InProcFrontend``:
the in-process pinned-GHC 9.14 frontend pipeline (parse to ``HsModule``,
scope-check/desugar to ``CoreModule``, ANF lowering to ``StgModule``,
canonical MSTG 3.0 lowering via ``stgToMstg``) with ``-dcore-lint`` /
``-dstg-lint`` hooks (``LintFlags``, ``lintCoreModule``,
``lintStgModule``), chained by ``runInProcFrontend``. The library is
Hadrian-free and links only against ``base`` (INV-COMP-006/007), ready to
link into ``unified-ghc``.

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live in
this module; the probe compiles the real library with ``ghc --make``
under the full strict flag set, so every leg exercises shipped code):

* regression: the pre-slice absence of the driver leg (no
  ``InProcFrontend.hs``, no parse/desugar/STG/MSTG symbols, nothing to
  compile); now the owned files exist, the module carries the full
  contract, and ``ghc`` compiles it cleanly under ``-Wall -Werror``
  plus the full strict flag set with zero warnings on every available
  compiler; the pipeline version stamp is stable across runs.
* positive (+): the ``.cabal`` file carries all 8 strict flags and a
  base-only dependency set; owned sources are Hadrian-free and carry no
  subprocess or scripting-runtime references; ``Note [...]``
  cross-references resolve; valid modules parse (comments and blank
  lines tolerated), lower end-to-end to canonical MSTG 3.0 documents
  naming every binding with its arity stamp, deterministically
  (byte-identical across runs and across GHC 9.8.4 / 9.14.1); disabled
  lint hooks accept duplicate binders while the module-name pin still
  enforces; all four managed targets lower.
* negative (-): empty sources, missing/bad headers, binding-free
  modules, empty right-hand sides, trailing tokens, unbound variables
  (refused even with lint hooks disabled -- the desugar scope audit is
  soundness, never lint-gated), duplicate binders (default config),
  unknown target profiles, module-name mismatches, and unknown probe
  argv all fail closed (nonzero exit, diagnostic naming the stage on
  stderr, zero stdout bytes); zero ``.hi``/``.o`` artifacts remain
  under ``native-hs/`` or ``tests/``.

No Nix evaluation is needed: every leg runs ``ghc``/``cabal``
directly, so no nested ``nix develop`` can spawn (safe inside an active
Nix shell).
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
PKG_DIR = ROOT / "native-hs" / "unified-ghc-frontend"
CABAL_FILE = PKG_DIR / "unified-ghc-frontend.cabal"
HS_FILE = PKG_DIR / "src" / "GHC" / "Driver" / "InProcFrontend.hs"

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

REQUIRED_EXPORTS = [
    "FrontendSource",
    "FrontendStage",
    "FrontendError",
    "renderFrontendError",
    "HsExpr",
    "HsDecl",
    "HsModule",
    "parseFrontend",
    "TcConfig",
    "defaultTcConfig",
    "CoreExpr",
    "CoreBind",
    "CoreModule",
    "typecheckDesugar",
    "StgArg",
    "StgExpr",
    "StgRhs",
    "StgBind",
    "StgModule",
    "coreToStg",
    "LintFlags",
    "defaultLintFlags",
    "lintCoreModule",
    "lintStgModule",
    "MstgArg",
    "MstgExpr",
    "MstgBind",
    "MstgModule",
    "mstgSchemaVersion",
    "supportedTargets",
    "renderMstgModule",
    "FrontendConfig",
    "defaultFrontendConfig",
    "frontendPipelineVersion",
    "runInProcFrontend",
]

EXPECTED_VERSION = "0.1.0.0-w257-09"

COMPILE_TIMEOUT = 300
PROBE_TIMEOUT = 60
CABAL_TIMEOUT = 600

HELLO_SRC = (
    "module Hello where\n"
    "id x = x\n"
    "const2 x y = x\n"
    "lit42 = 42\n"
    "apply f x = f x\n"
    "useLet x = let y = x in y\n"
    "neg = -7\n"
)

HELLO_GOLDEN_LINES = [
    "mstg-version: 3.0",
    "mstg-target: jvm25",
    "mstg-module: Hello",
    "mstg-binds: 6",
    "bind id/1 = \\x -> x",
    "bind const2/2 = \\x y -> x",
    "bind lit42/0 = Lit(42)",
    "bind apply/2 = \\f x -> f(x)",
    "bind useLet/1 = \\x -> let y = x in y",
    "bind neg/0 = Lit(-7)",
]

COMMENTED_SRC = (
    "-- a leading comment\n"
    "\n"
    "module C where\n"
    "\n"
    "-- a comment between decls\n"
    "f = 1\n"
)

DUP_SRC = "module Dup where\nf x = x\nf y = y\n"
UNBOUND_SRC = "module U where\nf x = y\n"

PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    re.compile(r"(?<![\w'.])error(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'])foldl(?![\w'!])")
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
SEE_NOTE_RE = re.compile(r"See Note \[([^\]]+)\]")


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


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


def available_ghcs() -> list[tuple[str, str]]:
    """Every usable GHC, oldest first; empty only when none exists."""
    found: list[tuple[str, str]] = []
    seen: set[str] = set()

    def consider(label: str, path: str | None) -> None:
        if path is None:
            return
        if path in seen or not Path(path).is_file():
            return
        seen.add(path)
        found.append((label, path))

    pinned = os.environ.get("PINNED_GHC")
    if pinned:
        consider("pinned", pinned)
    for version in ("9.8.4", "9.14.1"):
        consider(version, str(Path.home() / ".ghcup" / "ghc" / version
                              / "bin" / "ghc"))
    consider("ghcup", str(Path.home() / ".ghcup" / "bin" / "ghc"))
    consider("PATH", shutil.which("ghc"))
    return found


def find_cabal() -> str | None:
    home_cabal = Path.home() / ".ghcup" / "bin" / "cabal"
    if home_cabal.is_file():
        return str(home_cabal)
    return shutil.which("cabal")


# Self-contained probe over the REAL driver: parse, full pipeline with
# and without lint hooks, module-name pin, and version stamp. Errors go
# to stderr with a nonzero exit and zero stdout bytes; success prints
# the canonical MSTG document (or the single-line answer) to stdout.
PROBE_SRC = r"""module Main (main) where

import GHC.Driver.InProcFrontend
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStr, stderr)

reportError :: FrontendError -> IO a
reportError err = do
  hPutStr stderr (renderFrontendError err ++ "\n")
  exitFailure

runPipeline :: FrontendConfig -> IO ()
runPipeline cfg = do
  text <- getContents
  case runInProcFrontend cfg (FrontendSource text) of
    Left err -> reportError err
    Right mstg -> putStr (renderMstgModule mstg)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["version"] -> putStrLn frontendPipelineVersion
    ["parse"] -> do
      text <- getContents
      case parseFrontend (FrontendSource text) of
        Left err -> reportError err
        Right hs ->
          putStrLn ("module " ++ hsModuleName hs
                    ++ " decls " ++ show (length (hsModuleDecls hs)))
    ["pipeline", target] ->
      runPipeline (defaultFrontendConfig { fcTarget = target })
    ["pipeline-nolint", target] ->
      runPipeline (FrontendConfig target Nothing (LintFlags False False))
    ["pipeline-module", target, pinned] ->
      runPipeline (FrontendConfig target (Just pinned) defaultLintFlags)
    _ -> do
      hPutStr stderr "usage: probe (version | parse | pipeline <t> | pipeline-nolint <t> | pipeline-module <t> <m>)\n"
      exitFailure
"""


class ProbeBuild(unittest.TestCase):
    """Build the strict-flags probe once per available GHC."""

    probes: dict[str, Path] = {}
    build_stderr: dict[str, str] = {}
    build_returncode: dict[str, int] = {}
    tmpdir: tempfile.TemporaryDirectory | None = None

    @classmethod
    def setUpClass(cls) -> None:
        ghcs = available_ghcs()
        if not ghcs:
            raise unittest.SkipTest("no GHC available on PATH")
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w257-09-probe-")
        tmp = Path(cls.tmpdir.name)
        for label, ghc in ghcs:
            work = tmp / ("build-" + re.sub(r"[^A-Za-z0-9]+", "_", label))
            objdir = work / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            (work / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
            proc = subprocess.run(
                [ghc, "-O1", *STRICT_FLAGS, "-isrc",
                 str(work / "Probe.hs"),
                 "-outputdir", str(objdir),
                 "-o", str(work / "probe"), "--make"],
                capture_output=True,
                text=True,
                timeout=COMPILE_TIMEOUT,
                cwd=str(PKG_DIR),
            )
            cls.build_returncode[label] = proc.returncode
            cls.build_stderr[label] = proc.stderr
            if proc.returncode == 0:
                cls.probes[label] = work / "probe"

    @classmethod
    def tearDownClass(cls) -> None:
        cls.probes = {}
        cls.build_stderr = {}
        cls.build_returncode = {}
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()
            cls.tmpdir = None

    def probe_labels(self) -> list[str]:
        return sorted(self.probes.keys())

    def run_probe(self, label: str, args: list[str],
                  input_bytes: bytes | None = None) -> subprocess.CompletedProcess:
        assert label in self.probes, "probe did not build for " + label
        return subprocess.run(
            [str(self.probes[label]), *args],
            input=input_bytes,
            capture_output=True,
            timeout=PROBE_TIMEOUT,
        )

    def pipeline(self, label: str, source: str,
                 target: str = "jvm25",
                 lint: bool = True) -> subprocess.CompletedProcess:
        mode = "pipeline" if lint else "pipeline-nolint"
        return self.run_probe(label, [mode, target],
                              input_bytes=source.encode("utf-8"))


class TestGoal0037W257Regression(ProbeBuild):
    """Regression: the pre-slice absence of the driver leg is repaired."""

    def test_regression_owned_files_exist(self) -> None:
        self.assertTrue(CABAL_FILE.is_file(), f"missing {CABAL_FILE}")
        self.assertTrue(HS_FILE.is_file(), f"missing {HS_FILE}")

    def test_regression_module_header_names_contract(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.InProcFrontend", text)
        self.assertIn("GHC.Driver.InProcFrontend",
                      CABAL_FILE.read_text(encoding="utf-8"))

    def test_regression_exports_present(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in REQUIRED_EXPORTS:
            with self.subTest(export=name):
                self.assertIn(name, header, f"export missing: {name}")
                self.assertRegex(
                    text,
                    r"(?m)^(data\s+%s\b|newtype\s+%s\b|%s\s*::)"
                    % (re.escape(name), re.escape(name),
                       re.escape(name)),
                    f"top-level definition missing: {name}",
                )

    def test_regression_strict_build_is_clean(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assertEqual(
                    self.build_returncode[label], 0,
                    f"strict build failed:\n"
                    f"{self.build_stderr[label][-4000:]}",
                )
                # ``-Werror`` already promotes every GHC warning to a
                # build failure (proven by the return code above); this
                # leg additionally refuses warning text, ignoring only
                # the macOS linker notice (``ld: warning``), which comes
                # from the link step rather than any compiled module.
                noisy = [
                    line
                    for line in self.build_stderr[label].splitlines()
                    if "warning" in line.lower()
                    and not line.startswith("ld: warning")
                ]
                self.assertEqual(noisy, [],
                                 f"warnings under -Werror:\n{noisy!r}")
                self.assertTrue(self.probes[label].exists())

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R)."""
        hits = _partial_hits_lines(_code_lines(HS_FILE), HS_FILE.name)
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero lazy/strict fold tokens (R)."""
        hits = _fold_hits_lines(_code_lines(HS_FILE), HS_FILE.name)
        self.assertEqual(hits, [], "fold survivors: %r" % (hits,))

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "e = error \"boom\"\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")

    def test_regression_version_stamp_is_stable(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                first = self.run_probe(label, ["version"])
                second = self.run_probe(label, ["version"])
                self.assertEqual(first.returncode, 0, first.stderr)
                self.assertEqual(first.stdout, second.stdout)
                self.assertEqual(first.stdout.decode("utf-8").strip(),
                                 EXPECTED_VERSION)


class TestGoal0037W257Positive(ProbeBuild):
    """Positive (+): strict build, live pipeline, oracle goldens."""

    def test_plus_cabal_carries_all_strict_flags(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for flag in STRICT_FLAGS:
            self.assertIn(flag, text, f"strict flag missing: {flag}")

    def test_plus_cabal_is_base_only(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        depends = text.split("build-depends:")[1]
        self.assertIn("base", depends)
        for forbidden in ("process", "bytestring", "text", "containers",
                          "vector", "cryptonite", "cryptohash", "sha",
                          "filepath", "directory"):
            self.assertNotIn(
                forbidden, depends.lower(),
                f"non-base dependency: {forbidden}",
            )

    def test_plus_owned_sources_are_hadrian_free(self) -> None:
        for path in (CABAL_FILE, HS_FILE):
            text = path.read_text(encoding="utf-8")
            for match in re.finditer(r"hadrian", text, re.IGNORECASE):
                context = text[max(0, match.start() - 8):match.end() + 8]
                self.assertIn(
                    "hadrian-free", context.lower(),
                    f"{path}: non-Hadrian-free hadrian reference: "
                    f"{context!r}",
                )

    def test_plus_no_subprocess_or_scripting_runtime(self) -> None:
        lines = _code_lines_of_text(HS_FILE.read_text(encoding="utf-8"))
        joined = "\n".join(code for _, code in lines)
        for token in ("System.Process", "System.Cmd", "python",
                      "runghc", "runhaskell", "Hadrian", "hadrian",
                      "subprocess", "createProcess", "readProcess"):
            with self.subTest(token=token):
                if token.lower() == "hadrian":
                    for match in re.finditer(token, joined,
                                             re.IGNORECASE):
                        context = joined[max(0, match.start() - 8):
                                         match.end() + 8]
                        self.assertIn("hadrian-free", context.lower(),
                                      f"scripting reference: {context!r}")
                else:
                    self.assertNotIn(token, joined,
                                     f"scripting reference: {token}")

    def test_plus_note_cross_references_resolve(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        notes = set(re.findall(r"(?<!See )Note \[([^\]]+)\]", text))
        sees = set(SEE_NOTE_RE.findall(text))
        self.assertTrue(notes, "no Note [...] block found")
        self.assertTrue(sees, "no See Note [...] reference found")
        for title in sees:
            self.assertIn(title, notes,
                          f"See Note [{title}] has no Note [{title}]")

    def test_plus_parse_valid_module(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                proc = self.run_probe(label, ["parse"],
                                      input_bytes=HELLO_SRC.encode("utf-8"))
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stdout.decode("utf-8").strip(),
                                 "module Hello decls 6")

    def test_plus_parse_tolerates_comments_and_blanks(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                proc = self.run_probe(
                    label, ["parse"],
                    input_bytes=COMMENTED_SRC.encode("utf-8"))
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stdout.decode("utf-8").strip(),
                                 "module C decls 1")

    def test_plus_pipeline_emits_canonical_mstg(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                proc = self.pipeline(label, HELLO_SRC)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                out = proc.stdout.decode("utf-8")
                for line in HELLO_GOLDEN_LINES:
                    self.assertIn(line, out, f"golden line missing: {line}")

    def test_plus_pipeline_is_deterministic(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                first = self.pipeline(label, HELLO_SRC)
                second = self.pipeline(label, HELLO_SRC)
                self.assertEqual(first.returncode, 0, first.stderr)
                self.assertEqual(first.stdout, second.stdout)

    def test_plus_pipeline_agrees_across_compilers(self) -> None:
        labels = self.probe_labels()
        if len(labels) < 2:
            self.skipTest("needs two compilers for cross-check")
        outputs = [self.pipeline(label, HELLO_SRC).stdout
                   for label in labels]
        for out in outputs[1:]:
            self.assertEqual(out, outputs[0])

    def test_plus_all_targets_lower(self) -> None:
        for label in self.probe_labels():
            for target in ("jvm25", "clr10", "llvm-phase-b", "wasmgc"):
                with self.subTest(compiler=label, target=target):
                    proc = self.pipeline(label, "module T where\nf = 1\n",
                                         target=target)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    out = proc.stdout.decode("utf-8")
                    self.assertIn("mstg-version: 3.0", out)
                    self.assertIn("mstg-target: " + target, out)

    def test_plus_nolint_accepts_duplicate_binders(self) -> None:
        """Lint gating (+): duplicates pass only with hooks disabled."""
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                proc = self.pipeline(label, DUP_SRC, lint=False)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                out = proc.stdout.decode("utf-8")
                self.assertIn("mstg-module: Dup", out)
                self.assertIn("mstg-binds: 2", out)

    def test_plus_matching_module_pin_passes(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                proc = self.run_probe(
                    label, ["pipeline-module", "jvm25", "Hello"],
                    input_bytes=HELLO_SRC.encode("utf-8"))
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("mstg-module: Hello",
                              proc.stdout.decode("utf-8"))

    def test_plus_cabal_build_is_clean(self) -> None:
        cabal = find_cabal()
        if cabal is None:
            raise unittest.SkipTest("no cabal available on PATH")
        ghcs = available_ghcs()
        if not ghcs:
            raise unittest.SkipTest("no GHC available on PATH")
        ghc_path = ghcs[0][1]
        env = dict(os.environ)
        env["PATH"] = (os.path.dirname(ghc_path) + os.pathsep
                       + str(Path.home() / ".ghcup" / "bin") + os.pathsep
                       + env.get("PATH", ""))
        with tempfile.TemporaryDirectory(prefix="w257-09-cabal-") as tmp:
            proc = subprocess.run(
                [cabal, "build", "--offline", "--builddir", tmp,
                 "--with-compiler=" + ghc_path,
                 "lib:unified-ghc-frontend"],
                capture_output=True,
                text=True,
                timeout=CABAL_TIMEOUT,
                cwd=str(PKG_DIR),
                env=env,
            )
        self.assertEqual(proc.returncode, 0,
                         f"cabal build failed:\n{proc.stderr[-4000:]}")


class TestGoal0037W257Negative(ProbeBuild):
    """Negative (-): malformed inputs fail closed deterministically."""

    def assert_refuses(self, label: str, args: list[str], source: str,
                       stage: str) -> None:
        proc = self.run_probe(label, args,
                              input_bytes=source.encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0,
                            f"accepted malformed input: {args}")
        self.assertEqual(proc.stdout, b"",
                         f"stdout not empty on refusal: {args}")
        self.assertIn(("inproc-frontend [%s]" % stage).encode("utf-8"),
                      proc.stderr,
                      f"diagnostic missing stage [{stage}]: {args}")

    def test_minus_empty_source_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"], "",
                                    "parse")

    def test_minus_missing_header_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"], "f = 1\n",
                                    "parse")

    def test_minus_bad_header_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"],
                                    "modul Bad where\nf = 1\n", "parse")

    def test_minus_binding_free_module_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"],
                                    "module M where\n", "parse")

    def test_minus_empty_rhs_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"],
                                    "module E where\nf =\n", "parse")

    def test_minus_trailing_tokens_refuse(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"],
                                    "module T where\nf x = x y z )\n",
                                    "parse")

    def test_minus_unbound_variable_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"],
                                    UNBOUND_SRC, "desugar")

    def test_minus_unbound_refuses_even_without_lint(self) -> None:
        """Soundness, not lint: the scope audit is unconditional."""
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline-nolint", "jvm25"],
                                    UNBOUND_SRC, "desugar")

    def test_minus_duplicate_binder_refuses_by_default(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(label, ["pipeline", "jvm25"], DUP_SRC,
                                    "core-lint")

    def test_minus_unknown_target_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                self.assert_refuses(
                    label, ["pipeline", "qbe99"],
                    "module Hello where\nid x = x\n", "mstg")

    def test_minus_module_mismatch_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                proc = self.run_probe(
                    label, ["pipeline-module", "jvm25", "Other"],
                    input_bytes=HELLO_SRC.encode("utf-8"))
                self.assertNotEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout, b"")
                self.assertIn(b"inproc-frontend [desugar]", proc.stderr)

    def test_minus_unknown_argv_refuses(self) -> None:
        for label in self.probe_labels():
            with self.subTest(compiler=label):
                proc = self.run_probe(label, ["bogus"])
                self.assertNotEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout, b"")
                self.assertIn(b"usage:", proc.stderr)

    def test_minus_no_build_artifacts_leak(self) -> None:
        """Zero ``.hi``/``.o`` artifacts remain under owned trees."""
        leaked = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
                for path in top.rglob("*" + suffix):
                    leaked.append(str(path.relative_to(ROOT)))
        self.assertEqual(leaked, [], "build artifacts leaked: %r" % leaked)


if __name__ == "__main__":
    unittest.main()
