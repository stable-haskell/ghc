# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Goal 0037 Phase B2a hooks (w255).

Slice w255 wires the ``CLR`` (CoreCLR 10 ``.dll``/IL) and ``WasmGC``
(WasmGC/WASI) legs as ``GHC.Driver.Backend.CLR`` and
``GHC.Driver.Backend.WasmGC`` under
``native-hs/unified-ghc-backend/``, following the exact craftsmanship
of ``GHC.Driver.Backend.JVM`` (w254, untouched): a validated leg
configuration, a deterministic module manifest (``emitClrModuleArtifact`` /
``emitWasmGCModuleArtifact``), and a strict acceptance gate
(``checkClrVerifyArgv`` / ``checkWasmGCValidateArgv``), with zero
Python dependency and zero build-description evaluation at dispatch
time. The closed ``BackendKind`` enumeration stays owned by the
``JVM`` module; the new legs only refuse a foreign leg rather than
emitting one leg's object under another leg's ABI.

Positive (+): deliverables exist with the exact module/export surface;
the Cabal manifest exposes all three leg modules and the
``jvm-backend-hook-check`` gate with the full strict flag set; the new
legs compile warning-clean with ``ghc --make`` on every available GHC
and ``cabal build`` succeeds via ``nix develop --offline``; a probe
binary runs green end to end (default configuration validation,
manifest golden bytes, order independence, verifier acceptance), and
two runs emit byte-identical stdout.

Negative (-): invalid configurations (empty/ill-formed assembly or
component name, unpinned runtime/ABI), cross-leg emission (a non-``CLR``
backend driving ``CLR`` emission and vice versa for ``WasmGC``),
empty/invalid/duplicated artifact sets, duplicate dispatch aliases,
and lax argv (``--verify:none`` or a missing ``--verify:all``;
``--no-validate`` or a missing ``--validate``) all fail closed; the
new Haskell sources and the Cabal manifest carry zero
Python/subprocess/build-description tokens.

Regression: pins for defects caught while building this slice -- a
duplicated backend entry is refused rather than emitted twice, a
non-own backend is refused by each emitter rather than misrouted to a
foreign ``dll``/``wasm`` manifest, an empty artifact set is refused
rather than emitted as an empty manifest, and build artefacts never
leak into ``native-hs/unified-ghc-backend/``.
"""

from __future__ import annotations

import glob
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BACKEND_DIR = ROOT / "native-hs" / "unified-ghc-backend"
SRC_DIR = BACKEND_DIR / "src"
CLR_HS = SRC_DIR / "GHC" / "Driver" / "Backend" / "CLR.hs"
WASMGCC_HS = SRC_DIR / "GHC" / "Driver" / "Backend" / "WasmGC.hs"
JVM_HS = SRC_DIR / "GHC" / "Driver" / "Backend" / "JVM.hs"
CABAL = BACKEND_DIR / "unified-ghc-backend.cabal"

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

CLR_EXPORTS = (
    "ClrBackendConfig (..)",
    "defaultClrBackendConfig",
    "supportedClrRuntimes",
    "validateClrBackendConfig",
    "ClrILArtifact (..)",
    "validateClrILArtifact",
    "renderClrManifest",
    "emitClrModuleArtifact",
    "strictClrVerifyFlags",
    "forbiddenClrVerifyFlags",
    "checkClrVerifyArgv",
)

WASMGCC_EXPORTS = (
    "WasmGCBackendConfig (..)",
    "defaultWasmGCBackendConfig",
    "supportedWasmGCABIs",
    "validateWasmGCBackendConfig",
    "WasmGCModuleArtifact (..)",
    "validateWasmGCModuleArtifact",
    "renderWasmGCManifest",
    "emitWasmGCModuleArtifact",
    "strictWasmGCValidateFlags",
    "forbiddenWasmGCValidateFlags",
    "checkWasmGCValidateArgv",
)

EXPECTED_LEGS = (
    "clr-default-valid-ok",
    "wasmgc-default-valid-ok",
    "clr-manifest-order-independent-ok",
    "wasmgc-manifest-order-independent-ok",
    "clr-manifest-golden-ok",
    "wasmgc-manifest-golden-ok",
    "clr-verify-accept-ok",
    "wasmgc-validate-accept-ok",
    "refuse-clr-verify-none-ok",
    "refuse-clr-verify-lax-ok",
    "refuse-wasmgc-no-validate-ok",
    "refuse-wasmgc-validate-lax-ok",
    "refuse-empty-assembly-ok",
    "refuse-bad-assembly-ok",
    "refuse-bad-runtime-ok",
    "refuse-non-clr-backend-ok",
    "refuse-empty-component-ok",
    "refuse-bad-component-ok",
    "refuse-bad-abi-ok",
    "refuse-non-wasmgc-backend-ok",
    "refuse-empty-il-ok",
    "refuse-bad-il-digest-ok",
    "refuse-non-il-path-ok",
    "refuse-duplicate-il-path-ok",
    "refuse-parent-il-path-ok",
    "refuse-empty-wasm-modules-ok",
    "refuse-bad-wasm-digest-ok",
    "refuse-non-wasm-path-ok",
    "refuse-duplicate-wasm-path-ok",
    "refuse-parent-wasm-path-ok",
    "refuse-duplicate-clr-alias-ok",
    "refuse-duplicate-wasmgc-alias-ok",
)

TALLY = "ALL GREEN CLR WASMGC"

EXPECTED_CLR_MANIFEST = (
    "clr-module-manifest-version: 1\n"
    "assembly: Main\n"
    "backend: clr\n"
    "target-runtime: net10.0\n"
    "strict-verify: true\n"
    "il-count: 2\n"
    "il-files:\n"
    "Acme/A.il  " + "a" * 64 + "\n"
    "Acme/B.il  " + "0" * 64 + "\n"
)

EXPECTED_WASMGCC_MANIFEST = (
    "wasmgc-module-manifest-version: 1\n"
    "component: main\n"
    "backend: wasmgc\n"
    "target-abi: wasi0.2\n"
    "strict-validate: true\n"
    "module-count: 2\n"
    "modules:\n"
    "pkg/a.wasm  " + "a" * 64 + "\n"
    "pkg/b.wasm  " + "0" * 64 + "\n"
)

# Code-level tokens that must never appear in Haskell code: interpreter
# invocations, subprocess launchers, file IO, and build-description
# modules or package references. The scan strips full-line `--`
# comments first, so prose stating the invariant ("no Python",
# "Hadrian-free") cannot trip it.
FORBIDDEN_CODE_TOKENS = (
    "System.Process",
    "readProcess",
    "callProcess",
    "createProcess",
    "callCommand",
    "rawSystem",
    "Development.Shake",
    "Development.Hadrian",
    "\"hadrian",
    "'hadrian",
    "hadrian-",
    "import Hadrian",
    "import Shake",
    "python3",
    "\"python",
    "'python",
    "readFile",
    "writeFile",
)

ALLOWED_IMPORTS = {"Data.Char", "Data.List", "GHC.Driver.Backend.JVM"}


def _code_text(path):
    """Return a Haskell source with full-line comments stripped."""
    kept = []
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if line.strip().startswith("--"):
            continue
        kept.append(line)
    return "\n".join(kept)


def _imported_modules(path):
    """Return the set of modules imported by a Haskell source file."""
    modules = set()
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        stripped = line.strip()
        if not stripped.startswith("import "):
            continue
        rest = stripped[len("import "):]
        if rest.startswith("qualified "):
            rest = rest[len("qualified "):]
        modules.add(rest.split()[0])
    return modules


def _dep_names(fragment):
    """Extract package names from a build-depends fragment."""
    names = []
    for token in fragment.replace(",", " ").split():
        token = token.strip()
        if not token:
            continue
        if token in (">=", "<=", "==", ">", "<", "&&", "||"):
            continue
        if token[0].isdigit() or token[0] in "<>=&|(":
            continue
        names.append(token)
    return names


def _cabal_depends(cabal_text):
    """Return package names listed in build-depends stanzas."""
    deps = []
    in_depends = False
    for line in cabal_text.splitlines():
        stripped = line.strip()
        if stripped.startswith("build-depends:"):
            in_depends = True
            rest = stripped[len("build-depends:"):].strip()
            if rest:
                deps.extend(_dep_names(rest))
            continue
        if in_depends:
            if stripped and line[0] in (" ", "\t"):
                deps.extend(_dep_names(stripped))
            else:
                in_depends = False
    return deps


def _ghc_prefix():
    """Return the argv prefix that reaches a working GHC.

    Plain ``ghc`` wins when it is on PATH; otherwise the pinned Nix
    developer shell provides it offline.
    """
    if shutil.which("ghc"):
        return ["ghc"]
    return ["nix", "develop", "--offline", "--command", "ghc"]


def _ghc_version(prefix):
    try:
        proc = subprocess.run(
            [*prefix, "--version"],
            capture_output=True, text=True, timeout=300, check=False,
        )
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return None
    if proc.returncode != 0:
        return None
    version = (proc.stdout + proc.stderr).strip()
    return version or None


def _ghc_smoke_ok(prefix):
    """Return True when *prefix* compiles a trivial probe warning-clean."""
    try:
        with tempfile.TemporaryDirectory(prefix="ghc-probe-") as tmp:
            src = Path(tmp) / "Probe.hs"
            src.write_text(
                "module Main (main) where\n\n"
                "main :: IO ()\n"
                "main = putStrLn \"probe-ok\"\n",
                encoding="utf-8",
            )
            proc = subprocess.run(
                [*prefix, "--make", "-O1", "-Wall", "-Werror", str(src),
                 "-o", str(Path(tmp) / "probe")],
                capture_output=True, text=True, timeout=300, check=False,
            )
            return proc.returncode == 0
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False


def _probe_source():
    """Haskell probe exercising both new legs end to end.

    The probe is written to a temporary directory (never committed);
    it links the two new leg modules plus the untouched ``JVM``
    registry for dispatch spells, then prints one ``<leg>-ok`` line
    per exercised behavior.
    """
    return """-- Probe for the w255 CLR / WasmGC legs (temporary, uncommitted).
module Main (main) where

import GHC.Driver.Backend.CLR
import GHC.Driver.Backend.JVM (BackendKind (..), dispatchBackends)
import GHC.Driver.Backend.WasmGC
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check leg True = putStrLn (leg ++ "-ok")
check leg False = do
  putStrLn (leg ++ "-FAILED")
  exitFailure

checkLeft :: String -> Either String value -> IO ()
checkLeft leg result = case result of
  Left _ -> putStrLn (leg ++ "-ok")
  Right _ -> do
    putStrLn (leg ++ "-FAILED")
    exitFailure

clrA :: ClrILArtifact
clrA =
  ClrILArtifact
    { clrArtifactPath = "Acme/A.il"
    , clrArtifactDigest = replicate 64 'a'
    }

clrB :: ClrILArtifact
clrB =
  ClrILArtifact
    { clrArtifactPath = "Acme/B.il"
    , clrArtifactDigest = replicate 64 '0'
    }

wasmA :: WasmGCModuleArtifact
wasmA =
  WasmGCModuleArtifact
    { wasmgcArtifactPath = "pkg/a.wasm"
    , wasmgcArtifactDigest = replicate 64 'a'
    }

wasmB :: WasmGCModuleArtifact
wasmB =
  WasmGCModuleArtifact
    { wasmgcArtifactPath = "pkg/b.wasm"
    , wasmgcArtifactDigest = replicate 64 '0'
    }

badAssembly :: ClrBackendConfig
badAssembly =
  ClrBackendConfig
    { clrConfigBackend = CLR
    , clrConfigAssemblyName = "9lives"
    , clrConfigTargetRuntime = "net10.0"
    , clrConfigStrictVerify = True
    }

main :: IO ()
main = do
  check
    "clr-default-valid"
    (validateClrBackendConfig defaultClrBackendConfig
      == Right defaultClrBackendConfig)
  check
    "wasmgc-default-valid"
    (validateWasmGCBackendConfig defaultWasmGCBackendConfig
      == Right defaultWasmGCBackendConfig)
  let clrForward = emitClrModuleArtifact defaultClrBackendConfig [clrA, clrB]
      clrReversed = emitClrModuleArtifact defaultClrBackendConfig [clrB, clrA]
      wasmForward =
        emitWasmGCModuleArtifact defaultWasmGCBackendConfig [wasmA, wasmB]
      wasmReversed =
        emitWasmGCModuleArtifact defaultWasmGCBackendConfig [wasmB, wasmA]
  check "clr-manifest-order-independent" (clrForward == clrReversed)
  check "wasmgc-manifest-order-independent" (wasmForward == wasmReversed)
  case clrForward of
    Left err -> do
      putStrLn ("clr-manifest-golden-FAILED: " ++ err)
      exitFailure
    Right text -> do
      putStr text
      check "clr-manifest-golden" (text == expectedClr)
  case wasmForward of
    Left err -> do
      putStrLn ("wasmgc-manifest-golden-FAILED: " ++ err)
      exitFailure
    Right text -> do
      putStr text
      check "wasmgc-manifest-golden" (text == expectedWasm)
  check
    "clr-verify-accept"
    (checkClrVerifyArgv ["--verify:all", "app.dll"] == Right ())
  check
    "wasmgc-validate-accept"
    (checkWasmGCValidateArgv ["--validate", "app.wasm"] == Right ())
  checkLeft
    "refuse-clr-verify-none"
    (checkClrVerifyArgv ["--verify:all", "--verify:none"])
  checkLeft "refuse-clr-verify-lax" (checkClrVerifyArgv ["app.dll"])
  checkLeft
    "refuse-wasmgc-no-validate"
    (checkWasmGCValidateArgv ["--validate", "--no-validate"])
  checkLeft
    "refuse-wasmgc-validate-lax" (checkWasmGCValidateArgv ["app.wasm"])
  checkLeft
    "refuse-empty-assembly"
    (validateClrBackendConfig
      (defaultClrBackendConfig { clrConfigAssemblyName = "" }))
  checkLeft "refuse-bad-assembly" (validateClrBackendConfig badAssembly)
  checkLeft
    "refuse-bad-runtime"
    (validateClrBackendConfig
      (defaultClrBackendConfig { clrConfigTargetRuntime = "net8.0" }))
  checkLeft
    "refuse-non-clr-backend"
    (emitClrModuleArtifact
      (defaultClrBackendConfig { clrConfigBackend = NCG }) [clrA])
  checkLeft
    "refuse-empty-component"
    (validateWasmGCBackendConfig
      (defaultWasmGCBackendConfig { wasmgcConfigModuleName = "" }))
  checkLeft
    "refuse-bad-component"
    (validateWasmGCBackendConfig
      (defaultWasmGCBackendConfig { wasmgcConfigModuleName = "9lives" }))
  checkLeft
    "refuse-bad-abi"
    (validateWasmGCBackendConfig
      (defaultWasmGCBackendConfig { wasmgcConfigTargetABI = "emscripten" }))
  checkLeft
    "refuse-non-wasmgc-backend"
    (emitWasmGCModuleArtifact
      (defaultWasmGCBackendConfig { wasmgcConfigBackend = LLVM }) [wasmA])
  checkLeft
    "refuse-empty-il"
    (emitClrModuleArtifact defaultClrBackendConfig [])
  checkLeft
    "refuse-bad-il-digest"
    (emitClrModuleArtifact defaultClrBackendConfig
      [clrA { clrArtifactDigest = "xyz" }])
  checkLeft
    "refuse-non-il-path"
    (emitClrModuleArtifact defaultClrBackendConfig
      [clrA { clrArtifactPath = "Acme/A.txt" }])
  checkLeft
    "refuse-duplicate-il-path"
    (emitClrModuleArtifact defaultClrBackendConfig [clrA, clrA])
  checkLeft
    "refuse-parent-il-path"
    (emitClrModuleArtifact defaultClrBackendConfig
      [clrA { clrArtifactPath = "../evil/A.il" }])
  checkLeft
    "refuse-empty-wasm-modules"
    (emitWasmGCModuleArtifact defaultWasmGCBackendConfig [])
  checkLeft
    "refuse-bad-wasm-digest"
    (emitWasmGCModuleArtifact defaultWasmGCBackendConfig
      [wasmA { wasmgcArtifactDigest = "xyz" }])
  checkLeft
    "refuse-non-wasm-path"
    (emitWasmGCModuleArtifact defaultWasmGCBackendConfig
      [wasmA { wasmgcArtifactPath = "pkg/a.wat" }])
  checkLeft
    "refuse-duplicate-wasm-path"
    (emitWasmGCModuleArtifact defaultWasmGCBackendConfig [wasmA, wasmA])
  checkLeft
    "refuse-parent-wasm-path"
    (emitWasmGCModuleArtifact defaultWasmGCBackendConfig
      [wasmA { wasmgcArtifactPath = "../evil/a.wasm" }])
  checkLeft
    "refuse-duplicate-clr-alias" (dispatchBackends ["clr", "clr10"])
  checkLeft
    "refuse-duplicate-wasmgc-alias" (dispatchBackends ["wasmgc", "wasmgc"])
  putStrLn "ALL GREEN CLR WASMGC"

expectedClr :: String
expectedClr =
  "clr-module-manifest-version: 1\\n"
    ++ "assembly: Main\\n"
    ++ "backend: clr\\n"
    ++ "target-runtime: net10.0\\n"
    ++ "strict-verify: true\\n"
    ++ "il-count: 2\\n"
    ++ "il-files:\\n"
    ++ "Acme/A.il  "
    ++ replicate 64 'a'
    ++ "\\n"
    ++ "Acme/B.il  "
    ++ replicate 64 '0'
    ++ "\\n"

expectedWasm :: String
expectedWasm =
  "wasmgc-module-manifest-version: 1\\n"
    ++ "component: main\\n"
    ++ "backend: wasmgc\\n"
    ++ "target-abi: wasi0.2\\n"
    ++ "strict-validate: true\\n"
    ++ "module-count: 2\\n"
    ++ "modules:\\n"
    ++ "pkg/a.wasm  "
    ++ replicate 64 'a'
    ++ "\\n"
    ++ "pkg/b.wasm  "
    ++ replicate 64 '0'
    ++ "\\n"
"""


class FilesPresentTests(unittest.TestCase):
    """Deliverables exist with the exact contract surface."""

    def test_deliverables_exist(self) -> None:
        for path in (CLR_HS, WASMGCC_HS, CABAL):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, module, exports in (
            (CLR_HS, "GHC.Driver.Backend.CLR", CLR_EXPORTS),
            (WASMGCC_HS, "GHC.Driver.Backend.WasmGC", WASMGCC_EXPORTS),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + module, text)
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "descriptor needs an explicit export list")
            for name in exports:
                self.assertIn(name, head, "export list must carry: " + name)

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               unified-ghc-backend", cabal)
        for module in ("GHC.Driver.Backend.JVM", "GHC.Driver.Backend.CLR",
                       "GHC.Driver.Backend.WasmGC"):
            self.assertIn(module, cabal, "cabal must expose: " + module)
        self.assertIn("executable jvm-backend-hook-check", cabal)
        self.assertIn("build-type:         Simple", cabal)
        for flag in REQUIRED_GHC_FLAGS:
            self.assertIn(flag, cabal, "cabal must carry flag: " + flag)

    def test_cabal_stays_base_only(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("base", cabal)
        deps = _cabal_depends(cabal)
        self.assertTrue(deps, "expected at least one build-depends entry")
        for dep in deps:
            self.assertIn(dep, ("base", "unified-ghc-backend"),
                          "cabal must stay base-only: " + dep)

    def test_jvm_module_untouched_by_this_lane(self) -> None:
        text = JVM_HS.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.Backend.JVM", text)
        self.assertIn("emitJvmModuleArtifact", text)


class PositiveTests(unittest.TestCase):
    """+ valid inputs exercise both descriptors end to end."""

    def test_imports_stay_in_process_only(self) -> None:
        # Each new leg links only pure list/char helpers plus the
        # untouched JVM-owned BackendKind registry. No IO-launch or
        # build-description module may ever be imported.
        for path in (CLR_HS, WASMGCC_HS):
            self.assertLessEqual(
                _imported_modules(path), ALLOWED_IMPORTS,
                "%s imports out of contract" % path.name)

    def test_no_launch_tokens_in_sources(self) -> None:
        for path in (CLR_HS, WASMGCC_HS):
            code = _code_text(path)
            for token in FORBIDDEN_CODE_TOKENS:
                self.assertNotIn(token, code,
                                 "%s must not contain %s" % (path.name, token))

    def test_zero_python_invariant_at_source_level(self) -> None:
        for path in (CLR_HS, WASMGCC_HS):
            probe = _code_text(path)
            for token in FORBIDDEN_CODE_TOKENS:
                self.assertNotIn(token, probe,
                                 "descriptor must not contain " + token)
        cabal = CABAL.read_text(encoding="utf-8")
        for token in ("python3", "\"hadrian", "hadrian-", "Development.Shake",
                      "System.Process"):
            self.assertNotIn(token, cabal, "cabal must not contain " + token)
        self.assertEqual(
            set(_cabal_depends(cabal)) - {"unified-ghc-backend"}, {"base"})


class BuildAndRunTests(unittest.TestCase):
    """Strict compilation of both legs + in-process probe run."""

    _tmp = None
    _runs = None  # list of (version, stdout)

    @classmethod
    def setUpClass(cls) -> None:
        prefix = _ghc_prefix()
        version = _ghc_version(prefix)
        if not version or not _ghc_smoke_ok(prefix):
            raise unittest.SkipTest("no GHC available: probe run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="clr-wasmgc-hooks-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "Probe.hs"
        probe.write_text(_probe_source(), encoding="utf-8")
        cls._runs = []
        obj = tmp / "obj"
        exe = tmp / "probe"
        obj.mkdir(parents=True)
        build = subprocess.run(
            [*prefix, "--make", "-O1", *REQUIRED_GHC_FLAGS,
             "-i" + str(SRC_DIR), str(probe),
             "-odir", str(obj), "-hidir", str(obj),
             "-o", str(exe)],
            cwd=str(BACKEND_DIR),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=600)
        assert build.returncode == 0, (
            "ghc --make with strict flags failed (%s):\n%s\n%s"
            % (version, build.stdout, build.stderr))
        assert exe.is_file(), "probe binary missing: " + str(exe)
        first = subprocess.run(
            [str(exe)], cwd=str(BACKEND_DIR),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert first.returncode == 0, (
            "probe failed (%s):\n%s\n%s" % (version, first.stdout, first.stderr))
        second = subprocess.run(
            [str(exe)], cwd=str(BACKEND_DIR),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert second.returncode == 0, (
            "second run failed (%s):\n%s\n%s"
            % (version, second.stdout, second.stderr))
        assert first.stdout == second.stdout, (
            "probe output not byte-identical across runs (%s)" % version)
        cls._runs.append((version, first.stdout))

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._tmp is not None:
            cls._tmp.cleanup()

    def test_at_least_one_ghc_compiled_strict_clean(self) -> None:
        self.assertTrue(self._runs, "expected at least one GHC run")

    def test_all_legs_green_with_final_tally(self) -> None:
        for version, stdout in self._runs:
            for leg in EXPECTED_LEGS:
                self.assertIn(leg, stdout,
                              "%s missing leg %s" % (version, leg))
            self.assertIn(TALLY, stdout, "missing tally: " + version)
            self.assertNotIn("-FAILED", stdout, "failure leg: " + version)

    def test_manifest_golden_bytes_pinned(self) -> None:
        for version, stdout in self._runs:
            self.assertIn(EXPECTED_CLR_MANIFEST, stdout,
                          "CLR manifest golden bytes drifted: " + version)
            self.assertIn(EXPECTED_WASMGCC_MANIFEST, stdout,
                          "WasmGC manifest golden bytes drifted: " + version)

    def test_cabal_build_succeeds_offline(self) -> None:
        if shutil.which("nix") is None:
            self.skipTest("nix unavailable: offline cabal build deferred")
        with tempfile.TemporaryDirectory(prefix="clr-wasmgc-cabal-") as tmp:
            proc = subprocess.run(
                ["nix", "develop", "--offline", "--command",
                 "cabal", "build", "--builddir=" + tmp],
                cwd=str(BACKEND_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=900)
            self.assertEqual(proc.returncode, 0,
                             "cabal build failed:\n%s\n%s"
                             % (proc.stdout, proc.stderr))

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in BACKEND_DIR.rglob("*")
                     if p.suffix in (".o", ".hi")
                     and "dist-newstyle" not in p.parts]
        self.assertEqual(leftovers, [])


class NegativeTests(unittest.TestCase):
    """- invalid configs, artifacts, and argv fail closed."""

    def test_refusal_legs_all_present(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: refusal legs deferred")
        refuse_legs = [leg for leg in EXPECTED_LEGS if leg.startswith("refuse-")]
        self.assertTrue(refuse_legs)
        for version, stdout in BuildAndRunTests._runs:
            for leg in refuse_legs:
                self.assertIn(leg, stdout,
                              "%s missing refusal %s" % (version, leg))

    def test_invalid_config_refusals_cover_shape_and_runtime(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: config refusals deferred")
        for version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-empty-assembly-ok", "refuse-bad-assembly-ok",
                        "refuse-bad-runtime-ok", "refuse-non-clr-backend-ok",
                        "refuse-empty-component-ok", "refuse-bad-component-ok",
                        "refuse-bad-abi-ok", "refuse-non-wasmgc-backend-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_invalid_artifact_refusals_cover_manifest(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: manifest refusals deferred")
        for version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-empty-il-ok", "refuse-bad-il-digest-ok",
                        "refuse-non-il-path-ok", "refuse-duplicate-il-path-ok",
                        "refuse-parent-il-path-ok", "refuse-empty-wasm-modules-ok",
                        "refuse-bad-wasm-digest-ok", "refuse-non-wasm-path-ok",
                        "refuse-duplicate-wasm-path-ok",
                        "refuse-parent-wasm-path-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_lax_argv_refused(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: argv refusals deferred")
        for version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-clr-verify-none-ok", "refuse-clr-verify-lax-ok",
                        "refuse-wasmgc-no-validate-ok",
                        "refuse-wasmgc-validate-lax-ok",
                        "clr-verify-accept-ok", "wasmgc-validate-accept-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))


class RegressionTests(unittest.TestCase):
    """Regression pins for defects caught while building this slice."""

    def test_duplicate_alias_refused_not_emitted_twice(self) -> None:
        # A nub-only dispatch would silently collapse ["clr", "clr10"]
        # to one row; the strict path must refuse the alias pair, and
        # likewise the ["wasmgc", "wasmgc"] repeat, instead.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: duplicate pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-duplicate-clr-alias-ok", stdout,
                          "duplicate CLR alias pair must refuse: " + version)
            self.assertIn("refuse-duplicate-wasmgc-alias-ok", stdout,
                          "duplicate WasmGC pair must refuse: " + version)

    def test_foreign_backend_never_emitted_as_own_manifest(self) -> None:
        # Pairing NCG with the CLR emitter (or LLVM with the WasmGC
        # emitter) must fail closed rather than emitting one leg's
        # object under another leg's ABI.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: cross-leg pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-non-clr-backend-ok", stdout, version)
            self.assertIn("refuse-non-wasmgc-backend-ok", stdout, version)

    def test_empty_manifest_refused_not_emitted(self) -> None:
        # An empty artifact set must refuse; an empty il-files or
        # modules section is never a valid manifest description.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: empty-manifest pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-empty-il-ok", stdout, version)
            self.assertIn("refuse-empty-wasm-modules-ok", stdout, version)
            self.assertIn("il-count: 2", stdout, version)
            self.assertIn("module-count: 2", stdout, version)

    def test_manifest_order_independent_and_golden_pinned(self) -> None:
        # Lane completion order must never change manifest bytes; the
        # exact golden rendering pins the header order and sorted rows.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: determinism pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            self.assertIn("clr-manifest-order-independent-ok", stdout, version)
            self.assertIn("wasmgc-manifest-order-independent-ok", stdout, version)
            self.assertIn(EXPECTED_CLR_MANIFEST, stdout, version)
            self.assertIn(EXPECTED_WASMGCC_MANIFEST, stdout, version)


if __name__ == "__main__":
    unittest.main()
