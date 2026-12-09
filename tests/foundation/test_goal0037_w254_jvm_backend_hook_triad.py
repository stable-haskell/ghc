# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Goal 0037 Phase B1 JVM hook (w254).

Slice w254 implements the Hadrian-free in-process unified backend
descriptor ``GHC.Driver.Backend.JVM`` under
``native-hs/unified-ghc-backend/`` (strictly disjoint from the frozen
``native-hs/unified-ghc/`` island owned by slot-07): the closed
``BackendKind`` enumeration (``NCG | LLVM | JVM | CLR | WasmGC``), the
validated ``JvmBackendConfig``, the deterministic ``.jar`` module
manifest (``emitJvmModuleArtifact``), and the strict ``-Xverify``
validator hook (``checkJvmVerifyArgv``), with zero Python dependency
and zero build-description evaluation at dispatch time.

Positive (+): deliverables exist with the exact module/export surface;
the Cabal manifest wires the library plus the default-on
``jvm-backend-hook-check`` gate with the full strict flag set; the
gate compiles warning-clean with ``ghc --make`` on every available
GHC, runs green end to end (in-process dispatch roundtrip, manifest
golden bytes, order independence, verifier acceptance), and two runs
emit byte-identical stdout.

Negative (-): invalid configurations (empty/ill-formed module name,
unpinned release), cross-leg emission (a non-``JVM`` backend driving
``JVM`` emission), empty/invalid/duplicated class sets, unknown or
empty dispatch spellings, and lax verifier argv (``-Xverify:none`` or
a missing ``-Xverify:all``) all fail closed; the Haskell sources and
the Cabal manifest carry zero Python/subprocess/build-description
tokens.

Regression: pins for defects caught while building this slice -- a
duplicated backend entry is refused rather than emitted twice, a
non-``JVM`` backend is refused by the ``JVM`` emitter rather than
misrouted to ``jar``, an empty class set is refused rather than
emitted as an empty manifest, and build artefacts never leak into
``native-hs/unified-ghc-backend/``.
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
JVM_HS = SRC_DIR / "GHC" / "Driver" / "Backend" / "JVM.hs"
CHECK_HS = SRC_DIR / "JvmBackendHookCheck.hs"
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

REQUIRED_EXPORTS = (
    "BackendKind (..)",
    "parseBackendKind",
    "parseBackendTarget",
    "dispatchBackends",
    "renderBackendDispatch",
    "backendKindName",
    "backendKindTriple",
    "backendKindIsManaged",
    "backendKindEmitsSubprocess",
    "backendUsesHadrian",
    "JvmBackendConfig (..)",
    "defaultJvmBackendConfig",
    "supportedJvmReleases",
    "validateJvmBackendConfig",
    "JvmClassArtifact (..)",
    "validateJvmClassArtifact",
    "renderJvmManifest",
    "emitJvmModuleArtifact",
    "strictJvmVerifyFlags",
    "forbiddenJvmVerifyFlags",
    "checkJvmVerifyArgv",
)

EXPECTED_LEGS = (
    "names-canonical-ok",
    "managed-legs-ok",
    "in-process-legs-ok",
    "dispatch-roundtrip-ok",
    "dispatch-rerender-stable-ok",
    "default-config-valid-ok",
    "manifest-order-independent-ok",
    "manifest-golden-ok",
    "verify-accept-ok",
    "refuse-verify-none-ok",
    "refuse-verify-lax-ok",
    "refuse-unknown-backend-ok",
    "refuse-empty-item-ok",
    "refuse-unknown-item-ok",
    "refuse-duplicate-backend-ok",
    "refuse-empty-dispatch-ok",
    "refuse-empty-module-ok",
    "refuse-bad-module-ok",
    "refuse-bad-release-ok",
    "refuse-non-jvm-backend-ok",
    "refuse-empty-classes-ok",
    "refuse-bad-digest-ok",
    "refuse-non-class-path-ok",
    "refuse-duplicate-path-ok",
    "refuse-parent-path-ok",
)

TALLY = "ALL GREEN (25 legs)"

EXPECTED_DESCRIPTORS = (
    "backend-kind ncg aarch64-apple-darwin managed=False subprocess=False hadrian=False",
    "backend-kind llvm llvm-bitcode managed=False subprocess=False hadrian=False",
    "backend-kind jvm jvm-unknown-java25 managed=True subprocess=False hadrian=False",
    "backend-kind clr clr-unknown-clr10 managed=True subprocess=False hadrian=False",
    "backend-kind wasmgc wasm32-unknown-wasmgc managed=True subprocess=False hadrian=False",
)

EXPECTED_DISPATCH = (
    "ncg  aarch64-apple-darwin  native",
    "llvm  llvm-bitcode  bc",
    "jvm  jvm-unknown-java25  jar",
    "clr  clr-unknown-clr10  dll",
    "wasmgc  wasm32-unknown-wasmgc  wasm",
)

EXPECTED_MANIFEST = (
    "jvm-module-manifest-version: 1\n"
    "module: Main\n"
    "backend: jvm\n"
    "target-release: 25\n"
    "strict-verify: true\n"
    "class-count: 2\n"
    "classes:\n"
    "com/acme/A.class  " + "a" * 64 + "\n"
    "com/acme/B.class  " + "0" * 64 + "\n"
)

# Code-level tokens that must never appear in Haskell code: interpreter
# invocations, subprocess launchers, file IO, and build-description
# modules or package references. The scan strips full-line `--`
# comments first, so prose stating the invariant ("no Python",
# "Hadrian-free") cannot trip it, while the `backendUsesHadrian`
# witness itself -- the function pinning the invariant to `False` for
# every leg -- is explicitly allowed.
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

ALLOWED_WITNESS = "backendUsesHadrian"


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


def _ghc_smoke_ok(ghc):
    """Return True when *ghc* compiles a trivial probe warning-clean."""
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
                [ghc, "--make", "-O1", "-Wall", "-Werror", str(src),
                 "-o", str(Path(tmp) / "probe")],
                capture_output=True, text=True, timeout=300, check=False,
            )
            return proc.returncode == 0
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False


def _ghc_candidates():
    """Return ``[(ghc_path, version)]`` for every GHC that compiles.

    A candidate must report a version *and* pass a smoke ``ghc
    --make`` probe: wrapper scripts that join argv into one string
    (``Unknown argument '--make -O1 ...'``) are refused here rather
    than failing the gate build below.
    """
    found = []
    seen_paths = set()
    seen_versions = set()
    paths = []
    which = shutil.which("ghc")
    if which:
        paths.append(which)
    paths.extend(sorted(glob.glob("/nix/store/*/bin/ghc")))
    for path in paths:
        try:
            real = str(Path(path).resolve())
        except OSError:
            continue
        if real in seen_paths:
            continue
        try:
            proc = subprocess.run(
                [path, "--version"],
                capture_output=True, text=True, timeout=60, check=False,
            )
        except (OSError, subprocess.TimeoutExpired, ValueError):
            continue
        version = (proc.stdout + proc.stderr).strip()
        if proc.returncode != 0 or not version or version in seen_versions:
            continue
        if not _ghc_smoke_ok(path):
            continue
        seen_paths.add(real)
        seen_versions.add(version)
        found.append((path, version))
    return found


class FilesPresentTests(unittest.TestCase):
    """Deliverables exist with the exact contract surface."""

    def test_deliverables_exist(self) -> None:
        for path in (JVM_HS, CHECK_HS, CABAL):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_module_header_and_export_list(self) -> None:
        text = JVM_HS.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.Backend.JVM", text)
        self.assertIn("BackendKind", text)
        self.assertIn("JvmBackendConfig", text)
        self.assertIn("emitJvmModuleArtifact", text)
        head, _, _ = text.partition(" where")
        self.assertIn("(", head, "descriptor needs an explicit export list")
        for name in REQUIRED_EXPORTS:
            self.assertIn(name, head, "export list must carry: " + name)

    def test_backend_kind_covers_all_five_legs(self) -> None:
        text = JVM_HS.read_text(encoding="utf-8")
        for leg in ("= NCG", "| LLVM", "| JVM", "| CLR", "| WasmGC"):
            self.assertIn(leg, text, "BackendKind must cover: " + leg)

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               unified-ghc-backend", cabal)
        self.assertIn("GHC.Driver.Backend.JVM", cabal)
        self.assertIn("executable jvm-backend-hook-check", cabal)
        self.assertIn("main-is:          JvmBackendHookCheck.hs", cabal)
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

    def test_gate_is_default_on_and_self_contained(self) -> None:
        chk = CHECK_HS.read_text(encoding="utf-8")
        self.assertIn("module Main (main)", chk)
        for token in ("getArgs", "getEnv", "System.Process", "readFile", "writeFile"):
            self.assertNotIn(token, chk, "default-on gate takes no options: " + token)


class PositiveTests(unittest.TestCase):
    """+ valid inputs exercise the descriptor end to end."""

    def test_imports_stay_in_process_only(self) -> None:
        # The descriptor links only pure list/char helpers; the gate
        # links the descriptor plus process exit status. No IO-launch
        # or build-description module may ever be imported.
        self.assertEqual(_imported_modules(JVM_HS),
                         {"Data.Char", "Data.List"})
        self.assertEqual(_imported_modules(CHECK_HS),
                         {"GHC.Driver.Backend.JVM", "System.Exit"})

    def test_no_launch_tokens_in_sources(self) -> None:
        for path in (JVM_HS, CHECK_HS):
            code = _code_text(path)
            self.assertIn(ALLOWED_WITNESS, code,
                          "%s must pin the witness" % path.name)
            probe = code.replace(ALLOWED_WITNESS, "")
            for token in FORBIDDEN_CODE_TOKENS:
                self.assertNotIn(token, probe,
                                 "%s must not contain %s" % (path.name, token))


class BuildAndRunTests(unittest.TestCase):
    """Strict compilation on available GHCs + in-process gate run."""

    _tmp = None
    _runs = None  # list of (ghc_path, version, stdout)

    @classmethod
    def setUpClass(cls) -> None:
        candidates = _ghc_candidates()
        if not candidates:
            raise unittest.SkipTest("no GHC available: hook run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="jvm-backend-hook-")
        tmp = Path(cls._tmp.name)
        cls._runs = []
        for index, (ghc, version) in enumerate(candidates):
            tag = "ghc%d" % index
            obj = tmp / tag / "obj"
            exe = tmp / tag / "jvm-backend-hook-check"
            obj.mkdir(parents=True)
            build = subprocess.run(
                [ghc, "--make", "-O1", *REQUIRED_GHC_FLAGS,
                 "-i" + str(SRC_DIR), str(CHECK_HS),
                 "-odir", str(obj), "-hidir", str(obj),
                 "-o", str(exe)],
                cwd=str(BACKEND_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=600)
            assert build.returncode == 0, (
                "ghc --make with strict flags failed (%s):\n%s\n%s"
                % (version, build.stdout, build.stderr))
            assert exe.is_file(), "gate binary missing: " + str(exe)
            first = subprocess.run(
                [str(exe)], cwd=str(BACKEND_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300)
            assert first.returncode == 0, (
                "gate failed (%s):\n%s\n%s" % (version, first.stdout, first.stderr))
            second = subprocess.run(
                [str(exe)], cwd=str(BACKEND_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300)
            assert second.returncode == 0, (
                "second run failed (%s):\n%s\n%s"
                % (version, second.stdout, second.stderr))
            assert first.stdout == second.stdout, (
                "gate output not byte-identical across runs (%s)" % version)
            cls._runs.append((ghc, version, first.stdout))

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._tmp is not None:
            cls._tmp.cleanup()

    def test_at_least_one_ghc_compiled_strict_clean(self) -> None:
        self.assertTrue(self._runs, "expected at least one GHC run")

    def test_all_legs_green_with_final_tally(self) -> None:
        for _, version, stdout in self._runs:
            for leg in EXPECTED_LEGS:
                self.assertIn(leg, stdout,
                              "%s missing leg %s" % (version, leg))
            self.assertIn(TALLY, stdout, "missing tally: " + version)
            self.assertNotIn("-FAILED", stdout, "failure leg: " + version)

    def test_descriptor_rows_pin_all_five_legs(self) -> None:
        for _, version, stdout in self._runs:
            for row in EXPECTED_DESCRIPTORS:
                self.assertIn(row, stdout,
                              "%s missing descriptor %s" % (version, row))

    def test_dispatch_rendering_pins_canonical_rows(self) -> None:
        for _, version, stdout in self._runs:
            for row in EXPECTED_DISPATCH:
                self.assertIn(row, stdout,
                              "%s missing dispatch row %s" % (version, row))

    def test_manifest_golden_bytes_pinned(self) -> None:
        for _, version, stdout in self._runs:
            self.assertIn(EXPECTED_MANIFEST, stdout,
                          "manifest golden bytes drifted: " + version)

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in BACKEND_DIR.rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])


class NegativeTests(unittest.TestCase):
    """- invalid configs, targets, and class sets fail closed."""

    def test_refusal_legs_all_present(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: refusal legs deferred")
        refuse_legs = [leg for leg in EXPECTED_LEGS if leg.startswith("refuse-")]
        self.assertTrue(refuse_legs)
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in refuse_legs:
                self.assertIn(leg, stdout,
                              "%s missing refusal %s" % (version, leg))

    def test_invalid_config_refusals_cover_shape_and_release(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: config refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-empty-module-ok", "refuse-bad-module-ok",
                        "refuse-bad-release-ok", "refuse-non-jvm-backend-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_invalid_target_refusals_cover_dispatch(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: dispatch refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-unknown-backend-ok", "refuse-empty-item-ok",
                        "refuse-unknown-item-ok", "refuse-empty-dispatch-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_invalid_class_set_refusals_cover_manifest(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: manifest refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-empty-classes-ok", "refuse-bad-digest-ok",
                        "refuse-non-class-path-ok", "refuse-duplicate-path-ok",
                        "refuse-parent-path-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_lax_verifier_argv_refused(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: verifier refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-verify-none-ok", stdout)
            self.assertIn("refuse-verify-lax-ok", stdout)
            self.assertIn("verify-accept-ok", stdout)

    def test_zero_python_invariant_at_source_level(self) -> None:
        for path in (JVM_HS, CHECK_HS):
            probe = _code_text(path).replace(ALLOWED_WITNESS, "")
            for token in FORBIDDEN_CODE_TOKENS:
                self.assertNotIn(token, probe,
                                 "descriptor must not contain " + token)
        cabal = CABAL.read_text(encoding="utf-8")
        for token in ("python3", "\"hadrian", "hadrian-", "Development.Shake",
                      "System.Process"):
            self.assertNotIn(token, cabal, "cabal must not contain " + token)
        self.assertEqual(_imported_modules(JVM_HS), {"Data.Char", "Data.List"})
        self.assertEqual(
            set(_cabal_depends(cabal)) - {"unified-ghc-backend"}, {"base"})


class RegressionTests(unittest.TestCase):
    """Regression pins for defects caught while building this slice."""

    def test_duplicate_backend_refused_not_emitted_twice(self) -> None:
        # A nub-only dispatch silently collapses ["jvm", "jvm25"] to one
        # row; the strict path must refuse the alias pair instead.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: duplicate pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-duplicate-backend-ok", stdout,
                          "duplicate alias pair must refuse: " + version)
            self.assertIn("dispatch-rerender-stable-ok", stdout, version)

    def test_non_jvm_backend_never_emitted_as_jar(self) -> None:
        # Pairing NCG with the JVM emitter must fail closed rather than
        # emitting one leg's object under another leg's ABI.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: cross-leg pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-non-jvm-backend-ok", stdout, version)

    def test_empty_manifest_refused_not_emitted(self) -> None:
        # An empty class set must refuse; an empty manifest row section
        # is never a valid .jar description.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: empty-manifest pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-empty-classes-ok", stdout, version)
            self.assertIn("class-count: 2", stdout, version)

    def test_manifest_order_independent_and_golden_pinned(self) -> None:
        # Lane completion order must never change manifest bytes; the
        # exact golden rendering pins the header order and sorted rows.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: determinism pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("manifest-order-independent-ok", stdout, version)
            self.assertIn("manifest-golden-ok", stdout, version)
            self.assertIn(EXPECTED_MANIFEST, stdout, version)


if __name__ == "__main__":
    unittest.main()
