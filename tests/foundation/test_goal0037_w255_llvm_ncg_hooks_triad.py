# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Goal 0037 Phase B2b LLVM/NCG hooks (w255).

Slice w255-09 implements the Hadrian-free in-process unified backend
legs ``GHC.Driver.Backend.LLVM`` and ``GHC.Driver.Backend.NCG`` plus
the unifying ``GHC.Driver.Backend.Registry`` under
``native-hs/unified-ghc-targets/`` (strictly disjoint from the frozen
``native-hs/unified-ghc/`` island and from the Phase B1
``native-hs/unified-ghc-backend/`` ``JVM`` descriptor owned by another
lane): the validated ``LLVM`` configuration with its deterministic
pipeline rendering and strict ``-fllvm`` gate, the validated ``NCG``
(``-fasm``) configuration with its architecture/triplet agreement
check, and the registry negotiating target capabilities across all
five legs (``JVM`` | ``CLR`` | ``WasmGC`` | ``LLVM`` | ``NCG``) with
cross-compiler triplet checks and fail-closed refusal on
unsupported platform/feature combinations -- with zero Python
dependency and zero build-description evaluation at dispatch time.

Positive (+): deliverables exist with the exact module/export surface;
the Cabal manifest wires the library plus the default-on
``llvm-ncg-hooks-check`` gate with the full strict flag set; the gate
compiles warning-clean with ``ghc --make`` on every available GHC,
runs green end to end (canonical spellings, default validation,
pipeline golden bytes, registry plan golden bytes, order
independence, cross-compilation marking, codegen-selector
acceptance), and two runs emit byte-identical stdout.

Negative (-): unknown or empty/duplicated leg spellings, malformed
host/target triples, out-of-set architectures, triple/arch
mismatches, foreign codegen selectors (``-fasm`` under ``-fllvm``
and vice versa), lax argv, unknown features, and unsupported
leg/feature pairs (``dynamic`` on ``jvm``, ``pic``/``smp`` on
``wasmgc``, ``profiling`` on ``clr``) all fail closed; the Haskell
sources and the Cabal manifest carry zero
Python/subprocess/build-description tokens.

Regression: pins for defects caught while building this slice -- a
duplicated leg entry is refused rather than negotiated twice, a
foreign codegen selector is refused rather than misrouted under
another leg's pipeline, an ``NCG`` triple/arch mismatch is refused
rather than assembled under the wrong triple, a meaningless managed
feature is refused rather than silently dropped, and build artefacts
never leak into ``native-hs/unified-ghc-targets/``.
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
TARGETS_DIR = ROOT / "native-hs" / "unified-ghc-targets"
SRC_DIR = TARGETS_DIR / "src"
BACKEND_DIR = SRC_DIR / "GHC" / "Driver" / "Backend"
LLVM_HS = BACKEND_DIR / "LLVM.hs"
NCG_HS = BACKEND_DIR / "NCG.hs"
REGISTRY_HS = BACKEND_DIR / "Registry.hs"
CHECK_HS = SRC_DIR / "LlvmNcgHooksCheck.hs"
CABAL = TARGETS_DIR / "unified-ghc-targets.cabal"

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

REQUIRED_EXPORTS = {
    "GHC.Driver.Backend.LLVM": (
        "LlvmOptLevel (..)",
        "parseLlvmOptLevel",
        "renderLlvmOptLevel",
        "LlvmBackendConfig (..)",
        "defaultLlvmBackendConfig",
        "supportedLlvmArchs",
        "supportedLlvmOptFlags",
        "validateLlvmBackendConfig",
        "renderLlvmPipeline",
        "requiredLlvmFlags",
        "forbiddenLlvmFlags",
        "checkLlvmArgv",
        "llvmUsesHadrian",
    ),
    "GHC.Driver.Backend.NCG": (
        "NcgArch (..)",
        "parseNcgArch",
        "ncgArchName",
        "NcgBackendConfig (..)",
        "defaultNcgBackendConfig",
        "supportedNcgArchs",
        "validateNcgBackendConfig",
        "renderNcgPipeline",
        "requiredNcgFlags",
        "forbiddenNcgFlags",
        "checkNcgArgv",
        "ncgUsesHadrian",
    ),
    "GHC.Driver.Backend.Registry": (
        "BackendLeg (..)",
        "parseBackendLeg",
        "backendLegName",
        "backendLegIsManaged",
        "BackendTriple (..)",
        "parseBackendTriple",
        "renderBackendTriple",
        "TargetFeature (..)",
        "parseTargetFeature",
        "renderTargetFeature",
        "legSupportsArch",
        "legSupportsFeature",
        "NegotiatedTarget (..)",
        "negotiateTargets",
        "renderNegotiatedTarget",
        "registryUsesHadrian",
    ),
}

EXPECTED_LEGS = (
    "llvm-opt-levels-ok",
    "ncg-arch-canonical-ok",
    "default-configs-valid-ok",
    "llvm-pipeline-golden-ok",
    "ncg-pipeline-golden-ok",
    "registry-order-independent-ok",
    "registry-plan-golden-ok",
    "registry-cross-detected-ok",
    "llvm-argv-accept-ok",
    "ncg-argv-accept-ok",
    "managed-legs-ok",
    "in-process-legs-ok",
    "refuse-unknown-leg-ok",
    "refuse-empty-legs-ok",
    "refuse-duplicate-legs-ok",
    "refuse-bad-triple-ok",
    "refuse-empty-triple-part-ok",
    "refuse-host-triple-ok",
    "refuse-ncg-arch-ok",
    "refuse-ncg-triple-mismatch-ok",
    "refuse-llvm-arch-ok",
    "refuse-llvm-empty-triple-ok",
    "refuse-llvm-asm-flag-ok",
    "refuse-llvm-lax-ok",
    "refuse-ncg-llvm-flag-ok",
    "refuse-ncg-lax-ok",
    "refuse-dynamic-on-jvm-ok",
    "refuse-pic-on-wasmgc-ok",
    "refuse-profiling-on-clr-ok",
    "refuse-smp-on-wasmgc-ok",
    "refuse-unknown-feature-ok",
    "refuse-bad-opt-level-ok",
)

TALLY = "ALL GREEN (32 legs)"

EXPECTED_REGISTRY_ROWS = (
    "registry-leg ncg managed=False",
    "registry-leg llvm managed=False",
    "registry-leg jvm managed=True",
    "registry-leg clr managed=True",
    "registry-leg wasmgc managed=True",
)

EXPECTED_LLVM_PIPELINE = "llvm-pipeline opt=2 triple=aarch64-apple-darwin pic=true\n"

EXPECTED_NCG_PIPELINE = (
    "ncg-pipeline arch=aarch64 triple=aarch64-apple-darwin pic=true smp=true\n"
)

EXPECTED_PLAN = (
    "target-registry-version: 1\n"
    "legs: llvm jvm\n"
    "triple: aarch64-apple-darwin\n"
    "cross: false\n"
    "features: smp\n"
)

# Code-level tokens that must never appear in Haskell code: interpreter
# invocations, subprocess launchers, file IO, and build-description
# modules or package references. The scan strips full-line `--`
# comments first, so prose stating the invariant ("no Python",
# "Hadrian-free") cannot trip it, while the per-leg `UsesHadrian`
# witnesses -- the functions pinning the invariant to `False` for
# every leg -- are explicitly allowed.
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

WITNESS_SUFFIX = "UsesHadrian"

HS_SOURCES = (LLVM_HS, NCG_HS, REGISTRY_HS, CHECK_HS)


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
        for path in (*HS_SOURCES, CABAL):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        sources = (
            (LLVM_HS, "GHC.Driver.Backend.LLVM"),
            (NCG_HS, "GHC.Driver.Backend.NCG"),
            (REGISTRY_HS, "GHC.Driver.Backend.Registry"),
        )
        for path, module in sources:
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + module, text)
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "descriptor needs an explicit export list")
            for name in REQUIRED_EXPORTS[module]:
                self.assertIn(name, head, "export list must carry: " + name)

    def test_legs_cover_all_five_registry_members(self) -> None:
        text = REGISTRY_HS.read_text(encoding="utf-8")
        for leg in ("= NcgLeg", "| LlvmLeg", "| JvmLeg", "| ClrLeg", "| WasmGcLeg"):
            self.assertIn(leg, text, "BackendLeg must cover: " + leg)
        for leg in ("= NcgAArch64", "| NcgX86_64"):
            self.assertIn(leg, NCG_HS.read_text(encoding="utf-8"),
                          "NcgArch must cover: " + leg)
        for leg in ("= LlvmO0", "| LlvmO1", "| LlvmO2", "| LlvmO3"):
            self.assertIn(leg, LLVM_HS.read_text(encoding="utf-8"),
                          "LlvmOptLevel must cover: " + leg)

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               unified-ghc-targets", cabal)
        self.assertIn("GHC.Driver.Backend.LLVM", cabal)
        self.assertIn("GHC.Driver.Backend.NCG", cabal)
        self.assertIn("GHC.Driver.Backend.Registry", cabal)
        self.assertIn("executable llvm-ncg-hooks-check", cabal)
        self.assertIn("main-is:          LlvmNcgHooksCheck.hs", cabal)
        self.assertIn("build-type:         Simple", cabal)
        for flag in REQUIRED_GHC_FLAGS:
            self.assertIn(flag, cabal, "cabal must carry flag: " + flag)

    def test_cabal_stays_base_only(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("base", cabal)
        deps = _cabal_depends(cabal)
        self.assertTrue(deps, "expected at least one build-depends entry")
        for dep in deps:
            self.assertIn(dep, ("base", "unified-ghc-targets"),
                          "cabal must stay base-only: " + dep)

    def test_gate_is_default_on_and_self_contained(self) -> None:
        chk = CHECK_HS.read_text(encoding="utf-8")
        self.assertIn("module Main (main)", chk)
        for token in ("getArgs", "getEnv", "System.Process", "readFile", "writeFile"):
            self.assertNotIn(token, chk, "default-on gate takes no options: " + token)


class PositiveTests(unittest.TestCase):
    """+ valid inputs exercise the descriptors end to end."""

    def test_imports_stay_in_process_only(self) -> None:
        # The leg descriptors link Prelude only; the registry links
        # pure list helpers plus the two leg arch tables it unifies;
        # the gate links the descriptors plus process exit status. No
        # IO-launch or build-description module may ever be imported.
        self.assertEqual(_imported_modules(LLVM_HS), set())
        self.assertEqual(_imported_modules(NCG_HS), set())
        self.assertEqual(_imported_modules(REGISTRY_HS),
                         {"Data.List", "GHC.Driver.Backend.LLVM",
                          "GHC.Driver.Backend.NCG"})
        self.assertEqual(_imported_modules(CHECK_HS),
                         {"GHC.Driver.Backend.LLVM",
                          "GHC.Driver.Backend.NCG",
                          "GHC.Driver.Backend.Registry",
                          "System.Exit"})

    def test_no_launch_tokens_in_sources(self) -> None:
        for path in HS_SOURCES:
            code = _code_text(path)
            self.assertIn(WITNESS_SUFFIX, code,
                          "%s must pin the witness" % path.name)
            probe = code.replace(WITNESS_SUFFIX, "")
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="llvm-ncg-hooks-")
        tmp = Path(cls._tmp.name)
        cls._runs = []
        for index, (ghc, version) in enumerate(candidates):
            tag = "ghc%d" % index
            obj = tmp / tag / "obj"
            exe = tmp / tag / "llvm-ncg-hooks-check"
            obj.mkdir(parents=True)
            build = subprocess.run(
                [ghc, "--make", "-O1", *REQUIRED_GHC_FLAGS,
                 "-i" + str(SRC_DIR), str(CHECK_HS),
                 "-odir", str(obj), "-hidir", str(obj),
                 "-o", str(exe)],
                cwd=str(TARGETS_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=600)
            assert build.returncode == 0, (
                "ghc --make with strict flags failed (%s):\n%s\n%s"
                % (version, build.stdout, build.stderr))
            assert exe.is_file(), "gate binary missing: " + str(exe)
            first = subprocess.run(
                [str(exe)], cwd=str(TARGETS_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300)
            assert first.returncode == 0, (
                "gate failed (%s):\n%s\n%s" % (version, first.stdout, first.stderr))
            second = subprocess.run(
                [str(exe)], cwd=str(TARGETS_DIR),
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

    def test_registry_rows_pin_all_five_legs(self) -> None:
        for _, version, stdout in self._runs:
            for row in EXPECTED_REGISTRY_ROWS:
                self.assertIn(row, stdout,
                              "%s missing registry row %s" % (version, row))

    def test_pipeline_golden_bytes_pinned(self) -> None:
        for _, version, stdout in self._runs:
            self.assertIn(EXPECTED_LLVM_PIPELINE, stdout,
                          "LLVM pipeline golden bytes drifted: " + version)
            self.assertIn(EXPECTED_NCG_PIPELINE, stdout,
                          "NCG pipeline golden bytes drifted: " + version)

    def test_plan_golden_bytes_pinned(self) -> None:
        for _, version, stdout in self._runs:
            self.assertIn(EXPECTED_PLAN, stdout,
                          "registry plan golden bytes drifted: " + version)

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in TARGETS_DIR.rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])


class NegativeTests(unittest.TestCase):
    """- invalid configs, targets, and features fail closed."""

    def test_refusal_legs_all_present(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: refusal legs deferred")
        refuse_legs = [leg for leg in EXPECTED_LEGS if leg.startswith("refuse-")]
        self.assertTrue(refuse_legs)
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in refuse_legs:
                self.assertIn(leg, stdout,
                              "%s missing refusal %s" % (version, leg))

    def test_invalid_config_refusals_cover_shape_and_arch(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: config refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-ncg-arch-ok", "refuse-ncg-triple-mismatch-ok",
                        "refuse-llvm-arch-ok", "refuse-llvm-empty-triple-ok",
                        "refuse-bad-opt-level-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_invalid_target_refusals_cover_dispatch(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: dispatch refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-unknown-leg-ok", "refuse-empty-legs-ok",
                        "refuse-duplicate-legs-ok", "refuse-bad-triple-ok",
                        "refuse-empty-triple-part-ok", "refuse-host-triple-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_foreign_codegen_selectors_refused(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: codegen refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-llvm-asm-flag-ok", "refuse-llvm-lax-ok",
                        "refuse-ncg-llvm-flag-ok", "refuse-ncg-lax-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_unsupported_feature_pairs_refused(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: feature refusals deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-dynamic-on-jvm-ok", "refuse-pic-on-wasmgc-ok",
                        "refuse-profiling-on-clr-ok", "refuse-smp-on-wasmgc-ok",
                        "refuse-unknown-feature-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_zero_python_invariant_at_source_level(self) -> None:
        for path in HS_SOURCES:
            probe = _code_text(path).replace(WITNESS_SUFFIX, "")
            for token in FORBIDDEN_CODE_TOKENS:
                self.assertNotIn(token, probe,
                                 "descriptor must not contain " + token)
        cabal = CABAL.read_text(encoding="utf-8")
        for token in ("python3", "\"hadrian", "hadrian-", "Development.Shake",
                      "System.Process"):
            self.assertNotIn(token, cabal, "cabal must not contain " + token)
        self.assertEqual(_imported_modules(LLVM_HS), set())
        self.assertEqual(_imported_modules(NCG_HS), set())
        self.assertEqual(
            set(_cabal_depends(cabal)) - {"unified-ghc-targets"}, {"base"})


class RegressionTests(unittest.TestCase):
    """Regression pins for defects caught while building this slice."""

    def test_duplicate_leg_refused_not_negotiated_twice(self) -> None:
        # A nub-only dispatch silently collapses ["llvm", "llvm"] to
        # one row; the strict path must refuse the duplicate instead.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: duplicate pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-duplicate-legs-ok", stdout,
                          "duplicate legs must refuse: " + version)
            self.assertIn("registry-order-independent-ok", stdout, version)

    def test_foreign_codegen_selector_never_misrouted(self) -> None:
        # Selecting -fasm under the LLVM leg (or -fllvm under NCG)
        # must fail closed rather than emitting one leg's object
        # under another leg's pipeline.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: cross-leg pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-llvm-asm-flag-ok", stdout, version)
            self.assertIn("refuse-ncg-llvm-flag-ok", stdout, version)

    def test_triple_arch_mismatch_refused_not_assembled(self) -> None:
        # An NCG configuration whose triple opens with a different
        # architecture than the configured leg member must refuse
        # rather than assemble under the wrong triple.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: mismatch pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-ncg-triple-mismatch-ok", stdout, version)
            self.assertIn("refuse-llvm-arch-ok", stdout, version)

    def test_meaningless_managed_feature_refused_not_dropped(self) -> None:
        # A feature that is meaningless for a managed image (position
        # independence, dynamic objects) must refuse rather than be
        # silently dropped from the plan.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: managed-feature pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-dynamic-on-jvm-ok", stdout, version)
            self.assertIn("refuse-pic-on-wasmgc-ok", stdout, version)

    def test_golden_bytes_pinned_and_deterministic(self) -> None:
        # Lane completion order must never change plan bytes; the
        # exact golden renderings pin the pipeline field order and
        # the plan field order with canonical leg order.
        if not BuildAndRunTests._runs:
            self.skipTest("gate has not run: determinism pin deferred")
        for _, version, stdout in BuildAndRunTests._runs:
            self.assertIn("registry-order-independent-ok", stdout, version)
            self.assertIn("registry-plan-golden-ok", stdout, version)
            self.assertIn(EXPECTED_PLAN, stdout, version)
            self.assertIn(EXPECTED_LLVM_PIPELINE, stdout, version)
            self.assertIn(EXPECTED_NCG_PIPELINE, stdout, version)


if __name__ == "__main__":
    unittest.main()
