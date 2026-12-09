# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Goal 0037 Phase E3 (w258).

Slice w258-12 deepens ``native-hs/unified-ghc-backend/`` and
``native-hs/unified-ghc-targets/`` so all five legs (NCG, LLVM, JVM,
CLR, WasmGC) route through one unified pure-Haskell target contract:
``GHC.Driver.Backend.TargetProfile`` (backend package: per-leg
``INV-COMP-003`` triple, object format, and linker hook, the canonical
``--target jvm|llvm|ncg|clr|wasmgc`` selector, and backend/target
agreement) and ``GHC.Driver.Backend.TargetRouting`` (targets package:
the same profile keyed by registry leg plus
``routeTargetLowering`` agreeing a ``--backend`` spelling with a
``--target`` spelling and a target triple, refusing unknown
spellings, mismatched pairs, malformed triples, and arches the leg
cannot lower). Both ship a default-on gate
(``target-profile-check`` / ``target-routing-check``) wired in their
Cabal manifests, with zero Python and zero build-description
evaluation at dispatch time.

Positive (+): deliverables exist with the exact module/export
surface; both Cabal manifests expose the new modules plus their
default-on gates with the full strict flag set; the gates compile
warning-clean with ``ghc --make`` on every available GHC (9.8.4 and
9.14 lines) and run green end to end (canonical profile rows,
order independence, lowering golden bytes, cross-package profile
coherence via a temporary probe importing both contracts), and two
runs emit byte-identical stdout.

Negative (-): unknown or empty ``--target`` spellings, per-leg
aliases at the unified selector (``jvm25``), unknown backends,
mismatched backend/target combos, malformed triples, and arches the
leg cannot lower all fail closed; the new Haskell sources and both
Cabal manifests carry zero Python/subprocess/build-description
tokens and stay base-only.

Regression: pins for defects caught while building this slice -- a
mismatched backend/target pair is refused rather than emitting one
leg's object under another leg's ABI, an unknown ``--target`` is
refused rather than defaulting to a silent leg, a per-leg alias is
refused at the unified selector rather than accepted, and build
artefacts never leak into either owned source tree.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BACKEND_DIR = ROOT / "native-hs" / "unified-ghc-backend"
TARGETS_DIR = ROOT / "native-hs" / "unified-ghc-targets"
BACKEND_SRC = BACKEND_DIR / "src"
TARGETS_SRC = TARGETS_DIR / "src"
PROFILE_HS = BACKEND_SRC / "GHC" / "Driver" / "Backend" / "TargetProfile.hs"
PROFILE_CHECK_HS = BACKEND_SRC / "TargetProfileCheck.hs"
ROUTING_HS = TARGETS_SRC / "GHC" / "Driver" / "Backend" / "TargetRouting.hs"
ROUTING_CHECK_HS = TARGETS_SRC / "TargetRoutingCheck.hs"
BACKEND_CABAL = BACKEND_DIR / "unified-ghc-backend.cabal"
TARGETS_CABAL = TARGETS_DIR / "unified-ghc-targets.cabal"

NEW_SOURCES = (PROFILE_HS, PROFILE_CHECK_HS, ROUTING_HS, ROUTING_CHECK_HS)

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

PROFILE_EXPORTS = (
    "targetObjectFormat",
    "targetLinkerHook",
    "targetProfileRow",
    "renderTargetProfiles",
    "parseTargetSpelling",
    "checkBackendTargetCombo",
    "selectLoweringTarget",
    "targetProfileUsesHadrian",
)

ROUTING_EXPORTS = (
    "RoutedLowering (..)",
    "routingTriple",
    "routingObjectFormat",
    "routingLinkerHook",
    "routingProfileRow",
    "parseRoutingTarget",
    "routeTargetLowering",
    "renderRoutedLowering",
    "targetRoutingUsesHadrian",
)

EXPECTED_PROFILE_LEGS = (
    "profiles-canonical-ok",
    "profiles-order-independent-ok",
    "target-spellings-ok",
    "select-agree-ok",
    "in-process-profile-ok",
    "refuse-unknown-target-ok",
    "refuse-empty-target-ok",
    "refuse-target-alias-ok",
    "refuse-unknown-backend-ok",
    "refuse-empty-backend-ok",
    "refuse-empty-select-target-ok",
    "refuse-mismatch-jvm-llvm-ok",
    "refuse-mismatch-ncg-wasmgc-ok",
    "refuse-mismatch-combo-ok",
)

EXPECTED_ROUTING_LEGS = (
    "routing-rows-canonical-ok",
    "routing-target-spellings-ok",
    "route-llvm-golden-ok",
    "route-jvm-golden-ok",
    "route-every-leg-canonical-ok",
    "in-process-routing-ok",
    "refuse-unknown-routing-target-ok",
    "refuse-empty-routing-target-ok",
    "refuse-routing-alias-ok",
    "refuse-unknown-routing-backend-ok",
    "refuse-routing-mismatch-ok",
    "refuse-routing-mismatch-native-ok",
    "refuse-routing-triple-ok",
    "refuse-routing-label-triple-ok",
    "refuse-routing-arch-ok",
    "refuse-routing-empty-backend-ok",
)

EXPECTED_PROBE_LEGS = (
    "coherent-ncg-ok",
    "coherent-llvm-ok",
    "coherent-jvm-ok",
    "coherent-clr-ok",
    "coherent-wasmgc-ok",
    "coherent-select-route-agree-ok",
    "coherent-select-route-refuse-ok",
)

TALLY_PROFILE = "ALL GREEN TARGET PROFILE (14 legs)"
TALLY_ROUTING = "ALL GREEN TARGET ROUTING (16 legs)"

EXPECTED_PROFILE_ROWS = (
    "ncg  aarch64-apple-darwin  o  cc",
    "llvm  llvm-bitcode  bc  llvm-link",
    "jvm  jvm-unknown-java25  class  jar",
    "clr  clr-unknown-clr10  il  ilasm",
    "wasmgc  wasm32-unknown-wasmgc  wasm  wasm-ld",
)

EXPECTED_LLVM_LOWERING = (
    "routed-target-version: 1\n"
    "leg: llvm\n"
    "triple: aarch64-apple-darwin\n"
    "object-format: bc\n"
    "linker-hook: llvm-link\n"
)

EXPECTED_JVM_LOWERING = (
    "routed-target-version: 1\n"
    "leg: jvm\n"
    "triple: jvm-unknown-java25\n"
    "object-format: class\n"
    "linker-hook: jar\n"
)

# Code-level tokens that must never appear in Haskell code: interpreter
# invocations, subprocess launchers, file IO, and build-description
# modules or package references. The scan strips full-line `--`
# comments first, so prose stating the invariant ("no Python",
# "Hadrian-free") cannot trip it, while the per-contract
# `UsesHadrian` witnesses -- the functions pinning the invariant to
# `False` for the unified contract -- are explicitly allowed.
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

SUPPORTED_GHC_LINES = ("9.8.4", "9.14")


def _toolchain_note():
    """One-line host toolchain state for skip/report messages.

    Records the Java toolchain presence (repo rule: checked BEFORE
    any ``nix develop`` fallback) and whether this run already lives
    inside an active Nix shell (which must never nest another
    ``nix develop`` evaluation).
    """
    return "JAVA_HOME=%r javac=%s IN_NIX_SHELL=%r nix=%s" % (
        os.environ.get("JAVA_HOME", ""),
        shutil.which("javac") is not None,
        os.environ.get("IN_NIX_SHELL", ""),
        shutil.which("nix") is not None,
    )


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


def _ghc_smoke_ok(argv):
    """Return True when *argv* compiles a trivial probe warning-clean."""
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
                [*argv, "--make", "-O1", "-Wall", "-Werror", str(src),
                 "-o", str(Path(tmp) / "probe")],
                capture_output=True, text=True, timeout=300, check=False,
            )
            return proc.returncode == 0
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False


def _store_ghc_argvs(deadline_s=60.0, cap=4):
    """Best-effort bounded scan for store GHCs (e.g. a 9.14 oracle).

    Single top-level ``/nix/store`` pass, name-filtered (never a
    recursive scan): entries whose name mentions ``ghc`` but not
    ``dummy`` and that carry an executable ``bin/ghc`` become
    candidates. Time-boxed and capped.
    """
    argvs = []
    try:
        entries = os.scandir("/nix/store")
    except OSError:
        return argvs
    deadline = time.monotonic() + deadline_s
    with entries:
        for entry in entries:
            if time.monotonic() > deadline or len(argvs) >= cap:
                break
            name = entry.name
            if "ghc" not in name or "dummy" in name:
                continue
            ghc = os.path.join(entry.path, "bin", "ghc")
            try:
                if os.access(ghc, os.X_OK):
                    argvs.append([ghc])
            except OSError:
                continue
    return argvs


def _ghc_candidates():
    """Return ``[(argv, version)]`` for every GHC that compiles.

    A candidate must report a Glasgow version *and* pass a smoke
    ``ghc --make`` probe. ``PATH`` wins; otherwise the pinned Nix
    shell provides GHC offline -- but only outside an active Nix
    shell (never nest ``nix develop``), with the host Java toolchain
    state checked first per repo rule; finally a bounded store scan
    picks up pinned oracle GHCs (the 9.14 line).
    """
    found = []
    seen_versions = set()
    raws = []
    which = shutil.which("ghc")
    if which:
        raws.append([which])
    in_shell = os.environ.get("IN_NIX_SHELL", "") != ""
    if not in_shell and shutil.which("nix") is not None:
        raws.append(["nix", "develop", "--offline", "--command", "ghc"])
    if not in_shell:
        # Bounded best-effort scan for pinned oracle GHCs (the 9.14
        # line). Skipped inside a Nix shell: PATH already carries the
        # provisioned toolchain and nesting is forbidden.
        raws.extend(_store_ghc_argvs())
    for argv in raws:
        try:
            proc = subprocess.run(
                [*argv, "--version"],
                capture_output=True, text=True, timeout=60, check=False,
            )
        except (OSError, subprocess.TimeoutExpired, ValueError):
            continue
        version = (proc.stdout + proc.stderr).strip()
        if proc.returncode != 0 or not version or "Glasgow" not in version:
            continue
        if version in seen_versions:
            continue
        # Only the pinned compiler lines verify this contract; other
        # lines (e.g. an older oracle GHC) are not admitted.
        if not any(line in version for line in SUPPORTED_GHC_LINES):
            continue
        if not _ghc_smoke_ok(argv):
            continue
        seen_versions.add(version)
        found.append((argv, version))
    return found


def _cabal_prefix():
    """Return the argv prefix reaching ``cabal``, or None.

    Direct ``cabal`` wins; otherwise the pinned Nix shell provides it
    offline -- but only outside an active Nix shell (never nest
    ``nix develop``), with the host Java toolchain state (see
    ``_toolchain_note``) checked first per repo rule.
    """
    if shutil.which("cabal"):
        return ["cabal"]
    if os.environ.get("IN_NIX_SHELL", "") != "":
        return None
    if shutil.which("nix") is None:
        return None
    return ["nix", "develop", "--offline", "--command", "cabal"]


def _coherence_probe_source():
    """Haskell probe importing BOTH new contracts end to end.

    The probe is written to a temporary directory (never committed);
    it links ``TargetProfile`` (backend package) with
    ``TargetRouting`` (targets package) and prints one
    ``coherent-<leg>-ok`` line per agreement behavior plus every
    profile row from both sides.
    """
    return """-- Probe for the w258 unified target contract (temporary, uncommitted).
module Main (main) where

import Data.Either (isRight)
import GHC.Driver.Backend.JVM (BackendKind (..))
import GHC.Driver.Backend.Registry (BackendLeg (..))
import GHC.Driver.Backend.TargetProfile
  ( selectLoweringTarget
  , targetProfileRow
  )
import GHC.Driver.Backend.TargetRouting
  ( routeTargetLowering
  , routingProfileRow
  )
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check leg True = putStrLn (leg ++ "-ok")
check leg False = do
  putStrLn (leg ++ "-FAILED")
  exitFailure

checkRow :: String -> BackendKind -> BackendLeg -> IO ()
checkRow leg profileLeg routingLeg =
  check
    ("coherent-" ++ leg)
    (targetProfileRow profileLeg == routingProfileRow routingLeg)

main :: IO ()
main = do
  mapM_ (putStrLn . targetProfileRow) [NCG, LLVM, JVM, CLR, WasmGC]
  mapM_
    (putStrLn . routingProfileRow)
    [NcgLeg, LlvmLeg, JvmLeg, ClrLeg, WasmGcLeg]
  checkRow "ncg" NCG NcgLeg
  checkRow "llvm" LLVM LlvmLeg
  checkRow "jvm" JVM JvmLeg
  checkRow "clr" CLR ClrLeg
  checkRow "wasmgc" WasmGC WasmGcLeg
  check
    "coherent-select-route-agree"
    ( isRight (selectLoweringTarget "jvm" "jvm")
        && isRight
          (routeTargetLowering "jvm" "jvm" "jvm-unknown-java25")
    )
  check
    "coherent-select-route-refuse"
    ( not (isRight (selectLoweringTarget "jvm" "llvm"))
        && not
          (isRight
            (routeTargetLowering "jvm" "llvm" "aarch64-apple-darwin"))
    )
  putStrLn "ALL GREEN TARGET COHERENCE"
"""


def _build_gate(argv, src_dir, main_file, workdir, tag, tmp):
    """Compile one gate ``ghc --make`` warning-clean; return exe path."""
    obj = tmp / tag / "obj"
    exe = tmp / tag / "exe"
    obj.mkdir(parents=True)
    build = subprocess.run(
        [*argv, "--make", "-O1", *REQUIRED_GHC_FLAGS,
         "-i" + str(src_dir), str(main_file),
         "-odir", str(obj), "-hidir", str(obj),
         "-o", str(exe)],
        cwd=str(workdir),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=600)
    return (build, exe)


def _run_twice(exe, workdir, version):
    """Run *exe* twice; both must pass with byte-identical stdout."""
    first = subprocess.run(
        [str(exe)], cwd=str(workdir),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=300)
    assert first.returncode == 0, (
        "gate failed (%s):\n%s\n%s" % (version, first.stdout, first.stderr))
    second = subprocess.run(
        [str(exe)], cwd=str(workdir),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=300)
    assert second.returncode == 0, (
        "second run failed (%s):\n%s\n%s"
        % (version, second.stdout, second.stderr))
    assert first.stdout == second.stdout, (
        "gate output not byte-identical across runs (%s)" % version)
    return first.stdout


class FilesPresentTests(unittest.TestCase):
    """Deliverables exist with the exact contract surface."""

    def test_deliverables_exist(self) -> None:
        for path in (*NEW_SOURCES, BACKEND_CABAL, TARGETS_CABAL):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, module, exports in (
            (PROFILE_HS, "GHC.Driver.Backend.TargetProfile", PROFILE_EXPORTS),
            (ROUTING_HS, "GHC.Driver.Backend.TargetRouting", ROUTING_EXPORTS),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + module, text)
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "contract needs an explicit export list")
            for name in exports:
                self.assertIn(name, head, "export list must carry: " + name)

    def test_all_five_legs_covered_on_both_sides(self) -> None:
        profile = PROFILE_HS.read_text(encoding="utf-8")
        for leg in ("NCG", "LLVM", "JVM", "CLR", "WasmGC"):
            self.assertIn(leg, profile, "profile must cover: " + leg)
        routing = ROUTING_HS.read_text(encoding="utf-8")
        for leg in ("NcgLeg", "LlvmLeg", "JvmLeg", "ClrLeg", "WasmGcLeg"):
            self.assertIn(leg, routing, "routing must cover: " + leg)
        for gate in (PROFILE_CHECK_HS, ROUTING_CHECK_HS):
            self.assertIn("module Main (main)", gate.read_text(encoding="utf-8"))

    def test_cabal_wiring(self) -> None:
        backend = BACKEND_CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               unified-ghc-backend", backend)
        self.assertIn("GHC.Driver.Backend.TargetProfile", backend)
        self.assertIn("executable target-profile-check", backend)
        self.assertIn("main-is:          TargetProfileCheck.hs", backend)
        targets = TARGETS_CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               unified-ghc-targets", targets)
        self.assertIn("GHC.Driver.Backend.TargetRouting", targets)
        self.assertIn("executable target-routing-check", targets)
        self.assertIn("main-is:          TargetRoutingCheck.hs", targets)
        for cabal in (backend, targets):
            self.assertIn("build-type:         Simple", cabal)
            for flag in REQUIRED_GHC_FLAGS:
                self.assertIn(flag, cabal, "cabal must carry flag: " + flag)

    def test_cabals_stay_base_only(self) -> None:
        for cabal_path, package in (
            (BACKEND_CABAL, "unified-ghc-backend"),
            (TARGETS_CABAL, "unified-ghc-targets"),
        ):
            cabal = cabal_path.read_text(encoding="utf-8")
            self.assertIn("base", cabal)
            deps = _cabal_depends(cabal)
            self.assertTrue(deps, "expected build-depends in " + str(cabal_path))
            for dep in deps:
                self.assertIn(dep, ("base", package),
                              "cabal must stay base-only: " + dep)

    def test_legacy_legs_untouched(self) -> None:
        for path, module in (
            (BACKEND_SRC / "GHC" / "Driver" / "Backend" / "JVM.hs",
             "GHC.Driver.Backend.JVM"),
            (BACKEND_SRC / "GHC" / "Driver" / "Backend" / "CLR.hs",
             "GHC.Driver.Backend.CLR"),
            (BACKEND_SRC / "GHC" / "Driver" / "Backend" / "WasmGC.hs",
             "GHC.Driver.Backend.WasmGC"),
            (TARGETS_SRC / "GHC" / "Driver" / "Backend" / "LLVM.hs",
             "GHC.Driver.Backend.LLVM"),
            (TARGETS_SRC / "GHC" / "Driver" / "Backend" / "NCG.hs",
             "GHC.Driver.Backend.NCG"),
            (TARGETS_SRC / "GHC" / "Driver" / "Backend" / "Registry.hs",
             "GHC.Driver.Backend.Registry"),
        ):
            self.assertIn("module " + module, path.read_text(encoding="utf-8"))


class PositiveTests(unittest.TestCase):
    """+ profile rows, selections, and routings agree end to end."""

    def test_imports_stay_in_process_only(self) -> None:
        # The profile contract links the list helpers plus the
        # untouched JVM-owned BackendKind registry; the router links
        # only the registry it routes; each gate links its contract
        # plus process exit status. No IO-launch or build-description
        # module may ever be imported.
        self.assertEqual(_imported_modules(PROFILE_HS),
                         {"Data.List", "GHC.Driver.Backend.JVM"})
        self.assertEqual(_imported_modules(ROUTING_HS),
                         {"GHC.Driver.Backend.Registry"})
        self.assertEqual(_imported_modules(PROFILE_CHECK_HS),
                         {"GHC.Driver.Backend.JVM",
                          "GHC.Driver.Backend.TargetProfile",
                          "System.Exit"})
        self.assertEqual(_imported_modules(ROUTING_CHECK_HS),
                         {"GHC.Driver.Backend.Registry",
                          "GHC.Driver.Backend.TargetRouting",
                          "System.Exit"})

    def test_no_launch_tokens_in_sources(self) -> None:
        for path in NEW_SOURCES:
            code = _code_text(path)
            self.assertIn(WITNESS_SUFFIX, code,
                          "%s must pin the witness" % path.name)
            probe = code.replace(WITNESS_SUFFIX, "")
            for token in FORBIDDEN_CODE_TOKENS:
                self.assertNotIn(token, probe,
                                 "%s must not contain %s" % (path.name, token))


class BuildAndRunTests(unittest.TestCase):
    """Strict compilation on available GHCs + gate and probe runs."""

    _tmp = None
    _profile_runs = None  # list of (argv, version, stdout)
    _routing_runs = None
    _probe_runs = None

    @classmethod
    def setUpClass(cls) -> None:
        candidates = _ghc_candidates()
        if not candidates:
            raise unittest.SkipTest(
                "no GHC available: gate run deferred (" + _toolchain_note() + ")")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w258-targets-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "CoherenceProbe.hs"
        probe.write_text(_coherence_probe_source(), encoding="utf-8")
        cls._profile_runs = []
        cls._routing_runs = []
        cls._probe_runs = []
        for index, (argv, version) in enumerate(candidates):
            tag = "ghc%d" % index
            for gate, src_dir, main_file, workdir, runs in (
                ("profile", BACKEND_SRC, PROFILE_CHECK_HS,
                 BACKEND_DIR, cls._profile_runs),
                ("routing", TARGETS_SRC, ROUTING_CHECK_HS,
                 TARGETS_DIR, cls._routing_runs),
            ):
                build, exe = _build_gate(
                    argv, src_dir, main_file, workdir,
                    "%s-%s" % (tag, gate), tmp)
                assert build.returncode == 0, (
                    "ghc --make with strict flags failed (%s %s):\n%s\n%s"
                    % (version, gate, build.stdout, build.stderr))
                assert exe.is_file(), "gate binary missing: " + str(exe)
                runs.append((argv, version,
                             _run_twice(exe, workdir, version)))
            build, exe = _build_gate(
                argv, BACKEND_SRC, probe, BACKEND_DIR,
                "%s-probe" % tag, tmp)
            # The coherence probe links both contracts: both source
            # roots join the unit search path.
            if build.returncode != 0:
                build, exe = _build_gate_coherence(argv, probe, tmp, tag)
            assert build.returncode == 0, (
                "coherence probe build failed (%s):\n%s\n%s"
                % (version, build.stdout, build.stderr))
            cls._probe_runs.append(
                (argv, version, _run_twice(exe, BACKEND_DIR, version)))

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._tmp is not None:
            cls._tmp.cleanup()

    def test_at_least_one_ghc_compiled_strict_clean(self) -> None:
        self.assertTrue(self._profile_runs, "expected at least one GHC run")

    def test_supported_ghc_lines_only(self) -> None:
        for _, version, _ in self._profile_runs:
            self.assertTrue(any(line in version for line in SUPPORTED_GHC_LINES),
                            "unpinned GHC line refused: " + version)

    def test_both_supported_lines_compiled(self) -> None:
        versions = [version for _, version, _ in self._profile_runs]
        for line in SUPPORTED_GHC_LINES:
            if not any(line in version for version in versions):
                self.skipTest("GHC %s not discoverable here (%s); ran: %s"
                              % (line, _toolchain_note(), versions))

    def test_all_profile_legs_green_with_tally(self) -> None:
        for _, version, stdout in self._profile_runs:
            for leg in EXPECTED_PROFILE_LEGS:
                self.assertIn(leg, stdout,
                              "%s missing leg %s" % (version, leg))
            self.assertIn(TALLY_PROFILE, stdout, "missing tally: " + version)
            self.assertNotIn("-FAILED", stdout, "failure leg: " + version)

    def test_all_routing_legs_green_with_tally(self) -> None:
        for _, version, stdout in self._routing_runs:
            for leg in EXPECTED_ROUTING_LEGS:
                self.assertIn(leg, stdout,
                              "%s missing leg %s" % (version, leg))
            self.assertIn(TALLY_ROUTING, stdout, "missing tally: " + version)
            self.assertNotIn("-FAILED", stdout, "failure leg: " + version)

    def test_all_probe_legs_green(self) -> None:
        for _, version, stdout in self._probe_runs:
            for leg in EXPECTED_PROBE_LEGS:
                self.assertIn(leg, stdout,
                              "%s missing leg %s" % (version, leg))
            self.assertIn("ALL GREEN TARGET COHERENCE", stdout, version)
            self.assertNotIn("-FAILED", stdout, "failure leg: " + version)

    def test_profile_rows_pinned_on_both_sides(self) -> None:
        for _, version, stdout in self._profile_runs:
            for row in EXPECTED_PROFILE_ROWS:
                self.assertIn(row, stdout,
                              "%s profile row drifted: %s" % (version, row))
        for _, version, stdout in self._routing_runs:
            for row in EXPECTED_PROFILE_ROWS:
                self.assertIn(row, stdout,
                              "%s routing row drifted: %s" % (version, row))
        for _, version, stdout in self._probe_runs:
            for row in EXPECTED_PROFILE_ROWS:
                self.assertIn(row, stdout,
                              "%s probe row drifted: %s" % (version, row))

    def test_lowering_golden_bytes_pinned(self) -> None:
        for _, version, stdout in self._routing_runs:
            self.assertIn(EXPECTED_LLVM_LOWERING, stdout,
                          "LLVM lowering golden bytes drifted: " + version)
            self.assertIn(EXPECTED_JVM_LOWERING, stdout,
                          "JVM lowering golden bytes drifted: " + version)

    def test_cabal_build_succeeds_offline(self) -> None:
        prefix = _cabal_prefix()
        if prefix is None:
            self.skipTest("no cabal without nested nix: offline cabal "
                          "build deferred (" + _toolchain_note() + ")")
        for package in (BACKEND_DIR, TARGETS_DIR):
            with tempfile.TemporaryDirectory(prefix="w258-cabal-") as tmp:
                proc = subprocess.run(
                    [*prefix, "build", "--builddir=" + tmp],
                    cwd=str(package),
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    text=True, timeout=900)
                self.assertEqual(proc.returncode, 0,
                                 "cabal build failed in %s:\n%s\n%s"
                                 % (package, proc.stdout, proc.stderr))

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        for owned in (BACKEND_DIR, TARGETS_DIR):
            leftovers = [p for p in owned.rglob("*")
                         if p.suffix in (".o", ".hi")
                         and "dist-newstyle" not in p.parts]
            self.assertEqual(leftovers, [])


def _build_gate_coherence(argv, probe, tmp, tag):
    """Compile the cross-package probe with both source roots visible."""
    obj = tmp / ("%s-coherence" % tag) / "obj"
    exe = tmp / ("%s-coherence" % tag) / "exe"
    obj.mkdir(parents=True, exist_ok=True)
    build = subprocess.run(
        [*argv, "--make", "-O1", *REQUIRED_GHC_FLAGS,
         "-i" + str(BACKEND_SRC), "-i" + str(TARGETS_SRC), str(probe),
         "-odir", str(obj), "-hidir", str(obj),
         "-o", str(exe)],
        cwd=str(BACKEND_DIR),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=600)
    return (build, exe)


class NegativeTests(unittest.TestCase):
    """- unknown spellings, aliases, mismatches, and bad triples refuse."""

    def test_profile_refusal_legs_all_present(self) -> None:
        if not BuildAndRunTests._profile_runs:
            self.skipTest("gate has not run: refusal legs deferred")
        refuse_legs = [leg for leg in EXPECTED_PROFILE_LEGS
                       if leg.startswith("refuse-")]
        self.assertTrue(refuse_legs)
        for _, version, stdout in BuildAndRunTests._profile_runs:
            for leg in refuse_legs:
                self.assertIn(leg, stdout,
                              "%s missing refusal %s" % (version, leg))

    def test_routing_refusal_legs_all_present(self) -> None:
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: refusal legs deferred")
        refuse_legs = [leg for leg in EXPECTED_ROUTING_LEGS
                       if leg.startswith("refuse-")]
        self.assertTrue(refuse_legs)
        for _, version, stdout in BuildAndRunTests._routing_runs:
            for leg in refuse_legs:
                self.assertIn(leg, stdout,
                              "%s missing refusal %s" % (version, leg))

    def test_unknown_and_empty_spellings_refused(self) -> None:
        if not BuildAndRunTests._profile_runs:
            self.skipTest("gate has not run: spelling refusals deferred")
        for _, version, stdout in BuildAndRunTests._profile_runs:
            for leg in ("refuse-unknown-target-ok", "refuse-empty-target-ok",
                        "refuse-unknown-backend-ok", "refuse-empty-backend-ok",
                        "refuse-empty-select-target-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: routing spelling refusals deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            for leg in ("refuse-unknown-routing-target-ok",
                        "refuse-empty-routing-target-ok",
                        "refuse-unknown-routing-backend-ok",
                        "refuse-routing-empty-backend-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_mismatched_combos_refused(self) -> None:
        if not BuildAndRunTests._profile_runs:
            self.skipTest("gate has not run: mismatch refusals deferred")
        for _, version, stdout in BuildAndRunTests._profile_runs:
            for leg in ("refuse-mismatch-jvm-llvm-ok",
                        "refuse-mismatch-ncg-wasmgc-ok",
                        "refuse-mismatch-combo-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: routing mismatch refusals deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            for leg in ("refuse-routing-mismatch-ok",
                        "refuse-routing-mismatch-native-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_bad_triples_and_arches_refused(self) -> None:
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: triple refusals deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            for leg in ("refuse-routing-triple-ok", "refuse-routing-arch-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_zero_python_invariant_at_source_level(self) -> None:
        for path in NEW_SOURCES:
            probe = _code_text(path).replace(WITNESS_SUFFIX, "")
            for token in FORBIDDEN_CODE_TOKENS:
                self.assertNotIn(token, probe,
                                 "contract must not contain " + token)
        for cabal_path in (BACKEND_CABAL, TARGETS_CABAL):
            cabal = cabal_path.read_text(encoding="utf-8")
            for token in ("python3", "\"hadrian", "hadrian-",
                          "Development.Shake", "System.Process"):
                self.assertNotIn(token, cabal,
                                 "cabal must not contain " + token)


class RegressionTests(unittest.TestCase):
    """Regression pins for defects caught while building this slice."""

    def test_mismatch_refused_not_misrouted(self) -> None:
        # Agreeing `jvm` with `llvm` must refuse rather than emit one
        # leg's object under another leg's ABI -- on both sides of
        # the unified contract and in the cross-package probe.
        if not BuildAndRunTests._profile_runs:
            self.skipTest("gate has not run: mismatch pin deferred")
        for _, version, stdout in BuildAndRunTests._profile_runs:
            self.assertIn("refuse-mismatch-jvm-llvm-ok", stdout, version)
            self.assertIn("select-agree-ok", stdout, version)
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: routing mismatch pin deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            self.assertIn("refuse-routing-mismatch-ok", stdout, version)
        if not BuildAndRunTests._probe_runs:
            self.skipTest("probe has not run: coherence pin deferred")
        for _, version, stdout in BuildAndRunTests._probe_runs:
            self.assertIn("coherent-select-route-refuse-ok", stdout, version)
            self.assertIn("coherent-select-route-agree-ok", stdout, version)

    def test_unknown_target_refused_not_defaulted(self) -> None:
        # An unknown `--target` spelling must refuse rather than fall
        # back to a silent default leg.
        if not BuildAndRunTests._profile_runs:
            self.skipTest("gate has not run: unknown-target pin deferred")
        for _, version, stdout in BuildAndRunTests._profile_runs:
            self.assertIn("refuse-unknown-target-ok", stdout, version)
            self.assertIn("refuse-empty-target-ok", stdout, version)
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: routing unknown pin deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            self.assertIn("refuse-unknown-routing-target-ok", stdout, version)

    def test_leg_alias_refused_at_unified_selector(self) -> None:
        # Per-leg aliases (`jvm25`, valid at the leg descriptors)
        # are refused at the unified `--target` selector so the
        # contract keeps one canonical spelling per leg.
        if not BuildAndRunTests._profile_runs:
            self.skipTest("gate has not run: alias pin deferred")
        for _, version, stdout in BuildAndRunTests._profile_runs:
            self.assertIn("refuse-target-alias-ok", stdout, version)
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: routing alias pin deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            self.assertIn("refuse-routing-alias-ok", stdout, version)

    def test_claim_label_is_not_a_routable_triple(self) -> None:
        # Defect pin: the LLVM claim label (`llvm-bitcode`) is not an
        # `arch-vendor-os` triple, so routing it as one must refuse
        # rather than silently reinterpret the label -- while the same
        # leg routes cleanly on its concrete triple.
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: label-triple pin deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            self.assertIn("refuse-routing-label-triple-ok", stdout, version)
            self.assertIn("route-every-leg-canonical-ok", stdout, version)
            self.assertIn("route-llvm-golden-ok", stdout, version)

    def test_golden_bytes_pinned_and_deterministic(self) -> None:
        # Lane completion order must never change profile bytes; the
        # exact golden renderings pin the field order on both sides.
        if not BuildAndRunTests._profile_runs:
            self.skipTest("gate has not run: determinism pin deferred")
        for _, version, stdout in BuildAndRunTests._profile_runs:
            self.assertIn("profiles-order-independent-ok", stdout, version)
            self.assertIn("profiles-canonical-ok", stdout, version)
        if not BuildAndRunTests._routing_runs:
            self.skipTest("gate has not run: routing determinism pin deferred")
        for _, version, stdout in BuildAndRunTests._routing_runs:
            self.assertIn(EXPECTED_LLVM_LOWERING, stdout, version)
            self.assertIn(EXPECTED_JVM_LOWERING, stdout, version)
        if not BuildAndRunTests._probe_runs:
            self.skipTest("probe has not run: coherence determinism deferred")
        for _, version, stdout in BuildAndRunTests._probe_runs:
            for row in EXPECTED_PROFILE_ROWS:
                self.assertIn(row, stdout, version)


if __name__ == "__main__":
    unittest.main()

