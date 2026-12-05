from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 native Haskell CLI and boot-validation driver slice.

General single-pass linearizations over ``native-hs/driver/`` with zero
new toggles (INV-QUAL-006), zero benchmark special-casing, and identical
refusal text:

* ``BootValidatorCli``: cons-on argv assembly, tail-recursive
  tab-splitter and field unescaper, single-pass verdict classifier
  (``classifyVerdicts``), projection-free coverage comparison, and a
  single-pass trailing-empty drop.
* ``BootValidatorRun``: tail-recursive row parser and UTF-8 decoder,
  once-sorted snapshot table with an ordered scan, and a hoisted
  diagnostic escaper with bounded truncation fused into escaping.
* ``BootValidatorSandbox``: fused bound/NUL scans and a single fused
  argv validation pass.
* ``BootValidatorPolicyFile``: fused bound/NUL/canonicity path gate.
* ``InstalledResources``: sort-based order-preserving dedupe,
  merge-join seed coverage, total hex-suffix split, single
  prefix-length rewrite, and a single left-to-right store-marker scan.
* ``StagePolicyIO``: sort-based ``ordNub`` replacing quadratic ``nub``.
* ``BootValidation``: behavior-identical named-constant hoist of the
  caller byte-cap bound (``maxBootDocBytes``).

Two defects found during development, both fixed in-slice with their
triad legs:

1. The B3 ``takeEscaped`` emitted whole escapes past the 256-char
   budget (260 chars for 100 ``\\x01`` bytes) where the old shape emits
   the exact ``take 256`` prefix. Fixed to exact-prefix semantics
   (partial final escape); pinned by ``positive-escape-table`` and the
   ``regression-diagnostic-bound`` old/new agreement leg.
2. The new ordered snapshot scan was charged the sort feed per lookup
   instead of once per run, hiding that it still wins. Fixed the visit
   model; pinned by ``positive-visits-reduced``.

The ``BootValidation`` legs live in the committed
``BootValidationCheck.hs``: this binary does not link
``BootValidation`` because its transitive ``native-hs/jstg/Validate.hs``
does not compile at this base (unowned pixel-lane defect: ``foldl'``
used with no import), and this slice may not touch files outside its
owned set to repair it. The ``BootValidation.hs`` change itself is a
pure named-constant hoist, pinned statically here.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/driver/PerfNativeCliDriverB3Check.hs``):

* regression: B3 source pins present post-fix (verified absent at the
  fix's parent via ``git show``), the live checker legs
  (``regression-*``), and the six related pre-existing committed
  checks rebuilt and rerun against the edited modules
  (``BootValidatorCliCheck``, ``BootValidatorSandboxCheck``,
  ``BootValidatorPolicyFileCheck``, ``BootValidatorRunCheck``,
  ``InstalledResourcesCheck``, ``StagePolicyIOCheck``).
* positive (+): the checker builds ``-Wall -Werror`` clean and all
  legs pass -- old/new agreement on every scan, live entry points
  across runtime modes (default, ``+RTS -N1``, ``+RTS -N2``), strict
  visit-count decreases on all seven hot scans, and byte-identical
  output across runs and modes.
* negative (-): the checker proves thirteen refusal shapes stay put
  under the linearization; the patched sources carry zero workload,
  symbol, or value special-casing and gain no toggle mechanisms; only
  the owned files plus the two new files differ.
"""

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SOURCES = (
    "native-hs/driver/AtomicOutput.hs",
    "native-hs/driver/BootValidation.hs",
    "native-hs/driver/BootValidatorCli.hs",
    "native-hs/driver/BootValidatorPolicyFile.hs",
    "native-hs/driver/BootValidatorRun.hs",
    "native-hs/driver/BootValidatorSandbox.hs",
    "native-hs/driver/InstalledResources.hs",
    "native-hs/driver/StagePolicyIO.hs",
)

B3_CHECK_SRC = ROOT / "native-hs/driver/PerfNativeCliDriverB3Check.hs"
TRIAD_SRC = ROOT / "tests/bench/test_perf_native_cli_driver_b3_triad.py"

ALLOWED_MODIFIED = set(OWNED_SOURCES) | {
    "native-hs/driver/PerfNativeCliDriverB3Check.hs",
    "tests/bench/test_perf_native_cli_driver_b3_triad.py",
}
ALLOWED_UNTRACKED = {
    "native-hs/driver/PerfNativeCliDriverB3Check.hs",
    "tests/bench/test_perf_native_cli_driver_b3_triad.py",
}

SLICE_FILES = OWNED_SOURCES + (
    "native-hs/driver/PerfNativeCliDriverB3Check.hs",
    "tests/bench/test_perf_native_cli_driver_b3_triad.py",
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-cli-driver-b3-probe"
PRESLICE_BUILD_DIR = ROOT / ".build" / "preslice-regression"

BUILD_PACKAGES = ["base", "bytestring", "directory", "filepath", "text", "unix"]
BUILD_INCLUDES = [
    "native-hs/driver",
    "native-hs/jstg",
    "native-hs/native-cli",
]

STRICT_FLAGS = [
    "-O0", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# The native analogue of the JVM mode matrix: the same checker binary
# runs under the default runtime and under explicit threaded RTS modes;
# every mode must print byte-identical PASS output.
RUN_MODES = (
    (),
    ("+RTS", "-N1", "-RTS"),
    ("+RTS", "-N2", "-RTS"),
)

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/driver/BootValidation.hs", "maxBootDocBytes"),
    ("native-hs/driver/BootValidatorCli.hs", "diagnosticChars"),
    ("native-hs/driver/BootValidatorCli.hs", "classifyVerdicts"),
    ("native-hs/driver/BootValidatorCli.hs", "rowsCover"),
    ("native-hs/driver/BootValidatorPolicyFile.hs", "checkPolicyPath"),
    ("native-hs/driver/BootValidatorPolicyFile.hs", "validateDirectoryParts"),
    ("native-hs/driver/BootValidatorRun.hs", "takeEscaped"),
    ("native-hs/driver/BootValidatorRun.hs", "escapeDiagnosticChar"),
    ("native-hs/driver/BootValidatorRun.hs", "sortBySnap"),
    ("native-hs/driver/BootValidatorSandbox.hs", "boundedNulFree"),
    ("native-hs/driver/InstalledResources.hs", "dedupSorted"),
    ("native-hs/driver/InstalledResources.hs", "hasNoDups"),
    ("native-hs/driver/InstalledResources.hs", "subsetSorted"),
    ("native-hs/driver/InstalledResources.hs", "splitHexSuffix"),
    ("native-hs/driver/StagePolicyIO.hs", "ordNub"),
    ("native-hs/driver/PerfNativeCliDriverB3Check.hs", "regression-ordnub-order"),
    ("native-hs/driver/PerfNativeCliDriverB3Check.hs", "regression-canonical-order"),
    ("native-hs/driver/PerfNativeCliDriverB3Check.hs", "positive-visits-reduced"),
    ("native-hs/driver/PerfNativeCliDriverB3Check.hs", "negative-utf8-refusals"),
    ("native-hs/driver/PerfNativeCliDriverB3Check.hs", "positive-restore-bulk"),
    ("native-hs/driver/PerfNativeCliDriverB3Check.hs", "newOrdNubCounted"),
    ("native-hs/driver/PerfNativeCliDriverB3Check.hs", "newClassifyVisits"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-tsv-fields",
    "PASS regression-cli-argv-shape",
    "PASS regression-exit-meaning",
    "PASS regression-aggregate-coverage",
    "PASS regression-drop-trailing",
    "PASS regression-parse-rows",
    "PASS regression-restore-paths",
    "PASS regression-utf8-decode",
    "PASS regression-diagnostic-bound",
    "PASS regression-sandbox-argv",
    "PASS regression-record-shapes",
    "PASS regression-projected-binding",
    "PASS regression-store-scan",
    "PASS regression-rewrite-prefix",
    "PASS regression-seed-coverage",
    "PASS regression-dup-checks",
    "PASS regression-ordnub-order",
    "PASS regression-canonical-order",
    "PASS regression-policy-path",
    "PASS positive-version-pins",
    "PASS positive-contract-fields",
    "PASS positive-contract-admission",
    "PASS positive-argv-order",
    "PASS positive-exit-table",
    "PASS positive-first-refusal",
    "PASS positive-deadline-fits",
    "PASS positive-aggregate-table",
    "PASS positive-drop-shapes",
    "PASS positive-tsv-deep",
    "PASS positive-utf8-table",
    "PASS positive-exact-lines",
    "PASS positive-validate-rows",
    "PASS positive-restore-bulk",
    "PASS positive-escape-table",
    "PASS positive-sandbox-table",
    "PASS positive-toolpath",
    "PASS positive-records-table",
    "PASS positive-consumer-agreement",
    "PASS positive-profile-pins",
    "PASS positive-rewrite-table",
    "PASS positive-projected-pipeline",
    "PASS positive-apply-evidence",
    "PASS positive-sandbox-plan",
    "PASS negative-tsv-refusals",
    "PASS negative-exit-refusals",
    "PASS negative-coverage-refusals",
    "PASS negative-restore-refusals",
    "PASS negative-utf8-refusals",
    "PASS negative-sandbox-refusals",
    "PASS negative-record-refusals",
    "PASS negative-tool-roots-refusals",
    "PASS negative-consumer-refusals",
    "PASS negative-projected-refusals",
    "PASS negative-rewrite-refusals",
    "PASS negative-staged-refusals",
    "PASS negative-policy-refusals",
    "PASS positive-visits-reduced",
)

CHECK_INFO_SHAPES = (
    "dedup",
    "cover",
    "argv",
    "escape",
    "snapshot",
    "exit",
    "ordnub",
)

# Related pre-existing committed checks rebuilt and rerun against the
# edited modules: (module, extra -i roots beyond BUILD_INCLUDES).
PRESLICE_CHECKS = (
    "BootValidatorCliCheck",
    "BootValidatorSandboxCheck",
    "BootValidatorPolicyFileCheck",
    "BootValidatorRunCheck",
    "InstalledResourcesCheck",
    "StagePolicyIOCheck",
)

# INV-QUAL-006: workload, symbol, and value identities that must never
# appear in the repaired scans or the check. (Verified absent by hand;
# the tests below pin that.)
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "suite35", "exception-catch",
    "bignum", "bernoulli",
    "closure-licm", "combinator-spec", "compact-region",
    "bytestring-ops", "atomic-primops", "bco-decode",
    "bound-throwto",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv", "lookupEnv", "getArgs", "getOpt",
    "System.Environment", "setEnv", "getenv",
)


def run(cmd, **kwargs):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=kwargs.pop("timeout", 120), cwd=str(ROOT), **kwargs)


def ghc_build(src: Path, out_dir: Path, binary_name: str, main_is: str = "Main"):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / binary_name
    # ``-O0``: check binaries need no optimization; the strict flag set
    # below is the repository warning gate for this slice.
    cmd = (
        ["nix", "develop", "--offline", "-c", "ghc", "--make"]
        + STRICT_FLAGS
        + ["-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", main_is, str(src),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = run(cmd, timeout=600)
    return proc, str(binary)


def build_checker():
    return ghc_build(B3_CHECK_SRC, PROBE_BUILD_DIR, "perf-native-cli-driver-b3-check")


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_CLI_DRIVER_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-cli-driver-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def run_checker(binary: str, mode=()) -> subprocess.CompletedProcess:
    return run([binary, *mode], timeout=280)


def intro_commit() -> str | None:
    proc = run(
        ["git", "log", "-S", "takeEscaped",
         "--format=%H", "-n", "1", "--",
         "native-hs/driver/BootValidatorRun.hs"],
        timeout=60)
    rev = proc.stdout.strip().split()
    return rev[0] if rev else None


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present (fail pre-fix)."""

    def test_b3_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, text, rel + ": " + token)

    def test_pins_absent_at_parent(self) -> None:
        # Resolve the parent of the commit that introduced this fix so
        # the pre-fix absence assertion holds after landing on master
        # too. Pre-commit the intro commit does not exist yet and this
        # gate skips (presence is pinned by test_b3_shapes_present).
        rev = intro_commit()
        if rev is None:
            self.skipTest("B3 intro commit not found")
        parent = run(["git", "rev-parse", rev + "^"], timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for rel, token in REGRESSION_TOKENS:
            proc = run(["git", "show", base_rev + ":" + rel], timeout=60)
            if proc.returncode != 0:
                # The check files are new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfNativeCliDriverB3Check.hs")
                    or rel.endswith("test_perf_native_cli_driver_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, proc.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on
        # list/scan shapes and literal spellings only. Scoped to the
        # Haskell sources: this triad module itself defines
        # BANNED_TOKENS, so scanning it would self-match the ban
        # list rather than any repair.
        for rel in SLICE_FILES:
            if not rel.endswith(".hs"):
                continue
            text = (ROOT / rel).read_text(encoding="utf-8")
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, rel + ": " + token)

    def test_no_new_toggle_mechanisms(self) -> None:
        # Zero new toggles: no Haskell source in the slice gains a
        # toggle mechanism relative to the fix's parent. Existing
        # callers keep their exact counts. Scoped to Haskell sources:
        # this triad module itself defines MECHANISM_TOKENS (and its
        # harness reads one env var to locate a prebuilt binary), so
        # scanning it would self-match the mechanism list rather than
        # any product toggle.
        rev = intro_commit()
        if rev is None:
            self.skipTest("B3 intro commit not found")
        parent = run(["git", "rev-parse", rev + "^"], timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for rel in SLICE_FILES:
            if not rel.endswith(".hs"):
                continue
            cur = (ROOT / rel).read_text(encoding="utf-8")
            proc = run(["git", "show", base_rev + ":" + rel], timeout=60)
            base = proc.stdout if proc.returncode == 0 else ""
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base.count(token),
                    rel + " gains " + token,
                )

    def test_only_owned_files_differ(self) -> None:
        # The slice touches exactly its owned production files plus the
        # two new files; no unrelated module, doc, or report may differ.
        proc = run(
            ["git", "status", "--porcelain=v1", "--untracked-files=all"],
            timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in proc.stdout.splitlines():
            if not line.strip():
                continue
            status, path = line[:2], line[3:]
            if status.strip() == "?" or "?" in status:
                self.assertIn(
                    path, ALLOWED_UNTRACKED,
                    "untracked file outside the slice: " + path)
            else:
                self.assertIn(
                    path, ALLOWED_MODIFIED,
                    "modified file outside the slice: " + path)


class PositiveCheckerTest(unittest.TestCase):
    """Positive (+): the committed checker builds clean and passes."""

    def test_wall_werror_build_is_clean(self) -> None:
        proc, _ = build_checker()
        self.assertEqual(
            proc.returncode, 0,
            "B3 checker must build warning-clean: "
            + (proc.stderr[-3000:] + proc.stdout[-1000:]),
        )

    def test_checker_passes_all_legs_in_every_mode(self) -> None:
        binary = find_checker()
        if binary is None:
            proc, binary = build_checker()
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        for mode in RUN_MODES:
            proc = run_checker(binary, mode)
            self.assertEqual(
                proc.returncode, 0,
                "mode " + repr(mode) + ": " + proc.stderr[-2000:],
            )
            for leg in CHECK_PASS_LINES:
                self.assertIn(leg, proc.stdout, "missing leg: " + leg)
            self.assertNotIn("FAIL ", proc.stdout, "mode " + repr(mode))

    def test_visit_counts_strictly_reduced(self) -> None:
        # The checker prints its measured counts; re-assert the strict
        # decrease here so a weakened Haskell assertion cannot pass
        # silently.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-cli-driver-b3-check not found")
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        seen: dict[str, tuple[int, int]] = {}
        for line in proc.stdout.splitlines():
            if not line.startswith("info "):
                continue
            rest = line.split("info ", 1)[1]
            shape, counts = rest.split(" ", 1)
            old_s, new_s = counts.split(" ", 1)
            old = int(old_s.split("=")[1])
            new = int(new_s.split("=")[1])
            seen[shape] = (old, new)
        for shape in CHECK_INFO_SHAPES:
            self.assertIn(shape, seen, "missing info: " + shape)
            old, new = seen[shape]
            self.assertLess(new, old, shape + " visits did not drop")

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-cli-driver-b3-check not found")
        outputs = set()
        for mode in RUN_MODES:
            first = run_checker(binary, mode)
            second = run_checker(binary, mode)
            self.assertEqual(first.returncode, 0, first.stderr[-2000:])
            self.assertEqual(second.returncode, 0, second.stderr[-2000:])
            self.assertEqual(first.stdout, second.stdout)
            outputs.add(first.stdout)
        self.assertEqual(len(outputs), 1, "output differs across modes")

    def test_preslice_checks_still_pass(self) -> None:
        # Pre-slice regression: the related committed checks rebuild
        # warning-clean against the edited modules (``ghc --make``
        # reuses fingerprints, so unchanged inputs cost nothing) and
        # pass end to end.
        for name in PRESLICE_CHECKS:
            src = ROOT / "native-hs/driver" / (name + ".hs")
            proc, binary = ghc_build(
                src, PRESLICE_BUILD_DIR / (name + "-obj"), name + "-bin")
            self.assertEqual(
                proc.returncode, 0,
                name + " must build warning-clean: " + proc.stderr[-3000:],
            )
            if name == "InstalledResourcesCheck":
                # Its fixture derives store roots from the pinned dev
                # shell PATH (sha256sum/grep).
                proc = run(
                    ["nix", "develop", "--offline", "-c", binary],
                    timeout=280)
            else:
                proc = run([binary], timeout=280)
            self.assertEqual(
                proc.returncode, 0,
                name + " must pass: "
                + (proc.stdout[-2000:] + proc.stderr[-2000:]),
            )


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            proc, binary = build_checker()
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-tsv-refusals",
                "negative-exit-refusals",
                "negative-coverage-refusals",
                "negative-restore-refusals",
                "negative-utf8-refusals",
                "negative-sandbox-refusals",
                "negative-record-refusals",
                "negative-tool-roots-refusals",
                "negative-consumer-refusals",
                "negative-projected-refusals",
                "negative-rewrite-refusals",
                "negative-staged-refusals",
                "negative-policy-refusals"):
            self.assertIn("PASS " + name, proc.stdout)


class FlagSprawlGate(unittest.TestCase):
    """Zero flag sprawl: the slice adds no new flag drift."""

    def test_audit_reports_no_slice_drift(self) -> None:
        # The registry is synced on full checkouts; sparse worktrees
        # carry pre-existing metric drift out of scope for this slice.
        # This gate pins zero NEW drift: no unregistered flag, and no
        # problem line touching a slice file.
        proc = run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            timeout=300,
        )
        out = proc.stdout + proc.stderr
        problems = [
            line for line in out.splitlines()
            if line.strip().startswith("- ")
        ]
        slice_hits = [
            line for line in problems
            if "unregistered flag" in line
            or any(name in line for name in SLICE_FILES)
        ]
        self.assertEqual(slice_hits, [])


if __name__ == "__main__":
    unittest.main()
