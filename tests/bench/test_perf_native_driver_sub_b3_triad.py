from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native driver sub-b3 performance slice.

Single-pass linearization across ``CliHelpAndCompletions`` (fused
help-escape rejection, topic-name set probe, hoisted per-kind
full-listing tables, shared spelling pools, single-pass topic trim
and extension split), ``CompilerPolicy`` (fused ``scanPaths`` /
``scanEnv`` / argv folds plus ``ShowS`` policy rendering),
``DriverSlice`` (single-pass suffix probe and last-slash splits),
``DriverBinding`` (single-pass tool-record newline strip), and
``PlatformToolchain`` (ordered triple lookup and vocabulary probe
over one sorted copy each, base only). ``ToolchainDriver``, the
timermanager queues, and every ``frontend-tools`` helper are already
linear and stay byte-identical. Zero new flags (INV-QUAL-006), zero
relaxed checks, byte-identical outputs and fail-closed refusals.

No defect found during development changed observable values,
except one caught by the new regression before commit: the first
``dropTrailingSlash`` rewrite took the wrong fold component and
kept trailing slashes. The ``regression-path-split`` leg failed on
the stale behavior, the component was corrected, and the leg now
passes; the triad pins the corrected shape. Every other
differential below passed pre- and post-fix (the slice is
behavior-preserving plus shrinkage). The regression legs are the
new B3 source pins (absent at the fix's parent, verified via
``git show``) plus the live checker legs.

Modes note: this slice is the native Haskell helper pipeline (no
JVM child is launched by the checker). The positive mode legs run
the checker binary under distinct RTS threading/GC configurations
plus a clean-locale run, asserting byte-identical PASS output
across all of them.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/driver/PerfNativeDriverSubB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent, old shapes gone from the edited modules, plus the
  live checker legs (old/new agreement on every scan).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all of its legs pass --
  old/new agreement on every scan, live help/policy/slice/
  toolchain/record behavior, strict visit-count decreases on all
  hot scans plus exact doubling on the scaling corpus,
  byte-identical output across runs and across RTS/threading
  modes; the three pre-existing committed checks for the touched
  modules keep passing unmodified.
* negative (-): the checker proves the refusal groups stay put
  under the linearization (deny-only fallback, exact wrap/parse/
  toolchain/record refusal strings, silent unknown-flag
  suggestions); the patched sources carry no special-cased names,
  gain no toggle mechanism, add no CLI flag, and touch no file
  outside the owned slice.
"""

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

HELP_SRC = ROOT / "native-hs" / "driver" / "CliHelpAndCompletions.hs"
POLICY_SRC = ROOT / "native-hs" / "driver" / "CompilerPolicy.hs"
SLICE_SRC = ROOT / "native-hs" / "driver" / "DriverSlice.hs"
BINDING_SRC = ROOT / "native-hs" / "driver" / "DriverBinding.hs"
TOOLCHAIN_SRC = ROOT / "native-hs" / "driver" / "toolchain" / "PlatformToolchain.hs"
TOOLCHAIN_DRIVER_SRC = ROOT / "native-hs" / "driver" / "toolchain" / "ToolchainDriver.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "driver" / "PerfNativeDriverSubB3Check.hs"

SLICE_FILES = (
    "native-hs/driver/CliHelpAndCompletions.hs",
    "native-hs/driver/CompilerPolicy.hs",
    "native-hs/driver/DriverSlice.hs",
    "native-hs/driver/DriverBinding.hs",
    "native-hs/driver/toolchain/PlatformToolchain.hs",
    "native-hs/driver/PerfNativeDriverSubB3Check.hs",
    "tests/bench/test_perf_native_driver_sub_b3_triad.py",
)

# Owned but deliberately byte-identical: the already-linear
# toolchain driver, the strict timermanager queues, and the Batch
# 135 frontend-tools helpers.
UNTOUCHED_OWNED = (
    "native-hs/driver/toolchain/ToolchainDriver.hs",
    "native-hs/driver/timermanager/StrictTimeoutQueue.hs",
    "native-hs/driver/timermanager/TimerChurn.hs",
    "native-hs/frontend-tools/FrontendExecBinding.hs",
    "native-hs/frontend-tools/FrontendLinkerSupport.hs",
    "native-hs/frontend-tools/FrontendProducer.hs",
    "native-hs/frontend-tools/FrontendWrapperSupport.hs",
    "native-hs/frontend-tools/HsCppCacheKey.hs",
    "native-hs/frontend-tools/NativeHsCpp.hs",
    "native-hs/frontend-tools/NativeUnlit.hs",
)

DEFAULT_GHC = (
    "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
)

# Fixed probe build dir outside the repo: ``ghc --make`` reuses
# ``obj/`` fingerprints across runs, so only the first (cold) build
# pays full price. Never inside the worktree (no repo dirt).
PROBE_BUILD_DIR = Path("/tmp/perf-native-driver-sub-b3-probe")

BUILD_PACKAGES = [
    "base", "bytestring", "text", "containers",
    "directory", "filepath", "process", "unix",
]
BUILD_INCLUDES = [
    "native-hs/driver",
    "native-hs/driver/toolchain",
    "native-hs/jstg",
    "native-hs/native-cli",
]

# Regression legs: new B3 shapes present post-fix (verified absent
# at the fix's parent by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "Note [B3 Driver Sub-B3 Help Perf]"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "searchSectionsJvm"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "helpTopicSet"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "lastDotIndex"),
    ("native-hs/driver/CompilerPolicy.hs",
     "Note [B3 Driver Sub-B3 Policy Perf]"),
    ("native-hs/driver/CompilerPolicy.hs",
     "scanPaths"),
    ("native-hs/driver/CompilerPolicy.hs",
     "scanEnv"),
    ("native-hs/driver/CompilerPolicy.hs",
     "renderPolicyLines"),
    ("native-hs/driver/CompilerPolicy.hs",
     "emitRuleList"),
    ("native-hs/driver/DriverSlice.hs",
     "Note [B3 Driver Sub-B3 Slice Perf]"),
    ("native-hs/driver/DriverSlice.hs",
     "lastKeep, i) c ="),
    ("native-hs/driver/DriverBinding.hs",
     "Note [B3 Driver Sub-B3 Binding Perf]"),
    ("native-hs/driver/DriverBinding.hs",
     "keptChars"),
    ("native-hs/driver/toolchain/PlatformToolchain.hs",
     "Note [B3 Driver Sub-B3 Toolchain Perf]"),
    ("native-hs/driver/toolchain/PlatformToolchain.hs",
     "orderedResolve"),
    ("native-hs/driver/toolchain/PlatformToolchain.hs",
     "isCxxWord"),
    ("native-hs/driver/toolchain/PlatformToolchain.hs",
     "sortOn planTriple"),
    ("native-hs/driver/PerfNativeDriverSubB3Check.hs",
     "regression-help-escape-bytes"),
    ("native-hs/driver/PerfNativeDriverSubB3Check.hs",
     "positive-scaling-linear"),
    ("native-hs/driver/PerfNativeDriverSubB3Check.hs",
     "negative-wrap-refusals"),
    ("native-hs/driver/PerfNativeDriverSubB3Check.hs",
     "Note [B3 Driver Sub-B3 Check Method]"),
)

# Old shapes that must be gone from the edited modules.
OLD_SHAPES_GONE = (
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "filter (/= '\\n') (filter (/= ':') topic)"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "map toLower next `elem` helpTopicNames"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "extSpellings = map (\"-X\" ++)"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "warnSpellings = concatMap"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "reverse . dropWhile (== ' ') . reverse"),
    ("native-hs/driver/CliHelpAndCompletions.hs",
     "break (== '.') (reverse prefix)"),
    ("native-hs/driver/CompilerPolicy.hs",
     "sum (map length paths)"),
    ("native-hs/driver/CompilerPolicy.hs",
     "Set.size (Set.fromList names) == length names"),
    ("native-hs/driver/CompilerPolicy.hs",
     "all validEnvName names"),
    ("native-hs/driver/CompilerPolicy.hs",
     "length argv <= maxArgCount"),
    ("native-hs/driver/CompilerPolicy.hs",
     "sum (map length argv) <= maxArgvChars"),
    ("native-hs/driver/CompilerPolicy.hs",
     "concatMap readRule (readablePaths inputs)"),
    ("native-hs/driver/CompilerPolicy.hs",
     "envNames = map fst"),
    ("native-hs/driver/DriverSlice.hs",
     "drop (length src - 3) src"),
    ("native-hs/driver/DriverSlice.hs",
     "length p > 1 && last p == '/'"),
    ("native-hs/driver/DriverSlice.hs",
     "let r = reverse s"),
    ("native-hs/driver/DriverBinding.hs",
     "reverse (dropWhile (== '\\r') rest)"),
    ("native-hs/driver/toolchain/PlatformToolchain.hs",
     "filter (\\p -> planTriple p == triple) supportedPlans"),
    ("native-hs/driver/toolchain/PlatformToolchain.hs",
     "any (`notElem` cxxVocab)"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-help-escape-bytes",
    "PASS regression-topic-probe",
    "PASS regression-topic-all-spelling",
    "PASS regression-render-topic",
    "PASS regression-trim-topic",
    "PASS regression-complete-ext",
    "PASS regression-policy-render",
    "PASS regression-policy-golden",
    "PASS regression-policy-valid",
    "PASS regression-policy-deny",
    "PASS regression-argv-valid",
    "PASS regression-argv-golden",
    "PASS regression-hs-suffix",
    "PASS regression-path-split",
    "PASS regression-toolchain-resolve",
    "PASS regression-toolchain-validate",
    "PASS regression-newline-strip",
    "PASS regression-read-record",
    "PASS positive-scaling-linear",
    "PASS positive-live-help",
    "PASS positive-live-slice",
    "PASS positive-live-toolchain",
    "PASS negative-wrap-refusals",
    "PASS negative-toolchain-refusals",
    "PASS negative-parse-refusals",
)

# Visit shapes the checker must report (besides the doubling
# corpus, which carries its own info lines).
CHECK_INFO_SHAPES = (
    "helpescape",
    "topicprobe",
    "trim",
    "extcomplete",
    "policyrender",
    "pathlist",
    "pinnedenv",
    "argv",
    "hssuffix",
    "pathsplit",
    "toolchainresolve",
    "cxxvocab",
    "newlinestrip",
    "helpescape2x",
    "pathlist2x",
    "argv2x",
    "newlinestrip2x",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "setEnv",
    "getenv",
)

# Distinctive multi-character workload tokens that must not appear
# in any added line (INV-QUAL-006). Compared as a delta against the
# fix's parent; short fragments are excluded so ordinary words
# (``take``) never false-positive.
FORBIDDEN_TOKENS = (
    "nofib",
    "bernoulli",
    "pidigits",
    "wheel-sieve",
    "showkernel",
    "benchmark-suite",
)


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_DRIVER_SUB_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-driver-sub-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-driver-sub-b3-check"
    # ``-O0``: the checker binary needs no optimization; ``-Wall
    # -Werror -Wincomplete-patterns`` is the repository warning gate.
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror",
         "-Wincomplete-patterns",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", "Main", str(B3_CHECK_SRC),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return proc, str(binary)


def build_existing(ghc: str, out_dir: Path, name: str) -> tuple[subprocess.CompletedProcess, str]:
    src = ROOT / "native-hs" / "driver" / (name + ".hs")
    binary = out_dir / name.lower()
    obj_dir = out_dir / ("obj-" + name.lower())
    obj_dir.mkdir(parents=True, exist_ok=True)
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror",
         "-Wincomplete-patterns",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", "Main", str(src),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return proc, str(binary)


def run_checker(binary: str, *extra: str,
                env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary, *extra], capture_output=True, text=True, timeout=280,
        env=env,
    )


def fix_commit() -> str | None:
    # The commit that introduced the B3 note; absent before landing.
    run = subprocess.run(
        ["git", "log", "-S",
         "Note [B3 Driver Sub-B3 Help Perf]",
         "--format=%H", "-n", "1", "--",
         "native-hs/driver/CliHelpAndCompletions.hs"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    rev = run.stdout.strip().split()
    return rev[0] if rev else None


def base_rev() -> str:
    # The fix's parent when the commit exists, else HEAD (pre-commit
    # worktree: HEAD *is* the parent).
    rev = fix_commit()
    if rev is None:
        return "HEAD"
    parent = subprocess.run(
        ["git", "rev-parse", rev + "^"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if parent.returncode != 0:
        return "HEAD"
    return parent.stdout.strip()


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present (fail pre-fix)."""

    def test_b3_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, text, rel + ": " + token)

    def test_old_shapes_are_gone(self) -> None:
        for rel, token in OLD_SHAPES_GONE:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertNotIn(token, text, rel + " keeps " + token)

    def test_pins_absent_at_parent(self) -> None:
        # Resolve the parent of the commit that introduced this fix so
        # the pre-fix absence assertion holds after landing on master
        # too. Pre-commit, HEAD is the parent.
        base = base_rev()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # The check files are new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfNativeDriverSubB3Check.hs")
                    or rel.endswith("test_perf_native_driver_sub_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no workload or symbol name is
        # special-cased by the repair. The added lines carry no
        # program-name literal comparison and no new environment,
        # argv, or option reads.
        base = base_rev()
        run = subprocess.run(
            ["git", "diff", "-U0", base, "--",
             *[str(ROOT / rel) for rel, _ in REGRESSION_TOKENS
               if rel.endswith(".hs")]],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        added = [line[1:] for line in run.stdout.splitlines()
                 if line.startswith("+") and not line.startswith("+++")]
        prog_lit = re.compile(r'progName\s+\S+\s*==\s*"')
        for line in added:
            self.assertIsNone(
                prog_lit.search(line), "program-name literal: " + line)
            lowered = line.lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(
                    token, lowered, "workload token: " + line)
            for token in MECHANISM_TOKENS:
                self.assertNotIn(token, line, "new toggle read: " + line)

    def test_no_new_toggle_mechanisms(self) -> None:
        # Zero new toggles: no file in the slice gains a toggle
        # mechanism relative to the fix's parent. Existing callers
        # keep their exact counts.
        base = base_rev()
        for rel, _ in REGRESSION_TOKENS:
            if not rel.endswith(".hs"):
                continue
            if "PerfNativeDriverSubB3Check" in rel:
                continue
            src = ROOT / rel
            cur = src.read_text(encoding="utf-8")
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            base_text = run.stdout if run.returncode == 0 else ""
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base_text.count(token),
                    rel + " gains " + token,
                )

    def test_no_new_cli_flags(self) -> None:
        # Zero new CLI flags (INV-QUAL-006): the set of long-flag
        # spellings across the edited production files is unchanged
        # relative to the fix's parent. (The new checker only
        # exercises existing spellings inside string literals and is
        # not shipped product surface, so it is out of scope here.)
        base = base_rev()
        flag_re = re.compile(r"--[a-z][a-z0-9-]*")
        cur_flags: set[str] = set()
        base_flags: set[str] = set()
        for rel, _ in REGRESSION_TOKENS:
            if not rel.endswith(".hs"):
                continue
            if "PerfNativeDriverSubB3Check" in rel:
                continue
            src = ROOT / rel
            cur_flags |= set(flag_re.findall(src.read_text(encoding="utf-8")))
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode == 0:
                base_flags |= set(flag_re.findall(run.stdout))
        self.assertEqual(cur_flags, base_flags)


class PositiveCheckerTest(unittest.TestCase):
    """Positive (+): the committed checker builds clean and passes."""

    def test_wall_werror_build_is_clean(self) -> None:
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        proc, _ = build_checker(ghc, PROBE_BUILD_DIR)
        self.assertEqual(
            proc.returncode, 0,
            "B3 checker must build warning-clean: " + proc.stderr[-3000:],
        )

    def test_checker_passes_all_legs(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-driver-sub-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in CHECK_PASS_LINES:
            self.assertIn(line, proc.stdout, "missing leg: " + line)
        self.assertNotIn("FAIL ", proc.stdout)

    def test_visit_counts_strictly_reduced(self) -> None:
        # The checker prints its measured counts; re-assert the strict
        # decrease here so a weakened Haskell assertion cannot pass
        # silently. Every info line must drop strictly.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-driver-sub-b3-check not found")
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        seen: dict[str, list[tuple[int, int]]] = {}
        for line in proc.stdout.splitlines():
            if not line.startswith("info "):
                continue
            rest = line.split("info ", 1)[1]
            shape, counts = rest.split(" ", 1)
            old_s, new_s = counts.split(" ", 1)
            old = int(old_s.split("=")[1])
            new = int(new_s.split("=")[1])
            seen.setdefault(shape, []).append((old, new))
        for shape in CHECK_INFO_SHAPES:
            self.assertIn(shape, seen, "missing info: " + shape)
        for shape, pairs in seen.items():
            for old, new in pairs:
                self.assertLess(new, old, shape + " visits did not drop")

    def test_scaling_stays_linear(self) -> None:
        # The doubling corpus must stay linear: the 2x new visits are
        # exactly double the 1x new visits for the fused folds, and
        # every 2x shape still beats its old shape.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-driver-sub-b3-check not found")
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        infos: dict[str, tuple[int, int]] = {}
        for line in proc.stdout.splitlines():
            if not line.startswith("info "):
                continue
            rest = line.split("info ", 1)[1]
            shape, counts = rest.split(" ", 1)
            old_s, new_s = counts.split(" ", 1)
            infos[shape] = (int(old_s.split("=")[1]),
                            int(new_s.split("=")[1]))
        for base_shape, scale_shape in (("helpescape", "helpescape2x"),
                                        ("pathlist", "pathlist2x")):
            self.assertIn(base_shape, infos)
            self.assertIn(scale_shape, infos)
            _, new_1x = infos[base_shape]
            old_2x, new_2x = infos[scale_shape]
            self.assertEqual(new_2x, 2 * new_1x,
                             scale_shape + " is not exactly linear")
            self.assertLess(new_2x, old_2x,
                            scale_shape + " visits did not drop")
        for scale_shape in ("argv2x", "newlinestrip2x"):
            self.assertIn(scale_shape, infos)
            old_2x, new_2x = infos[scale_shape]
            self.assertLess(new_2x, old_2x,
                            scale_shape + " visits did not drop")

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-driver-sub-b3-check not found")
        first = run_checker(binary)
        second = run_checker(binary)
        self.assertEqual(first.returncode, 0, first.stderr[-2000:])
        self.assertEqual(second.returncode, 0, second.stderr[-2000:])
        self.assertEqual(first.stdout, second.stdout)

    def test_modes_agree_byte_identical(self) -> None:
        # Mode coverage for the native helper: serial vs parallel RTS
        # threading plus an alternate allocation area and a clean
        # locale must all agree byte-for-byte.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-driver-sub-b3-check not found")
        default = run_checker(binary)
        self.assertEqual(default.returncode, 0, default.stderr[-2000:])
        serial = run_checker(binary, "+RTS", "-N1", "-A16m", "-RTS")
        self.assertEqual(serial.returncode, 0, serial.stderr[-2000:])
        parallel_env = dict(os.environ)
        parallel_env["LC_ALL"] = "C"
        parallel = run_checker(
            binary, "+RTS", "-N2", "-A64m", "-RTS", env=parallel_env)
        self.assertEqual(parallel.returncode, 0, parallel.stderr[-2000:])
        self.assertEqual(serial.stdout, default.stdout)
        self.assertEqual(parallel.stdout, default.stdout)
        for line in CHECK_PASS_LINES:
            self.assertIn(line, parallel.stdout)

    def test_existing_checks_keep_passing(self) -> None:
        # Parity: the pre-existing committed checks for the touched
        # modules build clean and pass unmodified against the
        # linearized modules.
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        cases = (
            ("CliHelpAndCompletionsCheck", "0 failed"),
            ("CompilerPolicyCheck", "CompilerPolicyCheck: 23 checks passed"),
            ("DriverSliceCheck", "ALL CHECKS PASSED"),
        )
        for name, tail in cases:
            with self.subTest(check=name):
                proc, binary = build_existing(ghc, PROBE_BUILD_DIR, name)
                self.assertEqual(
                    proc.returncode, 0,
                    name + " must build warning-clean: "
                    + proc.stderr[-3000:],
                )
                run = run_checker(binary)
                self.assertEqual(
                    run.returncode, 0,
                    name + " must pass: " + run.stderr[-2000:]
                    + run.stdout[-2000:],
                )
                self.assertIn(tail, run.stdout, "missing tail: " + tail)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-driver-sub-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-wrap-refusals",
                "negative-toolchain-refusals",
                "negative-parse-refusals"):
            self.assertIn("PASS " + name, proc.stdout)

    def test_no_untracked_file_diffs(self) -> None:
        # The slice edits ONLY its owned files plus the new check and
        # triad files: no unrelated module, doc, report, or the
        # Makefile may change. Uses the porcelain short form scoped
        # to the source trees.
        allowed = set(SLICE_FILES)
        changed: set[str] = set()
        status = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(status.returncode, 0, status.stderr[-1000:])
        for line in status.stdout.splitlines():
            line = line.rstrip()
            if not line:
                continue
            changed.add(line[3:].strip())
        head = subprocess.run(
            ["git", "diff", "--name-only", "HEAD"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        for line in head.stdout.splitlines():
            if line.strip():
                changed.add(line.strip())
        # The Makefile or any non-slice tracked path must never appear.
        self.assertNotIn("Makefile", changed)
        unexpected = {p for p in changed if p not in allowed}
        self.assertEqual(unexpected, set())

    def test_owned_untouched_stay_byte_identical(self) -> None:
        # Files owned by this slice but deliberately unchanged
        # (already-linear toolchain driver, strict queues, Batch 135
        # frontend helpers) carry no worktree or HEAD delta.
        base = base_rev()
        for rel in UNTOUCHED_OWNED:
            cur = (ROOT / rel).read_text(encoding="utf-8")
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(run.returncode, 0, rel + " missing at " + base)
            self.assertEqual(cur, run.stdout, rel + " drifted")


class FlagSprawlGate(unittest.TestCase):
    """Zero flag sprawl: the slice adds no new flag drift."""

    def test_audit_reports_no_slice_drift(self) -> None:
        # Sparse worktrees omit tests/provenance data the registry
        # audit needs; never fail closed on its environmental errors.
        # This gate pins zero NEW drift: no unregistered flag, and no
        # problem line touching a slice file.
        script = ROOT / "scripts" / "audit_flag_sprawl.py"
        if not script.is_file():
            self.skipTest("flag-sprawl audit not present in worktree")
        proc = subprocess.run(
            ["python3", str(script), "--check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        out = proc.stdout + proc.stderr
        if proc.returncode != 0 and (
                "No such file" in out or "not found" in out.lower()
                or "missing" in out.lower()):
            self.skipTest("flag-sprawl audit lacks sparse-worktree inputs")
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
