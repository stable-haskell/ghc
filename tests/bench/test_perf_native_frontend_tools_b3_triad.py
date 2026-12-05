from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native frontend-tools B3 perf slice (Batch 135).

General performance optimization across ``native-hs/frontend-tools/``
wrapper/linker/exec/producer/cache-key helpers with zero new flags
(INV-QUAL-006): ordered O(N log N) duplicate and membership probes over
one sorted copy instead of quadratic ``nub`` and repeated ``elem``
rescans, difference-list (``ShowS``) record rendering and single-pass
``Builder`` canonical encoding instead of per-value ``(++)`` /
``B.concat`` / ``B.append`` chains, and strict single-pass left folds
fusing the repeated ``length`` / ``all`` / ``any`` traversals, with
byte-identical deterministic wrapper/linker/producer/cache-key output
(See Note [B3 Frontend Tools Perf] in FrontendProducer).

* ``FrontendProducer``: ``Sort``-copy duplicate probe (``hasDuplicate``)
  instead of quadratic ``nub``; one strict ``foldl'`` character scan
  (``scanChars``) instead of four traversals; single-pass ``isSha`` and
  ``validStoreName``; right-nested ``ShowS`` record rendering with a
  fused byte count instead of ``unlines`` plus a second ``length`` pass.
* ``FrontendExecBinding``: one-pass first-line field splitter
  (``firstLineFields``) instead of ``takeWhile`` plus ``words``
  re-traversal, with identical CRLF/whitespace semantics; ``ShowS``
  refusal rendering.
* ``FrontendWrapperSupport`` / ``FrontendLinkerSupport``: single-pass
  exact-once line selection with early duplicate exit (``selectOnce``)
  instead of per-call-site ``lines`` comprehensions; suffix probes
  without the double-``reverse`` allocation (``stripSuffix``);
  single early-exit ASCII/allowed-character pass (``validPathChars``);
  range-check nix-base32 (``isNix32``); ordered single-pass membership
  over one hoisted sorted copy (``orderedMember``) instead of repeated
  ``elem`` rescans; one hoisted ``storeRoot`` parse per path; strict
  singleton/counting folds preserving the exact duplicate-root
  verdicts; strict counting rpath-pair check with early exit.
* ``HsCppCacheKey``: single-pass ``Builder`` canonical encoding with
  one final copy; difference-list hex rendering (``bytesToHex``);
  ``B.concat`` padding instead of chained ``B.append`` copies; strict
  ``foldl'`` compress/schedule folds with an O(1)-cons reversed-prefix
  schedule extension (constant-bounded 64 words; every input-dependent
  pass stays single-pass).

No defect found during B3 changed observable values: every behavioral
leg below passes pre- and post-fix (the slice is behavior-preserving
plus linearization). The regression legs are the new B3 source pins
(absent at the fix's parent, verified via ``git show``) plus the live
checker legs, which pin exact byte-exact outputs and every refusal
shape.

Modes note: this slice is the native Haskell helper pipeline (no JVM
child is launched by the checker). The JVM mode spellings from the
batch brief name no knob in this slice, so the positive mode legs run
the checker binary under distinct RTS threading/GC configurations
(serial, parallel, alternate allocation area) plus a clean-locale run,
asserting byte-identical output across all of them.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the fix's
  parent, preserved export lists, plus the live checker legs
  (``regression-emit-bytes``, ``regression-pinned-names``,
  ``regression-binary-terminus``, ``regression-first-line-only``,
  ``regression-sha256-abc``, ``regression-sha256-empty``,
  ``regression-direct-wrapper-executables``,
  ``regression-direct-linker-executables``).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all of its legs pass; exact
  byte-exact records and support-executable lists; deterministic output
  across runs and across RTS/threading modes; strict visit/shape pins
  (ordered probes, exact-once selection, fused counts).
* negative (-): the checker proves every refusal shape stays put under
  the linearization (short/uppercase/duplicate/oversize/non-store/
  blank/non-canonical producer roots; malformed shebang lines; missing
  or duplicated wrapper/linker call sites; unpaired coreutils; PATH-pin
  and fallback disagreement; out-of-roots paths; wrapper-text bound
  overflow; cache-key change sensitivity); the patched sources carry
  zero workload, symbol, or value special-casing, gain no toggle
  mechanism, add no CLI flag, and touch no file outside the owned
  slice.
"""

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

EXEC_SRC = ROOT / "native-hs" / "frontend-tools" / "FrontendExecBinding.hs"
LINKER_SRC = ROOT / "native-hs" / "frontend-tools" / "FrontendLinkerSupport.hs"
PRODUCER_SRC = ROOT / "native-hs" / "frontend-tools" / "FrontendProducer.hs"
WRAPPER_SRC = ROOT / "native-hs" / "frontend-tools" / "FrontendWrapperSupport.hs"
CACHEKEY_SRC = ROOT / "native-hs" / "frontend-tools" / "HsCppCacheKey.hs"
B3_CHECK_SRC = (
    ROOT / "native-hs" / "frontend-tools" / "PerfNativeFrontendToolsB3Check.hs"
)

SLICE_HS = (EXEC_SRC, LINKER_SRC, PRODUCER_SRC, WRAPPER_SRC, CACHEKEY_SRC)

SLICE_FILES = (
    "native-hs/frontend-tools/FrontendExecBinding.hs",
    "native-hs/frontend-tools/FrontendLinkerSupport.hs",
    "native-hs/frontend-tools/FrontendProducer.hs",
    "native-hs/frontend-tools/FrontendWrapperSupport.hs",
    "native-hs/frontend-tools/HsCppCacheKey.hs",
    "native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs",
    "tests/bench/test_perf_native_frontend_tools_b3_triad.py",
)

# NativeHsCpp/NativeUnlit are owned by wt-perf-native-jstg-frontend-b3:
# the slice must not touch them.
UNTOUCHED_OWNERSHIP = (
    "native-hs/frontend-tools/NativeHsCpp.hs",
    "native-hs/frontend-tools/NativeUnlit.hs",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir outside the repo: ``ghc --make`` reuses
# ``obj/`` fingerprints across runs, so only the first (cold) build
# pays full price. Never inside the worktree (no repo dirt).
PROBE_BUILD_DIR = Path("/tmp/perf-native-frontend-tools-b3-probe")

BUILD_PACKAGES = ["base", "bytestring", "filepath"]
BUILD_INCLUDES = [
    "native-hs/frontend-tools",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent commit by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/frontend-tools/FrontendProducer.hs",
     "B3 Frontend Tools Perf"),
    ("native-hs/frontend-tools/FrontendProducer.hs",
     "hasDuplicate"),
    ("native-hs/frontend-tools/FrontendProducer.hs",
     "scanChars"),
    ("native-hs/frontend-tools/FrontendProducer.hs",
     "single-pass SHA check"),
    ("native-hs/frontend-tools/FrontendProducer.hs",
     "one recursive left-to-right"),
    ("native-hs/frontend-tools/FrontendExecBinding.hs",
     "firstLineFields"),
    ("native-hs/frontend-tools/FrontendExecBinding.hs",
     "one left-to-right pass"),
    ("native-hs/frontend-tools/FrontendWrapperSupport.hs",
     "selectOnce"),
    ("native-hs/frontend-tools/FrontendWrapperSupport.hs",
     "orderedMember"),
    ("native-hs/frontend-tools/FrontendWrapperSupport.hs",
     "without the double-'reverse' allocation"),
    ("native-hs/frontend-tools/FrontendWrapperSupport.hs",
     "validPathChars"),
    ("native-hs/frontend-tools/FrontendWrapperSupport.hs",
     "isNix32"),
    ("native-hs/frontend-tools/FrontendLinkerSupport.hs",
     "rootMatches"),
    ("native-hs/frontend-tools/FrontendLinkerSupport.hs",
     "early exit past two"),
    ("native-hs/frontend-tools/HsCppCacheKey.hs",
     "canonicalBuilder"),
    ("native-hs/frontend-tools/HsCppCacheKey.hs",
     "right-nested difference-list rendering"),
    ("native-hs/frontend-tools/HsCppCacheKey.hs",
     "one 'B.concat' allocation"),
    ("native-hs/frontend-tools/HsCppCacheKey.hs",
     "reverse (Data.List.foldl' step"),
    ("native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs",
     "regression-emit-bytes"),
    ("native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs",
     "regression-sha256-abc"),
    ("native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs",
     "regression-direct-wrapper-executables"),
    ("native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs",
     "regression-direct-linker-executables"),
    ("native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs",
     "positive-key-shape-64-hex"),
    ("native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs",
     "negative-header-bytes-change"),
)

# Curated live legs the Haskell checker must print (the full retained
# control lists from the wrapper/linker support checks run too; the
# counts below pin the totals).
KEY_PASS_LINES = (
    "PASS regression-emit-bytes",
    "PASS regression-pinned-names",
    "PASS regression-binary-terminus",
    "PASS regression-first-line-only",
    "PASS regression-sha256-abc",
    "PASS regression-sha256-empty",
    "PASS regression-direct-wrapper-executables",
    "PASS regression-direct-linker-executables",
    "PASS positive-emit-64-roots-ok",
    "PASS positive-emit-deterministic",
    "PASS positive-observed-wrapper-shape",
    "PASS positive-env-absolute-payload",
    "PASS positive-env-relative-payload",
    "PASS positive-crlf-carriage-stripped",
    "PASS positive-wrapper-files-pair",
    "PASS positive-linker-files-pair",
    "PASS positive-hex-oracle-agreement",
    "PASS positive-key-shape-64-hex",
    "PASS positive-key-deterministic",
    "PASS positive-define-order-insensitive",
    "PASS positive-undef-order-insensitive",
    "PASS positive-header-order-insensitive",
    "PASS positive-incdir-order-sensitive",
    "PASS negative-emit-short-sha",
    "PASS negative-emit-dup-roots",
    "PASS negative-emit-65-roots",
    "PASS negative-emit-dotdot-root",
    "PASS negative-emit-bad-hash-char",
    "PASS negative-wrapper-bad-hash-char",
    "PASS negative-linker-bad-hash-char",
    "PASS negative-empty-shebang",
    "PASS negative-relative-interp",
    "PASS negative-env-no-payload",
    "PASS negative-wrapper-outside-roots",
    "PASS linker PATH pin outside the paired coreutils bin refuses",
    "PASS negative-source-change",
    "PASS negative-header-bytes-change",
    "PASS negative-define-value-change",
)

# INV-QUAL-006: workload, symbol, and value identities that must never
# appear in the repaired scans or the check. (Verified absent by hand;
# the tests below pin that.)
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "suite35", "exception-catch",
    "bignum", "bernoulli",
    "closure-licv", "combinator-spec", "compact-region",
    "bytestring-ops", "atomic-primops", "bco-decode",
    "bound-throwto",
)

# Toggle-mechanism spellings: the slice adds none.
MECHANISM_TOKENS = (
    "getEnv", "lookupEnv", "getArgs",
    "System.Environment", "setEnv", "getenv",
    "unsafePerformIO",
)

# Quadratic idioms eliminated from the slice hot paths.
QUADRATIC_SNIPPETS = (
    "nub",
    "`elem`",
    "B.append",
    "concatMap",
    "reverse (reverse",
    "take 11 path",
    "unlines",
)

LAZY_FOLD_RE = re.compile(r"(?<!')\bfoldl\b(?!')")


def code_lines(path: Path) -> list[str]:
    return [line.split("--")[0] for line in path.read_text(encoding="utf-8").splitlines()]


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_FRONTEND_TOOLS_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-frontend-tools-b3-check"
    if probe.is_file():
        return probe
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-frontend-tools-b3-check"
    # ``-O1`` matches the sibling B3 check builds; ``-Wall -Werror
    # -Wincomplete-patterns`` is the repository warning gate.
    cmd = (
        [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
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


def run_checker(binary: str, *extra: str,
                env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary, *extra], capture_output=True, text=True, timeout=280,
        env=env,
    )


def intro_commit() -> str | None:
    run = subprocess.run(
        ["git", "log", "-S",
         "B3 Frontend Tools Perf",
         "--format=%H", "-n", "1", "--",
         "native-hs/frontend-tools/FrontendProducer.hs"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    rev = run.stdout.strip().split()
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
        # too.
        rev = intro_commit()
        if rev is None:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", rev + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # The check and triad files are new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfNativeFrontendToolsB3Check.hs")
                    or rel.endswith("test_perf_native_frontend_tools_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_export_lists_preserved(self) -> None:
        producer = PRODUCER_SRC.read_text(encoding="utf-8")
        self.assertIn("emitFrontendProducerSeeds", producer)
        execmod = EXEC_SRC.read_text(encoding="utf-8")
        for token in ("assemblerName", "linkerMergeName", "maxChainDepth",
                      "ChainStep", "chainStep"):
            self.assertIn(token, execmod)
        wrapper = WRAPPER_SRC.read_text(encoding="utf-8")
        for token in ("wrapperSupportFiles", "wrapperSupportExecutables",
                      "supportPathBound", "maxWrapperBytes"):
            self.assertIn(token, wrapper)
        linker = LINKER_SRC.read_text(encoding="utf-8")
        for token in ("linkerSupportFiles", "linkerSupportExecutables"):
            self.assertIn(token, linker)
        cachekey = CACHEKEY_SRC.read_text(encoding="utf-8")
        for token in ("cppCacheKey", "CppKeyEnv", "sha256Hex", "sha256Bytes"):
            self.assertIn(token, cachekey)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on
        # list/set shapes and literal spellings only.
        for src in (*SLICE_HS, B3_CHECK_SRC):
            text = src.read_text(encoding="utf-8")
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, src.name + ": " + token)

    def test_no_new_toggle_mechanisms(self) -> None:
        # Zero new toggles: no file in the slice gains a toggle
        # mechanism. Scoped to slice sources only, never the triad.
        for src in (*SLICE_HS, B3_CHECK_SRC):
            text = src.read_text(encoding="utf-8")
            for token in MECHANISM_TOKENS:
                self.assertNotIn(token, text, src.name + ": " + token)

    def test_no_new_cli_flags(self) -> None:
        # Zero new CLI flags (INV-QUAL-006): no long-flag spelling and
        # no flag pragma appears in slice code. Comment lines (which
        # carry every "--" in Haskell sources) are stripped first.
        for src in (*SLICE_HS, B3_CHECK_SRC):
            for i, code in enumerate(code_lines(src), 1):
                self.assertNotIn("-D", code, f"{src.name}:{i} adds a -D flag")
                self.assertNotIn("{-# OPTIONS", code,
                                 f"{src.name}:{i} adds an OPTIONS pragma")
                self.assertIsNone(
                    re.search(r"(?:^|\s)--[a-z][a-z0-9-]*", code),
                    f"{src.name}:{i} adds a CLI flag",
                )

    def test_no_quadratic_idioms_in_slice(self) -> None:
        # The linearized hot paths keep none of the replaced idioms.
        # Scoped to the five slice sources only (the retained support
        # checks keep their own pre-existing shapes out of scope).
        for src in SLICE_HS:
            for i, code in enumerate(code_lines(src), 1):
                for bad in QUADRATIC_SNIPPETS:
                    if bad == "nub":
                        self.assertIsNone(
                            re.search(r"\bnub\b", code),
                            f"{src.name}:{i} keeps nub",
                        )
                    elif bad == "`elem`":
                        self.assertNotIn("`elem`", code,
                                         f"{src.name}:{i} keeps `elem`")
                    else:
                        self.assertNotIn(bad, code,
                                         f"{src.name}:{i} keeps {bad}")
                self.assertIsNone(
                    LAZY_FOLD_RE.search(code),
                    f"{src.name}:{i} keeps a lazy foldl",
                )

    def test_showS_and_builder_and_sorts_present(self) -> None:
        text = "\n".join(
            src.read_text(encoding="utf-8") for src in SLICE_HS)
        for token in ("ShowS", "Builder", "foldl'", "sort",
                      "sortOn", "isPrefixOf"):
            self.assertIn(token, text, "missing B3 helper " + token)


class PositiveCheckerTest(unittest.TestCase):
    """Positive (+): the committed checker builds clean and passes."""

    def test_wall_werror_wincomplete_patterns_build_is_clean(self) -> None:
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
                self.skipTest("perf-native-frontend-tools-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in KEY_PASS_LINES:
            self.assertIn(line, proc.stdout, "missing leg: " + line)
        self.assertNotIn("FAIL ", proc.stdout)
        summary = re.search(
            r"B3CHECK pass=(\d+) fail=(\d+) refusals=(\d+)", proc.stdout)
        self.assertIsNotNone(summary, "missing B3CHECK summary line")
        assert summary is not None
        passed, failed, refusals = (
            int(summary.group(1)), int(summary.group(2)),
            int(summary.group(3)))
        self.assertEqual(failed, 0)
        self.assertGreaterEqual(passed, 100,
                                f"expected >=100 passing legs, got {passed}")
        self.assertGreaterEqual(refusals, 25,
                                f"expected >=25 refusal legs, got {refusals}")
        total = re.search(
            r"PerfNativeFrontendToolsB3Check: (\d+) checks passed",
            proc.stdout)
        self.assertIsNotNone(total, "missing summary total line")
        assert total is not None
        self.assertEqual(int(total.group(1)), passed)

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-frontend-tools-b3-check not found")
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
            self.skipTest("perf-native-frontend-tools-b3-check not found")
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
        for line in KEY_PASS_LINES:
            self.assertIn(line, parallel.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-frontend-tools-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        refused = [line for line in proc.stdout.splitlines()
                   if line.startswith("PASS negative-")]
        self.assertGreaterEqual(len(refused), 25,
                                f"expected >=25 live refusal legs: {refused}")
        for name in (
                "negative-emit-dup-roots",
                "negative-emit-65-roots",
                "negative-emit-dotdot-root",
                "negative-empty-shebang",
                "negative-relative-interp",
                "negative-env-no-payload",
                "negative-wrapper-outside-roots",
                "negative-source-change",
                "negative-header-bytes-change",
                "negative-define-value-change"):
            self.assertIn("PASS " + name, proc.stdout)

    def test_no_untouched_file_diffs(self) -> None:
        # The slice edits ONLY its owned files plus the new check and
        # triad files: no unrelated module, doc, report, or the
        # Makefile may change. Works pre- and post-commit via the
        # working tree plus the HEAD delta. NativeHsCpp/NativeUnlit
        # belong to the sibling worktree and must stay untouched.
        allowed = set(SLICE_FILES)
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        touched: set[str] = set()
        for line in proc.stdout.splitlines():
            stripped = line.strip()
            if not stripped:
                continue
            parts = stripped.split()
            path = parts[-1].strip('"')
            if path.startswith('"') and path.endswith('"'):
                path = path[1:-1]
            touched.add(path)
        head = subprocess.run(
            ["git", "diff", "--name-only", "HEAD"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        for line in head.stdout.splitlines():
            if line.strip():
                touched.add(line.strip())
        extra = touched - allowed
        self.assertEqual(extra, set())
        for rel in UNTOUCHED_OWNERSHIP:
            self.assertNotIn(rel, touched)


if __name__ == "__main__":
    unittest.main()
