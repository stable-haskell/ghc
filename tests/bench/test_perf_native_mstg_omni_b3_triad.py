from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 unified MSTG CLI/Daemon/Omni/InTree
driver and reuse performance slice (``native-hs/mstg/``).

Sixteen modules, zero new flags, zero benchmark-specific branches
(INV-QUAL-006); every rewrite is a general asymptotic win with
byte-identical CLI behavior, IR, manifests, and bisector verdicts:

* ``UnifiedTargetSettings``: hoisted program-name table, one-pass
  ``.exe`` suffix test (was three whole-string ``reverse`` copies).
* ``UnifiedReuse``: right-nested ``ShowS`` report rendering.
* ``UnifiedCliFlags``: newest-first inputs with one reversal, ``Set``
  response-file cycle detection, strict ``foldl'``.
* ``UnifiedGhcdDaemon``: ``ShowS`` status JSON, difference-list
  C++ expansion, case-match opt-in, one-pass ``trim`` and pad
  stripping.
* ``UnifiedMstgDriverMain``: difference-list foreign-op collection,
  strict reuse folds, one-pass trim.
* ``UnifiedInTreePipeline``: ``Set`` held-name lookup, strict reuse
  fold.
* ``MstgOmniMain``: newest-first targets, ``Set`` target resolution,
  ``ShowS`` comma lists, fused canonical-entry stamping.
* ``MstgOmniTarget``: single-pass ``ShowS`` JSON escaping, comma
  joining, row and manifest rendering.
* ``MstgOmniAdapters``: fused ``withCanonicalEntry`` stamping plus a
  shared wrapper constructor.
* ``MstgOmniCorpus``: short-circuiting ``find`` lookup.
* ``MiscompileBisector``: ``IntMap``-indexed checkpoints.
* ``MstgPipeMain``: one-``break``-per-field ``splitOn``,
  single-pass ``ShowS`` JSON rendering and escaping.
* ``ResumableIrPipeMain``: single-pass argv walk.
* ``RealGhcHi``: one right fold for exports/declarations/fixities.
* ``GhcJvmUmbrella``: audited (delegates already single-pass).

One defect found during development, fixed in-slice with its triad
legs: the new ``negative-cliflags-bad-lang`` leg first asserted that
``-x c`` is refused by ``parseCliFlags``, but ``c`` parses to
``LangC`` there (the driver refuses it later in ``overrideLanguage``);
the leg now pins the actually-unknown language plus the missing-operand
refusal.

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/mstg/PerfNativeMstgOmniB3Check.hs``):

* regression: B3 source pins present post-fix (absent at the fix's
  base, verified via ``git show``) plus the live checker legs
  (``regression-*``).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all 37 legs pass identically at
  ``-O0`` and ``-O1``; the built ``ghc-mstg-omni``/``mstg-opt``/
  ``ghc-ir-pipe`` binaries prove the edited ``Main`` modules compile
  clean and behave deterministically (target listing, unknown-target
  refusal, flag-order-independent manifests, CLI refusals).
* negative (-): the checker refusal legs run live and pass
  (binder-less emission, unknown corpus entry, conflicting reuse
  flags, unknown flags/bad languages, malformed response files,
  empty pipeline, bad reuse paths, iface projection refusals,
  malformed corpus sources); the touched sources carry zero flags,
  zero benchmark/symbol special-casing, and the worktree diff touches
  only owned files.
"""

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SOURCES = (
    "native-hs/mstg/GhcJvmUmbrella.hs",
    "native-hs/mstg/InTreeMstgDriverMain.hs",
    "native-hs/mstg/MiscompileBisector.hs",
    "native-hs/mstg/MstgOmniAdapters.hs",
    "native-hs/mstg/MstgOmniCorpus.hs",
    "native-hs/mstg/MstgOmniMain.hs",
    "native-hs/mstg/MstgOmniTarget.hs",
    "native-hs/mstg/MstgPipeMain.hs",
    "native-hs/mstg/RealGhcHi.hs",
    "native-hs/mstg/ResumableIrPipeMain.hs",
    "native-hs/mstg/UnifiedCliFlags.hs",
    "native-hs/mstg/UnifiedGhcdDaemon.hs",
    "native-hs/mstg/UnifiedInTreePipeline.hs",
    "native-hs/mstg/UnifiedMstgDriverMain.hs",
    "native-hs/mstg/UnifiedReuse.hs",
    "native-hs/mstg/UnifiedTargetSettings.hs",
)

B3_CHECK_SRC = ROOT / "native-hs" / "mstg" / "PerfNativeMstgOmniB3Check.hs"
TRIAD_TEST = ROOT / "tests" / "bench" / "test_perf_native_mstg_omni_b3_triad.py"

ALLOWED_DIFF_PREFIXES = OWNED_SOURCES + (
    "native-hs/mstg/PerfNativeMstgOmniB3Check.hs",
    "tests/bench/test_perf_native_mstg_omni_b3_triad.py",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-mstg-omni-b3-probe"

BUILD_PACKAGES = ["base", "bytestring", "containers", "directory", "filepath", "ghc"]
BUILD_INCLUDES = [
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/codegen",
    "native-hs/llvm",
    "native-hs/wasmgc",
    "native-hs/driver",
    "native-hs/ghcd",
    "native-hs/clr",
    "native-hs/declscc",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's base by test_pins_absent_at_base).
REGRESSION_TOKENS = (
    ("native-hs/mstg/GhcJvmUmbrella.hs",
     "B3 audit of the umbrella surface"),
    ("native-hs/mstg/InTreeMstgDriverMain.hs",
     "finalize opts = opts {doGhcArgs = reverse (doGhcArgs opts)}"),
    ("native-hs/mstg/MiscompileBisector.hs",
     "passTable = IntMap.fromList (zip [0 ..] passes)"),
    ("native-hs/mstg/MstgOmniAdapters.hs",
     "withCanonicalEntry :: OmniTarget -> MstgModule -> MstgModule"),
    ("native-hs/mstg/MstgOmniCorpus.hs",
     "find ((== name) . opName)"),
    ("native-hs/mstg/MstgOmniMain.hs",
     "go opts rev []"),
    ("native-hs/mstg/MstgOmniTarget.hs",
     "escapeAll :: String -> ShowS"),
    ("native-hs/mstg/MstgPipeMain.hs",
     "escapeJsonShow :: String -> ShowS"),
    ("native-hs/mstg/RealGhcHi.hs",
     "foldr collect ([], [], []) entries"),
    ("native-hs/mstg/ResumableIrPipeMain.hs",
     "firstTo :: Maybe String -> String -> Maybe String"),
    ("native-hs/mstg/UnifiedCliFlags.hs",
     "Set.member canon seen"),
    ("native-hs/mstg/UnifiedGhcdDaemon.hs",
     "BS.findIndexEnd (not . isPad)"),
    ("native-hs/mstg/UnifiedInTreePipeline.hs",
     "heldNames = Set.fromList (map fst held)"),
    ("native-hs/mstg/UnifiedMstgDriverMain.hs",
     "collectItems :: [MstgItem] -> [MstgOp] -> [MstgOp]"),
    ("native-hs/mstg/UnifiedReuse.hs",
     "shows emitted"),
    ("native-hs/mstg/UnifiedTargetSettings.hs",
     "programNameTable :: [(String, TargetTriple)]"),
    ("native-hs/mstg/PerfNativeMstgOmniB3Check.hs",
     "regression-omni-manifest-stable"),
    ("tests/bench/test_perf_native_mstg_omni_b3_triad.py",
     "positive-with-canonical-entry"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-omni-manifest-stable",
    "PASS regression-omni-manifest-line-stable",
    "PASS regression-omni-target-names",
    "PASS regression-adapter-note-stable",
    "PASS regression-reuse-report-stable",
    "PASS regression-bisect-no-divergence",
    "PASS regression-umbrella-magic",
    "PASS regression-iface-empty-unit",
    "PASS positive-corpus-eval-table",
    "PASS positive-manifest-sorted",
    "PASS positive-manifest-naive-agreement",
    "PASS positive-adapter-notes-table",
    "PASS positive-cliflags-parse",
    "PASS positive-cliflags-opt-suffix",
    "PASS positive-cliflags-response-split",
    "PASS positive-reuse-write-skip",
    "PASS positive-reuse-report-zero",
    "PASS positive-bisect-finds-first",
    "PASS positive-target-settings",
    "PASS positive-umbrella-graph",
    "PASS positive-umbrella-probes",
    "PASS positive-umbrella-corpus-hash",
    "PASS positive-iface-projection-ok",
    "PASS positive-sha256-known-answer",
    "PASS positive-target-order",
    "PASS positive-with-canonical-entry",
    "PASS negative-omni-empty-module",
    "PASS negative-corpus-unknown",
    "PASS negative-cliflags-reuse-conflict",
    "PASS negative-cliflags-unknown-flag",
    "PASS negative-cliflags-bad-lang",
    "PASS negative-pureth-mode",
    "PASS negative-response-malformed",
    "PASS negative-bisect-empty",
    "PASS negative-reuse-bad-path",
    "PASS negative-iface-refusals",
    "PASS negative-umbrella-malformed",
)

# INV-QUAL-006: benchmark, workload, and flag/env-mechanism identities
# that must never appear in the slice's ADDED lines or the check.
# (Verified absent by hand; the tests below pin the delta.)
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
# delta against the fix's base (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv", "lookupEnv", "getArgs", "getOpt",
    "System.Environment", "setEnv", "getenv",
)


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_MSTG_OMNI_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-mstg-omni-b3-check"
    if probe.is_file():
        return str(probe)
    suffixed = sorted(PROBE_BUILD_DIR.glob("perf-native-mstg-omni-b3-check-*"))
    for item in suffixed:
        if item.is_file() and "obj" not in item.name:
            return str(item)
    return None


def ghc_build(src: Path, out_dir: Path, binary_name: str,
              opt: str, extra_packages: list[str] | None = None):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / ("obj-" + opt)
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / (binary_name + "-" + opt)
    # ``-Wall -Werror -Wincomplete-patterns`` is the repository warning
    # gate for this slice; ``-O0``/``-O1`` are the two applicable modes.
    cmd = (
        [pinned_ghc(), "--make", opt, "-Wall", "-Werror",
         "-Wincomplete-patterns"]
        + [flag for pkg in (BUILD_PACKAGES + (extra_packages or []))
           for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", "Main", str(src),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return proc, str(binary)


def build_checker(opt: str):
    return ghc_build(B3_CHECK_SRC, PROBE_BUILD_DIR,
                      "perf-native-mstg-omni-b3-check", opt)


def run_checker(binary: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary], capture_output=True, text=True, timeout=280,
    )


def base_rev() -> str:
    """Base the B3 delta is measured against.

    Once the slice has landed, the parent of the commit that
    introduced the anchor token; while the fix is uncommitted, HEAD
    (so the delta is the working-tree diff).
    """
    intro = subprocess.run(
        ["git", "log", "-S",
         "withCanonicalEntry :: OmniTarget -> MstgModule -> MstgModule",
         "--format=%H", "-n", "1", "--",
         "native-hs/mstg/MstgOmniAdapters.hs"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    rev = intro.stdout.strip().split()
    if rev:
        parent = subprocess.run(
            ["git", "rev-parse", rev[0] + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode == 0 and parent.stdout.strip():
            return parent.stdout.strip()
    head = subprocess.run(
        ["git", "rev-parse", "HEAD"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return head.stdout.strip()


def b3_added_lines(rel: str) -> str:
    """Added (``+``) diff lines of the B3 slice for one file.

    Untracked new files count as fully added. Otherwise prefers the
    uncommitted working-tree diff; once the slice has landed, falls
    back to the landed intro commit's own diff. Returns ``""`` when
    neither is available.
    """
    tracked = subprocess.run(
        ["git", "ls-files", "--error-unmatch", rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if tracked.returncode != 0:
        return (ROOT / rel).read_text(encoding="utf-8")
    run = subprocess.run(
        ["git", "diff", "HEAD", "--", rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if run.returncode == 0 and run.stdout.strip():
        return "\n".join(
            line[1:] for line in run.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
    intro = subprocess.run(
        ["git", "log", "-S",
         "withCanonicalEntry :: OmniTarget -> MstgModule -> MstgModule",
         "--format=%H", "-n", "1", "--",
         "native-hs/mstg/MstgOmniAdapters.hs"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    rev = intro.stdout.strip().split()
    if not rev:
        return ""
    show = subprocess.run(
        ["git", "show", rev[0], "--", rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if show.returncode != 0:
        return ""
    return "\n".join(
        line[1:] for line in show.stdout.splitlines()
        if line.startswith("+") and not line.startswith("+++"))


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present (fail pre-fix)."""

    def test_b3_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, text, rel + ": " + token)

    def test_pins_absent_at_base(self) -> None:
        # The fix's base (HEAD while uncommitted, else the intro
        # commit's parent) must not contain the new B3 shapes.
        base = base_rev()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # The check and this triad test are new in the fix
                # commit.
                self.assertTrue(
                    rel.endswith("PerfNativeMstgOmniB3Check.hs")
                    or rel.endswith("test_perf_native_mstg_omni_b3_triad.py"),
                    rel + " missing at base but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Hygiene scans cover slice
        # sources (not the triad itself, which names the gate
        # tokens); the added-lines delta carries the gate (the
        # corpus legitimately names its programs elsewhere).
        for rel in OWNED_SOURCES + (
            "native-hs/mstg/PerfNativeMstgOmniB3Check.hs",
        ):
            added = b3_added_lines(rel)
            for token in BANNED_TOKENS:
                self.assertNotIn(token, added, rel + ": " + token)

    def test_no_new_flags(self) -> None:
        # Zero new flags: the slice adds no CLI/env toggle reads.
        # Compared as a delta so pre-existing daemon/CLI surface
        # never fails this gate.
        for rel in OWNED_SOURCES + (
            "native-hs/mstg/PerfNativeMstgOmniB3Check.hs",
        ):
            added = b3_added_lines(rel)
            for token in MECHANISM_TOKENS:
                self.assertNotIn(token, added, rel + " added: " + token)

    def test_no_untouched_file_diffs(self) -> None:
        # The slice touches exactly its owned files plus the two new
        # deliverables: no Makefile edits, no unrelated modules.
        run = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(run.returncode, 0)
        changed: list[str] = []
        for line in run.stdout.splitlines():
            parts = line.strip().split(maxsplit=1)
            if len(parts) == 2:
                changed.append(parts[1].strip().strip('"'))
        diff = subprocess.run(
            ["git", "diff", "--name-only"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        changed.extend(
            line.strip() for line in diff.stdout.splitlines() if line.strip())
        allowed = set(ALLOWED_DIFF_PREFIXES)
        for path in changed:
            self.assertIn(
                path, allowed,
                "unowned file touched by the B3 slice: " + path)


class PositiveCheckerTest(unittest.TestCase):
    """Positive (+): the committed checker builds clean and passes."""

    def test_wall_werror_wincomplete_build_is_clean(self) -> None:
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        for opt in ("-O0", "-O1"):
            proc, _ = build_checker(opt)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean at "
                + opt + ": " + proc.stderr[-3000:],
            )

    def test_checker_passes_all_legs_both_ways(self) -> None:
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        outputs = []
        for opt in ("-O0", "-O1"):
            proc, binary = build_checker(opt)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean at "
                + opt + ": " + proc.stderr[-3000:],
            )
            run = run_checker(binary)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            for line in CHECK_PASS_LINES:
                self.assertIn(line, run.stdout, opt + " missing leg: " + line)
            self.assertNotIn("FAIL ", run.stdout, opt + " has failures")
            outputs.append(run.stdout)
        # Both optimization ways agree leg by leg.
        self.assertEqual(outputs[0], outputs[1])

    def test_live_cli_probes(self) -> None:
        # The edited Main modules build clean and behave
        # deterministically through their real binaries.
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        case_dir = PROBE_BUILD_DIR / "cli-probes"
        case_dir.mkdir(parents=True, exist_ok=True)
        omni_src = ROOT / "native-hs" / "mstg" / "MstgOmniMain.hs"
        pipe_src = ROOT / "native-hs" / "mstg" / "MstgPipeMain.hs"
        ir_src = ROOT / "native-hs" / "mstg" / "ResumableIrPipeMain.hs"
        proc, omni = ghc_build(omni_src, case_dir, "ghc-mstg-omni", "-O0")
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
        proc, pipe = ghc_build(pipe_src, case_dir, "mstg-opt", "-O0")
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
        proc, irpipe = ghc_build(ir_src, case_dir, "ghc-ir-pipe", "-O0")
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
        # --list-targets: the eight canonical targets in order.
        run = subprocess.run(
            [omni, "--list-targets"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT))
        self.assertEqual(run.returncode, 0, run.stderr[-2000:])
        self.assertEqual(
            run.stdout.split(),
            ["jvm-jar", "cil-dll", "wasm-gc", "llvm-bc", "darwin-arm64",
             "linux-arm64", "linux-x86_64", "linux-rv64"])
        # Unknown target: deterministic refusal naming every target.
        run = subprocess.run(
            [omni, "--target", "bogus", "--opt-mstg=6", "--entry", "fib20",
             "--out-dir", str(case_dir / "bogus")],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT))
        self.assertNotEqual(run.returncode, 0)
        self.assertIn("unknown --target: bogus", run.stderr)
        self.assertIn("jvm-jar", run.stderr)
        # Flag order must not move bytes: both orders emit identical
        # manifests (exercises the newest-first parse plus canonical
        # resolution).
        out_a = case_dir / "order-a"
        out_b = case_dir / "order-b"
        run_a = subprocess.run(
            [omni, "--target=jvm-jar", "--target=cil-dll", "--opt-mstg=6",
             "--entry=fib20", "--out-dir", str(out_a)],
            capture_output=True, text=True, timeout=240, cwd=str(ROOT))
        self.assertEqual(run_a.returncode, 0, run_a.stderr[-2000:])
        run_b = subprocess.run(
            [omni, "--target=cil-dll", "--target=jvm-jar", "--opt-mstg=6",
             "--entry=fib20", "--out-dir", str(out_b)],
            capture_output=True, text=True, timeout=240, cwd=str(ROOT))
        self.assertEqual(run_b.returncode, 0, run_b.stderr[-2000:])
        manifest_a = (out_a / "manifest.json").read_text(encoding="utf-8")
        manifest_b = (out_b / "manifest.json").read_text(encoding="utf-8")
        self.assertEqual(manifest_a, manifest_b)
        # mstg-opt refuses unknown flags without crashing.
        run = subprocess.run(
            [pipe, "--bogus-flag-xyz"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT))
        self.assertNotEqual(run.returncode, 0)
        self.assertIn("unknown flag", run.stderr)
        # ghc-ir-pipe without --phase fails closed with its exact
        # diagnostic (exercises the single-pass argv walk).
        run = subprocess.run(
            [irpipe],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT))
        self.assertNotEqual(run.returncode, 0)
        self.assertIn("missing --phase=", run.stderr)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-mstg-omni-b3-check not found")
            proc, binary = build_checker("-O1")
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-omni-empty-module",
                "negative-corpus-unknown",
                "negative-cliflags-reuse-conflict",
                "negative-cliflags-unknown-flag",
                "negative-cliflags-bad-lang",
                "negative-pureth-mode",
                "negative-response-malformed",
                "negative-bisect-empty",
                "negative-reuse-bad-path",
                "negative-iface-refusals",
                "negative-umbrella-malformed"):
            self.assertIn("PASS " + name, proc.stdout)


if __name__ == "__main__":
    unittest.main()
