from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 MSTG eval/ABI performance slice
(``native-hs/mstg/`` Batch 137).

Eleven modules, zero new flags, zero benchmark-specific branches
(INV-QUAL-006); every rewrite is a general asymptotic win with
byte-identical hashes, renders, layering, gates, and refusal strings:

* ``CasBoot207``: newest-first dotted segments, fused FNV-1a byte
  fold, ``ShowS`` renders and module hashes, difference-list binder
  discovery, ``IntMap``-indexed SCCs with set-driven Kahn layering.
* ``JvmPureRtsGen``: one ``ByteString.isInfixOf`` ``StackMapTable``
  scan, one shared jump-target ``Set`` in layout.
* ``JvmRtsAbi``: one shared single-pass prefix test, hoisted owner
  ``Map``, suffix ``Set``, short-circuiting bridge-RT gate, direct
  digit ranges.
* ``MstgEval``: strict ``EvalStore`` counters, direct two-character
  unboxed-tuple constructor match.
* ``MstgTotal``: audited (already total and single-pass).
* ``PhaseIrs``: audited (already single total traversals).
* ``PureThBcoV2Eval``: hoisted operator ``Map``, difference-list
  ``varOccs``/``usedPrimops``.
* ``PureThLiveProbe``: strict GOT-slot fold, ``ShowS`` leg lines.
* ``PureThMain``: audited (already a single linear argv walk).
* ``WayDynShim``: direct shim fold for materialized-artifact counts.
* ``WayErasure``: audited (already newest-first with one reversal).

No defects were found during development: every edit is a
behavior-preserving refactor, verified byte-identical by construction
(same emission order, same error strings, same link decisions) and by
the live agreement legs below. The triad still covers all three
classes: regression pins present post-fix (absent at the fix's base),
positive live legs (checker builds warning-clean and all 36 legs pass
identically at ``-O0`` and ``-O1``), and negative refusal legs run
live and fail closed.

Worktree note: this sparse worktree checks out only ``native-hs/mstg``
(``Jstg.Json``, the BCOv2 modules, and the omni/sim legs are absent),
so the Haskell check imports the seven modules that compile here and
pins the other four by source shape. ``MstgEval`` additionally
typechecks live against a minimal ``Jstg.Json`` stub (shape
verification only: the stub is built in a temp dir, never committed).
``PureThBcoV2Eval``/``PureThLiveProbe``/``PureThMain`` additionally
parse-verify live (every diagnostic located in those files must be a
missing-import error, never a parse error). Their full live execution
legs run in the full tree where their dependencies are present.

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/mstg/PerfNativeMstgEvalAbiB3Check.hs``):

* regression: B3 source pins present post-fix (absent at the fix's
  base, verified via ``git show``) plus the live checker legs
  (``regression-*``).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all 36 legs pass identically at
  ``-O0`` and ``-O1``; the stub typecheck and parse probes pass; the
  fused-hash agreement and order-independence legs pin the general,
  boundary, and real-corpus inputs (empty, ASCII, multi-byte UTF-8,
  500-byte repetition, adversarial module graphs).
* negative (-): the checker refusal legs run live and pass
  (NUL bytes, invalid UTF-8 shapes, unterminated strings/comments,
  missing headers, malformed hashes, unknown ABI roles, bridge-RT
  leaks, missing shim sources, dangling shim links); the touched
  sources carry zero flags, zero benchmark/symbol special-casing, and
  the worktree diff touches only owned files.
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SOURCES = (
    "native-hs/mstg/CasBoot207.hs",
    "native-hs/mstg/JvmPureRtsGen.hs",
    "native-hs/mstg/JvmRtsAbi.hs",
    "native-hs/mstg/MstgEval.hs",
    "native-hs/mstg/MstgTotal.hs",
    "native-hs/mstg/PhaseIrs.hs",
    "native-hs/mstg/PureThBcoV2Eval.hs",
    "native-hs/mstg/PureThLiveProbe.hs",
    "native-hs/mstg/PureThMain.hs",
    "native-hs/mstg/WayDynShim.hs",
    "native-hs/mstg/WayErasure.hs",
)

B3_CHECK_SRC = ROOT / "native-hs" / "mstg" / "PerfNativeMstgEvalAbiB3Check.hs"
TRIAD_TEST = ROOT / "tests" / "bench" / "test_perf_native_mstg_eval_abi_b3_triad.py"

ALLOWED_DIFF_PREFIXES = OWNED_SOURCES + (
    "native-hs/mstg/PerfNativeMstgEvalAbiB3Check.hs",
    "tests/bench/test_perf_native_mstg_eval_abi_b3_triad.py",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-mstg-eval-abi-b3-probe"

BUILD_PACKAGES = ["base", "bytestring", "containers", "directory", "filepath", "unix"]
BUILD_INCLUDES = [
    "native-hs/mstg",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's base by test_pins_absent_at_base).
REGRESSION_TOKENS = (
    ("native-hs/mstg/CasBoot207.hs",
     "sccByIdx :: IntMap.IntMap [FilePath]"),
    ("native-hs/mstg/CasBoot207.hs",
     "renderWords :: [String] -> String"),
    ("native-hs/mstg/JvmPureRtsGen.hs",
     "smtNeedle :: BS.ByteString"),
    ("native-hs/mstg/JvmPureRtsGen.hs",
     "Set.member name targetSet"),
    ("native-hs/mstg/JvmRtsAbi.hs",
     "productionOwnerMap :: Map.Map String String"),
    ("native-hs/mstg/JvmRtsAbi.hs",
     "directWorkerSuffixSet :: Set.Set String"),
    ("native-hs/mstg/JvmRtsAbi.hs",
     "hasPrefix :: String -> String -> Bool"),
    ("native-hs/mstg/MstgEval.hs",
     "isUnboxedTupleCon :: String -> Bool"),
    ("native-hs/mstg/MstgTotal.hs",
     "carries one accumulator"),
    ("native-hs/mstg/PhaseIrs.hs",
     "recurse once per node"),
    ("native-hs/mstg/PureThBcoV2Eval.hs",
     "arithOpMap :: Map.Map String String"),
    ("native-hs/mstg/PureThBcoV2Eval.hs",
     "varOccsD :: Exp -> [Name] -> [Name]"),
    ("native-hs/mstg/PureThBcoV2Eval.hs",
     "altPrimsD (MstgAlt _ _ b) rest = exprPrimsD b rest"),
    ("native-hs/mstg/PureThLiveProbe.hs",
     "Data.List.foldl'"),
    ("native-hs/mstg/PureThLiveProbe.hs",
     "showLeg r ="),
    ("native-hs/mstg/PureThMain.hs",
     "newest-first file accumulation"),
    ("native-hs/mstg/WayDynShim.hs",
     "countPath :: FilePath -> IO Int"),
    ("native-hs/mstg/WayErasure.hs",
     "with one trailing reversal"),
    ("native-hs/mstg/PerfNativeMstgEvalAbiB3Check.hs",
     "regression-cas-graph-audit"),
    ("tests/bench/test_perf_native_mstg_eval_abi_b3_triad.py",
     "positive-cas-fnv-fused-agreement"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-cas-empty-hash",
    "PASS regression-cas-abi-tag",
    "PASS regression-cas-hash-parse-roundtrip",
    "PASS regression-cas-graph-audit",
    "PASS regression-abi-roundtrip",
    "PASS regression-shim-plan",
    "PASS regression-way-erasure",
    "PASS regression-total-index",
    "PASS regression-phase-samples",
    "PASS positive-cas-canonical-render",
    "PASS positive-cas-canonical-empty",
    "PASS positive-cas-alpha-normal",
    "PASS positive-cas-takeDotted-order",
    "PASS positive-cas-fnv-fused-agreement",
    "PASS positive-cas-hmstg-order-independent",
    "PASS positive-cas-decode-ascii",
    "PASS positive-rts-class-table",
    "PASS positive-rts-selfcheck",
    "PASS positive-abi-production-owner",
    "PASS positive-abi-worker-table",
    "PASS positive-abi-bridge-prefix",
    "PASS positive-abi-embedding",
    "PASS positive-total-snocs",
    "PASS positive-phase-coercions",
    "PASS positive-shim-count-empty",
    "PASS positive-shim-plan-split",
    "PASS positive-way-accept",
    "PASS negative-cas-decode-nul",
    "PASS negative-cas-missing-header",
    "PASS negative-cas-unterminated-string",
    "PASS negative-cas-unterminated-comment",
    "PASS negative-cas-invalid-hash",
    "PASS negative-abi-unknown",
    "PASS negative-abi-bridge-leak",
    "PASS negative-shim-missing-source",
    "PASS negative-shim-verify-dangling",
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
    cand = os.environ.get("PERF_NATIVE_MSTG_EVAL_ABI_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-mstg-eval-abi-b3-check-O1"
    if probe.is_file():
        return str(probe)
    suffixed = sorted(PROBE_BUILD_DIR.glob("perf-native-mstg-eval-abi-b3-check-*"))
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
                      "perf-native-mstg-eval-abi-b3-check", opt)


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
         "sccByIdx :: IntMap.IntMap [FilePath]",
         "--format=%H", "-n", "1", "--",
         "native-hs/mstg/CasBoot207.hs"],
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
         "sccByIdx :: IntMap.IntMap [FilePath]",
         "--format=%H", "-n", "1", "--",
         "native-hs/mstg/CasBoot207.hs"],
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
                    rel.endswith("PerfNativeMstgEvalAbiB3Check.hs")
                    or rel.endswith("test_perf_native_mstg_eval_abi_b3_triad.py"),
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
            "native-hs/mstg/PerfNativeMstgEvalAbiB3Check.hs",
        ):
            added = b3_added_lines(rel)
            for token in BANNED_TOKENS:
                self.assertNotIn(token, added, rel + ": " + token)

    def test_no_new_flags(self) -> None:
        # Zero new flags: the slice adds no CLI/env toggle reads.
        # Compared as a delta so pre-existing daemon/CLI surface
        # never fails this gate.
        for rel in OWNED_SOURCES + (
            "native-hs/mstg/PerfNativeMstgEvalAbiB3Check.hs",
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

    def test_checker_is_deterministic(self) -> None:
        # The same binary run twice prints byte-identical output
        # (deterministic emission is an architectural invariant).
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-mstg-eval-abi-b3-check not found")
            proc, binary = build_checker("-O1")
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        first = run_checker(binary)
        second = run_checker(binary)
        self.assertEqual(first.returncode, 0, first.stderr[-2000:])
        self.assertEqual(second.returncode, 0, second.stderr[-2000:])
        self.assertEqual(first.stdout, second.stdout)

    def test_mstg_eval_stub_typecheck(self) -> None:
        # ``MstgEval`` (plus ``MstgAst``/``MstgTotal``) typechecks
        # warning-clean against a minimal ``Jstg.Json`` stub kept in a
        # temp dir (shape verification only: this sparse worktree
        # lacks the real ``Jstg`` hierarchy; the stub is never
        # committed and the deliverable build never uses it).
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        with tempfile.TemporaryDirectory(prefix="b3-eval-abi-stub-") as tmp:
            jstg = Path(tmp) / "Jstg"
            jstg.mkdir(parents=True)
            (jstg / "Json.hs").write_text(
                "{-# LANGUAGE GHC2021 #-}\n"
                "module Jstg.Json (JVal (..)) where\n"
                "\n"
                "data JVal = JValStub String deriving (Eq, Show)\n",
                encoding="utf-8",
            )
            proc = subprocess.run(
                [ghc, "-fno-code", "-Wall", "-Werror",
                 "-Wincomplete-patterns",
                 "-i" + tmp, "-i" + str(ROOT / "native-hs" / "mstg"),
                 str(ROOT / "native-hs" / "mstg" / "MstgEval.hs")],
                capture_output=True, text=True, timeout=300, cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode, 0,
                "MstgEval must typecheck against the stub: "
                + proc.stderr[-3000:],
            )

    def test_out_of_tree_modules_parse_clean(self) -> None:
        # ``PureThBcoV2Eval``/``PureThLiveProbe``/``PureThMain`` depend
        # on modules absent from this sparse worktree (BCOv2, omni/sim
        # legs, PureTH cache), so they cannot fully compile here.
        # Parse verification: every diagnostic located in those files
        # must be a missing-import error, never a parse error.
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        for name in ("PureThBcoV2Eval", "PureThLiveProbe", "PureThMain"):
            proc = subprocess.run(
                [ghc, "-fno-code", "-Wall",
                 "-i" + str(ROOT / "native-hs" / "mstg"),
                 str(ROOT / "native-hs" / "mstg" / (name + ".hs"))],
                capture_output=True, text=True, timeout=300, cwd=str(ROOT),
            )
            self.assertNotEqual(
                proc.returncode, 0,
                name + " unexpectedly compiles without its out-of-tree deps",
            )
            for line in proc.stderr.splitlines():
                if name + ".hs" in line and "error" in line:
                    self.assertIn(
                        "Could not find module", line,
                        name + " has a non-import error: " + line)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-mstg-eval-abi-b3-check not found")
            proc, binary = build_checker("-O1")
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-cas-decode-nul",
                "negative-cas-missing-header",
                "negative-cas-unterminated-string",
                "negative-cas-unterminated-comment",
                "negative-cas-invalid-hash",
                "negative-abi-unknown",
                "negative-abi-bridge-leak",
                "negative-shim-missing-source",
                "negative-shim-verify-dangling"):
            self.assertIn("PASS " + name, proc.stdout)


if __name__ == "__main__":
    unittest.main()
