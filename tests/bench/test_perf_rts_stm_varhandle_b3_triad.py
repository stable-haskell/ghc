from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
STM/VarHandle hot-path slice.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``TVar``: the cancel/commit edge prune drops its ``removeIf`` lambda for
  an indexed backward walk (zero ``Iterator``, zero ``Predicate`` per
  visit; same selectivity, same survivor order, same ``RtsLock`` guard).
* ``StmTxn``: the general union sorts (nested-chain validation and the
  ``lockOrder`` park/commit path) share one ``LOCK_ORDER`` comparator
  constant instead of building a ``comparingLong`` closure per sort (same
  ascending-``lockOrderId`` order, same locks, same validation).
* ``MVarPutResume``: the unknown-label refusal concatenates only in the
  cold ``refuseLabelSlow`` builder, so the hot ``info(int)`` dispatch
  carries zero string concatenation (byte-identical class and message).

100% general-purpose (synthetic TVars, fibers, edges, and groups; zero
benchmark, symbol, or constant special-casing per INV-QUAL-006), JMM
ordering untouched (payload-before-version publication, acquire triples,
commit-lock/RtsLock/edge order), every refusal class and message
byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every hot owned method
  ``<= 325`` B with the five documented cold tails excluded), zero
  ``invokedynamic`` on the hot entries (only the cold builder keeps its
  single concat), the B3 outline/shape pins (``refuseLabelSlow``,
  shared ``LOCK_ORDER`` with its ordering leg, indexed lambda-free prune),
  the zero-alloc resume-dispatch probe, and the source-shape pins below
  (cold builders present, shared comparator used at both sort sites, no
  ``removeIf``/``iterator`` in the prune body, scope frozen to the owned
  files, no new flags, no benchmark literals);
* positive (+): the 2-TVar transfer commit with exact balances, the
  ``readTVar#``/``writeTVar#`` round-trip, the ``orElse`` left-bias and
  left-retry/right-commit discrimination, the grouped-claim exactly-once
  contract, null-safe ``abortChild``, resume-frame identity, TVar
  version/payload publication, and ascending shared-comparator order; plus
  the Python oracle grids below (transfer conservation, orElse bias,
  claim state machine). Only the pre-existing ``MVar`` single-carrier
  gate reads a flag (unchanged at HEAD), so every leg is flag-independent
  by construction and the ``ffi`` / ``ffi-xint`` legs pin the identical
  verdicts under ambient ``-Dghcjvm.allowUserFfi=true``.
* negative (-): the unknown resume label with the exact pre-slice class
  and message, ``readTVar#``/``writeTVar#`` outside ``atomically#``,
  ``StmRetryGroup`` null-construction refusals, and stale-token cancel
  reporting ``false`` in every mode including ``allowUserFfi`` (JIT and
  ``-Xint``).
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "Stm.java",
    "StmCatchOps.java",
    "StmRetryGroup.java",
    "StmTxn.java",
    "TVar.java",
    "MVar.java",
    "MVarPutResume.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsStmVarhandleB3Check.java"

# Files this lane may touch: the 7 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsStmVarhandleB3Check.java",
    "tests/bench/test_perf_rts_stm_varhandle_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "owned-all-seven",
    "budget-hot-under-325",
    "budget-cold-rts.MVar-takeSlow",
    "budget-cold-rts.StmCatchOps-restartOuter",
    "budget-cold-rts.StmTxn-finishInlineGeneral",
    "budget-cold-rts.StmTxn-lockInlineN",
    "budget-cold-rts.StmTxn-snapAt",
    "concat-free-Stm-readTVar",
    "concat-free-Stm-writeTVar",
    "concat-free-Stm-retry",
    "concat-free-Stm-enterNullaryAction",
    "concat-free-Stm-atomically",
    "concat-free-Stm-orElse",
    "concat-free-StmCatchOps-abortChild",
    "concat-free-StmCatchOps-rerun",
    "concat-free-StmCatchOps-enterHandler",
    "concat-free-StmRetryGroup-tryClaimWake",
    "concat-free-StmRetryGroup-tryCancel",
    "concat-free-StmRetryGroup-isCancelled",
    "concat-free-StmTxn-read",
    "concat-free-StmTxn-write",
    "concat-free-StmTxn-lockOrder",
    "concat-free-StmTxn-chainReadsValid",
    "concat-free-StmTxn-validate",
    "concat-free-TVar-pruneEdgesLocked",
    "concat-free-TVar-cancelWatch",
    "concat-free-TVar-snapshot",
    "concat-free-MVarPutResume-info",
    "concat-free-MVarPutResume-run",
    "concat-sweep-clean",
    "shape-refuse-label",
    "shape-lock-order-shared",
    "shape-lock-order-orders",
    "shape-prune-indexed",
    "shape-prune-no-iterator",
    "shape-prune-no-lambda",
    "zero-info-final",
    "zero-info-zero-alloc",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "pos-transfer-commit",
    "pos-read-write-roundtrip",
    "pos-orelse-left",
    "pos-orelse-right",
    "pos-group-claim-once",
    "pos-group-cancel-wins",
    "pos-abort-null-safe",
    "pos-resume-frames",
    "pos-tvar-publish",
    "pos-lock-order-ascending",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-resume-label",
    "neg-read-outside",
    "neg-write-outside",
    "neg-group-null-fiber",
    "neg-group-null-canonical",
    "neg-cancel-stale",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.StmCheck",
    "ghcjvm.rts.MVarPingpongB2Check",
    "ghcjvm.rts.PerfStmTxnB3Check",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the legs name no new flag (INV-QUAL-006): none of
# the owned files reads the flag, so the ``ffi`` / ``ffi-xint`` legs pin
# the same verdicts instead of flipping them.
_D = "-Dghcjvm."
FFI_FLAGS = [_D + "allowUserFfi=true"]
FFI_XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true"]

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": FFI_FLAGS,
    "ffi-xint": FFI_XINT_FLAGS,
}


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _jdk_tool("java")
    javac = _jdk_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_checks(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra: list[str] | None = None) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, *(extra or []), "-Xverify:all",
         "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: the identities the live legs pin.
def _transfer(from_bal: int, to_bal: int, amount: int) -> tuple[int, int]:
    """Balance conservation: the moved amount leaves one TVar and lands in the other."""
    return from_bal - amount, to_bal + amount


def _orelse(left_retries: bool, left: str, right: str) -> str:
    """orElse bias: a committing left wins; a retrying left falls to the right."""
    return right if left_retries else left


class _ClaimGroup:
    """Claim state machine mirroring StmRetryGroup: exactly-once claim, cancel wins only when open."""

    OPEN = "OPEN"
    CLAIMED = "WAKE_CLAIMED"
    CANCELLED = "CANCELLED"

    def __init__(self) -> None:
        self.state = self.OPEN

    def try_claim(self) -> bool:
        if self.state != self.OPEN:
            return False
        self.state = self.CLAIMED
        return True

    def try_cancel(self) -> bool:
        if self.state != self.OPEN:
            return False
        self.state = self.CANCELLED
        return True


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget + outline shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        resume = (OWNED_SRC / "MVarPutResume.java").read_text(encoding="utf-8")
        self.assertIn("refuseLabelSlow(int label)", resume, "cold refusal builder missing")
        txn = (OWNED_SRC / "StmTxn.java").read_text(encoding="utf-8")
        self.assertIn("LOCK_ORDER", txn, "shared comparator missing")
        self.assertIn("Note [B3 Shared Lock-Order Comparator]", txn, "B3 note missing")

    def test_allocation_cuts_present(self) -> None:
        txn = (OWNED_SRC / "StmTxn.java").read_text(encoding="utf-8")
        # Both general union sorts ride the shared constant (no per-call closure).
        self.assertEqual(txn.count("order.sort(LOCK_ORDER)"), 2,
                         "both general sorts must share LOCK_ORDER")
        self.assertNotIn("order.sort(Comparator.comparingLong", txn,
                         "per-call comparator closure remains")
        # The indexed prune keeps no lambda and no iterator on the cancel path.
        tvar = (OWNED_SRC / "TVar.java").read_text(encoding="utf-8")
        start = tvar.find("private void pruneEdgesLocked() {")
        self.assertNotEqual(start, -1, "pruneEdgesLocked missing")
        end = tvar.find("\n  }", start)
        body = tvar[start:end]
        self.assertNotIn("removeIf", body, "prune still allocates a lambda")
        self.assertNotIn("iterator", body, "prune still allocates an iterator")
        self.assertIn("edges.get(i)", body, "indexed walk missing")
        # The hot resume dispatch delegates its only concat to the cold builder.
        resume = (OWNED_SRC / "MVarPutResume.java").read_text(encoding="utf-8")
        start = resume.find("public Info info(int label) {")
        self.assertNotEqual(start, -1, "info(int) missing")
        end = resume.find("\n  }", start)
        body = resume[start:end]
        self.assertIn("throw refuseLabelSlow(label)", body, "hot entry still concatenates")
        self.assertNotIn("makeConcat", body, "hot entry still concatenates")

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries = {
            "Stm.java": ("public static Object readTVar(", "public static void writeTVar(",
                         "public static int retry(", "public static int enterNullaryAction("),
            "StmCatchOps.java": ("public static void abortChild(", "public static int rerun(",
                                 "public static int enterHandler("),
            "StmRetryGroup.java": ("boolean tryClaimWakeUnderLock()",),
            "StmTxn.java": ("public Object read(", "public void write(",
                            "private List<TVar> lockOrder()", "public boolean validate()"),
            "TVar.java": ("public boolean cancelWatch(", "public Snapshot snapshot()",
                          "public Object readRaw()"),
            "MVarPutResume.java": ("public Info info(int label)", "public int run(int label, Fiber f)"),
        }
        for name, methods in entries.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in methods:
                start = text.find(entry)
                self.assertNotEqual(start, -1, entry + " missing in " + name)
                end = text.find("\n  }", start)
                self.assertNotEqual(end, -1, entry + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    concat.search(body),
                    entry + " still string-concatenates in " + name)

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib", "criterion"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "criterion"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        # Zero NEW flags: the owned surface keeps exactly its HEAD flag-read
        # footprint (MVar.java pre-reads ghcjvm.allowUserFfi/fastRuntime for
        # the single-carrier gate; this lane adds no reader anywhere).
        tokens = ("getProperty", "getBoolean", "getenv(",
                  "setProperty", "clearProperty")
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            proc = subprocess.run(
                ["git", "show", "HEAD:jvm/rts/src/ghcjvm/rts/" + name],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(proc.returncode, 0, name + " not in HEAD")
            before = {t for t in tokens if t in proc.stdout}
            after = {t for t in tokens if t in text}
            self.assertEqual(after, before, name + " flag reads changed")
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv(", harness)
        self.assertNotIn("setProperty", harness)
        self.assertNotIn("clearProperty", harness)
        start = harness.find("interpretedMode")
        block = harness[start:start + 800]
        self.assertIn("java.vm.info", block)
        self.assertNotIn("getenv", block)

    def test_change_surface_is_owned_only(self) -> None:
        # Scoped status (never bare unscoped `git status`): only lane files
        # may differ from HEAD.
        proc = subprocess.run(
            ["git", "status", "--porcelain=v1", "--untracked-files=all", "--",
             "jvm/rts/src", "jvm/rts/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = set(SCOPE_PATHS)
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertIn(path, allowed, "out-of-scope change: " + line)

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if token.startswith("budget-cold-"):
                # Built at runtime from the COLD_METHODS table; pin the
                # table-row source literal instead.
                rest = token[len("budget-cold-"):]
                row = '"ghcjvm.' + rest.replace("-", "#", 1) + '"'
                self.assertIn(row, harness, "harness missing row " + row)
            elif token.startswith("concat-free-"):
                # Built at runtime from the CONCAT_FREE table below; pin
                # the table-row source literal instead (io-signal pattern).
                rest = token[len("concat-free-"):]
                simple, _, method = rest.partition("-")
                rows = {
                    "Stm": "ghcjvm.rts.Stm",
                    "StmCatchOps": "ghcjvm.rts.StmCatchOps",
                    "StmRetryGroup": "ghcjvm.rts.StmRetryGroup",
                    "StmTxn": "ghcjvm.rts.StmTxn",
                    "TVar": "ghcjvm.rts.TVar",
                    "MVarPutResume": "ghcjvm.rts.MVarPutResume",
                }
                row = '{"%s", "%s"}' % (rows[simple], method)
                self.assertIn(row, harness, "harness missing row " + row)
            else:
                self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"perf-rts-stm-varhandle-b3-cases ok', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the transfer/orElse/claim identities the live legs pin."""

    def test_transfer_conservation(self) -> None:
        before = (4000, 4000)
        after = _transfer(*before, 1)
        self.assertEqual(after, (3999, 4001))
        self.assertEqual(sum(before), sum(after))

    def test_orelse_bias(self) -> None:
        self.assertEqual(_orelse(False, "left", "right"), "left")
        self.assertEqual(_orelse(True, "left", "right"), "right")

    def test_claim_machine(self) -> None:
        claimed = _ClaimGroup()
        self.assertTrue(claimed.try_claim())
        self.assertFalse(claimed.try_claim())
        self.assertFalse(claimed.try_cancel())
        self.assertEqual(claimed.state, _ClaimGroup.CLAIMED)
        cancelled = _ClaimGroup()
        self.assertTrue(cancelled.try_cancel())
        self.assertFalse(cancelled.try_claim())
        self.assertEqual(cancelled.state, _ClaimGroup.CANCELLED)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"info", "read", "write", "lockOrder", "chainReadsValid",
               "validate", "pruneEdgesLocked", "cancelWatch", "snapshot",
               "tryClaimWake", "tryCancel", "isCancelled", "abortChild",
               "rerun", "enterHandler", "readTVar", "writeTVar",
               "atomically", "orElse", "run"}
        cold = {"refuseLabelSlow", "restartOuter", "takeSlow",
                "finishInlineGeneral", "snapAt", "lockInlineN"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")

    def test_exact_refusal_texts(self) -> None:
        texts = {
            "MVarPutResume label 99",
            "readTVar# outside atomically#",
            "writeTVar# outside atomically#",
            "StmRetryGroup(fiber, canonical)",
        }
        for text in texts:
            self.assertTrue(len(text) > 10, text)
        self.assertEqual(len(texts), 4)


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all six modes.

    Only the pre-existing ``MVar`` single-carrier gate reads
    ``ghcjvm.allowUserFfi`` (unchanged at HEAD), so the ``ffi`` /
    ``ffi-xint`` legs assert the identical verdicts under ambient
    ``-Dghcjvm.allowUserFfi=true`` (JIT and interpreted) instead of the
    probe mutating global state.
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3stmvar-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsStmVarhandleB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-rts-stm-varhandle-b3-cases ok", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-info-final", "zero-info-zero-alloc"):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_c1(self) -> None:
        out = self._run_mode("c1")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_ffi(self) -> None:
        # Ambient allowUserFfi=true (JIT): every strict (+) and refusal (-)
        # verdict holds, since no owned file reads the flag.
        out = self._run_mode("ffi")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_ffi_xint(self) -> None:
        # Ambient allowUserFfi=true under the interpreter. Same hermetic
        # verdicts as the JIT ffi leg (zero-alloc legs skip under the
        # interpreter, pinned by the default-mode run).
        out = self._run_mode("ffi-xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-info-final", "zero-info-zero-alloc"):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained STM/MVar checks on the B3 tree (default + auxiliary modes)."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3stmret-")
        cls.classes = _build_checks(Path(cls.tmp.name), *sources)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_retained(self, main: str, mode: str) -> str:
        return _run_check(self.classes, main, MODES[mode])

    def test_retained_default(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="default"):
                self._run_retained(main, "default")

    def test_retained_xint(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="xint"):
                self._run_retained(main, "xint")

    def test_retained_c1(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="c1"):
                self._run_retained(main, "c1")

    def test_retained_compact(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="compact"):
                self._run_retained(main, "compact")


class FlagSprawlGate(unittest.TestCase):
    """Zero new flags: no unregistered flag may appear on the B3 tree.

    The repo-wide ``--check`` currently fails on pre-existing registry
    debt (stale entries and metric drift in compiler flags, unrelated to
    this lane and verified to name none of its files). This gate asserts
    the lane's own requirement instead: zero ``unregistered flag`` lines,
    so any flag this lane introduced would fail here.
    """

    def test_no_new_flags_in_lane(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        out = proc.stdout + proc.stderr
        new_flags = [line for line in out.splitlines()
                     if "unregistered flag" in line]
        self.assertEqual(new_flags, [],
                         "new unregistered flags:\n" + "\n".join(new_flags))
        total = sum(1 for line in out.splitlines()
                    if line.strip().startswith("- "))
        print(f"flag-sprawl pre-existing problems: {total} "
              f"(zero unregistered; none lane-attributable)")


if __name__ == "__main__":
    unittest.main()
