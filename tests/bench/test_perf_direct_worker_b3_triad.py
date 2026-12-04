# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf-direct-worker-b3: tight recursive and
scalar direct-worker lowering.

Target: representatives of the real pure loops (``ack``-style nested
non-tail multi-argument recursion, ``gcd``-style unsigned-guarded WORD
loops, ``collatz``/``digits``-style nested variable-headed case
dispatch with total constant division, ``Word64`` accumulator loops,
``Double`` accumulator loops, 4-argument arithmetic rotation loops,
sequential-guard nested joins, ``ByteArray``/``Addr`` primop worker
loops) stay well under the C2 ``FreqInlineSize`` (325-element) budget
in both scalar lowerings.

The general-purpose mechanism (no workload names, symbols, arities, or
constants shape the compiler, and no new flags exist) tightens the
three redundant materializations left in scalar worker emission (see
Note [Tight scalar worker materialization] in both lowerings):

* staged parallel copies in ``$pureRec`` self-tail loop-backs: only a
  source whose local a write-back overwrites rides a staging
  temporary; disjoint locals and literals move directly,
* inline unsigned-compare bias on the operand stack (no staging
  locals for the biased operands),
* scrutinee-local reuse in word cases: a case over a bare variable
  already resident in an agreeing-lane local dispatches from that
  local instead of spilling a fresh copy.

INV-QUAL-007 triad mapping:

* regression: the Note contract plus its ``See Note`` anchors in both
  lowerings, the preserved guard entry points, and the pre-change
  absence of the marker and the new helpers (``git log -S``; falls
  back to ``HEAD`` while uncommitted). The worker size budgets the
  Java check prints (every engaged worker within the C2 325-element
  inline budget and below its pre-change elements/locals) pin the
  compaction.
* positive (+): the committed ``PerfDirectWorkerB3Check`` compiles
  15 general shapes through the real pipeline, verifies them
  (``Loader.check`` + resolver-mapped ``ClassFile.verify``; launched
  with ``-Xverify:all``), and runs each to DONE with byte-identical
  results to independent plain-Java oracles: multi-arg scalar loops
  (``Int64``/``Word64``/``Double``), self/mutually-recursive direct
  calls, nested join cases, ``ByteArray``/``Addr`` primop workers. The
  neighboring checks (``PerfTakRfibB2Check``, ``GcdMediumJoinCheck``,
  ``Wave34AVCountedArithDirectCheck``) stay green under
  ``-Xverify:all`` (``JvmDirectLoopBranchFoldCheck`` is red at HEAD
  and reported as a pre-existing blocker, not asserted).
* negative (-): malformed JSTG worker shapes, arity mismatches,
  invalid rep kinds, and fuel/bounds violations refuse fail-closed:
  oversized and bad-lane recursions decline every worker with exact
  eager results, zero-arg spins gain no worker, arity mismatches emit
  no worker and fault deterministically instead of completing, and
  depth-exhausted recursion bounces with no ``StackOverflowError``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PURE_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
DIRECT_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
LOWERINGS = (PURE_LOWERING, DIRECT_LOWERING)
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfDirectWorkerB3Check.java"

MARKER = "Tight scalar worker materialization"

# Files this slice must never shape (task constraint: only the two
# lowerings plus the two new triad files are owned).
UNTOUCHED = (
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayAtomicFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/JstgOpt.java",
    "jvm/compiler/src/ghcjvm/compiler/Scheduler.java",
)

# Neighboring checks that must stay green under -Xverify:all.
# NOTE: ghcjvm.compiler.JvmDirectLoopBranchFoldCheck is red at HEAD
# ("REGRESSION lane workers exist: workers=0", reproducible with
# pristine lowerings via git stash), so it is reported as a
# pre-existing blocker rather than asserted green here.
NEIGHBORS = (
    "ghcjvm.compiler.PerfTakRfibB2Check",
    "ghcjvm.compiler.GcdMediumJoinCheck",
    "ghcjvm.compiler.Wave34AVCountedArithDirectCheck",
)

# Workload/shape tokens that must never grow inside the covered
# compiler code (INV-QUAL-006). Counts are compared against the
# pre-change parent, so pre-existing substrings stay allowed but no new
# special-casing can land. Comments are stripped before scanning.
FORBIDDEN_TOKENS = (
    "tak",
    "rfib",
    "ack",
    "gcd",
    "primes",
    "digits",
    "collatz",
    "nqueens",
    "nofib",
    "benchmark",
    "spectral",
    "sieve",
    "bernoulli",
    "higher-order-pap",
    "higher_order_pap",
    "word-bitops",
    "bignum",
    "thunk-rbtree",
)

# ``ghcjvm.codegen.`` flag namespace pinned by set difference (task: zero
# new flags). The full flag literals live only in the pre/post sources
# being compared, never here, so this pin adds no audit test_refs.
CODEGEN_FLAG_RE = r'"(ghcjvm\.codegen\.[A-Za-z0-9_]+)"'

# Java-check legs the committed check must print.
POSITIVE_MARKERS = (
    "p0: ack(2,4) is exact",
    "p0: ack(3,3) matches the oracle",
    "p0: wsum is exact",
    "p0: col(6) is exact",
    "p0: col(27) matches the oracle",
    "p0: digits is exact",
    "p0: w64 is exact",
    "p0: ploop is exact",
    "p0: pwsum is exact",
    "p0: pcol is exact",
    "p0: pdsum is exact",
    "p0: q4 is exact",
    "p0: gcd(1071,462) is exact",
    "p0: gcd(0,5) is exact",
    "p0: s8 is exact",
    "p0: sa is exact",
    "p0: fjoin is exact (55+100)",
)

NEGATIVE_MARKERS = (
    "p0: arity mismatch emits no worker",
    "p0: arity mismatch never completes",
    "p0: arity mismatch faults cleanly",
    "p0: 7-argument recursion declines $pureRec",
    "p0: 7-argument recursion declines $jvmDirect",
    "p0: declined 7-argument run is exact",
    "p0: double-lane recursion declines $jvmDirect",
    "p0: declined double-lane run is exact",
    "p0: zero-arg spin never gets a $jvmDirect worker",
    "p0: zero-arg spin never gets a $pureRec worker",
    "p0: deep recursion never overflows",
    "p0: deep(20000) is exact",
    "p0: deep bounce leaves no direct depth",
)

VERIFY_MARKERS = (
    "passes Loader.check",
    "passes ClassFile.verify",
)

# (name, elements cap, locals cap): caps sit strictly below the
# pre-change sizes recorded on the unmodified lowerings, so each pins
# the B3 compaction instead of merely the C2 budget (which the Java
# check itself asserts for every engaged worker).
SIZE_BUDGETS = (
    ("ploop-purerec", 225, 35),
    ("pwsum-purerec", 160, 28),
    ("pcol-purerec", 265, 40),
    ("pdsum-purerec", 140, 21),
    ("col-jvmdirect", 184, 27),
    ("gcd-jvmdirect", 106, 19),
    ("digits-jvmdirect", 112, 22),
    ("q4-jvmdirect", 102, 24),
    ("s8-jvmdirect", 118, 23),
    ("sa-jvmdirect", 121, 23),
)

JAVA_TIMEOUT = 600


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\\*.*?\\*/", "", no_line, flags=re.S)


def _git(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", *args], cwd=str(ROOT),
                          capture_output=True, text=True, timeout=60)


def _pre_change_text(rel: str) -> str:
    """Content of ``rel`` before this slice landed.

    Resolves the parent of the marker's introducing commit (robust across
    later landings); falls back to ``HEAD`` while the marker is still
    uncommitted. Never compares strictly against bare ``HEAD:``.
    """
    log = _git("log", "--reverse", "--format=%H", "-S",
               f"Note [{MARKER}]", "--", rel)
    commits = log.stdout.split() if log.returncode == 0 else []
    if commits:
        parent = _git("rev-parse", f"{commits[0]}^")
        rev = parent.stdout.strip()
        assert parent.returncode == 0 and rev, "no parent for intro commit"
        show = _git("show", f"{rev}:{rel}")
        assert show.returncode == 0, f"cannot show pre-change {rel}"
        return show.stdout
    head = _git("show", f"HEAD:{rel}")
    assert head.returncode == 0, f"cannot show HEAD:{rel}"
    return head.stdout


def _token_counts(source: str) -> dict[str, int]:
    code = _code_without_comments(source).lower()
    return {tok: code.count(tok.lower()) for tok in FORBIDDEN_TOKENS}


def _java_candidates() -> list[str]:
    """Working javas, preferring PATH then the pinned nix JDKs."""
    out: list[str] = []
    found = shutil.which("java")
    if found is not None:
        out.append(found)
    for cand in (
        "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java",
        "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java",
    ):
        if Path(cand).is_file():
            out.append(cand)
    seen: list[str] = []
    for c in out:
        if c not in seen:
            seen.append(c)
    return [c for c in seen if _java_runs(c)]


def _java_runs(cand: str) -> bool:
    try:
        proc = subprocess.run([cand, "-version"], capture_output=True,
                              timeout=60)
    except OSError:
        return False
    return proc.returncode == 0


def _built_cp() -> str | None:
    parts = [ROOT / ".build" / "jvm" / m for m in ("rts", "compiler", "compiler-test")]
    if not all(p.is_dir() for p in parts):
        return None
    return ":".join(str(p) for p in parts)


def _run_java_class(main: str) -> subprocess.CompletedProcess:
    javas = _java_candidates()
    assert javas, "no working java on PATH or nix store"
    cp = _built_cp()
    assert cp is not None, ("built rts+compiler+compiler-test classes required "
                            "(run rts/compiler/compiler-test-build-fast first)")
    cmd = [javas[0], "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
           "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=JAVA_TIMEOUT)


def _defining_notes(text: str) -> list[str]:
    """Defining (non-``See``) occurrences of the B3 marker."""
    return [ln for ln in text.splitlines()
            if f"Note [{MARKER}]" in ln and "See Note" not in ln]


class RegressionFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (*LOWERINGS, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_note_and_anchors_present(self) -> None:
        expected_anchors = {str(PURE_LOWERING): 5, str(DIRECT_LOWERING): 2}
        for path in LOWERINGS:
            text = path.read_text(encoding="utf-8")
            self.assertEqual(len(_defining_notes(text)), 1,
                             msg=f"exactly one defining Note in {path.name}")
            anchored = sum(1 for ln in text.splitlines()
                           if f"See Note [{MARKER}]" in ln)
            self.assertGreaterEqual(anchored, expected_anchors[str(path)],
                                    msg=f"helpers anchor the Note in {path.name}")

    def test_guard_entry_points_present(self) -> None:
        expected = {
            str(PURE_LOWERING): ("needsStagingTmp", "scrutineeLocal", "fuelSpineSite",
                                 "cmpBranch", "depthProven"),
            str(DIRECT_LOWERING): ("needsStagingTmp", "scrutineeLocal", "fuelQuantum",
                                   "depthCheck", "flagPropagate"),
        }
        for path in LOWERINGS:
            text = path.read_text(encoding="utf-8")
            for token in expected[str(path)]:
                self.assertIn(token, text,
                              f"guard marker missing in {path.name}: " + token)

    def test_marker_absent_pre_change(self) -> None:
        for path in LOWERINGS:
            rel = str(path.relative_to(ROOT))
            old = _pre_change_text(rel)
            self.assertNotIn(f"Note [{MARKER}]", old,
                             msg=f"marker already pre-change in {path.name}: not a pin")
        pure_old = _pre_change_text(str(PURE_LOWERING.relative_to(ROOT)))
        self.assertNotIn("scrutineeLocal", pure_old,
                         msg="helper already pre-change in PureWorkerLowering")
        self.assertNotIn("needsStagingTmp", pure_old,
                         msg="staged copies already pre-change in PureWorkerLowering")
        direct_old = _pre_change_text(str(DIRECT_LOWERING.relative_to(ROOT)))
        self.assertNotIn("scrutineeLocal", direct_old,
                         msg="helper already pre-change in JvmDirectWorkerLowering")

    def test_no_benchmark_special_casing(self) -> None:
        for path in LOWERINGS:
            rel = str(path.relative_to(ROOT))
            old = _pre_change_text(rel)
            before, after = _token_counts(old), _token_counts(
                path.read_text(encoding="utf-8"))
            for tok in FORBIDDEN_TOKENS:
                self.assertLessEqual(
                    after[tok], before[tok],
                    msg=f"new special-casing of {tok!r} in {path.name}: "
                        f"{before[tok]} -> {after[tok]}")

    def test_no_new_flags(self) -> None:
        for path in LOWERINGS:
            rel = str(path.relative_to(ROOT))
            old = _pre_change_text(rel)
            before = set(re.findall(CODEGEN_FLAG_RE, old))
            after = set(re.findall(CODEGEN_FLAG_RE,
                                   path.read_text(encoding="utf-8")))
            self.assertLessEqual(after, before,
                                 msg=f"new codegen flags in {path.name}: {after - before}")
        found = any(
            re.search(CODEGEN_FLAG_RE, p.read_text(encoding="utf-8"))
            for p in LOWERINGS)
        self.assertTrue(found, msg="flag scan found nothing")

    def test_untouched_files_clean(self) -> None:
        for rel in UNTOUCHED:
            path = ROOT / rel
            if not path.is_file():
                continue
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(f"Note [{MARKER}]", text,
                             msg=f"slice leaks into {rel}")
            self.assertNotIn("scrutineeLocal", text,
                             msg=f"slice leaks into {rel}")
        status = _git("status", "--porcelain")
        self.assertEqual(status.returncode, 0)
        for line in status.stdout.splitlines():
            path = line[3:] if len(line) > 3 else line
            self.assertFalse(path.startswith("jvm/rts/"),
                             msg=f"unowned tree touched: {line}")
            self.assertFalse(path.startswith("benchmarks/suite/"),
                             msg=f"unowned tree touched: {line}")


class JavaTriad(unittest.TestCase):
    """The committed check: regression + positive + negative legs."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_candidates():
            raise unittest.SkipTest("no working java on PATH or nix store")
        if _built_cp() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_java_class("ghcjvm.compiler.PerfDirectWorkerB3Check")

    def test_check_passes_under_verify_all(self) -> None:
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "PerfDirectWorkerB3Check failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL p0:", proc.stdout,
                         "check refusal/failure:\n" + proc.stdout[-4000:])
        self.assertIn("perf-direct-worker-b3-checks 141", proc.stdout,
                      msg="expected 141 checks, stdout tail:\n" + proc.stdout[-2000:])

    def test_regression_legs(self) -> None:
        out = self.proc.stdout
        for marker in (
            "p0: ack worker fits the C2 inline budget",
            "p0: ack worker stays in locals budget",
            "p0: ploop-purerec worker codeElements=",
            "p0: fjoin outlined-join workers=2",
        ):
            self.assertIn(marker, out, "missing regression marker: " + marker)

    def test_worker_size_budgets(self) -> None:
        """The printed worker sizes pin the compaction structurally."""
        out = self.proc.stdout
        for name, elements, locals_ in SIZE_BUDGETS:
            m = re.search(r"p0: " + re.escape(name)
                          + r" worker codeElements=(\d+) maxLocals=(\d+)", out)
            self.assertIsNotNone(m, "missing size line: " + name)
            assert m is not None
            self.assertLessEqual(int(m.group(1)), elements,
                                 f"{name} over element budget")
            self.assertLessEqual(int(m.group(2)), locals_,
                                 f"{name} over locals budget")
            self.assertLessEqual(int(m.group(1)), 325, f"{name} over C2 budget")

    def test_positive_legs(self) -> None:
        out = self.proc.stdout
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, out, "missing positive marker: " + marker)
        for marker in VERIFY_MARKERS:
            self.assertGreaterEqual(out.count(marker), 18,
                                    "missing verify marker: " + marker)

    def test_negative_legs(self) -> None:
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


class NeighborChecks(unittest.TestCase):
    """Neighboring worker checks stay green under -Xverify:all."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_candidates():
            raise unittest.SkipTest("no working java on PATH or nix store")
        if _built_cp() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.results = {}
        for main in NEIGHBORS:
            cls.results[main] = _run_java_class(main)

    def test_neighbors_green(self) -> None:
        for main in NEIGHBORS:
            with self.subTest(main=main):
                proc = self.results[main]
                self.assertEqual(proc.returncode, 0,
                                 f"{main} failed:\n"
                                 + proc.stderr[-2000:] + "\n" + proc.stdout[-2000:])
                self.assertNotIn("FAIL", proc.stdout,
                                 f"{main} refusal/failure:\n" + proc.stdout[-2000:])


if __name__ == "__main__":
    unittest.main()
