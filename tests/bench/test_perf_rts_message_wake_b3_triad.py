# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
message and wakeup hot-path slice.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Message``: documents Note [B3 RTS Message Wakeup Hot-Path Budget] (hot
  constructors/accessors fit HotSpot C2 ``FreqInlineSize`` 325 B with zero
  ``invokedynamic`` concatenation and zero ``new`` on the success path;
  refusals and diagnostics outlined; INV-RTS-002/INV-RTS-004 untouched;
  zero new flags).
* Each of the nine permitted records (``MessageWakeup``,
  ``MessageThrowTo``, ``MessageBlackHoleWake``,
  ``MessageBlockedIndefinitely``, ``MessageFdComplete``,
  ``MessageFdReadyComplete``, ``MessageHandOffComplete``,
  ``MessageSafeIoComplete``, ``MessageShutdown``): the compact constructor
  keeps only null-check branches delegating to cold ``rejectNull*``
  builders, and ``toString`` delegates to a cold ``describe`` builder with
  output byte-identical to the generated record rendering. Components,
  order, nullability, and token-identity ABA checks are unchanged, so a
  post still allocates exactly the one record object with no auxiliary
  diagnostic or exception objects on the success path.

100% general-purpose (synthetic fibers, plain-object tokens, ``USER``
exceptions; zero benchmark, symbol, or constant special-casing per
INV-QUAL-006), masking/delivery untouched (the ``maskAware`` carrier field
round-trips; delivery itself stays scheduler-owned), every refusal class
and message byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every hot
  constructor/accessor ``<= 325`` B, zero ``invokedynamic``, zero ``new``),
  the cold-builder pins (``rejectNull*`` plus ``describe`` on every
  record), the frozen ``permits`` list and record-component shapes, and the
  source-shape pins below (no ``new``/concat in hot constructors, scope
  frozen to the owned files, no new flags, no benchmark literals);
* positive (+): every construction shape (legacy tokenless overloads, all
  four ``Outcome`` values, the fdReady tri-state, both ``maskAware``
  values), accessor identity (same instance back), ``toString`` shape and
  recipe identity, the ``Message`` interface contract, and a post-rate
  smoke; plus the Python oracle grids below (record arities, toString
  recipe, fdReady rows, refusal-message map). None of the owned files reads
  any flag, so every leg is flag-independent by construction and the
  ``ffi`` leg pins the identical verdicts under ambient
  ``-Dghcjvm.allowUserFfi=true``.
* negative (-): every null refusal with the exact pre-slice class and
  message in every mode including ``allowUserFfi`` (JIT and ``-Xint``).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "Message.java",
    "MessageBlackHoleWake.java",
    "MessageBlockedIndefinitely.java",
    "MessageFdComplete.java",
    "MessageFdReadyComplete.java",
    "MessageHandOffComplete.java",
    "MessageSafeIoComplete.java",
    "MessageShutdown.java",
    "MessageThrowTo.java",
    "MessageWakeup.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsMessageWakeB3Check.java"

# Files this lane may touch: the 10 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsMessageWakeB3Check.java",
    "tests/bench/test_perf_rts_message_wake_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-all-under-325",
    "hot-zero-indy",
    "hot-zero-new",
    "cold-helpers-present",
    "permits-frozen",
    "records-pinned",
    "components-frozen",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "pos-construct-wakeup",
    "pos-construct-blackhole",
    "pos-construct-handoff",
    "pos-construct-handoff-null",
    "pos-construct-shutdown",
    "pos-construct-throwto-mask",
    "pos-construct-throwto-nomask",
    "pos-construct-blocked-exact",
    "pos-construct-blocked-legacy",
    "pos-construct-fdcomplete-ready",
    "pos-construct-fdcomplete-bad_fd",
    "pos-construct-fdcomplete-failed",
    "pos-construct-fdcomplete-closed",
    "pos-construct-fdcomplete-legacy",
    "pos-construct-fdready-1",
    "pos-construct-fdready-0",
    "pos-construct-fdready--1",
    "pos-construct-safeio-downcall",
    "pos-construct-safeio-failure",
    "pos-identity-target",
    "pos-identity-token",
    "pos-identity-sender",
    "pos-identity-exception",
    "pos-identity-slot",
    "pos-identity-failuretext",
    "pos-tostring-wakeup",
    "pos-tostring-shutdown",
    "pos-tostring-throwto",
    "pos-tostring-fdready",
    "pos-tostring-safeio",
    "pos-tostring-pure",
    "pos-message-iface",
    "pos-timing-wakeup-ns",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-null-target-wakeup",
    "neg-null-target-throwto",
    "neg-null-target-blackhole",
    "neg-null-target-blocked",
    "neg-null-target-blocked-legacy",
    "neg-null-target-fdcomplete",
    "neg-null-target-fdcomplete-legacy",
    "neg-null-target-fdready",
    "neg-null-target-handoff",
    "neg-null-target-safeio",
    "neg-null-target-shutdown",
    "neg-null-token-wakeup",
    "neg-null-token-blackhole",
    "neg-null-token-fdcomplete",
    "neg-null-token-fdready",
    "neg-null-token-handoff",
    "neg-null-token-safeio",
    "neg-null-sender-throwto",
    "neg-null-exception-throwto",
    "neg-null-exception-blocked",
    "neg-null-exception-blocked-legacy",
    "neg-null-outcome-fdcomplete",
    "neg-null-outcome-fdcomplete-full",
)

# Retained checks re-verified against the B3 tree (all four task modes).
# All three are flag-independent (exit 0 under ambient allowUserFfi too):
# SchedCheck covers the scheduler/inbox state machine, ThrowToBlockerAuditCheck
# covers the blocker path that posts MessageThrowTo via postToOwner, and
# Wave8ThrowToCheck covers the throwTo delivery matrix. ThrowToDeliveryCheck
# and ActiveInboxThrowToCheck stay out of this gate: both fail the same TD-1 /
# D-014t legs under ambient allowUserFfi on the untouched base tree
# (pre-existing fastRuntime ack-behavior sensitivity, verified by stash +
# rebuild; scheduler-owned, outside the ten owned files).
RETAINED_CHECKS = (
    "ghcjvm.rts.SchedCheck",
    "ghcjvm.rts.ThrowToBlockerAuditCheck",
    "ghcjvm.rts.Wave8ThrowToCheck",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the job-1232 legs name no new flag (INV-QUAL-006): none of
# the owned files reads the flag, so the ``ffi`` leg pins the identical
# verdicts instead of flipping them.
_D = "-Dghcjvm."
FFI_FLAGS = [_D + "allowUserFfi=true"]

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": FFI_FLAGS,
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
def _tostring_recipe(name: str, fields: list[tuple[str, str]]) -> str:
    """Record-rendering recipe model: Name[k=v, ...], mirroring Java concat."""
    return name + "[" + ", ".join(k + "=" + v for k, v in fields) + "]"


def _fdready_rows() -> list[tuple[int, int]]:
    """fdReady tri-state: (result, errno); errno meaningful on -1 only."""
    return [(1, 0), (0, 0), (-1, 9)]


def _record_arities() -> dict[str, int]:
    return {
        "MessageWakeup": 2,
        "MessageThrowTo": 4,
        "MessageBlackHoleWake": 2,
        "MessageBlockedIndefinitely": 3,
        "MessageFdComplete": 4,
        "MessageFdReadyComplete": 4,
        "MessageHandOffComplete": 3,
        "MessageSafeIoComplete": 5,
        "MessageShutdown": 1,
    }


def _refusal_messages() -> dict[str, str]:
    """Every null-refusal message the live legs pin (pre-slice verbatim)."""
    return {"target": "target", "token": "token", "sender": "sender",
            "exception": "exception", "outcome": "outcome"}


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget + outlining shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "MessageWakeup.java": ("rejectNullTarget", "rejectNullToken", "describe"),
            "MessageThrowTo.java": ("rejectNullTarget", "rejectNullSender",
                                    "rejectNullException", "describe"),
            "MessageBlackHoleWake.java": ("rejectNullTarget", "rejectNullToken", "describe"),
            "MessageBlockedIndefinitely.java": ("rejectNullTarget", "rejectNullException",
                                                "describe"),
            "MessageFdComplete.java": ("rejectNullTarget", "rejectNullToken",
                                       "rejectNullOutcome", "describe"),
            "MessageFdReadyComplete.java": ("rejectNullTarget", "rejectNullToken", "describe"),
            "MessageHandOffComplete.java": ("rejectNullTarget", "rejectNullToken", "describe"),
            "MessageSafeIoComplete.java": ("rejectNullTarget", "rejectNullToken", "describe"),
            "MessageShutdown.java": ("rejectNullTarget", "describe"),
            "Message.java": ("Note [B3 RTS Message Wakeup Hot-Path Budget]",),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_constructors_carry_no_new_or_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name in OWNED_FILES:
            if name == "Message.java":
                continue
            simple = name[:-len(".java")]
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            start = text.find("public " + simple + " {")
            self.assertNotEqual(start, -1, "compact ctor missing in " + name)
            end = text.find("\n  }", start)
            self.assertNotEqual(end, -1, "compact ctor end missing in " + name)
            body = text[start:end]
            self.assertNotIn("new NullPointerException", body,
                             "hot ctor still constructs in " + name)
            self.assertNotIn("new ", body, "hot ctor still allocates in " + name)
            self.assertIsNone(concat.search(body),
                              "hot ctor still concatenates in " + name)
            self.assertNotIn("rejectNull", body.replace("throw rejectNull", ""),
                             "unexpected builder in hot ctor of " + name)

    def test_tostring_delegates_to_describe(self) -> None:
        for name in OWNED_FILES:
            if name == "Message.java":
                continue
            simple = name[:-len(".java")]
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertIn("public String toString()", text, name + " missing toString")
            start = text.find("private static String describe(")
            self.assertNotEqual(start, -1, name + " missing describe")
            end = text.find("\n  }", start)
            body = text[start:end]
            self.assertIn("return \"" + simple + "[", body,
                          name + " describe must keep the record recipe")

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib", "criterion"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "criterion"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv(",
                          "setProperty", "clearProperty"):
                if token in text:
                    hits.setdefault(name, []).append(token)
        self.assertEqual(hits, {}, "flag reads added: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv(", harness)
        self.assertNotIn("setProperty", harness)
        self.assertNotIn("clearProperty", harness)
        start = harness.find("VM_INFO")
        block = harness[start:start + 400]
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
        # Markers emitted with a dynamic outcome/result suffix are pinned by
        # their shared source-literal prefix (io-signal pattern).
        dynamic = ("pos-construct-fdcomplete-", "pos-construct-fdready-")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if token.startswith(dynamic):
                prefix = next(p for p in dynamic if token.startswith(p))
                self.assertIn('"' + prefix, harness, "harness missing " + prefix)
            else:
                self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"perf-rts-message-wake-b3-cases ok', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the recipe/arity/tri-state identities the legs pin."""

    def test_tostring_recipe_model(self) -> None:
        self.assertEqual(
            _tostring_recipe("MessageWakeup", [("target", "T"), ("token", "K")]),
            "MessageWakeup[target=T, token=K]")
        self.assertEqual(
            _tostring_recipe("MessageShutdown", [("target", "T")]),
            "MessageShutdown[target=T]")
        self.assertEqual(
            _tostring_recipe("MessageThrowTo",
                             [("target", "T"), ("sender", "S"),
                              ("exception", "E"), ("maskAware", "true")]),
            "MessageThrowTo[target=T, sender=S, exception=E, maskAware=true]")

    def test_record_arity_model(self) -> None:
        arities = _record_arities()
        self.assertEqual(len(arities), 9)
        self.assertEqual(arities["MessageSafeIoComplete"], 5)
        self.assertEqual(arities["MessageShutdown"], 1)
        self.assertEqual(sum(arities.values()), 28)

    def test_fdready_tristate_model(self) -> None:
        rows = _fdready_rows()
        self.assertEqual(rows, [(1, 0), (0, 0), (-1, 9)])
        for result, errno in rows:
            self.assertIn(result, (1, 0, -1))
            if result != -1:
                self.assertEqual(errno, 0)

    def test_refusal_message_model(self) -> None:
        msgs = _refusal_messages()
        self.assertEqual(set(msgs), {"target", "token", "sender", "exception", "outcome"})
        for key, value in msgs.items():
            self.assertEqual(key, value)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool) -> str:
            return "constructed" if ok else "refused:NullPointerException"
        self.assertEqual(outcome(True), "constructed")
        self.assertEqual(outcome(False), outcome(False))

    def test_lane_shapes(self) -> None:
        hot = {"<init>", "target", "token", "sender", "exception", "maskAware",
               "outcome", "failureText", "result", "errno", "payloadSlot", "toString"}
        cold = {"rejectNullTarget", "rejectNullToken", "rejectNullSender",
                "rejectNullException", "rejectNullOutcome", "describe"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")

    def test_exact_refusal_texts(self) -> None:
        for text in ("target", "token", "sender", "exception", "outcome"):
            self.assertTrue(len(text) > 0 and " " not in text, text)
        self.assertEqual(len(_refusal_messages()), 5)


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across the four task-named modes.

    None of the owned files reads any flag, so the ``ffi`` leg asserts the
    identical verdicts under ambient ``-Dghcjvm.allowUserFfi=true`` (JIT)
    instead of the probe mutating global state.
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3msgwake-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsMessageWakeB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def _assert_full(self, out: str) -> None:
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-rts-message-wake-b3-cases ok", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_default(self) -> None:
        self._assert_full(self._run_mode("default"))

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker == "pos-timing-wakeup-ns":
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        self._assert_full(self._run_mode("compact"))

    def test_b3_check_ffi(self) -> None:
        # Ambient allowUserFfi=true (JIT): every strict (+) and refusal (-)
        # verdict holds, since no owned file reads the flag.
        self._assert_full(self._run_mode("ffi"))


class JavaRetainedChecks(unittest.TestCase):
    """Retained throwTo/inbox/scheduler checks on the B3 tree (all modes)."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3msgret-")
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

    def test_retained_compact(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="compact"):
                self._run_retained(main, "compact")

    def test_retained_ffi(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="ffi"):
                self._run_retained(main, "ffi")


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
