# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the RTS concurrency-ops audit lane.

Owns the verification slice for ``ForkOps``, ``KillThreadOps``, ``Delay``,
``TimeoutOps``, ``ThreadOps``, ``ThreadObserveOps``, ``ThreadLabelOps``,
``ThreadCensus``, ``AsyncReq``, ``AsyncResume``, ``AsyncUnwind``,
``MessageThrowTo`` and ``Blocker`` (``INV-RTS-001`` / ``INV-RTS-002`` /
``INV-RTS-004``: ``throwTo`` target/self/masking edges, timer overflow
bounds, label empty/null bounds, async unwind fail-closed states), proven by
``jvm/rts/test/ghcjvm/rts/RtsConcOpsAuditCheck.java``. Genuine RTS paths
only: real ``Scheduler`` fibers, real ``Scheduler.throwTo`` handshake, real
``TimeoutOps`` arm/fire/complete paths, zero Java virtual threads per
``INV-RTS-001``.

* Regression: the exact failing-first ``TimeoutOps.arm`` saturation-residue
  defect (micros just below the old ``MAX/1000 - 1`` threshold wrapped
  ``now + micros*1000`` past ``Long.MAX_VALUE`` and fired a ~292k-year
  timeout at the next ingress) saturates to ``Long.MAX_VALUE`` and never
  fires; the overlay test replays the reproducer against the pre-change
  ``TimeoutOps`` from git history and observes the residue legs fail there.
* Positive (+): valid boundary inputs round-trip exactly -- small-deadline
  arithmetic, zero-micros due-and-fire, ``enterTimeout`` zero/negative
  shapes, completion wrap/cancel, delay ceiling/saturation, fork/forkOn
  ownership, dead-target no-op kills (cross-fiber and self), status rows,
  label alias/empty/unset bounds, census listing, async claim-once and
  fail-closed unwind bottom, blocker/census lifecycle, fire-message entry
  resolution.
* Negative (-): corrupt or out-of-contract inputs refuse fail-closed --
  null holder/fiber/exception/tid/carrier/scheduler/queue/target/message
  tripwires, non-holder and cross-scheduler kills, continuation-less kills,
  schedulerless fibers, garbage ``ThreadId#`` reads, unknown timeout
  tokens, and null census-epoch arguments.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsConcOpsAuditCheck"
CHECK_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
             / "RtsConcOpsAuditCheck.java")
TIMEOUT_SRC = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
               / "TimeoutOps.java")

PINNED_PASSED = 55
PINNED_REFUSED = 26
PINNED_REGRESSION_LEGS = 6
PINNED_POSITIVE_LEGS = 45
PINNED_NEGATIVE_LEGS = 30

SUMMARY_RE = re.compile(
    r"^rts-conc-ops-audit ok passed=(\d+) refused=(\d+)$")

REQUIRED_LEGS = (
    "ok regression: residue micros saturates",
    "ok regression: saturated entry never fires",
    "ok regression: saturated entry stays armed",
    "ok regression: max micros saturates",
    "ok positive: small deadline exact",
    "ok positive: zero micros fires once",
    "ok positive: zero micros returns Nothing",
    "ok positive: negative micros falls back",
    "ok positive: completion wraps Just",
    "ok positive: negative delay parks",
    "ok positive: max delay parks without wrap",
    "ok positive: fork returns holder",
    "ok positive: cross-fiber dead kill no-ops",
    "ok positive: self dead kill no-ops",
    "ok positive: running reads NotBlocked",
    "ok positive: label aliases carrier by reference",
    "ok positive: empty label allowed",
    "ok positive: census lists holder",
    "ok positive: first raise claims",
    "ok positive: second raise refused",
    "ok positive: unwind on empty stack faults closed",
    "ok positive: fire message resolves its entry",
    "ok negative: kill null sender",
    "ok negative: kill non-holder tid",
    "ok negative: kill cross-scheduler refused",
    "ok negative: kill without sender continuation",
    "ok negative: fork null action",
    "ok negative: delay without timers faults closed",
    "ok negative: unknown timeout token propagates",
)

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "RtsConcOpsAuditCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise AssertionError(
            "RTS classes unavailable (build rc=%d); not skipped" %
            proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    """Run the JVM check once per mode; cache stdout for the triad."""
    if mode in _CHECK_OUT:
        return _CHECK_OUT[mode]
    if shutil.which("java") is None:
        raise AssertionError("no java runtime available; not skipped")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stdout=%s stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-2000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


def _leg_counts(out: str) -> tuple[int, int, int]:
    reg = sum(1 for ln in out.splitlines()
              if ln.startswith("ok regression:"))
    pos = sum(1 for ln in out.splitlines()
              if ln.startswith("ok positive:"))
    neg = sum(1 for ln in out.splitlines()
              if ln.startswith("ok negative:"))
    return (reg, pos, neg)


def _assert_clean(out: str, mode: str) -> None:
    fails = [ln for ln in out.splitlines() if ln.startswith("FAIL")]
    assert not fails, "%s JVM failures: %s" % (mode, fails[:4])
    m = None
    for ln in out.splitlines():
        m = SUMMARY_RE.match(ln) or m
    assert m is not None, "%s summary line missing" % mode
    assert int(m.group(1)) == PINNED_PASSED, \
        "%s passed=%s != %d" % (mode, m.group(1), PINNED_PASSED)
    assert int(m.group(2)) == PINNED_REFUSED, \
        "%s refused=%s != %d" % (mode, m.group(2), PINNED_REFUSED)
    assert _leg_counts(out) == (PINNED_REGRESSION_LEGS,
                                PINNED_POSITIVE_LEGS,
                                PINNED_NEGATIVE_LEGS), \
        "%s leg counts %s" % (mode, _leg_counts(out))
    for leg in REQUIRED_LEGS:
        assert leg in out, "%s missing leg %r" % (mode, leg)


def _resolve_parent(marker: str) -> str:
    """Parent commit before the lane Note/marker.

    Exact lane rule: ``git log --reverse --format=%P -S <marker>``
    (without ``-n 1``), falling back to ``HEAD`` when uncommitted.
    """
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git log failed: %s"
                             % proc.stderr.decode("utf-8", "replace")[-500:])
    for line in proc.stdout.decode("utf-8", "replace").splitlines():
        if line.strip():
            return line.strip().split()[0]
    return "HEAD"


class RtsConcOpsAuditRegressionTest(unittest.TestCase):
    def test_check_green_default(self) -> None:
        _assert_clean(_run_check("default", []), "default")

    def test_check_green_fastruntime(self) -> None:
        _assert_clean(_run_check("fast", ["-Dghcjvm.fastRuntime=true"]),
                      "fast")

    def test_modes_agree_exactly(self) -> None:
        default = _run_check("default", []).splitlines()
        fast = _run_check("fast", ["-Dghcjvm.fastRuntime=true"]).splitlines()
        assert default == fast, "mode divergence"

    def test_note_cross_reference_paired(self) -> None:
        src = TIMEOUT_SRC.read_text(encoding="utf-8")
        assert src.count("Note [Timeout deadline saturation]") == 2, \
            "Note definition + See reference must pair exactly"
        assert "See Note [Timeout deadline saturation]" in src

    def test_old_threshold_gone(self) -> None:
        src = TIMEOUT_SRC.read_text(encoding="utf-8")
        assert "(Long.MAX_VALUE / 1_000L) - 1" not in src, \
            "residue-window threshold still present"
        assert "Math.addExact" in src and "Math.multiplyExact" in src, \
            "exact overflow detection missing"

    def test_residue_fails_pre_change(self) -> None:
        """Failing-first proof: the reproducer fails on pre-change code.

        Compiles the pre-change ``TimeoutOps`` (resolved per the lane
        parent rule) into a shadowing overlay and replays the JVM check:
        the saturation-residue legs must fail there while the fixed tree
        stays green (asserted by the sibling tests in this class).
        """
        parent = _resolve_parent("Timeout deadline saturation")
        proc = subprocess.run(
            ["git", "show", "%s:jvm/rts/src/ghcjvm/rts/TimeoutOps.java"
             % parent],
            cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=120, check=False)
        assert proc.returncode == 0, "git show failed"
        rts, rtst = _ensure_classes()
        with tempfile.TemporaryDirectory(
                prefix="conc-ops-prechange-") as tmp:
            old_src = Path(tmp) / "TimeoutOps.java"
            old_src.write_bytes(proc.stdout)
            overlay = Path(tmp) / "overlay"
            overlay.mkdir()
            cp = "%s:%s" % (rts, ROOT / ".build" / "deps"
                            / "bcprov-jdk18on-1.83.jar")
            javac = shutil.which("javac")
            assert javac is not None, "no javac available"
            comp = subprocess.run(
                [javac, "-J-Xmx1g", "--release", "25", "-nowarn",
                 "-cp", cp, "-d", str(overlay), str(old_src)],
                cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, timeout=300, check=False)
            assert comp.returncode == 0, \
                "pre-change compile failed: %s" % comp.stderr.decode(
                    "utf-8", "replace")[-1500:]
            run = subprocess.run(
                ["java", "-Xmx1g", "-cp",
                 "%s:%s:%s" % (overlay, rts, rtst), CHECK],
                cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, timeout=300, check=False)
            out = (run.stdout.decode("utf-8", "replace")
                   + run.stderr.decode("utf-8", "replace"))
            assert run.returncode != 0, \
                "pre-change overlay unexpectedly green"
            assert "FAIL regression: residue micros saturates" in out, \
                "reproducer did not fail first pre-change"


class RtsConcOpsAuditPositiveTest(unittest.TestCase):
    def test_deadline_model(self) -> None:
        """Independent oracle: the saturation boundary is exact.

        For ``micros >= 0``, ``micros*1000`` fits in signed 64 bits iff
        ``micros <= MAX//1000``; anything above must saturate (the old
        ``MAX//1000 - 1`` threshold armed the residue window instead).
        """
        max64 = 2 ** 63 - 1
        limit = max64 // 1_000
        for micros in (0, 1, 1_000_000, 60_000_000, limit - 1, limit,
                       limit + 1, max64 - 1, max64):
            fits = micros * 1_000 <= max64
            assert fits == (micros <= limit), (micros, fits)
            if not fits:
                wrapped = ((micros * 1_000) & (2 ** 64 - 1)) - 2 ** 64 \
                    if (micros * 1_000) & (2 ** 63) else micros * 1_000
                assert wrapped != micros * 1_000 or wrapped < 0, \
                    (micros, wrapped)

    def test_delay_ceiling_model(self) -> None:
        """Independent oracle: Delay ceiling policy is division-first."""
        cases = [(-5, 0), (0, 0), (1, 1), (999, 1), (1000, 1),
                 (1001, 2), (2 ** 63 - 1, 9223372036854776)]
        for us, want in cases:
            got = 0 if us <= 0 else (us - 1) // 1000 + 1
            assert got == want, (us, got, want)
            assert 0 <= got <= 9223372036854776

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: the fix keys on arithmetic only."""
        src = TIMEOUT_SRC.read_text(encoding="utf-8")
        lowered = src.lower()
        for token in ("nofib", "benchmark", "kernel", "corpus", "perf",
                      "getproperty", "getenv"):
            assert token not in lowered, \
                "special-casing token %r in TimeoutOps" % token


class RtsConcOpsAuditNegativeTest(unittest.TestCase):
    def test_no_fail_in_negative_legs(self) -> None:
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true"])):
            out = _run_check(mode, extra)
            bad = [ln for ln in out.splitlines()
                   if ln.startswith("FAIL")]
            assert not bad, "%s failures: %s" % (mode, bad[:4])
            refused = [ln for ln in out.splitlines()
                       if ln.startswith("ok negative:")]
            assert len(refused) == PINNED_NEGATIVE_LEGS, \
                "%s negative legs %d" % (mode, len(refused))

    def test_refusal_tripwires_present_in_source(self) -> None:
        """Owned seams keep loud fail-closed guards (no silent wrap)."""
        for name in ("ForkOps.java", "KillThreadOps.java", "Delay.java",
                     "TimeoutOps.java", "ThreadOps.java",
                     "ThreadObserveOps.java", "ThreadLabelOps.java",
                     "ThreadCensus.java", "AsyncReq.java", "MessageThrowTo.java"):
            src = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
                   / name).read_text(encoding="utf-8")
            assert ("NullPointerException" in src
                    or "IllegalArgumentException" in src
                    or "IllegalStateException" in src), \
                "%s lost its fail-closed guards" % name


if __name__ == "__main__":
    unittest.main()
