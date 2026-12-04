# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(parity-100pct) constructor-spec B2.

General JSTG constructor specialization, forwarder call-through, and
demand thunk elision across four optimizer passes (zero
benchmark/symbol special-casing, zero new flags):

* ``ConstructorSpecializePass`` gains the ``poly`` single-default
  con-reduce (Note [Poly single-default con-reduce] /
  ``isPolyDefaultCase``): ``case (Con C args) of _ -> E`` reduces to
  ``E`` when the binder is unused, exactly like the ``alg``
  single-default shape. The old ``alg``-only gate left every ``poly``
  case untouched.
* ``DemandThunkElisionPass`` drops the demanded-spine gate for
  arm-position strict calls (Note [Arm-position strict calls]): a
  single-use thunk at a strict argument position inside one arm of a
  multi-arm case is forced locally at that arm's call site, because
  ``replaceNode`` rewrites strictly at the call node and evaluation
  still happens exactly when the taken arm reaches the call. Value
  trivial-inline is likewise admitted off-spine (values cannot
  diverge); indirections stay spine-gated.
* ``GrinPointsToEvalDevirtPass`` propagates known constructor values
  through case binders and unpacked fields (Note [Case-binder
  known-value propagation] / ``scrutineeKnownCon`` /
  ``armConsistentWith`` / ``enterBinderKnown`` / ``enterFieldAliases`` /
  ``binderKnown``): a nested ``case b of ...`` over a case binder whose
  scrutinee devirtualized to a known constructor devirtualizes too --
  the worker/wrapper unpacking and projection-forwarding direction.
  Mismatched data arms stay opaque.
* ``ForwarderCallThroughPass`` shadows non-recursive ``let`` groups
  progressively (Note [Progressive non-recursive shadowing]): an
  earlier right-hand side sees the outer scope, so multi-hop chain
  links stay collapsible across nested non-recursive lets, while
  recursive groups keep the conservative all-up-front treatment.

INV-QUAL-007 triad mapping:

* regression: the new shapes absent pre-fix (the pins above, asserted
  present post-fix and absent at the pre-change parent resolved via
  ``git log --reverse --format=%P -S <marker>``), plus the committed
  ``PerfConstructorOptB2Check`` legs that fail first without the
  corresponding pass change (three-hop chain collapse, nested-scope
  collapse, ``poly`` reduction, arm-position strict-arg elision,
  nested case-binder devirtualization).
* positive (``+``): mixed-representation constructors reduce under a
  ``poly`` case, a diverging strict-argument thunk is forced locally in
  exactly one arm with sibling arms untouched, and under-saturated
  forwarder sites (partial applications) keep the local call while
  saturated sites collapse -- every rewritten module passes
  ``Loader.check`` with byte-identical linked evaluation.
* negative (``-``): a bottom thunk at a lazy position is never
  speculatively forced, unknown (formal) scrutinees never devirtualize
  (even nested), mismatched data arms stay opaque, captured satellites
  never inline, and ``poly`` cases with used binders never reduce --
  plus the INV-QUAL-006 scan (no benchmark-id gating, no new
  ``-Dghcjvm.*`` flags; the flag-sprawl audit reports no new/unknown
  flag from this lane).

No timing assertions: this module pins the mechanism (the new rules,
intact refusals, unbroken existing legs), not wall-clock ratios. This
module never skips: an unavailable JDK or unbuilt classes fail loudly
instead of passing vacuously.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CSP = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ConstructorSpecializePass.java"
DTEP = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java"
FCTP = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ForwarderCallThroughPass.java"
GRIN = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/GrinPointsToEvalDevirtPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfConstructorOptB2Check.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (CSP, DTEP, FCTP, GRIN)
NEW_CHECKS = (CHECK,)

# Regression pins: the B2 rule shapes absent pre-fix.
REGRESSION_PINS = (
    ("Note [Poly single-default con-reduce]", CSP),
    ("isPolyDefaultCase", CSP),
    ("Note [Arm-position strict calls]", DTEP),
    ("Note [Progressive non-recursive shadowing]", FCTP),
    ("Note [Case-binder known-value propagation]", GRIN),
    ("scrutineeKnownCon", GRIN),
    ("armConsistentWith", GRIN),
    ("enterBinderKnown", GRIN),
    ("enterFieldAliases", GRIN),
    ("binderKnown", GRIN),
)

# Positive (+) legs the committed Java check must contain.
CHECK_LEGS = (
    "regressionForwarderThreeHop",
    "regressionForwarderNestedScope",
    "regressionPolyConReduce",
    "regressionStrictArgArm",
    "regressionGrinCaseBinder",
    "positiveMixedRepAndDivergentArm",
    "positivePapBypassed",
    "negativeBottomLazyStays",
    "negativeGrinUnknownAndMismatch",
    "negativeEscapedSatelliteAndUsedBinder",
    "testForNamesWired",
)

# Positive markers the Java check must print.
POSITIVE_MARKERS = (
    "ok b2: three-hop registers every chain link",
    "ok b2: three-hop collapses links and sites",
    "ok b2: three-hop retargets every site to the terminus",
    "ok b2: three-hop parity",
    "ok b2: progressive scope collapses the early rhs",
    "ok b2: progressive scope keeps the shadowed body call",
    "ok b2: poly single-default reduces",
    "ok b2: poly case disappears",
    "ok b2: poly parity",
    "ok b2: arm-position strict call rewrites",
    "ok b2: arm-position strict call drops the thunk",
    "ok b2: arm parity on both arms",
    "ok b2: grin devirtualizes outer and inner cases",
    "ok b2: grin nested scrutinee is a direct ConE",
    "ok b2: grin parity",
    "ok b2: positive mixed-rep poly reduces",
    "ok b2: positive divergent arm-position strict call rewrites",
    "ok b2: positive divergent sibling arms stay lazy",
    "ok b2: positive saturated site collapses",
    "ok b2: positive pap site keeps the local call",
    "perf-constructor-opt-b2-cases ok",
)

# Negative (-) legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ok b2: negative lazy bottom never rewrites",
    "ok b2: negative lazy bottom records nothing",
    "ok b2: negative lazy bottom returns without forcing",
    "ok b2: negative unknown outer never devirtualizes",
    "ok b2: negative mismatch arm keeps its nested call",
    "ok b2: negative matching arm still devirtualizes",
    "ok b2: negative escaped satellite never inlines",
    "ok b2: negative escaped satellite records nothing",
    "ok b2: negative used poly binder never reduces",
    "ok b2: negative used poly binder records nothing",
)

# INV-QUAL-006: benchmark ids must never shape the touched optimizer
# code (comments are stripped before scanning; only code literals count).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
    "json-parse-render",
    "higher-order-pap",
)


def _pre_change_parent(marker: str, path: Path) -> str:
    """Parent commit before ``marker`` was introduced (HEAD if uncommitted)."""
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    first = proc.stdout.strip().splitlines()
    if not first or not first[0].strip():
        return "HEAD"
    return first[0].strip().split()[0]


def _show_at(rev: str, path: Path) -> str:
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        if "not in" in proc.stderr or "does not exist" in proc.stderr:
            return ""
        raise AssertionError(f"git show {rev}:{rel} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("java not on PATH (JDK 25 required; no skips)")
    return java


def _added_lines(path: Path) -> str:
    """Added (``+``) lines of this lane's source change, minus diff headers.

    Uses the working-tree diff while the fix is uncommitted, otherwise the
    diff of the fix commit that introduced the lane's first marker.
    """
    rel = str(path.relative_to(ROOT))
    first_marker = {
        CSP: "isPolyDefaultCase",
        DTEP: "Note [Arm-position strict calls]",
        FCTP: "Note [Progressive non-recursive shadowing]",
        GRIN: "scrutineeKnownCon",
    }[path]
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H",
         "-S", first_marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    commits = [ln.strip() for ln in log.stdout.splitlines() if ln.strip()]
    if commits:
        parent = subprocess.run(
            ["git", "rev-parse", commits[0] + "^"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        if parent.returncode != 0:
            raise AssertionError("fix commit has no parent:\n" + parent.stderr[-2000:])
        diff = subprocess.run(
            ["git", "diff", parent.stdout.strip(), commits[0], "--", rel],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    else:
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", rel],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    if diff.returncode != 0:
        raise AssertionError("git diff failed:\n" + diff.stderr[-2000:])
    out = [ln[1:] for ln in diff.stdout.splitlines()
           if ln.startswith("+") and not ln.startswith("+++")]
    return "\n".join(out)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B2 rules are present (fail on the pre-fix tree)."""

    def test_subjects_present(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_pins_present_post_fix(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                rev = _pre_change_parent(marker, path)
                old = _show_at(rev, path)
                self.assertNotIn(marker, old, f"{marker} already at {rev}")

    def test_check_covers_triad_legs(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, text, "check leg missing: " + leg)


class NoBenchmarkSpecialCasing(unittest.TestCase):
    """INV-QUAL-006: no workload-gated logic in the touched lane files."""

    def test_no_forbidden_tokens_in_code(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                code = _code_without_comments(path.read_text(encoding="utf-8")).lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(token.lower(), code,
                                     "%s mentions %r outside comments" % (path.name, token))

    def test_no_new_system_properties_or_flags(self) -> None:
        # Scoped to each lane's added lines: the GRIN gate's pre-existing
        # ``System.getProperty`` kill-switch is untouched legacy surface,
        # and this lane adds no new property, environment, or flag reads.
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                code = _code_without_comments(_added_lines(path))
                self.assertNotIn("System.getProperty", code)
                self.assertNotIn("System.getenv", code)
                self.assertNotIn("-Dghcjvm", code)

    def test_no_module_or_symbol_recognition_in_added_lines(self) -> None:
        # Scoped to each lane's added lines: the files' pre-existing rules
        # already use structural accessors such as ``doc.module()``; the B2
        # rules themselves must key only on demand facts and shapes.
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                code = _code_without_comments(_added_lines(path))
                self.assertTrue(code.strip(), "added-lines window is empty: " + path.name)
                self.assertNotIn("getModule", code)
                self.assertNotIn("getName", code)
                self.assertNotIn("module()", code)
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(token.lower(), code.lower(),
                                     "added optimization special-cases %r" % token)

    def test_flag_sprawl_no_new_flags_from_this_lane(self) -> None:
        proc = subprocess.run(
            ["python3", str(FLAG_AUDIT), "--check"],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        report = proc.stdout + proc.stderr
        print(f"flag-sprawl audit exit={proc.returncode}")
        problems = [ln.strip()[2:].strip() for ln in report.splitlines()
                    if ln.strip().startswith("- ")]
        print(f"flag-sprawl problem lines: {len(problems)}")
        for line in problems:
            low = line.lower()
            self.assertFalse(low.startswith("unregistered flag"),
                             f"new flag from this lane: {line}")
            for token in ("poly-default", "arm-position", "progressive",
                          "case-binder", "binderknown", "fieldaliases",
                          "scrutineeknowncon", "ispolydefaultcase"):
                self.assertNotIn(token, low,
                                 f"audit problem touches this lane: {line}")


def _resolve_java_home() -> str:
    """JDK home: ``JAVA_HOME`` first, else the pinned nix Temurin closure."""
    home = os.environ.get("JAVA_HOME")
    if home and Path(home, "bin", "java").is_file():
        return home
    candidates = sorted(Path("/nix/store").glob("*temurin-bin-25*"))
    for cand in reversed(candidates):
        if (cand / "bin" / "java").is_file():
            return str(cand)
    raise AssertionError(
        "no JDK found (JAVA_HOME unset and no nix temurin-bin-25 closure); "
        "enter `nix develop` or set JAVA_HOME (no skips)")


def _run_java(classpath: str, main: str, xint: bool) -> subprocess.CompletedProcess:
    # Plain flags only: the harness under test reads no system properties,
    # so the lane adds zero ``-Dghcjvm.*`` test references and the
    # flag-sprawl registry stays in sync without regeneration.
    home = _resolve_java_home()
    env = dict(os.environ)
    env["JAVA_HOME"] = home
    env["PATH"] = str(Path(home, "bin")) + os.pathsep + env.get("PATH", "")
    cmd = [str(Path(home, "bin", "java")), "-Xmx1g", "-Xverify:all"]
    if xint:
        cmd += ["-Xint"]
    cmd += ["-cp", classpath, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600, env=env)


def _built_classes() -> dict[str, Path]:
    """Built module classes; fail loudly when the batch build did not run."""
    out = {}
    for module in ("rts", "compiler", "compiler-test"):
        probe = {"rts": "ghcjvm/rts/Con.class",
                 "compiler": "ghcjvm/compiler/Jstg.class",
                 "compiler-test": "ghcjvm/compiler/PerfConstructorOptB2Check.class"}[module]
        p = ROOT / ".build" / "jvm" / module / probe
        if not p.is_file():
            raise AssertionError(
                f"built {module} classes absent ({probe}); "
                "run rts/compiler/compiler-test-build-fast first (no skips)")
        out[module] = ROOT / ".build" / "jvm" / module
    return out


class JavaConstructorOptB2Triad(unittest.TestCase):
    """Live B2 check (regression + positive + negative) in both JVM modes."""

    MAIN = "ghcjvm.compiler.PerfConstructorOptB2Check"
    TAIL = "perf-constructor-opt-b2-cases ok"

    @classmethod
    def setUpClass(cls) -> None:
        _java_or_fail()
        mods = _built_classes()
        cls.cp = ":".join(str(mods[m]) for m in ("rts", "compiler", "compiler-test"))
        cls.outputs: dict[bool, subprocess.CompletedProcess] = {}
        for xint in (False, True):
            cls.outputs[xint] = _run_java(cls.cp, cls.MAIN, xint)

    def test_triad_passes_both_modes(self) -> None:
        for xint, proc in self.outputs.items():
            with self.subTest(xint=xint):
                self.assertEqual(proc.returncode, 0,
                                 f"xint={xint} failed:\n"
                                 + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
                self.assertIn(self.TAIL, proc.stdout, "missing tail marker")
                self.assertNotIn("FAIL ", proc.stdout, "check refusal failure")

    def test_positive_markers_present(self) -> None:
        for marker in POSITIVE_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, self.outputs[False].stdout,
                              "missing positive marker: " + marker)

    def test_negative_legs_fail_closed(self) -> None:
        for marker in NEGATIVE_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, self.outputs[False].stdout,
                              "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
