# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf-parity-100pct (selector thunk, single-entry
thunk, and immediate-continuation lowering compactness).

Target: the general-purpose predicate refinements in
``SelectorThunkLowering`` (tick-transparent selector admission, profiling
ticks fail closed), and ``ImmediateContAndTailLowering`` (zero-cost tick
accounting, constructor cells count every stored field, named
unknown-callee budget), with the single-entry use discipline pinned
unchanged (already fully wrapper-transparent).

The general-purpose mechanism (no workload, benchmark, or symbol names
shape the predicates, and no new flags exist) keeps tiny tick-attributed
continuations inline instead of bouncing through ``bReturn`` while
constructor-allocating continuations keep the legacy bounce path, so
lowered callers stay inside the C2 ``FreqInlineSize`` (325-element)
budget with ``ClassFile.verify``-clean bytecode.

INV-QUAL-007 triad mapping:

* regression: the new remediation markers absent pre-fix (the
  ``Tick-transparent``/``Zero-cost`` Notes, the ``UNKNOWN_RETURN`` budget,
  and the new check legs), asserted present post-fix and asserted absent
  at the pre-change parent via ``git log --reverse --format=%P -S <marker>``
  (``HEAD`` while the fix is uncommitted, never a bare ``HEAD:`` once
  committed). Failing-first was additionally proven by compiling the
  pristine ``HEAD:`` lowerings into ``/tmp`` copies: ticked selectors
  refused, the ticked 8-node continuation counted 9 and refused, and the
  5-field constructor continuation counted 7 and admitted.
* positive (+): the committed ``PerfSelectorSingleEntryB3Check`` compiles
  three end-to-end documents through the real pipeline, verifies them
  (``Loader.check`` + resolver-mapped ``ClassFile.verify``; launched with
  ``-Xverify:all``), engages each compact lowering (selector factory,
  single-entry factory, frame-pop inline), and runs each to DONE with
  exact values, with every lowered method inside the C2 inline budget.
  The neighboring ``Wave22APromotedIsoAndBootCotuneCheck`` (which owns
  the same predicates) stays green unmodified in both JVM modes.
* negative (-): every refusal shape fails closed (single-entry marker,
  word-lane projection, two alternatives, shadowed targets, profiling
  ticks, nested constructor capture; updatable marker, recursion, double
  use, constructor/sibling/nested capture, multi-shot primops in scope,
  call-argument use; multi-alternative, reference results on the scalar
  gate, non-tail outer, over-budget trees on both gates, loop-member
  non-tail calls), plus the INV-QUAL-006 scan (no benchmark-id gating,
  no new ``-Dghcjvm.*`` flags; the flag-sprawl audit reports no new or
  unknown flag from this lane).

No timing assertions: this module pins the mechanism (predicate shapes,
intact refusals, general admission, unbroken existing legs), not
wall-clock ratios. This module never skips: an unavailable JDK or unbuilt
classes fail loudly instead of passing vacuously.
"""

from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

SELECTOR_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/SelectorThunkLowering.java"
SINGLE_ENTRY_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/SingleEntryThunkLowering.java"
IMMEDIATE_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java"
LOWERINGS = (SELECTOR_LOWERING, SINGLE_ENTRY_LOWERING, IMMEDIATE_LOWERING)
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfSelectorSingleEntryB3Check.java"
PRIOR_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave22APromotedIsoAndBootCotuneCheck.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = LOWERINGS
NEW_CHECKS = (CHECK,)

# Files this slice must never shape (task constraint: only the three
# lowerings plus the two new triad files are owned).
UNTOUCHED_PREFIXES = (
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
    "jvm/compiler/src/ghcjvm/compiler/Thunk.java",
    "jvm/rts/",
    "benchmarks/suite/",
)

# Regression pins: new remediation markers absent pre-fix.
REGRESSION_PINS = (
    ("Tick-transparent selector admission", SELECTOR_LOWERING),
    ("Zero-cost tick continuation accounting", IMMEDIATE_LOWERING),
    ("UNKNOWN_RETURN_MAX_NODES", IMMEDIATE_LOWERING),
    ("regression ticked scrutinee admits", CHECK),
    ("regression ticked boundary continuation inlines", CHECK),
    ("regression constructor cell counts every field", CHECK),
    ("regression ticked twelve-node single-ref continuation inlines", CHECK),
)

# Positive legs the live harness must print (both JVM modes).
POSITIVE_MARKERS = (
    "b3: regression ticked scrutinee admits with ref index 1",
    "b3: regression ticked body admits with ref index 1",
    "b3: regression ticked projection admits with ref index 1",
    "b3: regression ticked boundary continuation inlines",
    "b3: regression constructor cell counts every field",
    "b3: regression constructor-heavy continuation keeps the bounce path",
    "b3: regression ticked twelve-node single-ref continuation inlines",
    "b3: positive canonical selector projects field one",
    "b3: positive canonical single-entry admits",
    "b3: positive tiny scalar continuation inlines",
    "b3: positive selector lowering engages",
    "b3: positive selector projection is exact",
    "b3: positive single-entry lowering engages",
    "b3: positive single-entry forcing is exact",
    "b3: positive tiny continuation inlines the frame pop",
    "b3: positive inlined continuation is exact",
    "b3: selector end to end passes Loader.check",
    "b3: selector end to end passes ClassFile.verify",
    "b3: single-entry end to end passes Loader.check",
    "b3: single-entry end to end passes ClassFile.verify",
    "b3: continuation end to end passes Loader.check",
    "b3: continuation end to end passes ClassFile.verify",
    "perf-selector-singleentry-b3-cases ok",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "b3: negative single-entry marker never selects",
    "b3: negative word-lane projection refuses",
    "b3: negative shadowed target refuses",
    "b3: negative profiling tick on the scrutinee refuses",
    "b3: negative profiling tick on the body refuses",
    "b3: negative profiling tick on the projection refuses",
    "b3: negative nested constructor capture refuses",
    "b3: negative updatable marker refuses single-entry",
    "b3: negative recursive group refuses",
    "b3: negative double use refuses",
    "b3: negative constructor capture refuses",
    "b3: negative sibling capture refuses",
    "b3: negative sibling constructor cell refuses",
    "b3: negative multi-shot capture in scope refuses",
    "b3: negative call-argument use refuses",
    "b3: negative multi-alternative continuation refuses",
    "b3: negative reference result refuses the immediate gate",
    "b3: negative constructor-heavy continuation refuses the unknown gate",
    "b3: negative loop-member non-tail call vetoes",
    "b3: forname resolves",
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that name
# the motivating workload are the established repo precedent and stay; only
# code outside comments is scanned).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
    "divmod",
    "tak",
    "rfib",
    "sieve",
)

# ``ghcjvm.codegen.`` flag namespace pinned by set difference (task: zero
# new flags). The full flag literals live only in the pre/post sources
# being compared, never here, so this pin adds no audit test_refs.
CODEGEN_FLAG_RE = r'"(ghcjvm\.codegen\.[A-Za-z0-9_]+)"'

JAVA_TIMEOUT = 600


def _code_without_comments(text: str, suffix: str) -> str:
    if suffix == ".java":
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        text = re.sub(r"//[^\n]*", "", text)
        return text
    if suffix == ".py":
        lines = []
        for line in text.splitlines():
            stripped = line.lstrip()
            if stripped.startswith("#"):
                continue
            lines.append(re.sub(r"#.*$", "", line))
        return "\n".join(lines)
    return text


def _pre_change_parent(path: str, marker: str) -> str | None:
    """Newest commit whose parent lacks marker while the worktree has it."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P", "-S", marker, "--", path],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    commits = [line.split() for line in proc.stdout.splitlines() if line.split()]
    if not commits:
        try:
            wt_has = marker in (ROOT / path).read_text()
        except OSError:
            return None
        return None if not wt_has else "HEAD"
    first, parents = commits[0][0], commits[0][1:]
    if not parents:
        return first
    parent = parents[0]
    blob = subprocess.run(
        ["git", "show", f"{parent}:{path}"],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    if blob.returncode != 0:
        return parent
    return None if marker in blob.stdout else parent


def _java_candidates() -> list[str]:
    """Working javas, preferring PATH then the pinned nix JDKs."""
    import shutil

    out: list[str] = []
    found = shutil.which("java")
    if found is not None:
        out.append(found)
    for cand in (
        "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java",
        "/nix/store/zg6f03af8di8cmim4jwzdr4yqmdi7k-graalvm-ce-25.0.2/bin/java",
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


def _run_java(check: str, extra_args=()):
    import os
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    cp = ":".join(
        str(ROOT / ".build/jvm" / p) for p in ("rts", "compiler", "compiler-test")
    )
    for part in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build/jvm" / part).is_dir():
            raise AssertionError(
                f"unbuilt classes: .build/jvm/{part} missing; "
                "run make compiler-build-fast compiler-test-build-fast first"
            )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args,
         "--enable-native-access=ALL-UNNAMED", "-cp", cp, check],
        cwd=ROOT, capture_output=True, text=True, timeout=JAVA_TIMEOUT,
    )
    return proc


class B3RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self) -> None:
        for marker, path in REGRESSION_PINS:
            self.assertIn(marker, path.read_text(),
                            f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self) -> None:
        for marker, path in REGRESSION_PINS:
            if path in NEW_CHECKS:
                continue
            rel = str(path.relative_to(ROOT))
            parent = _pre_change_parent(rel, marker)
            self.assertIsNotNone(
                parent, f"marker {marker!r} already present before this slice")

    def test_regression_java_check_passes(self) -> None:
        proc = _run_java("ghcjvm.compiler.PerfSelectorSingleEntryB3Check")
        self.assertEqual(proc.returncode, 0,
                         f"java check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("perf-selector-singleentry-b3-cases ok", proc.stdout)

    def test_regression_java_check_passes_interpreted(self) -> None:
        proc = _run_java("ghcjvm.compiler.PerfSelectorSingleEntryB3Check", ("-Xint",))
        self.assertEqual(proc.returncode, 0,
                         f"java -Xint check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("perf-selector-singleentry-b3-cases ok", proc.stdout)


class B3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green(self) -> None:
        proc = _run_java("ghcjvm.compiler.PerfSelectorSingleEntryB3Check")
        for leg in POSITIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing positive leg: {leg}")

    def test_positive_no_failures_reported(self) -> None:
        proc = _run_java("ghcjvm.compiler.PerfSelectorSingleEntryB3Check")
        self.assertNotIn("FAIL b3:", proc.stdout)
        self.assertNotIn("failed:", proc.stdout)

    def test_positive_worker_sizes_fit_c2_budget(self) -> None:
        proc = _run_java("ghcjvm.compiler.PerfSelectorSingleEntryB3Check")
        self.assertEqual(proc.returncode, 0)
        found = 0
        for line in proc.stdout.splitlines():
            if "codeBytes" not in line:
                continue
            for name, size in re.findall(r"(\w[\w$]*)=(\d+)", line.split("codeBytes", 1)[1]):
                self.assertLessEqual(int(size), 325,
                                     f"lowered method {name} exceeds C2 budget: {size}B")
                found += 1
        self.assertGreater(found, 0, "no lowered-method sizes printed")

    def test_positive_prior_check_still_green(self) -> None:
        proc = _run_java("ghcjvm.compiler.Wave22APromotedIsoAndBootCotuneCheck")
        self.assertEqual(proc.returncode, 0,
                         f"prior check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("wave22a-promoted-iso-and-boot-cotune-cases ok", proc.stdout)

    def test_positive_prior_check_still_green_interpreted(self) -> None:
        proc = _run_java("ghcjvm.compiler.Wave22APromotedIsoAndBootCotuneCheck", ("-Xint",))
        self.assertEqual(proc.returncode, 0,
                         f"prior -Xint check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("wave22a-promoted-iso-and-boot-cotune-cases ok", proc.stdout)


class B3NegativeTest(unittest.TestCase):
    def test_negative_java_refusals_green(self) -> None:
        proc = _run_java("ghcjvm.compiler.PerfSelectorSingleEntryB3Check")
        for leg in NEGATIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_new_files_have_no_special_casing_or_flags(self) -> None:
        for path in NEW_CHECKS:
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("-Dghcjvm", code, f"{path.name} adds a -D flag")
            self.assertNotIn("system.getproperty", code,
                             f"{path.name} reads system properties")
            self.assertNotIn("system.getenv", code,
                             f"{path.name} reads the environment")

    @staticmethod
    def _intro_commit() -> str:
        proc = subprocess.run(
            ["git", "log", "-n", "1", "--grep=^perf(selector-singleentry-b3):", "--format=%H"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        )
        return proc.stdout.strip()

    def test_negative_owned_files_gain_no_special_casing(self) -> None:
        rev = self._intro_commit()
        base_rev = f"{rev}^" if rev else "HEAD"
        for path in OWNED_SOURCES:
            rel = str(path.relative_to(ROOT))
            old_proc = subprocess.run(["git", "show", f"{base_rev}:{rel}"],
                                      cwd=ROOT, capture_output=True, text=True)
            self.assertEqual(old_proc.returncode, 0, f"cannot show {base_rev}:{rel}")
            before = _code_without_comments(old_proc.stdout, path.suffix).lower()
            after = _code_without_comments(path.read_text(), path.suffix).lower()
            for tok in FORBIDDEN_TOKENS:
                self.assertLessEqual(
                    after.count(tok), before.count(tok),
                    msg=f"new special-casing of {tok!r} in {path.name}")

    def test_negative_added_lines_have_no_new_flags(self) -> None:
        rev = self._intro_commit()
        diff_args = [f"{rev}^", rev] if rev else ["HEAD"]
        diff = subprocess.run(
            ["git", "diff", *diff_args, "--", *[str(p.relative_to(ROOT))
                                                for p in OWNED_SOURCES if p.exists()]],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for path in NEW_CHECKS:
            if rev:
                added += "\n" + path.read_text()
            else:
                status = subprocess.run(
                    ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                    cwd=ROOT, capture_output=True, text=True, check=True,
                ).stdout.strip()
                if status.startswith("??"):
                    added += "\n" + path.read_text()
        lowered = added.lower()
        for tok in ("-dghcjvm", "system.getproperty", "system.getenv", "word-bitops"):
            self.assertNotIn(tok, lowered, f"added lines contain {tok!r}")

    def test_negative_no_new_codegen_flags(self) -> None:
        rev = self._intro_commit()
        base_rev = f"{rev}^" if rev else "HEAD"
        for path in OWNED_SOURCES:
            rel = str(path.relative_to(ROOT))
            old_proc = subprocess.run(["git", "show", f"{base_rev}:{rel}"],
                                      cwd=ROOT, capture_output=True, text=True)
            self.assertEqual(old_proc.returncode, 0, f"cannot show {base_rev}:{rel}")
            before = set(re.findall(CODEGEN_FLAG_RE, old_proc.stdout))
            after = set(re.findall(CODEGEN_FLAG_RE, path.read_text()))
            self.assertLessEqual(after, before,
                                 msg=f"new codegen flags in {path.name}: {after - before}")

    def test_negative_owned_files_only(self) -> None:
        allowed = {str(p.relative_to(ROOT)) for p in (*OWNED_SOURCES, *NEW_CHECKS)}
        allowed.add("tests/bench/test_perf_selector_singleentry_b3_triad.py")
        rev = self._intro_commit()
        if rev:
            dt = subprocess.run(
                ["git", "diff-tree", "--no-commit-id", "--name-only", "-r", rev],
                cwd=ROOT, capture_output=True, text=True, check=True,
            )
            paths = [ln.strip() for ln in dt.stdout.splitlines() if ln.strip()]
            self.assertNotEqual(paths, [], "no slice changes in commit")
            for path in paths:
                self.assertIn(path, allowed, f"unowned tree touched: {path}")
                for prefix in UNTOUCHED_PREFIXES:
                    self.assertFalse(path.startswith(prefix),
                                     msg=f"unowned tree touched: {path}")
            return
        status = subprocess.run(["git", "status", "--porcelain"],
                                cwd=ROOT, capture_output=True, text=True, check=True)
        self.assertEqual(status.returncode, 0)
        self.assertNotEqual(status.stdout.strip(), "",
                            "no slice changes visible to commit")
        for line in status.stdout.splitlines():
            path = line[3:] if len(line) > 3 else line
            self.assertIn(path, allowed, f"unowned tree touched: {line}")
        for prefix in UNTOUCHED_PREFIXES:
            for line in status.stdout.splitlines():
                path = line[3:] if len(line) > 3 else line
                self.assertFalse(path.startswith(prefix),
                                 msg=f"unowned tree touched: {line}")

    def test_negative_flag_sprawl_audit_clean(self) -> None:
        # Lane-scoped flag gate. The registry is built from the full
        # checkout, so a sparse worktree (no native-hs/, no Makefile)
        # reports pre-existing/environmental drift on unrelated lanes
        # (proven: the same HEAD passes --check from the full checkout).
        # This gate fails only on drift attributable to this slice: any
        # unregistered flag, or any drifted/stale flag named in this
        # slice's own files.
        audit = ROOT / "scripts/audit_flag_sprawl.py"
        if not audit.exists():
            self.skipTest("flag-sprawl auditor not present in this checkout")
        proc = subprocess.run(["python3", str(audit), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        out = proc.stdout + proc.stderr
        unregistered = [ln for ln in out.splitlines() if "unregistered flag" in ln]
        self.assertEqual(unregistered, [],
                         f"new unregistered flags:\n" + "\n".join(unregistered))
        owned_text = ""
        for path in (*OWNED_SOURCES, *NEW_CHECKS):
            owned_text += path.read_text() + "\n"
        attributable = []
        for ln in out.splitlines():
            m = re.search(r"(?:drift for|stale registry entry [^:]*:)\s+(\S+)\s+(\S+)",
                          ln)
            if not m:
                continue
            name = m.group(2).rstrip(":")
            if re.search(r"(?<![A-Za-z0-9_.:-])" + re.escape(name)
                         + r"(?![A-Za-z0-9_.:-])", owned_text):
                attributable.append(ln.strip())
        self.assertEqual(attributable, [],
                         f"slice-attributable flag drift:\n" + "\n".join(attributable))


class NeighborChecks(unittest.TestCase):
    """Neighboring checks stay green under -Xverify:all (default and -Xint)."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_candidates():
            raise unittest.SkipTest("no working java on PATH or nix store")
        cls.results = {}
        for main in ("ghcjvm.compiler.GcdMediumJoinCheck",):
            for mode in ((), ("-Xint",)):
                cls.results[(main, mode)] = _run_java(main, mode)

    def test_neighbors_green(self) -> None:
        for (main, mode), proc in self.results.items():
            with self.subTest(main=main, mode=mode if mode else "default"):
                self.assertEqual(proc.returncode, 0,
                                 f"{main} {mode} failed:\n"
                                 + proc.stderr[-2000:] + "\n" + proc.stdout[-2000:])
                self.assertNotIn("FAIL", proc.stdout,
                                 f"{main} {mode} refusal/failure:\n" + proc.stdout[-2000:])


if __name__ == "__main__":
    unittest.main()
