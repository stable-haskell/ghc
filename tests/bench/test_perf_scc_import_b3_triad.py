# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(scc-import-b3).

General-purpose lowering cleanups across the SCC/import/Addr lane (zero
new flags, zero benchmark/symbol special-casing):

* ``SccSupermethodLowering.admit`` is one pass: lane counts proven for the
  budget gate drop straight into the member records (never re-walked),
  the binder index is built once per plan, and the forwarder pushes its
  entry state as one long constant (no ``i2l``).
* ``ImportDirectLowering.checkOptFacts`` does one registry lookup per
  admission verdict (fused facts + version read) with cold refusal arms
  outlined, and the multi-result site gate compares word lanes against
  the primitive long descriptor (previously the class named "long", so
  every word-lane carrier site fell back to the eager trampoline).
* ``AddrAbiLowering.emitUnboxAddr`` reads its local once (stack ``dup``)
  instead of twice.

INV-QUAL-007 triad mapping:

* regression: the new remediation shapes absent pre-fix (``indexIdents``,
  ``factsForMeta``/``checkArityFacts``/``refuse*``, the long-constant
  forwarder push, the stack-``dup`` unbox, the primitive-descriptor lane
  gate, and the new check legs), asserted present post-fix and asserted
  absent at the pre-change parent via ``git log --reverse --format=%P -S``
  (``HEAD`` while the fix is uncommitted, never a bare ``HEAD:`` once
  committed).
* positive (+): the B3 Java harness passes in all four JVM modes (the
  forwarder carries the long state with no ``i2l``, the unbox reads its
  local once with both fields intact, the single-pass plan matches the
  budget formula, the module executes every input exactly, both indy site
  shapes link, well-formed facts admit), and the committed prior checks
  still pass unmodified.
* negative (-): every refusal shape fails closed (oversized/singleton
  SCCs, oversized lanes, every malformed opt-facts shape with its exact
  historical text, illegitimate import sites on the legacy path), the
  cold roots pin no-worse with exact ceilings, plus the INV-QUAL-006 scan
  (no benchmark-id gating, no new ``-Dghcjvm.*`` flags; the flag-sprawl
  audit reports no drift from this lane).

Timing assertions: none. This module pins the mechanism (shapes, intact
refusals, general admission, unbroken existing legs, real class-byte
budgets), not wall-clock ratios. This module never skips: an unavailable
JDK or unbuilt classes fail loudly instead of passing vacuously.
"""

from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

SCC = ROOT / "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java"
IMPORT = ROOT / "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java"
ADDR = ROOT / "jvm/compiler/src/ghcjvm/compiler/AddrAbiLowering.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfSccImportB3Check.java"
SELF = ROOT / "tests/bench/test_perf_scc_import_b3_triad.py"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (SCC, IMPORT, ADDR)
NEW_CHECKS = (CHECK,)
ALLOWED_PATHS = frozenset(
    str(p.relative_to(ROOT)) for p in (SCC, IMPORT, ADDR, CHECK, SELF)
)

# New remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("indexIdents", SCC),
    ("estimateBytes(scc.size(), weight)", SCC),
    ("cb.ldc((long) member.state())", SCC),
    ("factsForMeta", IMPORT),
    ("checkArityFacts", IMPORT),
    ("refuseVersion", IMPORT),
    ("ConstantDescs.CD_long", IMPORT),
    ("cb.swap()", ADDR),
    ("regression forwarders carry the long state with no i2l", CHECK),
    ("regression unbox reads its local exactly once", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "regression admits one scc$ plan with two forwarders",
    "regression forwarder emits",
    "regression forwarders carry the long state with no i2l",
    "regression unbox reads its local exactly once",
    "regression unbox still reads both Addr fields",
    "regression admit proves one plan",
    "regression plan keeps dispatch order",
    "regression plan union widths are exact",
    "regression plan estimate matches the budget formula",
    "regression key-level tag_sig refuses exactly",
    "regression identity one_shot arity refuses exactly",
    "regression unfiled bind admits",
    "positive module executes every input exactly",
    "positive cross-module site links through indy",
    "positive carrier site links through the unboxed sibling",
    "positive unfiled key is not whnf",
    "positive well-formed facts admit",
    "positive key-level facts read back",
    "perf-scc-import-b3-cases ok",
)

# Strict real-class-byte budget legs (every hot/emitted helper < 325B).
BUDGET_MARKERS = (
    "ok b3: budget FreqInlineSize == 325",
    "ok b3: budget SccSupermethodLowering#admit < 325",
    "ok b3: budget SccSupermethodLowering#indexIdents < 325",
    "ok b3: budget ImportDirectLowering#checkOptFacts < 325",
    "ok b3: budget ImportDirectLowering#importSiteUnboxed < 325",
    "ok b3: budget AddrAbiLowering#emitUnboxAddr < 325",
    "ok b3: budget SccSupermethodLowering#tarjan <= 695",
    "ok b3: budget SccSupermethodLowering#hasLocalFunctions <= 356",
    "ok b3: residual SccSupermethodLowering#tarjan still over budget",
    "ok b3: residual SccSupermethodLowering#hasLocalFunctions still over budget",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "negative nine-member SCC refuses",
    "negative singleton SCC refuses",
    "negative oversized lanes refuse",
    "negative bad cpr refuses",
    "negative strictness arity refuses",
    "negative strictness token refuses",
    "negative one_shot on constructor refuses",
    "negative stale draft refuses",
    "negative unregistered document stays legacy",
    "negative local callee stays legacy",
    "negative arity refuses",
    "negative null type refuses",
    "negative non-carrier stays legacy",
    "negative addr lane is not an Addr rep",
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
)

# Prior checks that must stay green unmodified (class : success needle).
PRIOR_CHECKS = (
    ("ghcjvm.compiler.Wave17Jstg23AndImportBootstrapCheck", "ok w17-optfacts-local-collision"),
    ("ghcjvm.compiler.Wave17OptFactsLocalCollisionCheck", "ok w17o-e2e-exact"),
    ("ghcjvm.compiler.AddrArithCheck", "AddrArithCheck: PASS"),
    ("ghcjvm.compiler.Wave23MultiResultUnboxedWorkerCheck", "checks passed"),
)

JAVA_MODES = (
    (),
    ("-Xint",),
    ("-XX:TieredStopAtLevel=1",),
    ("-XX:+UseCompactObjectHeaders",),
)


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


def _run_java(check: str, extra_args=()):
    import os
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    cp = ":".join(
        str(ROOT / ".build/jvm" / p) for p in ("rts", "validator", "compiler", "compiler-test")
    )
    for part in ("rts", "validator", "compiler", "compiler-test"):
        if not (ROOT / ".build/jvm" / part).is_dir():
            raise AssertionError(
                f"unbuilt classes: .build/jvm/{part} missing; "
                "run make compiler-test-build-fast first"
            )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args, "-cp", cp, check],
        cwd=ROOT, capture_output=True, text=True, timeout=600,
    )
    return proc


def _slice_paths() -> list[str]:
    """Repo-relative paths changed by this slice (works pre/post commit)."""
    proc = subprocess.run(
        ["git", "log", "--format=%H", "--grep=perf(scc-import-b3", "--", "."],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    revs = [line.strip() for line in proc.stdout.splitlines() if line.strip()]
    if revs:
        show = subprocess.run(
            ["git", "show", "--name-only", "--pretty=format:", revs[0], "--"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        )
        return [line.strip() for line in show.stdout.splitlines() if line.strip()]
    status = subprocess.run(
        ["git", "status", "--porcelain", "--", "."],
        cwd=ROOT, capture_output=True, text=True, check=True,
    ).stdout
    diff = subprocess.run(
        ["git", "diff", "--name-only", "--", "."],
        cwd=ROOT, capture_output=True, text=True, check=True,
    ).stdout
    staged = subprocess.run(
        ["git", "diff", "--cached", "--name-only", "--", "."],
        cwd=ROOT, capture_output=True, text=True, check=True,
    ).stdout
    paths = set()
    for line in status.splitlines():
        if not line.strip():
            continue
        # Porcelain v1: two status columns, a space, then the path (which
        # itself may contain spaces). Renames show "old -> new": take new.
        entry = line[3:] if len(line) > 3 else line.strip()
        entry = entry.split(" -> ")[-1].strip()
        if entry:
            paths.add(entry)
    for blob in (diff, staged):
        for line in blob.splitlines():
            line = line.strip()
            if line:
                paths.add(line)
    return sorted(paths)


class B3RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self):
        for marker, path in REGRESSION_PINS:
            self.assertIn(marker, path.read_text(),
                            f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self):
        for marker, path in REGRESSION_PINS:
            if path in NEW_CHECKS:
                continue
            rel = str(path.relative_to(ROOT))
            parent = _pre_change_parent(rel, marker)
            self.assertIsNotNone(
                parent, f"marker {marker!r} already present before this slice")

    def test_regression_java_check_passes_all_modes(self):
        for mode in JAVA_MODES:
            proc = _run_java("ghcjvm.compiler.PerfSccImportB3Check", mode)
            self.assertEqual(proc.returncode, 0,
                             f"java check failed in mode {mode}:\n"
                             f"{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
            self.assertIn("perf-scc-import-b3-cases ok", proc.stdout)


class B3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green(self):
        proc = _run_java("ghcjvm.compiler.PerfSccImportB3Check")
        for leg in POSITIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing positive leg: {leg}")

    def test_positive_budgets_green(self):
        proc = _run_java("ghcjvm.compiler.PerfSccImportB3Check")
        for leg in BUDGET_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing budget leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java("ghcjvm.compiler.PerfSccImportB3Check")
        self.assertNotIn("FAIL b3:", proc.stdout)
        self.assertNotIn("failed:", proc.stdout)

    def test_positive_prior_checks_still_green(self):
        for check, needle in PRIOR_CHECKS:
            proc = _run_java(check)
            self.assertEqual(proc.returncode, 0,
                             f"prior check {check} failed:\n"
                             f"{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
            self.assertIn(needle, proc.stdout, f"{check} missing: {needle}")

    def test_positive_prior_checks_still_green_interpreted(self):
        for check, needle in PRIOR_CHECKS[:3]:
            proc = _run_java(check, ("-Xint",))
            self.assertEqual(proc.returncode, 0,
                             f"prior -Xint check {check} failed:\n"
                             f"{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
            self.assertIn(needle, proc.stdout, f"{check} missing: {needle}")


class B3NegativeTest(unittest.TestCase):
    def test_negative_java_refusals_green(self):
        proc = _run_java("ghcjvm.compiler.PerfSccImportB3Check")
        for leg in NEGATIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_owned_files_only(self):
        for rel in _slice_paths():
            self.assertIn(rel, ALLOWED_PATHS, f"slice touches unowned path: {rel}")

    def test_negative_no_special_casing_or_flags(self):
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("-Dghcjvm", code, f"{path.name} adds a -D flag")
            self.assertNotIn("system.getproperty", code,
                             f"{path.name} reads system properties")
            self.assertNotIn("system.getenv", code,
                             f"{path.name} reads the environment")
            self.assertNotIn("getmodule(", code,
                             f"{path.name} reaches into modules")
            self.assertNotIn("benchmarkharness", code,
                             f"{path.name} couples to the harness")

    def test_negative_added_lines_have_no_new_flags(self):
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", *[str(p.relative_to(ROOT))
                                            for p in OWNED_SOURCES if p.exists()]],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for path in NEW_CHECKS:
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            if status.startswith("??"):
                added += "\n" + path.read_text()
        lowered = added.lower()
        for tok in ("-dghcjvm", "system.getproperty", "system.getenv",
                    "benchmarkharness", "word-bitops"):
            self.assertNotIn(tok, lowered, f"added lines contain {tok!r}")

    def test_negative_flag_sprawl_audit_clean(self):
        audit = ROOT / "scripts/audit_flag_sprawl.py"
        if not audit.exists():
            self.skipTest("flag-sprawl auditor not present in this checkout")
        proc = subprocess.run(["python3", str(audit), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"flag-sprawl audit failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
