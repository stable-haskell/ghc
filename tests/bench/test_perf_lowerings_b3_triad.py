# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf-lowerings-b3: TMC single-pass census,
region-escape fold gates, FLOAT-lane comprehension fusion, and
negative-power FP division folding.

The four general-purpose mechanisms (no workload names, symbols, arities,
or constants shape the compiler, and no new flags exist):

* TMC analysis walks each outer alternative once and reuses the census
  for both the spine-arm election and the single-recursion audit (see
  Note [B3 TMC single-pass census]): identical claims, one walk per arm.
* Region-escape skips the constructor fold passes on constructor-free
  groups and hoists the whole-group scope count ahead of the per-binding
  budget checks (see Note [B3 region-escape fold gates]): identical
  documents and stats.
* Strict accumulator comprehension fusion generalizes to the FLOAT lane
  (see Note [B3 comprehension FLOAT lane]): one new row per lane-indexed
  table ({+,-,*} plus ordered comparisons, seed, literal gate), same
  single-rounding accumulation, zero intermediate boxes.
* The exact-reciprocal FP division peephole accepts negative binary
  powers with a normal reciprocal, derived by integer exponent arithmetic
  (see Note [B3 FP division by negative powers]): bit-identical for every
  IEEE input including NaN payloads and -0.0.

INV-QUAL-007 triad mapping:

* regression: the four Note contracts, the pre-change absence of each
  marker (``git log -S``; falls back to ``HEAD`` while uncommitted), and
  the preserved claim/decision behavior the Java check pins (strict
  append claims with the same plan, INT fusion and positive div-pow2
  folds unchanged, constructor-free scopes rewrite to themselves with
  zero stats while live multi-pair scopes still fold completely).
* positive (+): the committed ``PerfLoweringsB3Check`` analyzes a 48-arm
  outer case in one walk per arm, fuses and executes a FLOAT-lane
  comprehension bit-exactly with no constructed values in the fused loop
  at INT-lane code-size parity, folds negative-power division to exact
  reciprocal multiplication with differential bit-identity over the full
  IEEE edge matrix, executes the TMC append loop and the folded triple
  with exact results, and keeps the TMC and folded-pair modules within
  the C2 325-byte inline budget under ``-Xverify:all`` (``Loader.check``,
  which runs the resolver-mapped ``ClassFile.verify``). Neighboring
  checks (``Iso06TmcCheck``, ``Wave17RegionEscapeCheck``,
  ``Wave21PureDictAndBinaryRecCheck``, ``Wave19FloatLanesAndMagicDivCheck``,
  ``C2FreqInlineAuditCheck``) stay green.
* negative (-): lazy tails, multiple spine arms, literal next-states,
  escaping constructor uses, escaping/nonzero-seed/unknown-ctor
  comprehension shapes, and non-power or degenerate FP divisors refuse
  fail-closed with exact legacy output.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TMC_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java"
REGION_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/RegionEscapeLowering.java"
CSUM_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/ComprehensionSumLowering.java"
FLOAT_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java"
LOWERINGS = (TMC_LOWERING, REGION_LOWERING, CSUM_LOWERING, FLOAT_LOWERING)
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfLoweringsB3Check.java"

MARKERS = {
    str(TMC_LOWERING): "B3 TMC single-pass census",
    str(REGION_LOWERING): "B3 region-escape fold gates",
    str(CSUM_LOWERING): "B3 comprehension FLOAT lane",
    str(FLOAT_LOWERING): "B3 FP division by negative powers",
}

# Files this slice must never shape (task constraint: only the four
# lowerings plus the two new triad files are owned).
UNTOUCHED = (
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
    "benchmarks/suite/",
)

# Neighboring checks that must stay green under -Xverify:all.
NEIGHBORS = (
    "ghcjvm.compiler.Iso06TmcCheck",
    "ghcjvm.compiler.Wave17RegionEscapeCheck",
    "ghcjvm.compiler.Wave21PureDictAndBinaryRecCheck",
    "ghcjvm.compiler.Wave19FloatLanesAndMagicDivCheck",
    "ghcjvm.compiler.C2FreqInlineAuditCheck",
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
REGRESSION_MARKERS = (
    "b3: strict-append still claimed",
    "b3: strict-append plan is LIST",
    "b3: strict-append analyzes in two walks",
    "b3: INT map pair still fuses",
    "b3: /## 2.0 still folds to *## 0.5",
    "b3: divideFloat# 0.5f still folds to timesFloat# 2.0f",
    "b3: con-free group passes through",
    "b3: three live pairs all fold",
    "b3: case-only binding is VIRTUAL",
)

POSITIVE_MARKERS = (
    "b3: 48-arm outer case still claimed",
    "b3: 48-arm census costs one walk per arm",
    "b3: FLOAT map pair fuses",
    "b3: fused loop rides the FLOAT lane",
    "b3: fused step uses plusFloat#",
    "b3: fused loop builds no constructors",
    "b3: /## -2.0 folds",
    "b3: /## -2.0 reciprocal is -0.5",
    "b3: divideFloat# -4.0f reciprocal is -0.25f",
    "b3: double /P equals *R on all edges",
    "b3: float /P equals *R on all edges",
    "b3: tmc append runs to DONE",
    "b3: tmc append elements are exact",
    "b3: tmc loop protocol emitted",
    "b3: fused INT sum is exact",
    "b3: fused FLOAT sum is bit-exact",
    "b3: FLOAT worker within INT code-size parity",
    "b3: folded pairs allocate nothing",
    "b3: folded triple sum is exact",
)

NEGATIVE_MARKERS = (
    "b3: lazy tail refuses",
    "b3: two spine arms refused",
    "b3: literal next-state refused",
    "b3: call-argument use is ESCAPING",
    "b3: region kill-switch returns input unchanged",
    "b3: escaping comprehension refuses",
    "b3: nonzero seed refuses",
    "b3: unknown constructor refuses",
    "b3: /## 3.0 refuses",
    "b3: /## -3.0 refuses",
    "b3: /## NaN refuses",
    "b3: /## zeros refuse",
    "b3: /## inf and subnormal refuse",
    "b3: non-division never folds",
    "b3: 3.0 is not a div-pow2 candidate",
    "b3: float non-powers refuse",
    "b3: float zeros and subnormal refuse",
)

VERIFY_MARKERS = (
    "passes Loader.check",
)

# Emitted methods must stay within the C2 FreqInlineSize budget; the
# Java check asserts it per module, and these caps pin the printed
# maxima structurally.
SIZE_BUDGETS = (
    ("tmc module", 325),
    ("region module", 325),
)

JAVA_TIMEOUT = 600


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _git(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", *args], cwd=str(ROOT),
                          capture_output=True, text=True, timeout=60)


def _pre_change_text(rel: str, marker: str) -> str:
    """Content of ``rel`` before this slice landed.

    Resolves the parent of the marker's introducing commit (robust across
    later landings); falls back to ``HEAD`` while uncommitted. Never
    compares strictly against bare ``HEAD:``.
    """
    log = _git("log", "--reverse", "--format=%H", "-S", f"Note [{marker}]", "--", rel)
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


def _defining_notes(text: str, marker: str) -> list[str]:
    """Defining (non-``See``) occurrences of one B3 marker."""
    return [ln for ln in text.splitlines()
            if f"Note [{marker}]" in ln and "See Note" not in ln]


class RegressionFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (*LOWERINGS, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_notes_present_per_file(self) -> None:
        for path in LOWERINGS:
            marker = MARKERS[str(path)]
            text = path.read_text(encoding="utf-8")
            self.assertEqual(len(_defining_notes(text, marker)), 1,
                             msg=f"exactly one defining Note [{marker}] in {path.name}")
            anchored = sum(1 for ln in text.splitlines()
                           if f"See Note [{marker}]" in ln)
            self.assertGreaterEqual(anchored, 1,
                                    msg=f"helpers anchor the Note in {path.name}")

    def test_markers_absent_pre_change(self) -> None:
        for path in LOWERINGS:
            rel = str(path.relative_to(ROOT))
            old = _pre_change_text(rel, MARKERS[str(path)])
            for marker in MARKERS.values():
                self.assertNotIn(f"Note [{marker}]", old,
                                 msg=f"marker already pre-change in {path.name}: not a pin")

    def test_no_benchmark_special_casing(self) -> None:
        for path in LOWERINGS:
            rel = str(path.relative_to(ROOT))
            old = _pre_change_text(rel, MARKERS[str(path)])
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
            old = _pre_change_text(rel, MARKERS[str(path)])
            before = set(re.findall(CODEGEN_FLAG_RE, old))
            after = set(re.findall(CODEGEN_FLAG_RE,
                                   path.read_text(encoding="utf-8")))
            self.assertLessEqual(after, before,
                                 msg=f"new codegen flags in {path.name}: {after - before}")

    def test_untouched_files_clean(self) -> None:
        for rel in UNTOUCHED:
            path = ROOT / rel
            if not path.is_file():
                continue
            text = path.read_text(encoding="utf-8")
            for marker in MARKERS.values():
                self.assertNotIn(f"Note [{marker}]", text,
                                 msg=f"slice leaks into {rel}")
        for rel in (
            "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
            "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
            "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
        ):
            text = (ROOT / rel).read_text(encoding="utf-8")
            for token in ("drainAnalysisWalks", "hasConRhs", "hasFoldableCon",
                          "TOTAL_FLOAT_PRIMOPS", "reciprocalPow2Double"):
                self.assertNotIn(token, text, msg=f"slice leaks into {rel}: {token}")
        intro = _git("log", "-n", "1", "--grep=^P0 perf-lowerings-b3:", "--format=%H")
        rev = intro.stdout.strip() if intro.returncode == 0 else ""
        owned = {
            "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java",
            "jvm/compiler/src/ghcjvm/compiler/RegionEscapeLowering.java",
            "jvm/compiler/src/ghcjvm/compiler/ComprehensionSumLowering.java",
            "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java",
            "jvm/compiler/test/ghcjvm/compiler/PerfLoweringsB3Check.java",
            "tests/bench/test_perf_lowerings_b3_triad.py",
            "docs/reports/flag-sprawl-registry.json",
        }
        if rev:
            dt = _git("diff-tree", "--no-commit-id", "--name-only", "-r", rev)
            self.assertEqual(dt.returncode, 0)
            paths = [ln.strip() for ln in dt.stdout.splitlines() if ln.strip()]
        else:
            status = _git("status", "--porcelain")
            self.assertEqual(status.returncode, 0)
            paths = [line[3:] if len(line) > 3 else line for line in status.stdout.splitlines()]
        for path in paths:
            self.assertFalse(path.startswith("jvm/rts/"),
                             msg=f"unowned tree touched: {path}")
            self.assertFalse(path.startswith("benchmarks/suite/"),
                             msg=f"unowned tree touched: {path}")
            if path.startswith("docs/reports/flag-sprawl"):
                continue
            if path.endswith("/"):
                continue
            self.assertIn(path, owned, msg=f"unowned file touched: {path}")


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
        cls.proc = _run_java_class("ghcjvm.compiler.PerfLoweringsB3Check")

    def test_check_passes_under_verify_all(self) -> None:
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "PerfLoweringsB3Check failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL b3:", proc.stdout,
                         "check refusal/failure:\n" + proc.stdout[-4000:])
        self.assertIn("perf-lowerings-b3-checks 66", proc.stdout,
                      msg="expected 66 checks, stdout tail:\n" + proc.stdout[-2000:])

    def test_regression_legs(self) -> None:
        out = self.proc.stdout
        for marker in REGRESSION_MARKERS:
            self.assertIn(marker, out, "missing regression marker: " + marker)

    def test_size_budgets(self) -> None:
        """TMC and region modules stay within the C2 inline budget."""
        out = self.proc.stdout
        for name, cap in SIZE_BUDGETS:
            m = re.search(r"b3: " + re.escape(name) + r" inventory:\n((?:    .*\n)+)", out)
            self.assertIsNotNone(m, "missing inventory: " + name)
            assert m is not None
            biggest = max(
                int(mm.group(1))
                for mm in re.finditer(r"bytes=(\d+)", m.group(1)))
            self.assertLess(biggest, cap, f"{name} over C2 budget: {biggest}")

    def test_float_int_code_size_parity(self) -> None:
        """The FLOAT lane costs no more code than the established INT lane."""
        out = self.proc.stdout
        sizes = {}
        for name in ("int module", "float module"):
            m = re.search(r"b3: " + re.escape(name) + r" inventory:\n((?:    .*\n)+)", out)
            self.assertIsNotNone(m, "missing inventory: " + name)
            assert m is not None
            sizes[name] = max(
                int(mm.group(1))
                for mm in re.finditer(r"bytes=(\d+)", m.group(1)))
        self.assertLessEqual(sizes["float module"], sizes["int module"] + 16,
                             f"FLOAT bloat over INT: {sizes}")

    def test_positive_legs(self) -> None:
        out = self.proc.stdout
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, out, "missing positive marker: " + marker)
        for marker in VERIFY_MARKERS:
            self.assertGreaterEqual(out.count(marker), 3,
                                    "missing verify marker: " + marker)

    def test_negative_legs(self) -> None:
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


class NeighborChecks(unittest.TestCase):
    """Neighboring lowering checks stay green under -Xverify:all."""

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
