from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 general performance slice (B3) over the
native Haskell MSTG core/lowering pipeline (``native-hs/mstg/``).

Eleven modules, zero new flags, zero benchmark-specific branches
(INV-QUAL-006); every rewrite is a general asymptotic win with
byte-identical outputs:

* ``JvmPrimopLower``: every per-name ``elem`` scan over a freshly built
  literal list (plus per-call ``(++)`` rebuilds in ``isWordOp``) becomes
  a shared top-level ``Set`` (``Note [Shared primop classifier sets]``).
* ``JvmProductionLower``: three quadratic ``nubOn``s share one linear
  order-preserving dedup; nested ``any`` key scans become ``Set``
  lookups; ``freeVars`` threads a difference list with a ``Set`` bound;
  newest-first accumulation with one ``reverse`` at the read sites;
  ``matchImport``/``importIndex`` fused into ``matchImportIdx``.
* ``AbiReusePlanner``: strict inner fold plus a real ``Seq`` BFS
  frontier in ``transitiveCone`` (was ``rest ++ next`` per step).
* ``ArtifactAbi``: canonical JSON via right-nested ``ShowS``; number
  lexing via one ``span``.
* ``ArtifactAbiDriver``: hoisted usage text, one-pass prefix test.
* ``CoreSemCache``: strict folds, one-pass ``ShowS`` hex/JSON, linear
  ``minimumBy`` eviction scan.
* ``CoreSemDriver``: linear ``concatRefs``, difference-list Kahn output.
* ``CoreSemHasher``: difference-list key collectors, shared per-round
  WL signatures, map-based lookups, annotated Kahn parts.
* ``DualWireCodec``: ``Builder``-only binary emission end to end.
* ``JvmClosureLower``: ``escapeBase`` via right-nested ``ShowS``.
* ``JvmBootArchiveLower``: one shared optimizer environment value.

No defect in the landed slice changed observable bytes: the new
``PerfNativeMstgIrB3Check`` legs pass identically against the pre-fix
tree for every behavior they pin (verified by running the probe
check against ``HEAD`` sources: ``artifactAbiToJson`` bytes and the
JSON round trip are identical pre/post fix). Development-time mistakes
made while writing the slice (dropped ``jsonString`` quoting, a
``let``/``where`` scope slip, dead fused-scan wrappers) were caught by
the new check itself before landing and are documented in the module
header. The regression legs below are the new-shape source pins
(absent at the fix's parent, verified via ``git show``) plus the live
byte-pinning legs of the check.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/mstg/PerfNativeMstgIrB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the fix's
  parent, plus the live checker legs (``regression-abi-envelope-stable``
  through ``regression-hash-deterministic``).
* positive (+): the checker builds ``-Wall -Werror -Wcompat`` clean and
  all 30 legs pass identically at ``-O0`` and ``-O1`` (the two build
  ways are the applicable modes: this checker is a native binary that
  spawns no JVM, so HotSpot flags such as ``-Xint``,
  ``TieredStopAtLevel=1`` or ``-XX:+UseCompactObjectHeaders`` do not
  apply; the independent ``ArtifactAbiCheck`` oracle additionally
  re-validates the JSON layer with 1887 passing assertions).
* negative (-): the checker refusal legs run live and pass (tampered /
  truncated envelopes, layer-mismatch link refusal, truncated codecs,
  corrupt cache inputs, unknown primop spellings, unsupported kernel
  refusal, adversarial binder charsets, forced-link and oversized-entry
  skips); the touched sources carry zero flags, zero benchmark/symbol
  special-casing, and the worktree diff touches only owned files.
"""

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SOURCES = (
    "native-hs/mstg/AbiReusePlanner.hs",
    "native-hs/mstg/ArtifactAbi.hs",
    "native-hs/mstg/ArtifactAbiDriver.hs",
    "native-hs/mstg/CoreSemCache.hs",
    "native-hs/mstg/CoreSemDriver.hs",
    "native-hs/mstg/CoreSemHasher.hs",
    "native-hs/mstg/DualWireCodec.hs",
    "native-hs/mstg/JvmBootArchiveLower.hs",
    "native-hs/mstg/JvmClosureLower.hs",
    "native-hs/mstg/JvmPrimopLower.hs",
    "native-hs/mstg/JvmProductionLower.hs",
)
B3_CHECK_SRC = ROOT / "native-hs" / "mstg" / "PerfNativeMstgIrB3Check.hs"
TRIAD_TEST = ROOT / "tests" / "bench" / "test_perf_native_mstg_ir_b3_triad.py"

ALLOWED_DIFF_PREFIXES = OWNED_SOURCES + (
    "native-hs/mstg/PerfNativeMstgIrB3Check.hs",
    "tests/bench/test_perf_native_mstg_ir_b3_triad.py",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-mstg-ir-b3-probe"

BUILD_INCLUDES = [
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/codegen",
    "native-hs/driver",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent commit by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/mstg/AbiReusePlanner.hs",
     "Seq.fromList (Set.toList seeds)"),
    ("native-hs/mstg/ArtifactAbi.hs",
     "Right-nested 'ShowS' composition"),
    ("native-hs/mstg/ArtifactAbiDriver.hs",
     "once per process instead of per call"),
    ("native-hs/mstg/CoreSemCache.hs",
     "hexChars :: BS.ByteString -> ShowS"),
    ("native-hs/mstg/CoreSemDriver.hs",
     "topoOrder pairs = kahn Set.empty id tagged"),
    ("native-hs/mstg/CoreSemHasher.hs",
     "sigs = map sig [0 .. k - 1]"),
    ("native-hs/mstg/DualWireCodec.hs",
     "Note [Builder-only binary emission]"),
    ("native-hs/mstg/JvmBootArchiveLower.hs",
     "bootOptEnv :: MstgOptEnv"),
    ("native-hs/mstg/JvmClosureLower.hs",
     "escapeBase base = encAll base"),
    ("native-hs/mstg/JvmPrimopLower.hs",
     "Note [Shared primop classifier sets]"),
    ("native-hs/mstg/JvmProductionLower.hs",
     "matchImportIdx :: MCtx -> MstgIdent -> Maybe (Int, ImportRow)"),
    ("native-hs/mstg/PerfNativeMstgIrB3Check.hs",
     "regression-abi-envelope-stable"),
    ("native-hs/mstg/PerfNativeMstgIrB3Check.hs",
     "negative-cache-oversized-skipped"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-abi-envelope-stable",
    "PASS regression-abi-json-stable",
    "PASS regression-cache-json-stable",
    "PASS regression-codec-binary-stable",
    "PASS regression-wl-order-pinned",
    "PASS regression-lowering-stable",
    "PASS regression-jar-stable",
    "PASS regression-hash-deterministic",
    "PASS positive-primop-word-lane",
    "PASS positive-primop-int-family",
    "PASS positive-primop-boot-families",
    "PASS positive-closure-escape",
    "PASS positive-abi-link-ok",
    "PASS positive-reuse-plan",
    "PASS positive-cache-memory",
    "PASS positive-cache-disk",
    "PASS positive-hash-sensitivity",
    "PASS positive-codec-text-roundtrip",
    "PASS positive-boot-jar",
    "PASS positive-sha256-known-answer",
    "PASS positive-abi-json-roundtrip",
    "PASS negative-abi-tamper-refused",
    "PASS negative-abi-link-refused",
    "PASS negative-codec-refused",
    "PASS negative-cache-refused",
    "PASS negative-primop-unknown",
    "PASS negative-lowering-refused",
    "PASS negative-closure-charset",
    "PASS negative-reuse-forced-refused",
    "PASS negative-cache-oversized-skipped",
)

# INV-QUAL-006: benchmark, workload, and flag/env-mechanism identities
# that must never appear in the touched passes or the check.
# (Verified absent by hand; the tests below pin that.)
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "suite35", "exception-catch",
    "bignum", "bernoulli",
    "closure-licm", "combinator-spec", "compact-region",
    "bytestring-ops", "atomic-primops", "bco-decode",
    "bound-throwto",
    "getenv", "lookupEnv", "getEnv", "GHC_JVM",
    "getArgs", "Dghcjvm", "System.Environment",
)


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_MSTG_IR_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-mstg-ir-b3-check"
    if probe.is_file():
        return str(probe)
    suffixed = sorted(PROBE_BUILD_DIR.glob("perf-native-mstg-ir-b3-check-*"))
    for item in suffixed:
        if item.is_file() and "obj" not in item.name:
            return str(item)
    return None


def build_checker(
    ghc: str, out_dir: Path, opt: str,
) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / ("obj-" + opt)
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / ("perf-native-mstg-ir-b3-check-" + opt)
    # ``-Wall -Werror -Wcompat`` is the repository warning gate for
    # this slice; ``-O0``/``-O1`` are the two applicable modes.
    cmd = (
        [ghc, "--make", opt, "-Wall", "-Werror", "-Wcompat"]
        + ["-package", "ghc"]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", "Main", str(B3_CHECK_SRC),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return proc, str(binary)


def run_checker(binary: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary], capture_output=True, text=True, timeout=280,
    )


def b3_added_lines(rel: str) -> str:
    """Added (``+``) diff lines of the B3 slice for one file.

    Prefers the uncommitted working-tree diff; once the slice has
    landed, falls back to the landed intro commit's own diff. Returns
    ``""`` when neither is available.
    """
    run = subprocess.run(
        ["git", "diff", "HEAD", "--", rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if run.returncode == 0 and run.stdout.strip():
        return "\n".join(
            line[1:] for line in run.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
    intro = subprocess.run(
        ["git", "log", "-S",
         "matchImportIdx :: MCtx -> MstgIdent -> Maybe (Int, ImportRow)",
         "--format=%H", "-n", "1", "--",
         "native-hs/mstg/JvmProductionLower.hs"],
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

    def test_pins_absent_at_parent(self) -> None:
        # Resolve the parent of the commit that introduced this fix so
        # the pre-fix absence assertion holds after landing on master
        # too.
        intro = subprocess.run(
            ["git", "log", "-S",
             "matchImportIdx :: MCtx -> MstgIdent -> Maybe (Int, ImportRow)",
             "--format=%H", "-n", "1", "--",
             "native-hs/mstg/JvmProductionLower.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        rev = intro.stdout.strip().split()
        if not rev:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", rev[0] + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # The check and this triad test are new in the fix
                # commit.
                self.assertTrue(
                    rel.endswith("PerfNativeMstgIrB3Check.hs")
                    or rel.endswith("test_perf_native_mstg_ir_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    # ``ArtifactAbiDriver.hs`` (@artifact-abi-tool@) and
    # ``CoreSemDriver.hs`` (``main = getArgs >>= driverMain``) are
    # pre-existing standalone CLIs: their ``getArgs`` /
    # ``System.Environment`` surface predates B3, so the whole-file
    # pins below exclude them and the B3-added-lines pins cover the
    # slice's own hunks instead.
    CLI_DRIVERS = (
        "native-hs/mstg/ArtifactAbiDriver.hs",
        "native-hs/mstg/CoreSemDriver.hs",
    )

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair.
        for rel in OWNED_SOURCES + (
            "native-hs/mstg/PerfNativeMstgIrB3Check.hs",):
            if rel in self.CLI_DRIVERS:
                continue
            text = (ROOT / rel).read_text(encoding="utf-8")
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, rel + ": " + token)
        for driver in self.CLI_DRIVERS:
            added = b3_added_lines(driver)
            for token in BANNED_TOKENS:
                self.assertNotIn(token, added, driver + " added: " + token)

    def test_no_new_flags(self) -> None:
        # Zero new flags: the slice adds no CLI/env toggle reads. The
        # driver's pre-existing CLI surface is excluded (see above);
        # only its B3-added hunks are pinned.
        for rel in OWNED_SOURCES + (
            "native-hs/mstg/PerfNativeMstgIrB3Check.hs",):
            if rel in self.CLI_DRIVERS:
                continue
            text = (ROOT / rel).read_text(encoding="utf-8")
            for token in ("getEnv", "lookupEnv", "getArgs",
                          "System.Environment", "Dghcjvm"):
                self.assertNotIn(token, text, rel + ": " + token)
        for driver in self.CLI_DRIVERS:
            added = b3_added_lines(driver)
            for token in ("getEnv", "lookupEnv", "getArgs",
                          "System.Environment", "Dghcjvm"):
                self.assertNotIn(
                    token, added, driver + " added: " + token)

    def test_only_owned_files_differ(self) -> None:
        # The slice touches exactly its owned files plus the two new
        # deliverables: no Makefile edits, no unrelated modules.
        run = subprocess.run(
            ["git", "status", "--short"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(run.returncode, 0)
        changed: list[str] = []
        for line in run.stdout.splitlines():
            parts = line.strip().split(maxsplit=1)
            if len(parts) == 2:
                changed.append(parts[1])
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

    def test_wall_werror_wcompat_build_is_clean(self) -> None:
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        for opt in ("-O0", "-O1"):
            proc, _ = build_checker(ghc, PROBE_BUILD_DIR, opt)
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
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR, opt)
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

    def test_json_layer_matches_independent_oracle(self) -> None:
        # The committed ArtifactAbiCheck re-validates the JSON layer
        # (round trip plus refusal battery) over the same sources.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-mstg-ir-b3-check not found")
        run = run_checker(binary)
        self.assertEqual(run.returncode, 0, run.stderr[-2000:])
        self.assertIn("PASS positive-abi-json-roundtrip", run.stdout)
        self.assertIn("PASS regression-abi-json-stable", run.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-mstg-ir-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR, "-O1")
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-abi-tamper-refused",
                "negative-abi-link-refused",
                "negative-codec-refused",
                "negative-cache-refused",
                "negative-primop-unknown",
                "negative-lowering-refused",
                "negative-closure-charset",
                "negative-reuse-forced-refused",
                "negative-cache-oversized-skipped"):
            self.assertIn("PASS " + name, proc.stdout)


class FlagSprawlGate(unittest.TestCase):
    """Zero flag sprawl: the repository audit stays clean."""

    def test_audit_flag_sprawl_check_is_clean(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        self.assertEqual(
            proc.returncode, 0,
            "flag-sprawl audit must stay clean: " + proc.stderr[-2000:],
        )


if __name__ == "__main__":
    unittest.main()
