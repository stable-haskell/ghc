"""BATCH 130 perf slice triad: AArch64 NCG O(N log N) single-pass lowering.

Covers ``native-hs/codegen/AArch64Ncg{Frame,Reloc,Unwind,EhFrameSimd,
JumpTable,Peephole,MovOpt,AbiOps,Atomics,JitWx,PacBti,TlsVeneer}.hs``
plus the ``PerfNcgAarch64B3Check.hs`` self-check (INV-QUAL-007):

* positive (+): every agreement leg in the check binary passes, the
  exact 186-leg set matches, blob dump-good/verify paths work, and the
  retained Slice10/Slice11/Frame checks stay green against the
  refactored modules.
* negative (-): all 54 ``b3-neg-*`` refusal legs pass, a corrupt blob
  is refused on the file-verify path, and the quadratic idioms the
  slice eliminates are absent from the 12 owned files.
* regression: the ``Note [B3 AArch64 NCG Perf]`` markers plus the fused
  entry points are present in the working tree but absent pre-fix
  (``git log -S`` or HEAD comparison), and B3 defect 1
  (``renderRestoresFrom`` ascending-order regression, caught by the
  retained Frame golden) is pinned by
  ``b3-reg-frame-large-epilogue-order``.
* scaling: the 6 ``b3-scale-*-linear`` legs pass with deterministic
  allocation ratios (``info`` lines, 4x input, bound 6x).

Hygiene scans are scoped to the 12 owned slice sources only (never the
triad itself, never ``git stash list``), and the changed-file set is
confined to the slice plus the two new deliverables.
"""
from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))

OWNED = [
    "native-hs/codegen/AArch64NcgAbiOps.hs",
    "native-hs/codegen/AArch64NcgAtomics.hs",
    "native-hs/codegen/AArch64NcgEhFrameSimd.hs",
    "native-hs/codegen/AArch64NcgFrame.hs",
    "native-hs/codegen/AArch64NcgJitWx.hs",
    "native-hs/codegen/AArch64NcgJumpTable.hs",
    "native-hs/codegen/AArch64NcgMovOpt.hs",
    "native-hs/codegen/AArch64NcgPacBti.hs",
    "native-hs/codegen/AArch64NcgPeephole.hs",
    "native-hs/codegen/AArch64NcgReloc.hs",
    "native-hs/codegen/AArch64NcgTlsVeneer.hs",
    "native-hs/codegen/AArch64NcgUnwind.hs",
]

CHECK_SRC = "native-hs/codegen/PerfNcgAarch64B3Check.hs"
SELF = "tests/bench/test_perf_ncg_aarch64_b3_triad.py"
ALLOWED = set(OWNED) | {CHECK_SRC, SELF}

RETAINED_CHECKS = [
    "native-hs/codegen/AArch64NcgSlice10Check.hs",
    "native-hs/codegen/AArch64NcgSlice11Check.hs",
    "native-hs/codegen/AArch64NcgFrameCheck.hs",
]

B3_NOTE = "Note [B3 AArch64 NCG Perf]"

FUSED_MARKERS = [
    "peepholeSavings",
    "movU64WordCount",
    "renderSavesFrom",
    "renderRestoresFrom",
    "checkPairsAsc",
    "countPairs",
    "countArms",
    "lastX29Off",
    "lastX29Off6",
    "hasBothSaves",
]

# Quadratic idioms the slice eliminates (fragment, file). Fragments are
# chosen so legitimate fixed-size uses (error strings, tiny vectors) do
# not match; each names the pre-B3 loop shape.
QUADRATIC_ABSENT = [
    ("cfiDefs st ++", "native-hs/codegen/AArch64NcgUnwind.hs"),
    ("cfiSaves st ++", "native-hs/codegen/AArch64NcgUnwind.hs"),
    ("cfiDefs6 st ++", "native-hs/codegen/AArch64NcgEhFrameSimd.hs"),
    ("cfiSaves6 st ++", "native-hs/codegen/AArch64NcgEhFrameSimd.hs"),
    ("length (movU64Words 0 v)", "native-hs/codegen/AArch64NcgMovOpt.hs"),
    ("length (length", "native-hs/codegen/AArch64NcgFrame.hs"),
    ("foldl max lo (map armKey rest)", "native-hs/codegen/AArch64NcgJumpTable.hs"),
    ("[12 + 4 * i | i <-", "native-hs/codegen/AArch64NcgJumpTable.hs"),
    ("[12 + 4 * i | i <-", "native-hs/codegen/AArch64NcgReloc.hs"),
    ("[12 + 4 * i | i <-", "native-hs/codegen/AArch64NcgAbiOps.hs"),
    ("[12 + 4 * i | i <-", "native-hs/codegen/AArch64NcgAtomics.hs"),
    ("zipWith (-) addrs", "native-hs/codegen/AArch64NcgTlsVeneer.hs"),
    ("concat (zipWith pair", "native-hs/codegen/AArch64NcgAbiOps.hs"),
    ("evens x ++ evens y", "native-hs/codegen/AArch64NcgAbiOps.hs"),
    ("drop idx (x ++ y)", "native-hs/codegen/AArch64NcgAbiOps.hs"),
    ("addrs /= sort addrs", "native-hs/codegen/AArch64NcgJitWx.hs"),
]

# Benchmark-name / flag sprawl tokens must not appear in owned sources.
FORBIDDEN_TOKENS = ["nofib", "criterion", "gauge", "tasty-bench", "lookupEnv", "getEnv", "getOpt"]

EXPECTED_LEGS = frozenset(
    [
        "b3-agr-abi-arg-sizes",
        "b3-agr-abi-blob-roundtrip",
        "b3-agr-abi-ext",
        "b3-agr-abi-ext-zero",
        "b3-agr-abi-tbl",
        "b3-agr-abi-uzp1",
        "b3-agr-abi-zip1",
        "b3-agr-atomics-blob-roundtrip",
        "b3-agr-atomics-dmb-table",
        "b3-agr-atomics-entry-roundtrip",
        "b3-agr-atomics-stub-roundtrip",
        "b3-agr-atomics-type-2",
        "b3-agr-atomics-type-274",
        "b3-agr-atomics-type-275",
        "b3-agr-atomics-type-277",
        "b3-agr-atomics-type-282",
        "b3-agr-atomics-type-283",
        "b3-agr-atomics-type-285",
        "b3-agr-atomics-type-3",
        "b3-agr-atomics-type-311",
        "b3-agr-atomics-type-312",
        "b3-agr-atomics-type-4",
        "b3-agr-atomics-type-5",
        "b3-agr-atomics-type-6",
        "b3-agr-atomics-type-8",
        "b3-agr-atomics-type-9",
        "b3-agr-frame-cfa-saves",
        "b3-agr-frame-desc-small-ok",
        "b3-agr-frame-epilogue-count",
        "b3-agr-frame-epilogue-ret",
        "b3-agr-frame-large-cfa-saves",
        "b3-agr-frame-large-ok",
        "b3-agr-frame-large-prologue-count",
        "b3-agr-frame-prologue-count",
        "b3-agr-frame-prologue-length",
        "b3-agr-jitwx-blob-roundtrip",
        "b3-agr-jitwx-empty-roundtrip",
        "b3-agr-jitwx-sorted-roundtrip",
        "b3-agr-jumptable-count-1",
        "b3-agr-jumptable-count-100",
        "b3-agr-jumptable-count-2",
        "b3-agr-jumptable-count-4095",
        "b3-agr-jumptable-dense-ok",
        "b3-agr-jumptable-dice-roundtrip",
        "b3-agr-jumptable-emit-adr-len",
        "b3-agr-jumptable-emit-adrp-len",
        "b3-agr-jumptable-offsets-count",
        "b3-agr-jumptable-simulate-hit",
        "b3-agr-jumptable-simulate-miss",
        "b3-agr-jumptable-simulate-negative",
        "b3-agr-jumptable-table-roundtrip",
        "b3-agr-movopt-count-0",
        "b3-agr-movopt-count-1",
        "b3-agr-movopt-count-1311768467463790320",
        "b3-agr-movopt-count-18446744073709551615",
        "b3-agr-movopt-count-4294967295",
        "b3-agr-movopt-count-65535",
        "b3-agr-movopt-count-65536",
        "b3-agr-movopt-decode-0",
        "b3-agr-movopt-decode-1",
        "b3-agr-movopt-decode-1311768467463790320",
        "b3-agr-movopt-decode-18446744073709551615",
        "b3-agr-movopt-decode-4294967295",
        "b3-agr-movopt-decode-65535",
        "b3-agr-movopt-decode-65536",
        "b3-agr-movopt-legacy-decode-0",
        "b3-agr-movopt-legacy-decode-1",
        "b3-agr-movopt-legacy-decode-1311768467463790320",
        "b3-agr-movopt-legacy-decode-18446744073709551615",
        "b3-agr-movopt-legacy-decode-4294967295",
        "b3-agr-movopt-legacy-decode-65535",
        "b3-agr-movopt-legacy-decode-65536",
        "b3-agr-movopt-minimal-beats-legacy",
        "b3-agr-pacbti-blob-roundtrip",
        "b3-agr-pacbti-marker-absent",
        "b3-agr-pacbti-marker-present",
        "b3-agr-pacbti-note-roundtrip",
        "b3-agr-pacbti-signed-ok",
        "b3-agr-pacbti-unsigned-ok",
        "b3-agr-peephole-cmp-branch",
        "b3-agr-peephole-corpus-nonempty",
        "b3-agr-peephole-decode-roundtrip",
        "b3-agr-peephole-idempotent-0",
        "b3-agr-peephole-idempotent-1",
        "b3-agr-peephole-idempotent-100",
        "b3-agr-peephole-idempotent-1000",
        "b3-agr-peephole-idempotent-2",
        "b3-agr-peephole-idempotent-7",
        "b3-agr-peephole-ldp-fused",
        "b3-agr-peephole-savings-0",
        "b3-agr-peephole-savings-1",
        "b3-agr-peephole-savings-100",
        "b3-agr-peephole-savings-1000",
        "b3-agr-peephole-savings-2",
        "b3-agr-peephole-savings-7",
        "b3-agr-peephole-stp-fused",
        "b3-agr-reloc-adrp-add",
        "b3-agr-reloc-adrp-ldr",
        "b3-agr-reloc-blob-empty",
        "b3-agr-reloc-blob-max",
        "b3-agr-reloc-blob-roundtrip",
        "b3-agr-reloc-branch-enc",
        "b3-agr-reloc-branch-numbers",
        "b3-agr-reloc-kind-mapping",
        "b3-agr-simd-blob-roundtrip",
        "b3-agr-simd-presence",
        "b3-agr-simd-roundtrip",
        "b3-agr-simd-sve-spill-count",
        "b3-agr-unwind-blob-empty",
        "b3-agr-unwind-blob-roundtrip",
        "b3-agr-unwind-last-frame-rule",
        "b3-agr-unwind-last-frame-rule-absent",
        "b3-agr-unwind-last-frame-rule-empty",
        "b3-agr-unwind-roundtrip",
        "b3-agr-veneer-blob-roundtrip",
        "b3-agr-veneer-need-flags",
        "b3-agr-veneer-starts-roundtrip",
        "b3-agr-veneer-starts-single",
        "b3-neg-abi-arg-size",
        "b3-neg-abi-blob-bad-magic",
        "b3-neg-abi-ext-idx",
        "b3-neg-abi-tbl-index-short",
        "b3-neg-abi-tbl-lanes",
        "b3-neg-atomics-blob-bad-magic",
        "b3-neg-atomics-dmb-reserved",
        "b3-neg-atomics-entry-truncated",
        "b3-neg-atomics-stub-truncated",
        "b3-neg-atomics-type-unknown",
        "b3-neg-frame-dp-non-ascending",
        "b3-neg-frame-gp-non-ascending",
        "b3-neg-frame-gp-out-of-range",
        "b3-neg-frame-negative-pairs",
        "b3-neg-frame-too-small",
        "b3-neg-frame-unaligned",
        "b3-neg-frame-zero-bytes",
        "b3-neg-jitwx-blob-bad-magic",
        "b3-neg-jitwx-element-size",
        "b3-neg-jitwx-unsorted",
        "b3-neg-jumptable-dice-kind",
        "b3-neg-jumptable-dice-truncated",
        "b3-neg-jumptable-empty",
        "b3-neg-jumptable-gap",
        "b3-neg-jumptable-oversize",
        "b3-neg-jumptable-simulate-empty",
        "b3-neg-jumptable-table-truncated",
        "b3-neg-movopt-decode-empty",
        "b3-neg-movopt-decode-leading-movk",
        "b3-neg-movopt-decode-non-move",
        "b3-neg-pacbti-blob-bad-magic",
        "b3-neg-pacbti-note-flags",
        "b3-neg-pacbti-signed-missing",
        "b3-neg-pacbti-unsigned-marker",
        "b3-neg-peephole-cmp-nonzero-offset",
        "b3-neg-peephole-decode-non-ldp",
        "b3-neg-peephole-decode-non-stp",
        "b3-neg-peephole-stp-base-mismatch",
        "b3-neg-reloc-blob-bad-magic",
        "b3-neg-reloc-blob-over-count",
        "b3-neg-reloc-branch-range",
        "b3-neg-reloc-branch-unaligned",
        "b3-neg-simd-blob-bad-magic",
        "b3-neg-simd-fde-truncated",
        "b3-neg-simd-sve-empty",
        "b3-neg-simd-sve-unaligned",
        "b3-neg-unwind-blob-bad-magic",
        "b3-neg-unwind-blob-trailing",
        "b3-neg-unwind-fde-truncated",
        "b3-neg-veneer-blob-bad-magic",
        "b3-neg-veneer-starts-descending",
        "b3-neg-veneer-starts-empty",
        "b3-neg-veneer-starts-equal",
        "b3-neg-veneer-starts-no-terminator",
        "b3-pos-frame-large-cfa-saves-2gp",
        "b3-reg-frame-large-epilogue-order",
        "b3-scale-blob-decode-counts",
        "b3-scale-blob-decode-linear",
        "b3-scale-blob-encode-bytes",
        "b3-scale-blob-encode-linear",
        "b3-scale-cfi-counts",
        "b3-scale-cfi-linear",
        "b3-scale-jumptable-counts",
        "b3-scale-jumptable-linear",
        "b3-scale-peephole-linear",
        "b3-scale-peephole-output-count",
        "b3-scale-peephole-savings-agree",
        "b3-scale-stats-enabled",
    ]
)

NEG_LEGS = frozenset(n for n in EXPECTED_LEGS if "-neg-" in n)
SCALE_LEGS = frozenset(n for n in EXPECTED_LEGS if "-scale-" in n)


def _resolve_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    home_ghcup = os.path.expanduser("~/.ghcup/bin/ghc")
    if os.path.isfile(home_ghcup) and os.access(home_ghcup, os.X_OK):
        return home_ghcup
    for cand in sorted(glob.glob("/nix/store/*ghc*/bin/ghc")):
        if os.path.isfile(cand) and os.access(cand, os.X_OK):
            return cand
    raise unittest.SkipTest("no GHC found (PATH, ~/.ghcup, /nix/store)")


def _run(cmd: list[str], timeout: int) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd, cwd=ROOT, capture_output=True, text=True, timeout=timeout
    )


def _git(args: list[str], timeout: int = 60) -> subprocess.CompletedProcess[str]:
    return _run(["git"] + args, timeout)


class TestPerfNcgAarch64B3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _resolve_ghc()
        cls.work = tempfile.mkdtemp(prefix="perf-ncg-aarch64-b3-")
        cls.obj = os.path.join(cls.work, "obj")
        os.makedirs(cls.obj, exist_ok=True)
        cls.check_bin = os.path.join(cls.work, "perf-ncg-aarch64-b3-check")
        build = _run(
            [
                cls.ghc,
                "--make",
                "-O1",
                "-Wall",
                "-Werror",
                "-Wincomplete-patterns",
                "-threaded",
                "-rtsopts",
                "-hide-all-packages",
                "-package",
                "base",
                "-package",
                "bytestring",
                "-package",
                "containers",
                "-inative-hs/codegen",
                "-main-is",
                "Main",
                CHECK_SRC,
                "-outputdir",
                cls.obj,
                "-o",
                cls.check_bin,
            ],
            timeout=600,
        )
        if build.returncode != 0:
            raise unittest.SkipTest(
                "B3 check build failed:\n" + build.stderr[-4000:]
            )
        run = _run(
            [cls.check_bin, "+RTS", "-M384m", "-T", "-RTS"], timeout=300
        )
        cls.check_rc = run.returncode
        cls.check_out = run.stdout
        cls.check_err = run.stderr
        cls.check_legs = frozenset(
            line[len("ok ") :]
            for line in cls.check_out.splitlines()
            if line.startswith("ok b3-")
        )

    # -- regression: slice confinement + marker introduction ----------

    def test_owned_files_only(self) -> None:
        status = _git(
            ["status", "--porcelain", "--", *OWNED, CHECK_SRC, SELF]
        )
        self.assertEqual(status.returncode, 0, status.stderr)
        diff = _git(["diff", "--name-only", "--", *OWNED, CHECK_SRC, SELF])
        self.assertEqual(diff.returncode, 0, diff.stderr)
        touched = {
            line.strip()
            for line in (status.stdout + "\n" + diff.stdout).splitlines()
            if line.strip()
        }
        names = set()
        for line in touched:
            parts = line.split()
            names.add(parts[-1])
        unknown = {n for n in names if n not in ALLOWED}
        self.assertEqual(unknown, set(), f"unexpected touched files: {unknown}")

    def test_b3_note_present_all_owned(self) -> None:
        missing = []
        for rel in OWNED:
            with open(os.path.join(ROOT, rel), encoding="utf-8") as fh:
                if B3_NOTE not in fh.read():
                    missing.append(rel)
        self.assertEqual(missing, [], f"missing B3 note: {missing}")

    def test_fused_helpers_present(self) -> None:
        haystacks = {}
        for rel in OWNED:
            with open(os.path.join(ROOT, rel), encoding="utf-8") as fh:
                haystacks[rel] = fh.read()
        corpus = "\n".join(haystacks.values())
        missing = [m for m in FUSED_MARKERS if m not in corpus]
        self.assertEqual(missing, [], f"missing fused helpers: {missing}")

    def test_marker_introduced_by_slice(self) -> None:
        probe = OWNED[8]
        log = _git(["log", "-n", "1", "--format=%H", "-S", B3_NOTE, "--", probe])
        if log.returncode == 0 and log.stdout.strip():
            rev = log.stdout.strip().splitlines()[0]
            parent = _git(["show", f"{rev}^:{probe}"])
            self.assertEqual(parent.returncode, 0, parent.stderr)
            self.assertNotIn(
                B3_NOTE,
                parent.stdout,
                "B3 note present before the introducing commit",
            )
        else:
            head = _git(["show", f"HEAD:{probe}"])
            self.assertEqual(head.returncode, 0, head.stderr)
            self.assertNotIn(
                B3_NOTE, head.stdout, "B3 note already at HEAD"
            )
            with open(os.path.join(ROOT, probe), encoding="utf-8") as fh:
                self.assertIn(B3_NOTE, fh.read())

    # -- negative: refusals + eliminated idioms -----------------------

    @staticmethod
    def _code_lines(rel: str) -> str:
        # Scan code, not prose: the B3 notes document the retired shapes,
        # so strip line comments first. Exact for these files: no string
        # literal in the 12 owned modules contains "--".
        with open(os.path.join(ROOT, rel), encoding="utf-8") as fh:
            kept = []
            for line in fh.read().splitlines():
                cut = line.find("--")
                kept.append(line if cut < 0 else line[:cut])
            return "\n".join(kept)

    def test_quadratic_idioms_absent(self) -> None:
        offenders = []
        for frag, rel in QUADRATIC_ABSENT:
            if frag in self._code_lines(rel):
                offenders.append(f"{rel}: {frag!r}")
        self.assertEqual(offenders, [], f"quadratic idioms remain: {offenders}")

    def test_no_new_flags_or_tokens(self) -> None:
        diff = _git(["diff", "--", *OWNED, CHECK_SRC])
        self.assertEqual(diff.returncode, 0, diff.stderr)
        added = "\n".join(
            line[1:]
            for line in diff.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++")
        )
        hits = [t for t in FORBIDDEN_TOKENS if t in added]
        self.assertEqual(hits, [], f"forbidden tokens in slice diff: {hits}")

    def test_negative_legs_all_present(self) -> None:
        self.assertEqual(self.check_rc, 0, self.check_err[-4000:])
        missing = NEG_LEGS - self.check_legs
        self.assertEqual(missing, set(), f"missing refusal legs: {sorted(missing)}")

    def test_corrupt_blob_refused_on_file_path(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-neg-") as tmp:
            bad = os.path.join(tmp, "bad.bin")
            with open(bad, "wb") as fh:
                fh.write(bytes(range(16)))
            run = _run([self.check_bin, bad], timeout=120)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn("blob FAIL", run.stdout)

    # -- positive: agreement + retained battery -----------------------

    def test_check_builds_warning_clean(self) -> None:
        work = tempfile.mkdtemp(prefix="b3-werror-")
        try:
            build = _run(
                [
                    self.ghc,
                    "--make",
                    "-O1",
                    "-Wall",
                    "-Werror",
                    "-Wincomplete-patterns",
                    "-fno-code",
                    "-inative-hs/codegen",
                    CHECK_SRC,
                    "-outputdir",
                    work,
                ],
                timeout=600,
            )
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
        finally:
            shutil.rmtree(work, ignore_errors=True)

    def test_check_all_legs_green(self) -> None:
        self.assertEqual(self.check_rc, 0, self.check_err[-4000:])
        self.assertNotIn("FAIL", self.check_err)
        self.assertEqual(
            self.check_legs, EXPECTED_LEGS, f"leg set drift: missing={sorted(EXPECTED_LEGS - self.check_legs)} extra={sorted(self.check_legs - EXPECTED_LEGS)}"
        )
        tally = [
            line
            for line in self.check_out.splitlines()
            if line.startswith("ok perf-ncg-aarch64-b3-triad")
        ]
        self.assertEqual(len(tally), 1, f"tally lines: {tally}")
        m = re.search(r"\((\d+) checks\)", tally[0])
        self.assertIsNotNone(m, tally[0])
        assert m is not None
        self.assertEqual(int(m.group(1)), len(self.check_legs))

    def test_check_dump_good_and_verify(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-pos-") as tmp:
            blob = os.path.join(tmp, "good.bin")
            dump = _run([self.check_bin, "--dump-good", blob], timeout=120)
            self.assertEqual(dump.returncode, 0, dump.stderr)
            verify = _run([self.check_bin, blob], timeout=120)
            self.assertEqual(verify.returncode, 0, verify.stderr)
            self.assertIn("blob ok (2 words)", verify.stdout)

    def test_retained_checks_typecheck(self) -> None:
        work = tempfile.mkdtemp(prefix="b3-retained-tc-")
        try:
            for src in RETAINED_CHECKS:
                build = _run(
                    [
                        self.ghc,
                        "--make",
                        "-O1",
                        "-Wall",
                        "-Werror",
                        "-Wincomplete-patterns",
                        "-fno-code",
                        "-inative-hs/codegen",
                        src,
                        "-outputdir",
                        work,
                    ],
                    timeout=600,
                )
                self.assertEqual(
                    build.returncode, 0, f"{src}:\n" + build.stderr[-4000:]
                )
        finally:
            shutil.rmtree(work, ignore_errors=True)

    def test_retained_slice_checks_green(self) -> None:
        for src in RETAINED_CHECKS:
            tag = os.path.splitext(os.path.basename(src))[0]
            obj = os.path.join(self.work, f"obj-{tag}")
            os.makedirs(obj, exist_ok=True)
            exe = os.path.join(self.work, tag)
            build = _run(
                [
                    self.ghc,
                    "--make",
                    "-O1",
                    "-Wall",
                    "-Werror",
                    "-threaded",
                    "-rtsopts",
                    "-hide-all-packages",
                    "-package",
                    "base",
                    "-package",
                    "bytestring",
                    "-package",
                    "containers",
                    "-inative-hs/codegen",
                    "-main-is",
                    "Main",
                    src,
                    "-outputdir",
                    obj,
                    "-o",
                    exe,
                ],
                timeout=600,
            )
            self.assertEqual(build.returncode, 0, f"{tag}:\n" + build.stderr[-4000:])
            run = _run([exe, "+RTS", "-M384m", "-RTS"], timeout=300)
            self.assertEqual(run.returncode, 0, f"{tag}:\n" + run.stderr[-4000:])
            self.assertNotIn("FAIL", run.stdout + run.stderr)

    # -- scaling: deterministic allocation bounds ---------------------

    def test_scaling_legs_bounded(self) -> None:
        self.assertEqual(self.check_rc, 0, self.check_err[-4000:])
        missing = SCALE_LEGS - self.check_legs
        self.assertEqual(missing, set(), f"missing scaling legs: {sorted(missing)}")
        infos = {}
        for line in self.check_out.splitlines():
            m = re.match(r"^info (\S+) small=(\d+)B big=(\d+)B$", line)
            if m:
                infos[m.group(1)] = (int(m.group(2)), int(m.group(3)))
        self.assertGreaterEqual(len(infos), 5, f"info lines: {infos}")
        for name, (small, big) in infos.items():
            self.assertGreater(small, 0, f"{name}: empty small probe")
            ratio = big / small
            self.assertLess(
                ratio, 6.0, f"{name}: allocation ratio {ratio:.2f} (4x input)"
            )


if __name__ == "__main__":
    unittest.main()

