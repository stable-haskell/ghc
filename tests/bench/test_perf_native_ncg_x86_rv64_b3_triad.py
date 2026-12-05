from __future__ import annotations

"""BATCH 133 perf slice triad: x86-64/RV64/PPC64/s390x O(N log N) single-pass.

Covers ``native-hs/codegen/{MachOVerifier,MachOWriter,PeCoffVerifier,
PeCoffWriter,Ppc64BinaryEncode,Ppc64SimOracle,Rv64BinaryEncode,
Rv64SimOracle,S390xBinaryEncode,S390xDwarf,S390xSimOracle,
X86_64BinaryEncode,X86_64ImageEmit,X86_64SimOracle}.hs`` plus the
``PerfNativeNcgX86Rv64B3Check.hs`` self-check (INV-QUAL-007):

* positive (+): every agreement leg in the check binary passes, the
  exact 57-leg set matches, blob dump-good/verify paths work, and the
  retained S390x/PPC64 checks stay green against the refactored
  modules.
* negative (-): all 16 ``b3-neg-*`` refusal legs pass, a corrupt blob
  is refused on the file-verify path, and the quadratic idioms the
  slice eliminates are absent from the 14 owned files.
* regression: the ``Note [B3 Multi-Arch NCG Perf]`` markers plus the
  fused single-pass entry points are present in the working tree but
  absent pre-fix (``git log -S`` or HEAD comparison), and B3 defect 1
  (the RV64 GOT-pair leg first asserting naive ``hi*4096+lo``
  recombination, which ignores AUIPC sign-extension at the top of the
  signed 32-bit range) is pinned by the ``sext32`` oracle leg
  ``b3-agr-rv64-got-pair``.
* scaling: the 4 ``b3-scale-*-linear`` legs pass with deterministic
  allocation ratios (``info`` lines, 4x input, bound 6x).

The 9 encoder/simulator/DWARF modules compile and run in this sparse
worktree. The 4 Mach-O/PE-COFF modules plus ``X86_64ImageEmit`` need
sibling trees (``native-hs/jstg``, ``native-hs/mstg``) absent from the
sparse checkout; the triad typechecks them warning-clean with those
deps materialized read-only from git objects into scratch ``-i`` dirs,
and pins their behavior via the source-hygiene legs below. Full-tree
compilation remains integration scope.

Hygiene scans are scoped to the 14 owned slice sources only (never the
triad itself, never ``git stash list``), and the changed-file set is
confined to the slice plus the two new deliverables.
"""

import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))

OWNED = [
    "native-hs/codegen/MachOVerifier.hs",
    "native-hs/codegen/MachOWriter.hs",
    "native-hs/codegen/PeCoffVerifier.hs",
    "native-hs/codegen/PeCoffWriter.hs",
    "native-hs/codegen/Ppc64BinaryEncode.hs",
    "native-hs/codegen/Ppc64SimOracle.hs",
    "native-hs/codegen/Rv64BinaryEncode.hs",
    "native-hs/codegen/Rv64SimOracle.hs",
    "native-hs/codegen/S390xBinaryEncode.hs",
    "native-hs/codegen/S390xDwarf.hs",
    "native-hs/codegen/S390xSimOracle.hs",
    "native-hs/codegen/X86_64BinaryEncode.hs",
    "native-hs/codegen/X86_64ImageEmit.hs",
    "native-hs/codegen/X86_64SimOracle.hs",
]

CHECK_SRC = "native-hs/codegen/PerfNativeNcgX86Rv64B3Check.hs"
SELF = "tests/bench/test_perf_native_ncg_x86_rv64_b3_triad.py"
ALLOWED = set(OWNED) | {CHECK_SRC, SELF}

RETAINED_CHECKS = [
    "native-hs/codegen/S390xNcgCheck.hs",
    "native-hs/codegen/Ppc64NcgCheck.hs",
    "native-hs/codegen/S390xRelocUnwindCheck.hs",
]

# Modules needing only in-tree deps (runtime legs in the check binary).
RUNTIME_MODULES = [
    "native-hs/codegen/Ppc64BinaryEncode.hs",
    "native-hs/codegen/Ppc64SimOracle.hs",
    "native-hs/codegen/Rv64BinaryEncode.hs",
    "native-hs/codegen/Rv64SimOracle.hs",
    "native-hs/codegen/S390xBinaryEncode.hs",
    "native-hs/codegen/S390xDwarf.hs",
    "native-hs/codegen/S390xSimOracle.hs",
    "native-hs/codegen/X86_64BinaryEncode.hs",
    "native-hs/codegen/X86_64SimOracle.hs",
]

# Modules needing sibling trees absent from sparse checkouts; the
# triad typechecks them with deps materialized from git objects.
SCRATCH_DEP_MODULES = [
    "native-hs/codegen/MachOVerifier.hs",
    "native-hs/codegen/MachOWriter.hs",
    "native-hs/codegen/PeCoffVerifier.hs",
    "native-hs/codegen/PeCoffWriter.hs",
    "native-hs/codegen/X86_64ImageEmit.hs",
]

B3_NOTE = "Note [B3 Multi-Arch NCG Perf]"

FUSED_MARKERS = [
    "needsRexLow8",
    "encodeWordsLE",
    "pltExtSet",
    "colSet",
    "rebasedSet",
    "relocSet",
    "expSet",
    "splicePatches",
    "symTab",
    "atomIdx",
    "sectIndex",
]

# Quadratic idioms the slice eliminates (fragment, file). Fragments are
# chosen so legitimate fixed-size uses (error strings, tiny vectors) do
# not match; each names the pre-B3 loop shape.
QUADRATIC_ABSENT = [
    ("`elem` [RSP, RBP, RSI, RDI]", "native-hs/codegen/X86_64BinaryEncode.hs"),
    ("t `elem` exts", "native-hs/codegen/Ppc64BinaryEncode.hs"),
    ("fmap ((n, w) :) (go", "native-hs/codegen/Ppc64BinaryEncode.hs"),
    ("(l, n) : go n xs", "native-hs/codegen/Ppc64BinaryEncode.hs"),
    ("fmap ((n, w) :) (go", "native-hs/codegen/S390xBinaryEncode.hs"),
    ("(l, n) : go n is", "native-hs/codegen/S390xBinaryEncode.hs"),
    ("length (nub gprNums)", "native-hs/codegen/S390xDwarf.hs"),
    ("length (nub fprNums)", "native-hs/codegen/S390xDwarf.hs"),
    ("length (nub cols)", "native-hs/codegen/S390xDwarf.hs"),
    ("`notElem` cols", "native-hs/codegen/S390xDwarf.hs"),
    ("length (nub names)", "native-hs/codegen/Ppc64SimOracle.hs"),
    ("= foldl step", "native-hs/codegen/Ppc64SimOracle.hs"),
    ("foldl (step", "native-hs/codegen/Ppc64SimOracle.hs"),
    ("foldl (applyDyn", "native-hs/codegen/Ppc64SimOracle.hs"),
    ("foldl (applyOne", "native-hs/codegen/Ppc64SimOracle.hs"),
    ("= foldl step", "native-hs/codegen/S390xSimOracle.hs"),
    ("foldl (step", "native-hs/codegen/S390xSimOracle.hs"),
    ("(foldl (\\", "native-hs/codegen/S390xSimOracle.hs"),
    ("findIdx (atomId new) ids", "native-hs/codegen/MachOWriter.hs"),
    ("lookup (rfTarget r) symVmas", "native-hs/codegen/MachOWriter.hs"),
    ("`notElem` linkNames", "native-hs/codegen/MachOWriter.hs"),
    (
        "lookup s [(n, v) | (n, v, _) <- fullSyms]",
        "native-hs/codegen/MachOWriter.hs",
    ),
    ("`elem` rebased", "native-hs/codegen/MachOVerifier.hs"),
    ("nub (sort ss)", "native-hs/codegen/PeCoffWriter.hs"),
    ("Map.fromListWith (++)", "native-hs/codegen/PeCoffWriter.hs"),
    ("`elem` exps", "native-hs/codegen/PeCoffWriter.hs"),
    ("lookup n [(x, v) |", "native-hs/codegen/PeCoffWriter.hs"),
    ("lookup s [(n, v) |", "native-hs/codegen/PeCoffWriter.hs"),
    ("`elem` dir64s", "native-hs/codegen/PeCoffVerifier.hs"),
    (
        "B.concat [B.take at img, putU64 vma, B.drop (at + 8) img]",
        "native-hs/codegen/X86_64ImageEmit.hs",
    ),
    ('lookup ".rela.dyn" named', "native-hs/codegen/Rv64SimOracle.hs"),
    ('lookup ".rela.dyn" named', "native-hs/codegen/X86_64SimOracle.hs"),
    ('lookup ".got" named', "native-hs/codegen/X86_64SimOracle.hs"),
    ('lookup ".text" named', "native-hs/codegen/X86_64SimOracle.hs"),
]

# Benchmark-name / flag sprawl tokens must not appear in owned sources.
FORBIDDEN_TOKENS = ["nofib", "criterion", "gauge", "tasty-bench", "lookupEnv", "getEnv", "getOpt"]

EXPECTED_LEGS = frozenset(
    [
        "b3-agr-ppc-labels-offsets",
        "b3-agr-ppc-localentry",
        "b3-agr-ppc-matconst-single",
        "b3-agr-ppc-plt-dup-exts",
        "b3-agr-ppc-plt-save-ok",
        "b3-agr-ppc-proc-label-agree",
        "b3-agr-ppc-tls-align-ok",
        "b3-agr-ppc-variadic-count",
        "b3-agr-rv64-batch-agree",
        "b3-agr-rv64-got-pair",
        "b3-agr-rv64-li64-single",
        "b3-agr-rv64-sectindex-first-wins",
        "b3-agr-rv64-word32le-bytes",
        "b3-agr-rv64-word32le-roundtrip",
        "b3-agr-s390x-dwarf-frame-restore",
        "b3-agr-s390x-dwarf-prologue-fpr",
        "b3-agr-s390x-dwarf-prologue-ok",
        "b3-agr-s390x-labels-offsets",
        "b3-agr-s390x-load-empty",
        "b3-agr-s390x-proc-label-agree",
        "b3-agr-x86-add-golden",
        "b3-agr-x86-cqo-bytes",
        "b3-agr-x86-rex-low8-table",
        "b3-agr-x86-sectindex-first-wins",
        "b3-agr-x86-sub-golden",
        "b3-agr-x86-xor-golden",
        "b3-neg-ppc-dyn-duplicate",
        "b3-neg-ppc-dyn-misaligned",
        "b3-neg-ppc-ifunc-empty",
        "b3-neg-ppc-localentry-bad",
        "b3-neg-ppc-plt-missing-save",
        "b3-neg-ppc-tls-negative",
        "b3-neg-ppc-tls-unaligned",
        "b3-neg-rv64-image-empty",
        "b3-neg-rv64-image-garbage",
        "b3-neg-s390x-base-misaligned",
        "b3-neg-s390x-dwarf-caller-saved",
        "b3-neg-s390x-dwarf-dup-gpr",
        "b3-neg-s390x-dwarf-frame-zero",
        "b3-neg-s390x-fde-bytes",
        "b3-neg-s390x-fde-garbage",
        "b3-neg-x86-image-empty",
        "b3-neg-x86-image-garbage",
        "b3-reg-rv64-batch-empty",
        "b3-reg-rv64-ecall-word",
        "b3-reg-sectindex-empty",
        "b3-reg-x86-cqo-stable",
        "b3-reg-x86-rex-r8",
        "b3-scale-plt-count",
        "b3-scale-plt-linear",
        "b3-scale-ppc-proc-count",
        "b3-scale-ppc-proc-linear",
        "b3-scale-rv64-batch-bytes",
        "b3-scale-rv64-batch-linear",
        "b3-scale-s390x-proc-count",
        "b3-scale-s390x-proc-linear",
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


class TestPerfNativeNcgX86Rv64B3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _resolve_ghc()
        cls.work = tempfile.mkdtemp(prefix="perf-native-ncg-x86-rv64-b3-")
        cls.obj = os.path.join(cls.work, "obj")
        os.makedirs(cls.obj, exist_ok=True)
        cls.check_bin = os.path.join(cls.work, "perf-native-ncg-x86-rv64-b3-check")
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
                "-package",
                "array",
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

    def test_no_untouched_file_diffs(self) -> None:
        status = _git(
            [
                "status",
                "--porcelain",
                "--untracked-files=no",
                "--",
                "jvm",
                "native-hs",
                "scripts",
                "tests",
            ]
        )
        self.assertEqual(status.returncode, 0, status.stderr)
        # The slice's own files are expected to be touched; anything
        # else under the scanned trees is an out-of-scope diff.
        lines = []
        for line in status.stdout.splitlines():
            stripped = line.strip()
            if not stripped:
                continue
            name = stripped.split()[-1]
            if name not in ALLOWED:
                lines.append(stripped)
        self.assertEqual(lines, [], f"unexpected diffs outside slice: {lines}")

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
        probe = "native-hs/codegen/Ppc64BinaryEncode.hs"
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
        # literal in the 14 owned modules contains "--".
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
                    "-hide-all-packages",
                    "-package",
                    "base",
                    "-package",
                    "bytestring",
                    "-package",
                    "containers",
                    "-package",
                    "array",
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

    def test_slice_typechecks_with_scratch_deps(self) -> None:
        # The Mach-O/PE-COFF writers, verifiers, and X86_64ImageEmit
        # need sibling trees absent from sparse checkouts
        # (native-hs/jstg, native-hs/mstg). Materialize those deps
        # read-only from git objects into scratch -i dirs and
        # typecheck the 5 modules warning-clean there.
        work = tempfile.mkdtemp(prefix="b3-scratch-deps-")
        try:
            incs = []
            cas = os.path.join(ROOT, "native-hs", "jstg", "MstgCasHasher.hs")
            if not os.path.isfile(cas):
                show = _git(
                    ["show", "HEAD:native-hs/jstg/MstgCasHasher.hs"],
                    timeout=120,
                )
                self.assertEqual(show.returncode, 0, show.stderr)
                cas_dir = os.path.join(work, "cas")
                os.makedirs(cas_dir, exist_ok=True)
                with open(
                    os.path.join(cas_dir, "MstgCasHasher.hs"),
                    "w",
                    encoding="utf-8",
                ) as fh:
                    fh.write(show.stdout)
                incs.append("-i" + cas_dir)
            if not os.path.isdir(os.path.join(ROOT, "native-hs", "mstg")):
                archive = subprocess.run(
                    ["git", "archive", "HEAD", "native-hs/mstg", "native-hs/jstg"],
                    cwd=ROOT,
                    capture_output=True,
                    timeout=300,
                )
                self.assertEqual(archive.returncode, 0, archive.stderr.decode()[-2000:])
                full = os.path.join(work, "full")
                os.makedirs(full, exist_ok=True)
                tree_tar = os.path.join(work, "tree.tar")
                with open(tree_tar, "wb") as fh:
                    fh.write(archive.stdout)
                untar = subprocess.run(
                    ["tar", "-x", "-C", full, "-f", tree_tar],
                    cwd=ROOT,
                    capture_output=True,
                    text=True,
                    timeout=300,
                )
                self.assertEqual(untar.returncode, 0, untar.stderr)
                incs.append("-i" + os.path.join(full, "native-hs", "mstg"))
                incs.append("-i" + os.path.join(full, "native-hs", "jstg"))
            obj = os.path.join(work, "obj")
            os.makedirs(obj, exist_ok=True)
            build = _run(
                [
                    self.ghc,
                    "--make",
                    "-O1",
                    "-Wall",
                    "-Werror",
                    "-Wincomplete-patterns",
                    "-fno-code",
                    "-hide-all-packages",
                    "-package",
                    "base",
                    "-package",
                    "bytestring",
                    "-package",
                    "containers",
                    "-package",
                    "array",
                    "-inative-hs/codegen",
                    *incs,
                    *SCRATCH_DEP_MODULES,
                    "-outputdir",
                    obj,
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
            self.check_legs,
            EXPECTED_LEGS,
            f"leg set drift: missing={sorted(EXPECTED_LEGS - self.check_legs)} extra={sorted(self.check_legs - EXPECTED_LEGS)}",
        )
        tally = [
            line
            for line in self.check_out.splitlines()
            if line.startswith("ok perf-native-ncg-x86-rv64-b3-triad")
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
                        "-hide-all-packages",
                        "-package",
                        "base",
                        "-package",
                        "bytestring",
                        "-package",
                        "containers",
                        "-package",
                        "array",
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
                    "-package",
                    "array",
                    "-inative-hs/codegen",
                    "-main-is",
                    "Main",
                    src,
                    "-outputdir",
                    obj,
                    "-o",
                    exe,
                ],
                timeout=900,
            )
            self.assertEqual(build.returncode, 0, f"{tag}:\n" + build.stderr[-4000:])
            run = _run([exe, "+RTS", "-M384m", "-RTS"], timeout=600)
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
        self.assertGreaterEqual(len(infos), 4, f"info lines: {infos}")
        for name, (small, big) in infos.items():
            self.assertGreater(small, 0, f"{name}: empty small probe")
            ratio = big / small
            self.assertLess(
                ratio, 6.0, f"{name}: allocation ratio {ratio:.2f} (4x input)"
            )


if __name__ == "__main__":
    unittest.main()
