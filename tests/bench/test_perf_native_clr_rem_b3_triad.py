# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the performance slice
(perf/native-clr-rem-b3).

Haskell O(N log N) single-pass optimization of the live-CLR and NoFib
kernel builders under ``native-hs/clr/``: strict single-pass builders,
``ShowS``/difference-list splices, reverse-cons accumulation, and
strict ``foldl'``/``Set``/``Map`` indexes replace quadratic ``(++)``
chains, repeated ``length`` traversals, and repeated linear name scans,
with deterministic CIL/CLR/NoFib bytes and fail-closed refusal
behavior preserved.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/clr/PerfNativeClrRemB3Check.hs``):

* regression: every B3 helper this slice adds is pinned present in
  source (``snocB3``/``appendB3`` plus ``colOrderValsB3``,
  ``tagB3``, ``spawnInstrsB3``, ``concFieldsB3``/``concFields3B3``,
  ``buildConstsB3``, ``programCountB3``, ``programNameSetB3``,
  ``memberProgramB3``, ``nofibKernelIndexB3``, ``lookupNofibB3``);
  the ``Note [B3 Native Clr Rem Perf]`` block is defined once in
  ``ClrNofibLiveExe.hs`` with a matching ``See Note`` in every owned
  module; HEAD-vs-worktree parity pins every ``\\n``-terminated
  output literal and every kernel assembly call site unchanged.
* positive (+): the check binary builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all asserts pass -- exact kernel
  counts, stdout literals, ``Run``/``PrintOracle`` shapes, the
  restructured ``ColOrder``/``JPO``/``JPA`` bodies, lookup/index
  agreement, successful ``liveAsmFor`` bundles for all 12 NoFib
  kernels, and the O(N) scaling leg (4x corpus well under the 8x
  bound).
* negative (-): misses, duplicates, arity mismatches, and bad
  constants fail closed -- empty/unknown lookups give ``Nothing``/
  ``False``, duplicate entries give ``Nothing``/``Left``, arity
  mismatches give the byte-identical legacy refusal, and the owned
  sources gain zero new ``--`` flags.

Run::

    python3 -m unittest -v tests.bench.test_perf_native_clr_rem_b3_triad

The source-shape and parity legs need no toolchain. The slice gate
leg rebuilds the ``perf-native-clr-rem-b3-check`` binary with
``-Wall -Werror -Wincomplete-patterns -O0`` and runs it, asserting
the exact triad tally.
"""

from __future__ import annotations

import glob
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
CLR = REPO / "native-hs" / "clr"
CHECK = CLR / "PerfNativeClrRemB3Check.hs"
TRIAD = Path(__file__).resolve()

#: Implementation files this slice edits, plus the new verifier and
#: this triad test.
EDITED = [
    CLR / "ClrLiveKernelsTier1.hs",
    CLR / "ClrLiveKernelsTier2.hs",
    CLR / "ClrLiveKernelsTier2b.hs",
    CLR / "ClrLiveKernelsTier3.hs",
    CLR / "ClrLiveKernelsTier4.hs",
    CLR / "ClrLiveNofibCorpus.hs",
    CLR / "ClrLiveNofibKernels.hs",
    CLR / "ClrNofibLiveExe.hs",
    CHECK,
]

#: Files this slice may touch (eight implementation files plus the new
#: check and this triad test).
OWNED = {
    "native-hs/clr/ClrLiveKernelsTier1.hs",
    "native-hs/clr/ClrLiveKernelsTier2.hs",
    "native-hs/clr/ClrLiveKernelsTier2b.hs",
    "native-hs/clr/ClrLiveKernelsTier3.hs",
    "native-hs/clr/ClrLiveKernelsTier4.hs",
    "native-hs/clr/ClrLiveNofibCorpus.hs",
    "native-hs/clr/ClrLiveNofibKernels.hs",
    "native-hs/clr/ClrNofibLiveExe.hs",
    "native-hs/clr/PerfNativeClrRemB3Check.hs",
    "tests/bench/test_perf_native_clr_rem_b3_triad.py",
}

#: The single new Note this slice defines (canonical home:
#: ``ClrNofibLiveExe.hs``).
NEW_NOTES = ["B3 Native Clr Rem Perf"]

#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "perf(native-clr-rem-b3):"
#: The exact triad tally asserted by the gate binary.
EXPECTED_TALLY = "tally: asserts=84 failed=0"


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001)."""
    candidates: list[str] = []
    env_ghc = os.environ.get("GHC")
    if env_ghc:
        candidates.append(env_ghc)
    found = which("ghc")
    if found:
        candidates.append(found)
    candidates.extend(
        sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc"))
    )
    for candidate in candidates:
        try:
            proc = subprocess.run([candidate, "--version"],
                                  capture_output=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0 and "9.14" in (
                (proc.stdout or b"").decode("utf-8", "replace")):
            return candidate
    return None


PINNED_GHC = find_pinned_ghc()


def slice_rev() -> str:
    """The slice intro commit hash, or "" when absent (pre-commit)."""
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", f"--grep=^{SLICE_PREFIX}",
             "--format=%H"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    if proc.returncode != 0:
        return ""
    return proc.stdout.strip()


def touched_paths() -> list[str] | None:
    """Paths touched by the slice commit, or None when the commit is
    absent (callers fall back to ``git status``)."""
    rev = slice_rev()
    if not rev:
        return None
    try:
        proc = subprocess.run(
            ["git", "diff-tree", "--no-commit-id", "--name-only",
             "-r", rev],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]


def status_paths() -> list[str]:
    """Working-tree paths from ``git status`` (fallback only)."""
    try:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return []
    if proc.returncode != 0:
        return []
    paths = []
    for line in proc.stdout.splitlines():
        path = line[3:] if len(line) > 3 else line
        path = path.strip().strip('"')
        if path:
            paths.append(path)
    return paths


BASE_FLAGS = ["-O0", "-Wall", "-Werror", "-Wincomplete-patterns"]
COMMON_PKGS = ["-hide-all-packages", "-package", "base",
               "-package", "bytestring", "-package", "containers",
               "-package", "directory", "-package", "filepath",
               "-package", "process", "-package", "unix"]
COMMON_INC = ["-inative-hs/clr", "-inative-hs/jstg",
              "-inative-hs/mstg", "-inative-hs/codegen"]


def compile_check(src: Path, work: Path, tag: str,
                  flags: list[str] = BASE_FLAGS,
                  pkgs: list[str] = COMMON_PKGS) -> tuple[Path, Path]:
    """Build a gate binary into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = ([PINNED_GHC, "--make"] + flags + ["-threaded", "-rtsopts"]
           + pkgs + COMMON_INC
           + ["-main-is", "Main", str(src),
              "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)])
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"{tag} build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            f"{tag} gate build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             args: list[str] | None = None,
             timeout: int = 1800) -> str:
    """Run a gate binary (``+RTS -M2G -RTS`` heap cap). Exit 0/1 both
    mean "ran to verdicts" (1 = failing legs failed the tally gate);
    anything else is a crash."""
    out = work / out_name
    cmd = [str(exe)] + (args or []) + ["+RTS", "-M2G", "-RTS"]
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run(cmd, cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


class SourceShapeTest(unittest.TestCase):
    """Regression: the B3 helpers, note, and ownership hold."""

    def test_b3_helpers_present(self) -> None:
        """Every edited file exposes its B3 entry points."""
        expected = {
            "ClrLiveKernelsTier1.hs": ["colOrderValsB3", "snocB3",
                                       "appendB3"],
            "ClrLiveKernelsTier2.hs": ["tagB3", "snocB3", "appendB3"],
            "ClrLiveKernelsTier2b.hs": ["snocB3"],
            "ClrLiveKernelsTier3.hs": ["snocB3", "appendB3",
                                       "concFieldsB3", "concFields3B3",
                                       "spawnInstrsB3"],
            "ClrLiveKernelsTier4.hs": ["snocB3", "appendB3"],
            "ClrLiveNofibCorpus.hs": ["programCountB3",
                                      "programNameSetB3",
                                      "memberProgramB3"],
            "ClrLiveNofibKernels.hs": ["nofibKernelIndexB3",
                                       "lookupNofibB3"],
            "ClrNofibLiveExe.hs": ["buildConstsB3", "snocB3",
                                   "appendB3",
                                   "Note [B3 Native Clr Rem Perf]"],
            "PerfNativeClrRemB3Check.hs": ["tally: asserts="],
        }
        for name, frags in expected.items():
            text = (CLR / name).read_text(encoding="utf-8")
            for frag in frags:
                self.assertIn(frag, text, f"{name} lacks {frag}")

    def test_note_cross_reference(self) -> None:
        """The canonical note lives in ClrNofibLiveExe; every edited
        module points at it (mechanical Note discipline)."""
        live_exe = (CLR / "ClrNofibLiveExe.hs").read_text(
            encoding="utf-8")
        self.assertIn("-- Note [B3 Native Clr Rem Perf]", live_exe)
        for name in ["ClrLiveKernelsTier1.hs",
                     "ClrLiveKernelsTier2.hs",
                     "ClrLiveKernelsTier2b.hs",
                     "ClrLiveKernelsTier3.hs",
                     "ClrLiveKernelsTier4.hs",
                     "ClrLiveNofibCorpus.hs",
                     "ClrLiveNofibKernels.hs"]:
            text = (CLR / name).read_text(encoding="utf-8")
            self.assertIn("Note [B3 Native Clr Rem Perf]", text,
                          f"{name} lacks the B3 note reference")

    def test_no_new_cli_flags(self) -> None:
        """Zero new flags: no added string literal introduces a
        ``--`` long flag in the edited product files."""
        rev = slice_rev()
        if rev:
            try:
                proc = subprocess.run(
                    ["git", "diff-tree", "--no-commit-id", "-U0", "-r",
                     rev, "--"]
                    + [str(p.relative_to(REPO)) for p in EDITED
                       if p != CHECK],
                    cwd=REPO, capture_output=True, text=True,
                    timeout=60)
            except (OSError, subprocess.TimeoutExpired) as exc:
                raise AssertionError(f"flag diff failed: {exc}")
            lines = proc.stdout.splitlines()
        else:
            try:
                proc = subprocess.run(
                    ["git", "diff", "HEAD", "-U0", "--"]
                    + [str(p.relative_to(REPO)) for p in EDITED
                       if p != CHECK],
                    cwd=REPO, capture_output=True, text=True,
                    timeout=60)
            except (OSError, subprocess.TimeoutExpired) as exc:
                raise AssertionError(f"flag diff failed: {exc}")
            lines = proc.stdout.splitlines()
        added_flags = [ln for ln in lines
                       if ln.startswith("+")
                       and not ln.startswith("+++")
                       and re.search(r'"--[a-z]', ln)]
        self.assertEqual(added_flags, [])


class ParityTest(unittest.TestCase):
    """Regression: byte-identical outputs, encodings, and errors."""

    @staticmethod
    def head_text(path: Path) -> str | None:
        """File content at HEAD, or None when unavailable."""
        try:
            proc = subprocess.run(
                ["git", "show", f"HEAD:{path.relative_to(REPO)}"],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            return None
        if proc.returncode != 0:
            return None
        return proc.stdout

    def test_stdout_literals_unchanged(self) -> None:
        """Every ``\\n``-terminated string literal (oracle stdout and
        error text) is identical between HEAD and the worktree, per
        owned file."""
        literal = re.compile(r'"(?:[^"\\]|\\.)*"')
        for path in EDITED:
            if path == CHECK:
                continue
            head = self.head_text(path)
            if head is None:
                self.skipTest(f"no HEAD content for {path.name}")
            work = path.read_text(encoding="utf-8")
            keep = lambda text: sorted(
                m.group(0) for m in literal.finditer(text)
                if "\\n" in m.group(0))
            self.assertEqual(keep(work), keep(head),
                             f"{path.name} changed output/error literals")

    def test_kernel_assembly_sites_unchanged(self) -> None:
        """The kernel assembly call-site counts are unchanged per
        file (no kernel added, dropped, or re-targeted)."""
        site = re.compile(
            r"(?:mkKernel|mkKernelF|mkConcKernel|mkTimedAssembly|progTypeF?|progDef)\b")
        for path in EDITED:
            if path == CHECK:
                continue
            head = self.head_text(path)
            if head is None:
                self.skipTest(f"no HEAD content for {path.name}")
            work = path.read_text(encoding="utf-8")
            self.assertEqual(len(site.findall(work)),
                             len(site.findall(head)),
                             f"{path.name} changed assembly sites")


class GateTest(unittest.TestCase):
    """Positive: the check binary builds warning-clean and its full
    triad tally passes, including the O(N) scaling leg."""

    def test_check_build_and_tally(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="rem-b3-gate-") as tmp:
            work = Path(tmp)
            _, exe = compile_check(CHECK, work, "rem-b3")
            text = run_gate(exe, work, "rem-b3-check.out")
        self.assertIn(EXPECTED_TALLY, text,
                      f"tally gate failed:\n{text[-3000:]}")

    def test_scaling_evidence(self) -> None:
        """The O(N) scaling leg reports a sub-bound ratio."""
        with tempfile.TemporaryDirectory(
                prefix="rem-b3-scale-") as tmp:
            work = Path(tmp)
            _, exe = compile_check(CHECK, work, "rem-b3-scale")
            text = run_gate(exe, work, "rem-b3-scale.out")
        match = re.search(r"ratio=([0-9.eE+-]+) bound=8\.0", text)
        self.assertIsNotNone(match, f"no scaling line:\n{text[-2000:]}")
        ratio = float(match.group(1))
        self.assertLess(ratio, 8.0, f"scaling ratio blew bound: {ratio}")


class ScopeTest(unittest.TestCase):
    """Ownership: the slice touches only its owned files and lands
    staged and committed with a clean tree at exit."""

    def test_slice_scope(self) -> None:
        """Every path the slice commit touches is owned (falls back
        to ``git status`` before the commit exists)."""
        touched = touched_paths()
        if touched is None:
            touched = status_paths()
            if not touched:
                self.skipTest("no slice commit and clean status")
        extras = sorted(set(touched) - OWNED)
        self.assertEqual(extras, [],
                         f"slice touches unowned paths: {extras}")

    def test_owned_files_present(self) -> None:
        """All ten owned paths exist in the worktree."""
        for rel in sorted(OWNED):
            self.assertTrue((REPO / rel).is_file(),
                            f"owned path missing: {rel}")

    def test_status_clean(self) -> None:
        """``git status`` is clean over the owned trees at exit."""
        try:
            proc = subprocess.run(
                ["git", "status", "--porcelain",
                 "--untracked-files=no", "--",
                 "jvm", "native-hs", "scripts", "tests"],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired) as exc:
            raise AssertionError(f"status failed: {exc}")
        self.assertEqual(proc.stdout.strip(), "",
                         f"tree not clean:\n{proc.stdout.strip()}")


if __name__ == "__main__":
    unittest.main()
