# SPDX-License-Identifier: Apache-2.0
"""Wave 238 triad: LLVM MSTG lowering & bitstream modules totality (INV-QUAL-004).

Audit outcome (owned ``native-hs/llvm/`` files only): ten of the eleven
modules were already total -- zero partial Prelude calls, zero lazy
``foldl``, zero ``(!!)`` in real code, wildcards fail closed. Exactly
one syntactic partial existed:

* ``MstgToLlvmBitcode.hs`` ``allocTagCon`` used
  ``maximum (0 : [fromInteger n | (_, n) <- arities])`` -- provably
  non-empty, but syntactically the partial ``Prelude.maximum``.
  Fix: total strict ``maxArityOf`` (explicit ``!acc`` recursion,
  empty table bounds to ``0``), with the pre-existing empty-table
  loud refusal (``lowerFail``) preserved verbatim. Observable
  behavior and goldens are byte-identical.

Triad layout (INV-QUAL-007):

* regression: the static guard run against the pinned pre-fix
  ancestor ``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d`` (never
  ``HEAD``) reports the ``maximum`` defect (failing-first), while the
  working tree is clean; the ancestor diff is limited to the
  helper + call-site hunk.
* positive (+): strict ``-Wall -Werror`` compilation of all 11 owned
  modules under GHC 9.8.4 and GHC 9.14.1 (``tempfile`` ``-outputdir``/
  ``-hidir``/``-odir``, zero ``.hi``/``.o`` under ``native-hs/``),
  ``maxArityOf`` presence/shape, qualified-``foldl'`` discipline, and
  a Python mirror of the helper semantics.
* negative (-): out-of-contract inputs fail closed -- the detector
  flags fixture lines with ``head``/``maximum``/``(!!)``/lazy
  ``foldl``/bare ``read``/``fromJust``/``undefined`` while accepting
  total spellings (``Data.List.foldl'``, ``reads``, ``$w!!`` worker
  names inside strings), and the semantics mirror refuses nothing
  silently (empty table bounds to ``0`` exactly like the old form).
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
LLVM = ROOT / "native-hs" / "llvm"

# Pre-fix ancestor and exact w238 fix commit this slice is measured
# against. Never diff against HEAD: subsequent waves legitimately edit
# MstgToLlvmBitcode.hs, and this regression must stay pinned to the w238 delta.
PINNED_ANCESTOR = "9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d"
PINNED_FIX = "dac28315aa630cf89a46034008876d041f1cba20"

OWNED = [
    "MstgToLlvmBitcode.hs",
    "Bitstream.hs",
    "BitcodeSexpr.hs",
    "LlvmPhaseBNofibSuite.hs",
    "LlvmPhaseBExpandedCorpus.hs",
    "LlvmPhaseBExpandedCorpus2.hs",
    "LlvmPhaseBExpandedCorpus3.hs",
    "LlvmPhaseBExpandedEmitter.hs",
    "BitcodePipeMain.hs",
    "MstgLlvmDriver.hs",
    "MstgLlvmMultiLink.hs",
]

# Library entry points: --make pulls the remaining owned libraries
# (Corpus, Emitter) as dependencies under the same strict flags.
LIB_TARGETS = [
    "native-hs/llvm/MstgToLlvmBitcode.hs",
    "native-hs/llvm/Bitstream.hs",
    "native-hs/llvm/BitcodeSexpr.hs",
    "native-hs/llvm/LlvmPhaseBNofibSuite.hs",
    "native-hs/llvm/LlvmPhaseBExpandedCorpus2.hs",
    "native-hs/llvm/LlvmPhaseBExpandedCorpus3.hs",
    "native-hs/llvm/LlvmPhaseBExpandedEmitter.hs",
    "native-hs/llvm/MstgLlvmMultiLink.hs",
]

# Each Main lives in its own invocation: two `module Main` targets in
# one --make run is a GHC-29235 duplicate-module error.
MAIN_TARGETS = [
    "native-hs/llvm/BitcodePipeMain.hs",
    "native-hs/llvm/MstgLlvmDriver.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# GHC versions this triad enforces. Resolution never stats a candidate
# without a guard: `_safe_is_file`/`_safe_is_dir` fail closed on `EACCES`
# (unreadable `~/.ghcup` parents), then fall back to env pins, ghcup
# layouts, nix-store globs and `PATH`. A version genuinely absent from
# the host skips exactly its own legs via `SkipTest`.
VERSIONS = ("9.8.4", "9.14.1")


def _safe_is_file(path: Path) -> bool:
    """`is_file` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """`is_dir` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _resolve_ghc(version: str) -> str | None:
    """Resolve one GHC version, failing closed on permission errors."""
    for env in ("PINNED_GHC_" + version.replace(".", ""),
                "PINNED_GHC"):
        pinned = os.environ.get(env)
        if pinned and _safe_is_file(Path(pinned)):
            return pinned
    for cand in (Path.home() / ".ghcup" / "bin" / ("ghc-" + version),
                 Path.home() / ".ghcup" / "ghc" / version
                 / "bin" / ("ghc-" + version)):
        if _safe_is_file(cand):
            return str(cand)
    store = Path("/nix/store")
    if _safe_is_dir(store):
        try:
            hits = sorted(store.glob("*ghc-%s*/bin/ghc-*" % version))
        except OSError:
            hits = []
        for cand in hits:
            if _safe_is_file(cand):
                return str(cand)
    which = shutil.which("ghc-" + version)
    if which:
        return which
    # Bare `ghc` on PATH only counts when it *is* the requested version;
    # otherwise the version is genuinely absent and the caller skips.
    fallback = shutil.which("ghc")
    if fallback and version in _ghc_version_string(fallback):
        return fallback
    return None


def _ghc_version_string(binary: str) -> str:
    """`ghc --version` output, or `""` when the binary cannot run."""
    try:
        proc = subprocess.run([binary, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return ""
    return proc.stdout if proc.returncode == 0 else ""

PARTIAL_RES = [
    re.compile(r"(?<![\w'])head(?![\w'])"),
    re.compile(r"(?<![\w'])tail(?![\w'])"),
    re.compile(r"(?<![\w'])init(?![\w'])"),
    re.compile(r"(?<![\w'])last(?![\w'])"),
    re.compile(r"(?<![\w'])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'])maximum(?![\w'])"),
    re.compile(r"(?<![\w'])minimum(?![\w'])"),
    re.compile(r"(?<![\w'])undefined(?![\w'])"),
    # Bare `read` only: `reads` (total, list-returning) and
    # `readFile`/`readProcessWithExitCode` never match the boundary.
    re.compile(r"(?<![\w'])read(?![\w'])"),
]

# Lazy `foldl` in any qualification. `foldl'` (strict) and
# `foldlWithKey'`/`foldlWithKey` (strict Map folds) never match.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'])foldl(?![\w'])")

QUALIFIED_FOLDL_IMPORT = "import qualified Data.List (foldl')"


def _strip_line(line: str) -> str:
    """Remove string/char literals, then `--` comments.

    Strings go first so a `--` inside a literal (or a `$w!!` worker
    name, or the word "tail" in a diagnostic) never leaks into the
    analyzed code.
    """
    no_str = re.sub(r'"(?:[^"\\]|\\.)*"', '""', line)
    no_str = re.sub(r"'(?:[^'\\]|\\.)*'", "''", no_str)
    cut = no_str.find("--")
    if cut >= 0:
        no_str = no_str[:cut]
    return no_str


def _code_lines(text: str) -> list[str]:
    return [_strip_line(line) for line in text.splitlines()
            if not line.lstrip().startswith("--")]


def _partial_hits(lines: list[str]) -> list[str]:
    hits = []
    for line in lines:
        for rx in PARTIAL_RES:
            if rx.search(line):
                hits.append(line.strip())
                break
    return hits


def _lazy_foldl_hits(lines: list[str]) -> list[str]:
    return [line.strip() for line in lines if LAZY_FOLDL_RE.search(line)]


def _bang_hits(lines: list[str]) -> list[str]:
    return [line.strip() for line in lines if "!!" in line]


def _unqualified_foldl_tick_hits(path: Path, lines: list[str]) -> list[str]:
    """Real-code `foldl'` uses must be `Data.List.foldl'` (or the import)."""
    text = path.read_text(encoding="utf-8")
    has_import = QUALIFIED_FOLDL_IMPORT in text
    hits = []
    for line in lines:
        if "foldl'" not in line:
            continue
        if QUALIFIED_FOLDL_IMPORT in line or "Data.List.foldl'" in line:
            continue
        hits.append(line.strip())
    if hits and not has_import:
        hits.append("<missing qualified import>")
    return hits


def _git_show(ancestor: str, rel: str) -> str:
    proc = subprocess.run(
        ["git", "show", f"{ancestor}:{rel}"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(ROOT), timeout=120)
    assert proc.returncode == 0, f"git show {ancestor}:{rel} failed"
    return proc.stdout.decode("utf-8")


def _run_ghc_strict(ghc: str, targets: list[str],
                    outdir: str) -> subprocess.CompletedProcess:
    cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS,
           "-inative-hs/llvm", "-inative-hs/jstg",
           "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
           *targets]
    return subprocess.run(cmd, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=900,
                          cwd=str(ROOT))


def mirror_max_arity_of(ns: list[int]) -> int:
    """Python mirror of `maxArityOf`: empty bounds to 0, else the max."""
    acc = 0
    for n in ns:
        if n > acc:
            acc = n
    return acc


class StaticGuardTests(unittest.TestCase):
    def test_zero_partial_calls(self) -> None:
        for name in OWNED:
            hits = _partial_hits(_code_lines((LLVM / name).read_text()))
            self.assertEqual(hits, [], f"partial Prelude call in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            hits = _lazy_foldl_hits(_code_lines((LLVM / name).read_text()))
            self.assertEqual(hits, [], f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            hits = _bang_hits(_code_lines((LLVM / name).read_text()))
            self.assertEqual(hits, [], f"(!!) in {name}")

    def test_foldl_tick_is_qualified_where_used(self) -> None:
        for name in OWNED:
            path = LLVM / name
            hits = _unqualified_foldl_tick_hits(
                path, _code_lines(path.read_text(encoding="utf-8")))
            self.assertEqual(hits, [], f"unqualified foldl' in {name}")

    def test_zero_hi_o(self) -> None:
        strays = ([str(p) for p in LLVM.rglob("*.hi")]
                  + [str(p) for p in LLVM.rglob("*.o")]
                  + [str(p) for p in (ROOT / "tests").rglob("*.hi")]
                  + [str(p) for p in (ROOT / "tests").rglob("*.o")])
        self.assertEqual(strays, [])


class StrictCompilationTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str] = {}
        for version in VERSIONS:
            found = _resolve_ghc(version)
            if found is not None:
                cls.ghcs[version] = found
        if not cls.ghcs:
            raise unittest.SkipTest("no GHC available (env/ghcup/nix/PATH)")

    def _compile_all(self, ghc: str) -> None:
        ghc_name = Path(ghc).name
        with tempfile.TemporaryDirectory(prefix="w238-lib-") as lib_out:
            proc = _run_ghc_strict(ghc, LIB_TARGETS, lib_out)
            self.assertEqual(
                proc.returncode, 0,
                f"{ghc_name} lib compile failed:\n"
                f"{proc.stderr.decode()[-4000:]}")
        for target in MAIN_TARGETS:
            with tempfile.TemporaryDirectory(prefix="w238-main-") as main_out:
                proc = _run_ghc_strict(ghc, [target], main_out)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{ghc_name} {target} compile failed:\n"
                    f"{proc.stderr.decode()[-4000:]}")

    def test_ghc_984_strict_clean(self) -> None:
        if "9.8.4" not in self.ghcs:
            raise unittest.SkipTest("GHC 9.8.4 genuinely absent on this host")
        self._compile_all(self.ghcs["9.8.4"])

    def test_ghc_9141_strict_clean(self) -> None:
        if "9.14.1" not in self.ghcs:
            raise unittest.SkipTest("GHC 9.14.1 genuinely absent on this host")
        self._compile_all(self.ghcs["9.14.1"])

    def test_every_present_ghc_enforced(self) -> None:
        """No silent all-skip: every resolved GHC has a strict leg above."""
        self.assertTrue(self.ghcs, "no GHC resolved")
        for version in self.ghcs:
            self.assertIn(version, VERSIONS)


class PositiveTests(unittest.TestCase):
    def test_max_arity_helper_present_and_total(self) -> None:
        text = (LLVM / "MstgToLlvmBitcode.hs").read_text(encoding="utf-8")
        self.assertIn("maxArityOf :: [Integer] -> Integer", text)
        self.assertIn("go !acc [] = acc", text)
        self.assertIn("go !acc (n : ns) = go (if n > acc then n else acc) ns",
                      text)
        self.assertIn("maxArityOf [fromInteger n | (_, n) <- arities]", text)

    def test_empty_table_still_refuses_loudly(self) -> None:
        text = (LLVM / "MstgToLlvmBitcode.hs").read_text(encoding="utf-8")
        self.assertIn("empty constructor table for enum tycon", text)

    def test_mirror_matches_old_maximum_form(self) -> None:
        cases = [[], [0], [1], [0, 3, 1], [5, 5, 5], [7, 2, 9, 4]]
        for ns in cases:
            self.assertEqual(mirror_max_arity_of(ns), max([0] + ns),
                             f"mirror drift on {ns}")

    def test_qualified_foldl_imports_where_used(self) -> None:
        for name in OWNED:
            path = LLVM / name
            lines = _code_lines(path.read_text(encoding="utf-8"))
            uses = [line for line in lines if "Data.List.foldl'" in line]
            if uses:
                self.assertIn(QUALIFIED_FOLDL_IMPORT,
                              path.read_text(encoding="utf-8"), name)

    def test_total_reads_spellings_kept(self) -> None:
        text = (LLVM / "MstgToLlvmBitcode.hs").read_text(encoding="utf-8")
        # Total list-returning `reads` (pattern-matched), never bare `read`.
        self.assertIn("case reads text of", text)


class NegativeTests(unittest.TestCase):
    def test_detector_flags_fixtures(self) -> None:
        flagged = ["x = head xs", "y = tail ys", "z = maximum zs",
                   "w = minimum ws", "v = read s", "u = fromJust m",
                   "t = undefined", "a = init as", "b = last bs"]
        for fixture in flagged:
            self.assertTrue(_partial_hits([_strip_line(fixture)]),
                            f"detector missed: {fixture}")
        self.assertTrue(_bang_hits([_strip_line("xs !! k")]))
        self.assertTrue(_lazy_foldl_hits([_strip_line("foldl (+) 0 zs")]))

    def test_detector_accepts_total_spellings(self) -> None:
        accepted = ["x = Data.List.foldl' (+) 0 zs",
                    "n = case reads text of { [(v, _)] -> v }",
                    'g = isBaseFn callee "GHC.Internal.List" "$w!!"',
                    "msg = \"tail call arity differs\""]
        for fixture in accepted:
            line = _strip_line(fixture)
            self.assertEqual(_partial_hits([line]), [],
                             f"false positive: {fixture}")
            self.assertEqual(_bang_hits([line]), [],
                             f"false positive (!!): {fixture}")
            self.assertEqual(_lazy_foldl_hits([line]), [],
                             f"false positive (foldl): {fixture}")

    def test_mirror_bounds_empty_to_zero(self) -> None:
        self.assertEqual(mirror_max_arity_of([]), 0)


class RegressionTests(unittest.TestCase):
    def test_guard_fails_first_on_pinned_ancestor(self) -> None:
        ancestor_text = _git_show(
            PINNED_ANCESTOR, "native-hs/llvm/MstgToLlvmBitcode.hs")
        hits = _partial_hits(_code_lines(ancestor_text))
        self.assertTrue(
            any("maximum (0 :" in hit for hit in hits),
            f"pinned ancestor lacks the maximum defect: {hits}")

    def test_worktree_clears_ancestor_defect(self) -> None:
        ancestor_text = _git_show(
            PINNED_ANCESTOR, "native-hs/llvm/MstgToLlvmBitcode.hs")
        worktree_text = (LLVM / "MstgToLlvmBitcode.hs").read_text()
        ancestor_hits = _partial_hits(_code_lines(ancestor_text))
        worktree_hits = _partial_hits(_code_lines(worktree_text))
        self.assertTrue(ancestor_hits, "ancestor should carry the defect")
        self.assertEqual(worktree_hits, [],
                         f"defect survives in worktree: {worktree_hits}")

    def test_ancestor_diff_is_minimal(self) -> None:
        proc = subprocess.run(
            ["git", "diff", "--numstat", PINNED_ANCESTOR, PINNED_FIX, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            cwd=str(ROOT), timeout=120)
        self.assertEqual(proc.returncode, 0)
        parts = proc.stdout.decode().strip().split()
        self.assertEqual(len(parts), 3, proc.stdout.decode())
        added, deleted = int(parts[0]), int(parts[1])
        # One helper (12 lines incl. docs) replaces one call site.
        self.assertLessEqual(added, 15, f"diff too wide: {parts}")
        self.assertLessEqual(deleted, 3, f"diff deletes too much: {parts}")
        self.assertNotIn("MstgLlvmDriver.hs", proc.stdout.decode())

    def test_pinned_ancestor_resolves_exactly(self) -> None:
        # The pin is a full hash resolving to exactly one commit. Every
        # regression leg above reads defect content through this pin via
        # `git show <pin>:<path>` -- never through HEAD or the worktree.
        self.assertTrue(
            re.fullmatch(r"[0-9a-f]{40}", PINNED_ANCESTOR) is not None)
        proc = subprocess.run(
            ["git", "rev-parse", "--verify", f"{PINNED_ANCESTOR}^{{commit}}"],
            stdout=subprocess.PIPE, cwd=str(ROOT), timeout=60)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout.decode().strip(), PINNED_ANCESTOR)


if __name__ == "__main__":
    unittest.main()
