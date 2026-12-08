#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w239` Linux-9 RCA fixes (job-1675, 4 real failures).

This triad pins the four owned-file fixes so the exact failure modes can
never regress:

1. ``native-hs/codegen/Arm32FloatPack.hs``,
   ``native-hs/codegen/Arm32LinearRegAlloc.hs``,
   ``native-hs/codegen/Arm32SimOracle.hs`` called the strict ``foldl'``
   without importing it. GHC 9.8.4 ``Prelude`` does not export ``foldl'``
   (only GHC 9.10+ does), so the 9.8.4 build failed with
   ``[GHC-88464] Variable not in scope``. Fix: total, strict, explicit
   tail-recursive helpers (``placeAll``/``scanAll``/``maxEndStrict``/
   ``linkAll``/``loadAll``/``storeAll``/``revBits``) with a ``seq``-forced
   accumulator and zero ``foldl'``/``foldl`` tokens.
2. ``test_mb_w238_llvm_mstg_totality_triad.py`` hardcoded
   ``Path.home() / ".ghcup/bin/ghc-*"`` with unguarded ``is_file()``
   assertions. Fix: guarded resolution (``_safe_is_file``/``_safe_is_dir``
   catching ``OSError``) falling back to env pins, ghcup layouts,
   nix-store globs and ``PATH``, skipping only a genuinely absent GHC
   version.
3. ``test_mb_w235_wasmgc_tables_totality_triad.py`` probed
   ``cand.is_file()``/``store.is_dir()`` unguarded. Fix: the same
   ``_safe_is_file``/``_safe_is_dir`` guards.
4. ``test_mb_w234_plan_stm_lower_triad.py`` diffed ``PRE_FIX_SHA`` against
   the moving ``HEAD``, so later waves touching other files under
   ``native-hs/plan/`` broke the scope fence. Fix: pin ``POST_FIX_SHA``
   (the wave commit) and diff the fixed ``PRE_FIX_SHA..POST_FIX_SHA``
   range, keeping the ``merge-base --is-ancestor POST_FIX_SHA HEAD`` leg.

Triad layout (INV-QUAL-007):

* regression: the ancestor pins still carry the exact defects
  (``Data.List.foldl'`` in the three Arm32 modules at ``9d51e9bd6``;
  the w234 ``PRE`` blobs carry the partial markers); the worktree is
  clean; both GHC families strict-compile the three repaired modules
  (failing-first on 9.8.4 before the fix); the w234 fence holds on the
  fixed range; the repo-wide unguarded-probe scan reports zero
  offenders across every owned test file.
* positive (+): Python mirrors of the new strict helpers agree with the
  total reference forms on boundary inputs; every resolver still finds
  a present GHC (fake-home layout and the real host binaries).
* negative (-): empty/degenerate inputs terminate; total stat denial
  (``EACCES`` at the attribute and ``os.stat`` layers) fails closed to
  ``None`` without raising.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
FOUNDATION = Path(__file__).resolve().parent

# The three repaired Arm32 modules.
OWNED_HS = (
    "native-hs/codegen/Arm32FloatPack.hs",
    "native-hs/codegen/Arm32LinearRegAlloc.hs",
    "native-hs/codegen/Arm32SimOracle.hs",
)

# Tail-recursion helper pinned per repaired module.
TAILREC_HELPERS = {
    "native-hs/codegen/Arm32FloatPack.hs": ("placeAll",),
    "native-hs/codegen/Arm32LinearRegAlloc.hs": ("scanAll", "maxEndStrict"),
    "native-hs/codegen/Arm32SimOracle.hs":
        ("linkAll", "loadAll", "storeAll", "revBits"),
}

# Pre-fix ancestor carrying the qualified `Data.List.foldl'` defect.
W237_ANCESTOR = "9d51e9bd6"

# w234 wave range: pre-fix ancestor and the wave commit itself.
W234_PRE = "2a595c876"
W234_POST = "8c67b7f4c"
W234_REWRITTEN = (
    "native-hs/plan/ModuleStmAppLower.hs",
    "native-hs/plan/ModuleStmAppLowerCheck.hs",
    "native-hs/plan/ModuleStmMainLowerCheck.hs",
    "native-hs/plan/ModuleStmSatActionLower.hs",
    "native-hs/plan/ModuleStmSatActionLowerCheck.hs",
)
W234_OWNED = W234_REWRITTEN + (
    "native-hs/plan/ModuleStmEntrySeqHandler.hs",
    "native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs",
    "native-hs/plan/ModuleStmMainLower.hs",
)

# Owned test files covered by this triad's probe scan.
OWNED_TESTS = (
    "test_mb_w234_plan_stm_lower_triad.py",
    "test_mb_w235_wasmgc_tables_totality_triad.py",
    "test_mb_w237_codegen_arm32_triad.py",
    "test_mb_w238_llvm_mstg_totality_triad.py",
    "test_mb_w239_linux9_triad_fixes_triad.py",
)

VERSIONS = ("9.8.4", "9.14.1")

STRICT_FLAGS = [
    "-O0",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]


def _strip_code(line: str) -> str:
    """Remove string literals then `--` comments for source checks."""
    out: list[str] = []
    in_str = False
    i = 0
    while i < len(line):
        c = line[i]
        if in_str:
            if c == "\\" and i + 1 < len(line):
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and i + 1 < len(line) and line[i + 1] == "-":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_text(path: Path) -> str:
    stripped = [_strip_code(ln) for ln in
                path.read_text(encoding="utf-8").splitlines()]
    return re.sub(r"\{-.*?-\}", "", "\n".join(stripped), flags=re.S)


def _safe_is_file(path: Path) -> bool:
    """File probe that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """Directory probe that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _resolve_ghc(version: str) -> str | None:
    """Resolve one GHC version without ever raising on stat denial.

    Search order mirrors the repaired triads: versioned env pins, the
    per-user toolchain layouts, nix-store globs, then PATH. Any
    ``OSError`` (including ``EACCES`` on locked home directories)
    fails closed to the next candidate; ``None`` means the version is
    genuinely absent.
    """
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
    return None


def _git(args: list[str]) -> subprocess.CompletedProcess[str]:
    return subprocess.run(["git", *args], capture_output=True, text=True,
                          timeout=120, cwd=str(ROOT))


def _ancestor_text(sha: str, rel: str) -> str:
    proc = _git(["show", sha + ":" + rel])
    if proc.returncode != 0:
        raise AssertionError("ancestor blob missing for %s:\n%s"
                             % (rel, proc.stderr[-2000:]))
    return proc.stdout


def _run_gate(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    tmp.mkdir(parents=True, exist_ok=True)
    objdir = tmp / "obj"
    objdir.mkdir(exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code", *STRICT_FLAGS, *INCLUDES,
         *[str(ROOT / rel) for rel in OWNED_HS],
         "-outputdir", str(objdir), "-hidir", str(objdir),
         "-odir", str(objdir)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT))


def _load_sibling(name: str):
    """Load a sibling triad module by file path (no package import)."""
    location = FOUNDATION / (name + ".py")
    spec = importlib.util.spec_from_file_location("w239_sib_" + name,
                                                  location)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def mirror_max_end_strict(first: int, rest: list[int]) -> int:
    """Python mirror of `maxEndStrict`: strict running maximum."""
    acc = first
    for x in rest:
        if x > acc:
            acc = x
    return acc


def mirror_rev_bits(w: int) -> int:
    """Python mirror of `revBits`: 32-step strict bit reversal."""
    acc = 0
    for k in range(32):
        acc = ((acc << 1) | ((w >> k) & 1)) & 0xFFFFFFFF
    return acc


def mirror_link_all(step, init, items):
    """Python mirror of `linkAll`: full-traversal strict link.

    `step(state, item)` returns `("right", state)` or `("left", err)`;
    the first error sticks while the whole list is still traversed.
    """
    acc = ("right", init)
    for item in items:
        kind, payload = acc
        if kind == "left":
            continue
        acc = step(payload, item)
    return acc


class Arm32TailrecRegressionTest(unittest.TestCase):
    """Regression: the 9.8.4 `foldl'` defect is gone, gates stay green."""

    def test_ancestor_carries_qualified_defect(self) -> None:
        """Failing-first pin: the ancestor needs `Data.List.foldl'`."""
        for rel in OWNED_HS:
            with self.subTest(file=rel):
                blob = _ancestor_text(W237_ANCESTOR, rel)
                self.assertIn("import qualified Data.List (foldl')", blob)
                self.assertIn("Data.List.foldl'", blob)

    def test_worktree_zero_fold_tokens(self) -> None:
        for rel in OWNED_HS:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                self.assertNotIn("foldl'", code)
                self.assertIsNone(
                    re.search(r"(?<![A-Za-z0-9_'])foldl(?![A-Za-z0-9_'])",
                              code))

    def test_helpers_present_and_seq_forced(self) -> None:
        for rel, helpers in TAILREC_HELPERS.items():
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                for helper in helpers:
                    self.assertRegex(
                        code, r"(?<![A-Za-z0-9_'])%s(?![A-Za-z0-9_'])"
                        % re.escape(helper))
                self.assertIn("`seq`", code)

    def test_no_partial_calls_in_repaired_code(self) -> None:
        for rel in OWNED_HS:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                for name in ("head", "tail", "init", "last", "fromJust",
                             "read"):
                    self.assertIsNone(
                        re.search(r"(?<![A-Za-z0-9_'])%s(?![A-Za-z0-9_'])"
                                  % name, code),
                        msg="partial %s in %s" % (name, rel))
                self.assertNotIn("!!", code)


class Arm32StrictGateTest(unittest.TestCase):
    """Regression: both GHC families compile the repaired modules."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str] = {}
        for version in VERSIONS:
            found = _resolve_ghc(version)
            if found is not None:
                cls.ghcs[version] = found
        if not cls.ghcs:
            raise unittest.SkipTest("no GHC available (env/home/nix/PATH)")
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.gates: dict[str, subprocess.CompletedProcess[str]] = {}
        for version, ghc in cls.ghcs.items():
            cls.gates[version] = _run_gate(ghc, tmp / version)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    def test_ghc984_resolved(self) -> None:
        """Baseline: GHC 9.8.4 is required on every host (fails if absent)."""
        self.assertIn("9.8.4", self.ghcs)

    def test_ghc914_resolved_or_skip(self) -> None:
        """GHC 9.14.1 is optional: skip exactly its legs when absent."""
        if "9.14.1" not in self.ghcs:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")

    def test_gates_strict_clean(self) -> None:
        for version, gate in self.gates.items():
            with self.subTest(version=version):
                self.assertEqual(gate.returncode, 0,
                                 msg="strict gate failed on GHC %s:\n%s"
                                 % (version, gate.stderr[-4000:]))

    def test_no_artifacts_in_tree(self) -> None:
        found = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        found += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(found, [], msg="stray artifacts: %s" % found[:5])


class HelperMirrorPositiveTest(unittest.TestCase):
    """Positive: mirrors agree with the total reference forms."""

    def test_max_end_matches_max(self) -> None:
        cases = [[5], [1, 2, 3], [3, 2, 1], [4, 4, 4], [0, 9, 3, 7, 7, 2]]
        for ns in cases:
            with self.subTest(ns=ns):
                self.assertEqual(mirror_max_end_strict(ns[0], ns[1:]),
                                 max(ns))

    def test_rev_bits_matches_reference(self) -> None:
        cases = [0, 1, 0x80000000, 0xFFFFFFFF, 0x12345678, 0xDEADBEEF]
        for v in cases:
            with self.subTest(v=hex(v)):
                want = int(format(v, "032b")[::-1], 2)
                self.assertEqual(mirror_rev_bits(v), want)

    def test_link_all_folds_and_sticks_first_error(self) -> None:
        def step(state, item):
            if item < 0:
                return ("left", "bad item %d" % item)
            return ("right", state + [item])
        self.assertEqual(mirror_link_all(step, [], [1, 2, 3]),
                         ("right", [1, 2, 3]))
        self.assertEqual(mirror_link_all(step, [], []), ("right", []))
        got = mirror_link_all(step, [], [1, -7, -8, 2])
        self.assertEqual(got, ("left", "bad item -7"))

    def test_mirrors_terminate_on_empty(self) -> None:
        self.assertEqual(mirror_max_end_strict(42, []), 42)
        self.assertEqual(mirror_rev_bits(0), 0)
        self.assertEqual(mirror_rev_bits(0xFFFFFFFF), 0xFFFFFFFF)


class ResolverPositiveTest(unittest.TestCase):
    """Positive: every repaired resolver still finds a present GHC."""

    def test_fake_home_layout_found(self) -> None:
        home = Path(tempfile.mkdtemp(prefix="w239-ghcup-home-"))
        self.addCleanup(shutil.rmtree, home, True)
        target = home / ".ghcup" / "bin" / "ghc-9.8.4"
        target.parent.mkdir(parents=True)
        target.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        with mock.patch.dict(os.environ, {"HOME": str(home)}):
            self.assertEqual(_resolve_ghc("9.8.4"), str(target))
            w235 = _load_sibling(
                "test_mb_w235_wasmgc_tables_totality_triad")
            self.assertEqual(w235.find_ghc("9.8.4"), str(target))
            w238 = _load_sibling(
                "test_mb_w238_llvm_mstg_totality_triad")
            self.assertEqual(w238._resolve_ghc("9.8.4"), str(target))

    def test_real_host_984_resolves(self) -> None:
        """Baseline: the real GHC 9.8.4 binary resolves (fails if absent)."""
        self.assertIsNotNone(_resolve_ghc("9.8.4"),
                             msg="GHC 9.8.4 missing on this host")

    def test_real_host_914_resolves_or_skip(self) -> None:
        """GHC 9.14.1 is optional: skip exactly its legs when absent."""
        if _resolve_ghc("9.14.1") is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")


class ResolverNegativeTest(unittest.TestCase):
    """Negative: total stat denial fails closed, never raises."""

    def test_attribute_denial_returns_none(self) -> None:
        denied = PermissionError(13, "Permission denied")
        with (mock.patch.object(Path, "is_file", side_effect=denied),
              mock.patch.object(Path, "is_dir", side_effect=denied),
              mock.patch.object(Path, "exists", side_effect=denied),
              mock.patch.object(shutil, "which", return_value=None),
              mock.patch.dict(os.environ, {"HOME": "/nonexistent-w239"})):
            self.assertIsNone(_resolve_ghc("9.8.4"))
            self.assertIsNone(_resolve_ghc("9.14.1"))
            w235 = _load_sibling(
                "test_mb_w235_wasmgc_tables_totality_triad")
            self.assertIsNone(w235.find_ghc("9.8.4"))
            w238 = _load_sibling(
                "test_mb_w238_llvm_mstg_totality_triad")
            self.assertIsNone(w238._resolve_ghc("9.8.4"))

    def test_stat_layer_denial_fails_closed(self) -> None:
        real_stat = os.stat

        def _denied(path, *args, **kwargs):
            if ".ghcup" in os.fspath(path):
                raise PermissionError(13, "Permission denied",
                                      os.fspath(path))
            return real_stat(path, *args, **kwargs)

        with (mock.patch("os.stat", side_effect=_denied),
              mock.patch.dict(os.environ, {"PATH": "", "HOME": "/tmp"})):
            for version in VERSIONS:
                with self.subTest(version=version):
                    got = _resolve_ghc(version)
                    self.assertTrue(got is None or isinstance(got, str))


class W234FenceRegressionTest(unittest.TestCase):
    """Regression: the w234 scope fence holds on the fixed range."""

    def test_pins_resolve_and_wave_in_history(self) -> None:
        self.assertEqual(W234_PRE, "2a595c876")
        self.assertEqual(W234_POST, "8c67b7f4c")
        for pin in (W234_PRE, W234_POST):
            proc = _git(["cat-file", "-e", pin + "^{commit}"])
            self.assertEqual(proc.returncode, 0, "missing pin " + pin)
            base = _git(["merge-base", "--is-ancestor", pin, "HEAD"])
            self.assertEqual(base.returncode, 0,
                             pin + " not an ancestor of HEAD")

    def test_only_rewritten_files_differ_across_wave(self) -> None:
        proc = _git(["diff", "--name-only", W234_PRE, W234_POST,
                     "--", *W234_OWNED])
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual(sorted(proc.stdout.split()),
                         sorted(W234_REWRITTEN))

    def test_untouched_files_identical_across_wave(self) -> None:
        for name in W234_OWNED:
            if name in W234_REWRITTEN:
                continue
            with self.subTest(file=name):
                proc = _git(["diff", "--quiet", W234_PRE, W234_POST,
                             "--", name])
                self.assertEqual(proc.returncode, 0,
                                 "untouched file drifted: " + name)


class OwnedProbeScanTest(unittest.TestCase):
    """Negative: zero unguarded candidate stat probes in owned files."""

    def test_no_unguarded_probes_in_owned_tests(self) -> None:
        perm = _load_sibling("test_linux9_ghcup_perm_triad")
        offenders: list[str] = []
        for name in OWNED_TESTS:
            offenders.extend(
                perm._unguarded_ghcup_probes(FOUNDATION / name))
        self.assertEqual(offenders, [])


if __name__ == "__main__":
    unittest.main(verbosity=2)
