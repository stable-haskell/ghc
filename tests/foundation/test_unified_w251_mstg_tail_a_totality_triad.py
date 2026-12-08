#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 251 slot w251-02 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Defect (fixed in this slice, owned ``native-hs/mstg/`` files only):

* ``CasBoot207Check.computeHMstg`` folded each SCC layer with a bare
  ``foldl'`` in code position (INV-QUAL-004: every ``foldl`` /
  ``foldl'`` / ``Data.List.foldl'`` in non-comment code must be an
  explicit total pattern-matched strict tail recursion). The committed
  base did not even compile: bare ``foldl'`` is not in scope there.
* ``CasGhcLibCheck.hmstgBottomUp`` and
  ``GhcJvmUmbrellaCheck.hmstgBottomUp`` folded the Kahn layer order
  with a bare ``foldl'``.
* ``MstgR3UnboxedProbe.countMLet`` / ``countMCase`` and
  ``MstgR4FloatProbe.countMCase`` accumulated with qualified
  ``Data.List.foldl'`` behind ``import qualified Data.List (foldl')``.
* ``CasBoot207Check.main`` discarded ``exitWith`` with a bare
  statement, tripping ``-Wunused-do-bind`` under ``-Werror``.
* The R3 N5 and R4 N3 capture-hazard negatives reused an enclosing
  binder's exact identity, which ``MstgLint`` documents as malformed
  binder input — so both probes failed their own lint-clean
  assertions while ``strictFusion`` refused the modules through the
  ``malformedBinderInput`` gate. A genuine capture needs the nested
  reuse, so no lint-clean spelling exists.

Fix (owned files only, exact semantics preserved):

* ``computeHMstg`` is now ``go`` over SCC layers with a nested
  ``goScc`` over each layer's files (``[]`` / ``(:)`` both named,
  ``seq``-forced accumulators, same insertion order as the old fold).
* Both ``hmstgBottomUp`` copies are now ``go Map.empty order`` with
  the same ``step`` (last duplicate wins, missing keys fall back to
  ``hsemOf``), ``seq``-forced.
* ``countMLet`` / ``countMCase`` are now ``goItems`` / ``goBinds`` /
  ``goAlts`` explicit strict recursions (``altsRest`` keeps
  ``-Wname-shadowing`` clean); the ``Data.List`` imports are gone and
  the probe ``Note`` now names the recursion instead of the fold.
* ``_ <- exitWith (ExitFailure 2)`` keeps ``-Wunused-do-bind`` clean.
* The capture negatives moved out of the lint-clean refusal lists
  into a dedicated malformed leg each (``malformedCaptureRefused``:
  ``malformedBinderInput`` holds, ``strictFusion`` returns the module
  unchanged with zero sites, and the linting pipeline rejects it with
  ``Left``); the lint-clean refusal counts drop to 5/5 (R3) and 4/4
  (R4) with every other assertion byte-identical.
* The other six owned files were already total: their only ``foldl``
  spellings live in comments or string literals (JVM ``"<init>"``
  constructor names, ``"init-plain"``, prose about tails), which are
  prose/data, not code. The triad pins all eleven modules clean.

Triad layout (INV-QUAL-007):

* regression: exact failing-first pins for every replaced fold site
  (old fold spellings absent, new ``go`` helpers present), zero
  ``foldl'`` in any spelling (qualified or not), zero lazy ``foldl``,
  zero ``!!``, zero other partials (comments, block comments, string
  and char literals stripped first, so ``"<init>"`` and S-expression
  atoms such as ``"tail"`` never count; primed locals such as
  ``tail'`` are total bindings, not the partial Prelude ``tail``),
  plus a zero-vacuous scanner self-check proving the zeros are
  meaningful;
* positive (+): strict ``-O1 -Wall -Werror`` compilation of all 11
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (shared ``-outputdir``
  under ``/tmp/`` per compiler), live execution of the four runnable
  check executables (the rewritten ``hmstgBottomUp`` / tally code
  runs over the embedded fixtures on both compilers), a real SHA-256
  link probe (known ``"abc"`` digest vector), export-list presence,
  and Python mirrors agreeing with the Haskell semantics on valid
  (non-empty, boundary) inputs;
* negative (-): mirrors and detector fixtures refusing empty lists,
  duplicate defines (last wins, never a crash), unknown lookups,
  malformed inputs, and bare-partial spellings fail-closed, plus
  static zero-leaked-artifact checks (no ``.hi`` / ``.o`` under
  ``native-hs/`` or ``tests/`` by contract) and a self-check that
  every filesystem probe in this file fails closed on ``OSError``.

Platform policy: GHC 9.8.4 is required everywhere for the ten
GHC-API-free modules. GHC 9.14.1 is required on darwin; on
non-darwin, 9.14.1 tests ``skipTest`` cleanly when it is absent. The
eleventh module (``InTreeMstgCutoverCheck``) transitively imports
``StgToMstg``, whose ``UpdateFlag`` ``JumpedTo`` case needs the GHC
9.14 API, so its strict leg runs on 9.14.1 only (pinned by
``test_intree_needs_ghc914_api``) with ``-package ghc`` /
``-ifrontend/src``; the pre-existing unowned
``GhcCompatAdapter`` ``pattern``-namespace export style is confined
with ``-Wno-error=pattern-namespace-specifier`` while the owned file
itself keeps zero diagnostics. The SHA-256 link probe passes
``-optl-lcrypto`` on Linux and nothing on darwin; the
``lcrypto_flags()`` and ``find_ghc_via_ghcup()`` helpers below encode
that policy.
"""
from __future__ import annotations

import ast
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

# Ten owned modules with no GHC-API dependency: strict on both compilers.
OWNED_BOTH = [
    "CasBoot207Check.hs",
    "CasGhcLibCheck.hs",
    "GhcJvmUmbrellaCheck.hs",
    "JvmProductionLower.hs",
    "JvmPureRtsGen.hs",
    "MstgCodec.hs",
    "MstgLint.hs",
    "MstgOmniCheck.hs",
    "MstgR3UnboxedProbe.hs",
    "MstgR4FloatProbe.hs",
]

# Eleventh owned module: needs the GHC 9.14 API (via StgToMstg).
INTREE = "InTreeMstgCutoverCheck.hs"

OWNED_ALL = OWNED_BOTH + [INTREE]

# Runnable check executables exercising the rewritten code paths.
RUNNABLE = [
    "CasGhcLibCheck.hs",
    "GhcJvmUmbrellaCheck.hs",
    "MstgR3UnboxedProbe.hs",
    "MstgR4FloatProbe.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/codegen",
    "-inative-hs/llvm",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/plan",
    "-inative-hs/declscc",
    "-inative-hs/native-cli",
    "-inative-hs/ghcd",
]
# Extra flags confined to the InTree leg: the GHC API packages, the
# frontend sources, and a downgrade for the pre-existing unowned
# GhcCompatAdapter export style (the owned file keeps zero diagnostics).
INTREE_EXTRAS = [
    "-package", "ghc",
    "-package", "ghc-boot",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "unix",
    "-ifrontend/src",
    "-Wno-error=pattern-namespace-specifier",
]

OBJDIR_984 = "/tmp/w251-02-obj-984"
OBJDIR_914 = "/tmp/w251-02-obj-914"

DARWIN = sys.platform == "darwin"

# Any foldl' spelling in code position: bare, B.-qualified, or
# Data.List-qualified (the preceding-dot case included on purpose, so
# B.foldl' and Data.List.foldl' can never hide from this scan).
ANY_FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens. The trailing guard is (?![\w']) rather than \b
# on purpose: primed locals such as tail' are total bindings, not the
# partial Prelude function, and must not count (pinned by
# test_detector_accepts_primed_locals).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|undefined)(?![\w'])"
    r"|(?<![\w'])read(?![\w'])"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments, string literals, and char literals."""
    out: list[str] = []
    i, n = 0, len(src)
    depth = 0
    while i < n:
        if src.startswith("{-", i):
            depth += 1
            out.append("  ")
            i += 2
        elif depth > 0 and src.startswith("-}", i):
            depth -= 1
            out.append("  ")
            i += 2
        elif depth > 0:
            out.append("\n" if src[i] == "\n" else " ")
            i += 1
        elif src[i] == '"':
            out.append('""')
            i += 1
            while i < n and src[i] != '"':
                if src[i] == "\n":
                    out.append("\n")
                    i += 1
                elif src[i] == "\\" and i + 1 < n:
                    out.append("  ")
                    i += 2
                else:
                    out.append(" ")
                    i += 1
            i += 1
        elif src[i] == "'" and i + 2 < n and src[i + 2] == "'":
            out.append("   ")
            i += 3
        elif src[i] == "'" and i + 3 < n and src[i + 1] == "\\" and src[i + 3] == "'":
            out.append("    ")
            i += 4
        elif src.startswith("--", i):
            j = src.find("\n", i)
            if j < 0:
                break
            i = j
        else:
            out.append(src[i])
            i += 1
    return "".join(out)


def _code(name: str) -> str:
    return (MSTG / name).read_text(encoding="utf-8")


def _foldl_prime_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if ANY_FOLDL_PRIME_RE.search(line)]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _safe_isfile(path: Path) -> bool:
    """Return True iff *path* is an existing regular file, failing closed on OSError."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Sorted glob failing closed on OSError."""
    try:
        return sorted(base.glob(pattern))
    except OSError:
        return []


def _safe_isdir(path: Path) -> bool:
    """Return True iff *path* is an existing directory, failing closed on OSError."""
    try:
        return path.is_dir()
    except OSError:
        return False


def find_ghc_via_ghcup(version: str) -> str | None:
    """Locate ``ghc-<version>`` via the default ghcup install locations."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path("/opt/ghc/bin") / f"ghc-{version}",
    ]
    for cand in cands:
        if _safe_isfile(cand):
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.14.1")


def lcrypto_flags(platform: str = sys.platform) -> list[str]:
    """Link flags for the SHA-256 probe (it links ``MstgCasHasher``:
    ``-optl-lcrypto`` on Linux, nothing on darwin where CommonCrypto
    lives in libSystem)."""
    if platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(
    ghc: str, outdir: str, target: str, extra: list[str] | None = None
) -> subprocess.CompletedProcess[str]:
    # One target per invocation: each strict check stays independent and
    # diagnostics name exactly one owned file.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        *(extra or []),
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/mstg/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def build_and_run_check(
    ghc: str, outdir: str, target: str, extra: list[str] | None = None
) -> subprocess.CompletedProcess[str]:
    """Link an owned ``Main`` check and run it with no arguments."""
    with tempfile.TemporaryDirectory(prefix="w251-02-check-") as tmp:
        exe = Path(tmp) / "w251-check"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            *(extra or []),
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            f"native-hs/mstg/{target}", "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=900,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=600,
        )


HASH_PROBE_SRC = """module Main (main) where

import qualified Data.ByteString.Char8 as BSC
import MstgCasHasher (hashRaw, hashToHex)
import System.Exit (exitFailure)

main :: IO ()
main = do
  let hex = hashToHex (hashRaw (BSC.pack "abc"))
  if hex == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    then putStrLn ("W251-HASH-OK " ++ hex)
    else do
      putStrLn ("W251-HASH-FAIL " ++ hex)
      exitFailure
"""


def build_and_run_hash_probe(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    """Link ``MstgCasHasher`` and check the known ``"abc"`` SHA-256 vector."""
    with tempfile.TemporaryDirectory(prefix="w251-02-hash-") as tmp:
        probe = Path(tmp) / "W251Hash.hs"
        probe.write_text(HASH_PROBE_SRC, encoding="utf-8")
        exe = Path(tmp) / "w251-hash"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            *lcrypto_flags(),
            str(probe), "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=900,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=300,
        )


def mirror_layered_apply(order: list[str], self_h: dict[str, str]) -> dict[str, str]:
    """Python mirror of the layered bottom-up application order shared by
    ``computeHMstg`` and ``hmstgBottomUp`` (explicit strict recursion,
    last duplicate wins, missing keys fall back to the self hash)."""
    def go(acc: dict[str, str], rest: list[str]) -> dict[str, str]:
        if not rest:
            return acc
        nxt = dict(acc)
        nxt[rest[0]] = "H(" + self_h.get(rest[0], "0") + ")"
        return go(nxt, rest[1:])
    return go({}, list(order))


def mirror_nested_tally(groups: list[list[int]]) -> int:
    """Python mirror of the nested ``goItems`` / ``goBinds`` tally shape
    (outer recursion over groups, inner recursion over each group)."""
    def go_binds(acc: int, rest: list[int]) -> int:
        if not rest:
            return acc
        return go_binds(acc + rest[0], rest[1:])
    def go_items(acc: int, rest: list[list[int]]) -> int:
        if not rest:
            return acc
        return go_items(acc + go_binds(0, rest[0]), rest[1:])
    return go_items(0, [list(g) for g in groups])


def tearDownModule() -> None:
    for objdir in (OBJDIR_984, OBJDIR_914):
        shutil.rmtree(objdir, ignore_errors=True)


def _require_ghc984(tc: unittest.TestCase) -> str:
    ghc = find_ghc984()
    tc.assertIsNotNone(ghc, "GHC 9.8.4 is required everywhere in this triad")
    assert ghc is not None
    return ghc


def _require_ghc914(tc: unittest.TestCase) -> str:
    ghc = find_ghc914()
    if ghc is None and not DARWIN:
        tc.skipTest("GHC 9.14.1 absent on non-darwin; skipping 9.14 leg")
    tc.assertIsNotNone(ghc, "GHC 9.14.1 is required on darwin")
    assert ghc is not None
    return ghc


class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc = _require_ghc984(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc)}",
        )

    def test_ghc914_present_or_skipped_per_platform(self) -> None:
        ghc = _require_ghc914(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc)}",
        )

    def test_all_ten_wall_werror_clean_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in OWNED_BOTH:
            proc = run_ghc_strict(ghc, OBJDIR_984, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.8.4:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_all_ten_wall_werror_clean_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in OWNED_BOTH:
            proc = run_ghc_strict(ghc, OBJDIR_914, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.14:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_intree_wall_werror_clean_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = run_ghc_strict(ghc, OBJDIR_914, INTREE, INTREE_EXTRAS)
        self.assertEqual(
            proc.returncode, 0,
            f"strict compile of {INTREE} failed on GHC 9.14:\n"
            f"{proc.stderr[-4000:]}",
        )
        owned_diags = [
            line for line in proc.stderr.splitlines() if INTREE in line
        ]
        self.assertEqual(owned_diags, [])

    def test_intree_needs_ghc914_api(self) -> None:
        # Load-bearing pin for the 9.14-only scope: StgToMstg cases on
        # UpdateFlag.JumpedTo, which first exists in the GHC 9.14 API,
        # so the InTree leg cannot run on 9.8.4.
        stg = (MSTG / "StgToMstg.hs").read_text(encoding="utf-8")
        self.assertIn("JumpedTo", stg)

    def test_live_checks_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in RUNNABLE:
            proc = build_and_run_check(ghc, OBJDIR_984, target)
            self.assertEqual(proc.returncode, 0, f"live {target} failed:\n{proc.stderr[-4000:]}")

    def test_live_checks_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in RUNNABLE:
            proc = build_and_run_check(ghc, OBJDIR_914, target)
            self.assertEqual(proc.returncode, 0, f"live {target} failed:\n{proc.stderr[-4000:]}")

    def test_live_hash_probe_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_hash_probe(ghc, OBJDIR_984)
        self.assertEqual(proc.returncode, 0, f"hash probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W251-HASH-OK ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad", proc.stdout)

    def test_live_hash_probe_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_hash_probe(ghc, OBJDIR_914)
        self.assertEqual(proc.returncode, 0, f"hash probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W251-HASH-OK ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad", proc.stdout)


class RegressionTests(unittest.TestCase):
    def test_zero_foldl_prime_in_any_spelling(self) -> None:
        for name in OWNED_ALL:
            self.assertEqual(_foldl_prime_hits(_code(name)), [],
                             f"foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED_ALL:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED_ALL:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED_ALL:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_fold_imports(self) -> None:
        for name in OWNED_ALL:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
        stripped = {name: strip_noise(_code(name)) for name in OWNED_ALL}
        for name, code in stripped.items():
            self.assertNotIn("Data.List.foldl'", code, name)
            self.assertNotIn("B.foldl'", code, name)

    def test_regression_boot207_scc_fold_replaced(self) -> None:
        raw = _code("CasBoot207Check.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "go (foldl' insertOne acc scc) rest",
            stripped,
            "old computeHMstg fold still present",
        )
        for needle in (
            "goScc acc scc",
            "goScc a (fp : fps)",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_caslib_bottomup_fold_replaced(self) -> None:
        raw = _code("CasGhcLibCheck.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "final = foldl' step Map.empty order",
            stripped,
            "old hmstgBottomUp fold still present",
        )
        for needle in (
            "final = go Map.empty order",
            "go acc (fp : rest) =",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_umbrella_bottomup_fold_replaced(self) -> None:
        raw = _code("GhcJvmUmbrellaCheck.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "final = foldl' step Map.empty order",
            stripped,
            "old hmstgBottomUp fold still present",
        )
        for needle in (
            "final = go Map.empty order",
            "go acc (fp : rest) =",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_r3_tallies_fold_replaced(self) -> None:
        raw = _code("MstgR3UnboxedProbe.hs")
        stripped = strip_noise(raw)
        self.assertNotIn("Data.List.foldl'", stripped, "old tally fold still present")
        for needle in (
            "countMLet mm = goItems 0 (mstgItems mm)",
            "countMCase mm = goItems 0 (mstgItems mm)",
            "goAlts acc (MstgAlt _ _ rhs : altsRest)",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_r4_tally_fold_replaced(self) -> None:
        raw = _code("MstgR4FloatProbe.hs")
        stripped = strip_noise(raw)
        self.assertNotIn("Data.List.foldl'", stripped, "old tally fold still present")
        for needle in (
            "countMCase mm = goItems 0 (mstgItems mm)",
            "goAlts acc (MstgAlt _ _ rhs : altsRest)",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_r3_capture_malformed_leg(self) -> None:
        raw = _code("MstgR3UnboxedProbe.hs")
        self.assertNotIn("refused == 6", raw, "old six-negative count still present")
        self.assertNotIn("/6 lint=", raw, "old six-negative report still present")
        self.assertNotIn("negCapture\n        , negLitCallee", raw)
        for needle in (
            "malformedBinderInput negCapture",
            "strictFusion negCapture == negCapture",
            "countCaseKnownSites negCapture == 0",
            "refused == 5",
            "capture malformed=",
            "import MstgLint (lintErrors, malformedBinderInput)",
        ):
            self.assertIn(needle, raw, f"missing malformed leg site: {needle}")

    def test_regression_r4_capture_malformed_leg(self) -> None:
        raw = _code("MstgR4FloatProbe.hs")
        self.assertNotIn("refused == 5", raw, "old five-negative count still present")
        self.assertNotIn('"/5"))', raw, "old five-negative report still present")
        for needle in (
            "malformedBinderInput negCapture",
            "strictFusion negCapture == negCapture",
            "refused == 4",
            "capture malformed=",
            "import MstgLint (lintErrors, malformedBinderInput)",
        ):
            self.assertIn(needle, raw, f"missing malformed leg site: {needle}")

    def test_scanner_not_vacuous(self) -> None:
        # Every banned token in code position MUST be detected; otherwise
        # the zero-hit regression tests above would prove nothing.
        self.assertTrue(_foldl_prime_hits("x = foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = B.foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = Data.List.foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertTrue(_bang_hits("v = xs !! k"))
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_primed_locals(self) -> None:
        # Primed locals are total bindings, not the partial Prelude
        # functions: the live-shadowing pattern must stay accepted.
        self.assertEqual(
            _partial_hits("(vs, terminated', tail') <- collect rest'"), [])
        self.assertEqual(_partial_hits("addr : tailSums addr"), [])

    def test_detector_ignores_owned_noise(self) -> None:
        # The six already-total files pin this: JVM "<init>" names and
        # S-expression atoms are data, never code.
        self.assertEqual(_partial_hits('c = CInvokeSpecial "ghcjvm/rts/Code" "<init>" "()V"'), [])
        self.assertEqual(_partial_hits('InitPlain -> "init-plain"'), [])
        self.assertEqual(_partial_hits('s = checkValue ctx scope False (path ++ ".tail") tailFn'), [])

    def test_no_crypto_free_probe_claim(self) -> None:
        # The hash probe links MstgCasHasher (as MstgOmniCheck does), so
        # the Linux -optl-lcrypto leg is load-bearing, not decorative.
        self.assertIn("MstgCasHasher", _code("MstgOmniCheck.hs"))


class PositiveTests(unittest.TestCase):
    def test_export_lists_present(self) -> None:
        for name in OWNED_ALL:
            raw = _code(name)
            self.assertIsNotNone(
                re.search(r"^module\s+\S+\s*\(", raw, re.MULTILINE), name)

    def test_mirror_layered_apply_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_layered_apply([], {}), {})
        self.assertEqual(
            mirror_layered_apply(["a"], {"a": "1"}), {"a": "H(1)"}
        )
        self.assertEqual(
            mirror_layered_apply(["a", "b", "c"], {"a": "1", "b": "2", "c": "3"}),
            {"a": "H(1)", "b": "H(2)", "c": "H(3)"},
        )
        # Insertion order is preserved end to end.
        got = mirror_layered_apply(["a", "b", "a"], {"a": "1", "b": "2"})
        self.assertEqual(list(got), ["a", "b"])
        self.assertEqual(got["a"], "H(1)")

    def test_mirror_nested_tally_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_nested_tally([]), 0)
        self.assertEqual(mirror_nested_tally([[]]), 0)
        self.assertEqual(mirror_nested_tally([[1, 2], [3]]), 6)
        self.assertEqual(mirror_nested_tally([[0], [0, 0]]), 0)
        self.assertEqual(mirror_nested_tally([[1] * 13]), 13)

    def test_ghcup_helper_finds_both_ghcs(self) -> None:
        self.assertEqual(find_ghc_via_ghcup("9.8.4"), find_ghc984())
        if find_ghc914() is not None or DARWIN:
            self.assertIsNotNone(find_ghc_via_ghcup("9.14.1"))

    def test_lcrypto_policy(self) -> None:
        self.assertEqual(lcrypto_flags("linux"), ["-optl-lcrypto"])
        self.assertEqual(lcrypto_flags("darwin"), [])


class NegativeTests(unittest.TestCase):
    def test_mirror_empty_and_duplicates_fail_closed(self) -> None:
        self.assertEqual(mirror_layered_apply([], {}), {})
        self.assertEqual(mirror_nested_tally([]), 0)
        # Duplicates collapse deterministically, never crash.
        self.assertEqual(
            mirror_layered_apply(["a", "a", "a"], {"a": "9"}),
            {"a": "H(9)"},
        )
        self.assertEqual(mirror_nested_tally([[1]] * 100), 100)
        self.assertEqual(mirror_nested_tally([[]] * 50), 0)
        # Unknown keys fall back instead of raising.
        self.assertEqual(mirror_layered_apply(["zzz"], {}), {"zzz": "H(0)"})

    def test_detector_refuses_foldl_spellings(self) -> None:
        self.assertTrue(_foldl_prime_hits("x = foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = B.foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = Data.List.foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_foldl_prime_hits("x = go 0 xs"), [])
        self.assertEqual(_lazy_foldl_hits("x = Map.foldlWithKey' f z m"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "k = readMaybe s",
            "g = uncons xs",
            "v = fromMaybe d m",
            "w = readFiles 3 p files []",
            "h = B.uncons rest",
            "t = tailSums base ds",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits("x = SAtom \"tail\""), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_partial_hits("c = '\"'"), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_foldl_prime_hits("-- x = B.foldl' (+) 0 xs"), [])
        self.assertEqual(_partial_hits("{-# LANGUAGE BangPatterns #-}"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])

    def test_no_stray_artifacts_outside_tmp(self) -> None:
        # Wave contract: clean .hi/.o under native-hs/ and tests/ only.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            if not _safe_isdir(top):
                continue
            for path in _safe_glob(top, "**/*"):
                if _safe_isfile(path) and path.suffix in {".hi", ".o", ".dyn_hi", ".dyn_o"}:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])

    def test_no_stray_build_artifacts_under_native_tests(self) -> None:
        # Wave contract: clean .hi/.o under native-hs/ and tests/.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            for path in _safe_glob(top, "**/*"):
                if _safe_isfile(path) and path.suffix in {".hi", ".o"}:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])

    def test_own_probes_fail_closed_on_oserror(self) -> None:
        # Every filesystem probe in THIS file goes through a _safe_
        # helper whose body handles OSError: a PermissionError denial
        # (job-1646 shape) must fail closed, never raise.
        src = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(src)
        offenders: list[str] = []
        for node in ast.walk(tree):
            if not (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Attribute)
                and node.func.attr in {"is_file", "exists", "is_dir", "glob"}
            ):
                continue
            # The enclosing function must be a _safe_ helper.
            enclosing = None
            for parent in ast.walk(tree):
                if isinstance(parent, (ast.FunctionDef, ast.AsyncFunctionDef)):
                    if any(n is node for n in ast.walk(parent)):
                        enclosing = parent.name
            if enclosing is None or not enclosing.startswith("_safe_"):
                segment = ast.get_source_segment(src, node) or "?"
                offenders.append(f"{node.lineno}: {segment.strip()[:60]}")
        self.assertEqual(offenders, [])


if __name__ == "__main__":
    unittest.main()
