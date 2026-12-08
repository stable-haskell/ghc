# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: strict totality & GHC 9.8.4+9.14 audit of clz plans (w230).

Subject (owned paths only): ``native-hs/plan/WordClz.hs``,
``native-hs/plan/WordClz8.hs``, ``native-hs/plan/WordClz16.hs``,
``native-hs/plan/WordClz32.hs``, ``native-hs/plan/WordClz64.hs``,
``native-hs/plan/WordClz8Check.hs``,
``native-hs/plan/WordClz16Check.hs``,
``native-hs/plan/WordClz32Check.hs``,
``native-hs/plan/WordClz64Check.hs``,
``native-hs/plan/WordClz16RouteCheck.hs``,
``native-hs/plan/WordClz32RouteCheck.hs``,
``native-hs/plan/WordClz64RouteCheck.hs`` and this triad file.

Defects (regression legs R1-R2, failing-first):

* R1: the ``fixtureDoc`` JVal literals in ``WordClz16RouteCheck``,
  ``WordClz32RouteCheck`` and ``WordClz64RouteCheck`` do not parse: the
  closing tail reads ``resultRep])])]])]])])]`` (a ``]`` where the open
  ``("rhs", ...)`` pair requires ``)``), so GHC rejects the files with
  ``parse error on input ']'`` (``GHC-58481``; observed at
  ``WordClz16RouteCheck.hs:49:52``). The pre-fix tree fails the
  strict-clean compile leg on exactly these three files; the fixed
  tree closes with ``resultRep])])])]])]])]`` and all three route
  binaries admit the exact validated plans. ``WordClz32Check`` applies
  the one-argument ``refused`` to two arguments (the primop list sits
  inside the ``refused`` application instead of ``all``'s), so the
  pre-fix tree fails the same leg with a type error; the fix moves
  one closing paren so the list is ``all``'s second argument.
* R2: ``WordClz8Check`` (15 sites), ``WordClz16Check`` (4 sites) and
  ``WordClz32Check`` (2 sites) use the partial ``error`` on
  supposedly-impossible shapes (``AstConRhs`` in closure transforms
  and the ``replaceAt`` fallback), crashing the check binary instead
  of failing closed. The pre-fix tree names ``error``; the fixed tree
  uses total ``con@AstConRhs {} -> con`` pass-through (leaving a
  non-closure RHS unchanged so the projector refuses it with
  ``Left``) and a total ``replaceAt _ _ ops = ops`` fallback (an
  out-of-range index becomes a no-op edit, which every mutation leg
  then reports as ``FAIL`` before ``exitFailure``).
* R3 (guard): no bare ``foldl'``/``Data.List.foldl'``/lazy ``foldl``
  and no partial Prelude ``head``/``tail``/``init``/``last``/
  ``fromJust``/``read``/``reads``/``!!`` anywhere in the twelve
  owned modules, before or after. There were no such call sites, so
  no ``listToMaybe``/``uncons``/``readMaybe`` rewrites were needed;
  the totality repair is exactly R1+R2.

Fix: repair the three fixture tails and replace every ``error`` use
in the three owned Check files with the total forms above; zero
semantic change on valid inputs. All twelve owned modules compile
``-Wall -Werror`` clean (strict flags below, ``-Wcompat``,
``-Wincomplete-uni-patterns``, ``-Wincomplete-record-updates``,
``-Widentities``, ``-Wredundant-constraints``) under BOTH GHC 9.8.4
and GHC 9.14, with ``-outputdir``/``-hidir``/``-odir`` inside a
``tempfile.TemporaryDirectory`` and zero ``.hi``/``.o`` artifacts
under ``native-hs/``.

Triad (INV-QUAL-007), running the owned check binaries (small
closures for the four Checks, full plan-lane closure for the three
route checks) plus static pins:

* regression: R1-R3 above (compile failure + static absence pins);
* positive (+): every owned check binary exits 0 with its summary
  line -- exact serialized plans for all five widths, codec
  round-trips, Float/Double normalization models agreeing with the
  integer bit-scan oracles, typed-route admission of the exact
  op-count plans;
* negative (-): the refusal matrices inside those binaries
  (wrong primops/widths, wrong result/formal reps, broken complete
  identities, capture/update/arity/ccs mutants, ambiguous/unknown
  workers, bad methods/banks/owners/hashes, gate downgrades,
  reserved/slot violations, mutation discrimination) all pass,
  i.e. refuse with ``Left``/``False`` instead of accepting.

The fix also drops the identity ``fromIntegral :: Word64 -> Word64``
in ``WordClz16Check.normalized`` flagged by ``-Widentities``
(``GHC-04214``) on GHC 9.8.4; the operand already has the result
type, so the call is dead.

Failing-first evidence: the pre-fix tree carries
``error "clz8 fixture expected a closure RHS"`` (14 sites),
``error "canonical clz8 plan index is absent"`` (1 site),
``error "fixture expected closure"`` (6 sites across the 16/32
Checks), the identity ``fromIntegral`` at ``WordClz16Check.hs:113``
(``GHC-04214`` under ``-Widentities`` on GHC 9.8.4), the
unparseable ``resultRep])])]])]])])]`` tails (3 sites), and the
misapplied ``refused`` list at ``WordClz32Check.hs:160-162``; the
legs below fail on exactly those lines and pass after this slice.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"
OWNED = [
    "WordClz.hs",
    "WordClz8.hs",
    "WordClz16.hs",
    "WordClz32.hs",
    "WordClz64.hs",
    "WordClz8Check.hs",
    "WordClz16Check.hs",
    "WordClz32Check.hs",
    "WordClz64Check.hs",
    "WordClz16RouteCheck.hs",
    "WordClz32RouteCheck.hs",
    "WordClz64RouteCheck.hs",
]

# Owned mains linkable into runnable check binaries (each reuses the
# strict-audit objdir from test_01, so this step is link-only).
MAINS = [
    "WordClz8Check.hs",
    "WordClz16Check.hs",
    "WordClz32Check.hs",
    "WordClz64Check.hs",
    "WordClz16RouteCheck.hs",
    "WordClz32RouteCheck.hs",
    "WordClz64RouteCheck.hs",
]

SUMMARIES = {
    "WordClz8Check.hs": "Word8 leading zeros:",
    "WordClz16Check.hs": "Word16 leading-zero checks passed:",
    "WordClz32Check.hs": "Word32 leading-zero checks passed:",
    "WordClz64Check.hs": "Word64 leading-zero checks passed:",
    "WordClz16RouteCheck.hs": "Word16 route boundary checks passed:",
    "WordClz32RouteCheck.hs": "Word32 route boundary checks passed:",
    "WordClz64RouteCheck.hs": "Word64 route boundary checks passed:",
}

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-O1",
    "-hide-all-packages",
    "-package",
    "base",
    "-package",
    "containers",
    "-package",
    "ghc-prim",
]

INCLUDES = ["-inative-hs/plan", "-inative-hs/jstg"]


def _ghcup_bin(version: str) -> str | None:
    """Return ~/.ghcup/ghc/<version>/bin/ghc when present (OSError-guarded)."""
    try:
        cand = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    except (OSError, RuntimeError):
        return None
    try:
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    except OSError:
        return None
    return None


def _nix_ghcs(pattern: str) -> list[str]:
    """Return ghc binaries matching pattern under /nix/store (OSError-guarded)."""
    try:
        cands = _glob.glob(pattern)
    except OSError:
        return []
    out = []
    for cand in sorted(cands):
        try:
            if os.path.isfile(cand) and os.access(cand, os.X_OK):
                out.append(cand)
        except OSError:
            continue
    return out


def _which_ghc() -> str | None:
    try:
        return shutil.which("ghc")
    except OSError:
        return None


def _version_of(ghc: str) -> str:
    try:
        proc = subprocess.run(
            [ghc, "--version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=60,
            cwd=str(ROOT),
        )
    except (OSError, subprocess.SubprocessError):
        return ""
    try:
        return (proc.stdout or b"").decode("utf-8", "replace")
    except OSError:
        return ""


def _find_ghc(infix: str) -> str:
    # House order: nix-store toolchains first (self-contained gcc), then
    # .ghcup fallbacks, then PATH. Every filesystem probe is OSError-guarded.
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    if infix == "9.14":
        cands.extend(_nix_ghcs("/nix/store/*-ghc-9.14.1/bin/ghc"))
        cands.extend(_nix_ghcs("/nix/store/*-ghc-9.14*/bin/ghc"))
        for ver in ("9.14.1", "9.14.0.stable.1", "9.14"):
            try:
                found = _ghcup_bin(ver)
            except OSError:
                found = None
            if found:
                cands.append(found)
    else:
        cands.extend(_nix_ghcs("/nix/store/*-ghc-9.8.4/bin/ghc"))
        try:
            found = _ghcup_bin("9.8.4")
        except OSError:
            found = None
        if found:
            cands.append(found)
    which = _which_ghc()
    if which:
        cands.append(which)
    for cand in cands:
        if infix in _version_of(cand):
            return cand
    raise unittest.SkipTest("no GHC %s toolchain available" % infix)


def _run(argv: list[str], cwd: Path, timeout_s: int) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(
            argv,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=timeout_s,
            cwd=str(cwd),
            env=dict(os.environ),
        )
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])
        ) from exc
    except OSError as exc:
        raise AssertionError("cannot run %s: %s" % (argv[0], exc)) from exc


def _strip_code(text: str) -> list[str]:
    """Return code lines with line comments and string literals removed."""
    out: list[str] = []
    for line in text.splitlines():
        code = line.split("--", 1)[0]
        code = re.sub(r'"(?:[^"\\]|\\.)*"', '""', code)
        code = re.sub(r"'(?:[^'\\]|\\.)*'", "''", code)
        out.append(code)
    return out


class MbW230PlanClzTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert PLAN.is_dir(), "plan lane missing: %s" % PLAN
        for name in OWNED:
            assert (PLAN / name).is_file(), "missing owned file: %s" % name
        cls.ghc14 = _find_ghc("9.14")
        cls.ghc98 = _find_ghc("9.8.4")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w230-plan-clz-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.objdirs: dict[tuple[str, str], Path] = {}
        for tag, ghc in (("98", cls.ghc98), ("14", cls.ghc14)):
            for name in OWNED:
                objdir = cls.work / ("obj-%s-%s" % (tag, name.replace(".hs", "")))
                objdir.mkdir(parents=True, exist_ok=True)
                cls.objdirs[(tag, name)] = objdir
                proc = _run(
                    [ghc] + STRICT_FLAGS + INCLUDES + [
                        "--make", "-no-link",
                        "-outputdir", str(objdir),
                        "-hidir", str(objdir),
                        "-odir", str(objdir),
                        "native-hs/plan/" + name,
                    ],
                    ROOT,
                    BUILD_TIMEOUT,
                )
                assert proc.returncode == 0, (
                    "%s is not strict-clean on GHC %s:\n%s"
                    % (name, tag, (proc.stdout or b"").decode(
                        "utf-8", "replace")[-4000:])
                )
        cls.binaries: dict[str, Path] = {}
        bindir = cls.work / "bin"
        bindir.mkdir(parents=True, exist_ok=True)
        for name in MAINS:
            binary = bindir / name.replace(".hs", "")
            objdir = cls.objdirs[("14", name)]
            proc = _run(
                [cls.ghc14] + STRICT_FLAGS + INCLUDES + [
                    "--make",
                    "-outputdir", str(objdir),
                    "-hidir", str(objdir),
                    "-odir", str(objdir),
                    "native-hs/plan/" + name,
                    "-o", str(binary),
                ],
                ROOT,
                BUILD_TIMEOUT,
            )
            assert proc.returncode == 0, (
                "cannot link %s:\n%s"
                % (name, (proc.stdout or b"").decode(
                    "utf-8", "replace")[-4000:])
            )
            cls.binaries[name] = binary

    def test_01_owned_modules_strict_clean_both_ghcs(self) -> None:
        """All twelve owned modules compiled strict-clean (setUpClass)."""
        for (tag, name), objdir in sorted(self.objdirs.items()):
            with self.subTest(ghc=tag, module=name):
                self.assertTrue(objdir.is_dir())

    def test_02_no_foldl(self) -> None:
        """No Data.List.foldl'/bare foldl remains (R3 guard)."""
        fold_pat = re.compile(r"Data\.List\.foldl'|\bfoldl\b")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((PLAN / name).read_text(encoding="utf-8"))
                hits = ["%d: %s" % (num, line)
                        for num, line in enumerate(lines, 1)
                        if fold_pat.search(line)]
                self.assertEqual(hits, [])

    def test_03_no_partial_prelude_or_error(self) -> None:
        """No partial Prelude head/tail/init/last/fromJust/read/reads/!!/error (R2)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|reads|read)\b|!!|\berror\b")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((PLAN / name).read_text(encoding="utf-8"))
                hits = []
                for num, line in enumerate(lines, 1):
                    for found in banned.finditer(line):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])

    def test_04_total_replacements_present(self) -> None:
        """The total replacements are pinned at the former partial sites."""
        check8 = (PLAN / "WordClz8Check.hs").read_text(encoding="utf-8")
        check16 = (PLAN / "WordClz16Check.hs").read_text(encoding="utf-8")
        check32 = (PLAN / "WordClz32Check.hs").read_text(encoding="utf-8")
        for marker in ("con@AstConRhs {} -> con",
                       "replaceAt _ _ ops = ops"):
            with self.subTest(marker=marker):
                self.assertIn(marker, check8)
        for marker in ("con@AstConRhs {} -> con",):
            with self.subTest(marker=marker):
                self.assertIn(marker, check16)
                self.assertIn(marker, check32)
        with self.subTest(marker="normalized identity dropped"):
            self.assertIn("normalized x = (b - shiftR b 4) .&. 31", check16)
        for name in ("WordClz16RouteCheck.hs",
                     "WordClz32RouteCheck.hs",
                     "WordClz64RouteCheck.hs"):
            with self.subTest(module=name):
                text = (PLAN / name).read_text(encoding="utf-8")
                self.assertIn("resultRep])])])]])]])]", text)
                self.assertNotIn("resultRep])])]])]])])]", text)

    def test_05_check_binaries_green(self) -> None:
        """Every owned check binary runs green with its summary line."""
        for name in MAINS:
            with self.subTest(binary=name):
                proc = _run([str(self.binaries[name])], ROOT, RUN_TIMEOUT)
                out = (proc.stdout or b"").decode("utf-8", "replace")
                self.assertEqual(
                    proc.returncode, 0,
                    "%s failed:\n%s" % (name, out[-4000:]))
                self.assertIn(SUMMARIES[name], out)
                self.assertNotIn("FAIL", out)

    def test_06_no_build_artifacts_under_native_hs(self) -> None:
        """Strict builds leave zero .hi/.o artifacts under native-hs/."""
        strays = sorted(str(p) for p in PLAN.rglob("*.hi")) + sorted(
            str(p) for p in PLAN.rglob("*.o"))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()