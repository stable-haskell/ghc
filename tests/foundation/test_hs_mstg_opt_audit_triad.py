#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""hs-mstg-opt audit triad: total decimal parse + fail-closed WL indexing.

INV-QUAL-004 / INV-QUAL-006 / INV-QUAL-007 for the lane-owned
``native-hs/mstg`` optimizer files (``MstgOpt.hs``, ``CoreSemHasher.hs``;
``PhasePipeline.hs``, ``InTreeMstgDriverMain.hs``, ``PureThCasCache.hs``,
``PureThImpurityGate.hs`` stay partial-free).

Defects repaired (same commit):
* ``MstgOpt.readDecimalLit`` used partial ``read`` (2 sites). It now uses
  a total ``digitsValue`` fold over ``validDigits``-checked input.
* ``CoreSemHasher`` WL canonicalizer used partial ``(!!)`` (9 sites in
  ``wlCanonicalOrder`` / ``wlColors`` / ``resolveSccOrder``). Positions
  are now materialized with ``posMap`` and read through total
  ``lookupPos`` with deterministic defaults (``Note [Fail-closed WL
  indexing]``); reachable behavior is bit-identical, out-of-range
  access degrades to a stable order instead of crashing.

* regression: the pre-change image (parent commit resolved via
  ``git log -S <marker>``, ``HEAD`` while uncommitted) contained the
  ``read`` / ``(!!)`` partials; the post-change tree does not, and the
  linter reports zero partials plus zero dangling/duplicate Notes.
* positive (+): a pinned-GHC 9.14 probe drives the real
  ``runMstgPipeline passPeephole`` over boundary literals (``42``,
  ``-0``, maxBound+1 wrap, multi-digit) and the real exported
  ``wlCanonicalOrder`` (hand-derived order, singleton, empty,
  self-loop permutation shape).
* negative (-): malformed literals (``12a``, ``007``, ``""``) do not
  fold and do not crash; the linter still flags scratch ``!!``/``read``
  probes (the gate has teeth); no benchmark/symbol special-casing is
  introduced (INV-QUAL-006).
"""
from __future__ import annotations

import os
import re
import subprocess
import sys
import tarfile
import tempfile
import unittest
from io import BytesIO
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
LINT = ROOT / "scripts" / "lint_ghc_quality.py"

FOCUS_FILES = [
    "MstgOpt.hs",
    "PhasePipeline.hs",
    "InTreeMstgDriverMain.hs",
    "PureThCasCache.hs",
    "PureThImpurityGate.hs",
    "CoreSemHasher.hs",
]

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PROBE_SRC = r"""module Main where

import qualified Data.ByteString.Char8 as BC
import MstgAst
import MstgOpt
import CoreSemHasher (wlCanonicalOrder)

mkIdent :: String -> MstgIdent
mkIdent n = MstgIdent Nothing Nothing "v" n Nothing (Just 0)

mkBinder :: String -> MstgBinder
mkBinder n = MstgBinder (mkIdent n) [] Nothing

opMod :: String -> String -> MstgModule
opMod a b = MstgModule
  { mstgUnit = "probe"
  , mstgName = "Probe"
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = []
  , mstgAdvisory = []
  , mstgDataCons = []
  , mstgTyCons = []
  , mstgExternals = []
  , mstgItems = [MBindGroup False [MstgBind (mkBinder "x") (MThunk op)]]
  }
  where
    op = MOp (MPrimOp "+#")
      [MLitArg (NumberLit "int" a), MLitArg (NumberLit "int" b)] [] Nothing

env :: MstgOptEnv
env = (defaultOptEnv jvm25Profile) { envLint = False }

runFold :: String -> String -> String
runFold a b = case runMstgPipeline env [passPeephole] (opMod a b) of
  Left errs -> "LINT-FAIL:" ++ show (length errs)
  Right mm -> case mstgItems mm of
    [MBindGroup _ [MstgBind _ (MThunk body)]] -> show body
    _ -> "SHAPE-CHANGED"

main :: IO ()
main = do
  mapM_ putStrLn
    [ runFold "21" "21"
    , runFold "-0" "0"
    , runFold "9223372036854775807" "1"
    , runFold "12a" "1"
    , runFold "007" "1"
    , runFold "" "1"
    ]
  print (wlCanonicalOrder [BC.pack "b", BC.pack "a"] [[], []])
  print (wlCanonicalOrder [BC.pack "x"] [[]])
  print (wlCanonicalOrder [] [])
  print (wlCanonicalOrder [BC.pack "s"] [[0]])
"""

EXPECTED_FOLDS = [
    'MLit (NumberLit "int" "42")',
    'MLit (NumberLit "int" "0")',
    'MLit (NumberLit "int" "-9223372036854775808")',
    'MOp (MPrimOp "+#") [MLitArg (NumberLit "int" "12a"),'
    'MLitArg (NumberLit "int" "1")] [] Nothing',
    'MOp (MPrimOp "+#") [MLitArg (NumberLit "int" "007"),'
    'MLitArg (NumberLit "int" "1")] [] Nothing',
    'MOp (MPrimOp "+#") [MLitArg (NumberLit "int" ""),'
    'MLitArg (NumberLit "int" "1")] [] Nothing',
]

EXPECTED_WL = ["[1,0]", "[0]", "[]", "[0]"]


def _git(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", *args],
        capture_output=True,
        text=True,
        cwd=str(ROOT),
        timeout=120,
    )


def _worktree_dirty(paths: list[str]) -> bool:
    proc = _git("status", "--porcelain", "--", *paths)
    return bool(proc.stdout.strip())


def _pre_change_commit(marker: str, path: str) -> str:
    """Parent commit before ``marker`` appeared; ``HEAD`` if uncommitted.

    Resolves the introducer with ``git log --reverse -S`` and returns
    its first parent, so post-commit runs compare against true
    pre-change history instead of bare ``HEAD:``. While the fix is
    still uncommitted, ``HEAD`` itself is the pre-change image.
    """
    if _worktree_dirty([f"native-hs/mstg/{path}"]):
        return "HEAD"
    proc = _git(
        "log", "-n", "1", "--reverse", "--format=%P", "-S", marker, "--",
        f"native-hs/mstg/{path}",
    )
    parents = proc.stdout.strip().split()
    return parents[0] if parents else "HEAD"


def _show_at(commit: str, name: str) -> str:
    proc = _git("show", f"{commit}:native-hs/mstg/{name}")
    if proc.returncode != 0:
        raise unittest.SkipTest(f"no pre-image for {name} at {commit}")
    return proc.stdout


def _lint_scope() -> dict:
    proc = subprocess.run(
        [sys.executable, str(LINT), *(str(MSTG / f) for f in FOCUS_FILES),
         "--json", "/tmp/hs-mstg-opt-audit-lint.json"],
        capture_output=True,
        text=True,
        cwd=str(ROOT),
        timeout=600,
    )
    _ = proc
    import json

    return json.loads(
        Path("/tmp/hs-mstg-opt-audit-lint.json").read_text(encoding="utf-8")
    )


def _pinned_ghc() -> str | None:
    cand = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if cand and Path(cand).is_file():
        return cand
    return None


def _sdkroot_env() -> dict[str, str]:
    env = dict(os.environ)
    if not env.get("SDKROOT"):
        try:
            proc = subprocess.run(
                ["xcrun", "--show-sdk-path"],
                capture_output=True,
                text=True,
                timeout=120,
            )
            if proc.returncode == 0 and proc.stdout.strip():
                env["SDKROOT"] = proc.stdout.strip()
        except OSError:
            pass
    return env


class HsMstgOptAuditTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        payload = _lint_scope()
        cls.findings: list[dict] = payload["findings"]

    def _rule_in(self, rule: str, name: str) -> list[dict]:
        return [
            f
            for f in self.findings
            if f["rule"] == rule and f["path"].endswith(f"mstg/{name}")
        ]

    # -- regression: pre-image had the partials, post-image does not ---

    def test_regression_preimage_had_partial_read(self) -> None:
        pre = _show_at(_pre_change_commit("digitsValue", "MstgOpt.hs"),
                       "MstgOpt.hs")
        self.assertIn("read rest", pre)
        self.assertIn("read text", pre)
        post = (MSTG / "MstgOpt.hs").read_text(encoding="utf-8")
        self.assertNotIn("read rest", post)
        self.assertNotIn("(read text", post)
        self.assertIn("digitsValue", post)

    def test_regression_preimage_had_bangbang(self) -> None:
        pre = _show_at(
            _pre_change_commit("Fail-closed WL indexing",
                               "CoreSemHasher.hs"),
            "CoreSemHasher.hs",
        )
        self.assertIn("!!", pre)
        post = (MSTG / "CoreSemHasher.hs").read_text(encoding="utf-8")
        # The only remaining ``!!`` is the Note prose naming the banned
        # operator; every ``!!``-bearing line is a ``--`` comment (the
        # linter likewise reports zero partials).
        code_uses = [
            line
            for line in post.splitlines()
            if "!!" in line and not line.lstrip().startswith("--")
        ]
        self.assertEqual(code_uses, [])
        self.assertIn("Note [Fail-closed WL indexing]", post)

    def test_regression_zero_partials_in_focus(self) -> None:
        partials = [f for f in self.findings if f["rule"] == "partial"]
        self.assertEqual(partials, [])

    def test_regression_notes_resolve(self) -> None:
        self.assertEqual(
            [f for f in self.findings if f["rule"] == "note-dangling"], [])
        self.assertEqual(
            [f for f in self.findings if f["rule"] == "note-duplicate"], [])
        text = (MSTG / "CoreSemHasher.hs").read_text(encoding="utf-8")
        defs = re.findall(r"^-- Note \[Fail-closed WL indexing\]",
                          text, re.M)
        self.assertEqual(len(defs), 1)
        sees = re.findall(r"See Note \[Fail-closed WL indexing\]", text)
        self.assertGreaterEqual(len(sees), 1)

    # -- positive (+): real pipeline folds + real WL order -------------

    @staticmethod
    def _build_probe(workdir: Path, ghc: str) -> Path:
        (workdir / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
        overlay = workdir / "overlay"
        overlay.mkdir(parents=True, exist_ok=True)
        # Binary-safe ``git archive`` (read-only overlay, never committed).
        binary = subprocess.run(
            ["git", "archive", "HEAD", "native-hs/jstg"],
            capture_output=True,
            cwd=str(ROOT),
            timeout=120,
        )
        if binary.returncode != 0:
            raise unittest.SkipTest("cannot materialize jstg overlay")
        with tarfile.open(fileobj=BytesIO(binary.stdout)) as tf:
            tf.extractall(path=str(overlay))
        binary_path = workdir / "probe"
        obj_dir = workdir / "obj"
        obj_dir.mkdir(exist_ok=True)
        cmd = (
            [ghc, "--make", "-O0", "-Wall", "-Werror", "-j2",
             "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory",
             "-package", "filepath", "-package", "ghc",
             "-i" + str(MSTG),
             "-i" + str(overlay / "native-hs" / "jstg"),
             "-main-is", "Main", str(workdir / "Probe.hs"),
             "-outputdir", str(obj_dir), "-o", str(binary_path)]
        )
        proc = subprocess.run(
            cmd,
            capture_output=True,
            text=True,
            cwd=str(ROOT),
            timeout=280,
            env=_sdkroot_env(),
        )
        if proc.returncode != 0:
            raise AssertionError(
                "probe build failed:\n" + proc.stdout[-4000:]
                + "\n" + proc.stderr[-4000:])
        return binary_path

    def _probe_output(self) -> list[str]:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC 9.14 unavailable")
        with tempfile.TemporaryDirectory(
                prefix="hs-mstg-opt-audit-") as tmp:
            workdir = Path(tmp)
            try:
                binary = self._build_probe(workdir, ghc)
            except AssertionError:
                raise
            proc = subprocess.run(
                [str(binary)],
                capture_output=True,
                text=True,
                timeout=120,
                env=_sdkroot_env(),
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            return proc.stdout.splitlines()

    def test_positive_boundary_folds(self) -> None:
        lines = self._probe_output()
        self.assertEqual(lines[:6], EXPECTED_FOLDS)

    def test_positive_wl_canonical_order(self) -> None:
        lines = self._probe_output()
        self.assertEqual(lines[6:10], EXPECTED_WL)

    # -- negative (-): malformed input fails closed; gate has teeth ---

    def test_negative_malformed_literals_do_not_fold(self) -> None:
        lines = self._probe_output()
        # ``12a`` / ``007`` / ``""`` survive the fold verbatim: no crash,
        # no silent miscompilation of malformed literals.
        for line in lines[3:6]:
            self.assertTrue(line.startswith("MOp (MPrimOp"), line)

    def test_negative_linter_still_flags_partials(self) -> None:
        import json

        for snippet, name in (
            ("f xs = xs !! 0\n", "probe-bangbang.hs"),
            ("f x = read x :: Integer\n", "probe-read.hs"),
        ):
            probe = Path(f"/tmp/hs-mstg-opt-audit-{name}")
            probe.write_text(snippet, encoding="utf-8")
            out = Path(f"/tmp/hs-mstg-opt-audit-{name}.json")
            proc = subprocess.run(
                [sys.executable, str(LINT), str(probe), "--json", str(out)],
                capture_output=True,
                text=True,
                cwd=str(ROOT),
                timeout=300,
            )
            _ = proc
            findings = json.loads(out.read_text(encoding="utf-8"))["findings"]
            self.assertTrue(
                any(f["rule"] == "partial" for f in findings),
                f"linter missed partial in {name}",
            )

    def test_negative_no_benchmark_specialcasing(self) -> None:
        # Diff the fix against its own pre-image (parent commit once
        # committed, worktree otherwise): added lines must carry no
        # benchmark-harness or symbol-name special-casing.
        pre = _pre_change_commit("Fail-closed WL indexing",
                                 "CoreSemHasher.hs")
        proc = _git("diff", pre, "--unified=0", "--",
                    "native-hs/mstg/MstgOpt.hs",
                    "native-hs/mstg/CoreSemHasher.hs")
        added = "\n".join(
            line[1:]
            for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++")
        )
        self.assertTrue(added.strip(), "expected a non-empty fix diff")
        for needle in ("nofib", "criterion", "weigh", "tasty-bench",
                       "gauge", "benchmark"):
            self.assertNotIn(needle, added.lower())
        self.assertNotRegex(added, r"==\s*\"[A-Za-z]")


if __name__ == "__main__":
    unittest.main()
