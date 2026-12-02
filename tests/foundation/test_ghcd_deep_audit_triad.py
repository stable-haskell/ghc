#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-P6-GHCD-DEEP-AUDIT-TRIAD: ghcd industrial-quality deep-audit triad.

Runs ``scripts/lint_ghc_quality.py`` over the whole ``native-hs/ghcd/``
lane, pins the two real defects this lane repaired, and exercises the
repaired code end to end through the real pinned-GHC 9.14 modules:

* ``SidecarShard.splitQualified`` — previously implemented with the
  partial ``last`` (flagged ``partial ... 'last'`` at
  ``SidecarShard.hs:335``); now total via ``reverse``/``break``.
* ``ghcd-lsp.cabal`` — previously missing ``-Wmissing-export-lists``
  (the only ``flags`` finding in the lane); now matches the sibling
  ``ghcd-{cst,dap,mcp,}`` stanzas.

The 22 remaining ``catchall`` findings (all in ``GhcdDapJson.hs``) are
audited, not edited: every one scrutinises a ``Maybe Word8`` byte class
or a masked-nibble total map and fails closed (``Nothing`` / skip /
dispatch to the total continuation). None sits on an extensible wire,
RPC, or AST sum, so rewriting the verified total parser would churn
behavior for zero benefit. The audit leg pins that containment
mechanically.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix lint failures (one ``partial`` + one
  ``flags`` finding) are gone, and the previously-``last``-based
  ``splitQualified`` answers its exact historical table.
* positive (+): valid boundary/real-corpus inputs across the repaired
  paths — qualified, bare, empty, and dotted spellings;
  ``truncateDetail`` budgets; ``SHARD1`` summary round-trip;
  ``renderJson``/``parseJson`` round-trips — plus a strict-flags
  (``-Wall -Werror -j2`` incl. ``-Wmissing-export-lists``) build of the
  probe against the real modules, and clean ``Note`` cross-references.
* negative (-): corrupt/truncated/bit-flipped/foreign inputs fail closed
  (``Left``/``Nothing``, never a throw — the probe exiting 0 is the
  pin), and the linter oracle itself is not weakened (the 22 advisory
  catchalls are still reported).
"""

from __future__ import annotations

import glob
import importlib.util
import json
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
OUT = Path("/tmp/wo-b6-ghcd-deep-audit")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Exact historical ``splitQualified`` table (verified against the old
# ``last``-index implementation before the rewrite; the rewrite must
# answer every row identically).
SPLIT_CASES = [
    ("Mod.name", '(Just "Mod","name")'),
    ("A.B.C", '(Just "A.B","C")'),
    ("name", '(Nothing,"name")'),
    ("", '(Nothing,"")'),
    (".", '(Just "","")'),
    ("a.", '(Just "a","")'),
    (".a", '(Just "","a")'),
    ("..", '(Just ".","")'),
    ("a..b", '(Just "a.","b")'),
    ("Prelude.Data.List.map", '(Just "Prelude.Data.List","map")'),
]

TRUNC_CASES = [
    (5, "abcdefg", '"ab..."'),
    (3, "abcdef", '"abc"'),
    (0, "x", '""'),
    (10, "hi", '"hi"'),
]

PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as B
import SidecarShard
  ( decodeShardSummary
  , emptyShard
  , encodeShardSummary
  , splitQualified
  , truncateDetail
  )
import GhcdDapJson (Json (..), parseJson, renderJson)

emit :: String -> String -> IO ()
emit label val = putStrLn (label ++ " => " ++ val)

main :: IO ()
main = do
  mapM_ (\(s, _w) -> emit ("SQ " ++ show s) (show (splitQualified s)))
    [ ("Mod.name", ()), ("A.B.C", ()), ("name", ()), ("", ())
    , (".", ()), ("a.", ()), (".a", ()), ("..", ())
    , ("a..b", ()), ("Prelude.Data.List.map", ())
    ]
  mapM_ (\(n, s) -> emit ("TR " ++ show n ++ " " ++ show s)
                  (show (truncateDetail n s)))
    [(5, "abcdefg"), (3, "abcdef"), (0, "x"), (10, "hi")]
  let good = encodeShardSummary emptyShard
  emit "SH good" (show (decodeShardSummary good))
  emit "SH empty" (show (decodeShardSummary ""))
  emit "SH magic" (show (decodeShardSummary "NOPE|0|0|0|0"))
  emit "SH badsum" (show (decodeShardSummary "SHARD1|0|0|0|999999"))
  emit "SH trunc" (show (decodeShardSummary (init good)))
  emit "SH flip" (show (decodeShardSummary ("SHARD1|1|0|0|0")))
  mapM_ (\(name, bs) -> emit ("PJ " ++ name) (show (parseJson bs)))
    [ ("null", B.pack [0x6e, 0x75, 0x6c, 0x6c])
    , ("true", B.pack [0x74, 0x72, 0x75, 0x65])
    , ("arr", B.pack [0x5b, 0x31, 0x2c, 0x32, 0x5d])
    , ("obj", B.pack [0x7b, 0x22, 0x61, 0x22, 0x3a, 0x31, 0x7d])
    , ("empty", B.empty)
    , ("lbrace", B.pack [0x7b])
    , ("arrtrunc", B.pack [0x5b, 0x31, 0x2c])
    , ("leadzero", B.pack [0x30, 0x31])
    , ("lonesurr", B.pack [0x22, 0x5c, 0x75, 0x64, 0x38, 0x30, 0x30, 0x22])
    , ("overlong", B.pack [0x22, 0xC0, 0xAF, 0x22])
    , ("ctrl", B.pack [0x01])
    ]
  emit "RT" (show (parseJson (renderJson (JArr [JNum 1, JStr "a", JBool True]))))
  putStrLn "PROBE-DONE"
"""


def _find_ghc() -> str:
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _run(cmd, *, cwd=ROOT, timeout=900, proc_input=None):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        input=proc_input,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def _lint_findings():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
    lint = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = lint
    spec.loader.exec_module(lint)
    findings, note_stats = lint.lint_roots([str(GHCD.relative_to(ROOT))])
    return findings, note_stats


class GhcdDeepAuditTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        BIN.mkdir(parents=True, exist_ok=True)
        probe = OUT / "AuditProbe.hs"
        probe.write_text(PROBE_SRC, encoding="utf-8")
        proc = _run(
            [cls.ghc] + STRICT_FLAGS
            + ["--make", str(probe), "-inative-hs/ghcd",
               "-outputdir", str(OUT / "obj"), "-o", str(BIN / "audit-probe")],
            timeout=600,
        )
        if proc.returncode != 0:
            raise AssertionError(
                "audit probe build failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
            )
        run = _run([str(BIN / "audit-probe")], timeout=300)
        if run.returncode != 0:
            raise AssertionError(
                "audit probe threw (not total):\n"
                + run.stdout.decode("utf-8", "replace")[-4000:]
            )
        cls.probe_lines = run.stdout.decode("utf-8", "replace").splitlines()
        cls.by_label = {}
        for line in cls.probe_lines:
            if " => " in line:
                label, _, val = line.partition(" => ")
                cls.by_label[label] = val
        cls.findings, cls.note_stats = _lint_findings()

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- regression leg -------------------------------------------------

    def test_regression_partial_and_flags_fixed(self) -> None:
        """The exact pre-fix lint failures are gone: one ``partial``
        (``last`` in ``SidecarShard.hs``) plus one ``flags``
        (``-Wmissing-export-lists`` in ``ghcd-lsp.cabal``)."""
        bad = [f for f in self.findings
               if f["rule"] in ("partial", "flags")]
        self.assertEqual(bad, [], msg="remaining findings: %r" % (bad,))

    def test_regression_split_qualified_table(self) -> None:
        """The rewritten ``splitQualified`` answers the exact historical
        table the ``last``-based implementation produced."""
        for spelling, want in SPLIT_CASES:
            self.assertEqual(
                self.by_label.get("SQ " + json.dumps(spelling)), want,
                msg="splitQualified %r" % spelling)

    # -- positive (+) leg ------------------------------------------------

    def test_positive_truncate_budgets(self) -> None:
        for n, s, want in TRUNC_CASES:
            self.assertEqual(
                self.by_label.get("TR %d %s" % (n, json.dumps(s))), want,
                msg="truncateDetail %d %r" % (n, s))

    def test_positive_shard_summary_round_trip(self) -> None:
        self.assertEqual(self.by_label.get("SH good"), "Just (0,0,0)")

    def test_positive_json_round_trips(self) -> None:
        self.assertEqual(self.by_label.get("PJ null"), "Right JNull")
        self.assertEqual(self.by_label.get("PJ true"),
                         "Right (JBool True)")
        self.assertEqual(self.by_label.get("PJ arr"),
                         "Right (JArr [JNum 1,JNum 2])")
        self.assertEqual(self.by_label.get("PJ obj"),
                         'Right (JObj [("a",JNum 1)])')
        self.assertEqual(
            self.by_label.get("RT"),
            "Right (JArr [JNum 1,JStr \"a\",JBool True])")

    def test_positive_probe_strict_build_and_notes(self) -> None:
        """The probe built clean under the full strict flag set
        (``-Wall -Werror -j2`` incl. ``-Wmissing-export-lists``) and the
        lane has no dangling/duplicate ``Note`` cross-references."""
        self.assertIn("PROBE-DONE", self.probe_lines)
        self.assertEqual(self.note_stats.get("dangling"), 0)
        dupes = [f for f in self.findings
                 if f["rule"] == "note-duplicate"]
        self.assertEqual(dupes, [])

    def test_positive_catchall_containment(self) -> None:
        """Audit pin: every remaining ``_ ->`` sits in
        ``GhcdDapJson.hs`` (byte-class/total-map fallbacks), never on a
        wire/RPC/AST sum elsewhere in the lane."""
        files = sorted({f["path"] for f in self.findings
                        if f["rule"] == "catchall"})
        self.assertEqual(files, ["native-hs/ghcd/GhcdDapJson.hs"],
                         msg="catchall escaped audit scope: %r" % (files,))

    # -- negative (-) leg -------------------------------------------------

    def test_negative_shard_summary_refusals(self) -> None:
        self.assertEqual(self.by_label.get("SH empty"), "Nothing")
        self.assertEqual(self.by_label.get("SH magic"), "Nothing")
        self.assertEqual(self.by_label.get("SH badsum"), "Nothing")
        self.assertEqual(self.by_label.get("SH trunc"), "Nothing")
        self.assertEqual(self.by_label.get("SH flip"), "Nothing")

    def test_negative_json_corrupt_refusals(self) -> None:
        for bad in ("empty", "lbrace", "arrtrunc", "leadzero",
                    "lonesurr", "overlong", "ctrl"):
            val = self.by_label.get("PJ " + bad)
            self.assertTrue(val is not None and val.startswith("Left "),
                            msg="PJ %s answered %r" % (bad, val))
        self.assertIn("PROBE-DONE", self.probe_lines)

    def test_negative_oracle_not_weakened(self) -> None:
        """INV-TEST-003: the audit did not silence the oracle — the 22
        advisory catchalls are still reported (not baselined away)."""
        n = sum(1 for f in self.findings if f["rule"] == "catchall")
        self.assertEqual(n, 22, msg="catchall count moved: %d" % n)


if __name__ == "__main__":
    unittest.main()
