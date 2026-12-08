# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified-ghcd LSP epoch fingerprints (w183).

INV-COMP-008 binds every running ghcd incremental-diagnostic cache to
the active toolchain. The checker epoch (``wEpoch``) alone cannot see an
out-of-band RTS or ``.pkg-cas`` rebuild, so an epoch-only result tag
re-serves the stale snapshot; framing headers were equally lenient:
``openDoc``/``didChange`` ignored ``textDocument.version`` entirely and
a present-but-malformed span field (``startLine`` as a string, a
fraction, a negative) collapsed to ``Nothing`` and silently applied
with defaults.

The fix (``IncrementalChecker`` + ``LspServer``, this slice only)
seals ``(epoch, RTS fingerprint, .pkg-cas fingerprint)`` with the same
OS SHA-256 as ``HSig`` (``epochFingerprint``), binds it to the sorted
diagnostic snapshot (``diagCacheKey``/``diagCacheKeyOf``), rejects
anything else (``isDiagCacheStale``/``isDiagCacheStaleFor``), and
refuses malformed ``textDocument.version`` (``docVersionOf``,
``-32602 version-bad-header``, state unmutated) and malformed
``didChange`` span fields (``spanFieldBad`` feeding ``-32602
edit-bad-range``) fail-closed. Position bodies were already strict via
``requestPos`` and stay strict.

Regression: pre-fix, malformed versions/spans were silently accepted,
and no toolchain-bound key existed (epoch-only tags hit across RTS
bumps). The probe pins the refusing/missing behavior.

Positive (+): deterministic keys (order-insensitive, byte-identical
reruns), valid/absent versions accepted end-to-end, pull
``unchanged``/``full`` round-trip intact under the toolchain tag.

Negative (-): string/negative/fractional versions, string positions,
negative characters, non-object positions, tampered/truncated/empty
keys, RTS/``.pkg-cas``/epoch/item bumps, and ``GhcdMcpHs.hs``
remaining untouched all fail closed.

Prerequisites: GHC 9.14 on ``PATH`` (``PINNED_GHC``) or
``~/.ghcup/bin/ghc``.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PACKAGES = [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
]

INCLUDE_FLAGS = [
    "-inative-hs/ghcd",
]


def _ghc() -> str:
    """Resolve the pinned GHC without inheriting a bare-PATH failure."""
    for cand in (
        os.environ.get("PINNED_GHC"),
        shutil.which("ghc"),
        os.path.expanduser("~/.ghcup/bin/ghc"),
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
    ):
        # job-1646: exists() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the next candidate.
        try:
            if cand and Path(cand).exists():
                return cand
        except OSError:
            continue
    return "ghc"


def _run(argv, timeout, cwd=ROOT):
    """Run a probe, capturing output; never raise on nonzero exit."""
    return subprocess.run(
        argv,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        cwd=str(cwd),
        timeout=timeout,
    )


PROBE_SRC = r"""module Main (main) where

import Data.List (isInfixOf)
import IncrementalChecker (diagCacheKey, epochFingerprint, isDiagCacheStale)
import LspServer
  ( ServerState
  , diagCacheKeyOf
  , handleJson
  , isDiagCacheStaleFor
  , newServerAt
  , pullResultIdWithToolchain
  , serverDiagnostics
  , workspacePullDiagnostic
  )

rtsA :: String
rtsA = "rts-9.14-hashA"

rtsB :: String
rtsB = "rts-9.14-hashB"

casA :: String
casA = "pkgcas-schema7-aaa"

casB :: String
casB = "pkgcas-schema7-aab"

itemsAB :: [(String, Int, String)]
itemsAB = [("Mod.f", 10, "hole: x"), ("Mod.g", 20, "error: stub")]

itemsBA :: [(String, Int, String)]
itemsBA = [("Mod.g", 20, "error: stub"), ("Mod.f", 10, "hole: x")]

itemsC :: [(String, Int, String)]
itemsC = [("Mod.f", 10, "hole: y")]

srv0 :: ServerState
srv0 = newServerAt 1 "" [] [] [] []

main :: IO ()
main = do
  let results = regressionChecks ++ positiveChecks ++ negativeChecks
  mapM_ report results
  let failures = length [() | (_, ok) <- results, not ok]
  putStrLn ("W183PROBE: failures: " ++ show failures)
  putStrLn ("W183PROBE: checks: " ++ show (length results))

report :: (String, Bool) -> IO ()
report (name, ok) =
  putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ name)

regressionChecks :: [(String, Bool)]
regressionChecks =
  [ ("epoch-fp-deterministic", epochFingerprint 3 rtsA casA == epochFingerprint 3 rtsA casA)
  , ("epoch-fp-rts-bump-misses", epochFingerprint 3 rtsA casA /= epochFingerprint 3 rtsB casA)
  , ("epoch-fp-pkg-bump-misses", epochFingerprint 3 rtsA casA /= epochFingerprint 3 rtsA casB)
  , ("epoch-fp-epoch-bump-misses", epochFingerprint 3 rtsA casA /= epochFingerprint 4 rtsA casA)
  , ("diagkey-order-insensitive", diagCacheKey 3 rtsA casA itemsAB == diagCacheKey 3 rtsA casA itemsBA)
  , ("diagkey-rts-bump-misses", diagCacheKey 3 rtsA casA itemsAB /= diagCacheKey 3 rtsB casA itemsAB)
  , ("diagkey-pkg-bump-misses", diagCacheKey 3 rtsA casA itemsAB /= diagCacheKey 3 rtsA casB itemsAB)
  , ("diagkey-items-bump-misses", diagCacheKey 3 rtsA casA itemsAB /= diagCacheKey 3 rtsA casA itemsC)
  , ("stale-on-rts-bump", isDiagCacheStale (diagCacheKey 3 rtsA casA itemsAB) 3 rtsB casA itemsAB)
  , ("stale-on-pkg-bump", isDiagCacheStale (diagCacheKey 3 rtsA casA itemsAB) 3 rtsA casB itemsAB)
  , ("fresh-key-accepted", not (isDiagCacheStale (diagCacheKey 3 rtsA casA itemsAB) 3 rtsA casA itemsAB))
  , ("tampered-key-stale", isDiagCacheStale "diag-tampered" 3 rtsA casA itemsAB)
  , wireVersionStringRefused
  , wireVersionNegativeRefused
  , wireVersionFractionRefused
  , wireSpanStringRefused
  , wireHoverStringPosRefused
  , wireHoverNegativeCharRefused
  , wireDefNonObjectPosRefused
  ]

wireVersionStringRefused :: (String, Bool)
wireVersionStringRefused = ("wire-version-string-refused", refused && unmutated)
  where
    msg = "{\"jsonrpc\":\"2.0\",\"id\":21,\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{\"uri\":\"file://1\",\"version\":\"bad\"},\"text\":\"f = 1\"}}"
    (srv1, outs) = handleJson srv0 msg
    refused = any (isInfixOf "version-bad-header") outs && any (isInfixOf "-32602") outs
    unmutated = serverDiagnostics srv1 == serverDiagnostics srv0

wireVersionNegativeRefused :: (String, Bool)
wireVersionNegativeRefused = ("wire-version-negative-refused", refused && unmutated)
  where
    msg = "{\"jsonrpc\":\"2.0\",\"id\":22,\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{\"uri\":\"file://1\",\"version\":-1},\"text\":\"f = 1\"}}"
    (srv1, outs) = handleJson srv0 msg
    refused = any (isInfixOf "version-bad-header") outs && any (isInfixOf "-32602") outs
    unmutated = serverDiagnostics srv1 == serverDiagnostics srv0

wireVersionFractionRefused :: (String, Bool)
wireVersionFractionRefused = ("wire-version-fraction-refused", refused && unmutated)
  where
    msg = "{\"jsonrpc\":\"2.0\",\"id\":23,\"method\":\"textDocument/didChange\",\"params\":{\"textDocument\":{\"uri\":\"file://1\",\"version\":1.5},\"text\":\"f = 2\"}}"
    (srv1, outs) = handleJson srv0 msg
    refused = any (isInfixOf "version-bad-header") outs && any (isInfixOf "-32602") outs
    unmutated = serverDiagnostics srv1 == serverDiagnostics srv0

wireSpanStringRefused :: (String, Bool)
wireSpanStringRefused = ("wire-span-string-refused", refused && unmutated)
  where
    msg = "{\"jsonrpc\":\"2.0\",\"id\":24,\"method\":\"textDocument/didChange\",\"params\":{\"startLine\":\"bad\",\"text\":\"x\"}}"
    (srv1, outs) = handleJson srv0 msg
    refused = any (isInfixOf "edit-bad-range") outs && any (isInfixOf "-32602") outs
    unmutated = serverDiagnostics srv1 == serverDiagnostics srv0

wireHoverStringPosRefused :: (String, Bool)
wireHoverStringPosRefused = ("wire-hover-string-pos-refused", refused)
  where
    msg = "{\"jsonrpc\":\"2.0\",\"id\":25,\"method\":\"textDocument/hover\",\"params\":{\"position\":{\"line\":\"bad\",\"character\":0}}}"
    (_srv1, outs) = handleJson srv0 msg
    refused = any (isInfixOf "-32602") outs && any (isInfixOf "invalid params") outs

wireHoverNegativeCharRefused :: (String, Bool)
wireHoverNegativeCharRefused = ("wire-hover-negative-char-refused", refused)
  where
    msg = "{\"jsonrpc\":\"2.0\",\"id\":26,\"method\":\"textDocument/hover\",\"params\":{\"position\":{\"line\":0,\"character\":-1}}}"
    (_srv1, outs) = handleJson srv0 msg
    refused = any (isInfixOf "-32602") outs && any (isInfixOf "invalid params") outs

wireDefNonObjectPosRefused :: (String, Bool)
wireDefNonObjectPosRefused = ("wire-def-nonobject-pos-refused", refused)
  where
    msg = "{\"jsonrpc\":\"2.0\",\"id\":27,\"method\":\"textDocument/definition\",\"params\":{\"position\":3}}"
    (_srv1, outs) = handleJson srv0 msg
    refused = any (isInfixOf "-32602") outs && any (isInfixOf "invalid params") outs

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("valid-version-accepted", acceptedValid)
  , ("absent-version-accepted", acceptedAbsent)
  , ("toolchain-tag-agrees", pullResultIdWithToolchain rtsA casA 3 witems == diagCacheKeyOf 3 rtsA casA witems)
  , ("toolchain-tag-bump-misses", pullResultIdWithToolchain rtsA casA 3 witems /= pullResultIdWithToolchain rtsB casA 3 witems)
  , ("pull-unchanged-on-fresh", pullFreshOk)
  , ("pull-full-on-stale", pullStaleOk)
  ]
  where
    witems = [(1, 10, "hole: x")]
    validMsg = "{\"jsonrpc\":\"2.0\",\"id\":31,\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{\"uri\":\"file://1\",\"version\":3},\"text\":\"f = 1\"}}"
    (_sv, validOuts) = handleJson srv0 validMsg
    acceptedValid = any (isInfixOf "publishDiagnostics") validOuts && not (any (isInfixOf "-32602") validOuts)
    absentMsg = "{\"jsonrpc\":\"2.0\",\"id\":32,\"method\":\"textDocument/didOpen\",\"params\":{\"text\":\"f = 1\"}}"
    (_sa, absentOuts) = handleJson srv0 absentMsg
    acceptedAbsent = any (isInfixOf "publishDiagnostics") absentOuts && not (any (isInfixOf "-32602") absentOuts)
    pullFreshOk = case workspacePullDiagnostic srv0 Nothing of
      (_kind, cur, _items) -> case workspacePullDiagnostic srv0 (Just cur) of
        (kind2, cur2, items2) -> kind2 == "unchanged" && cur2 == cur && null items2
    pullStaleOk = case workspacePullDiagnostic srv0 Nothing of
      (_kind, cur, _items) -> case workspacePullDiagnostic srv0 (Just "diag-stale-tag") of
        (kind2, cur2, _items2) -> kind2 == "full" && cur2 == cur

negativeChecks :: [(String, Bool)]
negativeChecks =
  [ ("empty-items-key-differs", diagCacheKey 3 rtsA casA [] /= diagCacheKey 3 rtsA casA itemsAB)
  , ("empty-key-stale", isDiagCacheStale "" 3 rtsA casA itemsAB)
  , ("truncated-key-stale", isDiagCacheStale "diag-" 3 rtsA casA itemsAB)
  , ("workspace-wrapper-agrees", diagCacheKeyOf 3 rtsA casA [(1, 10, "hole: x")] == diagCacheKey 3 rtsA casA [("1", 10, "hole: x")])
  , ("workspace-stale-for-bump", isDiagCacheStaleFor (diagCacheKeyOf 3 rtsA casA [(1, 10, "hole: x")]) 3 rtsB casA [(1, 10, "hole: x")])
  , ("workspace-fresh-accepted", not (isDiagCacheStaleFor (diagCacheKeyOf 3 rtsA casA [(1, 10, "hole: x")]) 3 rtsA casA [(1, 10, "hole: x")]))
  ]
"""


class UnifiedW183GhcdLspTriadTests(unittest.TestCase):
    """INV-COMP-008 epoch-fingerprint triad for ghcd incremental LSP."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w183-ghcd-lsp-"))
        bindir = cls.tmp / "bin"
        bindir.mkdir(parents=True, exist_ok=True)
        objdir = cls.tmp / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        probe = cls.tmp / "W183Probe.hs"
        probe.write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = bindir / "w183probe"
        extra = ["-lcrypto"] if sys.platform.startswith("linux") else []
        build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGES,
             *INCLUDE_FLAGS, *extra,
             str(probe), "-outputdir", str(objdir),
             "-o", str(cls.probe_bin)],
            timeout=900,
        )
        if build.returncode != 0:
            raise AssertionError(
                "unified w183 probe build failed (-Wall -Werror):\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )
        cls.outputs = []
        cls.returncodes = []
        for _ in range(2):
            run = _run([str(cls.probe_bin)], timeout=300)
            output = (
                run.stdout.decode("utf-8", "replace")
                + run.stderr.decode("utf-8", "replace")
            )
            cls.outputs.append(output)
            cls.returncodes.append(run.returncode)
        cls.output = cls.outputs[0]
        cls.returncode = cls.returncodes[0]
        if cls.returncode != 0:
            raise AssertionError(
                "unified w183 probe run failed:\n" + cls.output[-4000:]
            )

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression legs ------------------------------------------------
    def test_regression_probe_green(self) -> None:
        """The pre-fix tree (silent version acceptance, epoch-only tags) fails here."""
        self.assertEqual(self.returncode, 0)
        self.assertIn("W183PROBE: failures: 0", self.output)
        self.assertNotIn("[FAIL]", self.output)

    def test_regression_toolchain_bump_misses(self) -> None:
        """RTS/.pkg-cas/epoch bumps deterministically miss the stale key."""
        for leg in (
            "[PASS] epoch-fp-rts-bump-misses",
            "[PASS] epoch-fp-pkg-bump-misses",
            "[PASS] epoch-fp-epoch-bump-misses",
            "[PASS] diagkey-rts-bump-misses",
            "[PASS] diagkey-pkg-bump-misses",
            "[PASS] diagkey-items-bump-misses",
            "[PASS] stale-on-rts-bump",
            "[PASS] stale-on-pkg-bump",
        ):
            self.assertIn(leg, self.output)

    def test_regression_malformed_headers_refused(self) -> None:
        """Malformed version/span/position headers refuse fail-closed."""
        for leg in (
            "[PASS] wire-version-string-refused",
            "[PASS] wire-version-negative-refused",
            "[PASS] wire-version-fraction-refused",
            "[PASS] wire-span-string-refused",
            "[PASS] wire-hover-string-pos-refused",
            "[PASS] wire-hover-negative-char-refused",
            "[PASS] wire-def-nonobject-pos-refused",
        ):
            self.assertIn(leg, self.output)

    def test_regression_strict_wiring_present(self) -> None:
        """The fix wiring is pinned in the built sources."""
        lsp = (GHCD / "LspServer.hs").read_text(encoding="utf-8")
        self.assertIn("docVersionOf msg of", lsp)
        self.assertIn("spanFieldBad msg", lsp)
        self.assertIn("version-bad-header", lsp)
        self.assertIn("edit-bad-range: invalid range", lsp)
        self.assertIn("pullResultIdWithToolchain", lsp)
        self.assertIn("diagCacheKeyOf", lsp)
        self.assertIn("isDiagCacheStaleFor", lsp)
        self.assertIn("Note [INV-COMP-008 epoch fingerprints and strict version headers]", lsp)
        incr = (GHCD / "IncrementalChecker.hs").read_text(encoding="utf-8")
        self.assertIn("epochFingerprint", incr)
        self.assertIn("diagCacheKey", incr)
        self.assertIn("isDiagCacheStale", incr)
        self.assertIn("Note [INV-COMP-008 epoch fingerprints]", incr)
        self.assertIn("sha256String", incr)

    # -- positive legs --------------------------------------------------
    def test_positive_deterministic_and_valid_accepted(self) -> None:
        """Keys are deterministic; valid/absent versions serve end-to-end."""
        for leg in (
            "[PASS] epoch-fp-deterministic",
            "[PASS] diagkey-order-insensitive",
            "[PASS] fresh-key-accepted",
            "[PASS] valid-version-accepted",
            "[PASS] absent-version-accepted",
            "[PASS] toolchain-tag-agrees",
            "[PASS] pull-unchanged-on-fresh",
            "[PASS] pull-full-on-stale",
        ):
            self.assertIn(leg, self.output)

    def test_positive_repeat_run_green(self) -> None:
        """A second consecutive run is byte-identical green (deterministic)."""
        self.assertEqual(self.returncodes[1], 0)
        self.assertIn("W183PROBE: failures: 0", self.outputs[1])
        self.assertNotIn("[FAIL]", self.outputs[1])
        self.assertEqual(self.outputs[1], self.output)

    # -- negative legs --------------------------------------------------
    def test_negative_tampered_keys_fail_closed(self) -> None:
        """Tampered, truncated, and empty keys miss, never hit."""
        for leg in (
            "[PASS] tampered-key-stale",
            "[PASS] empty-items-key-differs",
            "[PASS] empty-key-stale",
            "[PASS] truncated-key-stale",
            "[PASS] workspace-wrapper-agrees",
            "[PASS] workspace-stale-for-bump",
            "[PASS] workspace-fresh-accepted",
        ):
            self.assertIn(leg, self.output)

    def test_negative_mcp_surface_untouched(self) -> None:
        """The MCP surface is out of scope: no new symbols leak into it."""
        mcp = (GHCD / "GhcdMcpHs.hs").read_text(encoding="utf-8")
        self.assertNotIn("epochFingerprint", mcp)
        self.assertNotIn("diagCacheKey", mcp)
        self.assertNotIn("docVersionOf", mcp)
        untouched = _run(
            ["git", "diff", "--quiet", "--", "native-hs/ghcd/GhcdMcpHs.hs"],
            timeout=120,
        )
        self.assertEqual(untouched.returncode, 0)


if __name__ == "__main__":
    unittest.main()
