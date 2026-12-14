#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 hptool254 triad: oracle adjuncts from the ghc-pkg anchor.

Regression: on the exe-ghc lane --hc is a staged shim outside the
oracle root, so _oracle_stage2_tool(hc) missed hp2ps/hpc/haddock
(boilerplate.mk: Cannot find hp2ps). Positive (+): the verified
<root>/e4-host-ghc/bin/ghc-pkg -> stage1/<triple> symlink derives
the same-root/same-triple cabal-store stage2 adjuncts, behind
explicit/sibling precedence. Negative (-): wrong triple/root,
non-symlink or skewed ghc-pkg, symlinked/non-executable candidate
and non-adjunct tools refuse (no PATH fallback when isolated).
"""
from __future__ import annotations
import importlib.util, os, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location(
    "hptool254_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
TRIPLE = "aarch64-apple-darwin"
EVIL = "/nix/store/evil/bin/hp2ps"


def _exe(path):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("#!/bin/sh\nexit 0\n")
    path.chmod(0o755)
    return path


def _oracle(base, triple=TRIPLE, tool_triple=None, tools=("hp2ps",)):
    root = base / "oracle"
    tt = tool_triple or triple
    _exe(root / "cabal-store/stage1/host" / triple / "bin/ghc-pkg")
    link = root / "e4-host-ghc/bin/ghc-pkg"
    link.parent.mkdir(parents=True, exist_ok=True)
    link.symlink_to("../../cabal-store/stage1/host/%s/bin/ghc-pkg" % triple)
    out = {t: str(_exe(root / "cabal-store/stage2/host" / tt / "bin" / t))
           for t in tools}
    shim = str(_exe(base / "shim/ghc"))
    return root, str(link), shim, out


class HpTool254Triad(unittest.TestCase):
    def _resolve(self, name, hc, pkg, explicit=None):
        with mock.patch.dict(os.environ, {runner.ISOLATED_TOOLS_ENV: "1"}):
            with mock.patch("shutil.which", return_value=EVIL):
                return runner.resolve_tool(name, hc, pkg, explicit)

    def test_regression_hp2ps_from_ghc_pkg_anchor(self):
        # Failing-first: shim --hc + oracle --ghc-pkg resolved ""
        # before the fix (isolated: no PATH hp2ps either).
        with tempfile.TemporaryDirectory() as tmp:
            _, pkg, shim, out = _oracle(Path(tmp))
            self.assertEqual(self._resolve("hp2ps", shim, pkg), out["hp2ps"])

    def test_positive_all_adjuncts_and_precedence(self):
        with tempfile.TemporaryDirectory() as tmp:
            _, pkg, shim, out = _oracle(
                Path(tmp), tools=("hp2ps", "hpc", "haddock"))
            for name, want in out.items():
                self.assertEqual(self._resolve(name, shim, pkg), want, name)
            self.assertEqual(self._resolve("hp2ps", shim, pkg, "/x/tool"),
                             "/x/tool")
            sib = str(_exe(Path(shim).parent / "hp2ps"))
            self.assertEqual(self._resolve("hp2ps", shim, pkg), sib)

    def test_negative_wrong_triple_and_non_adjunct(self):
        with tempfile.TemporaryDirectory() as tmp:
            # Only other-triple stage2 tools exist (ambiguity bait):
            # never glob-pick them.
            _, pkg, shim, _ = _oracle(Path(tmp), tool_triple="x86_64-linux")
            self.assertEqual(self._resolve("hp2ps", shim, pkg), "")
        with tempfile.TemporaryDirectory() as tmp:
            _, pkg, shim, out = _oracle(Path(tmp), tools=("gs",))
            self.assertEqual(self._resolve("gs", shim, pkg), "")

    def test_negative_skewed_anchor_and_candidate(self):
        with tempfile.TemporaryDirectory() as tmp:
            root, pkg, shim, out = _oracle(Path(tmp))
            Path(pkg).unlink()
            _exe(Path(pkg))  # regular file, not the verified symlink
            self.assertEqual(self._resolve("hp2ps", shim, pkg), "")
            Path(pkg).unlink()
            Path(pkg).symlink_to(
                "../../../etc/%s/bin/ghc-pkg" % TRIPLE)
            self.assertEqual(self._resolve("hp2ps", shim, pkg), "")
            Path(pkg).unlink()
            Path(pkg).symlink_to("../../cabal-store/stage1/host/%s/bin/ghc"
                                 % TRIPLE)
            self.assertEqual(self._resolve("hp2ps", shim, pkg), "")
            self.assertEqual(self._resolve("hp2ps", shim, "rel/pkg"), "")
        with tempfile.TemporaryDirectory() as tmp:
            _, pkg, shim, out = _oracle(Path(tmp))
            cand = Path(out["hp2ps"])
            outside = _exe(Path(tmp) / "outside-bin/hp2ps")
            cand.unlink(); cand.symlink_to(outside)
            self.assertEqual(self._resolve("hp2ps", shim, pkg), "")
        with tempfile.TemporaryDirectory() as tmp:
            _, pkg, shim, out = _oracle(Path(tmp))
            Path(out["hp2ps"]).chmod(0o644)
            self.assertEqual(self._resolve("hp2ps", shim, pkg), "")


if __name__ == "__main__":
    unittest.main()
