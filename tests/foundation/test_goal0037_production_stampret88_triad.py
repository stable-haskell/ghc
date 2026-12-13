#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""stampret88 triad: boot-archive stamp survives jvm/compiler retirement.

Regression: RTS-only trees silently stamped an RTS-only digest, and a
legacy stamp could pass once ``jvm/compiler/src`` is deleted. Unified
mode stamps every compute_boot_epoch root (*.hs/*.cabal) + RTS +
validator under a v2 sentinel (v1 mstg-only stamps are stale), a legacy
secondary tree never hides unified sources, a present stage1 exe joins
the bytecode digest, and partial trees fail closed.
Positive: unified/legacy round-trip fresh; legacy digests historical.
Negative: RTS-only/compiler-only/empty/cabal-only refuse; cross-mode
stale; split caches excluded; unstamped stays unstamped."""
from __future__ import annotations
import sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import boot_archive_stamp as bs  # noqa: E402

RTS = b"class Rts {}\n"; COMP = b"class Split {}\n"; UNI = b"module MstgToJvmClass where\n"

def _w(root: Path, rel: str, data: bytes) -> Path:
    p = root / rel; p.parent.mkdir(parents=True, exist_ok=True); p.write_bytes(data); return p

def _legacy(root: Path) -> None:
    _w(root, "jvm/compiler/src/ghcjvm/compiler/Split.java", COMP)
    _w(root, "jvm/rts/src/ghcjvm/rts/Rts.java", RTS)

def _unified(root: Path) -> None:
    _w(root, "native-hs/mstg/MstgToJvmClass.hs", UNI)
    _w(root, "jvm/rts/src/ghcjvm/rts/Rts.java", RTS)

class Stampret88Triad(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(); self.addCleanup(self._tmp.cleanup)
        self.base = Path(self._tmp.name)

    def _tree(self, name: str, build) -> Path:
        root = self.base / name; root.mkdir(); build(root); return root

    def _evidence(self, name="ev.txt", text="producer x\n") -> Path:
        p = self.base / name; p.write_text(text, encoding="utf-8"); return p

    def test_regression_rts_only_refuses(self):
        root = self._tree("rts-only", lambda r: _w(r, "jvm/rts/src/R.java", RTS))
        with self.assertRaises(bs.StampError):
            bs.compute_digests(root)

    def test_negative_partial_and_empty_refuse(self):
        comp_only = self._tree("comp-only", lambda r: _w(r, "jvm/compiler/src/C.java", COMP))
        with self.assertRaises(bs.StampError):
            bs.compute_digests(comp_only)
        with self.assertRaises(bs.StampError):
            bs.compute_digests(self._tree("empty", lambda r: None))

    def test_positive_unified_roundtrip_fresh(self):
        root = self._tree("unified", _unified); ev = self._evidence()
        closure = self.base / "closure"; closure.mkdir()
        bs.stamp(ev, root, closure)
        self.assertEqual(bs.check(ev, root, closure)["status"], bs.STATUS_FRESH)
        recorded = bs.read_closure_stamps(closure)
        self.assertEqual(recorded, bs.compute_digests(root))

    def test_positive_unified_change_stale(self):
        root = self._tree("unified2", _unified); ev = self._evidence()
        bs.stamp(ev, root)
        _w(root, "native-hs/mstg/MstgToJvmClass.hs", UNI + b"-- changed\n")
        self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_STALE)
        bs.stamp(ev, root)
        _w(root, "jvm/rts/src/ghcjvm/rts/Rts.java", RTS + b"// changed\n")
        self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_STALE)

    def test_positive_legacy_digest_unchanged(self):
        root = self._tree("legacy", _legacy)
        expected = bs.digest_entries([
            ("jvm/compiler/src/ghcjvm/compiler/Split.java", COMP),
            ("jvm/rts/src/ghcjvm/rts/Rts.java", RTS)])
        got = bs.compute_digests(root)
        self.assertEqual(got[bs.SOURCE_SHA_KEY], expected)
        self.assertEqual(got[bs.BYTECODE_SHA_KEY], expected)
        ev = self._evidence(); bs.stamp(ev, root)
        self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_FRESH)

    def test_regression_legacy_stamp_stale_in_unified_tree(self):
        legacy = self._tree("legacy2", _legacy); unified = self._tree("unified3", _unified)
        ev = self._evidence(); bs.stamp(ev, legacy)
        self.assertEqual(bs.check(ev, unified)["status"], bs.STATUS_STALE)
        ev2 = self._evidence("ev2.txt"); bs.stamp(ev2, unified)
        self.assertEqual(bs.check(ev2, legacy)["status"], bs.STATUS_STALE)

    def test_negative_split_cache_not_in_unified_digest(self):
        root = self._tree("unified4", _unified)
        before = bs.compute_digests(root)
        _w(root, ".build/jvm/compiler/Split.class", b"stale-split-class")
        jar = root / ".build/jvm/ghc-jvm-compiler.jar"; jar.parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar, "w") as z:
            z.writestr("ghcjvm/compiler/Split.class", b"stale-split-class")
        self.assertEqual(bs.compute_digests(root), before)

    def test_positive_unified_rts_bytecode_separate_from_source(self):
        root = self._tree("unified5", _unified)
        src = bs.compute_digests(root)[bs.SOURCE_SHA_KEY]
        _w(root, ".build/jvm/rts/Rts.class", b"rts-class-v1")
        got = bs.compute_digests(root)
        self.assertEqual(got[bs.SOURCE_SHA_KEY], src)
        self.assertNotEqual(got[bs.BYTECODE_SHA_KEY], src)
        self.assertNotEqual(got[bs.BYTECODE_SHA_KEY],
                            bs.digest_entries([(".build/jvm/rts/Rts.class", b"rts-class-v1")]))

    def test_negative_unstamped_and_malformed_evidence(self):
        root = self._tree("unified6", _unified)
        self.assertEqual(bs.check(self._evidence(), root)["status"], bs.STATUS_UNSTAMPED)
        bad = self._evidence("bad.txt", "compiler_rts_source_sha256: not-hex\n")
        self.assertEqual(bs.check(bad, root)["status"], bs.STATUS_UNSTAMPED)

    def test_regression_legacy_secondary_cannot_hide_unified_roots(self):
        def both(r):
            _legacy(r); _unified(r)
        root = self._tree("both", both); ev = self._evidence()
        v1 = bs.digest_entries([("unified-toolchain-v1:native-hs/mstg+jvm/rts/src", b"unified-toolchain-v1\n"), ("native-hs/mstg/MstgToJvmClass.hs", UNI), ("jvm/rts/src/ghcjvm/rts/Rts.java", RTS)])
        self.assertNotEqual(bs.compute_digests(root)[bs.SOURCE_SHA_KEY], v1)
        bs.stamp(ev, root); self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_FRESH)
        _w(root, "jvm/compiler/src/ghcjvm/compiler/Split.java", COMP + b"//x\n")
        self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_FRESH)
        for rel, data in [("native-hs/driver/D.hs", b"module D where\n"),
                          ("native-hs/ghcd/ghcd.cabal", b"name: ghcd\n"),
                          ("jvm/validator/src/V.java", b"class V {}\n"),
                          ("native-hs/mstg/MstgToJvmClass.hs", UNI + b"--x\n")]:
            bs.stamp(ev, root); _w(root, rel, data)
            self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_STALE, rel)

    def test_regression_stage1_exe_invalidates_bytecode_only(self):
        root = self._tree("exe", _unified); ev = self._evidence(); bs.stamp(ev, root)
        src = bs.compute_digests(root)[bs.SOURCE_SHA_KEY]
        exe = ".build/goal0037/stage1/ghc"; _w(root, exe, b"exe-v1")
        self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_STALE)
        got = bs.compute_digests(root)
        self.assertEqual(got[bs.SOURCE_SHA_KEY], src); bs.stamp(ev, root); self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_FRESH)
        _w(root, exe, b"exe-v2")
        self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_STALE)
        bs.stamp(ev, root); _w(root, ".build/goal0037/stage1/ghcd", b"ghcd-v1")
        self.assertEqual(bs.check(ev, root)["status"], bs.STATUS_STALE)

    def test_negative_cabal_only_unified_refuses(self):
        root = self._tree("cabal-only", lambda r: (_w(r, "native-hs/ghcd/ghcd.cabal", b"name: ghcd\n"), _w(r, "jvm/rts/src/R.java", RTS))[0])
        with self.assertRaises(bs.StampError): bs.compute_digests(root)

if __name__ == "__main__":
    unittest.main()
