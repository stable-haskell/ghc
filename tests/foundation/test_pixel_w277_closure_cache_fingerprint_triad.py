# SPDX-License-Identifier: Apache-2.0
"""W277-s2b triad (INV-COMP-008): closure cache fingerprint hygiene.

Regression: ``_fingerprint`` ordered documents by full path, so the
same th_only/boot/closure set relocated under differently-ordered
directories (closure dir vs staged boot-archive vs installed prefix)
rehashed differently, and referenced-but-missing TH stems were not
hashed at all -- an ABI bump (compiler/RTS jar change) or a TH-doc
appearance could ride a stale digest hit. The non-jar builder had no
frontend-identity stamp at all: closure docs built by an older
frontend persisted by mere presence. Refusal summaries lumped
zero-refusal and known (unwatched) refusals into one count.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402


def _w(p: Path, s: str) -> Path:
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(s, encoding="utf-8")
    return p


class Tree:
    """Fake toolchain+docs tree; rebuild at a second prefix frees order."""

    def __init__(self, base: Path, flip: bool = False):
        a, z = ("zdir", "adir") if flip else ("adir", "zdir")
        self.compiler = _w(base / "p/compiler.jar", "COMPiler-1")
        self.rts = _w(base / "p/rts.jar", "RTS-1")
        self.bcprov = _w(base / "p/bcprov.jar", "BC-1")
        self.index = _w(base / "p/bootlib.index.json", "{}")
        self.boot = [_w(base / f"p/docs/{z}/Data.BootB.jstg", "bootB"),
                     _w(base / f"p/docs/{a}/Data.BootA.jstg", "bootA")]
        self.th = [_w(base / f"th/{a}/GHC.Aaa.jstg", "thA"),
                   _w(base / f"th/{z}/GHC.Bbb.jstg", "thB")]
        self.closure = [_w(base / "c/Data.Extra.jstg", "extra")]

    def fp(self, **kw):
        return jar._fingerprint(self.compiler, self.rts, self.bcprov,
                                self.index, self.boot, self.closure,
                                self.th, **kw)


class FingerprintTriad(unittest.TestCase):
    def test_regression_relocation_and_order_do_not_rehash(self):
        with tempfile.TemporaryDirectory() as td:
            t1, t2 = Tree(Path(td) / "one"), Tree(Path(td) / "two", flip=True)
            self.assertEqual(t1.fp(), t2.fp())
            self.assertEqual(t1.fp(), jar._fingerprint(
                t1.compiler, t1.rts, t1.bcprov, t1.index,
                list(reversed(t1.boot)), t1.closure, list(reversed(t1.th))))

    def test_positive_every_input_and_abi_bump_rehashes(self):
        with tempfile.TemporaryDirectory() as td:
            t = Tree(Path(td))
            base = t.fp()
            for path, tag in [(t.compiler, "COMPiler-2"), (t.rts, "RTS-2"),
                              (t.bcprov, "BC-2"), (t.index, "{v2}"),
                              (t.boot[0], "bootB2"), (t.th[0], "thA2"),
                              (t.closure[0], "extra2")]:
                old = path.read_text(encoding="utf-8")
                path.write_text(tag, encoding="utf-8")
                self.assertNotEqual(t.fp(), base, f"{path.name} unhashed")
                path.write_text(old, encoding="utf-8")
            self.assertEqual(t.fp(), base)  # restore: clean rebuild identity
            # role swap: compiler bytes in the RTS slot must not collide
            t.compiler.write_text("RTS-1", encoding="utf-8")
            t.rts.write_text("COMPiler-1", encoding="utf-8")
            self.assertNotEqual(t.fp(), base)

    def test_negative_missing_th_and_missing_file_fail_closed(self):
        with tempfile.TemporaryDirectory() as td:
            t = Tree(Path(td))
            self.assertNotEqual(t.fp(), t.fp(th_missing=("GHC.Internal.TH.Syntax",)))
            self.assertNotEqual(t.fp(th_missing=("GHC.A",)),
                                t.fp(th_missing=("GHC.B",)))
            with self.assertRaises(OSError):
                jar._fingerprint(Path(td) / "gone.jar", t.rts, t.bcprov,
                                 t.index, t.boot, t.closure, t.th)


class FrontendStampTriad(unittest.TestCase):
    def test_regression_frontend_bump_invalidates_stamp(self):
        with tempfile.TemporaryDirectory() as td:
            fe = _w(Path(td) / "ghc-jvm-frontend", "frontend-v1")
            cdir = Path(td) / "testsuite-closure"
            cdir.mkdir()
            fp1 = btc.frontend_fingerprint(fe)
            self.assertIsNotNone(fp1)
            self.assertEqual(fp1, btc.frontend_fingerprint(fe))
            self.assertFalse(btc.frontend_stamp_matches(cdir, fp1))  # unstamped
            (cdir / btc.FRONTEND_STAMP_NAME).write_text(fp1 + "\n", encoding="utf-8")
            self.assertTrue(btc.frontend_stamp_matches(cdir, fp1))
            fe.write_text("frontend-v2-ABI-bump", encoding="utf-8")
            self.assertFalse(btc.frontend_stamp_matches(
                cdir, btc.frontend_fingerprint(fe)))

    def test_negative_absent_frontend_yields_no_fingerprint(self):
        with tempfile.TemporaryDirectory() as td:
            self.assertIsNone(btc.frontend_fingerprint(Path(td) / "absent"))


class RefusalSummaryTriad(unittest.TestCase):
    DOCS = [Path("text_Data.Text.jstg.json"), Path("Data.Fixed.jstg.json")]

    def test_positive_zero_refusal_classified_explicitly(self):
        a = jar.audit_refusals("", self.DOCS)
        self.assertEqual(a["total_refusals"], 0)
        self.assertEqual(a["refusal_class"], "zero-refusal")
        self.assertIn("zero-refusal", jar.refusal_audit_summary(a))

    def test_regression_known_unwatched_refusals_distinguished(self):
        line = ("ghc-jvm-compiler: Data.Fixed: refused Data.Fixed.floor: "
                "opaque refusal")
        a = jar.audit_refusals(line, self.DOCS)
        self.assertEqual(a["unwatched_refusals"], 1)
        self.assertEqual(a["refusal_class"], "known-refusals")
        self.assertFalse(jar.zero_refusal_refuses(a, strict=True))
        s = jar.refusal_audit_summary(a)
        self.assertIn("known-refusals", s)
        self.assertIn("unwatched=1", s)

    def test_negative_watched_refusals_classified_and_refused(self):
        line = ("ghc-jvm-compiler: Data.Text: refused Data.Text.pack: "
                "unsupported shape")
        a = jar.audit_refusals(line, self.DOCS)
        self.assertEqual(a["refusal_class"], "watched-refusals")
        self.assertEqual(a["watched_refusals"]["text"], 1)
        self.assertTrue(jar.zero_refusal_refuses(a, strict=True))
        self.assertFalse(jar.zero_refusal_refuses(a, strict=False))


if __name__ == "__main__":
    unittest.main()
