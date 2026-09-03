#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""C3 bootstrap coerce -j1: reviewed unique fix-surface implementation.

Permitted by 021000Z review: nix/optp_out_stable.py::ghc_argv_after_transform
coerce -j1 when inject_object_determinism=False. Host OBJDET path unchanged.
No Unique-flag injection. No heavy build / AC6 claim.
"""
from __future__ import annotations

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPTP = ROOT / "nix/optp_out_stable.py"
REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-31T021000Z-0020-rev49-t1b-bootstrap-unique-fix-surface-review"
)
STUDY = (
    ROOT
    / "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface"
)
OUT = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
OBJDET = "-fobject-determinism"


def load_optp():
    spec = importlib.util.spec_from_file_location("optp_out_stable_c3", OPTP)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class C3BootstrapSerialJobsTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_review_permits_c3_only(self) -> None:
        c = json.loads((REVIEW / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(c["implementation_permitted"])
        self.assertFalse(c["heavy_build_permitted"])
        self.assertFalse(c["ac6"])
        self.assertIn("coerce -j1", c["minimal_permitted_fix"])
        self.assertIn("inject_object_determinism=False", c["minimal_permitted_fix"])
        study = json.loads((STUDY / "conclusion.json").read_text(encoding="utf-8"))
        self.assertFalse(study["unique_flag_wrapper_closes_both"])

    def test_is_ghc_jobs_flag_shapes(self) -> None:
        m = self.optp
        self.assertTrue(m.is_ghc_jobs_flag("-j"))
        self.assertTrue(m.is_ghc_jobs_flag("-j8"))
        self.assertTrue(m.is_ghc_jobs_flag("-j=4"))
        self.assertFalse(m.is_ghc_jobs_flag("-jscode"))
        self.assertFalse(m.is_ghc_jobs_flag("--make"))
        self.assertFalse(m.is_ghc_jobs_flag("-O1"))

    def test_coerce_strips_and_appends_j1(self) -> None:
        m = self.optp
        self.assertEqual(
            m.coerce_bootstrap_serial_jobs(["--make", "-j8", "Hub.hs", "-j"]),
            ["--make", "Hub.hs", "-j1"],
        )
        self.assertEqual(
            m.coerce_bootstrap_serial_jobs(["-c", "X.hs"]),
            ["-c", "X.hs", "-j1"],
        )

    def test_bootstrap_passthrough_coerces_j(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="c3-pass-") as td:
            cwd = Path(td)
            (cwd / "X.hs").write_text("module X where\n", encoding="utf-8")
            # Pure query / passthrough-ish: use --version path if available,
            # else -c with no optP often passthrough depending on transform.
            args, _, _ = m.ghc_argv_after_transform(
                ["--make", "-j8", "X.hs"],
                OUT,
                str(cwd),
                had_response_file=False,
                created=[],
                inject_object_determinism=False,
            )
        self.assertNotIn(OBJDET, args)
        self.assertNotIn("-j8", args)
        self.assertIn("-j1", args)
        self.assertEqual(args.count("-j1"), 1)
        self.assertFalse(any(m.is_ghc_jobs_flag(a) and a != "-j1" for a in args))

    def test_host_objdet_path_preserves_j8(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="c3-host-") as td:
            cwd = Path(td)
            (cwd / "X.hs").write_text("module X where\n", encoding="utf-8")
            args, _, _ = m.ghc_argv_after_transform(
                ["--make", "-j8", "X.hs"],
                OUT,
                str(cwd),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
        self.assertIn(OBJDET, args)
        # 2026-09-02T160000Z C3-HOST-ALL: INVERTED, operator-authorized.
        #
        # Original assertions, which were correct for the C3 bootstrap slice:
        #     self.assertIn("-j8", args)
        #     self.assertNotIn("-j1", args)
        #
        # That slice deliberately bounded -j1 coercion to the bootstrap
        # (--no-object-determinism) path, leaving the host path on -j. The
        # bound was later shown insufficient: coercing only host *link* passes
        # still left a preserve/delete/rebuild at an identical $out differing
        # (bin/ghc d1dfe946... -> feb755257..., lib/ differing), because
        # GHC/Cmm/Info/Build.o itself differed -- see oracle/0001/evidence/
        # 2026-09-02T140000Z-0020-c3-host-link-delete-rebuild-NEGATIVE/.
        #
        # Coercion now covers every make-mode host invocation, since that is
        # where -j has an upsweep to parallelise and therefore where
        # schedule-dependent Unique consumption occurs. One-shot (-c) and the
        # query modes remain untouched, asserted elsewhere in this suite.
        #
        # This asserts MORE coercion than before, not less. Renaming the test
        # would lose the link from this argv shape to the accepted slice that
        # first pinned it, so the name is kept and the change documented here.
        self.assertNotIn("-j8", args)
        self.assertIn("-j1", args)

    def test_bootstrap_rsp_contains_j1_not_j8(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="c3-rsp-") as td:
            cwd = Path(td)
            out = Path(td) / "out"
            out.mkdir()
            (cwd / "X.hs").write_text("module X where\n", encoding="utf-8")
            created: list[str] = []
            # Force rsp path via had_response_file=True even without @ in user argv.
            args, _, _ = m.ghc_argv_after_transform(
                ["--make", "-j8", "X.hs", "-outputdir", str(out / "build")],
                str(out),
                str(cwd),
                had_response_file=True,
                created=created,
                inject_object_determinism=False,
            )
            self.assertEqual(len(args), 1)
            self.assertTrue(args[0].startswith("@"))
            self.assertTrue(created)
            rsp_text = Path(created[0]).read_text(encoding="utf-8")
        self.assertIn("-j1", rsp_text)
        self.assertNotIn("-j8", rsp_text)
        self.assertNotIn(OBJDET, rsp_text)


if __name__ == "__main__":
    unittest.main()
