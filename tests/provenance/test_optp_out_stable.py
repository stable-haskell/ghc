#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-OUT-STABLE argv/@rsp tests. P-DET-OPTP-STAGE2-BASE-INSTALL-ABI-HASH
wired rev 12 (de900dd4…); live ARGV_SHAPE_ON_ERROR is False. Proposed STAGE2-DIAG
evidence helper remains True (historical artifact).
"""
from __future__ import annotations

import hashlib
import importlib.util
import io
import json
import os
import shutil
import subprocess
import tempfile
import threading
import unittest
from contextlib import redirect_stderr
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _goal_0001_status() -> str:
    """Goal 0001's lifecycle status, read from machine-readable truth."""
    state = json.loads(
        (ROOT / "state/goal-state.json").read_text(encoding="utf-8")
    )
    return next(g["status"] for g in state["goals"] if g["id"] == "0001")

NIX = ROOT / "nix/native-ghc.nix"
WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EXPECTED = ROOT / "oracle/expected"
FLAKE_LOCK = ROOT / "flake.lock"
EV = ROOT / "oracle/0001/evidence/2026-08-21T163000Z-0020-p-det-optp-out-stable"
WIRED_PROPOSED = EV / "proposed_optp_out_stable.py"
EV_QUERY = ROOT / (
    "oracle/0001/evidence/2026-08-22T180000Z-0020-p-det-optp-query-skip"
)
QUERY_PROPOSED = EV_QUERY / "proposed_optp_out_stable.py"
EV_SHAPE = ROOT / (
    "oracle/0001/evidence/2026-08-22T210000Z-0020-p-det-optp-argv-shape"
)
SHAPE_PROPOSED = EV_SHAPE / "proposed_optp_out_stable.py"
EV_SHAPE_WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T230000Z-0020-p-det-optp-argv-shape-wire"
)
EV_ABI = ROOT / (
    "oracle/0001/evidence/2026-08-22T240000Z-0020-p-det-optp-abi-hash"
)
ABI_PROPOSED = EV_ABI / "proposed_optp_out_stable.py"
EV_LIFE = ROOT / (
    "oracle/0001/evidence/2026-08-22T290000Z-0020-p-det-optp-shadow-lifecycle"
)
LIFE_PROPOSED = EV_LIFE / "proposed_optp_out_stable.py"
EV_STAGE2 = ROOT / (
    "oracle/0001/evidence/2026-08-22T320000Z-0020-p-det-optp-stage2-diag"
)
EV_CONFIGURE = ROOT / (
    "oracle/0001/evidence/2026-08-22T360000Z-0020-p-det-optp-stage2-configure"
)
EV_CAPTURE = ROOT / (
    "oracle/0001/evidence/2026-08-22T390000Z-0020-p-det-optp-stage2-actual-invocation-forensic"
)
EV_MAKE = ROOT / (
    "oracle/0001/evidence/2026-08-22T450000Z-0020-p-det-optp-stage2-make-semantic"
)
EV_BASE = ROOT / (
    "oracle/0001/evidence/2026-08-22T510000Z-0020-p-det-optp-stage2-base-semantic"
)
EV_INSTALL_ABI = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T610000Z-0020-p-det-optp-stage2-base-install-abi-hash-semantic"
)
MAKE_PROPOSED = EV_MAKE / "proposed_optp_out_stable.py"
BASE_PROPOSED = EV_BASE / "proposed_optp_out_stable.py"
INSTALL_ABI_PROPOSED = EV_INSTALL_ABI / "proposed_optp_out_stable.py"
PROPOSED = EV_STAGE2 / "proposed_optp_out_stable.py"
CONFIGURE_PROPOSED = EV_CONFIGURE / "proposed_optp_out_stable.py"
CAPTURE_PROPOSED = EV_CAPTURE / "proposed_optp_out_stable.py"
WIRE_EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T130000Z-0020-p-det-optp-out-stable-wire"
)
PRE_PDET_NIX_SHA = "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67"
DX1_WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
HELPER = ROOT / "nix/optp_out_stable.py"
PIN_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
FWRITE = "-fwrite-if-self-recomp-flags"
OBJDET = "-fobject-determinism"
SHADOW = ".p-det-optp-out-stable"
WIRED_HELPER_SHA = (
    "eb0209ee9ddbcc2eed7d28fdb63bfd88f7fd285702d487fac3e62d4b1baae224"
)
QUERY_HELPER_SHA = (
    "7d180cb77232b860daf8d19fdf8bf0dcf620d90e1a69a716d3e3c673eb7f4260"
)
SHAPE_HELPER_SHA = (
    "a754952491dce1bc9c948e74fc88bba952a3c955f2cecd845f8f43f8d296e903"
)
PREV_ABI_HELPER_SHA = (
    "6740cc618f201df561c3562610b689f92e1545599d556384c6b85481a0f5e57a"
)
PREV_LIFE_HELPER_SHA = (
    "a7af8e403bbe7baf09783a0f36d175e22830695bc6d9a4c0aab42263c7855b7c"
)
STAGE2_DIAG_HELPER_SHA = (
    "ed99618fc0b4649b2523b4f6392a72f595ce03f0c335f29fe078ad204b7a1aa8"
)
PREV_STAGE2_CONFIGURE_HELPER_SHA = (
    "857208aac131503e289dc25cc3802ac87f2da05549237c4242083761444bb6fd"
)
PREV_CAPTURE_HELPER_SHA = (
    "9446361ef14993f42492b6dab1417aa0dc6d243e06c580c538a1a0e2fc985c99"
)
MAKE_SEMANTIC_HELPER_SHA = (
    "40d54cf345db46a8c149edcc05b7cb5714dc6b0100c2723191f7cff8c4ae43c3"
)
BASE_SEMANTIC_HELPER_SHA = (
    "8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84"
)
INSTALL_ABI_HASH_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
CONFIGURE_HELPER_SHA = INSTALL_ABI_HASH_HELPER_SHA
ABI_HELPER_SHA = CONFIGURE_HELPER_SHA
EMPTY_ABI_HASH = "45381b12b3012c9090f28ee151e441de\n"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_out_stable", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def load_mod():
    return _load(PROPOSED)


def load_wired():
    return _load(HELPER)


def load_shape():
    return _load(SHAPE_PROPOSED)


# 2026-09-02T090000Z TEST-REPAIR: CONFIGURE_HELPER_SHA (= INSTALL_ABI_HASH_HELPER_SHA
# = de900dd4...) pins nix/optp_out_stable.py as it stood at commit 1bc406a. The
# live helper has since advanced through legitimate revisions (most recently the
# C3-HOST-LINK serial-jobs extension), so equality against the LIVE file rots by
# construction. Re-anchored to the immutable frozen copy of that exact commit,
# byte-verified against `git show 1bc406a:nix/optp_out_stable.py`. Every
# assertNotEqual below still runs against the LIVE helper -- those are the real
# ongoing invariants and are deliberately untouched. See
# oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/TEST-REPAIR.md.
HELPER_AT_1BC406A = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/optp_out_stable_at_1bc406a.py"
)


class LiveRecipeWiredTests(unittest.TestCase):
    def test_live_wrap_execs_helper_no_fwrite(self) -> None:
        self.assertNotEqual(_sha256(NIX), PRE_PDET_NIX_SHA)
        self.assertNotEqual(_sha256(WRAPPER), DX1_WRAP_SHA)
        # Re-anchored 2026-09-02T090000Z: was assertEqual(_sha256(HELPER), CONFIGURE_HELPER_SHA).
        self.assertEqual(_sha256(HELPER_AT_1BC406A), CONFIGURE_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), _sha256(BASE_PROPOSED))
        self.assertEqual(_sha256(BASE_PROPOSED), BASE_SEMANTIC_HELPER_SHA)
        # Re-anchored 2026-09-02T090000Z: was assertEqual(_sha256(HELPER), _sha256(INSTALL_ABI_PROPOSED));
        # states the permanent fact that the 1bc406a helper equalled that proposal.
        self.assertEqual(_sha256(HELPER_AT_1BC406A), _sha256(INSTALL_ABI_PROPOSED))
        self.assertEqual(_sha256(INSTALL_ABI_PROPOSED), INSTALL_ABI_HASH_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), _sha256(MAKE_PROPOSED))
        self.assertEqual(_sha256(MAKE_PROPOSED), MAKE_SEMANTIC_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), _sha256(CAPTURE_PROPOSED))
        self.assertEqual(_sha256(CAPTURE_PROPOSED), PREV_CAPTURE_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), _sha256(CONFIGURE_PROPOSED))
        self.assertNotEqual(_sha256(HELPER), PREV_STAGE2_CONFIGURE_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), _sha256(PROPOSED))
        self.assertNotEqual(_sha256(HELPER), PREV_LIFE_HELPER_SHA)
        self.assertEqual(_sha256(LIFE_PROPOSED), PREV_LIFE_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), PREV_ABI_HELPER_SHA)
        self.assertEqual(_sha256(ABI_PROPOSED), PREV_ABI_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), SHAPE_HELPER_SHA)
        self.assertEqual(_sha256(SHAPE_PROPOSED), SHAPE_HELPER_SHA)
        self.assertEqual(_sha256(PROPOSED), STAGE2_DIAG_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), STAGE2_DIAG_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), QUERY_HELPER_SHA)
        self.assertEqual(_sha256(QUERY_PROPOSED), QUERY_HELPER_SHA)
        self.assertNotEqual(_sha256(HELPER), WIRED_HELPER_SHA)
        self.assertEqual(_sha256(WIRED_PROPOSED), WIRED_HELPER_SHA)
        live = HELPER.read_text(encoding="utf-8")
        prop = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("ARGV_SHAPE_ON_ERROR = False", live)
        self.assertIn("ARGV_SHAPE_ON_ERROR = True", prop)
        self.assertIn("P-DET-OPTP-STAGE2-CONFIGURE", live)
        self.assertIn("is_configure_optp_only_probe", live)
        self.assertIn("is_cabal_make_optp_probe", live)
        self.assertIn("is_cabal_library_make_optp_probe", live)
        self.assertIn("is_cabal_library_abi_hash_install_optp_probe", live)
        self.assertIn("GHC_JVM_OPTP_CAPTURE", live)
        self.assertIn("capture complete", live)
        self.assertNotIn("cleanup_shadow(os.getcwd())", live)
        self.assertIn("is_unique_rsp_path", live)
        self.assertIn('"--abi-hash"', prop)
        self.assertIn('"--abi-hash"', live.split("QUERY_PASSTHROUGH_TOKENS")[1].split(")")[0])
        nix = NIX.read_text(encoding="utf-8")
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("Do not add E6-E7", nix)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", nix)
        self.assertNotIn("no_uuid", nix)
        self.assertIn("THREADS=1", nix)
        self.assertIn("GHC_JVM_OPTP_HELPER", nix)
        self.assertIn("./optp_out_stable.py", nix)
        self.assertNotIn('exec "{real_ghc}" {OBJDET} {FWRITE}', wrap)
        self.assertNotIn("-optP-I.", wrap)
        self.assertNotIn('"-I."', wrap)
        self.assertIn("P-DET-OPTP-OUT-STABLE", wrap)
        self.assertIn("optp_out_stable.py", wrap)
        spec = importlib.util.spec_from_file_location("live_wrap", WRAPPER)
        if spec is None or spec.loader is None:
            raise AssertionError(WRAPPER)
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        script = mod.wrapper_script(
            "/out/cabal-store/stage1/bin/ghc",
            "/out/e4-host-ghc/bin/optp_out_stable.py",
            "/out",
            "/usr/bin/python3",
        )
        self.assertNotIn(FWRITE, script)
        self.assertIn("optp_out_stable.py", script)
        self.assertIn("--real-ghc", script)
        self.assertNotIn("--ghc-options", script)
        self.assertIn(OBJDET, load_mod().OBJDET)
        self.assertNotIn(FWRITE, load_mod().proposed_wrapper_script(
            "/out/bin/ghc", "/out/helper.py", "/out", "/usr/bin/python3"
        ))

    def test_goal_blocked_pin(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn(
            "- [ ] A second clean build (or Nix substitution from the same",
            goal,
        )
        # 2026-09-04: was an unconditional absence assertion, reached via the
        # EXPECTED module variable rather than a literal path -- which is why a
        # grep for "expected/0001" missed it in the first census. Same
        # generalisation as the literal-path sites: Goal 0020 was forbidden
        # from capturing Goal 0001's oracle corpus, that constraint expired
        # when 0020 completed, and capturing the corpus is Goal 0001
        # implementation step 3. A premature capture still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((EXPECTED / "0001").exists())
        lock = json.loads(FLAKE_LOCK.read_text(encoding="utf-8"))
        self.assertEqual(lock["nodes"]["ghc-src"]["locked"]["rev"], PIN_REV)
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_optp_out_stable", makefile)
        wire = ROOT / (
            "oracle/0001/evidence/2026-08-22T130000Z-0020-p-det-optp-out-stable-wire"
        )
        first = (wire / "supervise_nix_build.py").read_text(encoding="utf-8")
        rebuild = (wire / "supervise_nix_rebuild.py").read_text(encoding="utf-8")
        self.assertIn("if not GATE.is_file()", first)
        self.assertIn("if not GATE.is_file()", rebuild)
        self.assertIn("14400", first)
        self.assertIn("--rebuild", rebuild)
        self.assertIn("P-DET-OPTP-OUT-STABLE: supervise refused", first)
        self.assertFalse((wire / "AUTHORIZED").exists())
        qwire = ROOT / (
            "oracle/0001/evidence/2026-08-22T200000Z-0020-p-det-optp-query-skip-wire"
        )
        qfirst = (qwire / "supervise_nix_build.py").read_text(encoding="utf-8")
        qrebuild = (qwire / "supervise_nix_rebuild.py").read_text(encoding="utf-8")
        self.assertIn("if not GATE.is_file()", qfirst)
        self.assertIn("if not GATE.is_file()", qrebuild)
        self.assertIn("14400", qfirst)
        self.assertIn("--rebuild", qrebuild)
        self.assertIn("P-DET-OPTP-QUERY-SKIP: supervise refused", qfirst)
        self.assertNotIn("--rebuild", qfirst)
        self.assertFalse((qwire / "AUTHORIZED").exists())
        swire = ROOT / (
            "oracle/0001/evidence/2026-08-22T230000Z-0020-p-det-optp-argv-shape-wire"
        )
        sfirst = (swire / "supervise_nix_build.py").read_text(encoding="utf-8")
        srebuild = (swire / "supervise_nix_rebuild.py").read_text(encoding="utf-8")
        self.assertIn("if not GATE.is_file()", sfirst)
        self.assertIn("14400", sfirst)
        self.assertIn("--rebuild", srebuild)
        self.assertIn("P-DET-OPTP-ARGV-SHAPE: supervise refused", sfirst)
        self.assertNotIn("--rebuild", sfirst)
        self.assertFalse((swire / "AUTHORIZED").exists())
        awire = ROOT / (
            "oracle/0001/evidence/2026-08-22T260000Z-0020-p-det-optp-abi-hash-wire"
        )
        afirst = (awire / "supervise_nix_build.py").read_text(encoding="utf-8")
        arebuild = (awire / "supervise_nix_rebuild.py").read_text(encoding="utf-8")
        self.assertIn("if not GATE.is_file()", afirst)
        self.assertIn("14400", afirst)
        self.assertIn("--rebuild", arebuild)
        self.assertIn("P-DET-OPTP-ABI-HASH: supervise refused", afirst)
        self.assertNotIn("--rebuild", afirst)
        self.assertFalse((awire / "AUTHORIZED").exists())
        lwire = ROOT / (
            "oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire"
        )
        lfirst = (lwire / "supervise_nix_build.py").read_text(encoding="utf-8")
        lrebuild = (lwire / "supervise_nix_rebuild.py").read_text(encoding="utf-8")
        self.assertIn("if not GATE.is_file()", lfirst)
        self.assertIn("14400", lfirst)
        self.assertIn("--rebuild", lrebuild)
        self.assertIn("P-DET-OPTP-SHADOW-LIFECYCLE: supervise refused", lfirst)
        self.assertNotIn("--rebuild", lfirst)
        self.assertFalse((lwire / "AUTHORIZED").exists())
        cwire = ROOT / (
            "oracle/0001/evidence/2026-08-22T380000Z-0020-p-det-optp-stage2-configure-wire"
        )
        cfirst = (cwire / "supervise_nix_build.py").read_text(encoding="utf-8")
        crebuild = (cwire / "supervise_nix_rebuild.py").read_text(encoding="utf-8")
        self.assertIn("if not GATE.is_file()", cfirst)
        self.assertIn("14400", cfirst)
        self.assertIn("--rebuild", crebuild)
        self.assertIn("P-DET-OPTP-STAGE2-CONFIGURE: supervise refused", cfirst)
        self.assertNotIn("--rebuild", cfirst)
        self.assertFalse((cwire / "AUTHORIZED").exists())


class GhcResponseFileTests(unittest.TestCase):
    def test_unescape_documented_example(self) -> None:
        m = load_mod()
        self.assertEqual(
            m.unescape_args('hello\\ \\"world\\"\n'),
            ['hello "world"'],
        )

    def test_escape_documented_example(self) -> None:
        m = load_mod()
        self.assertEqual(
            m.escape_args(['hello "world"']),
            'hello\\ \\"world\\"\n',
        )

    def test_escape_unescape_roundtrip(self) -> None:
        m = load_mod()
        samples = [
            ["-optP-include", "-optP/tmp/foo.h"],
            ["a b", "c'd", 'e"f', "g\\h"],
            ["-optP-DFOO=1"],
        ]
        for args in samples:
            again = m.unescape_args(m.escape_args(args))
            self.assertEqual(again, args)

    def test_expand_rsp_nested_and_fail_closed(self) -> None:
        m = load_mod()
        with tempfile.TemporaryDirectory() as td:
            inner = Path(td) / "inner.rsp"
            outer = Path(td) / "outer.rsp"
            inner.write_text(m.escape_args(["-c", "Dummy.hs"]), encoding="utf-8")
            outer.write_text(m.escape_args(["@inner.rsp", "-O"]), encoding="utf-8")
            old = os.getcwd()
            os.chdir(td)
            try:
                got = m.expand_response(["@outer.rsp"])
            finally:
                os.chdir(old)
            self.assertEqual(got, ["-c", "Dummy.hs", "-O"])
            with self.assertRaises(m.OptPOutStableError):
                m.expand_response(["@missing.rsp"])
            link = Path(td) / "link.rsp"
            link.symlink_to(inner)
            with self.assertRaises(m.OptPOutStableError):
                m.expand_response(["@" + str(link)])
            empty = Path(td) / "emptyname"
            with self.assertRaises(m.OptPOutStableError):
                m.expand_response(["@"])
            atat = m.expand_response(["@@not-a-file"])
            self.assertEqual(atat, ["@@not-a-file"])

    def test_expand_depth_limit(self) -> None:
        m = load_mod()
        with tempfile.TemporaryDirectory() as td:
            paths = [Path(td) / f"n{i}.rsp" for i in range(m.MAX_RSP_DEPTH + 2)]
            paths[-1].write_text("-O\n", encoding="utf-8")
            for i in range(len(paths) - 2, -1, -1):
                paths[i].write_text("@" + str(paths[i + 1]) + "\n", encoding="utf-8")
            with self.assertRaises(m.OptPOutStableError):
                m.expand_response(["@" + str(paths[0])])


class OptPShadowTests(unittest.TestCase):
    def _tree(self) -> tuple:
        m = load_mod()
        td = tempfile.TemporaryDirectory()
        root = Path(td.name)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = (
            out
            / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
            / "cabal_macros.h"
        )
        macros.parent.mkdir(parents=True)
        macros.write_text(
            "#define VERSION_ghc_bignum \"1.4\"\n"
            "#define PDET_MACROS_MARKER 7711\n",
            encoding="utf-8",
        )
        other = root / "other.h"
        other.write_text("#define OTHER 1\n", encoding="utf-8")
        (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
        nested = cwd / "compiler" / "GHC" / "Id.hs"
        nested.parent.mkdir(parents=True)
        nested.write_text("module GHC.Id where\n", encoding="utf-8")
        return m, td, out, cwd, macros, other

    def test_rewrites_out_path_and_copies_bytes(self) -> None:
        m, td, out, cwd, macros, other = self._tree()
        try:
            argv = [
                "-optP-include",
                "-optP" + str(macros),
                "-optP-DFOO=1",
                "-optP" + str(other),
                "-c",
                "Dummy.hs",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertEqual(new[0], "-optP-include")
            self.assertTrue(new[1].startswith("-optP" + SHADOW))
            self.assertNotIn(str(out), new[1])
            self.assertEqual(new[2], "-optP-DFOO=1")
            self.assertEqual(new[3], "-optP" + str(other))
            self.assertEqual(new[4:], ["-c", "Dummy.hs"])
            self.assertNotIn("-I.", new)
            self.assertFalse(any(a.startswith("-iquote") for a in new))
            rel = new[1][len("-optP") :]
            dest = (cwd / rel).resolve()
            self.assertEqual(dest.read_bytes(), macros.read_bytes())
            self.assertTrue(dest.is_file())
            self.assertFalse(dest.is_symlink())
        finally:
            td.cleanup()

    def test_dummy_rsp_like_cabal(self) -> None:
        m, td, out, cwd, macros, _other = self._tree()
        try:
            rsp = cwd / "ghc.rsp"
            lines = [
                "-package-env=-",
                "--make",
                "-optP-include",
                "-optP" + str(macros),
                "-this-unit-id",
                "ghc-bignum-1.4",
                "Dummy",
            ]
            rsp.write_text(m.escape_args(lines), encoding="utf-8")
            new = m.transform_user_argv(["@" + str(rsp)], str(out), str(cwd))
            self.assertEqual(new[0], "-package-env=-")
            self.assertEqual(new[2], "-optP-include")
            self.assertTrue(new[3].startswith("-optP" + SHADOW + "/"))
            self.assertIn("cabal_macros.h", new[3])
            self.assertEqual(new[-1], "Dummy")
            self.assertNotIn(str(out), new[3])
        finally:
            td.cleanup()

    def test_id_extra_optP_flags_unchanged_except_out_file(self) -> None:
        m, td, out, cwd, macros, _other = self._tree()
        try:
            id_macros = (
                out
                / "stage2/build/host/aarch64-apple-darwin/ghc-9.14/build/autogen"
                / "cabal_macros.h"
            )
            id_macros.parent.mkdir(parents=True)
            id_macros.write_text("#define __GLASGOW_HASKELL__ 914\n", encoding="utf-8")
            argv = [
                "--make",
                "-i.",
                "-optP-include",
                "-optP" + str(id_macros),
                "-optP-Wno-nonportable-include-path",
                "-optP-D__GLASGOW_HASKELL__=914",
                "compiler/GHC/Id.hs",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertEqual(new[0], "--make")
            self.assertEqual(new[1], "-i.")
            self.assertEqual(new[2], "-optP-include")
            self.assertNotIn(str(out), new[3])
            self.assertTrue(new[3].startswith("-optP" + SHADOW))
            self.assertEqual(new[4], "-optP-Wno-nonportable-include-path")
            self.assertEqual(new[5], "-optP-D__GLASGOW_HASKELL__=914")
            self.assertEqual(new[6], "compiler/GHC/Id.hs")
            rel = new[3][len("-optP") :]
            self.assertEqual(
                (cwd / "compiler" / "GHC" / rel).read_bytes(),
                id_macros.read_bytes(),
            )
            self.assertEqual((cwd / rel).read_bytes(), id_macros.read_bytes())
        finally:
            td.cleanup()

    def test_negative_symlink_escape_and_traversal(self) -> None:
        m, td, out, cwd, macros, other = self._tree()
        try:
            link = out / "stage2" / "escape.h"
            link.symlink_to(other)
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    ["-optP" + str(link)], str(out), str(cwd)
                )
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    ["-optP" + str(out) + "/../other.h"],
                    str(out),
                    str(cwd),
                )
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(["-optP" + str(out)], str(out), str(cwd))
        finally:
            td.cleanup()

    def test_space_separated_optP_and_order(self) -> None:
        m, td, out, cwd, macros, _other = self._tree()
        try:
            new = m.transform_user_argv(
                ["-O", "-optP", str(macros), "-c", "Dummy.hs"],
                str(out),
                str(cwd),
            )
            self.assertEqual(new[0], "-O")
            self.assertEqual(new[1], "-optP")
            self.assertTrue(new[2].startswith(SHADOW))
            self.assertEqual(new[3], "-c")
        finally:
            td.cleanup()

    def test_concurrent_same_dest_copy(self) -> None:
        m, td, out, cwd, macros, _other = self._tree()
        errors: list[BaseException] = []

        def run() -> None:
            try:
                m.transform_user_argv(
                    ["-optP" + str(macros), "-c", "Dummy.hs"],
                    str(out),
                    str(cwd),
                )
            except BaseException as exc:
                errors.append(exc)

        try:
            threads = [threading.Thread(target=run) for _ in range(8)]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            self.assertEqual(errors, [])
            rel = m.transform_user_argv(
                ["-optP" + str(macros), "-c", "Dummy.hs"],
                str(out),
                str(cwd),
            )[0][len("-optP") :]
            self.assertEqual((cwd / rel).read_bytes(), macros.read_bytes())
        finally:
            td.cleanup()

    def test_proposed_wrapper_has_no_fwrite_and_rsp_rebuild(self) -> None:
        m = load_mod()
        script = m.proposed_wrapper_script(
            "/nix/store/eeee/bin/ghc",
            "/nix/store/eeee/e4-host-ghc/bin/optp_out_stable.py",
            "/nix/store/eeee",
            "/nix/store/eeee/bin/python3",
        )
        self.assertNotIn(FWRITE, script)
        self.assertIn(OBJDET, m.OBJDET)
        self.assertIn("--real-ghc", script)
        self.assertNotIn("--ghc-options", script)
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "out"
            cwd = Path(td) / "cwd"
            out.mkdir()
            cwd.mkdir()
            macros = out / "stage2" / "autogen" / "cabal_macros.h"
            macros.parent.mkdir(parents=True)
            macros.write_bytes(b"#define X 1\n")
            (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
            rsp = cwd / "in.rsp"
            rsp.write_text(
                m.escape_args(
                    [
                        "-optP-include",
                        "-optP" + str(macros),
                        "-c",
                        "Dummy.hs",
                    ]
                ),
                encoding="utf-8",
            )
            user = ["@" + str(rsp)]
            ghc_argv = m.ghc_argv_after_transform(
                user, str(out), str(cwd), had_response_file=True
            )
            self.assertEqual(ghc_argv[0], OBJDET)
            self.assertTrue(ghc_argv[1].startswith("@"))
            self.assertNotIn(FWRITE, ghc_argv)
            body = Path(cwd, ghc_argv[1][1:]).read_text(encoding="utf-8")
            expanded = m.unescape_args(body)
            self.assertEqual(expanded[0], "-optP-include")
            self.assertNotIn(str(out), expanded[1])

    def test_main_runs_fake_ghc_and_does_not_forward_original_rsp(self) -> None:
        m = load_mod()
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "out"
            cwd = Path(td) / "cwd"
            out.mkdir()
            cwd.mkdir()
            macros = out / "stage2" / "autogen" / "cabal_macros.h"
            macros.parent.mkdir(parents=True)
            macros.write_bytes(b"#define X 1\n")
            (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
            orig_rsp = cwd / "in.rsp"
            orig_rsp.write_text(
                m.escape_args(
                    [
                        "-optP-include",
                        "-optP" + str(macros),
                        "-c",
                        "Dummy.hs",
                    ]
                ),
                encoding="utf-8",
            )
            fake = cwd / "fake-ghc"
            seen = cwd / "seen.txt"
            fake.write_text(
                "#!/bin/sh\n"
                f'printf "%s\\n" "$@" > "{seen}"\n'
                "exit 0\n",
                encoding="utf-8",
            )
            fake.chmod(0o755)
            old = os.getcwd()
            os.chdir(str(cwd))
            try:
                rc = m.main(
                    [
                        "--real-ghc",
                        str(fake),
                        "--out",
                        str(out),
                        "--",
                        "@" + str(orig_rsp),
                    ]
                )
            finally:
                os.chdir(old)
            self.assertEqual(rc, 0)
            recorded = seen.read_text(encoding="utf-8").splitlines()
            self.assertEqual(recorded[0], OBJDET)
            self.assertTrue(recorded[1].startswith("@"))
            self.assertNotIn(str(orig_rsp), recorded[1])
            self.assertNotIn(FWRITE, recorded)
            # Lifecycle: main leaves shared immutable headers; unique rsp gone.
            shadow = cwd / SHADOW
            self.assertTrue(shadow.is_dir())
            self.assertTrue(list(shadow.rglob("cabal_macros.h")))
            self.assertEqual(list(shadow.rglob("ghc.*.rsp")), [])
            self.assertEqual(m.main(["--out", str(out)]), 2)


def _clang() -> str:
    env = os.environ.get("CLANG")
    if env and os.path.isfile(env) and os.access(env, os.X_OK):
        return env
    found = shutil.which("clang")
    if found:
        return found
    if os.path.isfile("/usr/bin/clang") and os.access("/usr/bin/clang", os.X_OK):
        return "/usr/bin/clang"
    raise AssertionError("clang required for nested CPP probe")


class NestedSourceAndBoundaryTests(unittest.TestCase):
    def _tree(self):
        m = load_mod()
        td = tempfile.TemporaryDirectory()
        root = Path(td.name)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = (
            out
            / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
            / "cabal_macros.h"
        )
        macros.parent.mkdir(parents=True)
        macros.write_text(
            "#define VERSION_ghc_bignum \"1.4\"\n"
            "#define PDET_MACROS_MARKER 7711\n",
            encoding="utf-8",
        )
        (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
        nested = cwd / "compiler" / "GHC" / "Id.hs"
        nested.parent.mkdir(parents=True)
        nested.write_text(
            '#include "local.h"\n'
            "int pdet_macros = PDET_MACROS_MARKER;\n"
            "int pdet_local = NESTED_LOCAL_MARKER;\n"
            "module GHC.Id where\n",
            encoding="utf-8",
        )
        (nested.parent / "local.h").write_text(
            "#define NESTED_LOCAL_MARKER 4242\n",
            encoding="utf-8",
        )
        (cwd / "unrelated.h").write_text(
            "#define UNRELATED_CWD_MARKER 9999\n",
            encoding="utf-8",
        )
        return m, td, out, cwd, macros, nested

    def test_nested_compiler_ghc_id_hs_shadow_under_source_dir(self) -> None:
        m, td, out, cwd, macros, nested = self._tree()
        try:
            argv = [
                "-c",
                "-optP-include",
                "-optP" + str(macros),
                "compiler/GHC/Id.hs",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            rel = new[2][len("-optP") :]
            self.assertTrue(rel.startswith(SHADOW + "/"))
            self.assertNotIn(str(out), rel)
            self.assertNotIn("-I.", new)
            nested_dest = nested.parent / rel
            cwd_dest = cwd / rel
            self.assertTrue(nested_dest.is_file())
            self.assertEqual(nested_dest.read_bytes(), macros.read_bytes())
            self.assertTrue(cwd_dest.is_file())
            self.assertEqual(cwd_dest.read_bytes(), macros.read_bytes())
        finally:
            td.cleanup()

    def test_two_sources_in_different_directories(self) -> None:
        m, td, out, cwd, macros, nested = self._tree()
        try:
            other = cwd / "Data" / "Maybe.hs"
            other.parent.mkdir(parents=True)
            other.write_text("module Data.Maybe where\n", encoding="utf-8")
            argv = [
                "--make",
                "-i.",
                "-optP-include",
                "-optP" + str(macros),
                "Dummy.hs",
                "compiler/GHC/Id.hs",
                "Data/Maybe.hs",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            rel = new[3][len("-optP") :]
            self.assertEqual((cwd / rel).read_bytes(), macros.read_bytes())
            self.assertEqual(
                (nested.parent / rel).read_bytes(), macros.read_bytes()
            )
            self.assertEqual(
                (other.parent / rel).read_bytes(), macros.read_bytes()
            )
            self.assertEqual(rel, new[3][len("-optP") :])
        finally:
            td.cleanup()

    def test_module_name_dummy_via_i_dot(self) -> None:
        m, td, out, cwd, macros, _nested = self._tree()
        try:
            argv = [
                "--make",
                "-i",
                "-i.",
                "-optP-include",
                "-optP" + str(macros),
                "Dummy",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            rel = new[4][len("-optP") :]
            self.assertEqual((cwd / rel).read_bytes(), macros.read_bytes())
        finally:
            td.cleanup()

    def test_x_hs_generated_source_absolute(self) -> None:
        m, td, out, cwd, macros, _nested = self._tree()
        try:
            gen = out / "stage2" / "autogen" / "Paths_ghc_bignum.hs"
            gen.parent.mkdir(parents=True)
            gen.write_text("module Paths_ghc_bignum where\n", encoding="utf-8")
            argv = ["-c", "-x", "hs", str(gen), "-optP" + str(macros)]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            rel = new[-1][len("-optP") :]
            dest = gen.parent / rel
            self.assertEqual(dest.read_bytes(), macros.read_bytes())
            self.assertEqual((cwd / rel).read_bytes(), macros.read_bytes())
        finally:
            td.cleanup()

    def test_live_helper_query_optp_fail_closed_gp8dpa9f(self) -> None:
        """gp8dpa9f: 23213fe helper still fail-closes query + $out -optP."""
        m = _load(WIRED_PROPOSED)
        td = tempfile.TemporaryDirectory()
        try:
            root = Path(td.name)
            out = root / "out"
            cwd = root / "cwd"
            out.mkdir()
            cwd.mkdir()
            macros = (
                out
                / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
                / "cabal_macros.h"
            )
            macros.parent.mkdir(parents=True)
            macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
            for query in ("--numeric-version", "--print-libdir"):
                with self.assertRaises(m.OptPOutStableError):
                    m.transform_user_argv(
                        ["-optP-include", "-optP" + str(macros), query],
                        str(out),
                        str(cwd),
                    )
                self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_missing_source_fail_closed(self) -> None:
        m, td, out, cwd, macros, _nested = self._tree()
        try:
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    [
                        "-c",
                        "-optP" + str(macros),
                        "compiler/GHC/Missing.hs",
                    ],
                    str(out),
                    str(cwd),
                )
        finally:
            td.cleanup()

    def test_stdin_cwd_lookup_only(self) -> None:
        m, td, out, cwd, macros, nested = self._tree()
        try:
            argv = ["-c", "-x", "hs", "-", "-optP" + str(macros)]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            rel = new[-1][len("-optP") :]
            self.assertEqual((cwd / rel).read_bytes(), macros.read_bytes())
            self.assertFalse((nested.parent / rel).exists())
        finally:
            td.cleanup()

    def test_read_only_source_dir_fail_closed(self) -> None:
        m, td, out, cwd, macros, nested = self._tree()
        nested_dir = nested.parent
        try:
            os.chmod(nested_dir, 0o555)
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    ["-c", "-optP" + str(macros), "compiler/GHC/Id.hs"],
                    str(out),
                    str(cwd),
                )
        finally:
            os.chmod(nested_dir, 0o755)
            td.cleanup()

    def test_malicious_suffix_and_symlink_source_dir(self) -> None:
        m, td, out, cwd, macros, nested = self._tree()
        try:
            escape = Path(td.name) / "escape"
            escape.mkdir()
            link = cwd / "linked-src"
            link.symlink_to(escape)
            (link / "Evil.hs").write_text("module Evil where\n", encoding="utf-8")
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    ["-c", "-optP" + str(macros), "linked-src/Evil.hs"],
                    str(out),
                    str(cwd),
                )
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    ["-optP" + str(out) + "/stage2/../other.h", "-c", "Dummy.hs"],
                    str(out),
                    str(cwd),
                )
            self.assertFalse((escape / SHADOW).exists())
            self.assertTrue(nested.is_file())
        finally:
            td.cleanup()

    def test_concurrent_identical_nested_creation(self) -> None:
        m, td, out, cwd, macros, nested = self._tree()
        errors: list[BaseException] = []

        def run() -> None:
            try:
                m.transform_user_argv(
                    ["-c", "-optP" + str(macros), "compiler/GHC/Id.hs"],
                    str(out),
                    str(cwd),
                )
            except BaseException as exc:
                errors.append(exc)

        try:
            threads = [threading.Thread(target=run) for _ in range(8)]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            self.assertEqual(errors, [])
            rel = m.transform_user_argv(
                ["-c", "-optP" + str(macros), "compiler/GHC/Id.hs"],
                str(out),
                str(cwd),
            )
            rel_s = [a[len("-optP") :] for a in rel if a.startswith("-optP" + SHADOW)][0]
            dest = nested.parent / rel_s
            self.assertEqual(dest.read_bytes(), macros.read_bytes())
        finally:
            td.cleanup()

    def test_ambiguous_two_import_hits_fail_closed(self) -> None:
        m, td, out, cwd, macros, _nested = self._tree()
        try:
            a = cwd / "a"
            b = cwd / "b"
            a.mkdir()
            b.mkdir()
            (cwd / "Dummy.hs").unlink()
            (a / "Foo.hs").write_text("module Foo where\n", encoding="utf-8")
            (b / "Foo.hs").write_text("module Foo where\n", encoding="utf-8")
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    [
                        "--make",
                        "-i",
                        "-ia",
                        "-ib",
                        "-optP" + str(macros),
                        "Foo",
                    ],
                    str(out),
                    str(cwd),
                )
        finally:
            td.cleanup()

    def test_clang_nested_include_exact_bytes_unrelated_search_unchanged(
        self,
    ) -> None:
        m, td, out, cwd, macros, nested = self._tree()
        clang = _clang()
        macros_bytes = macros.read_bytes()
        try:
            argv = [
                "-c",
                "-optP-include",
                "-optP" + str(macros),
                "compiler/GHC/Id.hs",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertNotIn("-I.", new)
            self.assertFalse(any(a.startswith("-iquote") for a in new))
            rel = new[2][len("-optP") :]
            self.assertTrue(rel.startswith(SHADOW + "/"))
            self.assertEqual((cwd / rel).read_bytes(), macros_bytes)
            self.assertEqual((nested.parent / rel).read_bytes(), macros_bytes)
            trap = nested.parent / "NeedUnrelated.hs"
            trap.write_text(
                '#include "unrelated.h"\n'
                "int unrelated = UNRELATED_CWD_MARKER;\n"
                "module NeedUnrelated where\n",
                encoding="utf-8",
            )
            clang_base = [
                clang,
                "-E",
                "-P",
                "-undef",
                "-traditional",
                "-Wno-invalid-pp-token",
                "-Wno-unicode",
                "-Wno-trigraphs",
                "-x",
                "assembler-with-cpp",
                "-include",
                rel,
            ]
            ok = subprocess.run(
                clang_base + ["compiler/GHC/Id.hs"],
                check=False,
                capture_output=True,
                text=True,
                cwd=str(cwd),
            )
            no_idot = subprocess.run(
                clang_base + ["compiler/GHC/NeedUnrelated.hs"],
                check=False,
                capture_output=True,
                text=True,
                cwd=str(cwd),
            )
            with_idot = subprocess.run(
                clang_base + ["-I.", "compiler/GHC/NeedUnrelated.hs"],
                check=False,
                capture_output=True,
                text=True,
                cwd=str(cwd),
            )
            shutil.rmtree(cwd / SHADOW)
            nested_only = subprocess.run(
                clang_base + ["compiler/GHC/Id.hs"],
                check=False,
                capture_output=True,
                text=True,
                cwd=str(cwd),
            )
            shutil.copytree(nested.parent / SHADOW, cwd / SHADOW)
            shutil.rmtree(nested.parent / SHADOW)
            cwd_only = subprocess.run(
                clang_base + ["compiler/GHC/Id.hs"],
                check=False,
                capture_output=True,
                text=True,
                cwd=str(cwd),
            )
            self.assertEqual(ok.returncode, 0, ok.stderr)
            self.assertIn("int pdet_macros = 7711;", ok.stdout)
            self.assertIn("int pdet_local = 4242;", ok.stdout)
            self.assertNotIn("UNRELATED_CWD_MARKER", ok.stdout)
            self.assertNotEqual(no_idot.returncode, 0, no_idot.stdout)
            self.assertNotIn("int unrelated = 9999;", no_idot.stdout)
            self.assertEqual(with_idot.returncode, 0, with_idot.stderr)
            self.assertIn("int unrelated = 9999;", with_idot.stdout)
            self.assertNotEqual(nested_only.returncode, 0, nested_only.stdout)
            self.assertEqual(cwd_only.returncode, 0, cwd_only.stderr)
            self.assertIn("int pdet_macros = 7711;", cwd_only.stdout)
        finally:
            td.cleanup()


def _stage1_ghc():
    meas = json.loads((WIRE_EV / "measurements.json").read_text(encoding="utf-8"))
    out = Path(meas["facts"]["incomplete_out"])
    ghc = out / "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
    if ghc.is_file() and os.access(str(ghc), os.X_OK):
        return ghc
    return None


class QueryModePassthroughTests(unittest.TestCase):
    def _tree(self):
        m = load_mod()
        td = tempfile.TemporaryDirectory()
        root = Path(td.name)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = (
            out
            / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
            / "cabal_macros.h"
        )
        macros.parent.mkdir(parents=True)
        macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
        (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
        return m, td, out, cwd, macros

    def test_print_setting_libdir_token(self) -> None:
        m = load_mod()
        self.assertEqual(m.print_setting_cli_token("LibDir"), "--print-libdir")
        self.assertEqual(
            m.print_setting_cli_token("Project Git commit id"),
            "--print-project-git-commit-id",
        )
        self.assertIn("--print-libdir", m.QUERY_PASSTHROUGH_TOKENS)
        self.assertIn("--numeric-version", m.QUERY_PASSTHROUGH_TOKENS)
        self.assertIn("--abi-hash", m.QUERY_PASSTHROUGH_TOKENS)
        self.assertEqual(len(m.QUERY_PASSTHROUGH_TOKENS), 3)
        self.assertTrue(m.ARGV_SHAPE_ON_ERROR)
        self.assertNotIn("--info", m.QUERY_PASSTHROUGH_TOKENS)
        self.assertIn("--info", m.OTHER_MODE_TOKENS)
        self.assertIn("-E", m.OTHER_MODE_TOKENS)
        self.assertIn("-M", m.OTHER_MODE_TOKENS)

    def test_numeric_version_passthrough_no_shadow(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            argv = ["-optP-include", "-optP" + str(macros), "--numeric-version"]
            result = m.transform(argv, str(out), str(cwd))
            self.assertTrue(result.passthrough)
            self.assertEqual(result.argv, argv)
            self.assertEqual(result.created, [])
            self.assertIn(str(out), result.argv[1])
            self.assertFalse((cwd / SHADOW).exists())
            self.assertFalse((out / SHADOW).exists())
        finally:
            td.cleanup()

    def test_print_libdir_passthrough_no_shadow(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            argv = [
                "-package-env=-",
                "-optP-include",
                "-optP" + str(macros),
                "--print-libdir",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertEqual(new, argv)
            self.assertFalse(any(SHADOW in a for a in new))
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_query_rsp_forwards_original_at_no_files(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            rsp = cwd / "ghc.rsp"
            inner = [
                "-optP-include",
                "-optP" + str(macros),
                "--numeric-version",
            ]
            rsp.write_text(m.escape_args(inner), encoding="utf-8")
            user = ["@" + str(rsp)]
            new = m.transform_user_argv(user, str(out), str(cwd))
            self.assertEqual(new, user)
            ghc_argv = m.ghc_argv_after_transform(
                user, str(out), str(cwd), had_response_file=True
            )
            self.assertEqual(ghc_argv, [OBJDET, user[0]])
            self.assertTrue(rsp.is_file())
            self.assertIn(str(macros), rsp.read_text(encoding="utf-8"))
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_fake_ghc_records_original_optp_no_shadow(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            fake = cwd / "fake-ghc"
            seen = cwd / "seen.txt"
            fake.write_text(
                "#!/bin/sh\n"
                f'printf "%s\\n" "$@" > "{seen}"\n'
                "exit 0\n",
                encoding="utf-8",
            )
            fake.chmod(0o755)
            argv = ["-optP-include", "-optP" + str(macros), "--numeric-version"]
            old = os.getcwd()
            os.chdir(str(cwd))
            try:
                rc = m.main(
                    ["--real-ghc", str(fake), "--out", str(out), "--", *argv]
                )
            finally:
                os.chdir(old)
            self.assertEqual(rc, 0)
            recorded = seen.read_text(encoding="utf-8").splitlines()
            self.assertEqual(recorded, [OBJDET, *argv])
            self.assertFalse((cwd / SHADOW).exists())
            self.assertFalse((out / SHADOW).exists())
        finally:
            td.cleanup()

    def test_info_e_m_print_other_fail_closed(self) -> None:
        m, td, out, cwd, macros = self._tree()
        optp = ["-optP-include", "-optP" + str(macros)]
        try:
            for extra in (
                ["--info"],
                ["-E"],
                ["-M"],
                ["--print-project-version"],
                ["--print-global-package-db"],
                ["--version"],
                ["--help"],
                ["--numeric-version", "--info"],
                ["--print-libdir", "-c"],
            ):
                with self.assertRaises(m.OptPOutStableError):
                    m.transform_user_argv(optp + extra, str(out), str(cwd))
                self.assertFalse((cwd / SHADOW).exists(), extra)
        finally:
            td.cleanup()

    def test_mixed_query_plus_source_still_transforms(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            argv = [
                "-optP-include",
                "-optP" + str(macros),
                "--numeric-version",
                "Dummy.hs",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertNotEqual(new, argv)
            self.assertTrue(new[1].startswith("-optP" + SHADOW))
            rel = new[1][len("-optP") :]
            self.assertTrue((cwd / rel).is_file())
            self.assertEqual((cwd / rel).read_bytes(), macros.read_bytes())
        finally:
            td.cleanup()

    def test_mixed_missing_source_fail_closed(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    [
                        "-optP" + str(macros),
                        "--print-libdir",
                        "Missing.hs",
                    ],
                    str(out),
                    str(cwd),
                )
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_single_dash_numeric_version_not_skip(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    ["-optP" + str(macros), "-numeric-version"],
                    str(out),
                    str(cwd),
                )
        finally:
            td.cleanup()

    def test_stdin_leftover_not_skip(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            new = m.transform_user_argv(
                ["-optP" + str(macros), "--numeric-version", "-"],
                str(out),
                str(cwd),
            )
            self.assertTrue(new[0].startswith("-optP" + SHADOW))
        finally:
            td.cleanup()

    def test_recorded_pinned_ghc_query_optp_identical(self) -> None:
        nv_a = (EV_QUERY / "probes/numeric-version.plain.out").read_bytes()
        nv_b = (EV_QUERY / "probes/numeric-version.optp.out").read_bytes()
        pl_a = (EV_QUERY / "probes/print-libdir.plain.out").read_bytes()
        pl_b = (EV_QUERY / "probes/print-libdir.optp.out").read_bytes()
        self.assertEqual(nv_a, nv_b)
        self.assertEqual(pl_a, pl_b)
        self.assertEqual(nv_a, b"9.14\n")
        self.assertTrue(pl_a.endswith(b"/lib\n"))

    @unittest.skipUnless(_stage1_ghc() is not None, "gp8dpa9f stage1 ghc absent")
    def test_actual_pinned_ghc_query_with_and_without_optp(self) -> None:
        ghc = _stage1_ghc()
        if ghc is None:
            self.fail("stage1 ghc")
        macros = Path(
            (EV_QUERY / "probes/optp-macros.path.txt").read_text(encoding="utf-8").strip()
        )
        self.assertTrue(macros.is_file())
        cases = ("--numeric-version", "--print-libdir")
        for query in cases:
            plain = subprocess.run(
                [str(ghc), query],
                check=False,
                capture_output=True,
            )
            optp = subprocess.run(
                [str(ghc), "-optP-include", "-optP" + str(macros), query],
                check=False,
                capture_output=True,
            )
            self.assertEqual(plain.returncode, 0, query)
            self.assertEqual(optp.returncode, 0, query)
            self.assertEqual(plain.stdout, optp.stdout, query)
            self.assertEqual(plain.stderr, optp.stderr, query)
            recorded = (
                EV_QUERY / "probes" / (query.strip("-") + ".plain.out")
            )
            self.assertEqual(plain.stdout, recorded.read_bytes(), query)


class ArgvShapeDiagnosticTests(unittest.TestCase):
    def _tree(self):
        m = load_shape()
        td = tempfile.TemporaryDirectory()
        root = Path(td.name)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = (
            out
            / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
            / "cabal_macros.h"
        )
        macros.parent.mkdir(parents=True)
        macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
        (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
        return m, td, out, cwd, macros

    def test_attached_and_separate_optp_redaction(self) -> None:
        m = load_shape()
        attached = m.argv_shape_line(
            [
                "-optP-include",
                "-optP/nix/store/deadbeef/cabal_macros.h",
                "--info",
            ],
            m.OptPOutStableError("no primary source directory"),
        )
        separate = m.argv_shape_line(
            [
                "-optP",
                "-include",
                "-optP",
                "/nix/store/deadbeef/cabal_macros.h",
                "--info",
            ],
            m.OptPOutStableError("no primary source directory"),
        )
        self.assertEqual(
            attached,
            m.argv_shape_line(
                [
                    "-optP-include",
                    "-optP/nix/store/deadbeef/cabal_macros.h",
                    "--info",
                ],
                m.OptPOutStableError("no primary source directory"),
            ),
        )
        self.assertIn("modes=--info", attached)
        self.assertIn("-optP-include", attached)
        self.assertIn("-optP<macros>", attached)
        self.assertNotIn("deadbeef", attached)
        self.assertNotIn("/nix/store", attached)
        self.assertNotIn("cabal_macros", attached)
        self.assertIn("modes=--info", separate)
        self.assertIn("-optP", separate)
        self.assertIn("-include", separate)
        self.assertIn("<macros>", separate)
        self.assertNotIn("deadbeef", separate)
        self.assertIn("err=no-primary-source", attached)

    def test_info_versus_other_mode_and_none(self) -> None:
        m = load_shape()
        info = m.argv_shape_line(["-optP-include", "--info"], None)
        langs = m.argv_shape_line(
            ["-optP-include", "--supported-languages"], None
        )
        none = m.argv_shape_line(["-optP-include"], None)
        pdb = m.argv_shape_line(
            ["-optP-include", "--print-global-package-db"], None
        )
        self.assertIn("modes=--info", info)
        self.assertNotIn("modes=--info", langs)
        self.assertIn("modes=--supported-languages", langs)
        self.assertIn("modes=none", none)
        self.assertIn("modes=--print-global-package-db", pdb)

    def test_rsp_expanded_without_raw_contents(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            secret = "hunter2-password-token"
            rsp = cwd / "ghc.rsp"
            rsp.write_text(
                m.escape_args(
                    [
                        "-optP-include",
                        "-optP" + str(macros),
                        "-this-unit-id",
                        "libffi-clib-3.5.2-deadbeef",
                        "--info",
                    ]
                ),
                encoding="utf-8",
            )
            line = m.argv_shape_line(["@" + str(rsp)], None)
            self.assertIn("rsp=1", line)
            self.assertIn("modes=--info", line)
            self.assertIn("<macros>", line)
            self.assertIn("<id>", line)
            self.assertNotIn(str(macros), line)
            self.assertNotIn("deadbeef", line)
            self.assertNotIn("libffi", line)
            self.assertNotIn(str(cwd), line)
            self.assertNotIn(secret, line)
        finally:
            td.cleanup()

    def test_secret_like_values_never_emitted(self) -> None:
        m = load_shape()
        secret = "hunter2-password-token"
        line = m.argv_shape_line(["-optP", secret, "--info"], None)
        if secret in line or "hunter2" in line or "password" in line:
            self.fail("secret leaked into argv shape")
        self.assertIn("<redacted>", line)
        self.assertIn("modes=--info", line)
        begin = "-----BEGIN RSA PRIVATE KEY-----"
        line2 = m.argv_shape_line(["-optP", begin, "--info"], None)
        if "BEGIN" in line2 or "PRIVATE" in line2:
            self.fail("pem leaked into argv shape")
        self.assertIn("<redacted>", line2)

    def test_path_and_package_id_redaction(self) -> None:
        m = load_shape()
        line = m.argv_shape_line(
            [
                "-this-unit-id",
                "rts-fs-1.0.0.0-abc",
                "-package-env",
                "/nix/store/ffff/env",
                "-optP/tmp/foo.h",
                "-c",
            ],
            None,
        )
        self.assertIn("<id>", line)
        self.assertIn("<path>", line)
        self.assertNotIn("rts-fs", line)
        self.assertNotIn("/nix/store", line)
        self.assertNotIn("/tmp/foo", line)
        self.assertIn("modes=-c", line)

    def test_length_cap_keeps_modes_header(self) -> None:
        m = load_shape()
        argv = ["-O"] + ["-optP-DFOO=" + str(i) for i in range(80)] + ["--info"]
        line = m.argv_shape_line(argv, None)
        self.assertIn("modes=--info", line)
        self.assertLessEqual(len(line.encode("ascii")), m.MAX_SHAPE_BYTES)
        self.assertIn("<truncated>", line)
        self.assertNotIn("FOO=79", line)

    def test_main_fail_closed_emits_shape_no_shadows_no_env(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            fake = cwd / "fake-ghc"
            fake.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            fake.chmod(0o755)
            argv = [
                "-optP-include",
                "-optP" + str(macros),
                "--info",
            ]
            old = os.getcwd()
            os.environ["AWS_SECRET_ACCESS_KEY"] = "wJalc-not-a-real-secret"
            buf = io.StringIO()
            os.chdir(str(cwd))
            try:
                with redirect_stderr(buf):
                    rc = m.main(
                        [
                            "--real-ghc",
                            str(fake),
                            "--out",
                            str(out),
                            "--",
                            *argv,
                        ]
                    )
            finally:
                os.chdir(old)
                del os.environ["AWS_SECRET_ACCESS_KEY"]
            self.assertEqual(rc, 2)
            err = buf.getvalue()
            self.assertIn("OptPOutStableError", err)
            self.assertIn("OptPArgvShape v1", err)
            self.assertIn("modes=--info", err)
            self.assertIn("<macros>", err)
            self.assertNotIn(str(macros), err)
            self.assertNotIn(str(out), err)
            self.assertNotIn("wJalc", err)
            self.assertNotIn("AWS_SECRET", err)
            self.assertFalse((cwd / SHADOW).exists())
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(argv, str(out), str(cwd))
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_shape_disabled_constant_and_query_skip_silent(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            fake = cwd / "fake-ghc"
            seen = cwd / "seen.txt"
            fake.write_text(
                "#!/bin/sh\n"
                f'printf "%s\\n" "$@" > "{seen}"\n'
                "exit 0\n",
                encoding="utf-8",
            )
            fake.chmod(0o755)
            old = os.getcwd()
            os.chdir(str(cwd))
            buf = io.StringIO()
            try:
                with redirect_stderr(buf):
                    rc = m.main(
                        [
                            "--real-ghc",
                            str(fake),
                            "--out",
                            str(out),
                            "--",
                            "-optP-include",
                            "-optP" + str(macros),
                            "--numeric-version",
                        ]
                    )
            finally:
                os.chdir(old)
            self.assertEqual(rc, 0)
            self.assertNotIn("OptPArgvShape", buf.getvalue())
            self.assertFalse((cwd / SHADOW).exists())
            m.ARGV_SHAPE_ON_ERROR = False
            buf2 = io.StringIO()
            os.chdir(str(cwd))
            try:
                with redirect_stderr(buf2):
                    rc2 = m.main(
                        [
                            "--real-ghc",
                            str(fake),
                            "--out",
                            str(out),
                            "--",
                            "-optP" + str(macros),
                            "--info",
                        ]
                    )
            finally:
                os.chdir(old)
                m.ARGV_SHAPE_ON_ERROR = True
            self.assertEqual(rc2, 2)
            self.assertIn("OptPOutStableError", buf2.getvalue())
            self.assertNotIn("OptPArgvShape", buf2.getvalue())
        finally:
            td.cleanup()

    def test_captured_jrm84gk0_shape_is_abi_hash_not_info(self) -> None:
        text = (EV_SHAPE_WIRE / "captured/stderr-shape-excerpt.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn("modes=--abi-hash", text)
        self.assertNotIn("modes=--info", text)
        self.assertIn("leftover=0", text)
        self.assertIn("rsp=0", text)
        self.assertIn("err=no-primary-source", text)
        self.assertIn("-optP<macros>", text)
        self.assertNotIn("/nix/store/", text)


def _abi_stage1_ghc():
    meas = json.loads((EV_ABI / "measurements.json").read_text(encoding="utf-8"))
    out = Path(meas["parent_incomplete_out"])
    ghc = out / "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
    if ghc.is_file() and os.access(str(ghc), os.X_OK):
        return ghc
    return None


class AbiHashPassthroughTests(unittest.TestCase):
    def _tree(self):
        m = load_mod()
        td = tempfile.TemporaryDirectory()
        root = Path(td.name)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = (
            out
            / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
            / "cabal_macros.h"
        )
        macros.parent.mkdir(parents=True)
        macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
        (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
        return m, td, out, cwd, macros

    def test_classifier_empty_leftover_skips_mixed_does_not(self) -> None:
        m = load_mod()
        optp = ["-optP-include", "-optP/x/cabal_macros.h"]
        self.assertTrue(m.is_pure_query_passthrough(optp + ["--abi-hash"]))
        self.assertTrue(
            m.is_pure_query_passthrough(
                [
                    "-package-env=-",
                    "--abi-hash",
                    "-O",
                    "-odir",
                    "/tmp/odir",
                    "-hidir",
                    "/tmp/hidir",
                    "-optP-include",
                    "-optP/x/cabal_macros.h",
                    "-this-unit-id",
                    "libffi-clib-dummy",
                    "-package-db",
                    "/tmp/pkg.conf.d",
                    "-XHaskell2010",
                ]
            )
        )
        self.assertFalse(m.is_pure_query_passthrough(optp + ["--abi-hash", "Dummy.hs"]))
        self.assertFalse(m.is_pure_query_passthrough(["--abi-hash", "Dummy"]))
        self.assertFalse(m.is_pure_query_passthrough(["--abi-hash", "-c", "Dummy.hs"]))
        self.assertFalse(m.is_pure_query_passthrough(["--abi-hash", "-E"]))
        self.assertFalse(m.is_pure_query_passthrough(["--abi-hash", "--info"]))
        self.assertFalse(m.is_pure_query_passthrough(["-abi-hash"]))
        self.assertFalse(m.is_pure_query_passthrough(["--abi-hash=Prelude"]))
        self.assertFalse(m.is_pure_query_passthrough(optp + ["--info"]))
        self.assertFalse(m.is_pure_query_passthrough(["--abi-hash", "-"]))
        self.assertFalse(m.is_pure_query_passthrough(["--abi-hash", "-x", "hs"]))

    def test_abi_hash_passthrough_no_shadow(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            argv = ["-optP-include", "-optP" + str(macros), "--abi-hash"]
            result = m.transform(argv, str(out), str(cwd))
            self.assertTrue(result.passthrough)
            self.assertEqual(result.argv, argv)
            self.assertEqual(result.created, [])
            self.assertIn(str(out), result.argv[1])
            self.assertFalse((cwd / SHADOW).exists())
            self.assertFalse((out / SHADOW).exists())
        finally:
            td.cleanup()

    def test_captured_like_leftover_zero_passthrough(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            hidir = cwd / "hi"
            odir = cwd / "o"
            hidir.mkdir()
            odir.mkdir()
            pkgdb = cwd / "pkg.conf.d"
            pkgdb.mkdir()
            argv = [
                "-package-env=-",
                "--abi-hash",
                "-fbuilding-cabal-package",
                "-O",
                "-odir",
                str(odir),
                "-hidir",
                str(hidir),
                "-optP-include",
                "-optP" + str(macros),
                "-this-unit-id",
                "libffi-clib-dummy",
                "-hide-all-packages",
                "-no-user-package-db",
                "-package-db",
                str(pkgdb),
                "-XHaskell2010",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertEqual(new, argv)
            self.assertFalse(any(SHADOW in a for a in new))
            self.assertFalse((cwd / SHADOW).exists())
            self.assertEqual(list(hidir.iterdir()), [])
            self.assertEqual(list(odir.iterdir()), [])
        finally:
            td.cleanup()

    def test_missing_macros_still_passthrough(self) -> None:
        m, td, out, cwd, _macros = self._tree()
        try:
            missing = out / "stage2" / "missing_macros.h"
            argv = ["-optP-include", "-optP" + str(missing), "--abi-hash"]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertEqual(new, argv)
            self.assertFalse(missing.exists())
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_abi_hash_rsp_forwards_original_at_no_files(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            rsp = cwd / "ghc.rsp"
            inner = [
                "-optP-include",
                "-optP" + str(macros),
                "--abi-hash",
            ]
            rsp.write_text(m.escape_args(inner), encoding="utf-8")
            user = ["@" + str(rsp)]
            new = m.transform_user_argv(user, str(out), str(cwd))
            self.assertEqual(new, user)
            ghc_argv = m.ghc_argv_after_transform(
                user, str(out), str(cwd), had_response_file=True
            )
            self.assertEqual(ghc_argv, [OBJDET, user[0]])
            self.assertIn(str(macros), rsp.read_text(encoding="utf-8"))
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_fake_ghc_records_original_optp_no_shadow(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            fake = cwd / "fake-ghc"
            seen = cwd / "seen.txt"
            fake.write_text(
                "#!/bin/sh\n"
                f'printf "%s\\n" "$@" > "{seen}"\n'
                "exit 0\n",
                encoding="utf-8",
            )
            fake.chmod(0o755)
            argv = ["-optP-include", "-optP" + str(macros), "--abi-hash"]
            old = os.getcwd()
            os.chdir(str(cwd))
            try:
                rc = m.main(
                    ["--real-ghc", str(fake), "--out", str(out), "--", *argv]
                )
            finally:
                os.chdir(old)
            self.assertEqual(rc, 0)
            recorded = seen.read_text(encoding="utf-8").splitlines()
            self.assertEqual(recorded, [OBJDET, *argv])
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_mixed_dummy_hs_transforms_not_skip(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            argv = [
                "-optP-include",
                "-optP" + str(macros),
                "--abi-hash",
                "Dummy.hs",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertNotEqual(new, argv)
            self.assertTrue(new[1].startswith("-optP" + SHADOW))
            rel = new[1][len("-optP") :]
            self.assertTrue((cwd / rel).is_file())
            self.assertEqual((cwd / rel).read_bytes(), macros.read_bytes())
        finally:
            td.cleanup()

    def test_mixed_dummy_module_transforms_not_skip(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            argv = ["-optP" + str(macros), "--abi-hash", "Dummy"]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertNotEqual(new, argv)
            self.assertTrue(new[0].startswith("-optP" + SHADOW))
        finally:
            td.cleanup()

    def test_mixed_c_e_info_fail_closed_or_transform(self) -> None:
        m, td, out, cwd, macros = self._tree()
        optp = ["-optP-include", "-optP" + str(macros)]
        try:
            for extra in (["--abi-hash", "-E"], ["--abi-hash", "--info"]):
                with self.assertRaises(m.OptPOutStableError):
                    m.transform_user_argv(optp + extra, str(out), str(cwd))
                self.assertFalse((cwd / SHADOW).exists(), extra)
            new = m.transform_user_argv(
                optp + ["--abi-hash", "-c", "Dummy.hs"], str(out), str(cwd)
            )
            self.assertTrue(new[1].startswith("-optP" + SHADOW))
        finally:
            td.cleanup()

    def test_malformed_single_dash_and_equals_fail_closed(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            for extra in (["-abi-hash"], ["--abi-hash=Prelude"]):
                with self.assertRaises(m.OptPOutStableError):
                    m.transform_user_argv(
                        ["-optP" + str(macros)] + extra, str(out), str(cwd)
                    )
                self.assertFalse((cwd / SHADOW).exists(), extra)
        finally:
            td.cleanup()

    def test_live_helper_still_fail_closes_abi_hash_optp(self) -> None:
        """jrm84gk0 helper (shape, pre-MAY copy) still fail-closes."""
        m = load_shape()
        td = tempfile.TemporaryDirectory()
        try:
            root = Path(td.name)
            out = root / "out"
            cwd = root / "cwd"
            out.mkdir()
            cwd.mkdir()
            macros = (
                out
                / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
                / "cabal_macros.h"
            )
            macros.parent.mkdir(parents=True)
            macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
            self.assertTrue(m.ARGV_SHAPE_ON_ERROR)
            self.assertNotIn("--abi-hash", m.QUERY_PASSTHROUGH_TOKENS)
            with self.assertRaises(m.OptPOutStableError):
                m.transform_user_argv(
                    ["-optP-include", "-optP" + str(macros), "--abi-hash"],
                    str(out),
                    str(cwd),
                )
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_wired_live_helper_passthroughs_abi_hash(self) -> None:
        m = load_wired()
        td = tempfile.TemporaryDirectory()
        try:
            root = Path(td.name)
            out = root / "out"
            cwd = root / "cwd"
            out.mkdir()
            cwd.mkdir()
            macros = (
                out
                / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen"
                / "cabal_macros.h"
            )
            macros.parent.mkdir(parents=True)
            macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
            self.assertFalse(m.ARGV_SHAPE_ON_ERROR)
            self.assertIn("--abi-hash", m.QUERY_PASSTHROUGH_TOKENS)
            argv = ["-optP-include", "-optP" + str(macros), "--abi-hash"]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertEqual(new, argv)
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_proposed_fail_closed_info_emits_no_shape(self) -> None:
        m, td, out, cwd, macros = self._tree()
        try:
            # Shape emission is gated; --info fail-closed stays banner-only
            # when the flag is False (diagnostic wire leaves True on disk).
            m.ARGV_SHAPE_ON_ERROR = False
            fake = cwd / "fake-ghc"
            fake.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            fake.chmod(0o755)
            old = os.getcwd()
            buf = io.StringIO()
            os.chdir(str(cwd))
            try:
                with redirect_stderr(buf):
                    rc = m.main(
                        [
                            "--real-ghc",
                            str(fake),
                            "--out",
                            str(out),
                            "--",
                            "-optP-include",
                            "-optP" + str(macros),
                            "--info",
                        ]
                    )
            finally:
                os.chdir(old)
                m.ARGV_SHAPE_ON_ERROR = True
            self.assertEqual(rc, 2)
            err = buf.getvalue()
            self.assertIn("OptPOutStableError", err)
            self.assertNotIn("OptPArgvShape", err)
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()

    def test_recorded_pinned_ghc_empty_abi_hash_identical(self) -> None:
        probes = EV_ABI / "probes"
        empty = (probes / "A_empty.stdout").read_text(encoding="utf-8")
        self.assertEqual(empty, EMPTY_ABI_HASH)
        for label in (
            "A_empty",
            "B_optP_macros",
            "C_optP_other",
            "D_captured_like",
            "E_captured_like_no_optP",
            "F_missing_macros",
        ):
            stdout = (probes / (label + ".stdout")).read_text(encoding="utf-8")
            stderr = (probes / (label + ".stderr")).read_text(encoding="utf-8")
            rc = int((probes / (label + ".rc")).read_text(encoding="utf-8").strip())
            created = (probes / (label + ".created.txt")).read_text(encoding="utf-8")
            self.assertEqual(rc, 0, label)
            self.assertEqual(stdout, EMPTY_ABI_HASH, label)
            self.assertEqual(stderr, "", label)
            self.assertEqual(created, "", label)

    def test_recorded_mixed_and_malformed_must_not_skip(self) -> None:
        probes = EV_ABI / "probes"
        mixed = {
            "G_mixed_Dummy_hs": "Could not find module",
            "H_mixed_Dummy_mod": "Could not find module",
            "I_mixed_c": "cannot use `--abi-hash' with `-c'",
            "K_mixed_E": "cannot use `--abi-hash' with `-E'",
            "L_mixed_info": "cannot use `--abi-hash' with `--info'",
        }
        for label, needle in mixed.items():
            rc = int((probes / (label + ".rc")).read_text(encoding="utf-8").strip())
            stderr = (probes / (label + ".stderr")).read_text(encoding="utf-8")
            stdout = (probes / (label + ".stdout")).read_text(encoding="utf-8")
            created = (probes / (label + ".created.txt")).read_text(encoding="utf-8")
            self.assertEqual(rc, 1, label)
            self.assertIn(needle, stderr, label)
            self.assertEqual(stdout, "", label)
            self.assertEqual(created, "", label)
        prelude_err = (probes / "M_Prelude.stderr").read_text(encoding="utf-8")
        prelude_optp = (probes / "N_Prelude_optP.stderr").read_text(encoding="utf-8")
        self.assertIn("Could not find module", prelude_err)
        self.assertEqual(prelude_err, prelude_optp)

    @unittest.skipUnless(_abi_stage1_ghc() is not None, "yx4xhv14 stage1 ghc absent")
    def test_actual_pinned_ghc_abi_hash_with_and_without_optp(self) -> None:
        ghc = _abi_stage1_ghc()
        if ghc is None:
            self.fail("stage1 ghc")
        with tempfile.TemporaryDirectory() as td:
            cwd = Path(td)
            macros = cwd / "cabal_macros.h"
            macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
            missing = cwd / "missing_macros.h"
            hidir = cwd / "hi"
            odir = cwd / "o"
            hidir.mkdir()
            odir.mkdir()
            (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
            before = {p.name: p.stat().st_mtime_ns for p in cwd.rglob("*") if p.is_file()}
            plain = subprocess.run(
                [str(ghc), "--abi-hash"],
                check=False,
                capture_output=True,
                cwd=str(cwd),
            )
            optp = subprocess.run(
                [
                    str(ghc),
                    "-optP-include",
                    "-optP" + str(macros),
                    "--abi-hash",
                ],
                check=False,
                capture_output=True,
                cwd=str(cwd),
            )
            missing_run = subprocess.run(
                [
                    str(ghc),
                    "-optP-include",
                    "-optP" + str(missing),
                    "--abi-hash",
                ],
                check=False,
                capture_output=True,
                cwd=str(cwd),
            )
            mixed = subprocess.run(
                [str(ghc), "--abi-hash", "Dummy.hs"],
                check=False,
                capture_output=True,
                cwd=str(cwd),
            )
            self.assertEqual(plain.returncode, 0)
            self.assertEqual(optp.returncode, 0)
            self.assertEqual(missing_run.returncode, 0)
            self.assertEqual(plain.stdout, optp.stdout)
            self.assertEqual(plain.stdout, missing_run.stdout)
            self.assertEqual(plain.stdout.decode("ascii"), EMPTY_ABI_HASH)
            self.assertEqual(plain.stderr, b"")
            self.assertEqual(optp.stderr, b"")
            self.assertEqual(missing.stat().st_mtime_ns if missing.exists() else 0, 0)
            self.assertFalse(missing.exists())
            self.assertEqual(mixed.returncode, 1)
            self.assertIn(b"Could not find module", mixed.stderr)
            self.assertEqual(list(hidir.iterdir()), [])
            self.assertEqual(list(odir.iterdir()), [])
            after = {p.name: p.stat().st_mtime_ns for p in cwd.rglob("*") if p.is_file()}
            self.assertEqual(set(after) - set(before), set())
