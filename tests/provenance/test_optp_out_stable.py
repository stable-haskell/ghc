#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-OUT-STABLE proposed argv/@rsp tests. Live wrap not wired.

Failing-first unit, negative, and boundary coverage of GHC 2c2ebfa8
response-file unescape/expand and $out -optP shadow copies.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import tempfile
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NIX = ROOT / "nix/native-ghc.nix"
WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EXPECTED = ROOT / "oracle/expected"
FLAKE_LOCK = ROOT / "flake.lock"
EV = ROOT / "oracle/0001/evidence/2026-08-21T163000Z-0020-p-det-optp-out-stable"
PROPOSED = EV / "proposed_optp_out_stable.py"
LIVE_NIX_SHA = "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67"
LIVE_WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
PIN_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
FWRITE = "-fwrite-if-self-recomp-flags"
OBJDET = "-fobject-determinism"
SHADOW = ".p-det-optp-out-stable"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def load_mod():
    spec = importlib.util.spec_from_file_location("optp_out_stable", PROPOSED)
    if spec is None or spec.loader is None:
        raise AssertionError(PROPOSED)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class LiveRecipeNotWiredTests(unittest.TestCase):
    def test_live_wrap_unchanged_fwrite_separated(self) -> None:
        self.assertEqual(_sha256(NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(WRAPPER), LIVE_WRAP_SHA)
        nix = NIX.read_text(encoding="utf-8")
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("Do not add E6-E7", nix)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", nix)
        self.assertNotIn("no_uuid", nix)
        self.assertIn(FWRITE, wrap)
        self.assertNotIn(SHADOW, wrap)
        self.assertNotIn("P-DET-OPTP-OUT-STABLE", wrap)
        self.assertNotIn("optp_out_stable", wrap)
        proposed = PROPOSED.read_text(encoding="utf-8")
        self.assertNotIn(FWRITE, load_mod().proposed_wrapper_script(
            "/out/bin/ghc", "/out/helper.py", "/out", "/usr/bin/python3"
        ))
        self.assertIn(OBJDET, proposed)
        self.assertIn(
            "not wired",
            (EV / "proposal.md").read_text(encoding="utf-8").lower(),
        )

    def test_goal_blocked_pin(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn(
            "- [ ] A second clean build (or Nix substitution from the same",
            goal,
        )
        self.assertFalse((EXPECTED / "0001").exists())
        lock = json.loads(FLAKE_LOCK.read_text(encoding="utf-8"))
        self.assertEqual(lock["nodes"]["ghc-src"]["locked"]["rev"], PIN_REV)
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_optp_out_stable", makefile)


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
        macros.write_text("#define VERSION_ghc_bignum \"1.4\"\n", encoding="utf-8")
        other = root / "other.h"
        other.write_text("#define OTHER 1\n", encoding="utf-8")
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
                "-optP-include",
                "-optP" + str(id_macros),
                "-optP-Wno-nonportable-include-path",
                "-optP-D__GLASGOW_HASKELL__=914",
            ]
            new = m.transform_user_argv(argv, str(out), str(cwd))
            self.assertEqual(new[0], "-optP-include")
            self.assertNotIn(str(out), new[1])
            self.assertEqual(new[2], "-optP-Wno-nonportable-include-path")
            self.assertEqual(new[3], "-optP-D__GLASGOW_HASKELL__=914")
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
                ["-O", "-optP", str(macros), "-c"],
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
                    ["-optP" + str(macros)], str(out), str(cwd)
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
                ["-optP" + str(macros)], str(out), str(cwd)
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
            rsp = cwd / "in.rsp"
            rsp.write_text(
                m.escape_args(["-optP-include", "-optP" + str(macros)]),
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
            orig_rsp = cwd / "in.rsp"
            orig_rsp.write_text(
                m.escape_args(["-optP-include", "-optP" + str(macros)]),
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
            self.assertFalse((cwd / SHADOW).exists())
            self.assertEqual(m.main(["--out", str(out)]), 2)
