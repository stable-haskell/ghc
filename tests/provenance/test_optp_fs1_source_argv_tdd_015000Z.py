#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""FS1 source-argv TDD design (015000Z): failing-first + FS2 preserve.

Authorized by 013000Z tdd_design_step_permitted and 014000Z / review-596
fs1_tdd_design_permitted_after_tag. Does NOT edit nix/ production behavior.
Does NOT permit implementation, Rule-14, build, or AC6 by itself.

Green: design/permission binding, current gap characterization, FS2 preserve.
expectedFailure: desired FS1 relative/stable source-argv after dual absolutize.
"""
from __future__ import annotations

import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPTP = ROOT / "nix/optp_out_stable.py"
DESIGN = (
    ROOT
    / "oracle/0001/evidence/2026-09-01T015000Z-0020-rev49-c3-fs1-source-argv-tdd-design"
)
REVIEW_013 = (
    ROOT
    / "oracle/0001/evidence/2026-09-01T013000Z-0020-rev49-c3-simple-include-source-under-out-abi-causal-review"
)
REVIEW_014 = (
    ROOT
    / "oracle/0001/evidence/2026-09-01T014000Z-0020-review-gate-50-since-review-546"
)
CAUSAL = (
    ROOT
    / "oracle/0001/evidence/2026-09-01T012000Z-0020-rev49-c3-simple-include-source-under-out-abi-causal"
)
# Equal-length hash to real baseline out (32 chars).
FAKE_HASH = "6i4sqadhsr8vp0w68kw8asaxqbmrw863"
ORACLE = "ghc-jvm-native-oracle-9.14"


def load_optp():
    spec = importlib.util.spec_from_file_location("optp_fs1_tdd", OPTP)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _hs_tokens(argv: list[str]) -> list[str]:
    return [
        a
        for a in argv
        if (not a.startswith("-"))
        and (a.endswith(".hs") or a.endswith(".lhs") or a.endswith(".hsig"))
    ]


def _setup_out_rooted_hs(td: Path) -> tuple[str, Path, Path]:
    """Create writable fake $out with lib/PathSens.hs; return (out, pkg_cwd, abs_hs)."""
    out = td / f"{FAKE_HASH}-{ORACLE}"
    lib = out / "lib"
    lib.mkdir(parents=True)
    hs = lib / "PathSens.hs"
    hs.write_text("module PathSens where\nx :: Int\nx = 1\n", encoding="utf-8")
    pkg = td / "pkg"
    pkg.mkdir()
    (pkg / "build").mkdir()
    return str(out), pkg, hs


class Fs1TddDesignBindingTests(unittest.TestCase):
    """Green: design package + authorizing reviews keep impl closed."""

    def test_design_permissions_remain_closed(self) -> None:
        d = json.loads((DESIGN / "design.json").read_text(encoding="utf-8"))
        c = json.loads((DESIGN / "conclusion.json").read_text(encoding="utf-8"))
        self.assertEqual(d["fix_surface"]["id"], "FS1_L1_source_under_out_abi")
        self.assertFalse(d["implementation_permitted"])
        self.assertFalse(d["fix_permitted"])
        self.assertFalse(d["rule14_permitted"])
        self.assertFalse(d["build_permitted"])
        self.assertFalse(d["ac6"])
        self.assertFalse(d["push"])
        self.assertTrue(d["ask_review_implementation_permission"])
        self.assertFalse(c["implementation_permitted"])
        self.assertTrue(c["did_not_edit_production"])

    def test_013_and_014_authorize_tdd_only(self) -> None:
        r13 = json.loads((REVIEW_013 / "review.json").read_text(encoding="utf-8"))
        r14 = json.loads((REVIEW_014 / "review.json").read_text(encoding="utf-8"))
        self.assertTrue(r13["tdd_design_step_permitted"])
        self.assertFalse(r13["implementation_permitted"])
        self.assertTrue(r14["fs1_tdd_design_permitted_after_tag"])
        self.assertTrue(r14["feature_work_permitted"])
        self.assertFalse(r14["implementation_permitted"])
        self.assertFalse(r14["rule14_permitted"])
        self.assertFalse(r14["ac6"])

    def test_012_causal_offline_fact_bound(self) -> None:
        conc = json.loads((CAUSAL / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(conc["source_under_out_to_abi_causal"])
        self.assertTrue(conc["two_loci_remain"])
        self.assertFalse(conc["usagefile_same_mechanism"])
        self.assertFalse(conc["implementation_permitted"])


class Fs1CurrentGapCharacterizationTests(unittest.TestCase):
    """Green: document that production still leaves $out-rooted .hs absolute."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_absolutize_leaves_absolute_out_hs_absolute(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs1-gap-") as td:
            out, pkg, hs = _setup_out_rooted_hs(Path(td))
            argv = m.absolutize_non_optp_path_args(
                ["--make", "-O", str(hs), "-outputdir", str(pkg / "build")],
                str(pkg),
            )
            toks = _hs_tokens(argv)
            self.assertEqual(len(toks), 1)
            self.assertTrue(os.path.isabs(toks[0]))
            self.assertIn(FAKE_HASH, toks[0])

    def test_ghc_argv_after_transform_preserves_abs_out_hs(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs1-gap2-") as td:
            out, pkg, hs = _setup_out_rooted_hs(Path(td))
            # Include a $out -optP so transform does not early-passthrough only;
            # also exercise shadow/absolutize path with -outputdir under pkg.
            optp_hdr = Path(out) / "include" / "x.h"
            optp_hdr.parent.mkdir(parents=True, exist_ok=True)
            optp_hdr.write_text("/* x */\n", encoding="utf-8")
            args, _, _ = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    str(hs),
                    f"-optP{optp_hdr}",
                    "-outputdir",
                    str(pkg / "build"),
                ],
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            toks = _hs_tokens(args)
            self.assertEqual(len(toks), 1, args)
            self.assertTrue(os.path.isabs(toks[0]), toks)
            self.assertIn(FAKE_HASH, toks[0])


class Fs2PreserveTests(unittest.TestCase):
    """Green: FS2 relative -I SHADOW for exact $out/include must remain."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_stabilize_exact_out_include_rewrites_relative_shadow(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs2-preserve-") as td:
            td_p = Path(td)
            out = td_p / f"{FAKE_HASH}-{ORACLE}"
            inc = out / "include"
            inc.mkdir(parents=True)
            (inc / "hdr.h").write_text("/* tracked */\n", encoding="utf-8")
            cwd = td_p / "pkg"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            roots = m.writable_roots(str(cwd), str(out))
            created: list[str] = []
            new_argv, _copyback, _exec = m.stabilize_out_rooted_includes_and_outdirs(
                ["--make", "M.hs", f"-I{inc}", "-outputdir", str(cwd / "out")],
                str(out),
                str(cwd),
                [str(cwd)],
                roots,
                created,
            )
            i_flags = []
            i = 0
            while i < len(new_argv):
                a = new_argv[i]
                if a == "-I" and i + 1 < len(new_argv):
                    i_flags.append(new_argv[i + 1])
                    i += 2
                    continue
                if a.startswith("-I") and len(a) > 2:
                    i_flags.append(a[2:])
                i += 1
            self.assertTrue(i_flags, new_argv)
            self.assertTrue(
                all(FAKE_HASH not in p for p in i_flags),
                f"FS2 regress: store hash in -I {i_flags}",
            )
            self.assertTrue(
                any(".p-det-optp-out-stable" in p or not os.path.isabs(p) for p in i_flags),
                i_flags,
            )


class Fs1CabalBoundaryCharacterizationTests(unittest.TestCase):
    """Green: Cabal/find-module boundary facts FS1 must not break (013/016 P0)."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_bare_filename_without_slash_stays_relative(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs1-bare-") as td:
            pkg = Path(td)
            (pkg / "PathSens.hs").write_text(
                "module PathSens where\n", encoding="utf-8"
            )
            argv = m.absolutize_non_optp_path_args(
                ["--make", "PathSens.hs", "-outputdir", str(pkg / "out")],
                str(pkg),
            )
            toks = _hs_tokens(argv)
            self.assertEqual(toks, ["PathSens.hs"])

    def test_non_out_absolute_hs_stays_absolute(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs1-nonout-") as td:
            td_p = Path(td)
            out = td_p / f"{FAKE_HASH}-{ORACLE}"
            out.mkdir()
            other = td_p / "other" / "Extra.hs"
            other.parent.mkdir(parents=True)
            other.write_text("module Extra where\n", encoding="utf-8")
            pkg = td_p / "pkg"
            pkg.mkdir()
            argv = m.absolutize_non_optp_path_args(
                ["--make", str(other), "-outputdir", str(pkg / "out")],
                str(pkg),
            )
            toks = _hs_tokens(argv)
            self.assertEqual(len(toks), 1)
            self.assertTrue(os.path.isabs(toks[0]))
            self.assertEqual(Path(toks[0]).resolve(), other.resolve())
            self.assertNotIn(FAKE_HASH, toks[0])

    def test_relative_with_separators_absolutized_today(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs1-relsep-") as td:
            pkg = Path(td)
            lib = pkg / "lib"
            lib.mkdir()
            hs = lib / "PathSens.hs"
            hs.write_text("module PathSens where\n", encoding="utf-8")
            argv = m.absolutize_non_optp_path_args(
                ["--make", "lib/PathSens.hs", "-outputdir", str(pkg / "out")],
                str(pkg),
            )
            toks = _hs_tokens(argv)
            self.assertEqual(len(toks), 1)
            self.assertTrue(os.path.isabs(toks[0]))
            self.assertEqual(Path(toks[0]).resolve(), hs.resolve())

    def test_find_module_needs_import_path_when_cwd_is_package_root(self) -> None:
        """Document Cabal risk: relative basename alone is not enough if file is under lib/."""
        with tempfile.TemporaryDirectory(prefix="fs1-find-") as td:
            pkg = Path(td)
            lib = pkg / "lib"
            lib.mkdir()
            (lib / "PathSens.hs").write_text(
                "module PathSens where\nx=1\n", encoding="utf-8"
            )
            # No PathSens.hs at package root — bare relative would not find it.
            self.assertFalse((pkg / "PathSens.hs").is_file())
            self.assertTrue((lib / "PathSens.hs").is_file())
            # Import-path covering lib is the Cabal-shaped resolution.
            self.assertTrue((pkg / "lib").is_dir())


class Fs1DesiredArgvFailingFirstTests(unittest.TestCase):
    """Red until FS1 implement: source argv stabilized after dual absolutize."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def _transform_abs_out_hs(self):
        m = self.optp
        td = tempfile.TemporaryDirectory(prefix="fs1-want-")
        out, pkg, hs = _setup_out_rooted_hs(Path(td.name))
        optp_hdr = Path(out) / "include" / "x.h"
        optp_hdr.parent.mkdir(parents=True, exist_ok=True)
        optp_hdr.write_text("/* x */\n", encoding="utf-8")
        args, source_dirs, exec_cwd = m.ghc_argv_after_transform(
            [
                "--make",
                "-O",
                str(hs),
                f"-optP{optp_hdr}",
                "-outputdir",
                str(pkg / "build"),
            ],
            out,
            str(pkg),
            had_response_file=False,
            created=[],
            inject_object_determinism=True,
        )
        return td, out, pkg, hs, args, source_dirs, exec_cwd

    @unittest.expectedFailure
    def test_out_rooted_hs_argv_is_relative_or_stable_prefix(self) -> None:
        td, out, pkg, hs, args, _sdirs, exec_cwd = self._transform_abs_out_hs()
        try:
            toks = _hs_tokens(args)
            self.assertEqual(len(toks), 1, args)
            tok = toks[0]
            # Desired: relative PathSens.hs (option a) OR abs path without
            # realization out hash / under shared stable prefix (option b).
            if os.path.isabs(tok):
                self.assertNotIn(
                    FAKE_HASH,
                    tok,
                    "FS1 unmet: absolute source argv still embeds realization $out hash",
                )
            else:
                self.assertEqual(Path(tok).name, "PathSens.hs")
                # Relative treatment typically pairs with module-dir cwd.
                if exec_cwd is not None:
                    self.assertTrue(
                        (Path(exec_cwd) / tok).is_file()
                        or (Path(exec_cwd) / "lib" / Path(tok).name).is_file()
                        or Path(tok).name == "PathSens.hs"
                    )
        finally:
            td.cleanup()

    @unittest.expectedFailure
    def test_relative_source_survives_second_absolutize(self) -> None:
        """If argv enters as relative with separators under $out layout, must not
        be re-absolutized into distinct realization-$out paths at finalize."""
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs1-surv-") as td:
            out, pkg, hs = _setup_out_rooted_hs(Path(td))
            # Place a cwd-relative path with separators pointing at out-rooted file
            # via symlink from pkg/lib -> out/lib so Cabal-like relative form exists.
            lib_link = pkg / "lib"
            lib_link.symlink_to(Path(out) / "lib")
            rel = "lib/PathSens.hs"
            self.assertTrue((pkg / rel).is_file())
            optp_hdr = Path(out) / "include" / "x.h"
            optp_hdr.parent.mkdir(parents=True, exist_ok=True)
            optp_hdr.write_text("/* x */\n", encoding="utf-8")
            args, _, _ = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    rel,
                    f"-optP{optp_hdr}",
                    "-outputdir",
                    str(pkg / "build"),
                ],
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            toks = _hs_tokens(args)
            self.assertEqual(len(toks), 1, args)
            tok = toks[0]
            # Desired: still relative (or stable-prefix without out hash).
            if os.path.isabs(tok):
                self.assertNotIn(FAKE_HASH, tok)
            else:
                self.assertFalse(os.path.isabs(tok))


if __name__ == "__main__":
    unittest.main()
