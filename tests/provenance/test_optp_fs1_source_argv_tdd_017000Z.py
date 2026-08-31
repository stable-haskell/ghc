#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""FS1 TDD blocker closure (017000Z) + post-fix dual-absolutize greens.

Completes 016000Z blockers. Parent = 46397aa (pre-FS1) retained for
failing-first. After 018000Z option-(a): HEAD FS1 gap tests are ordinary green.
Option (b) stable abs prefix remains alternate / not applied.
"""
from __future__ import annotations

import importlib.util
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPTP = ROOT / "nix/optp_out_stable.py"
# Pre-FS1 production tip used as failing-first parent.
PARENT = "46397aa"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-09-01T017000Z-0020-rev49-c3-fs1-source-argv-tdd-blocker-closure"
)
REVIEW_016 = (
    ROOT
    / "oracle/0001/evidence/2026-09-01T016000Z-0020-rev49-c3-fs1-source-argv-tdd-implement-review"
)
FAKE_HASH = "6i4sqadhsr8vp0w68kw8asaxqbmrw863"
ORACLE = "ghc-jvm-native-oracle-9.14"
GHC = Path(
    "/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14/bin/ghc"
)


def load_optp(path: Path = OPTP):
    spec = importlib.util.spec_from_file_location(
        "optp_fs1_017_" + path.stem.replace(".", "_"), path
    )
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def load_parent(tmp: Path):
    proc = subprocess.run(
        ["git", "show", f"{PARENT}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    dest = tmp / "optp_out_stable_parent.py"
    dest.write_bytes(proc.stdout)
    return load_optp(dest)


def hs_tokens(argv: list[str]) -> list[str]:
    return [
        a
        for a in argv
        if (not a.startswith("-"))
        and (a.endswith(".hs") or a.endswith(".lhs") or a.endswith(".hsig"))
    ]


def fs1_contract_ok(tok: str, out_hash: str = FAKE_HASH) -> bool:
    """FS1 success predicate: relative source OR abs without realization hash."""
    if os.path.isabs(tok):
        return out_hash not in tok
    return Path(tok).suffix in {".hs", ".lhs", ".hsig"}


def setup_out_rooted(td: Path) -> tuple[str, Path, Path, Path]:
    out = td / f"{FAKE_HASH}-{ORACLE}"
    lib = out / "lib"
    lib.mkdir(parents=True)
    hs = lib / "PathSens.hs"
    hs.write_text("module PathSens where\nx :: Int\nx = 1\n", encoding="utf-8")
    pkg = td / "pkg"
    pkg.mkdir()
    (pkg / "build").mkdir()
    (pkg / "package.conf.d").mkdir()
    optp_hdr = out / "include" / "x.h"
    optp_hdr.parent.mkdir(parents=True, exist_ok=True)
    optp_hdr.write_text("/* x */\n", encoding="utf-8")
    return str(out), pkg, hs, optp_hdr


def base_argv(hs: Path, optp_hdr: Path, pkg: Path, *, with_i: bool = True) -> list[str]:
    argv = [
        "--make",
        "-O",
        str(hs),
        f"-optP{optp_hdr}",
        "-package-db",
        str(pkg / "package.conf.d"),
        "-outputdir",
        str(pkg / "build"),
    ]
    if with_i:
        argv.insert(3, f"-i{hs.parent}")
    return argv


def probe_dual_absolutize(mod, out: str, pkg: Path, hs: Path, optp_hdr: Path):
    """Return (after_transform_toks, after_second_absolutize_toks, after_full_toks, meta)."""
    argv0 = base_argv(hs, optp_hdr, pkg)
    tr = mod.transform(argv0, out, str(pkg))
    toks_t = hs_tokens(tr.argv)
    # Explicit second site: ghc_argv_after_transform re-absolutizes when shadow_exec.
    argv_mid = list(tr.argv)
    shadow_exec = tr.exec_cwd is not None or (
        tr.source_dirs
        and os.path.realpath(tr.source_dirs[0]) != os.path.realpath(str(pkg))
    )
    if shadow_exec or True:
        # Always apply second absolutize to match production finalize risk for
        # absolute-$out inputs that survive transform (016 dual-site requirement).
        argv_mid = mod.absolutize_non_optp_path_args(argv_mid, str(pkg))
    toks_2 = hs_tokens(argv_mid)
    full, sdirs, ec = mod.ghc_argv_after_transform(
        argv0,
        out,
        str(pkg),
        had_response_file=False,
        created=[],
        inject_object_determinism=True,
    )
    toks_f = hs_tokens(full)
    meta = {
        "shadow_exec_transform": bool(
            tr.exec_cwd is not None
            or (
                tr.source_dirs
                and os.path.realpath(tr.source_dirs[0]) != os.path.realpath(str(pkg))
            )
        ),
        "exec_cwd_full": ec,
        "source_dirs_n": len(sdirs or []),
        "package_db_preserved": any(
            a == "-package-db" or a.startswith("-package-db") for a in full
        ),
    }
    return toks_t, toks_2, toks_f, meta, full


class Fs1017BindingTests(unittest.TestCase):
    def test_016_still_rejects_implementation(self) -> None:
        r = json.loads((REVIEW_016 / "review.json").read_text(encoding="utf-8"))
        self.assertFalse(r["implementation_permitted"])
        self.assertFalse(r["fix_permitted"])
        self.assertIn("cabal-find-module-uncharacterized", [p["id"] for p in r["p0"]])

    def test_015_design_chooses_option_a_minimal(self) -> None:
        # 017 updates design record; binding checked via evidence package.
        d017 = EV / "design.json"
        self.assertTrue(d017.is_file())
        d = json.loads(d017.read_text(encoding="utf-8"))
        self.assertEqual(d["preferred_option"], "a_relative_basename_exec_cwd_module_dir")
        self.assertFalse(d["implementation_permitted"])


class Fs1ParentFailingFirstDualAbsolutizeTests(unittest.TestCase):
    """Green failing-first: parent helper FAILS FS1; HEAD post-fix satisfies."""

    def test_parent_fails_fs1_after_transform_and_second_absolutize(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-parent-") as td0:
            td = Path(td0)
            parent = load_parent(td)
            out, pkg, hs, optp = setup_out_rooted(td / "tree")
            toks_t, toks_2, toks_f, meta, full = probe_dual_absolutize(
                parent, out, pkg, hs, optp
            )
            self.assertEqual(len(toks_t), 1, toks_t)
            self.assertEqual(len(toks_2), 1, toks_2)
            self.assertEqual(len(toks_f), 1, toks_f)
            # Parent red at every dual-absolutize checkpoint.
            self.assertFalse(
                fs1_contract_ok(toks_t[0]),
                f"parent unexpectedly satisfies FS1 after transform: {toks_t[0]}",
            )
            self.assertFalse(
                fs1_contract_ok(toks_2[0]),
                f"parent unexpectedly satisfies FS1 after 2nd absolutize: {toks_2[0]}",
            )
            self.assertFalse(
                fs1_contract_ok(toks_f[0]),
                f"parent unexpectedly satisfies FS1 after ghc_argv_after_transform: {toks_f[0]}",
            )
            self.assertIn(FAKE_HASH, toks_t[0])
            self.assertIn(FAKE_HASH, toks_2[0])
            self.assertIn(FAKE_HASH, toks_f[0])
            self.assertTrue(meta["package_db_preserved"], full)

    def test_head_satisfies_fs1_while_parent_fails(self) -> None:
        """Post-fix HEAD meets FS1; recorded parent tip remains red."""
        with tempfile.TemporaryDirectory(prefix="fs1-017-head-") as td0:
            td = Path(td0)
            head = load_optp()
            parent = load_parent(td)
            out, pkg, hs, optp = setup_out_rooted(td / "tree")
            _t, _2, toks_head, meta, full = probe_dual_absolutize(
                head, out, pkg, hs, optp
            )
            _pt, _p2, toks_parent, _pm, _pf = probe_dual_absolutize(
                parent, out, pkg, hs, optp
            )
            self.assertTrue(fs1_contract_ok(toks_head[0]), toks_head[0])
            self.assertFalse(fs1_contract_ok(toks_parent[0]), toks_parent[0])
            self.assertTrue(meta["package_db_preserved"], full)
            self.assertIsNotNone(meta["exec_cwd_full"])
            self.assertEqual(
                os.path.realpath(meta["exec_cwd_full"]),
                os.path.realpath(str(hs.parent)),
            )


class Fs1DualAbsolutizeSiteIsolationTests(unittest.TestCase):
    """Post-fix dual-site survival: both sites yield basename without $out hash."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_site_transform_yields_basename_without_out_hash(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-s1-") as td0:
            out, pkg, hs, optp = setup_out_rooted(Path(td0))
            tr = self.optp.transform(base_argv(hs, optp, pkg), out, str(pkg))
            toks = hs_tokens(tr.argv)
            self.assertEqual(len(toks), 1)
            self.assertEqual(toks[0], "PathSens.hs")
            self.assertNotIn(FAKE_HASH, toks[0])
            self.assertEqual(
                os.path.realpath(tr.exec_cwd or ""),
                os.path.realpath(str(hs.parent)),
            )

    def test_site_ghc_argv_after_transform_survives_second_absolutize(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-s2-") as td0:
            out, pkg, hs, optp = setup_out_rooted(Path(td0))
            args, _, ec = self.optp.ghc_argv_after_transform(
                base_argv(hs, optp, pkg),
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            toks = hs_tokens(args)
            self.assertEqual(len(toks), 1)
            self.assertEqual(toks[0], "PathSens.hs")
            self.assertNotIn(FAKE_HASH, toks[0])
            self.assertEqual(os.path.realpath(ec or ""), os.path.realpath(str(hs.parent)))

    def test_relative_with_separators_full_path_gets_option_a(self) -> None:
        """Adjacent: relative lib/PathSens.hs under out layout → basename via full path."""
        with tempfile.TemporaryDirectory(prefix="fs1-017-relsepp-") as td0:
            out, pkg, hs, optp = setup_out_rooted(Path(td0))
            (pkg / "lib").symlink_to(Path(out) / "lib")
            rel = "lib/PathSens.hs"
            argv = [
                "--make",
                "-O",
                rel,
                f"-optP{optp}",
                "-outputdir",
                str(pkg / "build"),
            ]
            # absolutize alone still produces abs $out (helper characterization).
            a1 = self.optp.absolutize_non_optp_path_args(argv, str(pkg))
            self.assertTrue(os.path.isabs(hs_tokens(a1)[0]))
            self.assertIn(FAKE_HASH, hs_tokens(a1)[0])
            # Full transform+finalize applies FS1 option (a).
            args, _, ec = self.optp.ghc_argv_after_transform(
                argv,
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            toks = hs_tokens(args)
            self.assertEqual(toks, ["PathSens.hs"])
            self.assertEqual(os.path.realpath(ec or ""), os.path.realpath(str(hs.parent)))


class Fs1CabalFindModuleInvariantTests(unittest.TestCase):
    """Positive / negative / boundary Cabal find-module invariants (real GHC)."""

    @unittest.skipUnless(GHC.is_file(), "oracle ghc absent")
    def test_positive_module_name_with_ilib_finds_lib(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-pos-") as td0:
            pkg = Path(td0) / "pkg"
            lib = pkg / "lib"
            lib.mkdir(parents=True)
            (lib / "PathSens.hs").write_text(
                "module PathSens where\nx=1::Int\n", encoding="utf-8"
            )
            outdir = Path(td0) / "out"
            outdir.mkdir()
            proc = subprocess.run(
                [
                    str(GHC),
                    "--make",
                    "-ilib",
                    "-hidir",
                    str(outdir),
                    "-odir",
                    str(outdir),
                    "PathSens",
                ],
                cwd=pkg,
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue((outdir / "PathSens.hi").is_file())

    @unittest.skipUnless(GHC.is_file(), "oracle ghc absent")
    def test_negative_bare_file_argv_without_i_fails(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-neg-") as td0:
            pkg = Path(td0) / "pkg"
            lib = pkg / "lib"
            lib.mkdir(parents=True)
            (lib / "PathSens.hs").write_text(
                "module PathSens where\nx=1::Int\n", encoding="utf-8"
            )
            outdir = Path(td0) / "out"
            outdir.mkdir()
            proc = subprocess.run(
                [
                    str(GHC),
                    "-c",
                    "-hidir",
                    str(outdir),
                    "-odir",
                    str(outdir),
                    "PathSens.hs",
                ],
                cwd=pkg,
                capture_output=True,
                text=True,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("does not exist", proc.stderr + proc.stdout)

    @unittest.skipUnless(GHC.is_file(), "oracle ghc absent")
    def test_boundary_relative_lib_path_compiles(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-rel-") as td0:
            pkg = Path(td0) / "pkg"
            lib = pkg / "lib"
            lib.mkdir(parents=True)
            (lib / "PathSens.hs").write_text(
                "module PathSens where\nx=1::Int\n", encoding="utf-8"
            )
            outdir = Path(td0) / "out"
            outdir.mkdir()
            proc = subprocess.run(
                [
                    str(GHC),
                    "-c",
                    "-hidir",
                    str(outdir),
                    "-odir",
                    str(outdir),
                    "lib/PathSens.hs",
                ],
                cwd=pkg,
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)

    @unittest.skipUnless(GHC.is_file(), "oracle ghc absent")
    def test_positive_option_a_cwd_module_dir_relative_basename(self) -> None:
        """Preferred FS1 shape: cwd=lib, argv=PathSens.hs (option a)."""
        with tempfile.TemporaryDirectory(prefix="fs1-017-opta-") as td0:
            lib = Path(td0) / "lib"
            lib.mkdir()
            (lib / "PathSens.hs").write_text(
                "module PathSens where\nx=1::Int\n", encoding="utf-8"
            )
            outdir = Path(td0) / "out"
            outdir.mkdir()
            proc = subprocess.run(
                [
                    str(GHC),
                    "-c",
                    "-hidir",
                    str(outdir),
                    "-odir",
                    str(outdir),
                    "PathSens.hs",
                ],
                cwd=lib,
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_evidence_cabal_summary_matches_controls(self) -> None:
        summary = json.loads(
            (EV / "controls/cabal-find-module-summary.json").read_text(encoding="utf-8")
        )
        self.assertTrue(summary["positive_ilib_module_PathSens"]["ok"])
        self.assertTrue(summary["negative_bare_PathSens_hs_no_i"]["ok"])
        self.assertTrue(summary["boundary_relative_lib_PathSens_hs"]["ok"])
        self.assertTrue(summary["positive_option_a_cwd_lib_basename"]["ok"])


class Fs1InvariantPreserveTests(unittest.TestCase):
    """Invariants an FS1 edit must keep green (bare / non-out / package-db / FS2)."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_bare_filename_early_return_preserved(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-bare-") as td0:
            pkg = Path(td0)
            (pkg / "PathSens.hs").write_text("module PathSens where\n", encoding="utf-8")
            argv = self.optp.absolutize_non_optp_path_args(
                ["--make", "PathSens.hs", "-outputdir", str(pkg / "o")],
                str(pkg),
            )
            self.assertEqual(hs_tokens(argv), ["PathSens.hs"])

    def test_non_out_absolute_preserved(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-nonout-") as td0:
            td = Path(td0)
            (td / f"{FAKE_HASH}-{ORACLE}").mkdir()
            other = td / "other" / "Extra.hs"
            other.parent.mkdir(parents=True)
            other.write_text("module Extra where\n", encoding="utf-8")
            pkg = td / "pkg"
            pkg.mkdir()
            argv = self.optp.absolutize_non_optp_path_args(
                ["--make", str(other), "-outputdir", str(pkg / "o")],
                str(pkg),
            )
            tok = hs_tokens(argv)[0]
            self.assertTrue(os.path.isabs(tok))
            self.assertNotIn(FAKE_HASH, tok)

    def test_package_db_flag_survives_full_transform(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-pdb-") as td0:
            out, pkg, hs, optp = setup_out_rooted(Path(td0))
            args, _, _ = self.optp.ghc_argv_after_transform(
                base_argv(hs, optp, pkg),
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            self.assertIn("-package-db", args)
            idx = args.index("-package-db")
            self.assertTrue(args[idx + 1].endswith("package.conf.d") or "package.conf.d" in args[idx + 1])

    def test_fs2_include_still_relative_shadow(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-fs2-") as td0:
            td = Path(td0)
            out = td / f"{FAKE_HASH}-{ORACLE}"
            inc = out / "include"
            inc.mkdir(parents=True)
            (inc / "hdr.h").write_text("/* h */\n", encoding="utf-8")
            cwd = td / "pkg"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            roots = self.optp.writable_roots(str(cwd), str(out))
            created: list[str] = []
            new_argv, _, _ = self.optp.stabilize_out_rooted_includes_and_outdirs(
                ["--make", "M.hs", f"-I{inc}", "-outputdir", str(cwd / "out")],
                str(out),
                str(cwd),
                [str(cwd)],
                roots,
                created,
            )
            i_flags: list[str] = []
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
            self.assertTrue(all(FAKE_HASH not in p for p in i_flags), i_flags)

    def test_fs1_fs2_full_compose_keeps_shadow_relative_i_and_optp(self) -> None:
        """019500Z P0: option-(a) must not destroy FS2 SHADOW -I/-optP on full path."""
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="fs1-017-compose-") as td0:
            out, pkg, hs, optp = setup_out_rooted(Path(td0))
            inc = Path(out) / "include"
            args, _, exec_cwd = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    str(hs),
                    f"-optP{optp}",
                    f"-I{inc}",
                    "-outputdir",
                    str(pkg / "build"),
                ],
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            self.assertEqual(hs_tokens(args), ["PathSens.hs"], args)
            self.assertEqual(
                os.path.realpath(exec_cwd or ""),
                os.path.realpath(str(hs.parent)),
            )
            i_vals = []
            i = 0
            while i < len(args):
                a = args[i]
                if a == "-I" and i + 1 < len(args):
                    i_vals.append(args[i + 1])
                    i += 2
                    continue
                if a.startswith("-I") and len(a) > 2:
                    i_vals.append(a[2:])
                i += 1
            optp_vals = [a[len("-optP") :] for a in args if a.startswith("-optP")]
            self.assertTrue(i_vals, args)
            for v in i_vals:
                self.assertFalse(os.path.isabs(v), v)
                self.assertTrue(
                    v == m.SHADOW_DIRNAME or v.startswith(m.SHADOW_DIRNAME + "/"),
                    v,
                )
                self.assertNotIn(FAKE_HASH, v)
            for v in optp_vals:
                self.assertFalse(os.path.isabs(v), v)
                self.assertTrue(
                    v == m.SHADOW_DIRNAME or v.startswith(m.SHADOW_DIRNAME + "/"),
                    v,
                )
                self.assertNotIn(FAKE_HASH, v)
            # Shadow must resolve from the module exec_cwd (symlink or real).
            shadow = Path(exec_cwd) / m.SHADOW_DIRNAME
            self.assertTrue(shadow.exists(), shadow)


class Fs1ContractPostFixTests(unittest.TestCase):
    """Post-fix: full transform satisfies FS1 contract (aspirational marker removed)."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_full_transform_satisfies_fs1_contract(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fs1-017-asp-") as td0:
            out, pkg, hs, optp = setup_out_rooted(Path(td0))
            _t, _2, toks_f, _meta, _full = probe_dual_absolutize(
                self.optp, out, pkg, hs, optp
            )
            self.assertTrue(fs1_contract_ok(toks_f[0]), toks_f[0])
            self.assertEqual(toks_f[0], "PathSens.hs")


if __name__ == "__main__":
    unittest.main()
