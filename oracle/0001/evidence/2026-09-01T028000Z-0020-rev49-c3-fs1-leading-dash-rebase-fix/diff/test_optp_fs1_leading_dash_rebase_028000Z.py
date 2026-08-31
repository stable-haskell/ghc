#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""028000Z: FS1 rebase must preserve leading-dash option payloads (e.g. -include).

027000Z harvest: first realization cleared package-env=- but failed when
``rebase_relative_path_args`` rewrote attached ``-optP-include`` to
``-optP../-include``. Absolutize already preserves ``value.startswith("-")``;
``_rebase_rel_path`` must mirror that while keeping ("-", "=-") explicit.

Parent = ``82da743`` (pre-leading-dash-fix tip). Failing-first proves parent
corrupts; HEAD must preserve. Adjacent: ordinary relative -optP rem still
rebases; abs / sentinel / SHADOW / package-db / FS1+FS2 compose stay green.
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
PARENT = "82da743"
FAKE_HASH = "6i4sqadhsr8vp0w68kw8asaxqbmrw863"
ORACLE = "ghc-jvm-native-oracle-9.14"


def load_optp(path: Path = OPTP):
    spec = importlib.util.spec_from_file_location(
        "optp_fs1_lead_" + path.stem.replace(".", "_") + str(id(path)),
        path,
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


def setup_out_rooted(td: Path) -> tuple[str, Path, Path, Path]:
    out = td / f"{FAKE_HASH}-{ORACLE}"
    lib = out / "lib"
    lib.mkdir(parents=True)
    hs = lib / "PathSens.hs"
    hs.write_text("module PathSens where\nx = 1\n", encoding="utf-8")
    inc = out / "include"
    inc.mkdir(parents=True)
    hdr = inc / "x.h"
    hdr.write_text("/* x */\n", encoding="utf-8")
    pkg = td / "pkg"
    pkg.mkdir()
    (pkg / "build").mkdir()
    return str(out), pkg, hs, hdr


class ParentFailingFirstLeadingDashTests(unittest.TestCase):
    """Green tests asserting parent tip FAILS the leading-dash contract."""

    def test_parent_rebase_corrupts_optp_include_to_dotdot_dash_include(self) -> None:
        with tempfile.TemporaryDirectory(prefix="lead-parent-", dir=str(ROOT)) as td0:
            m = load_parent(Path(td0))
            td = Path(td0)
            old = td / "pkg"
            new = td / "pkg" / "mod"
            old.mkdir()
            new.mkdir()
            out = m.rebase_relative_path_args(
                ["-optP-include", "--make", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], "-optP../-include", out)

    def test_parent_rebase_rel_path_corrupts_bare_dash_include(self) -> None:
        with tempfile.TemporaryDirectory(prefix="lead-parent-bare-", dir=str(ROOT)) as td0:
            m = load_parent(Path(td0))
            td = Path(td0)
            old = td / "pkg"
            new = td / "pkg" / "mod"
            old.mkdir()
            new.mkdir()
            self.assertEqual(
                m._rebase_rel_path("-include", str(old), str(new)),
                "../-include",
            )


class LeadingDashPostFixTests(unittest.TestCase):
    """Post-fix: leading-dash payloads preserved; relatives still rebase."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_rebase_preserves_attached_optp_include(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-optp-", dir=str(ROOT)) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "pkg" / "mod"
            old.mkdir()
            new.mkdir()
            out = m.rebase_relative_path_args(
                ["-optP-include", "--make", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], "-optP-include", out)

    def test_rebase_rel_path_preserves_leading_dash_payload(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-bare-", dir=str(ROOT)) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "pkg" / "mod"
            old.mkdir()
            new.mkdir()
            self.assertEqual(m._rebase_rel_path("-include", str(old), str(new)), "-include")
            self.assertEqual(m._rebase_rel_path("-DFOO", str(old), str(new)), "-DFOO")

    def test_explicit_sentinels_dash_and_eq_dash_still_preserved(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-sent-", dir=str(ROOT)) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "lib"
            old.mkdir()
            new.mkdir()
            self.assertEqual(m._rebase_rel_path("-", str(old), str(new)), "-")
            self.assertEqual(m._rebase_rel_path("=-", str(old), str(new)), "=-")
            out = m.rebase_relative_path_args(
                ["-package-env=-", "-package-env", "-", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], "-package-env=-", out)
            self.assertEqual(out[1:3], ["-package-env", "-"], out)

    def test_adjacent_relative_optp_rem_still_rebases(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-rel-", dir=str(ROOT)) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "pkg" / "mod"
            old.mkdir()
            new.mkdir()
            hdr = old / "hdr.h"
            hdr.write_text("/* h */\n", encoding="utf-8")
            out = m.rebase_relative_path_args(
                ["-optPhdr.h", "--make", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], "-optP../hdr.h", out)
            self.assertEqual(
                os.path.realpath(os.path.join(str(new), out[0][len("-optP") :])),
                os.path.realpath(str(hdr)),
            )

    def test_absolute_path_unchanged(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-abs-", dir=str(ROOT)) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "lib"
            old.mkdir()
            new.mkdir()
            abs_h = str(td / "abs.h")
            Path(abs_h).write_text("/* a */\n", encoding="utf-8")
            self.assertEqual(m._rebase_rel_path(abs_h, str(old), str(new)), abs_h)
            out = m.rebase_relative_path_args(
                [f"-optP{abs_h}", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], f"-optP{abs_h}", out)

    def test_shadow_relative_unchanged(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-sh-", dir=str(ROOT)) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "lib"
            old.mkdir()
            new.mkdir()
            shadow = m.SHADOW_DIRNAME
            self.assertEqual(m._rebase_rel_path(shadow, str(old), str(new)), shadow)
            nested = shadow + "/x.h"
            self.assertEqual(m._rebase_rel_path(nested, str(old), str(new)), nested)
            out = m.rebase_relative_path_args(
                [f"-I{shadow}", f"-optP{nested}", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], f"-I{shadow}", out)
            self.assertEqual(out[1], f"-optP{nested}", out)

    def test_package_db_relative_still_rebases(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-pdb-", dir=str(ROOT)) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "pkg" / "mod"
            old.mkdir()
            new.mkdir()
            db = old / "package.conf.d"
            db.mkdir()
            out = m.rebase_relative_path_args(
                ["-package-db", "package.conf.d", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], "-package-db")
            self.assertEqual(out[1], "../package.conf.d", out)

    def test_full_fs1_compose_preserves_optp_include_with_out_rooted_hs(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-fs1-", dir=str(ROOT)) as td0:
            out, pkg, hs, hdr = setup_out_rooted(Path(td0))
            args, _, exec_cwd = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    str(hs),
                    "-optP-include",
                    f"-optP{hdr}",
                    "-package-env=-",
                    "-outputdir",
                    str(pkg / "build"),
                ],
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            optps = [a for a in args if a.startswith("-optP")]
            self.assertIn("-optP-include", optps, args)
            self.assertFalse(any("*/-include" in a or "../-include" in a for a in optps), optps)
            penv = [a for a in args if a.startswith("-package-env")]
            self.assertEqual(penv, ["-package-env=-"], args)
            hs_tok = [
                a
                for a in args
                if (not a.startswith("-"))
                and (a.endswith(".hs") or a.endswith(".lhs") or a.endswith(".hsig"))
            ]
            self.assertEqual(hs_tok, ["PathSens.hs"], args)
            self.assertEqual(
                os.path.realpath(exec_cwd or ""),
                os.path.realpath(str(hs.parent)),
            )

    def test_fs1_fs2_compose_keeps_shadow_and_leading_dash(self) -> None:
        """FS2 SHADOW -I/-optP survive FS1 cwd switch; -optP-include untouched."""
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="lead-compose-", dir=str(ROOT)) as td0:
            out, pkg, hs, hdr = setup_out_rooted(Path(td0))
            args, _, exec_cwd = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    str(hs),
                    f"-I{out}/include",
                    f"-optP{hdr}",
                    "-optP-include",
                    "-outputdir",
                    str(pkg / "build"),
                ],
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            shadow = m.SHADOW_DIRNAME
            i_vals = [a[2:] for a in args if a.startswith("-I") and len(a) > 2]
            self.assertTrue(
                any(v == shadow or v.startswith(shadow + "/") for v in i_vals),
                args,
            )
            self.assertIn("-optP-include", args, args)
            self.assertFalse(any("../-include" in a for a in args), args)
            shadow_link = Path(exec_cwd or "") / shadow
            self.assertTrue(shadow_link.exists() or shadow_link.is_symlink(), shadow_link)


class Binding027Tests(unittest.TestCase):
    def test_027_permits_bounded_leading_dash_fix(self) -> None:
        p = (
            ROOT
            / "oracle/0001/evidence/"
            "2026-09-01T027000Z-0020-rev49-c3-fs1-package-env-sentinel-first-realization-harvest-review"
            / "conclusion.json"
        )
        d = json.loads(p.read_text(encoding="utf-8"))
        self.assertTrue(d["fix_permitted"])
        self.assertTrue(d["implementation_permitted"])
        self.assertFalse(d["rule14_permitted"])
        self.assertFalse(d["build_permitted"])
        self.assertFalse(d["retry_under_025000Z"])
        self.assertIn("startswith('-')", d["edit_bound"])


if __name__ == "__main__":
    unittest.main()
