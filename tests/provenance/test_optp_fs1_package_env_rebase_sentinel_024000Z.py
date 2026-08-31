#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""024000Z: FS1 rebase must preserve GHC -package-env sentinels - / =-.

023000Z harvest review: first realization failed when rebase_relative_path_args
corrupted attached ``-package-env=-`` into ``-package-env/<cwd>/=-``. Absolutize
already preserves these sentinels; ``_rebase_rel_path`` must mirror that.

Parent = ``f79359f`` (pre-sentinel-fix tip). Failing-first proves parent
corrupts; HEAD must preserve. Adjacent: relative env paths still rebase;
non-$out / package-db / FS2 SHADOW / FS1 compose remain covered elsewhere.
"""
from __future__ import annotations

import importlib.util
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPTP = ROOT / "nix/optp_out_stable.py"
PARENT = "f79359f"
FAKE_HASH = "6i4sqadhsr8vp0w68kw8asaxqbmrw863"
ORACLE = "ghc-jvm-native-oracle-9.14"


def load_optp(path: Path = OPTP):
    spec = importlib.util.spec_from_file_location(
        "optp_fs1_pkg_env_" + path.stem.replace(".", "_") + str(id(path)),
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


class ParentFailingFirstRebaseSentinelTests(unittest.TestCase):
    """Green tests asserting parent tip FAILS the sentinel contract."""

    def test_parent_rebase_corrupts_attached_package_env_eq_dash(self) -> None:
        with tempfile.TemporaryDirectory(prefix="pkg-env-parent-") as td0:
            m = load_parent(Path(td0))
            old = str(Path(td0) / "pkg")
            new = str(Path(td0) / "lib")
            Path(old).mkdir()
            Path(new).mkdir()
            out = m.rebase_relative_path_args(
                ["-package-env=-", "--make", "PathSens.hs"],
                old,
                new,
            )
            self.assertNotEqual(
                out[0],
                "-package-env=-",
                "parent expected to corrupt attached -package-env=-",
            )
            self.assertIn("=-", out[0])
            self.assertTrue(
                out[0].startswith("-package-env") and out[0] != "-package-env=-",
                out,
            )

    def test_parent_full_fs1_compose_corrupts_package_env_eq_dash(self) -> None:
        with tempfile.TemporaryDirectory(prefix="pkg-env-parent-fs1-") as td0:
            m = load_parent(Path(td0))
            out, pkg, hs, hdr = setup_out_rooted(Path(td0))
            args, _, _ = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    str(hs),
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
            penv = [a for a in args if a.startswith("-package-env")]
            self.assertEqual(len(penv), 1, args)
            self.assertNotEqual(penv[0], "-package-env=-", penv)
            self.assertTrue(penv[0].endswith("=-") or "/=-" in penv[0], penv)


class RebaseSentinelPostFixTests(unittest.TestCase):
    """Post-fix: sentinels preserved; relative env still rebases."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_rebase_preserves_attached_package_env_eq_dash(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="pkg-env-rebase-") as td0:
            old = str(Path(td0) / "pkg")
            new = str(Path(td0) / "lib")
            Path(old).mkdir()
            Path(new).mkdir()
            out = m.rebase_relative_path_args(
                ["-package-env=-", "--make", "PathSens.hs"],
                old,
                new,
            )
            self.assertEqual(out[0], "-package-env=-", out)

    def test_rebase_preserves_separate_package_env_dash(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="pkg-env-sep-") as td0:
            old = str(Path(td0) / "pkg")
            new = str(Path(td0) / "lib")
            Path(old).mkdir()
            Path(new).mkdir()
            out = m.rebase_relative_path_args(
                ["-package-env", "-", "--make", "PathSens.hs"],
                old,
                new,
            )
            self.assertEqual(out[0:2], ["-package-env", "-"], out)

    def test_rebase_still_retargets_relative_package_env_path(self) -> None:
        """Adjacent positive: ordinary relative env path rebases across cwd change."""
        m = self.optp
        # Use workspace-rooted tmp so macOS /var→/private/var does not skew relpath.
        with tempfile.TemporaryDirectory(
            prefix="pkg-env-rel-", dir=str(ROOT)
        ) as td0:
            td = Path(td0)
            old = td / "pkg"
            new = td / "mod"
            old.mkdir()
            new.mkdir()
            env = old / "env"
            env.write_text("", encoding="utf-8")
            out = m.rebase_relative_path_args(
                ["-package-env", "env", "--make", "X.hs"],
                str(old),
                str(new),
            )
            self.assertEqual(out[0], "-package-env")
            self.assertFalse(os.path.isabs(out[1]), out)
            self.assertNotEqual(out[1], "env")
            self.assertEqual(
                os.path.realpath(os.path.join(str(new), out[1])),
                os.path.realpath(str(env)),
            )

    def test_negative_empty_string_unchanged(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="pkg-env-empty-") as td0:
            old = str(Path(td0) / "a")
            new = str(Path(td0) / "b")
            Path(old).mkdir()
            Path(new).mkdir()
            self.assertEqual(m._rebase_rel_path("", old, new), "")

    def test_full_fs1_compose_preserves_package_env_eq_dash(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="pkg-env-fs1-") as td0:
            out, pkg, hs, hdr = setup_out_rooted(Path(td0))
            args, _, exec_cwd = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    str(hs),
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

    def test_full_fs1_compose_preserves_separate_package_env_dash(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="pkg-env-fs1-sep-") as td0:
            out, pkg, hs, hdr = setup_out_rooted(Path(td0))
            args, _, _ = m.ghc_argv_after_transform(
                [
                    "--make",
                    "-O",
                    str(hs),
                    f"-optP{hdr}",
                    "-package-env",
                    "-",
                    "-outputdir",
                    str(pkg / "build"),
                ],
                out,
                str(pkg),
                had_response_file=False,
                created=[],
                inject_object_determinism=True,
            )
            # Find separate -package-env -
            found = False
            i = 0
            while i < len(args):
                if args[i] == "-package-env" and i + 1 < len(args):
                    self.assertEqual(args[i + 1], "-", args)
                    found = True
                    break
                i += 1
            self.assertTrue(found, args)


class Binding023Tests(unittest.TestCase):
    def test_023_permits_bounded_rebase_sentinel_fix(self) -> None:
        p = (
            ROOT
            / "oracle/0001/evidence/"
            "2026-09-01T023000Z-0020-rev49-c3-fs1-option-a-first-realization-harvest-review"
            / "conclusion.json"
        )
        import json

        d = json.loads(p.read_text(encoding="utf-8"))
        self.assertTrue(d["fix_permitted"])
        self.assertTrue(d["implementation_permitted"])
        self.assertFalse(d["rule14_permitted"])
        self.assertFalse(d["build_permitted"])
        self.assertFalse(d["retry_under_021000Z"])
        self.assertIn("_rebase_rel_path", d["edit_bound"])


if __name__ == "__main__":
    unittest.main()
