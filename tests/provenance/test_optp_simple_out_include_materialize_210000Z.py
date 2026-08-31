#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first / positive / boundary tests for simple ``$out/include`` materialize.

210000Z F2: ``stabilize_out_rooted_includes_and_outdirs`` rewrote
``-I$out/include`` to relative SHADOW without copying headers, so CPP could not
record the relative UsageFile until a fixture-side materialize. Minimal fix:
materialize the exact ``include`` suffix class via existing
``materialize_include_tree`` (no broad ``**/include``, no new remap).
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
PARENT = "f8516e9"  # 210000Z package tip before simple-include materialize
SHADOW = ".p-det-optp-out-stable"
BASE_GHC = Path(
    "/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14"
)
GHC = BASE_GHC / "bin" / "ghc"
HDR_BODY = "/* tracked */\n#define FIXTURE_MARK 1\n"
SRC_BODY = (
    "{-# LANGUAGE CPP #-}\nmodule M where\n#include \"hdr.h\"\n"
    "x :: Int\nx = FIXTURE_MARK\n"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path = HELPER):
    spec = importlib.util.spec_from_file_location("optp_simple_inc_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_parent(tmp: Path) -> object:
    proc = subprocess.run(
        ["git", "show", f"{PARENT}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    dest = tmp / "optp_out_stable_parent.py"
    dest.write_bytes(proc.stdout)
    return _load(dest)


def _stabilize(mod, argv: list[str], out: str, cwd: str):
    roots = mod.writable_roots(cwd, out)
    created: list[str] = []
    new_argv, copyback, exec_cwd = mod.stabilize_out_rooted_includes_and_outdirs(
        argv, out, cwd, [cwd], roots, created
    )
    return new_argv, created, copyback, exec_cwd


def _i_flags(argv: list[str]) -> list[str]:
    out: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-I" and i + 1 < len(argv):
            out.append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-I") and len(a) > 2:
            out.append(a[2:])
            i += 1
            continue
        i += 1
    return out


def _setup_simple_include(td: Path) -> tuple[Path, Path, Path]:
    out = td / "out"
    cwd = out  # Cabal-like: cwd under $out
    inc = out / "include"
    inc.mkdir(parents=True)
    (inc / "hdr.h").write_text(HDR_BODY, encoding="utf-8")
    src = out / "src"
    src.mkdir(parents=True)
    (src / "M.hs").write_text(SRC_BODY, encoding="utf-8")
    return out, cwd, inc


class SimpleOutIncludeMaterialize210000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_parent_rewrites_simple_include_but_leaves_shadow_empty(self) -> None:
        """Failing-first characterization on pre-fix helper (PARENT)."""
        with tempfile.TemporaryDirectory(prefix="simple-inc-parent-") as td0:
            td = Path(td0)
            parent = _load_parent(td)
            out, cwd, inc = _setup_simple_include(td / "tree")
            argv = [
                "-c",
                "src/M.hs",
                "-cpp",
                "-I" + str(inc),
                "-hidir",
                str(out / "build"),
                "-odir",
                str(out / "build"),
            ]
            new, _created, _, _ = _stabilize(parent, argv, str(out), str(cwd))
            rels = _i_flags(new)
            self.assertTrue(
                any(r == f"{SHADOW}/include" or r.endswith(f"/{SHADOW}/include") for r in rels),
                rels,
            )
            shadow = cwd / SHADOW / "include"
            self.assertTrue(shadow.is_dir(), "parent creates empty shadow include dir")
            self.assertFalse(
                (shadow / "hdr.h").exists(),
                "parent must leave simple include unmaterialized (210000Z F2)",
            )

    def test_live_simple_include_materializes_exact_header_bytes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="simple-inc-live-") as td0:
            td = Path(td0)
            out, cwd, inc = _setup_simple_include(td)
            argv = [
                "-c",
                "src/M.hs",
                "-cpp",
                "-I" + str(inc),
                "-hidir",
                str(out / "build"),
                "-odir",
                str(out / "build"),
            ]
            new, created, _, _ = _stabilize(self.mod, argv, str(out), str(cwd))
            rels = _i_flags(new)
            self.assertIn(f"{SHADOW}/include", rels)
            shadow = cwd / SHADOW / "include"
            self.assertTrue((shadow / "hdr.h").is_file())
            self.assertEqual((shadow / "hdr.h").read_bytes(), (inc / "hdr.h").read_bytes())
            self.assertTrue(any(str(shadow / "hdr.h") == c or c.endswith("/hdr.h") for c in created))

    def test_non_out_rooted_include_unchanged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="simple-inc-nonout-") as td0:
            td = Path(td0)
            out, cwd, _ = _setup_simple_include(td / "outtree")
            foreign = td / "pkgdb" / "include"
            foreign.mkdir(parents=True)
            (foreign / "pkg.h").write_text("/* pkg */\n", encoding="utf-8")
            argv = [
                "-c",
                "src/M.hs",
                "-I" + str(foreign),
                "-I" + str(out / "include"),
                "-hidir",
                str(out / "build"),
            ]
            new, _, _, _ = _stabilize(self.mod, argv, str(out), str(cwd))
            rels = _i_flags(new)
            self.assertIn(str(foreign), rels)
            self.assertFalse((foreign / "hdr.h").exists())
            self.assertTrue((cwd / SHADOW / "include" / "hdr.h").is_file())

    def test_package_db_absolute_include_outside_out_unchanged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="simple-inc-pkgdb-") as td0:
            td = Path(td0)
            out = td / "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-out"
            cwd = out
            cwd.mkdir(parents=True)
            pkg_inc = (
                td
                / "store"
                / "hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc"
                / "lib"
                / "include"
            )
            pkg_inc.mkdir(parents=True)
            (pkg_inc / "ghcversion.h").write_text("/* ghc */\n", encoding="utf-8")
            # No $out -I/outdir targets: stabilize is a no-op for package-db -I.
            argv = ["-c", "M.hs", "-I" + str(pkg_inc)]
            new, created, _, _ = _stabilize(self.mod, argv, str(out), str(cwd))
            self.assertEqual(new, argv)
            self.assertEqual(_i_flags(new), [str(pkg_inc)])
            self.assertEqual(created, [])
            self.assertFalse((cwd / SHADOW).exists())
            self.assertTrue((pkg_inc / "ghcversion.h").is_file())

    def test_broad_custom_include_suffix_still_unmaterialized(self) -> None:
        """Preserve Rev44 bound: not every ``**/include`` under $out."""
        with tempfile.TemporaryDirectory(prefix="simple-inc-broad-") as td0:
            td = Path(td0)
            out = td / "out"
            cwd = out
            custom = out / "foo" / "include"
            custom.mkdir(parents=True)
            (custom / "extra.h").write_text("/* extra */\n", encoding="utf-8")
            argv = ["-c", "M.hs", "-I" + str(custom), "-hidir", str(out / "build")]
            new, _, _, _ = _stabilize(self.mod, argv, str(out), str(cwd))
            self.assertIn(f"{SHADOW}/foo/include", _i_flags(new))
            self.assertTrue((cwd / SHADOW / "foo" / "include").is_dir())
            self.assertFalse(
                (cwd / SHADOW / "foo" / "include" / "extra.h").exists(),
                "must not broaden to foo/include",
            )

    def test_out_build_non_include_does_not_copy_hi(self) -> None:
        with tempfile.TemporaryDirectory(prefix="simple-inc-build-") as td0:
            td = Path(td0)
            out = td / "out"
            cwd = out
            build = out / "pkg" / "build"
            build.mkdir(parents=True)
            (build / "X.hi").write_bytes(b"fake-hi")
            (build / "X.o").write_bytes(b"fake-o")
            argv = ["-c", "M.hs", "-I" + str(build), "-hidir", str(build)]
            new, _, _, _ = _stabilize(self.mod, argv, str(out), str(cwd))
            # -I and -hidir share suffix; shadow exists but objects not copied by include_dir
            shadow_build = cwd / SHADOW / "pkg" / "build"
            self.assertTrue(shadow_build.is_dir() or any(SHADOW in x for x in _i_flags(new)))
            self.assertFalse((shadow_build / "X.hi").exists())
            self.assertFalse((shadow_build / "X.o").exists())

    def test_build_include_still_materializes(self) -> None:
        """Existing Rev43 class remains covered."""
        with tempfile.TemporaryDirectory(prefix="simple-inc-buildinc-") as td0:
            td = Path(td0)
            out = td / "out"
            cwd = out
            inc = out / "stage2" / "build" / "host" / "pkg" / "build" / "include"
            inc.mkdir(parents=True)
            (inc / "Cfg.h").write_text("/* cfg */\n", encoding="utf-8")
            argv = ["-c", "M.hs", "-I" + str(inc), "-hidir", str(out / "build")]
            new, _, _, _ = _stabilize(self.mod, argv, str(out), str(cwd))
            self.assertTrue(
                (cwd / SHADOW / "stage2/build/host/pkg/build/include" / "Cfg.h").is_file()
            )
            self.assertTrue(any("build/include" in r for r in _i_flags(new)))

    def test_two_roots_optp_stabilize_root_independent_hi(self) -> None:
        if not GHC.is_file():
            raise unittest.SkipTest("baseline oracle GHC absent")
        tok_a = "a" * 32
        tok_b = "b" * 32
        with tempfile.TemporaryDirectory(prefix="simple-inc-hi-", dir="/tmp") as td0:
            td = Path(td0)
            his: list[Path] = []
            for tok in (tok_a, tok_b):
                out = td / f"{tok}-out"
                cwd = out
                inc = out / "include"
                src = out / "src"
                build = out / "build"
                for d in (inc, src, build):
                    d.mkdir(parents=True)
                (inc / "hdr.h").write_text(HDR_BODY, encoding="utf-8")
                (src / "M.hs").write_text(SRC_BODY, encoding="utf-8")
                argv = [
                    "-c",
                    "src/M.hs",
                    "-cpp",
                    "-I" + str(inc),
                    "-hidir",
                    str(build),
                    "-odir",
                    str(build),
                ]
                new, _, _, _ = _stabilize(self.mod, argv, str(out), str(cwd))
                # Production path: no fixture-side header copy
                self.assertTrue((cwd / SHADOW / "include" / "hdr.h").is_file())
                cmd = [str(GHC), "-O0"] + new
                r = subprocess.run(cmd, cwd=str(cwd), capture_output=True, text=True)
                self.assertEqual(r.returncode, 0, r.stderr[-1000:])
                hi = build / "M.hi"
                # hidir may have been rewritten into shadow
                if not hi.is_file():
                    for cand in (cwd / SHADOW).rglob("M.hi"):
                        hi = cand
                        break
                self.assertTrue(hi.is_file(), "expected M.hi")
                data = hi.read_bytes()
                self.assertEqual(data.count(tok.encode()), 0)
                self.assertIn(b"hdr.h", data)
                his.append(hi)
            self.assertEqual(_sha256(his[0]), _sha256(his[1]))
            show = subprocess.run(
                [str(GHC), "--show-iface", str(his[0])],
                capture_output=True,
                text=True,
                check=True,
            ).stdout
            self.assertIn(f'addDependentFile "{SHADOW}/include/hdr.h"', show)


if __name__ == "__main__":
    unittest.main()
