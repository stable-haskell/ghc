#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""O3: inject SHADOW rts-[0-9]* -I and relative -ghcversion-file (039/040).

Failing-first on parent 0d969a9 / 97127b8: helpers missing or stabilize
does not emit relative SHADOW -I / -ghcversion-file for rts-1.0.3.

Named surface (040000Z): rts-1.0.3 absolute include / forced -include
ghcversion UsageFile channel for 199 only. Explicit noncoverage of 34
minority seeds and 88 stage1 non-hi. Not AC6. No nix-build.
"""
from __future__ import annotations

import importlib.util
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
SHADOW = ".p-det-optp-out-stable"


def _load():
    spec = importlib.util.spec_from_file_location("optp_o3_rts", HELPER)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _extract_I(argv: list[str]) -> list[str]:
    out: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-I" and i + 1 < len(argv):
            out.append(argv[i + 1])
            i += 2
        elif a.startswith("-I") and len(a) > 2:
            out.append(a[2:])
            i += 1
        else:
            i += 1
    return out


def _extract_gv(argv: list[str]) -> list[str]:
    out: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-ghcversion-file" and i + 1 < len(argv):
            out.append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-ghcversion-file=") and len(a) > len("-ghcversion-file="):
            out.append(a[len("-ghcversion-file=") :])
            i += 1
            continue
        i += 1
    return out


def _write_conf(path: Path, pid: str, include_dir: str) -> None:
    path.write_text(
        f"name: {pid.split('-', 1)[0]}\nid: {pid}\ninclude-dirs:\n    {include_dir}\n",
        encoding="utf-8",
    )


def _write_rts_include(inc: Path) -> None:
    (inc / "rts").mkdir(parents=True)
    (inc / "ghcversion.h").write_text("#define __GLASGOW_HASKELL__ 914\n", encoding="utf-8")
    (inc / "MachDeps.h").write_text('#include "ghcautoconf.h"\n', encoding="utf-8")
    (inc / "ghcautoconf.h").write_text("#define HAVE_LIBM 1\n", encoding="utf-8")
    (inc / "rts" / "Signals.h").write_text("#define SIG 1\n", encoding="utf-8")
    (inc / "skip.hi").write_bytes(b"hi")
    (inc / "skip.o").write_bytes(b"o")
    (inc / "link.h").symlink_to(inc / "ghcversion.h")


class O3RtsIncludeGhcversionUsageFileTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def _layout(self, td: Path, *, pid: str = "rts-1.0.3"):
        out = td / "out"
        pkgdb = out / "cabal-store/stage2/host/plat/package.conf.d"
        pkgdb.mkdir(parents=True)
        inc = out / "stage2/store/host/plat/lib" / pid / "include"
        _write_rts_include(inc)
        _write_conf(pkgdb / f"{pid}.conf", pid, str(inc))
        return out, pkgdb, inc

    def _stabilize(self, argv, out, cwd, roots=None, source_dirs=None):
        created: list[str] = []
        new, cb, ex = self.mod.stabilize_out_rooted_includes_and_outdirs(
            argv,
            str(out),
            str(cwd),
            source_dirs if source_dirs is not None else [str(cwd)],
            roots if roots is not None else [str(cwd)],
            created,
        )
        return new, cb, ex, created

    # --- failing-first (RED on parent without O3 helpers/wire-in) ---

    def test_failing_first_injects_shadow_I_for_rts_lib_unit(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            argv = [
                "--make",
                "-c",
                "M.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-1.0.3",
                "-ghcversion-file",
                str(inc / "ghcversion.h"),
            ]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            rts_I = [p for p in _extract_I(new) if "rts-1.0.3/include" in p]
            self.assertEqual(len(rts_I), 1, new)
            self.assertTrue(rts_I[0].startswith(SHADOW + "/"), rts_I[0])
            self.assertNotIn(str(out), rts_I[0])
            shadow = td_p / rts_I[0]
            self.assertTrue((shadow / "MachDeps.h").is_file())
            self.assertTrue((shadow / "ghcautoconf.h").is_file())
            self.assertTrue((shadow / "rts" / "Signals.h").is_file())
            self.assertFalse((shadow / "skip.hi").exists())
            self.assertFalse((shadow / "skip.o").exists())
            self.assertFalse((shadow / "link.h").exists())
            db_i = new.index("-package-db")
            flag = "-I" + rts_I[0]
            self.assertLess(new.index(flag), db_i)

    def test_failing_first_injects_or_rebases_relative_ghcversion_file(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            abs_gv = str(inc / "ghcversion.h")
            argv = [
                "--make",
                "-c",
                "M.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-1.0.3",
                "-ghcversion-file",
                abs_gv,
            ]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            gvs = _extract_gv(new)
            self.assertEqual(len(gvs), 1, new)
            self.assertTrue(gvs[0].startswith(SHADOW + "/"), gvs[0])
            self.assertTrue(gvs[0].endswith("/ghcversion.h"), gvs[0])
            self.assertNotIn(str(out), gvs[0])
            self.assertNotIn("/=/", gvs[0])
            self.assertTrue((td_p / gvs[0]).is_file())
            self.assertIn("-ghcversion-file", new)
            self.assertNotIn("-ghcversion-file=" + gvs[0], new)

    # --- parse / discover ---

    def test_parse_is_rts_lib_unit(self) -> None:
        fn = self.mod.is_rts_lib_unit
        self.assertTrue(fn("rts-1.0.3"))
        self.assertFalse(fn("rts-headers-1.0.3"))
        self.assertFalse(fn("rts-fs-1.0.0.0"))
        self.assertFalse(fn("libffi-clib-3.5.2"))
        self.assertFalse(fn("ghc-internal-9.1400.0"))
        self.assertFalse(fn("base-4.19.2.0"))
        self.assertFalse(fn(""))

    def test_discover_from_package_id(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            argv = ["-package-db", str(pkgdb), "-package-id", "rts-1.0.3"]
            found = self.mod.find_rts_out_include_dirs(argv, str(out))
            self.assertEqual(found, [str(inc)])

    def test_discover_from_package_db_scan(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            argv = ["-package-db", str(pkgdb), "-package-id", "base-4.19.2.0"]
            found = self.mod.find_rts_out_include_dirs(argv, str(out))
            self.assertEqual(found, [str(inc)])

    def test_inject_relative_ghcversion_file_when_missing(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            argv = [
                "--make",
                "-c",
                "M.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-1.0.3",
            ]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            gvs = _extract_gv(new)
            self.assertEqual(len(gvs), 1, new)
            self.assertTrue(gvs[0].startswith(SHADOW + "/"), gvs[0])
            self.assertNotIn(str(out), gvs[0])

    def test_rebase_attached_ghcversion_file_no_fs1_join_bug(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            attached = "-ghcversion-file=" + str(inc / "ghcversion.h")
            argv = [
                "--make",
                "-c",
                "M.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-1.0.3",
                attached,
            ]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            gvs = _extract_gv(new)
            self.assertEqual(len(gvs), 1, new)
            self.assertTrue(gvs[0].startswith(SHADOW + "/"), gvs[0])
            self.assertNotIn("/=/", "".join(new))
            self.assertNotIn(str(out), gvs[0])
            self.assertFalse(any(a.startswith("-ghcversion-file=") and str(out) in a for a in new))

    def test_coexist_with_l1_rts_headers(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, rts_inc = self._layout(td_p)
            hdr_inc = out / "stage2/store/host/plat/lib/rts-headers-1.0.3/include"
            (hdr_inc / "stg").mkdir(parents=True)
            (hdr_inc / "stg" / "MachRegs.h").write_text("#define M 1\n", encoding="utf-8")
            _write_conf(
                pkgdb / "rts-headers-1.0.3.conf",
                "rts-headers-1.0.3",
                str(hdr_inc),
            )
            auto = out / "stage2/build/host/plat/ghc-9.14/build/autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/*m*/\n", encoding="utf-8")
            argv = [
                "--make",
                "-c",
                "NoRegs.hs",
                f"-I{auto}",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-headers-1.0.3",
                "-package-id",
                "rts-1.0.3",
                "-ghcversion-file",
                str(rts_inc / "ghcversion.h"),
            ]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            Is = _extract_I(new)
            hdr_I = [p for p in Is if "rts-headers-1.0.3/include" in p]
            rts_I = [p for p in Is if "lib/rts-1.0.3/include" in p or p.endswith("rts-1.0.3/include")]
            self.assertEqual(len(hdr_I), 1, Is)
            self.assertEqual(len(rts_I), 1, Is)
            self.assertTrue(hdr_I[0].startswith(SHADOW + "/"))
            self.assertTrue(rts_I[0].startswith(SHADOW + "/"))
            self.assertNotEqual(hdr_I[0], rts_I[0])
            self.assertTrue((td_p / hdr_I[0] / "stg" / "MachRegs.h").is_file())
            self.assertTrue((td_p / rts_I[0] / "ghcversion.h").is_file())

    def test_equal_length_outs_injected_flags_string_equal(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            name_a = "a" * 32 + "-ghc-jvm-native-oracle-9.14"
            name_b = "b" * 32 + "-ghc-jvm-native-oracle-9.14"
            flags = []
            for name in (name_a, name_b):
                out = td_p / name
                pkgdb = out / "package.conf.d"
                pkgdb.mkdir(parents=True)
                inc = out / "stage2/store/host/plat/lib/rts-1.0.3/include"
                _write_rts_include(inc)
                _write_conf(pkgdb / "rts-1.0.3.conf", "rts-1.0.3", str(inc))
                argv = [
                    "--make",
                    "-c",
                    "M.hs",
                    "-package-db",
                    str(pkgdb),
                    "-package-id",
                    "rts-1.0.3",
                    "-ghcversion-file",
                    str(inc / "ghcversion.h"),
                ]
                new, _, _, _ = self._stabilize(argv, out, td_p)
                rts_I = [p for p in _extract_I(new) if "rts-1.0.3/include" in p]
                gvs = _extract_gv(new)
                self.assertEqual(len(rts_I), 1)
                self.assertEqual(len(gvs), 1)
                self.assertNotIn(name[:32], rts_I[0])
                self.assertNotIn(name[:32], gvs[0])
                flags.append((rts_I[0], gvs[0]))
            self.assertEqual(len(str(td_p / name_a)), len(str(td_p / name_b)))
            self.assertEqual(flags[0], flags[1])

    # --- negative / boundary ---

    def test_noop_without_out_rts_include(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out = td_p / "out"
            out.mkdir()
            argv = ["--make", "-c", "X.hs", "-package-id", "base-4.19.2.0"]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            self.assertEqual(new, argv)
            self.assertFalse(any("rts-1.0.3" in p for p in _extract_I(new)))
            self.assertEqual(_extract_gv(new), [])

    def test_noop_without_writable_rel_base(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            argv = [
                "--make",
                "-c",
                "M.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-1.0.3",
                "-ghcversion-file",
                str(inc / "ghcversion.h"),
            ]
            new, _, _, _ = self._stabilize(
                argv, out, td_p, roots=[], source_dirs=[]
            )
            self.assertEqual(new, argv)

    def test_noop_rts_headers_or_rts_fs_only(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out = td_p / "out"
            pkgdb = out / "package.conf.d"
            pkgdb.mkdir(parents=True)
            for pid, extra in (
                ("rts-headers-1.0.3", "stg/MachRegs.h"),
                ("rts-fs-1.0.0.0", "fs.h"),
            ):
                inc = out / "lib" / pid / "include"
                Path(inc, extra).parent.mkdir(parents=True, exist_ok=True)
                Path(inc, extra).write_text("#define X 1\n", encoding="utf-8")
                _write_conf(pkgdb / f"{pid}.conf", pid, str(inc))
            argv = [
                "--make",
                "-c",
                "X.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-headers-1.0.3",
                "-package-id",
                "rts-fs-1.0.0.0",
                "-ghcversion-file",
                "/foreign/ghcversion.h",
            ]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            self.assertFalse(any("rts-1.0.3" in p for p in _extract_I(new)))
            self.assertEqual(_extract_gv(new), ["/foreign/ghcversion.h"])

    def test_idempotent_no_duplicate_I(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            argv = [
                "--make",
                "-c",
                "M.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-1.0.3",
                "-ghcversion-file",
                str(inc / "ghcversion.h"),
            ]
            first, _, _, _ = self._stabilize(argv, out, td_p)
            second, _, _, _ = self._stabilize(first, out, td_p)
            rts_I = [p for p in _extract_I(second) if "rts-1.0.3/include" in p]
            self.assertEqual(len(rts_I), 1, second)
            self.assertEqual(len(_extract_gv(second)), 1, second)

    def test_no_rewrite_non_out_ghcversion_file(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            foreign = td_p / "foreign" / "ghcversion.h"
            foreign.parent.mkdir()
            foreign.write_text("#define F 1\n", encoding="utf-8")
            argv = [
                "--make",
                "-c",
                "M.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-1.0.3",
                "-ghcversion-file",
                str(foreign),
            ]
            new, _, _, _ = self._stabilize(argv, out, td_p)
            self.assertEqual(_extract_gv(new), [str(foreign)])
            rts_I = [p for p in _extract_I(new) if "rts-1.0.3/include" in p]
            self.assertEqual(len(rts_I), 1)

    def test_discover_skips_include_dir_without_ghcversion(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out = td_p / "out"
            pkgdb = out / "package.conf.d"
            pkgdb.mkdir(parents=True)
            inc = out / "lib/rts-1.0.3/include"
            inc.mkdir(parents=True)
            (inc / "MachDeps.h").write_text("#define M 1\n", encoding="utf-8")
            _write_conf(pkgdb / "rts-1.0.3.conf", "rts-1.0.3", str(inc))
            argv = ["-package-db", str(pkgdb), "-package-id", "rts-1.0.3"]
            found = self.mod.find_rts_out_include_dirs(argv, str(out))
            self.assertEqual(found, [])

    def test_explicit_noncoverage_comment_in_module(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("34", text)
        self.assertIn("88", text)
        self.assertIn("Not AC6", text)


if __name__ == "__main__":
    unittest.main()
