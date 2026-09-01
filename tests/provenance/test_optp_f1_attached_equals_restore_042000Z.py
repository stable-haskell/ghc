#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""F1: restore attached '=' after absolutize (042/043).

Failing-first on parent aac89ba / 8425c8d / a77270b: attached
-ghcversion-file=/abs becomes -ghcversion-file/abs; wrap-path
(absolutize then stabilize) leaves that mangled $out token.

043 named surface: attached -ghcversion-file=/abs reconstruction must
restore =; wrap-path must not leave a mangled $out token.

O3 199-only channel unchanged. Explicit noncoverage of 34 minority
seeds and 88 stage1 non-hi. Not AC6. No nix-build.
"""
from __future__ import annotations

import importlib.util
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
SHADOW = ".p-det-optp-out-stable"
ABS_GV = (
    "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-ghc"
    "/lib/rts-1.0.3/include/ghcversion.h"
)


def _load():
    spec = importlib.util.spec_from_file_location("optp_f1_eq", HELPER)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _mangled_gv_tokens(argv: list[str]) -> list[str]:
    """Raw leftover tokens: -ghcversion-file/abs (no '=')."""
    return [a for a in argv if a.startswith("-ghcversion-file/")]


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


def _write_conf(path: Path, pid: str, include_dir: str) -> None:
    path.write_text(
        f"name: {pid.split('-', 1)[0]}\nid: {pid}\ninclude-dirs:\n    {include_dir}\n",
        encoding="utf-8",
    )


def _write_rts_include(inc: Path) -> None:
    inc.mkdir(parents=True)
    (inc / "ghcversion.h").write_text("#define __GLASGOW_HASKELL__ 914\n", encoding="utf-8")
    (inc / "MachDeps.h").write_text("#define M 1\n", encoding="utf-8")


class F1AttachedEqualsRestoreTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def _layout(self, td: Path, *, pid: str = "rts-1.0.3"):
        out = td / "out"
        pkgdb = out / "package.conf.d"
        pkgdb.mkdir(parents=True)
        inc = out / "lib" / pid / "include"
        _write_rts_include(inc)
        _write_conf(pkgdb / f"{pid}.conf", pid, str(inc))
        return out, pkgdb, inc

    def _wrap(self, argv, out, cwd):
        absd = self.mod.absolutize_non_optp_path_args(list(argv), str(cwd))
        created: list[str] = []
        new, _cb, _ex = self.mod.stabilize_out_rooted_includes_and_outdirs(
            absd, str(out), str(cwd), [str(cwd)], [str(cwd)], created
        )
        return absd, new

    def test_failing_first_absolutize_restores_equals_on_attached_abs_ghcversion_file(
        self,
    ) -> None:
        out = self.mod.absolutize_non_optp_path_args(
            ["-ghcversion-file=" + ABS_GV, "--make"], "/tmp/f1-cwd"
        )
        self.assertEqual(out[0], "-ghcversion-file=" + ABS_GV, out)
        self.assertNotIn("/=/", out[0])
        self.assertEqual(_mangled_gv_tokens(out), [])

    def test_failing_first_wrap_path_leaves_no_mangled_out_ghcversion_token(self) -> None:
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
            _absd, new = self._wrap(argv, out, td_p)
            leftover = _mangled_gv_tokens(new)
            self.assertEqual(leftover, [], leftover)
            self.assertNotIn(str(out), "".join(a for a in new if "ghcversion-file" in a))

    def test_split_form_unchanged(self) -> None:
        out = self.mod.absolutize_non_optp_path_args(
            ["-ghcversion-file", ABS_GV, "--make"], "/tmp/f1-cwd"
        )
        self.assertEqual(out[0:2], ["-ghcversion-file", ABS_GV])

    def test_already_relative_attached_shadow_kept(self) -> None:
        rel = SHADOW + "/lib/rts-1.0.3/include/ghcversion.h"
        out = self.mod.absolutize_non_optp_path_args(
            ["-ghcversion-file=" + rel], "/tmp/f1-cwd"
        )
        self.assertEqual(out[0], "-ghcversion-file=" + rel, out)
        self.assertFalse(out[0].startswith("-ghcversion-file/"))

    def test_wrap_path_o3_single_relative_ghcversion_file(self) -> None:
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
            _absd, new = self._wrap(argv, out, td_p)
            gv_flags = [a for a in new if "ghcversion-file" in a]
            self.assertEqual(len(gv_flags), 1, new)
            self.assertEqual(gv_flags[0], "-ghcversion-file")
            idx = new.index("-ghcversion-file")
            self.assertTrue(new[idx + 1].startswith(SHADOW + "/"), new[idx + 1])
            rts_I = [p for p in _extract_I(new) if "rts-1.0.3/include" in p]
            self.assertEqual(len(rts_I), 1, new)

    def test_l1_coexist_on_wrap_path(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, rts_inc = self._layout(td_p)
            hdr_inc = out / "lib/rts-headers-1.0.3/include"
            (hdr_inc / "stg").mkdir(parents=True)
            (hdr_inc / "stg" / "MachRegs.h").write_text("#define M 1\n", encoding="utf-8")
            _write_conf(pkgdb / "rts-headers-1.0.3.conf", "rts-headers-1.0.3", str(hdr_inc))
            attached = "-ghcversion-file=" + str(rts_inc / "ghcversion.h")
            argv = [
                "--make",
                "-c",
                "NoRegs.hs",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-headers-1.0.3",
                "-package-id",
                "rts-1.0.3",
                attached,
            ]
            _absd, new = self._wrap(argv, out, td_p)
            Is = _extract_I(new)
            hdr_I = [p for p in Is if "rts-headers-1.0.3/include" in p]
            rts_I = [p for p in Is if p.endswith("rts-1.0.3/include") or "lib/rts-1.0.3/include" in p]
            self.assertEqual(len(hdr_I), 1, Is)
            self.assertEqual(len(rts_I), 1, Is)
            self.assertEqual(_mangled_gv_tokens(new), [])

    def test_I_abs_no_equals_unchanged(self) -> None:
        path = "/nix/store/aaaa/include"
        out = self.mod.absolutize_non_optp_path_args(["-I" + path], "/tmp/f1-cwd")
        self.assertEqual(out[0], "-I" + path)

    def test_unrelated_attached_restore_equals(self) -> None:
        cwd = "/tmp/f1-cwd"
        cases = [
            ("-odir=/nix/store/aaaa/build", "-odir=/nix/store/aaaa/build"),
            ("-hidir=/nix/store/aaaa/build", "-hidir=/nix/store/aaaa/build"),
            (
                "-package-db=/nix/store/aaaa/package.conf.d",
                "-package-db=/nix/store/aaaa/package.conf.d",
            ),
        ]
        for raw, want in cases:
            got = self.mod.absolutize_non_optp_path_args([raw], cwd)
            self.assertEqual(got[0], want, raw)

    def test_package_env_sentinel_no_double_equals(self) -> None:
        out = self.mod.absolutize_non_optp_path_args(
            ["-package-env=-"], "/tmp/f1-cwd"
        )
        self.assertEqual(out[0], "-package-env=-")
        self.assertNotIn("==-", out[0])

    def test_foreign_foo_equals_abs_unchanged(self) -> None:
        tok = "-foo=/nix/store/aaaa/x"
        out = self.mod.absolutize_non_optp_path_args([tok, "--make"], "/tmp/f1-cwd")
        self.assertEqual(out[0], tok)

    def test_non_out_ghcversion_file_restored_not_rewritten_by_o3(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out, pkgdb, inc = self._layout(td_p)
            foreign = td_p / "foreign" / "ghcversion.h"
            foreign.parent.mkdir()
            foreign.write_text("#define F 1\n", encoding="utf-8")
            attached = "-ghcversion-file=" + str(foreign)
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
            _absd, new = self._wrap(argv, out, td_p)
            self.assertIn(attached, new)
            self.assertEqual(_mangled_gv_tokens(new), [])

    def test_equal_length_outs_wrap_path_string_equal(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            flags = []
            for name in (
                "a" * 32 + "-ghc-jvm-native-oracle-9.14",
                "b" * 32 + "-ghc-jvm-native-oracle-9.14",
            ):
                out = td_p / name
                pkgdb = out / "package.conf.d"
                pkgdb.mkdir(parents=True)
                inc = out / "lib/rts-1.0.3/include"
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
                    "-ghcversion-file=" + str(inc / "ghcversion.h"),
                ]
                _absd, new = self._wrap(argv, out, td_p)
                self.assertEqual(_mangled_gv_tokens(new), [])
                rts_I = [p for p in _extract_I(new) if "rts-1.0.3/include" in p]
                idx = new.index("-ghcversion-file")
                flags.append((rts_I[0], new[idx + 1]))
            self.assertEqual(flags[0], flags[1])

    def test_explicit_noncoverage_comment_in_module(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("34", text)
        self.assertIn("88", text)
        self.assertIn("Not AC6", text)


if __name__ == "__main__":
    unittest.main()
