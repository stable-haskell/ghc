#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""L1: inject materialized rts-headers -I (134500Z ACCEPT; failing-first)."""
from __future__ import annotations

import importlib.util
import json
import shutil
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
EV_LBI = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T133500Z-0020-rev49-platform-noregs-argv-cpp-i-order"
)
EV_REV = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T134500Z-0020-rev49-l1-rts-headers-inject-I-adversarial-review"
)
SHADOW = ".p-det-optp-out-stable"
OBJECT_SUFFIXES = {".hi", ".o", ".dyn_hi", ".dyn_o", ".p_hi", ".p_o", ".a"}


def _load():
    spec = importlib.util.spec_from_file_location("optp_l1_rts", HELPER)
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


class L1RtsHeadersInjectITests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()
        cls.review = json.loads((EV_REV / "review.json").read_text(encoding="utf-8"))
        cls.lbi_argv = (EV_LBI / "lbi/ghc.argv.txt").read_text(encoding="utf-8").splitlines()
        cls.conf_text = (EV_LBI / "lbi/rts-headers-1.0.3.conf").read_text(encoding="utf-8")

    def test_review_accept_l1_only(self) -> None:
        self.assertEqual(self.review["verdict"], "ACCEPT")
        self.assertTrue(self.review["implement_permitted"])
        self.assertEqual(self.review["implement_permitted_scoped"], "L1_only")
        self.assertFalse(self.review["option_a_broadened"])

    def test_positive_parse_include_dirs_from_captured_conf(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            conf = Path(td) / "rts-headers-1.0.3.conf"
            conf.write_text(self.conf_text, encoding="utf-8")
            dirs = self.mod.parse_package_conf_include_dirs(str(conf))
        self.assertEqual(len(dirs), 1)
        self.assertIn("rts-headers-1.0.3/include", dirs[0])
        self.assertIn("jnl0d7i6rdmvzg24b8gadwyvic9zj3q5", dirs[0])

    def test_positive_recursive_materialize_copies_nested_headers(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out = td_p / "out"
            inc = out / "stage1/store/host/plat/lib/rts-headers-1.0.3/include"
            (inc / "stg" / "MachRegs").mkdir(parents=True)
            (inc / "rts" / "storage").mkdir(parents=True)
            (inc / "stg" / "MachRegs.h").write_text("#define TOP 1\n", encoding="utf-8")
            (inc / "stg" / "MachRegs" / "arm64.h").write_text("#define A64 1\n", encoding="utf-8")
            (inc / "rts" / "storage" / "ClosureTypes.h").write_text(
                "#define CT 1\n", encoding="utf-8"
            )
            # Objects must be skipped even in nested dirs.
            (inc / "stg" / "skip.hi").write_bytes(b"hi")
            (inc / "stg" / "skip.o").write_bytes(b"o")
            created: list[str] = []
            rel = self.mod.materialize_include_tree(
                str(inc), str(out), str(td_p), [str(td_p)], created
            )
            self.assertTrue(rel.startswith(SHADOW + "/"))
            shadow = td_p / rel
            self.assertTrue((shadow / "stg" / "MachRegs.h").is_file())
            self.assertTrue((shadow / "stg" / "MachRegs" / "arm64.h").is_file())
            self.assertTrue((shadow / "rts" / "storage" / "ClosureTypes.h").is_file())
            self.assertFalse((shadow / "stg" / "skip.hi").exists())
            self.assertFalse((shadow / "stg" / "skip.o").exists())

    def test_positive_stabilize_injects_shadow_I_for_lbi_shape(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out = td_p / "out"
            pkgdb = out / "cabal-store/stage1/host/plat/package.conf.d"
            pkgdb.mkdir(parents=True)
            # Rewrite conf include-dirs to this temp out.
            inc = out / "stage1/store/host/plat/lib/rts-headers-1.0.3/include"
            (inc / "stg").mkdir(parents=True)
            (inc / "stg" / "MachRegs.h").write_text("#define M 1\n", encoding="utf-8")
            conf = self.conf_text.replace(
                "/nix/store/jnl0d7i6rdmvzg24b8gadwyvic9zj3q5-ghc-jvm-native-oracle-9.14",
                str(out),
            )
            # Also normalize platform segment used in captured conf.
            conf = conf.replace(
                "aarch64-apple-darwin",
                "plat",
            )
            (pkgdb / "rts-headers-1.0.3.conf").write_text(conf, encoding="utf-8")
            # Autogen -I so stabilize has_target is true (as in real LBI).
            auto = out / "stage1/build/host/plat/ghc-9.14/build/autogen"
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
            ]
            created: list[str] = []
            new, _cb, _ex = self.mod.stabilize_out_rooted_includes_and_outdirs(
                argv, str(out), str(td_p), [str(td_p)], [str(td_p)], created
            )
            Is = _extract_I(new)
            rts_I = [p for p in Is if "rts-headers-1.0.3/include" in p]
            self.assertEqual(len(rts_I), 1, Is)
            self.assertTrue(rts_I[0].startswith(SHADOW + "/"), rts_I[0])
            self.assertNotIn(str(out), rts_I[0])
            self.assertIn("rts-headers-1.0.3", new)
            # Header reachable under injected -I
            shadow_inc = td_p / rts_I[0]
            self.assertTrue((shadow_inc / "stg" / "MachRegs.h").is_file())

    def test_negative_no_inject_without_rts_headers_package_id(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out = td_p / "out"
            auto = out / "stage1/build/host/plat/ghc-9.14/build/autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/*m*/\n", encoding="utf-8")
            argv = ["--make", "-c", "X.hs", f"-I{auto}", "-package-id", "base-4.19.2.0"]
            created: list[str] = []
            new, _, _ = self.mod.stabilize_out_rooted_includes_and_outdirs(
                argv, str(out), str(td_p), [str(td_p)], [str(td_p)], created
            )
            self.assertFalse(any("rts-headers" in p for p in _extract_I(new)))

    def test_negative_non_out_include_dirs_untouched(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_p = Path(td)
            out = td_p / "out"
            foreign = td_p / "foreign-include"
            foreign.mkdir()
            (foreign / "stg").mkdir()
            (foreign / "stg" / "MachRegs.h").write_text("#define F 1\n", encoding="utf-8")
            pkgdb = out / "cabal-store/stage1/host/plat/package.conf.d"
            pkgdb.mkdir(parents=True)
            (pkgdb / "rts-headers-1.0.3.conf").write_text(
                "name: rts-headers\nversion: 1.0.3\nid: rts-headers-1.0.3\n"
                f"include-dirs:\n    {foreign}\n",
                encoding="utf-8",
            )
            auto = out / "stage1/build/host/plat/ghc-9.14/build/autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/*m*/\n", encoding="utf-8")
            argv = [
                "--make",
                "-c",
                "X.hs",
                f"-I{auto}",
                "-package-db",
                str(pkgdb),
                "-package-id",
                "rts-headers-1.0.3",
            ]
            created: list[str] = []
            new, _, _ = self.mod.stabilize_out_rooted_includes_and_outdirs(
                argv, str(out), str(td_p), [str(td_p)], [str(td_p)], created
            )
            self.assertFalse(any("rts-headers" in p for p in _extract_I(new)))

    def test_negative_conf_without_include_dirs_is_noop(self) -> None:
        dirs = self.mod.parse_package_conf_include_dirs
        with tempfile.TemporaryDirectory() as td:
            conf = Path(td) / "empty.conf"
            conf.write_text("name: rts-headers\nid: rts-headers-1.0.3\n", encoding="utf-8")
            self.assertEqual(dirs(str(conf)), [])


if __name__ == "__main__":
    unittest.main()
