#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rev48: bootstrap optp reuse — failing-first local proof + wiring contract.

Behavioral proofs use live ``optp_out_stable.transform`` with OBJDET stripped
(proposed bootstrap mode). Wiring expectations against ``cabal-e1`` fail until
the reviewed design is implemented.
"""

from __future__ import annotations

import importlib.util
import json
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
DESIGN = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T063000Z-0020-rev48-bootstrap-optp-reuse-design"
)
GHC984 = Path("/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc")
OBJDET = "-fobject-determinism"
FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)|flag hash:\s*(\S+)")
SHADOW = ".p-det-optp-out-stable"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("rev48_" + path.stem, path)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _iface_fp(hi: Path) -> str:
    p = subprocess.run(
        [str(GHC984), "--show-iface", str(hi)],
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
    )
    m = FP_RE.search(p.stdout)
    assert m, p.stdout[:800]
    return m.group(1) or m.group(2)


def _stage_rel() -> str:
    return "stage1/build/build/aarch64-apple-darwin/Cabal-3.17.0.1/build"


def _materialize(out: Path) -> None:
    b = out / _stage_rel()
    (b / "autogen").mkdir(parents=True, exist_ok=True)
    (b / "global-autogen").mkdir(parents=True, exist_ok=True)
    (b / "autogen" / "cabal_macros.h").write_text("/* macros */\n", encoding="utf-8")


def _lbi(out: Path) -> list[str]:
    b = str(out / _stage_rel())
    return [
        "-outputdir",
        b,
        "-odir",
        b,
        "-hidir",
        b,
        "-stubdir",
        b,
        f"-I{b}/autogen",
        f"-I{b}/global-autogen",
        f"-I{b}",
        "-optP-include",
        f"-optP{b}/autogen/cabal_macros.h",
        "-XHaskell2010",
    ]


def _non_path_opts(argv: list[str]) -> list[str]:
    path_flags = {
        "-outputdir",
        "-odir",
        "-hidir",
        "-stubdir",
        "-hiedir",
        "-package-db",
        "-package-id",
    }
    out: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a in path_flags and i + 1 < len(argv):
            i += 2
            continue
        if a.startswith("-I") or a.startswith("-optP") or a.startswith("-i"):
            i += 1
            continue
        out.append(a)
        i += 1
    return out


class Rev48BootstrapOptpReuseProofTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not GHC984.is_file():
            raise unittest.SkipTest("bootstrap ghc-9.8.4 missing")
        cls.optp = _load(HELPER)
        cls.proof = json.loads((DESIGN / "local-proof.json").read_text(encoding="utf-8"))
        cls.design = json.loads((DESIGN / "design.json").read_text(encoding="utf-8"))

    def test_design_reuses_existing_helper_not_new_wrapper(self) -> None:
        d = self.design["exact_design"]
        self.assertEqual(d["reuse"].split()[0], "nix/optp_out_stable.py")
        self.assertEqual(d["wiring_file"], "nix/cabal-e1-storedir-wrapper.py only (extend existing host-farm pattern)")
        self.assertIn("--no-object-determinism", d["wrap_script"])
        self.assertIn("e4-bootstrap-ghc", d["boundary"])

    def test_unwrapped_stage1_shaped_argv_flag_hashes_differ(self) -> None:
        fps: list[str] = []
        with tempfile.TemporaryDirectory(prefix="rev48-unwrap-") as td:
            td_p = Path(td)
            for label in ("A", "B"):
                out = td_p / label / "out"
                cwd = td_p / label / "cwd"
                cwd.mkdir(parents=True)
                _materialize(out)
                (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
                p = subprocess.run(
                    [str(GHC984), "--make", "Dummy", *_lbi(out)],
                    cwd=str(cwd),
                    capture_output=True,
                    text=True,
                    timeout=90,
                    check=False,
                )
                self.assertEqual(p.returncode, 0, p.stderr[-800:])
                fps.append(_iface_fp(out / _stage_rel() / "Dummy.hi"))
        self.assertNotEqual(fps[0], fps[1])
        self.assertTrue(self.proof["local_proof"]["unwrapped_differ"])

    def test_proposed_transform_without_objdet_equalizes_flag_hashes(self) -> None:
        fps: list[str] = []
        opts: list[list[str]] = []
        with tempfile.TemporaryDirectory(prefix="rev48-eq-") as td:
            td_p = Path(td)
            for label in ("A", "B"):
                out = td_p / label / "out"
                cwd = td_p / label / "cwd"
                cwd.mkdir(parents=True)
                _materialize(out)
                (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
                user = ["--make", "Dummy", *_lbi(out)]
                created: list[str] = []
                ghc_args, _, exec_cwd = self.optp.ghc_argv_after_transform(
                    user,
                    str(out),
                    str(cwd),
                    had_response_file=False,
                    created=created,
                    inject_object_determinism=False,
                )
                self.assertNotIn(OBJDET, ghc_args)
                self.assertTrue(any(SHADOW in a for a in ghc_args))
                opts.append(_non_path_opts(ghc_args))
                p = subprocess.run(
                    [str(GHC984), *ghc_args],
                    cwd=exec_cwd or str(cwd),
                    capture_output=True,
                    text=True,
                    timeout=90,
                    check=False,
                )
                self.assertEqual(p.returncode, 0, p.stderr[-1200:])
                self.optp.copy_back_output_artifacts(
                    getattr(self.optp.ghc_argv_after_transform, "last_copyback", [])
                )
                fps.append(_iface_fp(out / _stage_rel() / "Dummy.hi"))
        self.assertEqual(fps[0], fps[1])
        self.assertEqual(opts[0], opts[1])
        self.assertIn("-XHaskell2010", opts[0])

    def test_helper_rejects_non_absolute_out(self) -> None:
        with self.assertRaises(self.optp.OptPOutStableError):
            self.optp.parse_helper_argv(
                ["--real-ghc", str(GHC984), "--out", "relative-out", "--", "-c", "x.hs"]
            )

    def test_optP_symlink_under_out_rejected(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev48-symlink-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir(parents=True)
            _materialize(out)
            (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
            outside = td_p / "outside.h"
            outside.write_text("evil\n", encoding="utf-8")
            link = out / _stage_rel() / "autogen" / "escape.h"
            os.symlink(outside, link)
            user = ["--make", "Dummy", *_lbi(out)]
            user2: list[str] = []
            for a in user:
                if a.startswith("-optP") and a.endswith("cabal_macros.h"):
                    user2.append("-optP" + str(link))
                else:
                    user2.append(a)
            with self.assertRaises(self.optp.OptPOutStableError) as ctx:
                self.optp.ghc_argv_after_transform(
                    user2,
                    str(out),
                    str(cwd),
                    had_response_file=False,
                    created=[],
                    inject_object_determinism=False,
                )
            self.assertIn("symlink", str(ctx.exception).lower())

    def test_verify_regular_file_under_out_rejects_escape(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev48-escape-") as td:
            td_p = Path(td)
            out = td_p / "out"
            out.mkdir()
            outside = td_p / "outside.h"
            outside.write_text("x\n", encoding="utf-8")
            with self.assertRaises(self.optp.OptPOutStableError) as ctx:
                self.optp.verify_regular_file_under_out(str(outside), str(out))
            self.assertIn("escapes", str(ctx.exception).lower())

    def test_non_out_rooted_include_not_rewritten_to_shadow(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev48-nonout-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir(parents=True)
            _materialize(out)
            (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
            foreign = td_p / "foreign" / "inc"
            foreign.mkdir(parents=True)
            user = [
                "--make",
                "Dummy",
                *_lbi(out),
                f"-I{foreign}",
            ]
            ghc_args, _, _ = self.optp.ghc_argv_after_transform(
                user, str(out), str(cwd), had_response_file=False, created=[]
            )
            ghc_args = [a for a in ghc_args if a != OBJDET]
            self.assertTrue(any(a == f"-I{foreign}" or a.endswith(str(foreign)) for a in ghc_args))


class Rev48BootstrapWiringContractTests(unittest.TestCase):
    """Failing-first until cabal-e1 bootstrap wrap + helper flag land."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.wrap = _load(WRAPPER)
        cls.helper_text = HELPER.read_text(encoding="utf-8")
        cls.wrap_text = WRAPPER.read_text(encoding="utf-8")

    def test_helper_accepts_no_object_determinism_flag(self) -> None:
        self.assertIn("--no-object-determinism", self.helper_text)

    def test_wrapper_defines_bootstrap_farm_and_wraps_build_compiler(self) -> None:
        self.assertIn("e4-bootstrap-ghc", self.wrap_text)
        self.assertIn("apply_bootstrap_farm", self.wrap_text)
        self.assertIn("materialize_bootstrap_farm", self.wrap_text)
        self.assertTrue(hasattr(self.wrap, "apply_bootstrap_farm"))
        self.assertTrue(hasattr(self.wrap, "plan_bootstrap_farm"))

    def test_plan_bootstrap_farm_rewrites_build_compiler_only(self) -> None:
        out = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
        boot = str(GHC984)
        argv = [
            "build",
            "--project-file",
            "cabal.project.stage1",
            "--with-compiler",
            f"{out}/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc",
            "--with-build-compiler",
            boot,
        ]
        new = self.wrap.plan_bootstrap_farm(argv, out)
        wrap_ghc = f"{out}/e4-bootstrap-ghc/bin/ghc"
        self.assertEqual(self.wrap.with_build_compiler_value(new), wrap_ghc)
        # host compiler path untouched by bootstrap plan
        self.assertEqual(
            self.wrap.with_compiler_value(new),
            f"{out}/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc",
        )


if __name__ == "__main__":
    unittest.main()
