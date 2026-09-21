#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first / positive tests for Revision 42 out-includes stable rewrite.

Interface map (ordinary Haskell library --make with $out -optP):

- Cabal ``-I$out/.../autogen|global-autogen|build`` → relative SHADOW includes
- ``-outputdir/-odir/-hidir/-stubdir/-hiedir`` under ``$out`` → relative SHADOW
  outdirs + post-GHC copy-back to the requested real trees
- Existing ``-optP`` shadow/materialization unchanged
- ``cwd`` / ``exec_cwd``: relative SHADOW tokens resolve from writable cwd or
  approved shadow exec_cwd; absolutize leaves SHADOW tokens relative
- Response files: expand → transform → optional unique @rsp of stabilized argv
- Concurrent packages: per-cwd SHADOW trees; no shared mutable collision
- ``no_out_optp`` / hsc2hs Cc: out_files empty → stabilize not applied

014500Z Dummy reproducer: two realization ``$out`` values previously produced
``d5aff65c…`` vs ``ad5e2fcd…``; fixed transform must equalize flags FP while
delivering ``.hi``/``.o`` to each real output tree.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import shutil
import subprocess
import tempfile
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
EV0145 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T014500Z-0020-wire19-flags-fp-wrapper-boundary-replay"
)
LBI = EV0145 / "captures" / "lbi-ghc-prim.argv.txt"
BASE_OUT = "/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14"
# Wire-19 check out: input-addressed vpfkzw57 was GC'd (unrooted). Reimported
# from .cache/forensics/wire-19 as CA path (same NAR sha256:095gbjnd…).
CHECK_OUT = "/nix/store/3fmn626jl2bian7vdbn1l69nmmvcw07r-ghc-jvm-native-oracle-9.14"
GHC = Path(BASE_OUT) / "bin" / "ghc"
WIRE19_DUMMY = {
    "base": "d5aff65cbc0bec99e0c427408e493e15",
    "check": "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
}
FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)")
SHADOW = ".p-det-optp-out-stable"
REV41_SHA = "84af39af0657d51e4e7986b744e811a91ccda0c1f18e8c97ba30ec276bd05b4c"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_out_inc_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _strip_env() -> dict[str, str]:
    return {
        k: v
        for k, v in os.environ.items()
        if not any(
            x in k.upper()
            for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL", "SSH_AUTH")
        )
    }


def _iface_fp(hi: Path) -> str | None:
    p = subprocess.run(
        [str(GHC), "--show-iface", str(hi)],
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
        env=_strip_env(),
    )
    m = FP_RE.search(p.stdout)
    return m.group(1) if m else None


def _macros_rel() -> str:
    return (
        "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/"
        "build/autogen/cabal_macros.h"
    )


def _stage_rel() -> str:
    return "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build"


def _materialize_out_tree(out_root: Path, macros_src: Path) -> None:
    rel = _macros_rel()
    dest = out_root / rel
    dest.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(macros_src, dest)
    # Also empty global-autogen for -I
    (out_root / _stage_rel() / "global-autogen").mkdir(parents=True, exist_ok=True)
    (out_root / _stage_rel() / "autogen").mkdir(parents=True, exist_ok=True)
    if not (out_root / _stage_rel() / "autogen" / "cabal_macros.h").is_file():
        shutil.copy2(macros_src, out_root / _stage_rel() / "autogen" / "cabal_macros.h")


def _remap(argv: list[str], old: str, new: str) -> list[str]:
    return [a.replace(old, new) for a in argv]


class OutIncludesStable020000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert HELPER.is_file()
        assert LBI.is_file()
        cls.mod = _load(HELPER)
        cls.lbi = [ln for ln in LBI.read_text().splitlines() if ln != ""]
        cls.live_sha = _sha256(HELPER)
        assert cls.live_sha != REV41_SHA

    def test_live_helper_advances_past_rev41(self) -> None:
        self.assertNotEqual(self.live_sha, REV41_SHA)
        live = HELPER.read_text(encoding="utf-8")
        self.assertIn("Revision 42", live)
        self.assertIn("stabilize_out_rooted_includes_and_outdirs", live)
        self.assertIn("copy_back_output_artifacts", live)

    def test_rev41_evidence_helper_still_reproduces_dummy_pair(self) -> None:
        """Historical Rev41 helper (014500Z) still shows the nondeterministic pair."""
        rev41_helper = EV0145 / "helper" / "optp_out_stable.py"
        self.assertTrue(_sha256(rev41_helper).startswith("84af39af"))
        rows = json.loads((EV0145 / "controls/path-subset.json").read_text())
        by = {r["case"]: r for r in rows}
        self.assertEqual(by["baseline"]["fp"], WIRE19_DUMMY["base"])
        self.assertEqual(by["outdir_plus_I"]["fp"], WIRE19_DUMMY["check"])
        self.assertNotEqual(by["baseline"]["fp"], by["outdir_plus_I"]["fp"])
        rev41 = _load(rev41_helper)
        with tempfile.TemporaryDirectory(prefix="w19-rev41-smoke-") as td:
            cwd = Path(td) / "cwd"
            cwd.mkdir()
            (cwd / "Dummy.hs").write_text(
                "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Dummy where\n",
                encoding="utf-8",
            )
            user = ["--make", "Dummy", *self.lbi]
            final, _, _ = rev41.ghc_argv_after_transform(
                user, BASE_OUT, str(cwd), had_response_file=False, created=[]
            )
            self.assertTrue(
                any(a.startswith("-I") and BASE_OUT in a for a in final)
            )
            outdir = next(
                final[i + 1]
                for i, a in enumerate(final)
                if a == "-outputdir" and i + 1 < len(final)
            )
            self.assertTrue(outdir.startswith(BASE_OUT))

    def test_fixed_transform_equalizes_dummy_fp_and_copyback(self) -> None:
        if not GHC.is_file():
            self.skipTest("wire-18/19 GHC not present")
        macros = Path(BASE_OUT) / _macros_rel()
        if not macros.is_file():
            self.skipTest("baseline cabal_macros.h missing")
        fps = []
        with tempfile.TemporaryDirectory(prefix="w19-rev42-eq-") as td:
            td_p = Path(td)
            for label in ("base", "check"):
                out_root = td_p / label / "out"
                _materialize_out_tree(out_root, macros)
                cwd = td_p / label / "cwd"
                cwd.mkdir(parents=True)
                (cwd / "Dummy.hs").write_text(
                    "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Dummy where\n",
                    encoding="utf-8",
                )
                lbi = _remap(self.lbi, BASE_OUT, str(out_root))
                lbi2: list[str] = []
                i = 0
                while i < len(lbi):
                    a = lbi[i]
                    if a == "-package-db" and i + 1 < len(lbi):
                        lbi2.extend(
                            [
                                a,
                                BASE_OUT
                                + "/cabal-store/stage2/host/aarch64-apple-darwin/package.conf.d",
                            ]
                        )
                        i += 2
                        continue
                    lbi2.append(a)
                    i += 1
                user = ["--make", "Dummy", *lbi2]
                created: list[str] = []
                final, _, exec_cwd = self.mod.ghc_argv_after_transform(
                    user,
                    str(out_root),
                    str(cwd),
                    had_response_file=False,
                    created=created,
                )
                i = 0
                while i < len(final):
                    a = final[i]
                    if a in {
                        "-outputdir",
                        "-odir",
                        "-hidir",
                        "-stubdir",
                        "-hiedir",
                    } and i + 1 < len(final):
                        self.assertTrue(
                            final[i + 1].startswith(SHADOW + "/"),
                            msg=final[i + 1],
                        )
                        self.assertNotIn(str(out_root), final[i + 1])
                        i += 2
                        continue
                    if a == "-I" and i + 1 < len(final):
                        self.assertTrue(final[i + 1].startswith(SHADOW + "/"))
                        self.assertNotIn(str(out_root), final[i + 1])
                        i += 2
                        continue
                    if a.startswith("-I") and len(a) > 2:
                        self.assertTrue(
                            a.startswith("-I" + SHADOW) or a[2:].startswith(SHADOW + "/")
                        )
                        self.assertNotIn(str(out_root), a)
                    i += 1
                run_cwd = exec_cwd or str(cwd)
                cmd = [str(GHC), *final]
                p = subprocess.run(
                    cmd,
                    cwd=run_cwd,
                    env=_strip_env(),
                    capture_output=True,
                    text=True,
                    timeout=90,
                )
                self.assertEqual(p.returncode, 0, msg=p.stderr[-1500:])
                self.mod.copy_back_output_artifacts(
                    getattr(self.mod.ghc_argv_after_transform, "last_copyback", [])
                )
                real_hi = out_root / _stage_rel() / "Dummy.hi"
                real_o = out_root / _stage_rel() / "Dummy.o"
                self.assertTrue(real_hi.is_file(), msg=f"missing copy-back {real_hi}")
                self.assertTrue(real_o.is_file(), msg=f"missing copy-back {real_o}")
                fp = _iface_fp(real_hi)
                self.assertIsNotNone(fp)
                fps.append(fp)
        self.assertEqual(fps[0], fps[1])
        # Fixed FP need not equal historical buggy check FP.
        self.assertNotEqual(fps[0], WIRE19_DUMMY["check"])

    def test_both_path_families_rewritten_together(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w19-both-fam-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            build = out / _stage_rel()
            auto = build / "autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/* m */\n", encoding="utf-8")
            (build / "global-autogen").mkdir(parents=True)
            (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
            user = [
                "--make",
                "Dummy",
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-outputdir",
                str(build),
                "-odir",
                str(build),
                "-hidir",
                str(build),
                "-stubdir",
                str(build),
                "-I" + str(auto),
                "-I" + str(build / "global-autogen"),
                "-I" + str(build),
                "-optP-include",
                "-optP" + str(auto / "cabal_macros.h"),
            ]
            tr = self.mod.transform(user, str(out), str(cwd))
            argv = tr.argv
            self.assertTrue(any(a.startswith("-I" + SHADOW) or a == "-I" and SHADOW in argv[i+1]
                                for i, a in enumerate(argv) if a.startswith("-I") or a == "-I"))
            outdir = next(
                argv[i + 1]
                for i, a in enumerate(argv)
                if a == "-outputdir" and i + 1 < len(argv)
            )
            self.assertTrue(outdir.startswith(SHADOW + "/"))
            self.assertTrue(tr.copyback)

    def test_non_out_paths_unchanged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w19-non-out-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            other = td_p / "other-include"
            other.mkdir()
            build = out / "build"
            auto = build / "autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/* m */\n", encoding="utf-8")
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            user = [
                "--make",
                "M",
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-outputdir",
                str(build),
                "-I" + str(other),
                "-I" + str(auto),
                "-optP-include",
                "-optP" + str(auto / "cabal_macros.h"),
            ]
            tr = self.mod.transform(user, str(out), str(cwd))
            self.assertIn("-I" + str(other), tr.argv)

    def test_attached_and_separate_I_forms(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w19-I-forms-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            auto = out / "build" / "autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/* m */\n", encoding="utf-8")
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            user = [
                "--make",
                "M",
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-outputdir",
                str(out / "build"),
                "-I",
                str(auto),
                "-I" + str(auto),
                "-optP-include",
                "-optP" + str(auto / "cabal_macros.h"),
            ]
            tr = self.mod.transform(user, str(out), str(cwd))
            i_vals = []
            i = 0
            while i < len(tr.argv):
                a = tr.argv[i]
                if a == "-I" and i + 1 < len(tr.argv):
                    i_vals.append(tr.argv[i + 1])
                    i += 2
                    continue
                if a.startswith("-I") and len(a) > 2:
                    i_vals.append(a[2:])
                i += 1
            self.assertTrue(all(v.startswith(SHADOW + "/") for v in i_vals))

    def test_rsp_expansion_preserves_stabilize(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w19-rsp-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            auto = out / "build" / "autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/* m */\n", encoding="utf-8")
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inner = [
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-outputdir",
                str(out / "build"),
                "-I" + str(auto),
                "-optP-include",
                "-optP" + str(auto / "cabal_macros.h"),
            ]
            rsp = cwd / "args.rsp"
            rsp.write_text(self.mod.escape_args(inner), encoding="utf-8")
            user = ["--make", "M", "@" + str(rsp)]
            created: list[str] = []
            final, _, _ = self.mod.ghc_argv_after_transform(
                user, str(out), str(cwd), had_response_file=True, created=created
            )
            # Unique rsp under shadow; contents must not reintroduce $out -I.
            at = [t for t in final if t.startswith("@")]
            self.assertTrue(at)
            body = Path(created[-1]).read_text(encoding="utf-8") if created else ""
            self.assertNotIn(str(out / "build" / "autogen"), body)
            self.assertIn(SHADOW, body)

    def test_readonly_source_cwd_uses_writable_shadow_base(self) -> None:
        td_p = Path(tempfile.mkdtemp(prefix="w19-ro-cwd-"))
        self.addCleanup(shutil.rmtree, td_p, True)
        out = td_p / "out"
        src = td_p / "ro-src"
        src.mkdir()
        (src / "M.hs").write_text("module M where\n", encoding="utf-8")
        os.chmod(src, 0o555)
        self.addCleanup(os.chmod, src, 0o755)
        auto = out / "build" / "autogen"
        auto.mkdir(parents=True)
        (auto / "cabal_macros.h").write_text("/* m */\n", encoding="utf-8")
        (out / "build").mkdir(parents=True, exist_ok=True)
        user = [
            "--make",
            "M",
            "-fbuilding-cabal-package",
            "-XHaskell2010",
            "-hide-all-packages",
            "-outputdir",
            str(out / "build"),
            "-I" + str(auto),
            "-optP-include",
            "-optP" + str(auto / "cabal_macros.h"),
        ]
        tr = self.mod.transform(user, str(out), str(src))
        self.assertIsNotNone(tr.exec_cwd)
        outdir = next(
            tr.argv[i + 1] for i, a in enumerate(tr.argv) if a == "-outputdir"
        )
        self.assertTrue(outdir.startswith(SHADOW + "/"))

    def test_concurrent_package_invocations_do_not_collide(self) -> None:
        errors: list[str] = []

        def worker(n: int) -> None:
            try:
                with tempfile.TemporaryDirectory(prefix=f"w19-conc-{n}-") as td:
                    td_p = Path(td)
                    out = td_p / "out"
                    cwd = td_p / "cwd"
                    cwd.mkdir()
                    auto = out / "build" / "autogen"
                    auto.mkdir(parents=True)
                    (auto / "cabal_macros.h").write_text(f"/* {n} */\n", encoding="utf-8")
                    (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
                    user = [
                        "--make",
                        "M",
                        "-fbuilding-cabal-package",
                        "-XHaskell2010",
                        "-hide-all-packages",
                        "-outputdir",
                        str(out / "build"),
                        "-I" + str(auto),
                        "-optP-include",
                        "-optP" + str(auto / "cabal_macros.h"),
                    ]
                    tr = self.mod.transform(user, str(out), str(cwd))
                    assert tr.copyback
                    assert any(SHADOW in a for a in tr.argv)
            except Exception as exc:  # noqa: BLE001 — collect for thread join
                errors.append(f"{n}:{exc}")

        threads = [threading.Thread(target=worker, args=(i,)) for i in range(4)]
        for t in threads:
            t.start()
        for t in threads:
            t.join()
        self.assertEqual(errors, [])

    def test_no_out_optp_hsc2hs_branch_not_stabilized(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w19-no-out-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            odir = out / "tmp"
            odir.mkdir(parents=True)
            auto = out / "autogen"
            auto.mkdir()
            (cwd / "cbits").mkdir()
            (cwd / "cbits" / "utils.c").write_text("int x;\n", encoding="utf-8")
            user = [
                "-c",
                "cbits/utils.c",
                "-odir",
                str(odir),
                "-I" + str(auto),
                "-hide-all-packages",
            ]
            tr = self.mod.transform(user, str(out), str(cwd))
            self.assertEqual(tr.copyback, [])
            # -odir remains absolute under $out (no stabilize on no_out_optp)
            odir_val = next(
                tr.argv[i + 1] for i, a in enumerate(tr.argv) if a == "-odir"
            )
            self.assertTrue(odir_val.startswith(str(out)))


if __name__ == "__main__":
    unittest.main()
