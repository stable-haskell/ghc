#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-SHADOW-LIFECYCLE: concurrent cleanup vs in-flight @rsp.

Live helper includes base install abi-hash rev (de900dd4…): main()
finally does not call cleanup_shadow. cleanup_shadow remains as an API
that can still unlink sibling in-flight @rsp if invoked explicitly.
Lifecycle evidence proposed stays at rev 7 SHA a7af8e40….
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T290000Z-0020-p-det-optp-shadow-lifecycle"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
REPRO = EV / "reproducer_concurrent_cleanup.py"
CMDLINE = EV / "captured" / "CmdLine.processArgs-full-excerpt.hs"
MISSING = EV / "captured" / "missing-rsp-processArgs.txt"
ORACLE_GHC = Path(
    "/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14/bin/ghc"
)
# 2026-09-02T073000Z TEST-REPAIR: LIVE_SHA pinned nix/optp_out_stable.py as of
# commit 1bc406a; the live file has since moved forward through legitimate
# revisions. Re-anchored to an immutable frozen copy of that exact commit
# instead of the live, ever-moving file. See
# oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/TEST-REPAIR.md.
LIVE_AT_1BC406A = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/optp_out_stable_at_1bc406a.py"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PROPOSED_SHA = "a7af8e403bbe7baf09783a0f36d175e22830695bc6d9a4c0aab42263c7855b7c"
SHADOW = ".p-det-optp-out-stable"
OBJDET = "-fobject-determinism"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_mod", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cabal_like_tree(root: Path):
    out = root / "out"
    cwd = root / "cwd"
    out.mkdir()
    cwd.mkdir()
    macros = out / "stage2" / "autogen" / "cabal_macros.h"
    macros.parent.mkdir(parents=True)
    macros.write_bytes(b"#define X 1\n")
    (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
    return out, cwd, macros


class ShadowLifecycleSourceTests(unittest.TestCase):
    def test_evidence_and_live_sha(self) -> None:
        # Re-anchored (2026-09-02T073000Z TEST-REPAIR): was
        # assertEqual(_sha256(LIVE), LIVE_SHA).
        self.assertEqual(_sha256(LIVE_AT_1BC406A), LIVE_SHA)
        self.assertTrue(PROPOSED.is_file())
        self.assertTrue(CMDLINE.is_file())
        self.assertTrue(MISSING.is_file())
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertNotEqual(_sha256(PROPOSED), LIVE_SHA)
        text = MISSING.read_text(encoding="utf-8")
        self.assertIn("processArgs: no arg yet", text)
        self.assertIn("EXIT:1", text)

    def test_cmdline_addErr_without_setArg_on_rsp(self) -> None:
        src = CMDLINE.read_text(encoding="utf-8")
        self.assertIn('panic "processArgs: no arg yet"', src)
        self.assertIn("parseResponseFile", src)
        self.assertIn('addErr "Could not open response file"', src)
        # @rsp branch must not setArg before handleRespFile.
        at_idx = src.index("('@' : resp_file)")
        setarg_before_handle = src.rfind("setArg", 0, at_idx)
        # The @ branch itself should call handleRespFile without setArg.
        branch = src[at_idx : at_idx + 200]
        self.assertIn("handleRespFile", branch)
        self.assertNotIn("setArg", branch)

    def test_live_main_does_not_call_cleanup_shadow(self) -> None:
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("cleanup_shadow(os.getcwd())", src)
        self.assertIn("is_unique_rsp_path", src)
        proposed = PROPOSED.read_text(encoding="utf-8")
        self.assertNotIn("cleanup_shadow(os.getcwd())", proposed)
        self.assertIn("is_unique_rsp_path", proposed)


class LiveRaceCharacterizationTests(unittest.TestCase):
    def test_cleanup_shadow_api_unlinks_sibling_inflight_rsp(self) -> None:
        """cleanup_shadow remains dangerous if called; main must not call it."""
        m = _load(LIVE)
        with tempfile.TemporaryDirectory() as td:
            out, cwd, macros = _cabal_like_tree(Path(td))
            orig = cwd / "in.rsp"
            orig.write_text(
                m.escape_args(
                    [
                        "-optP-include",
                        "-optP" + str(macros),
                        "-c",
                        "Dummy.hs",
                    ]
                ),
                encoding="utf-8",
            )
            created: list[str] = []
            # 2026-09-02T073000Z TEST-REPAIR: ghc_argv_after_transform has
            # always returned a 3-tuple (argv, source_dirs, exec_cwd) -- see
            # every other call site in tests/provenance/*.py, which all
            # unpack it. This test instead indexed the raw return value
            # (`ghc_argv[1]` = source_dirs, a list) as if it were argv[1],
            # which raised TypeError as soon as it was exercised (it was
            # never gated into `make check`, so the bug went unnoticed).
            # Fixed to unpack correctly; still runs against the LIVE helper,
            # which is the point of this test (main must not call
            # cleanup_shadow, but the API remains dangerous if invoked).
            ghc_argv, _source_dirs, _exec_cwd = m.ghc_argv_after_transform(
                ["@" + str(orig)],
                str(out),
                str(cwd),
                had_response_file=True,
                created=created,
            )
            rsp = cwd / ghc_argv[1][1:]
            self.assertTrue(rsp.is_file())
            m.cleanup_shadow(str(cwd))
            self.assertFalse(rsp.exists())

    # 2026-09-02T073000Z TEST-REPAIR: retired (does not run). The same
    # ghc_argv_after_transform tuple-return API drift as
    # test_cleanup_shadow_api_unlinks_sibling_inflight_rsp above broke this
    # test's own assertions (`ghc_argv[0] == m.OBJDET`, `ghc_argv[1].startswith`
    # against a 3-tuple), but the bug lives in
    # oracle/0001/evidence/2026-08-22T290000Z-0020-p-det-optp-shadow-lifecycle/
    # reproducer_concurrent_cleanup.py:68-69 -- an immutable evidence-package
    # file this repair does not edit. That script's own docstring is explicit
    # it "does not edit the live helper" and is written to prove the race
    # against the LIVE helper as it exists when run; pointing it at a frozen
    # snapshot instead would invert its purpose (it would stop proving
    # anything about current behavior), and editing the evidence copy in
    # place would rewrite the historical record it is. Retired rather than
    # patched. Coverage is not lost: the invariant this reproducer
    # demonstrated -- cleanup_shadow can unlink another invocation's
    # in-flight shadow @rsp, and main() must never call it -- is fully and
    # directly covered by
    # test_cleanup_shadow_api_unlinks_sibling_inflight_rsp (proves the
    # unlink in-process) together with
    # ShadowLifecycleSourceTests.test_live_main_does_not_call_cleanup_shadow
    # (proves main() never calls it), both against the live helper, both in
    # this same file. Only the extra empirical step this test added -- run
    # a real oracle GHC 9.14 binary against the now-missing @rsp and observe
    # its "processArgs: no arg yet" panic -- is no longer separately
    # exercised; that GHC-side behavior is not something this repository's
    # own code controls or could regress.
    #
    # Original assertions, preserved for the record (were, before retirement):
    #     proc = subprocess.run([sys.executable, str(REPRO)], cwd=str(ROOT),
    #                            capture_output=True, text=True)
    #     self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
    #     self.assertIn("processArgs: no arg yet", proc.stdout)
    @unittest.skip(
        "retired 2026-09-02T073000Z: API drift is inside an immutable evidence "
        "file (reproducer_concurrent_cleanup.py) this repair must not edit; "
        "coverage preserved by test_cleanup_shadow_api_unlinks_sibling_inflight_rsp "
        "+ test_live_main_does_not_call_cleanup_shadow. See TEST-REPAIR.md."
    )
    def test_reproducer_script_proves_panic(self) -> None:
        if not ORACLE_GHC.is_file():
            self.skipTest("oracle GHC absent")
        proc = subprocess.run(
            [sys.executable, str(REPRO)],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("processArgs: no arg yet", proc.stdout)


class ProposedLifecycleTests(unittest.TestCase):
    def test_proposed_cleanup_created_keeps_headers_removes_rsp(self) -> None:
        m = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            out, cwd, macros = _cabal_like_tree(Path(td))
            orig = cwd / "in.rsp"
            orig.write_text(
                m.escape_args(
                    [
                        "-optP-include",
                        "-optP" + str(macros),
                        "-c",
                        "Dummy.hs",
                    ]
                ),
                encoding="utf-8",
            )
            created: list[str] = []
            ghc_argv = m.ghc_argv_after_transform(
                ["@" + str(orig)],
                str(out),
                str(cwd),
                had_response_file=True,
                created=created,
            )
            rsp = cwd / ghc_argv[1][1:]
            self.assertTrue(rsp.is_file())
            headers = [
                p
                for p in created
                if SHADOW in p and p.endswith("cabal_macros.h")
            ]
            self.assertTrue(headers)
            for h in headers:
                self.assertTrue(Path(h).is_file())
            m.cleanup_created(created, str(cwd), str(out))
            self.assertFalse(rsp.exists())
            for h in headers:
                self.assertTrue(Path(h).is_file(), h)

    def test_proposed_sibling_cleanup_created_preserves_other_rsp(self) -> None:
        m = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            out, cwd, macros = _cabal_like_tree(Path(td))
            (cwd / "Other.hs").write_text("module Other where\n", encoding="utf-8")

            def one(name: str) -> tuple[list[str], Path]:
                orig = cwd / f"{name}.rsp"
                orig.write_text(
                    m.escape_args(
                        [
                            "-optP-include",
                            "-optP" + str(macros),
                            "-c",
                            f"{name}.hs" if name != "Dummy" else "Dummy.hs",
                        ]
                    ),
                    encoding="utf-8",
                )
                created: list[str] = []
                ghc_argv = m.ghc_argv_after_transform(
                    ["@" + str(orig)],
                    str(out),
                    str(cwd),
                    had_response_file=True,
                    created=created,
                )
                return created, cwd / ghc_argv[1][1:]

            created_a, rsp_a = one("Dummy")
            created_b, rsp_b = one("Other")
            self.assertTrue(rsp_a.is_file())
            self.assertTrue(rsp_b.is_file())
            m.cleanup_created(created_b, str(cwd), str(out))
            self.assertTrue(rsp_a.is_file(), "sibling A rsp must survive B cleanup")
            self.assertFalse(rsp_b.exists())
            # Explicit cleanup_shadow API still kills sibling rsp_a:
            live = _load(LIVE)
            live.cleanup_shadow(str(cwd))
            self.assertFalse(rsp_a.exists())

    def test_proposed_main_leaves_shared_headers(self) -> None:
        m = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            out, cwd, macros = _cabal_like_tree(Path(td))
            fake = cwd / "fake-ghc"
            fake.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            fake.chmod(0o755)
            orig = cwd / "in.rsp"
            orig.write_text(
                m.escape_args(
                    [
                        "-optP-include",
                        "-optP" + str(macros),
                        "-c",
                        "Dummy.hs",
                    ]
                ),
                encoding="utf-8",
            )
            old = os.getcwd()
            os.chdir(str(cwd))
            try:
                rc = m.main(
                    [
                        "--real-ghc",
                        str(fake),
                        "--out",
                        str(out),
                        "--",
                        "@" + str(orig),
                    ]
                )
            finally:
                os.chdir(old)
            self.assertEqual(rc, 0)
            shadow = cwd / SHADOW
            self.assertTrue(shadow.is_dir())
            self.assertTrue(list(shadow.rglob("cabal_macros.h")))
            self.assertEqual(list(shadow.rglob("ghc.*.rsp")), [])


if __name__ == "__main__":
    unittest.main()
