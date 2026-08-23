#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP libffi no_out_optp shadow-rel trace proposal (980000Z; fail-first)."""
from __future__ import annotations

import hashlib
import importlib.util
import io
import json
import os
import stat
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T980000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-no-out-optp-shadow-rel-trace-proposal"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T990000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-no-out-optp-shadow-rel-trace-review"
)
LIBFFI_BASE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T950000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-clib-optp-capture-proposal"
)
CAPTURE970 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T970000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-clib-optp-capture-wire/"
    "captured/libffi-clib-stage2-host-optp-capture.txt"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
FRAGMENT = EV / "proposed_native_ghc_libffi_trace.fragment"
BASE_LIBFFI = LIBFFI_BASE / "proposed_optp_out_stable.py"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
BASE_LIBFFI_SHA = (
    "0b4fe54e70276c9fcc9625af629a871e5ca99e40891e5912aa1eeb800df1a1c1"
)
PROPOSED_SHA = (
    "ef999da9f0f43357a543c422ebb0ccb8416e6556a6bd31931e59295ccaa40d8c"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_srt_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _clear_env() -> None:
    for k in (
        "GHC_JVM_OPTP_CAPTURE",
        "GHC_JVM_OPTP_CAPTURE_V2",
        "GHC_JVM_OPTP_CAPTURE_PATH_TRACE",
        "GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE",
        "GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE",
    ):
        os.environ.pop(k, None)


def _enable_shadow_rel_trace(mod) -> None:
    _clear_env()
    os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
    os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
    os.environ["GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE"] = "1"


def _libffi_c_argv(mod, pkg: Path, out: Path, build: Path) -> list[str]:
    rsp = pkg / "compile.rsp"
    rsp.write_text(
        mod.escape_args(
            [
                "-c",
                "-fPIC",
                "-odir" + str(build),
                "-I" + str(build / "include"),
                "-hide-all-packages",
                "-no-user-package-db",
                "-package-db",
                str(out / "pkgdb"),
                str(pkg / "src" / "java_raw_api.c"),
                "-no-rts",
            ]
        ),
        encoding="utf-8",
    )
    return ["-package-env" + str(out / "env"), "@" + str(rsp)]


class LibffiNoOutOptpShadowRelFailFirstTests(unittest.TestCase):
    def test_live_lacks_shadow_rel_trace(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("OptPShadowRelTrace", src)
        self.assertNotIn("approved_shadow_relative_fail_gate", src)

    def test_proposed_extends_0b4fe54e_libffi_base(self) -> None:
        self.assertEqual(_sha256(BASE_LIBFFI), BASE_LIBFFI_SHA)
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("OptPLibffiTrace v1", src)
        self.assertIn("OptPShadowRelTrace v1", src)
        self.assertIn("ghc_argv_after_transform_rsp", src)

    def test_fragment_sets_shadow_rel_trace(self) -> None:
        text = FRAGMENT.read_text(encoding="utf-8")
        self.assertIn("GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE=1", text)
        self.assertIn("GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE=1", text)

    def test_970000Z_capture_branch_no_out_optp_pinned(self) -> None:
        text = CAPTURE970.read_text(encoding="utf-8")
        self.assertIn("phase=branch name=no_out_optp order=0", text)
        self.assertIn("shadow relative path escapes cwd", text)
        self.assertNotIn("OptPShadowRelTrace", text)


class LibffiNoOutOptpShadowRelGateTests(unittest.TestCase):
    def test_fail_gate_empty_source_dirs(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-srt-")
        try:
            cwd = Path(td.name) / "stage2" / "src" / "libffi-clib-3.5.2"
            cwd.mkdir(parents=True)
            rsp = cwd / ".p-det-optp-out-stable" / "ghc.test.rsp"
            rsp.parent.mkdir(parents=True)
            rsp.write_text("x", encoding="utf-8")
            gate = mod.approved_shadow_relative_fail_gate(
                str(rsp), str(cwd), [], [str(cwd)]
            )
            self.assertEqual(gate, "dest_not_under_approved_shadow")
        finally:
            td.cleanup()

    def test_captured_class_offline_repro(self) -> None:
        mod = _load(PROPOSED)
        _clear_env()
        td = tempfile.TemporaryDirectory(prefix="optp-srt-repro-")
        try:
            root = Path(td.name)
            out = root / "out"
            pkg = root / "stage2" / "src" / "libffi-clib-3.5.2"
            build = root / "stage2" / "build" / "host" / "libffi"
            out.mkdir()
            (out / "pkgdb").mkdir()
            (out / "env").write_text("", encoding="utf-8")
            pkg.mkdir(parents=True)
            build.mkdir(parents=True)
            (pkg / "src").mkdir()
            (pkg / "src" / "java_raw_api.c").write_text("int x;\n", encoding="utf-8")
            os.chmod(pkg, stat.S_IRWXU)
            argv = _libffi_c_argv(mod, pkg, out, build)
            os.chdir(pkg)
            branch, order = mod.resolve_transform_branch(
                mod.expand_response(argv), str(out)
            )
            self.assertEqual(branch, "no_out_optp")
            self.assertEqual(order, 0)
            with self.assertRaises(mod.OptPOutStableError) as ctx:
                mod.ghc_argv_after_transform(
                    argv, str(out), str(pkg), had_response_file=True, created=[]
                )
            self.assertEqual(str(ctx.exception), "shadow relative path escapes cwd")
        finally:
            os.chdir(ROOT)
            td.cleanup()

    def test_shadow_rel_trace_emits_gate_on_failure(self) -> None:
        mod = _load(PROPOSED)
        _enable_shadow_rel_trace(mod)
        td = tempfile.TemporaryDirectory(prefix="optp-srt-trace-")
        try:
            root = Path(td.name)
            out = root / "out"
            pkg = root / "stage2" / "src" / "libffi-clib-3.5.2"
            build = root / "stage2" / "build" / "host" / "libffi"
            out.mkdir()
            (out / "pkgdb").mkdir()
            (out / "env").write_text("", encoding="utf-8")
            pkg.mkdir(parents=True)
            build.mkdir(parents=True)
            (pkg / "src").mkdir()
            (pkg / "src" / "java_raw_api.c").write_text("int x;\n", encoding="utf-8")
            os.chmod(pkg, stat.S_IRWXU)
            argv = _libffi_c_argv(mod, pkg, out, build)
            os.chdir(pkg)
            buf = io.StringIO()
            with redirect_stderr(buf):
                with self.assertRaises(mod.OptPOutStableError):
                    mod.ghc_argv_after_transform(
                        argv, str(out), str(pkg), had_response_file=True, created=[]
                    )
                mod.shadow_rel_trace_flush()
            text = buf.getvalue()
            self.assertIn("OptPShadowRelTrace v1", text)
            self.assertIn("site=ghc_argv_after_transform_rsp", text)
            self.assertIn("gate=dest_not_under_approved_shadow", text)
            self.assertIn("source_dirs_n=0", text)
            self.assertIn("branch=no_out_optp", text)
        finally:
            os.chdir(ROOT)
            _clear_env()
            td.cleanup()

    def test_shadow_rel_trace_requires_capture_v2(self) -> None:
        mod = _load(PROPOSED)
        _clear_env()
        os.environ["GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE"] = "1"
        self.assertFalse(mod.shadow_rel_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        self.assertFalse(mod.shadow_rel_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        self.assertTrue(mod.shadow_rel_trace_enabled())

    def test_semantic_unchanged_when_trace_off(self) -> None:
        base = _load(BASE_LIBFFI)
        prop = _load(PROPOSED)
        _clear_env()
        td = tempfile.TemporaryDirectory(prefix="optp-srt-round-")
        try:
            root = Path(td.name)
            out = root / "out"
            pkg = root / "stage2" / "src" / "libffi-clib-3.5.2"
            build = root / "stage2" / "build" / "host" / "libffi"
            out.mkdir()
            (out / "pkgdb").mkdir()
            (out / "env").write_text("", encoding="utf-8")
            pkg.mkdir(parents=True)
            build.mkdir(parents=True)
            (pkg / "src").mkdir()
            (pkg / "src" / "java_raw_api.c").write_text("int x;\n", encoding="utf-8")
            os.chmod(pkg, stat.S_IRWXU)
            argv = _libffi_c_argv(prop, pkg, out, build)
            os.chdir(pkg)
            for helper in (base, prop):
                with self.assertRaises(helper.OptPOutStableError):
                    helper.ghc_argv_after_transform(
                        argv, str(out), str(pkg), had_response_file=True, created=[]
                    )
        finally:
            os.chdir(ROOT)
            td.cleanup()


class LibffiNoOutOptpShadowRelProposalMetaTests(unittest.TestCase):
    def test_control_flow_documents_site(self) -> None:
        cf = (EV / "control-flow.md").read_text(encoding="utf-8")
        self.assertIn("ghc_argv_after_transform", cf)
        self.assertIn("dest_not_under_approved_shadow", cf)
        self.assertIn("unevaluated", cf.lower())

    def test_review_may_diagnostic_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertFalse(report["verdict"]["semantic_wire_may_proceed"])
        self.assertIn("SHADOW_REL", report["verdict"]["may_wire_scope"].upper())


if __name__ == "__main__":
    unittest.main()
