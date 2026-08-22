#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-PATH-TRACE proposal tests (770000Z; fail-first on live)."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import stat
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T770000Z-0020-p-det-optp-stage2-cabal-syntax-path-trace-proposal"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T780000Z-0020-p-det-optp-stage2-cabal-syntax-path-trace-review"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
PROPOSED_SHA = (
    "8436b95e8db9e61966c7d66a796474a3eeacedfd502dbbdc0166760ab1b436c7"
)
BASE_COMBINED_SHA = (
    "d55edb4abd469eda1ebeb9ba43f3ef65b4f7d184abf7e7d2cea3e22295be6e17"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_pt_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _clear_trace_env() -> None:
    for k in (
        "GHC_JVM_OPTP_CAPTURE",
        "GHC_JVM_OPTP_CAPTURE_V2",
        "GHC_JVM_OPTP_CAPTURE_PATH_TRACE",
    ):
        os.environ.pop(k, None)


class PathTraceProposalFailFirstTests(unittest.TestCase):
    def test_live_unchanged_no_path_trace(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_PATH_TRACE", src)
        self.assertNotIn("OptPPathTrace", src)
        self.assertNotIn("path_trace_enabled", src)
        self.assertNotIn("optpCaptureBuild", LIVE_NIX.read_text(encoding="utf-8"))
        self.assertNotIn("native-ghc-capture", FLAKE.read_text(encoding="utf-8"))

    def test_proposed_pins_and_extends_combined(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("path_trace_enabled", src)
        self.assertIn("OptPPathTrace v1", src)
        self.assertIn("GHC_JVM_OPTP_CAPTURE_PATH_TRACE", src)
        self.assertIn("library_make_shadow_root", src)
        self.assertIn("collect_dir_flag_candidates", src)
        # Combined semantic retained (not live de900dd4)
        self.assertNotEqual(PROPOSED_SHA, LIVE_SHA)
        combined = ROOT / (
            "oracle/0001/evidence/"
            "2026-08-22T740000Z-0020-p-det-optp-stage2-cabal-syntax-make-investigation/"
            "proposed_optp_out_stable.py"
        )
        self.assertEqual(_sha256(combined), BASE_COMBINED_SHA)

    def test_path_trace_off_by_default(self) -> None:
        mod = _load(PROPOSED)
        _clear_trace_env()
        self.assertFalse(mod.path_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        self.assertFalse(mod.path_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        self.assertFalse(mod.path_trace_enabled())

    def test_path_trace_requires_v2_layer(self) -> None:
        mod = _load(PROPOSED)
        _clear_trace_env()
        os.environ["GHC_JVM_OPTP_CAPTURE_PATH_TRACE"] = "1"
        self.assertFalse(mod.path_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        self.assertFalse(mod.path_trace_enabled())

    def test_trace_line_format_and_redaction(self) -> None:
        mod = _load(PROPOSED)
        _clear_trace_env()
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_PATH_TRACE"] = "1"
        mod.path_trace_reset()
        mod.path_trace_begin_invocation()
        try:
            with tempfile.TemporaryDirectory() as td:
                secret = os.path.join(td, "password-leak-dir")
                os.mkdir(secret)
                mod.path_trace_emit(
                    evt="candidate",
                    role="test",
                    raw=secret,
                    cwd=td,
                    roots=[td],
                )
                mod.path_trace_flush()
            # capture stderr via buffer
            mod.path_trace_reset()
            mod.path_trace_begin_invocation()
            with tempfile.TemporaryDirectory() as td:
                mod.path_trace_emit(evt="cwd_role", role="process_cwd", raw=td, cwd=td, roots=[td])
                buf: list[str] = []
                orig = mod._PATH_TRACE_BUFFER[:]
                mod._PATH_TRACE_BUFFER.clear()
                mod.path_trace_emit(evt="cwd_role", role="process_cwd", raw=td, cwd=td, roots=[td])
                line = mod._PATH_TRACE_BUFFER[0]
                self.assertTrue(line.startswith("OptPPathTrace v1 "))
                self.assertIn("ord=1", line)
                self.assertIn("topo=", line)
                self.assertIn("topo_h=", line)
                self.assertNotIn("password", line)
                self.assertNotIn("/nix/store/", line)
        finally:
            _clear_trace_env()

    def test_topo_hash_stable_for_same_topology(self) -> None:
        mod = _load(PROPOSED)
        a = "/nix/store/abc123hash-ghc-jvm/stage2/build/host/pkg/build"
        b = "/nix/store/xyz789other-ghc-jvm/stage2/build/host/pkg/build"
        self.assertEqual(mod.topo_suffix(a), mod.topo_suffix(b))
        self.assertEqual(mod.topo_hash(a), mod.topo_hash(b))

    def test_multi_candidate_all_non_writable_rejects(self) -> None:
        mod = _load(PROPOSED)
        _clear_trace_env()
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_PATH_TRACE"] = "1"
        mod.path_trace_reset()
        try:
            with tempfile.TemporaryDirectory() as td:
                out = os.path.join(td, "out")
                os.mkdir(out)
                build = os.path.join(td, "build")
                os.mkdir(build)
                os.chmod(td, 0o555)
                os.chmod(build, 0o555)
                expanded = [
                    "--make",
                    "-fbuilding-cabal-package",
                    "-XNoImplicitPrelude",
                    "-outputdir",
                    build,
                    "-odir",
                    build,
                ]
                roots = mod.writable_roots(td, out)
                mod.path_trace_begin_invocation()
                with self.assertRaises(mod.OptPOutStableError) as ctx:
                    mod.library_make_shadow_root(td, expanded, out, roots)
                self.assertEqual(str(ctx.exception), "source dir is not writable")
                reject = [ln for ln in mod._PATH_TRACE_BUFFER if "evt=reject" in ln]
                self.assertTrue(reject)
                self.assertIn("branch=no_writable_candidate", reject[-1])
        finally:
            _clear_trace_env()

    def test_writable_outputdir_selected_when_cwd_readonly(self) -> None:
        mod = _load(PROPOSED)
        _clear_trace_env()
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_PATH_TRACE"] = "1"
        mod.path_trace_reset()
        try:
            with tempfile.TemporaryDirectory() as td:
                out = os.path.join(td, "out")
                os.mkdir(out)
                build = os.path.join(td, "build")
                os.mkdir(build)
                os.chmod(td, 0o555)
                expanded = [
                    "--make",
                    "-fbuilding-cabal-package",
                    "-XNoImplicitPrelude",
                    "-outputdir",
                    build,
                    "-odir",
                    build,
                ]
                roots = mod.writable_roots(td, out)
                mod.path_trace_begin_invocation()
                chosen = mod.library_make_shadow_root(td, expanded, out, roots)
                self.assertEqual(os.path.realpath(chosen), os.path.realpath(build))
                selected = [ln for ln in mod._PATH_TRACE_BUFFER if "evt=selected" in ln]
                self.assertTrue(selected)
        finally:
            _clear_trace_env()

    def test_materialize_reject_branch_not_writable(self) -> None:
        mod = _load(PROPOSED)
        _clear_trace_env()
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_PATH_TRACE"] = "1"
        mod.path_trace_reset()
        try:
            with tempfile.TemporaryDirectory() as td:
                out = os.path.join(td, "out")
                os.mkdir(out)
                macro = os.path.join(out, "cabal_macros.h")
                Path(macro).write_text("x", encoding="utf-8")
                ro = os.path.join(td, "ro")
                os.mkdir(ro)
                os.chmod(ro, 0o555)
                roots = mod.writable_roots(td, out)
                mod.path_trace_begin_invocation()
                with self.assertRaises(mod.OptPOutStableError):
                    mod.materialize_one(macro, out, ro, roots, cwd=td)
                reject = [ln for ln in mod._PATH_TRACE_BUFFER if "evt=reject" in ln]
                self.assertIn("branch=dest_root_not_writable", reject[-1])
        finally:
            _clear_trace_env()

    def test_symlink_candidate_raw_ne_real(self) -> None:
        mod = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            target = os.path.join(td, "real")
            os.mkdir(target)
            link = os.path.join(td, "link")
            os.symlink(target, link)
            st = mod.path_stat_fields(link, td, [td])
            self.assertEqual(st["symlink"], "1")
            self.assertEqual(st["raw_eq_real"], "0")

    def test_relative_path_resolved_against_cwd(self) -> None:
        mod = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            sub = os.path.join(td, "sub")
            os.mkdir(sub)
            st = mod.path_stat_fields("sub", td, [td])
            self.assertEqual(st["exists"], "1")
            self.assertEqual(st["is_dir"], "1")

    def test_collect_dir_flag_candidates_order(self) -> None:
        mod = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            a = os.path.join(td, "a")
            b = os.path.join(td, "b")
            os.mkdir(a)
            os.mkdir(b)
            expanded = [
                "-outputdir",
                a,
                "-hidir",
                b,
                "-odir",
                a,
            ]
            found = mod.collect_dir_flag_candidates(expanded, td)
            flags = [f for f, _ in found]
            self.assertEqual(flags, ["outputdir", "hidir", "odir"])

    def test_measurements_and_fragment_scoped(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["wired"])
        self.assertEqual(m["proposed_helper_sha256"], PROPOSED_SHA)
        frag = (EV / "proposed_native_ghc_path_trace.fragment").read_text(encoding="utf-8")
        self.assertIn("GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1", frag)
        self.assertIn("GHC_JVM_OPTP_CAPTURE_V2=1", frag)

    def test_review_may_path_trace_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertIn("PATH_TRACE", report["verdict"]["may_wire_scope"].upper())
        self.assertFalse(report["verdict"]["semantic_wire_may_proceed"])


if __name__ == "__main__":
    unittest.main()
