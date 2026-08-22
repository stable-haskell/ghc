#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-H2010-PROBE-TRACE proposal tests (840000Z; fail-first on live).

Diagnostic-only: OptPH2010ProbeTrace v1 under GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE=1.
Distinguishes predicate mismatch from post-match failure without semantic change.
"""
from __future__ import annotations

import hashlib
import importlib.util
import io
import json
import os
import stat
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T840000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-probe-trace-proposal"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T850000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-probe-trace-review"
)
SEM = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T810000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-semantic"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
BASE_SEM = SEM / "proposed_optp_out_stable.py"
MODULES = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic/"
    "verified/module-list-140.txt"
)
EXPANDED_SHAPE = SEM / "verified/expanded-shape.json"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
BASE_SEM_SHA = (
    "a95fd399e69322fd4f0e85d2f937343697c645e515b6c27ffdb7b01e48209ee6"
)
PROPOSED_SHA = (
    "5a7469c96fcd777d31da3b5767a442bc615c7c14f844670866303343fb2cea88"
)
CABAL_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_h2010pt_" + path.stem, path)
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
        "GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE",
    ):
        os.environ.pop(k, None)


def _enable_h2010_trace(mod) -> None:
    _clear_env()
    os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
    os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
    os.environ["GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE"] = "1"
    mod.path_trace_reset()


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _tree():
    td = tempfile.TemporaryDirectory(prefix="optp-h2010pt-")
    root = Path(td.name)
    out = root / "out"
    pkg = root / "pkg"
    build = pkg / "build"
    out.mkdir()
    pkg.mkdir()
    build.mkdir()
    macros = out / CABAL_SUFFIX
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET_CABAL_SYNTAX 1\n")
    (out / "pkgdb").mkdir()
    return td, out, pkg, build, macros


def _haskell2010_head(macros: Path, out: Path, build: Path, pkgdb: Path) -> list[str]:
    od = str(build)
    head = [
        "-package-env" + str(out / "package-env"),
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir" + od,
        "-odir" + od,
        "-hidir" + od,
        "-hiedir" + od,
        "-stubdir" + od,
        "-i/s1",
        "-i/s2",
        "-i/s3",
        "-i/s4",
        "-i/s5",
        "-I/i1",
        "-I/i2",
        "-I/i3",
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "Cabal-syntax-3.17.0.0-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db",
        str(pkgdb),
        "-package-db",
        str(out / "pkgdb2"),
    ]
    for i in range(16):
        head.extend(["-package-id", f"dep{i}-1.0-inplace"])
    head.extend(
        [
            "-i/extra1",
            "-XHaskell2010",
            "-Wall",
            "-fno-ignore-asserts",
            "-Wtabs",
            "-Wincomplete-uni-patterns",
            "-Wincomplete-record-updates",
            "-Wno-unticked-promoted-constructors",
            "-Wcompat",
            "-Wnoncanonical-monad-instances",
            "-fhide-source-paths",
            "-j",
            "-optc/cflags",
            "-ghcversion-file/version",
            "-O0",
        ]
    )
    return head


def _haskell2010_argv_rsp(
    macros: Path, out: Path, build: Path, pkgdb: Path, modules: list[str], pkg: Path, mod
) -> list[str]:
    head = _haskell2010_head(macros, out, build, pkgdb)
    rsp = pkg / "modules.rsp"
    rsp.write_text(mod.escape_args(modules), encoding="utf-8")
    return head + ["@" + str(rsp)]


class H2010ProbeTraceProposalTests(unittest.TestCase):
    def test_live_unchanged_no_h2010_probe_trace(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE", src)
        self.assertNotIn("OptPH2010ProbeTrace", src)
        self.assertNotIn("h2010_probe_trace_enabled", src)

    def test_proposed_extends_a95fd399_semantic(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertEqual(_sha256(BASE_SEM), BASE_SEM_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("is_cabal_library_make_haskell2010_optp_probe", src)
        self.assertIn("OptPH2010ProbeTrace v1", src)
        self.assertIn("GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE", src)
        self.assertIn("path_trace_enabled", src)

    def test_h2010_trace_off_by_default_and_requires_v2(self) -> None:
        mod = _load(PROPOSED)
        _clear_env()
        self.assertFalse(mod.h2010_probe_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE"] = "1"
        self.assertFalse(mod.h2010_probe_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        self.assertFalse(mod.h2010_probe_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        self.assertTrue(mod.h2010_probe_trace_enabled())

    def test_predicate_line_format_redaction_and_cap(self) -> None:
        mod = _load(PROPOSED)
        _enable_h2010_trace(mod)
        mod.path_trace_begin_invocation()
        secret = "/nix/store/secret-password-hash/pkg"
        mod.h2010_probe_trace_record_predicate(
            ["--make", "-fbuilding-cabal-package"],
            "/nix/store/out",
            ["--make"],
        )
        for _ in range(70):
            mod.h2010_probe_trace_emit(
                mod.H2010_PROBE_TRACE_PREFIX + " ord=1 phase=pad filler=1"
            )
        self.assertLessEqual(len(mod._H2010_PROBE_TRACE_BUFFER), mod.MAX_H2010_PROBE_TRACE_LINES)
        line = mod._H2010_PROBE_TRACE_BUFFER[0]
        self.assertTrue(line.startswith("OptPH2010ProbeTrace v1 "))
        self.assertIn("phase=predicate", line)
        self.assertIn("h2010_probe=", line)
        self.assertIn("fail_clause=", line)
        self.assertNotIn("password", line)

    def test_exact_215_token_rsp_predicate_matches_probe(self) -> None:
        mod = _load(PROPOSED)
        shape = json.loads(EXPANDED_SHAPE.read_text(encoding="utf-8"))
        self.assertEqual(shape["expanded_token_count"], 215)
        self.assertEqual(shape["leftover_module_count"], 140)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names(), pkg, mod
            )
            expanded = mod.expand_response(argv)
            self.assertEqual(len(expanded), 215)
            self.assertTrue(
                mod.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
            _enable_h2010_trace(mod)
            mod.path_trace_begin_invocation()
            clauses = mod.h2010_probe_clause_snapshot(expanded, str(out), argv)
            self.assertEqual(clauses["mod"], 140)
            self.assertEqual(clauses["rsp"], 1)
            self.assertEqual(clauses["n"], 215)
            mod.h2010_probe_trace_record_predicate(expanded, str(out), argv)
            pred = mod._H2010_PROBE_TRACE_BUFFER[0]
            self.assertIn("h2010_probe=1", pred)
            self.assertIn("fail_clause=none", pred)
            self.assertIn("mod=140", pred)
            self.assertIn("n=215", pred)
            self.assertIn("rsp=1", pred)
        finally:
            _clear_env()
            td.cleanup()

    def test_one_clause_false_each(self) -> None:
        mod = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names(), pkg, mod
            )
            expanded = mod.expand_response(argv)
            cases = [
                ("make", lambda e: [x for x in e if x != "--make"]),
                ("building_cabal", lambda e: [x for x in e if x != "-fbuilding-cabal-package"]),
                ("haskell2010", lambda e: [x for x in e if x != "-XHaskell2010"]),
                ("nip_present", lambda e: e + ["-XNoImplicitPrelude"]),
                ("no_hs_main", lambda e: e + ["-no-hs-main"]),
                ("hide_all", lambda e: [x for x in e if x != "-hide-all-packages"]),
                ("optp_include", lambda e: [x for x in e if x != "-optP-include"]),
                ("out_macro", lambda e: [x for x in e if not x.startswith("-optP") or x == "-optP-include"]),
                ("outputdir_or_odir", lambda e: [x for x in e if not x.startswith("-outputdir") and not x.startswith("-odir")]),
                ("mod_zero", lambda e: [x for x in e if not mod.looks_like_module_name(x)]),
                ("forbidden_mode", lambda e: e + ["-E"]),
                ("query_token", lambda e: e + ["--numeric-version"]),
            ]
            fail_map = {"forbidden_mode": "forbidden_absent", "query_token": "query_absent"}
            for expect_fail, mut in cases:
                with self.subTest(fail=expect_fail):
                    mutated = mut(list(expanded))
                    self.assertFalse(
                        mod.is_cabal_library_make_haskell2010_optp_probe(mutated, str(out))
                    )
                    snap = mod.h2010_probe_clause_snapshot(mutated, str(out), argv)
                    self.assertEqual(
                        mod.h2010_probe_first_fail_clause(snap),
                        fail_map.get(expect_fail, expect_fail),
                    )
        finally:
            td.cleanup()

    def test_branch_order_h2010_before_identify(self) -> None:
        mod = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names(), pkg, mod
            )
            expanded = mod.expand_response(argv)
            branch, order = mod.resolve_transform_branch(expanded, str(out))
            self.assertEqual(branch, "h2010_library_make")
            self.assertEqual(order, 4)
            nip = [x if x != "-XHaskell2010" else "-XNoImplicitPrelude" for x in expanded]
            branch2, order2 = mod.resolve_transform_branch(nip, str(out))
            self.assertEqual(branch2, "nip_library_make")
            self.assertEqual(order2, 3)
            self.assertLess(order2, order)
        finally:
            td.cleanup()

    def test_mismatch_predicate_vs_identify_branch(self) -> None:
        mod = _load(PROPOSED)
        _enable_h2010_trace(mod)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names(), pkg, mod
            )
            bad = list(argv)
            bad = [x for x in bad if x != "-XHaskell2010"]
            os.chdir(pkg)
            with self.assertRaises(mod.OptPOutStableError):
                mod.transform(bad, str(out), str(pkg))
            pred = [ln for ln in mod._H2010_PROBE_TRACE_BUFFER if "phase=predicate" in ln][0]
            branch = [ln for ln in mod._H2010_PROBE_TRACE_BUFFER if "phase=branch" in ln][0]
            self.assertIn("h2010_probe=0", pred)
            self.assertIn("fail_clause=haskell2010", pred)
            self.assertIn("name=identify_source_dirs", branch)
            self.assertIn("order=6", branch)
        finally:
            os.chdir(ROOT)
            td.cleanup()
            _clear_env()

    def test_match_h2010_branch_and_shadow_selected(self) -> None:
        mod = _load(PROPOSED)
        _enable_h2010_trace(mod)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names(), pkg, mod
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            os.chdir(pkg)
            result = mod.transform(argv, str(out), str(pkg))
            self.assertFalse(result.passthrough)
            branch = [ln for ln in mod._H2010_PROBE_TRACE_BUFFER if "phase=branch" in ln][0]
            self.assertIn("name=h2010_library_make", branch)
            shadow = [ln for ln in mod._H2010_PROBE_TRACE_BUFFER if "phase=shadow" in ln]
            self.assertTrue(any("branch=writable" in ln for ln in shadow))
            self.assertNotIn("/nix/store/", " ".join(mod._H2010_PROBE_TRACE_BUFFER))
        finally:
            os.chdir(ROOT)
            td.cleanup()
            _clear_env()

    def test_post_match_shadow_reject_when_probe_matches(self) -> None:
        mod = _load(PROPOSED)
        _enable_h2010_trace(mod)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names(), pkg, mod
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            os.chmod(build, stat.S_IRUSR | stat.S_IXUSR)
            os.chdir(pkg)
            with self.assertRaises(mod.OptPOutStableError) as ctx:
                mod.transform(argv, str(out), str(pkg))
            self.assertEqual(str(ctx.exception), "source dir is not writable")
            pred = [ln for ln in mod._H2010_PROBE_TRACE_BUFFER if "phase=predicate" in ln][0]
            branch = [ln for ln in mod._H2010_PROBE_TRACE_BUFFER if "phase=branch" in ln][0]
            shadow = [ln for ln in mod._H2010_PROBE_TRACE_BUFFER if "phase=shadow" in ln]
            self.assertIn("h2010_probe=1", pred)
            self.assertIn("name=h2010_library_make", branch)
            self.assertTrue(
                any("library_make_shadow" in ln and "no_writable_candidate" in ln for ln in shadow)
            )
        finally:
            os.chdir(ROOT)
            td.cleanup()
            _clear_env()

    def test_semantic_round_trip_unchanged_when_trace_off(self) -> None:
        base = _load(BASE_SEM)
        prop = _load(PROPOSED)
        _clear_env()
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names(), pkg, prop
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            os.chdir(pkg)
            rb = base.transform(argv, str(out), str(pkg))
            rp = prop.transform(argv, str(out), str(pkg))
            self.assertEqual(rb.argv, rp.argv)
            self.assertEqual(rb.source_dirs, rp.source_dirs)
            self.assertEqual(rb.passthrough, rp.passthrough)
        finally:
            os.chdir(ROOT)
            td.cleanup()

    def test_flush_on_capture_error_path(self) -> None:
        mod = _load(PROPOSED)
        _enable_h2010_trace(mod)
        mod.path_trace_begin_invocation()
        mod.h2010_probe_trace_record_predicate(["--make"], "/out", ["--make"])
        buf = io.StringIO()
        with redirect_stderr(buf):
            mod.h2010_probe_trace_flush()
        self.assertIn("OptPH2010ProbeTrace v1", buf.getvalue())
        self.assertEqual(mod._H2010_PROBE_TRACE_BUFFER, [])

    def test_measurements_and_capture_plan(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["wired"])
        self.assertEqual(m["proposed_helper_sha256"], PROPOSED_SHA)
        self.assertEqual(m["base_semantic_helper_sha256"], BASE_SEM_SHA)
        frag = (EV / "proposed_native_ghc_h2010_probe_trace.fragment").read_text(
            encoding="utf-8"
        )
        self.assertIn("GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE=1", frag)
        self.assertIn("GHC_JVM_OPTP_CAPTURE_V2=1", frag)
        plan = (EV / "capture-plan.md").read_text(encoding="utf-8")
        self.assertIn("restore", plan.lower())
        self.assertIn("de900dd4", plan)

    def test_review_may_diagnostic_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertFalse(report["verdict"]["semantic_wire_may_proceed"])
        self.assertIn("H2010_PROBE_TRACE", report["verdict"]["may_wire_scope"].upper())
        self.assertIn("5a7469c9", report["verdict"]["may_wire_scope"])


if __name__ == "__main__":
    unittest.main()
