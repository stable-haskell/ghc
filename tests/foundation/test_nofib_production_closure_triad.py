#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (simplified): run_campaign preflight only, once.

Regression (job-1943): exe:ghc compiled against the plain closure-less
boot jar. The retained fix overreached: per-compile ensure, basename
short-circuit, global/stat cache, sha256 sidecar, and a duplicate shell
builder in nofib.sh. Simplified contract:

- ``run_campaign`` (cheap exe+boot preflight early; expensive ensure
  only after signal-handler/selector/toolchain validation, before
  ``work_root``) is the ONLY caller of
  ``ensure_combined_production_boot_jar``; direct
  ``compile_jvm``/``_compile_jvm_exe_ghc`` keeps its original
  ``resolve_production_boot_jar`` behaviour unchanged.
- No basename bypass: an arbitrary file named
  ``production-boot-closure.jar`` is a plain input, never accepted as-is.
- No global cache, stat signatures, or digest sidecar; the existing
  closure builders' own validation/stamps are relied on, and combine
  always runs fresh into campaign-private scratch under the build root.
- Original ``GHC_JVM_PRODUCTION_BOOT_JAR`` env restored on all exits
  (ensure failure and campaign return alike). No fallback anywhere.
- ``scripts/nofib.sh`` carries no duplicate closure builder.
"""
from __future__ import annotations

import contextlib
import json
import os
import subprocess
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPT = REPO / "scripts" / "run_nofib.py"
NOFIB_SH = REPO / "scripts" / "nofib.sh"
sys.path.insert(0, str(REPO / "scripts"))
sys.path.insert(0, str(REPO / "benchmarks" / "harness"))

import run_nofib as rn  # noqa: E402


def _fake_jar(path: Path, payload: bytes) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(b"PK\x03\x04" + payload)
    return path


class _FakeDriver:
    captured: dict = {}

    def __init__(self, entry=None, production_boot_jar=None, **_kw):
        type(self).captured = {"entry": entry,
                               "production_boot_jar": production_boot_jar}

    def start(self):
        pass

    def compile(self, sources, out_jar, opt=None, **_kw):
        type(self).captured["opt"] = opt
        Path(out_jar).write_bytes(b"prog")
        jar = str(type(self).captured["production_boot_jar"])
        return {"provenance": {"production_boot_jar": jar,
                               "production_boot_sha256": "x" * 64}}


class ProductionClosureTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="nfclosure-")
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.build_root = self.root / ".build"
        self.closure_dir = self.build_root / "testsuite-closure"
        self.closure_dir.mkdir(parents=True)
        self.boot = _fake_jar(self.build_root / "production-boot.jar", b"boot")
        self.exe = self.root / "stage1" / "ghc"
        self.exe.parent.mkdir()
        self.exe.write_bytes(b"exe")
        self.calls: list[str] = []
        self.env = {rn.PRODUCTION_BOOT_JAR_ENV: str(self.boot)}

        def fake_combine(boot, closure, output):
            self.calls.append(f"combine:{Path(boot).name}:{Path(closure).name}")
            _fake_jar(Path(output), b"combined")
            return Path(output)

        def fake_validate(path):
            self.calls.append(f"validate:{Path(path).name}")
            return {"GHC.Internal.Show"}

        def fake_runner(original, exe, build_root):
            self.calls.append("run-builders")
            return _fake_jar(Path(build_root) / "testsuite-closure"
                             / "closure-archive.jar", b"closure")

        self.runner = fake_runner
        for p in [
            mock.patch.object(rn, "resolve_production_boot_jar",
                              lambda environ=None: self.boot),
            mock.patch.object(rn, "resolve_exe_ghc", lambda *a, **k: self.exe),
            mock.patch.object(rn, "validate_installed_link_archive",
                              fake_validate),
            mock.patch.object(rn, "combine_boot_closure", fake_combine),
        ]:
            p.start()
            self.addCleanup(p.stop)

    def ensure(self, env=None):
        return rn.ensure_combined_production_boot_jar(
            environ=self.env if env is None else env,
            build_root=self.build_root, _runner=self.runner)

    # --- campaign mock world (valid args, cheap preflight succeeds) ----
    def _valid_args(self, categories="imaginary"):
        return rn.build_parser().parse_args([
            "--backend-driver", "exe-ghc", "--categories", categories,
            "--only", "anna", "--forks", "1",
            "--out", str(self.root / "out.json"),
            "--report", str(self.root / "report.md")])

    def _campaign_stack(self, events, ensure, *, selected=True):
        bench = types.SimpleNamespace(name="anna", category="imaginary")
        chosen = [bench] if selected else []
        ok_record = {"benchmark": "anna", "category": "imaginary",
                     "ok": True, "status": "ok", "native_ms_median": 1,
                     "jvm_ms_median": 2, "native_inner_ms": None,
                     "jvm_inner_ms": None, "native_runs": [],
                     "jvm_runs": [], "native_compile": {}, "jvm_compile": {}}

        def rec(name, ret):
            def fn(*a, **k):
                events.append(name)
                return ret
            return fn

        stack = contextlib.ExitStack()
        patches = [
            mock.patch.object(rn, "resolve_exe_ghc",
                              rec("resolve_exe_ghc", self.exe)),
            mock.patch.object(rn, "resolve_production_boot_jar",
                              rec("resolve_production_boot_jar", self.boot)),
            mock.patch.object(rn, "install_signal_handlers",
                              rec("install_signal_handlers", None)),
            mock.patch.object(rn, "discover_nofib_root",
                              rec("discover_nofib_root", self.root)),
            mock.patch.object(rn, "discover_benchmarks",
                              rec("discover_benchmarks", [bench])),
            mock.patch.object(rn, "select_benchmarks",
                              rec("select_benchmarks", chosen)),
            mock.patch.object(rn, "resolve_toolchain",
                              rec("resolve_toolchain", Path("ghc"))),
            mock.patch.object(rn, "parse_jvm_extra_flags",
                              rec("parse_jvm_extra_flags", [])),
            mock.patch.object(rn, "resolve_java_for_variant",
                              rec("resolve_java_for_variant",
                                  (Path("java"), Path("jdk")))),
            mock.patch.object(rn, "resolve_suite_aot",
                              rec("resolve_suite_aot", (None, None, None))),
            mock.patch.object(rn, "build_suite_aot_block", lambda *a, **k: {}),
            mock.patch.object(rn, "ensure_combined_production_boot_jar",
                              ensure),
            mock.patch.object(rn, "run_benchmark",
                              rec("run_benchmark", ok_record)),
            mock.patch.object(rn, "collect_provenance",
                              lambda *a, **k: {"exe_ghc": {
                                  "production_boot_jar_sha256":
                                      "sha256:" + "b" * 64}}),
            mock.patch.object(rn, "git_provenance", lambda: {}),
            mock.patch.object(rn, "summarize", lambda records: {}),
            mock.patch.object(rn, "summarize_inner", lambda records: {}),
            mock.patch.object(rn, "build_nofib_provenance",
                              lambda *a, **k: {}),
            mock.patch.object(rn, "write_report", lambda *a, **k: None),
        ]
        for patch in patches:
            stack.enter_context(patch)
        return stack

    def _combined(self):
        return _fake_jar(
            self.build_root / "nofib-production-closure-test"
            / rn.COMBINED_BOOT_JAR_NAME, b"combined")

    # --- regression: campaign-only preflight, direct path unchanged -----
    def test_regression_preflight_once_after_selection_not_in_direct(self):
        text = SCRIPT.read_text()
        self.assertEqual(text.count("ensure_combined_production_boot_jar()"), 1)
        impl = text[text.index("def _run_campaign_impl("):
                      text.index("def build_parser(")]
        order = ["resolve_exe_ghc()", "install_signal_handlers()",
                 "discover_nofib_root", "unknown category",
                 "select_benchmarks", "resolve_toolchain",
                 "resolve_java_for_variant",
                 "ensure_combined_production_boot_jar()",
                 "work_root = Path(tempfile.mkdtemp"]
        idx = [impl.index(marker) for marker in order]
        self.assertEqual(idx, sorted(idx), list(zip(order, idx)))
        self.assertLess(impl.index("ensure_combined_production_boot_jar()"),
                        impl.index("for bench in benchmarks:"))
        # Provenance: original path next to its sha, combined ephemeral.
        self.assertIn(
            'provenance_stamp["original_production_boot_jar"] = str(original)\n'
            '        provenance_stamp["original_production_boot_jar_sha256"]',
            impl)
        self.assertIn('provenance_stamp["production_boot_jar_ephemeral"]', impl)
        direct = text[text.index("def _compile_jvm_exe_ghc("):
                      text.index("def compile_jvm(")]
        self.assertNotIn("ensure_combined_production_boot_jar", direct)
        self.assertIn("resolve_production_boot_jar()", direct)
        self.assertFalse(hasattr(rn, "_COMBINED_BOOT_CACHE"))
        self.assertFalse(hasattr(rn, "_stat_sig"))
        self.assertFalse(hasattr(rn, "COMBINED_BOOT_DIGEST_NAME"))

    def test_regression_direct_compile_uses_env_jar_without_builders(self):
        plan = {"roots": [], "main": self.root / "Main.hs"}
        with mock.patch.object(rn, "ExeGhcDriver", _FakeDriver), \
                mock.patch.object(rn, "jvm_sources", lambda plan: []), \
                mock.patch.object(rn, "frontend_opt_for",
                                  lambda bench_id: "-O1"), \
                mock.patch.object(rn, "_run_production_closure_builders",
                                  side_effect=AssertionError("builder ran")), \
                mock.patch.object(rn, "ensure_combined_production_boot_jar",
                                  side_effect=AssertionError("ensure ran")), \
                mock.patch.dict(os.environ,
                                {rn.PRODUCTION_BOOT_JAR_ENV: str(self.boot)}):
            res = rn._compile_jvm_exe_ghc("anna", plan, self.root,
                                          self.root / "prog.jar", timeout=60)
        self.assertEqual(res["status"], "ok", res)
        self.assertEqual(Path(_FakeDriver.captured["production_boot_jar"]),
                         self.boot)
        self.assertEqual(_FakeDriver.captured["opt"], "O1")  # no downgrade

    def test_negative_invalid_selector_never_runs_ensure(self):
        # Cheap exe+boot preflight succeeds (mocked), so a return of 2
        # here can only come from selector validation -- and the
        # expensive closure capture must never have run.
        for label, kwargs, selected in [
                ("unknown category", {"categories": "bogus-category"}, True),
                ("empty selection", {}, False)]:
            with self.subTest(label=label):
                events: list[str] = []

                def fake_ensure(*a, **k):
                    events.append("ensure")
                    return self._combined()

                args = self._valid_args(**kwargs)
                with self._campaign_stack(events, fake_ensure,
                                          selected=selected), \
                        mock.patch.dict(os.environ, {
                            rn.PRODUCTION_BOOT_JAR_ENV: str(self.boot)}):
                    self.assertEqual(rn.run_campaign(args), 2)
                    self.assertEqual(os.environ[rn.PRODUCTION_BOOT_JAR_ENV],
                                     str(self.boot))
                self.assertIn("resolve_exe_ghc", events, events)
                self.assertIn("resolve_production_boot_jar", events, events)
                self.assertNotIn("ensure", events, events)

    def test_regression_campaign_restores_env_after_preflight_failure(self):
        # True failure: every pre-ensure validation passes (mocked), so
        # fake_ensure is really reached and raises; env must be restored.
        events: list[str] = []

        def fake_ensure(*a, **k):
            events.append("ensure")
            os.environ[rn.PRODUCTION_BOOT_JAR_ENV] = "evil-combined"
            raise rn.CompileRefused("boom")

        with self._campaign_stack(events, fake_ensure), \
                mock.patch.dict(os.environ,
                                {rn.PRODUCTION_BOOT_JAR_ENV: str(self.boot)}):
            self.assertEqual(rn.run_campaign(self._valid_args()), 2)
            self.assertEqual(os.environ[rn.PRODUCTION_BOOT_JAR_ENV],
                             str(self.boot))
        self.assertEqual(events.count("ensure"), 1, events)
        self.assertLess(events.index("install_signal_handlers"),
                        events.index("ensure"), events)
        self.assertLess(events.index("resolve_toolchain"),
                        events.index("ensure"), events)
        self.assertLess(events.index("resolve_java_for_variant"),
                        events.index("ensure"), events)
        self.assertNotIn("run_benchmark", events, events)

    def test_positive_valid_campaign_runs_ensure_once_and_stamps_provenance(self):
        events: list[str] = []
        combined = self._combined()

        def fake_ensure(*a, **k):
            events.append("ensure")
            os.environ[rn.PRODUCTION_BOOT_JAR_ENV] = str(combined)
            return combined

        with self._campaign_stack(events, fake_ensure), \
                mock.patch.dict(os.environ,
                                {rn.PRODUCTION_BOOT_JAR_ENV: str(self.boot)}):
            self.assertEqual(rn.run_campaign(self._valid_args()), 0)
            # Outer campaign finally restores the original env value.
            self.assertEqual(os.environ[rn.PRODUCTION_BOOT_JAR_ENV],
                             str(self.boot))
        self.assertEqual(events.count("ensure"), 1, events)
        for marker in ("install_signal_handlers", "discover_nofib_root",
                       "select_benchmarks", "resolve_toolchain",
                       "resolve_java_for_variant"):
            self.assertLess(events.index(marker), events.index("ensure"),
                            events)
        self.assertLess(events.index("ensure"),
                        events.index("run_benchmark"), events)
        # Combined jar is campaign-ephemeral: scratch removed on exit.
        self.assertFalse(combined.parent.exists(), combined)
        campaign = json.loads((self.root / "out.json").read_text())
        stamp = campaign["provenance"]
        self.assertEqual(stamp["original_production_boot_jar"],
                         str(self.boot))
        self.assertEqual(stamp["original_production_boot_jar_sha256"],
                         rn._sha256_file(self.boot))
        self.assertEqual(stamp["production_boot_jar"], str(combined))
        self.assertIs(stamp["production_boot_jar_ephemeral"], True)

    # --- positive --------------------------------------------------------
    def test_archive_only_build_recaptures_documents_for_selected_exe(self):
        seen = []
        def record(argv, *, cwd, env, timeout):
            seen.append((argv, dict(env)))
            return rn.subprocess.CompletedProcess(argv, 0, b"", b"")
        with mock.patch.object(rn, "run_tracked", side_effect=record), \
                mock.patch.dict(os.environ, {"GHC_JVM_BOOT_DOCS_DIR": ""}):
            rn._run_production_closure_builders(self.boot, self.exe, self.build_root)
            self.assertEqual(len(seen), 2)
            first, second = seen
            self.assertEqual(Path(first[0][1]).name, "production_boot_docs.sh")
            self.assertEqual(first[1]["GHC_JVM_EXE_GHC"], str(self.exe))
            self.assertEqual(second[1]["GHC_JVM_BOOT_DOCS_DIR"], str(Path(first[0][-1]) / "docs"))
            self.assertEqual(Path(second[0][1]).name, "build_testsuite_closure_jar.py")
            self.assertIn(str(self.boot), second[0])
            self.assertFalse(Path(first[0][-1]).parent.exists())
            seen.clear()
            os.environ["GHC_JVM_BOOT_DOCS_DIR"] = str(self.root)
            rn._run_production_closure_builders(self.boot, self.exe, self.build_root)
            self.assertEqual(len(seen), 1)
            self.assertEqual(seen[0][1]["GHC_JVM_BOOT_DOCS_DIR"], str(self.root))

    def test_failed_boot_capture_never_starts_companion_build(self):
        with mock.patch.object(rn, "run_tracked", return_value=rn.subprocess.CompletedProcess(
                [], 1, b"", b"cannot capture")) as run, \
                mock.patch.dict(os.environ, {"GHC_JVM_BOOT_DOCS_DIR": ""}):
            with self.assertRaisesRegex(rn.CompileRefused, "cannot capture"):
                rn._run_production_closure_builders(self.boot, self.exe, self.build_root)
            self.assertEqual(run.call_count, 1)

    def test_positive_combines_into_private_scratch_and_exports(self):
        out = self.ensure()
        self.assertEqual(out.name, rn.COMBINED_BOOT_JAR_NAME)
        self.assertTrue(out.parent.name.startswith("nofib-production-closure-"))
        self.assertEqual(out.parent.parent, self.build_root.resolve())
        self.assertTrue(out.is_file())
        self.assertEqual(self.env[rn.PRODUCTION_BOOT_JAR_ENV], str(out))
        self.assertEqual(self.calls[0], "validate:production-boot.jar")
        self.assertIn("run-builders", self.calls)
        self.assertIn("combine:production-boot.jar:closure-archive.jar",
                      self.calls)
        self.assertEqual(self.calls[-1],
                         f"validate:{rn.COMBINED_BOOT_JAR_NAME}")
        self.assertEqual(list(self.build_root.rglob("*.digest")), [])

    def test_positive_repeated_ensure_rebuilds_no_cache(self):
        first, second = self.ensure(), self.ensure()
        self.assertNotEqual(first, second)
        self.assertEqual(self.calls.count("run-builders"), 2)

    # --- negative / adversarial ------------------------------------------
    def test_negative_arbitrary_basename_cannot_bypass(self):
        arb = _fake_jar(self.root / "evil" / rn.COMBINED_BOOT_JAR_NAME, b"evil")
        p = mock.patch.object(rn, "resolve_production_boot_jar",
                              lambda environ=None: arb)
        p.start()
        self.addCleanup(p.stop)
        out = self.ensure()
        self.assertNotEqual(out, arb)
        self.assertIn("run-builders", self.calls)
        self.assertIn(f"combine:{rn.COMBINED_BOOT_JAR_NAME}:closure-archive.jar",
                      self.calls)

    def test_negative_stale_combined_and_sidecar_ignored(self):
        stale = _fake_jar(self.closure_dir / rn.COMBINED_BOOT_JAR_NAME, b"stale")
        (self.closure_dir / "production-boot-closure.digest").write_text("sha256:x\n")
        out = self.ensure()
        self.assertNotEqual(out, stale.resolve())
        self.assertIn(b"combined", out.read_bytes())
        self.assertIn("run-builders", self.calls)

    def test_negative_missing_closure_refuses_env_restored(self):
        env: dict = {}
        def empty_runner(original, exe, build_root):
            return self.closure_dir / "closure-archive.jar"  # never created
        with self.assertRaises(rn.CompileRefused):
            rn.ensure_combined_production_boot_jar(
                environ=env, build_root=self.build_root, _runner=empty_runner)
        self.assertEqual(env, {})

    def test_negative_invalid_original_refuses_before_builders(self):
        def bad_validate(path):
            raise ValueError("stale v2-era manifest")
        with mock.patch.object(rn, "validate_installed_link_archive",
                               bad_validate), \
                mock.patch.object(rn, "_run_production_closure_builders",
                                  side_effect=AssertionError("builder ran")):
            with self.assertRaises(rn.CompileRefused):
                self.ensure()
        self.assertEqual(self.env[rn.PRODUCTION_BOOT_JAR_ENV], str(self.boot))

    def test_negative_combine_refusal_fails_closed_env_restored(self):
        def bad_combine(boot, closure, output):
            raise ValueError("collision")
        with mock.patch.object(rn, "combine_boot_closure", bad_combine):
            with self.assertRaises(rn.CompileRefused):
                self.ensure()
        self.assertEqual(self.env[rn.PRODUCTION_BOOT_JAR_ENV], str(self.boot))

    def test_negative_nofib_sh_has_no_duplicate_builder(self):
        text = NOFIB_SH.read_text()
        self.assertNotIn("build_testsuite_closure", text)
        self.assertNotIn("production_boot_closure", text)
        self.assertNotIn("NOFIB_COMBINED", text)
        bash_n = subprocess.run(["bash", "-n", str(NOFIB_SH)],
                                capture_output=True, text=True, timeout=30)
        self.assertEqual(bash_n.returncode, 0, bash_n.stderr)


if __name__ == "__main__":
    unittest.main()
