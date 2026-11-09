# SPDX-License-Identifier: Apache-2.0
"""WT-4 ecosystem target 2: pandoc document & markup pipeline verification.

Fast legs (no JVM, no frontend) pin the driver's pure contracts: input
discovery, compiler-log parsing, dependency classification, slice-source
shape, and the committed ``docs/reports/ECO-PANDOC.md`` cross-checked
against live /nix/store metadata.

``TestEndToEnd`` runs the full ``scripts/eco_pandoc.py`` pipeline once in
a fresh scratch dir (frontend batches, jstg2, one compiler job, native +
Temurin-25 sandboxed runs, byte comparison) and asserts the acceptance
contract: every runnable slice byte-identical, exact admission counts.
"""
from __future__ import annotations

import json
import os
import signal
import subprocess
import sys
import tempfile
import unittest
import unittest.mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import eco_pandoc  # noqa: E402  -- driver under test
import jvm_sandbox  # noqa: E402  -- launch records/mocks for run health
import procgroup  # noqa: E402  -- process-group runner for the e2e leg


class TestDiscovery(unittest.TestCase):
    def test_inventory_keys(self) -> None:
        inv = eco_pandoc.discover()
        for key in ("frontend", "frontend_sha256", "oracle_ghc_version",
                    "java", "java_version", "rts_jar_sha256",
                    "compiler_jar_sha256", "parsec_tarball_sha256",
                    "pretty_tarball_sha256", "boot_doc_count",
                    "closure_doc_count"):
            self.assertIn(key, inv)
        self.assertEqual(inv["tool"], "eco_pandoc.py")
        self.assertEqual(inv["schema"], 1)

    def test_toolchain_versions(self) -> None:
        inv = eco_pandoc.discover()
        self.assertIn("9.14", inv["oracle_ghc_version"])
        self.assertIn("25.0.3", inv["java_version"])
        self.assertGreater(inv["boot_doc_count"], 100)
        self.assertGreater(inv["closure_doc_count"], 100)

    def test_tarball_shas(self) -> None:
        inv = eco_pandoc.discover()
        self.assertEqual(inv["parsec_tarball_sha256"],
                         eco_pandoc.PARSEC_SHA256)
        self.assertEqual(inv["pretty_tarball_sha256"],
                         eco_pandoc.PRETTY_SHA256)


class TestPureHelpers(unittest.TestCase):
    def test_parse_compiler_log(self) -> None:
        log = ("ghc-jvm-compiler: Foo: refused Foo.f: foreign operation _hs_x\n"
               "some progress line: compiled 3 modules\n"
               "ghc-jvm-compiler: Foo: refused Foo.g: use of refused Foo.f\n"
               "ghc-jvm-compiler: Bar: admitted everything\n")
        refused = eco_pandoc.parse_compiler_log(log)
        self.assertEqual(sorted(refused), ["Foo"])
        self.assertEqual(len(refused["Foo"]), 2)
        self.assertTrue(refused["Foo"][0].startswith("Foo.f:"))

    def test_parse_compiler_log_empty(self) -> None:
        self.assertEqual(eco_pandoc.parse_compiler_log("all good\n"), {})

    def test_doc_shapes(self) -> None:
        doc = {"module": {"name": "Text.XHtml", "unit": "xhtml-3000.2.2.1"}}
        self.assertEqual(eco_pandoc.doc_module_name(doc), "Text.XHtml")
        self.assertEqual(eco_pandoc.doc_unit(doc), "xhtml-3000.2.2.1")
        self.assertIsNone(eco_pandoc.doc_module_name({}))
        self.assertIsNone(eco_pandoc.doc_unit(None))

    def test_admission_table(self) -> None:
        table = eco_pandoc.admission_table(
            {"A", "B"}, {"A": ["A.f: foreign operation _hs_x"]})
        self.assertFalse(table["A"]["admitted"])
        self.assertEqual(table["A"]["refused_bindings"], 1)
        self.assertTrue(table["B"]["admitted"])
        self.assertEqual(table["B"]["refused"], [])

    def test_classify_dep(self) -> None:
        self.assertTrue(eco_pandoc.classify_dep(
            "haddock-library-1.11.0").startswith("compiled here"))
        self.assertIn("in-closure",
                      eco_pandoc.classify_dep("text-2.1.3"))
        self.assertIn("source absent",
                      eco_pandoc.classify_dep("pandoc-types-1.23.1"))
        self.assertIn("commonmark",
                      eco_pandoc.classify_dep("commonmark-pandoc-0.2.3"))
        self.assertIn("C library",
                      eco_pandoc.classify_dep("zlib-0.7.1.1"))

    def test_dep_graph_live(self) -> None:
        deps = eco_pandoc.pandoc_transitive_deps()
        self.assertEqual(len(deps), 159)
        for want in ("pandoc-types-1.23.1", "haddock-library-1.11.0",
                     "commonmark-pandoc-0.2.3", "aeson-2.2.3.0", "zlib-0.7.1.1",
                     "primitive-0.9.1.0", "vector-stream-0.1.0.1",
                     "th-compat-0.1.6"):
            self.assertIn(want, deps)


class TestSliceSources(unittest.TestCase):
    def test_slice_shape(self) -> None:
        self.assertEqual(len(eco_pandoc.SLICES), 4)
        for name, module, entry, source, runnable in eco_pandoc.SLICES:
            self.assertIn(f"module {module} where", source)
            self.assertTrue(entry.startswith(module + "."))
            self.assertTrue(entry.endswith(".main"))
            self.assertIn("main :: IO ()", source)

    def test_parse_slice_marked_admission_only(self) -> None:
        flags = {name: runnable for name, _m, _e, _s, runnable
                 in eco_pandoc.SLICES}
        self.assertEqual(flags, {"xhtml": True, "haddock-doc": True,
                                 "parsec-doc": True, "haddock-parse": False})

    def test_unit_specs(self) -> None:
        total = sum(spec["expected"] for spec in eco_pandoc.UNIT_SPECS)
        self.assertEqual(total, 51)
        by_unit = {spec["unit"]: spec["expected"]
                   for spec in eco_pandoc.UNIT_SPECS}
        self.assertEqual(by_unit, {
            "xhtml-3000.2.2.1": 13,
            "haddock-library-1.11.0": 7,
            "parsec-3.1.18.0": 25,
            "pretty-1.1.3.6": 6,
        })


class TestRunHealth(unittest.TestCase):
    """run_jvm/run_native must fail on nonzero status or a reader-ended
    run, even when stdout happens to match the oracle output."""

    def _record(self, status: int = 0, ended: str | None = None,
                stdout: bytes = b"same") -> jvm_sandbox.Record:
        return jvm_sandbox.Record(status=status, stdout=stdout, stderr=b"",
                                  ended=ended, fatal_error_report=None)

    def test_run_jvm_rejects_nonzero_status(self) -> None:
        rec = self._record(status=1)
        with unittest.mock.patch.object(jvm_sandbox, "launch",
                                        return_value=rec):
            with self.assertRaises(eco_pandoc.StepError):
                eco_pandoc.run_jvm({"java": "/tmp/fake-java"},
                                   Path("/tmp/fake.jar"), "SliceX.main",
                                   Path("/tmp"))

    def test_run_jvm_rejects_timeout_despite_matching_stdout(self) -> None:
        rec = self._record(status=0, ended="timeout")
        with unittest.mock.patch.object(jvm_sandbox, "launch",
                                        return_value=rec):
            with self.assertRaises(RuntimeError):
                eco_pandoc.run_jvm({"java": "/tmp/fake-java"},
                                   Path("/tmp/fake.jar"), "SliceX.main",
                                   Path("/tmp"))

    def test_run_jvm_rejects_output_cap(self) -> None:
        rec = self._record(status=0, ended="output cap")
        with unittest.mock.patch.object(jvm_sandbox, "launch",
                                        return_value=rec):
            with self.assertRaises(eco_pandoc.StepError):
                eco_pandoc.run_jvm({"java": "/tmp/fake-java"},
                                   Path("/tmp/fake.jar"), "SliceX.main",
                                   Path("/tmp"))

    def test_run_native_rejects_nonzero_status_and_timeout(self) -> None:
        for rec in (self._record(status=1), self._record(ended="timeout")):
            with unittest.mock.patch.object(
                    jvm_sandbox, "native_inputs",
                    return_value=[Path("/tmp/fakebin")]), \
                 unittest.mock.patch.object(jvm_sandbox, "launch",
                                            return_value=rec):
                with self.assertRaises(eco_pandoc.StepError):
                    eco_pandoc.run_native(Path("/tmp/fakebin"), Path("/tmp"))

    def test_run_native_uses_jvm_sandbox_launch(self) -> None:
        binary = Path("/tmp/fakebin-native-xhtml")
        readable = [binary, Path("/nix/store/fakelib")]
        rec = self._record(stdout=b"<p>ok</p>")
        seen_env: dict[str, dict[str, str]] = {}

        def fake_native_inputs(executable: Path) -> list[Path]:
            # The otool probe inherits the process environment: snoop what
            # it observes while the credential is present ambiently.
            seen_env["probe"] = dict(os.environ)
            self.assertEqual(executable, binary)
            return readable

        with unittest.mock.patch.object(
                jvm_sandbox, "native_inputs",
                side_effect=fake_native_inputs) as native_inputs, \
             unittest.mock.patch.object(jvm_sandbox, "launch",
                                        return_value=rec) as launch, \
             unittest.mock.patch.dict(os.environ,
                                      {"OPENAI_API_KEY": "sk-x"}):
            out = eco_pandoc.run_native(binary, Path("/tmp"))
            # The scope must restore the ambient mapping afterwards.
            self.assertEqual(os.environ.get("OPENAI_API_KEY"), "sk-x")
        self.assertEqual(out, b"<p>ok</p>")
        native_inputs.assert_called_once_with(binary)
        self.assertEqual(seen_env["probe"]["LC_ALL"], "C")
        self.assertNotIn("OPENAI_API_KEY", seen_env["probe"])
        launch.assert_called_once()
        (got_argv,), launch_kw = launch.call_args
        self.assertEqual(got_argv, [str(binary)])
        self.assertEqual(launch_kw["readable"], readable)
        self.assertEqual(launch_kw["timeout"], eco_pandoc.RUN_TIMEOUT)
        self.assertEqual(launch_kw["cpu_seconds"], eco_pandoc.RUN_TIMEOUT)
        self.assertIsNone(launch_kw["jdk"])
        self.assertTrue(callable(launch_kw["started"]))


class TestChildEnv(unittest.TestCase):
    def test_run_child_passes_sanitized_env(self) -> None:
        with tempfile.TemporaryDirectory(prefix="eco-env-") as td, \
             unittest.mock.patch.dict(
                 os.environ,
                 {"OPENAI_API_KEY": "sk-x",
                  "NIX_LDFLAGS": "-L/nix/store/x"}):
            proc = eco_pandoc.run_child(
                ["sh", "-c", "echo key=$OPENAI_API_KEY; echo ld=$NIX_LDFLAGS"],
                Path(td), timeout=60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0)
        self.assertNotIn("sk-x", out)
        self.assertIn("-L/nix/store/x", out)
        self.assertEqual(eco_pandoc._ACTIVE_CHILD_PGIDS, set())

    def test_run_child_timeout_kills_group(self) -> None:
        with tempfile.TemporaryDirectory(prefix="eco-tmo-") as td:
            before = set(eco_pandoc._ACTIVE_CHILD_PGIDS)
            with self.assertRaises(eco_pandoc.StepError):
                eco_pandoc.run_child(["sleep", "30"], Path(td), timeout=1)
            self.assertEqual(eco_pandoc._ACTIVE_CHILD_PGIDS, before)

    def test_run_child_capture_cap_refuses_clip(self) -> None:
        with tempfile.TemporaryDirectory(prefix="eco-cap-") as td:
            with self.assertRaises(procgroup.CaptureTruncatedError):
                eco_pandoc.run_child(
                    ["sh", "-c", "head -c 20000000 /dev/zero"],
                    Path(td), timeout=60)
            self.assertEqual(eco_pandoc._ACTIVE_CHILD_PGIDS, set())

    def test_child_env_strips_credentials(self) -> None:
        seed = {
            "OPENAI_API_KEY": "sk-x",
            "ANTHROPIC_API_KEY": "sk-ant-x",
            "SSH_AUTH_SOCK": "/tmp/sock",
            "NIX_CONFIG": "access-tokens = github.example=x",
            "GITHUB_TOKEN": "ghp-x",
            "NIX_LDFLAGS": "-L/nix/store/x",
        }
        with unittest.mock.patch.dict(os.environ, seed):
            env = eco_pandoc.child_env()
        for cred in ("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "SSH_AUTH_SOCK",
                     "NIX_CONFIG", "GITHUB_TOKEN"):
            self.assertNotIn(cred, env)
        self.assertEqual(env["NIX_LDFLAGS"], "-L/nix/store/x")
        self.assertEqual(env["LC_ALL"], "C")
        self.assertEqual(env["TZ"], "UTC")


class TestChildSessionCleanup(unittest.TestCase):
    """An outer SIGTERM/SIGINT must end nested child sessions (P1).

    Every driver child runs with ``start_new_session=True``, so an outer
    supervisor's process-group kill cannot reach them; the coordinator
    tracks active child pgids and ends them in its termination handler.
    """

    def test_outer_sigterm_cleans_up_active_child_pgids(self) -> None:
        procs = [
            subprocess.Popen(
                [sys.executable, "-c", "import time; time.sleep(30)"],
                start_new_session=True, stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL),
            # A child that ignores SIGTERM must still not survive: the
            # handler escalates to SIGKILL after its bounded grace. The
            # readiness byte proves the child installed SIG_IGN before the
            # handler fires (no startup race: an unstarted child dies of
            # SIGTERM with the default disposition and proves nothing).
            subprocess.Popen(
                [sys.executable, "-c",
                 "import signal, sys, time; "
                 "signal.signal(signal.SIGTERM, signal.SIG_IGN); "
                 "sys.stdout.write('R'); sys.stdout.flush(); "
                 "time.sleep(30)"],
                start_new_session=True, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL),
        ]
        try:
            assert procs[1].stdout is not None
            self.assertEqual(procs[1].stdout.read(1), b"R")
            for proc in procs:
                self.assertIsNone(proc.poll())
                eco_pandoc._ACTIVE_CHILD_PGIDS.add(proc.pid)
            with self.assertRaises(SystemExit) as ctx:
                eco_pandoc._handle_termination(signal.SIGTERM, None)
            self.assertEqual(ctx.exception.code, 143)
            for proc in procs:
                proc.wait(timeout=15)
                self.assertIsNotNone(proc.poll())
                with self.assertRaises(ProcessLookupError, msg=str(proc.pid)):
                    os.killpg(proc.pid, 0)
        finally:
            for proc in procs:
                eco_pandoc._ACTIVE_CHILD_PGIDS.discard(proc.pid)
                if proc.stdout is not None:
                    try:
                        proc.stdout.close()
                    except OSError:
                        pass
                if proc.poll() is None:
                    try:
                        os.killpg(proc.pid, signal.SIGKILL)
                    except OSError:
                        pass
                    proc.wait(timeout=15)

    def test_handler_exits_without_children(self) -> None:
        saved = set(eco_pandoc._ACTIVE_CHILD_PGIDS)
        eco_pandoc._ACTIVE_CHILD_PGIDS.clear()
        try:
            with self.assertRaises(SystemExit) as ctx:
                eco_pandoc._handle_termination(signal.SIGTERM, None)
            self.assertEqual(ctx.exception.code, 143)
        finally:
            eco_pandoc._ACTIVE_CHILD_PGIDS.update(saved)

    def test_scope_registers_and_releases(self) -> None:
        with eco_pandoc._child_session_scope() as started:
            proc = subprocess.Popen(
                [sys.executable, "-c", "import time; time.sleep(30)"],
                start_new_session=True, stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL)
            try:
                started(proc)
                self.assertIn(proc.pid, eco_pandoc._ACTIVE_CHILD_PGIDS)
            finally:
                try:
                    os.killpg(proc.pid, signal.SIGKILL)
                except OSError:
                    pass
                proc.wait(timeout=15)
        self.assertNotIn(proc.pid, eco_pandoc._ACTIVE_CHILD_PGIDS)

    def test_outer_timeout_reaps_nested_child_session(self) -> None:
        with tempfile.TemporaryDirectory(prefix="eco-nest-") as td:
            pid_file = Path(td) / "grandchild.pid"
            code = (
                "import pathlib, signal, subprocess, sys, time\n"
                f"sys.path.insert(0, {str(ROOT / 'scripts')!r})\n"
                "import eco_pandoc\n"
                "signal.signal(signal.SIGTERM, eco_pandoc._handle_termination)\n"
                "p = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(30)'], "
                "start_new_session=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)\n"
                "eco_pandoc._ACTIVE_CHILD_PGIDS.add(p.pid)\n"
                f"pathlib.Path({str(pid_file)!r}).write_text(str(p.pid))\n"
                "time.sleep(30)\n"
            )
            grandchild_pid: int | None = None
            try:
                with self.assertRaises(subprocess.TimeoutExpired):
                    eco_pandoc._spawn_tracked(
                        [sys.executable, "-c", code],
                        cwd=td, timeout=0.5, env=eco_pandoc.child_env())
                self.assertTrue(pid_file.is_file())
                grandchild_pid = int(pid_file.read_text().strip())
                with self.assertRaises(ProcessLookupError):
                    os.killpg(grandchild_pid, 0)
            finally:
                if grandchild_pid is not None:
                    try:
                        os.killpg(grandchild_pid, signal.SIGKILL)
                    except OSError:
                        pass


class TestNegativeProbe(unittest.TestCase):
    def _admission(self, refused: list[str]) -> dict:
        return {
            "Documentation.Haddock.Parser": {
                "refused": refused,
                "refused_bindings": len(refused),
                "admitted": not refused,
            },
            "Text.XHtml": {"refused": [], "refused_bindings": 0,
                           "admitted": True},
        }

    def test_requires_actual_compiler_refusal(self) -> None:
        with self.assertRaises(eco_pandoc.StepError):
            eco_pandoc.check_negative_probe({})
        with self.assertRaises(eco_pandoc.StepError):
            eco_pandoc.check_negative_probe(self._admission([]))
        with self.assertRaises(eco_pandoc.StepError):
            eco_pandoc.check_negative_probe(self._admission(
                ["Documentation.Haddock.Parser.foo: some other reason"]))

    def test_accepts_documented_refusal(self) -> None:
        note = eco_pandoc.check_negative_probe(self._admission(
            ["Documentation.Haddock.Parser.header#0: foreign operation "
             "_hs_text_measure_off"]))
        self.assertIn("_hs_text_measure_off", note)
        self.assertIn("Documentation.Haddock.Parser", note)


class TestExactNameClassification(unittest.TestCase):
    def test_no_prefix_shadowing(self) -> None:
        uri = eco_pandoc.classify_dep("network-uri-2.6.4.2")
        self.assertIn("parsec", uri)
        self.assertIn("th-compat", uri)
        self.assertNotIn("sockets", uri)
        net = eco_pandoc.classify_dep("network-3.2.8.0")
        self.assertIn("sockets", net)
        show = eco_pandoc.classify_dep("pretty-show-1.10")
        self.assertIn("haskell-lexer", show)
        self.assertNotIn("ghc-lib-parser", show)
        sky = eco_pandoc.classify_dep("skylighting-0.14.7")
        for token in ("skylighting-core", "attoparsec", "xml-conduit"):
            self.assertIn(token, sky)
        self.assertNotIn("regex-pcre", sky)
        tls = eco_pandoc.classify_dep("http-client-tls-0.3.6.4")
        self.assertIn("tls", tls)
        ext = eco_pandoc.classify_dep("commonmark-extensions-0.2.6")
        self.assertIn("needs commonmark", ext)

    def test_dep_name_parsing(self) -> None:
        self.assertEqual(eco_pandoc.dep_name("network-uri-2.6.4.2"),
                         "network-uri")
        self.assertEqual(eco_pandoc.dep_name("pretty-show-1.10"),
                         "pretty-show")
        self.assertEqual(eco_pandoc.dep_name("Glob-0.10.2"), "Glob")
        self.assertEqual(eco_pandoc.dep_name("citeproc-0.9.0.1-bin"),
                         "citeproc")
        self.assertEqual(
            eco_pandoc.dep_name(
                "/nix/store/dg4pg5qx9hfg28qcc52f2rg3xwk1vnds-aeson-2.2.3.0"),
            "aeson")

    def test_full_closure_has_no_unclassified(self) -> None:
        for dep in eco_pandoc.pandoc_transitive_deps():
            self.assertNotEqual(
                eco_pandoc.classify_dep(dep),
                "blocked: source absent offline; unclassified (needs triage)",
                dep)


class TestDeterminism(unittest.TestCase):
    def test_shared_tarball_base(self) -> None:
        with tempfile.TemporaryDirectory(prefix="eco-a-") as a, \
                tempfile.TemporaryDirectory(prefix="eco-b-") as b:
            ra = eco_pandoc.extract_tarballs(Path(a))
            rb = eco_pandoc.extract_tarballs(Path(b))
            self.assertEqual(ra, rb)

    def test_frontend_rerun_identical(self) -> None:
        inv = eco_pandoc.discover()
        frontend = Path(inv["frontend"])
        spec = next(s for s in eco_pandoc.UNIT_SPECS
                    if s["unit"] == "xhtml-3000.2.2.1")
        src_root = eco_pandoc.GHC_SOURCE / spec["srcdir"]
        outs = []
        with tempfile.TemporaryDirectory(prefix="eco-x-") as a, \
                tempfile.TemporaryDirectory(prefix="eco-y-") as b:
            for scratch in (a, b):
                sp = Path(scratch)
                out_d = sp / "out"
                obj_d = sp / "obj"
                count, _text = eco_pandoc.frontend_batch(
                    frontend, spec["unit"], src_root, spec["targets"],
                    spec["flags"],
                    [str(eco_pandoc.GHC_SOURCE / i)
                     for i in spec["includes"]], out_d, obj_d)
                self.assertEqual(count, spec["expected"])
                outs.append({p.name: p.read_bytes()
                             for p in sorted(out_d.glob("*.jstg.json"))})
        self.assertEqual(set(outs[0]), set(outs[1]))
        for name in outs[0]:
            self.assertEqual(outs[0][name], outs[1][name], name)


class TestReport(unittest.TestCase):
    REPORT = ROOT / "docs" / "reports" / "ECO-PANDOC.md"

    def test_report_exists_with_sections(self) -> None:
        self.assertTrue(self.REPORT.is_file(), f"missing {self.REPORT}")
        text = self.REPORT.read_text(encoding="utf-8")
        for section in ("## 1. Toolchain pins",
                        "## 2. Module compile / admission rates",
                        "## 3. Runnable slices",
                        "## 4. Full pandoc-cli dependency graph audit",
                        "## 5. Reproduce"):
            self.assertIn(section, text)
        for token in ("byte-identical", "xhtml-3000.2.2.1",
                      "haddock-library-1.11.0", "parsec-3.1.18.0",
                      "pretty-1.1.3.6", "_hs_text_measure_off",
                      "INV-COMP-003", "INV-TEST-001"):
            self.assertIn(token, text)

    def test_report_dep_count_matches_live_store(self) -> None:
        text = self.REPORT.read_text(encoding="utf-8")
        live = len(eco_pandoc.pandoc_transitive_deps())
        self.assertIn(f"propagates {live} transitive Haskell packages", text)

    def test_report_states_static_audit_scope(self) -> None:
        text = self.REPORT.read_text(encoding="utf-8")
        self.assertIn("INV-TEST-002", text)
        self.assertIn("static package-graph classification", text)

    def test_report_xhtml_lists_observed_tags(self) -> None:
        text = self.REPORT.read_text(encoding="utf-8")
        line = next(line for line in text.splitlines()
                    if line.startswith("- `xhtml`:"))
        claimed, _, _ = line.partition(", rendered with")
        for tag in ("`head`", "`title`", "`body`", "`h1`", "`p`", "`a`",
                    "`ul`", "`li`", "`code`", "`pre`", "`table`", "`tr`",
                    "`th`", "`td`", "entity escaping"):
            self.assertIn(tag, claimed)
        for tag in ("`em`", "`div`", "`html`"):
            self.assertNotIn(tag, claimed)


class TestEndToEnd(unittest.TestCase):
    """Full driver run: compile, admit, execute, compare (slow, bounded)."""

    def test_full_pipeline(self) -> None:
        proc = eco_pandoc._spawn_tracked(
            [sys.executable, str(ROOT / "scripts" / "eco_pandoc.py")],
            cwd=str(ROOT), timeout=2700, text=True,
            env=eco_pandoc.child_env())
        self.assertEqual(
            proc.returncode, 0,
            f"driver failed (rc={proc.returncode}):\n{proc.stderr[-4000:]}")
        marker = "ECO_SUMMARY_BEGIN\n"
        self.assertIn(marker, proc.stdout)
        summary = json.loads(proc.stdout.split(marker, 1)[1])
        self.assertEqual(summary["units"], {
            "xhtml-3000.2.2.1": 13,
            "haddock-library-1.11.0": 7,
            "parsec-3.1.18.0": 25,
            "pretty-1.1.3.6": 6,
        })
        self.assertEqual(summary["admission"]["compiled"], 51)
        self.assertEqual(summary["admission"]["admitted"], 43)
        self.assertEqual(summary["admission"]["refused"], 8)
        # Every refused module carries a non-empty compiler diagnostic.
        self.assertEqual(set(summary["admission"]["refused_modules"]), {
            "Documentation.Haddock.Parser",
            "Documentation.Haddock.Parser.Identifier",
            "Documentation.Haddock.Parser.Monad",
            "Documentation.Haddock.Parser.Util",
            "Text.Parsec.Expr",
            "Text.Parsec.Prim",
            "Text.Parsec.Text",
            "Text.Parsec.Text.Lazy",
        })
        for name in ("xhtml", "haddock-doc", "parsec-doc"):
            rec = summary["slices"][name]
            self.assertTrue(rec["expected_link"], name)
            self.assertTrue(rec["byte_identical"], name)
        self.assertFalse(summary["slices"]["haddock-parse"]["expected_link"])
        self.assertIn("_hs_text_measure_off",
                      summary["slices"]["haddock-parse"]["note"])
        self.assertIsNotNone(summary["jar_sha256"])
        # Reproducibility anchor: this fresh run must reproduce the jar
        # recorded in the committed report byte-for-byte.
        import re
        report = (ROOT / "docs" / "reports" / "ECO-PANDOC.md").read_text(
            encoding="utf-8")
        recorded = set(re.findall(r"sha256 `([0-9a-f]{64})`", report))
        self.assertIn(summary["jar_sha256"], recorded)


if __name__ == "__main__":
    unittest.main()
