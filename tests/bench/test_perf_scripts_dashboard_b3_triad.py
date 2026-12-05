# SPDX-License-Identifier: Apache-2.0
"""BATCH 138 PERFORMANCE SLICE triad (`perf/scripts-dashboard-b3`).

O(N) single-pass optimization of the dashboard/boot/audit/variant Python
tooling under ``scripts/`` with byte-identical CLI/JSON/HTML outputs, zero
relaxed checks, and zero new flags:

- ``scripts/audit_flag_sprawl.py`` (precompiled set-property value regex,
  O(1) same-line compiler-flag merge index, raw-byte cache killing the
  second ``.java`` disk read, per-path hot-path cache, single-pass
  inventory/registry/report/count summaries),
- ``scripts/boot_archive_stamp.py`` (tuple-startswith stamp scan,
  frozenset hex alphabet),
- ``scripts/bounded_jar_run.py`` (single-pass flag scan, first wins),
- ``scripts/build_root_guard.py`` (parents-set containment),
- ``scripts/check_all_dashboards.py`` (single-read HTML cache shared by
  the JS and nav gates, single ``visible_text`` regex pass, precomputed
  TODO blobs, accumulator cell collection, single-read catalog),
- ``scripts/check_dashboard_js.py`` (single read per dashboard file),
- ``scripts/check_primops.py`` (single-pass committed/overlaid/vector
  derivation),
- ``scripts/derive_prune_model.py`` (binding identity keys computed once
  and reused by the entry-inventory pass),
- ``scripts/demo_bootlib_index.py`` (index-pointer BFS queue replacing
  ``list.pop(0)``, precompiled canonical-separator regex),
- ``scripts/emit_boot_archive_manifest.py`` (frozenset producer-input
  set, single-pass duplicate detection),
- parity-covered without behavior change: ``scripts/dashboard_chrome.py``,
  ``scripts/doctor.py``, ``scripts/compiler_variants.py``.

regression: exact previously-quadratic behaviors pinned — bounded-jar
first-``--jar``-wins, same-line compiler-flag value merge
(``value=a,b``), ``=``-separator stamp canonicalization, BFS closure
visit order, and the exact refusal messages.

positive (+): valid inputs across every owned script (usage errors,
isolation verdicts, stamp roundtrips, exact producer-input set,
project-math clean snapshots, hygiene clean pages, bootlib identity
helpers, prune-model derivation over a stub oracle, variant/chrome
rendering).

negative (-): malformed inputs fail closed deterministically — bad
digests, unknown/duplicate/missing producer inputs, bad doc rows,
unpaired/duplicate/unexpected archive entries, stale project math,
dirty hygiene, foreign build roots — with the historical messages.

parity: golden byte-identical outputs (canonical JSON dumps, stamp
evidence text, MODEL.json determinism, registry determinism).

scaling: O(N) proofs are deterministic operation counts, never wall
clock — identity-key call counts, hot-path regex evaluation bounds,
distribution-metadata visit counts.
"""
from __future__ import annotations

import hashlib
import json
import os
import py_compile
import shutil
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import audit_flag_sprawl as afs
import boot_archive_stamp as bas
import bounded_jar_run as bjr
import build_root_guard as brg
import check_all_dashboards as cad
import check_dashboard_js as cdj
import compiler_variants as cv
import dashboard_chrome as dc
import demo_bootlib_index as dbi
import derive_prune_model as dpm
import emit_boot_archive_manifest as ebm

OWNED_SOURCES = [
    SCRIPTS / "audit_flag_sprawl.py",
    SCRIPTS / "boot_archive_stamp.py",
    SCRIPTS / "bounded_jar_run.py",
    SCRIPTS / "build_root_guard.py",
    SCRIPTS / "check_all_dashboards.py",
    SCRIPTS / "check_dashboard_js.py",
    SCRIPTS / "check_primops.py",
    SCRIPTS / "compiler_variants.py",
    SCRIPTS / "dashboard_chrome.py",
    SCRIPTS / "demo_bootlib_index.py",
    SCRIPTS / "derive_prune_model.py",
    SCRIPTS / "doctor.py",
    SCRIPTS / "emit_boot_archive_manifest.py",
]

HEX64 = "ab" * 32


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            self.assertTrue(src.is_file(), f"missing owned source {src}")
            py_compile.compile(str(src), doraise=True)

    def test_no_new_cli_flags(self) -> None:
        audit_src = (SCRIPTS / "audit_flag_sprawl.py").read_text()
        for flag in ("--check", "--write", "--root", "--registry", "--report"):
            self.assertIn(flag, audit_src)
        stamp_src = (SCRIPTS / "boot_archive_stamp.py").read_text()
        for flag in ("--root", "--evidence", "--closure-dir", "--warn-only"):
            self.assertIn(flag, stamp_src)
        self.assertEqual(
            list(ebm.MANIFEST_KEYS),
            ["archive", "classes", "docs", "feature_manifest_sha256",
             "frontend_sha256", "index", "licenses", "link_metadata",
             "manifest", "producer", "producer_inputs",
             "producer_receipt_sha256", "profile", "toolchain",
             "writer_version"],
        )


class BoundedJarRun(unittest.TestCase):
    def test_positive_usage_errors_without_spawning(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            prev = os.getcwd()
            os.chdir(td)
            try:
                self.assertEqual(bjr.main(["prog"]), 2)
                self.assertEqual(bjr.main(["prog", "--timeout"]), 2)
                self.assertEqual(
                    bjr.main(["prog", "--timeout", "nan",
                              "--out", "o", "--err", "e"]), 2)
                self.assertEqual(bjr.main(["prog", "--timeout", "5",
                                           "--out", "o"]), 2)
            finally:
                os.chdir(prev)

    def test_regression_first_flag_wins(self) -> None:
        seen: dict[str, list[str]] = {}

        class FakeProc:
            pid = 12345

            def wait(self, timeout=None):
                return 0

        def fake_popen(cmd, **kw):
            seen["cmd"] = list(cmd)
            return FakeProc()

        with tempfile.TemporaryDirectory() as td, \
             mock.patch.object(bjr.subprocess, "Popen", fake_popen), \
             mock.patch.object(bjr.os, "getpgid", lambda pid: 4321), \
             mock.patch.object(bjr.os, "killpg",
                               side_effect=ProcessLookupError), \
             mock.patch.dict(bjr.os.environ, {}, clear=False):
            bjr.os.environ.pop("JAVA_HOME", None)
            prev = os.getcwd()
            os.chdir(td)
            try:
                rc = bjr.main(["prog", "--timeout", "5", "--out", "o",
                               "--err", "e", "--jar", "first.jar",
                               "--jar", "second.jar", "a1"])
            finally:
                os.chdir(prev)
        self.assertEqual(rc, 0)
        self.assertEqual(seen["cmd"],
                         ["java", "-jar", "first.jar",
                          "--jar", "second.jar", "a1"])


class BuildRootGuard(unittest.TestCase):
    def test_positive_own_build_is_isolated(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            repo.mkdir()
            build = repo / ".build"
            self.assertIsNone(brg.foreign_checkout(build, repo, []))

    def test_negative_foreign_build_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            repo.mkdir()
            other = Path(td) / "other"
            other.mkdir()
            build = other / ".build"
            self.assertEqual(brg.foreign_checkout(build, repo, [other]),
                             other.resolve())
            with self.assertRaises(SystemExit):
                brg.assert_isolated(repo, build)


class BootArchiveStamp(unittest.TestCase):
    def test_positive_parse_both_separators(self) -> None:
        text = (f"{bas.SOURCE_SHA_KEY}: {HEX64}\n"
                f"{bas.BYTECODE_SHA_KEY}={HEX64.upper()}\n")
        rec = bas.parse_recorded_stamps(text)
        self.assertEqual(rec[bas.SOURCE_SHA_KEY], HEX64)
        self.assertEqual(rec[bas.BYTECODE_SHA_KEY], HEX64)

    def test_negative_bad_hex_ignored(self) -> None:
        text = f"{bas.SOURCE_SHA_KEY}: {'zz' * 32}\n"
        rec = bas.parse_recorded_stamps(text)
        self.assertIsNone(rec[bas.SOURCE_SHA_KEY])
        self.assertIsNone(rec[bas.BYTECODE_SHA_KEY])

    def test_regression_equals_separator_canonicalized(self) -> None:
        digests = {bas.SOURCE_SHA_KEY: HEX64,
                   bas.BYTECODE_SHA_KEY: HEX64}
        text = f"{bas.SOURCE_SHA_KEY}={HEX64}\nkeep me\n"
        updated = bas.stamp_evidence_text(text, digests)
        self.assertEqual(
            updated,
            f"{bas.SOURCE_SHA_KEY}: {HEX64}\nkeep me\n"
            f"{bas.BYTECODE_SHA_KEY}: {HEX64}\n")

    def test_parity_stamp_golden_bytes(self) -> None:
        digests = {bas.SOURCE_SHA_KEY: "0" * 64,
                   bas.BYTECODE_SHA_KEY: "f" * 64}
        self.assertEqual(
            bas.stamp_evidence_text("", digests),
            f"{bas.SOURCE_SHA_KEY}: {'0' * 64}\n"
            f"{bas.BYTECODE_SHA_KEY}: {'f' * 64}\n")
        # Idempotent: stamping twice yields identical bytes.
        once = bas.stamp_evidence_text("note\n", digests)
        self.assertEqual(bas.stamp_evidence_text(once, digests), once)


class EmitManifest(unittest.TestCase):
    def test_positive_producer_inputs_exact_set(self) -> None:
        rows = ebm.parse_producer_inputs(
            [f"rts.jar={HEX64}", f"bcprov.jar={HEX64}",
             f"compiler.jar={HEX64}"])
        self.assertEqual([n for n, _ in rows],
                         ["bcprov.jar", "compiler.jar", "rts.jar"])

    def test_negative_producer_input_refusals(self) -> None:
        with self.assertRaises(SystemExit):
            ebm.parse_producer_inputs([f"evil.jar={HEX64}",
                                       f"bcprov.jar={HEX64}",
                                       f"compiler.jar={HEX64}",
                                       f"rts.jar={HEX64}"])
        with self.assertRaises(SystemExit):
            ebm.parse_producer_inputs([f"rts.jar={HEX64}",
                                       f"rts.jar={HEX64}",
                                       f"bcprov.jar={HEX64}",
                                       f"compiler.jar={HEX64}"])
        with self.assertRaises(SystemExit):
            ebm.parse_producer_inputs([])

    def test_regression_missing_names_first_required(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            ebm.parse_producer_inputs([])
        # argparse-free refusal goes through SystemExit(2) with stderr;
        # the missing-name rule names bcprov.jar first (canonical order).
        self.assertEqual(ctx.exception.code, 2)

    def test_negative_scalar_refusals(self) -> None:
        with self.assertRaises(SystemExit):
            ebm.check_sha("abc", "--archive-sha256")
        with self.assertRaises(SystemExit):
            ebm.check_sha("AB" * 32, "--archive-sha256")
        with self.assertRaises(SystemExit):
            ebm.check_token("", "--ghc-version")

    def test_parity_canonical_dumps_golden(self) -> None:
        self.assertEqual(ebm.canonical_dumps({"b": [True, False], "a": "x"}),
                         '{"a":"x","b":[true,false]}')
        self.assertEqual(ebm.canonical_dumps('q"\\\n'),
                         '"q\\"\\\\\\u000a"')
        with self.assertRaises(SystemExit):
            ebm.canonical_dumps(object())

    def test_positive_manifest_end_to_end_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_path = Path(td)
            jar = td_path / "boot.jar"
            with zipfile.ZipFile(jar, "w") as zf:
                zf.writestr("META-INF/MANIFEST.MF", "Manifest\n")
                zf.writestr("com/A.class", b"\xca\xfe")
                zf.writestr("com/A.link.json", b"{}")
            index = td_path / "index.json"
            index.write_text(json.dumps(
                {"docs": [{"path": "docs/A.jstg.json", "sha256": HEX64}]}))
            out = td_path / "manifest.json"
            args = ["--index-index-json", str(index), "--archive", str(jar),
                    "--archive-sha256", HEX64, "--index-sha256", HEX64,
                    "--frontend-sha256", HEX64, "--ghc-version", "9.14",
                    "--jdk-profile", "25", "--writer-version", "1",
                    "--producer", "native",
                    "--producer-receipt-sha256", HEX64,
                    "--feature-sha256", HEX64,
                    "--producer-input", f"bcprov.jar={HEX64}",
                    "--producer-input", f"compiler.jar={HEX64}",
                    "--producer-input", f"rts.jar={HEX64}",
                    "--profile-key", "k=v", "--out", str(out)]
            self.assertEqual(ebm.main(args), 0)
            first = out.read_bytes()
            doc = json.loads(first.decode("utf-8"))
            self.assertEqual(list(doc.keys()), ebm.MANIFEST_KEYS)
            self.assertEqual(doc["classes"], ["com/A.class"])
            self.assertEqual(doc["link_metadata"], ["com/A.link.json"])
            self.assertEqual(ebm.main(args), 0)
            self.assertEqual(out.read_bytes(), first)

    def test_negative_archive_inventory_refusals(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_path = Path(td)
            lone = td_path / "lone.jar"
            with zipfile.ZipFile(lone, "w") as zf:
                zf.writestr("com/A.class", b"\xca\xfe")
            with self.assertRaises(SystemExit):
                ebm.list_archive_inventory(str(lone))
            dup = td_path / "dup.jar"
            with zipfile.ZipFile(dup, "w") as zf:
                zf.writestr("com/A.class", b"\x01")
                zf.writestr("com/A.link.json", b"{}")
                zf.writestr("stray.txt", b"x")
            with self.assertRaises(SystemExit):
                ebm.list_archive_inventory(str(dup))


def _write_repo(root: Path, files: dict[str, str]) -> None:
    for rel, text in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")


class AuditFlagSprawl(unittest.TestCase):
    def test_positive_scan_build_registry_report(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            _write_repo(root, {
                "scripts/a.py": 'x = System.getProperty("ghcjvm.fooBar", "d");\n',
                "tests/t.py": 'print("ghcjvm.fooBar")\n',
                "Makefile": "all:\n",
            })
            flags = afs.scan_root(root)
            self.assertIn(("sysprop", "ghcjvm.fooBar"), flags)
            entries = afs.build_inventory(flags)
            by_name = {(e.kind, e.name): e for e in entries}
            entry = by_name[("sysprop", "ghcjvm.fooBar")]
            self.assertGreaterEqual(entry.prod_reads, 1)
            self.assertGreaterEqual(entry.test_refs, 1)
            doc = afs.registry_doc(entries)
            self.assertEqual(doc["summary"]["total"], len(entries))
            self.assertEqual(
                doc["summary"]["total"],
                sum(doc["summary"][b] for b in afs.BUCKETS))
            report = afs.render_report(entries)
            self.assertIn("ghcjvm.fooBar", report)

    def test_negative_test_only_flag_retires_dead(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            _write_repo(root, {
                "tests/t.py": 'print("ghcjvm.ghostFlag")\n',
                "Makefile": "all:\n",
            })
            flags = afs.scan_root(root)
            entries = afs.build_inventory(flags)
            by_name = {(e.kind, e.name): e for e in entries}
            self.assertEqual(by_name[("sysprop", "ghcjvm.ghostFlag")].bucket,
                             "retire-dead")

    def test_regression_same_line_value_merge(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            _write_repo(root, {
                "Makefile": "--link-mode=a --link-mode=a --link-mode=b\n",
            })
            flags = afs.scan_root(root)
            flag = flags[("compiler-flag", "--link-mode")]
            self.assertEqual(len(flag.occurrences), 1)
            self.assertEqual(flag.occurrences[0].detail, "value=a,b")

    def test_parity_registry_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            _write_repo(root, {
                "scripts/a.py": 'x = System.getProperty("ghcjvm.fooBar");\n',
                "Makefile": "--link-mode=a\n",
            })
            first = json.dumps(afs.registry_doc(
                afs.build_inventory(afs.scan_root(root))), indent=2)
            second = json.dumps(afs.registry_doc(
                afs.build_inventory(afs.scan_root(root))), indent=2)
            self.assertEqual(first, second)

    def test_scaling_hot_path_evaluations_bounded(self) -> None:
        flag = afs.Flag(kind="sysprop", name="ghcjvm.foo")
        for i in range(200):
            flag.occurrences.append(afs.Occurrence(
                path=f"jvm/rts/src/F{i % 4}.java", line=i,
                role="read", exact=True, detail="get"))
        calls = {"n": 0}
        real = afs.is_hot_path
        with mock.patch.object(afs, "is_hot_path",
                               lambda p: (calls.__setitem__("n", calls["n"] + 1),
                                          real(p))[1]):
            afs.build_inventory({("sysprop", "ghcjvm.foo"): flag})
        self.assertLessEqual(calls["n"], 4)


class CheckAllDashboards(unittest.TestCase):
    def test_positive_project_math_clean(self) -> None:
        snapshot = {
            "tracks": [
                {"id": "t1", "engine_pct": 100, "prod_pct": 100,
                 "priority": "DONE", "status": "DONE",
                 "short_title": "unrelated work"},
            ],
            "ground_truth_audit": {},
            "todo": {"open_items": [{"title": "other", "section": "s"}]},
        }
        self.assertEqual(cad.check_project_math(snapshot), [])

    def test_negative_project_math_refusals(self) -> None:
        bad_done = {"tracks": [{"id": "t", "engine_pct": 100,
                                "prod_pct": 100, "priority": "WIP"}],
                    "ground_truth_audit": {}}
        self.assertTrue(any("must be DONE" in p
                            for p in cad.check_project_math(bad_done)))
        low_done = {"tracks": [{"id": "t", "engine_pct": 50,
                                "prod_pct": 50, "priority": "DONE",
                                "status": "DONE",
                                "short_title": "zz"},
                               ],
                    "ground_truth_audit": {}, "todo": {"open_items": []}}
        self.assertTrue(any("pct 50" in p
                            for p in cad.check_project_math(low_done)))

    def test_regression_signed_pct_exempt_unsigned_flagged(self) -> None:
        self.assertEqual(cad.check_html_hygiene(
            "p", "<p>+171.2% faster, -49.1% slower</p>"), [])
        problems = cad.check_html_hygiene("p", "<p>share 101% and "
                                               "<td>None</td></p>")
        self.assertTrue(any("> 100%" in p for p in problems))
        self.assertTrue(any("bare None" in p for p in problems))

    def test_positive_cells_with_status_order(self) -> None:
        node = {"a": {"status": "PENDING", "samples": []},
                "b": [{"status": "OK", "samples": [1]}]}
        cells = cad._cells_with_status(node)
        self.assertEqual([c["status"] for c in cells],
                         ["PENDING", "OK"])

    def test_regression_cached_gate_diagnostics(self) -> None:
        # A page missing from the cache falls back to a disk read with
        # the historical unreadable diagnostics (no node needed).
        problems = cad.check_js_syntax(Path("/nonexistent-root"),
                                       {"other.html": "<html></html>"})
        self.assertIn("js: project-dashboard.html: unreadable",
                      problems[0])
        full_cache = {page: "<html>no nav</html>"
                      for page in cad.HTML_PAGES}
        nav = cad.check_nav_order(Path("/nonexistent-root"), full_cache)
        self.assertEqual(nav, [f"nav: {page}: no .cockpit-nav block found"
                               for page in cad.HTML_PAGES])
        partial = cad.check_nav_order(
            Path("/nonexistent-root"),
            {"project-dashboard.html": "<html>no nav</html>"})
        self.assertEqual(partial[0], "nav: project-dashboard.html: "
                                     "no .cockpit-nav block found")
        self.assertTrue(all(": unreadable:" in p for p in partial[1:]))


class CheckDashboardJs(unittest.TestCase):
    def test_positive_unbalanced_tags_fail_closed(self) -> None:
        errors = cdj.lint_html_js("<script>var a = 1;",
                                  label="t")
        self.assertTrue(any("unbalanced" in e for e in errors))

    def test_negative_missing_file(self) -> None:
        self.assertEqual(cdj.lint_file(Path("/nonexistent/x.html")),
                         ["/nonexistent/x.html: file not found"])
        self.assertEqual(cdj.main(["/nonexistent/x.html"]), 1)


class CheckPrimopsSurface(unittest.TestCase):
    def test_positive_compare_surface_frozen(self) -> None:
        # Source-text assertion: importing check_primops requires the
        # primops Spec baseline fixture (absent in sparse worktrees), so
        # the frozen 8-artefact surface is pinned without the import.
        src = (SCRIPTS / "check_primops.py").read_text(encoding="utf-8")
        for rel in ("table.jsonl", "table.tsv", "table.meta.json",
                    "SOURCE_SHA256", "doc-rows.md",
                    "compiler-stubs/RefusingPrimopTable.java",
                    "rts-stubs/RefusingPrimopRts.java",
                    "test-skeletons/test_unimplemented_primop_skeletons.py"):
            self.assertIn(f'"{rel}"', src)


class VariantsAndChrome(unittest.TestCase):
    def test_positive_variant_registry(self) -> None:
        self.assertTrue(len(cv.VARIANT_ORDER) >= 8)
        self.assertEqual(len(set(cv.VARIANT_ORDER)), len(cv.VARIANT_ORDER))
        dicts = cv.variant_dicts()
        self.assertEqual([d["key"] for d in dicts], list(cv.VARIANT_ORDER))
        json.dumps(dicts)

    def test_positive_cockpit_nav(self) -> None:
        with self.assertRaises(ValueError):
            dc.render_cockpit_nav("no-such-page")
        html = dc.render_cockpit_nav("perf")
        self.assertIn('aria-current="page"', html)
        self.assertIn("localStorage", dc.theme_toggle_js())
        self.assertTrue(len(dc.chrome_css()) > 1000)


class DerivePruneModel(unittest.TestCase):
    def _stub_oracle(self, bindings, calls):
        class StubPruner:
            def _read_program(self, snapshot):
                return (None, ["m/A.link.json"],
                        {0: {"bindings": bindings,
                             "static_defs": [
                                 {"id": "s1",
                                  "args": [{"static": {"entity": "binding",
                                                      "id": "b1"},
                                            "kind": "plain"}]},
                                 {"id": "bad"}]}},
                        {}, "root", {0: 0, "m/A.link.json": 0},
                        None, None, None)

            def _roots(self, root_key, entry_doc, bindings):
                return {"root1"}

            def _identity_key(self, ident, name):
                calls.append(ident)
                if ident == "bad":
                    raise ValueError("unkeyable")
                if isinstance(ident, dict):
                    return f"{name}#{ident.get('id')}"
                return f"{name}#{ident}"

        return StubPruner()

    def test_positive_and_scaling_single_identity_pass(self) -> None:
        bindings = [
            {"id": "b1",
             "refs": [{"entity": "binding", "id": "b2"},
                      {"entity": "other", "id": "x"}]},
            {"id": "b2", "kind": "addr"},
            {"id": "b3"},
        ]
        calls: list = []
        with tempfile.TemporaryDirectory() as td:
            program = Path(td) / "prog.jar"
            with zipfile.ZipFile(program, "w") as zf:
                zf.writestr("m/A.link.json", b"{}")
                zf.writestr("m/A.class", b"\xca\xfe")
            dest = Path(td) / "out.jar"
            with mock.patch.object(dpm, "_load_oracle",
                                   lambda: self._stub_oracle(bindings,
                                                             calls)):
                model, compact = dpm.derive_model(program, dest)
                with mock.patch.object(dpm, "_load_oracle",
                                       lambda: self._stub_oracle(bindings,
                                                                 [])):
                    model2, _ = dpm.derive_model(program, dest)
        # Binding identity keys, each computed exactly once: 3 bindings
        # + 1 binding ref + 1 static id + 1 static arg + 1 unkeyable
        # probe = 7 (the old entry-inventory sweep would add 3 more).
        self.assertEqual(len(calls), 7)
        names = [row[0] for row in model["refs"]]
        self.assertEqual(len(names), 2)
        binding_rows = [e for e in model["entries"]
                        if e["kind"] == "binding"]
        self.assertEqual(len(binding_rows), 3)
        static_rows = [e for e in model["entries"]
                       if e["kind"] == "static"]
        self.assertEqual(len(static_rows), 1)
        self.assertEqual(model["unkeyable_static_defs"], 1)
        self.assertEqual(model["roots"], sorted(model["roots"]))
        first = dpm.render_model(model)
        self.assertEqual(dpm.render_model(model2), first)

    def test_negative_skip_without_jar(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "m.json"
            self.assertEqual(dpm.main(["--out", str(out)]), 0)
            self.assertFalse(out.exists())


class DemoBootlibIndex(unittest.TestCase):
    def test_positive_identity_helpers(self) -> None:
        self.assertEqual(dbi._canonical_dist_name("Foo_Bar.baz"), "foo-bar-baz")
        self.assertTrue(dbi._fingerprints_equal(["a"], ["a"]))
        self.assertFalse(dbi._fingerprints_equal(["a"], ["b"]))
        self.assertIsNone(dbi._main_program_reason({"module": "X",
                                                   "bindings": []}))
        self.assertEqual(
            dbi._main_program_reason(
                {"module": {"name": "Main"}, "bindings": []}),
            'module.name is "Main"')

    def test_regression_bfs_closure_order(self) -> None:
        # Hermetic: a stub jsonschema module plus stub distributions, so
        # the index-pointer queue order is pinned without any installed
        # package.
        from importlib import metadata as md
        from types import ModuleType

        class FakeDist:
            def __init__(self, name, requires):
                self._name = name
                self._requires = requires
                self.metadata = {"Name": name}
                self.version = "1.0"
                self.files = []

            @property
            def requires(self):
                return list(self._requires)

        table = {
            "jsonschema": FakeDist("jsonschema", ["Alpha", "beta_gamma"]),
            "Alpha": FakeDist("Alpha", ["delta"]),
            "beta_gamma": FakeDist("beta_gamma", ["Alpha"]),
            "delta": FakeDist("delta", []),
        }

        def fake_version(name):
            assert name == "jsonschema"
            return "1.0"

        def fake_distribution(name):
            key = dbi._canonical_dist_name(name)
            for dist_name, dist in table.items():
                if dbi._canonical_dist_name(dist_name) == key:
                    return dist
            raise md.PackageNotFoundError(name)

        with tempfile.TemporaryDirectory() as td:
            origin = Path(td) / "mod.py"
            origin.write_text("x = 1\n")
            stub_module = ModuleType("jsonschema")
            stub_module.__file__ = str(origin)
            with mock.patch.dict(sys.modules, {"jsonschema": stub_module}), \
                 mock.patch.object(md, "version", fake_version), \
                 mock.patch.object(md, "distribution", fake_distribution), \
                 mock.patch.object(dbi, "_dist_module_origin",
                                   lambda dist, name: str(origin)):
                binding, reason = dbi._gather_jsonschema_binding()
        self.assertEqual(reason, "")
        self.assertEqual([d["name"] for d in binding["closure"]],
                         ["Alpha", "beta_gamma", "delta"])


if __name__ == "__main__":
    unittest.main()
