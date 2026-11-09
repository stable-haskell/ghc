#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WT-5 verification suite for scripts/eco_ghcup.py.

Fast by default (audit mode + unit checks, no JVM). The heavyweight
JVM/native slice comparison runs only under ECO_GHCUP_RUN_SLICES=1::

    pytest tests/test_eco_ghcup.py
    ECO_GHCUP_RUN_SLICES=1 pytest tests/test_eco_ghcup.py -k slices
"""
from __future__ import annotations

import json
import os
import shutil
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import eco_ghcup as E

PINNED = Path("/nix/store/fzfi416zncwdg5hwkp80jl69jbz6fnjk-ghc-9.14.1-source")
REPORT = ROOT / "docs/reports/ECO-GHCUP.md"

RUN_SLICES = os.environ.get("ECO_GHCUP_RUN_SLICES") == "1"


def inputs_available() -> bool:
    d = E.discover()
    return bool(d["frontend"] and PINNED.is_dir())


class TestInventory(unittest.TestCase):
    def test_units_unique_and_shaped(self):
        inv = E.inventory()
        self.assertGreaterEqual(len(inv), 10)
        units = [b["unit"] for b in inv]
        self.assertEqual(len(units), len(set(units)))
        for b in inv:
            self.assertTrue(b["mods"] or b["hsc_mods"], b["unit"])
            self.assertTrue(b["lang"], b["unit"])
            self.assertIn(b["kind"], {
                "platform-metadata", "time-pure", "time-ffi",
                "archive-pure", "archive-io", "posix-ffi", "posix-pure",
                "build-tool"})

    def test_slice_sources_shaped(self):
        for src in (E.SLICE_A_HS, E.SLICE_B_HS):
            self.assertIn("module Main (main) where", src)
            self.assertIn("main :: IO ()", src)
            self.assertNotIn("\t", src)
            # No control characters: Haskell escapes must survive as
            # backslash pairs (raw-string embedding regression guard).
            bad = [c for c in src if c != "\n" and ord(c) < 0x20]
            self.assertEqual(bad, [])
        # Slices import REAL upstream ecosystem modules (no local models).
        for mod in ("GHC.Platform.ArchOS", "Data.Time.Calendar",
                    "Codec.Archive.Tar.Types"):
            self.assertIn(mod, E.SLICE_A_HS)
        for mod in ("Happy.Grammar", "Happy.Backend.LALR", "Flags"):
            self.assertIn(mod, E.SLICE_B_HS)
        self.assertNotIn("platformTriple", E.SLICE_A_HS)
        self.assertNotIn("tarChecksum", E.SLICE_A_HS)
        self.assertNotIn("expandTemplate", E.SLICE_B_HS)
        self.assertNotIn("firstSets", E.SLICE_B_HS)
        self.assertIn("\\n", E.SLICE_A_HS)
        names = [s["name"] for s in E.SLICE_SPECS]
        self.assertEqual(names, ["ghcup-platform-tar-time",
                                 "build-tool-hsc2hs-happy"])

    def test_compat_profile_names_versions(self):
        c = E.COMPAT_PROFILE
        for key in ("ghc_source", "jstg_abi", "rts_abi", "jvm",
                    "machine", "profiles"):
            self.assertTrue(c[key], key)
        self.assertIn("9.14", c["ghc_source"])
        self.assertIn("25", c["jvm"])


class TestAudit(unittest.TestCase):
    def test_audit_mode_deterministic(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            work = Path(tmp)
            rc1 = E.main(["--mode", "audit", "--work", str(work / "a")])
            rc2 = E.main(["--mode", "audit", "--work", str(work / "b")])
            self.assertEqual(rc1, 0)
            self.assertEqual(rc2, 0)
            sa = (work / "a/summary.json").read_bytes()
            sb = (work / "b/summary.json").read_bytes()
            ja, jb = json.loads(sa), json.loads(sb)
            # Work-dir paths differ; everything else must be stable.
            for doc in (ja, jb):
                doc["inputs"] = {}
            self.assertEqual(json.dumps(ja, sort_keys=True),
                             json.dumps(jb, sort_keys=True))

    def test_audit_ffi_counts(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            E.main(["--mode", "audit", "--work", tmp])
            s = json.loads(Path(tmp, "summary.json").read_text())
            self.assertEqual(s["schema"], 1)
            ffi = s["ffi"]
            self.assertGreater(ffi["unix"]["foreign_import"], 100)
            self.assertEqual(ffi["ghc-platform"]["foreign_import"], 0)
            self.assertEqual(ffi["tar"]["hsc"], 0)
            self.assertGreater(ffi["time"]["hs"], 20)

    def test_audit_ghcup_absent(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            E.main(["--mode", "audit", "--work", tmp])
            s = json.loads(Path(tmp, "summary.json").read_text())
            g = s["ghcup"]
            self.assertFalse(g["ghcup_present"])
            self.assertTrue(g["oracle_pkgs"]["unix-2.8.8.0"])
            self.assertIn("aeson", g["oracle_upper_missing"])


@unittest.skipUnless(inputs_available(), "frontend/pinned sources absent")
class TestFrontend(unittest.TestCase):
    def test_stage_env_hsc(self):
        d = E.discover()
        self.assertTrue(d["hsc2hs"], "no runnable hsc2hs in pin set")
        root = PINNED / "libraries/unix"
        src = root / "System/Posix/Env.hsc"
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            mir = Path(tmp) / "mir"
            ok, msg = E.stage_hsc(d["hsc2hs"], src, mir,
                                  "System.Posix.Env",
                                  E.hsc_include_dirs("posix-ffi", root),
                                  E.package_macros("unix-2.8.8.0"))
            self.assertTrue(ok, msg)
            staged = Path(msg)
            self.assertTrue(staged.is_file())
            self.assertIn("module System.Posix.Env",
                          staged.read_text(encoding="utf-8"))

    def test_frontend_emits_archos(self):
        d = E.discover()
        batch = next(b for b in E.inventory()
                     if b["unit"] == "ghc-platform-0.1.0.0")
        root = Path(batch["root"])
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            stage = Path(tmp) / "stage"
            stage.mkdir()
            obj = Path(tmp) / "obj"
            obj.mkdir()
            rec = E.run_frontend_batch(batch, root, {}, [], d["frontend"],
                                       stage, obj)
            self.assertTrue(rec["ok"], rec["log"])
            self.assertEqual(rec["emitted"],
                             ["GHC.Platform.ArchOS.jstg.json"])


class TestReport(unittest.TestCase):
    def test_report_exists_and_sectioned(self):
        self.assertTrue(REPORT.is_file(), f"missing {REPORT}")
        txt = REPORT.read_text(encoding="utf-8")
        for section in ("## Inputs (pinned, offline)",
                        "## Module compilation (.jstg.json / .class)",
                        "## JVM bytecode probe",
                        "## Runnable slices",
                        "## C-FFI audit per package",
                        "## Methods (deterministic recipes)",
                        "## Upstream ghcup dependency audit",
                        "## Remaining blockers for full ghcup"):
            self.assertIn(section, txt)
        self.assertIn("ghc-platform-0.1.0.0", txt)
        self.assertIn("tar-0.7.2.0", txt)
        self.assertIn("unix-2.8.8.0", txt)
        self.assertIn("happy-lib-2.1.5", txt)

    def test_report_totals_parse(self):
        txt = REPORT.read_text(encoding="utf-8")
        line = next(ln for ln in txt.splitlines()
                    if ln.startswith("Totals:"))
        self.assertIn("`.jstg.json` emitted", line)


@unittest.skipUnless(RUN_SLICES, "set ECO_GHCUP_RUN_SLICES=1 for JVM slices")
@unittest.skipUnless(inputs_available(), "frontend/pinned sources absent")
class TestSlices(unittest.TestCase):
    def test_slices_byte_identical(self):
        d = E.discover()
        for key in ("java", "oracle_ghc", "bootlib_index", "frontend",
                    "ghc_pkg"):
            self.assertTrue(d[key], f"missing input {key}")
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            work = Path(tmp)
            out_dir = work / "jstg"
            batches = E.do_compile(work, d, out_dir)
            self.assertTrue(any(b["ok"] for b in batches), batches)
            pkgdb = E.build_eco_pkgdb(work, d, batches)
            for unit in ("tar-0.7.2.0", "happy-lib-2.1.5",
                         "hsc2hs-0.68.10"):
                self.assertIn(unit, pkgdb["packages"], pkgdb)
            docs = sorted(str(p) for p in out_dir.glob("*.jstg.json"))
            self.assertTrue(docs)
            eco = {"docs": docs, "pkgdb": pkgdb["dir"],
                   "packages": pkgdb["packages"],
                   "eco_units": {b["unit"] for b in batches},
                   "top": str(work)}
            out = E.do_slices(work / "slices", d, True, eco)
            self.assertEqual(len(out), 2)
            for s in out:
                # Real ecosystem modules resolved: no synthetic fallback.
                self.assertTrue(s["eco_modules"], s)
                self.assertFalse(s["synthetic"], s)
                self.assertTrue(s["identical"], s)
                self.assertTrue(s["ok"], s)
                self.assertEqual(s["jvm_sha256"], s["native_sha256"])


class TestCleanEnv(unittest.TestCase):
    """+ / - credential stripping for child processes."""

    def test_strips_secrets_keeps_allowlist(self):
        old = dict(os.environ)
        try:
            os.environ["AWS_SECRET_ACCESS_KEY"] = "s3cr3t"
            os.environ["AWS_SESSION_TOKEN"] = "tok"
            os.environ["GITHUB_TOKEN"] = "gho_x"
            os.environ["OPENAI_API_KEY"] = "sk-x"
            os.environ["PATH"] = "/usr/bin:/bin"
            os.environ["TMPDIR"] = "/tmp"
            env = E._clean_env({"ECO_GHCUP_PROBE": "ghcup-slice"})
            for secret in ("AWS_SECRET_ACCESS_KEY", "AWS_SESSION_TOKEN",
                           "GITHUB_TOKEN", "OPENAI_API_KEY"):
                self.assertNotIn(secret, env, secret)
            self.assertEqual(env["PATH"], "/usr/bin:/bin")
            self.assertEqual(env["TMPDIR"], "/tmp")
            self.assertEqual(env["ECO_GHCUP_PROBE"], "ghcup-slice")
            # Caller environment is not mutated.
            self.assertEqual(os.environ["AWS_SECRET_ACCESS_KEY"], "s3cr3t")
        finally:
            os.environ.clear()
            os.environ.update(old)

    def test_child_process_sees_no_secret(self):
        old = dict(os.environ)
        try:
            os.environ["AWS_SECRET_ACCESS_KEY"] = "s3cr3t"
            probe = [sys.executable, "-c",
                     "import os,sys;sys.stdout.write("
                     "os.environ.get('AWS_SECRET_ACCESS_KEY','ABSENT'))"]
            with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
                r = E._run(probe, Path(tmp), 60)
            self.assertEqual(bytes(r.stdout), b"ABSENT")
        finally:
            os.environ.clear()
            os.environ.update(old)


class TestRawStdout(unittest.TestCase):
    """- raw-byte stdout comparison (CRLF vs LF is a mismatch)."""

    def test_crlf_is_mismatch(self):
        self.assertFalse(E._stdout_equal(b"hello\r\n", b"hello\n"))
        self.assertFalse(E._stdout_equal(b"hello\n", b"hello\r\n"))
        self.assertTrue(E._stdout_equal(b"hello\n", b"hello\n"))
        self.assertTrue(E._stdout_equal(b"", b""))

    def test_run_preserves_crlf_bytes(self):
        printf = shutil.which("printf")
        if not printf:
            self.skipTest("no printf binary")
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            r = E._run([printf, "a\r\nb\n"], Path(tmp), 60)
        self.assertEqual(bytes(r.stdout), b"a\r\nb\n")

    def test_run_raises_on_output_cap_overflow(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            with self.assertRaises(RuntimeError):
                E._run([sys.executable, "-c", "import sys; sys.stdout.write('x' * 200)"],
                       Path(tmp), 60, cap=64)


class TestExitPropagation(unittest.TestCase):
    """- non-zero exit whenever the requested mode fails."""

    def _ok_batches(self):
        return [{"unit": "x-1", "kind": "test-kind", "ok": True,
                 "attempted": ["M"], "staged_hsc": [], "hsc_fail": "",
                 "hsc_failed": False, "partial": False,
                 "emitted": ["M.jstg.json"], "log": ""}]

    def test_compile_failure_propagates(self):
        bad = [dict(self._ok_batches()[0], ok=False, log="boom")]
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            with mock.patch.object(E, "do_compile", return_value=bad):
                self.assertEqual(
                    E.main(["--mode", "compile", "--work", tmp]), 1)

    def test_compile_success_exits_zero(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            with mock.patch.object(E, "do_compile",
                                   return_value=self._ok_batches()):
                self.assertEqual(
                    E.main(["--mode", "compile", "--work", tmp]), 0)

    def test_classes_failure_propagates(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            with mock.patch.object(E, "do_compile",
                                   return_value=self._ok_batches()), \
                 mock.patch.object(E, "do_classes",
                                   return_value={"ok": False, "log": "x",
                                                 "classes": 0}):
                self.assertEqual(
                    E.main(["--mode", "classes", "--work", tmp]), 1)

    def test_slices_failure_propagates(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            with mock.patch.object(E, "do_compile",
                                   return_value=self._ok_batches()), \
                 mock.patch.object(E, "build_eco_pkgdb",
                                   return_value={"dir": "", "packages": [],
                                                 "log": "x"}), \
                 mock.patch.object(E, "do_slices", return_value=[
                     {"name": "s", "ok": False, "identical": False,
                      "log": "diff"}]):
                self.assertEqual(
                    E.main(["--mode", "slices", "--work", tmp]), 1)

    def test_slices_mode_batch_failure_propagates(self):
        bad = [dict(self._ok_batches()[0], ok=False, log="batch failed")]
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            with mock.patch.object(E, "do_compile", return_value=bad), \
                 mock.patch.object(E, "build_eco_pkgdb",
                                   return_value={"dir": "", "packages": [],
                                                 "log": "x"}), \
                 mock.patch.object(E, "do_slices", return_value=[
                     {"name": "s", "ok": True, "identical": True, "log": ""}]):
                self.assertEqual(
                    E.main(["--mode", "slices", "--work", tmp]), 1)

    def test_hsc_failure_marks_batch_not_ok(self):
        batch = {"unit": "fake-1", "root": "/nonexistent",
                 "lang": ["-XHaskell2010"], "packages": [],
                 "mods": ["Fake.Mod"], "hsc_mods": ["Fake.Hsc"],
                 "kind": "posix-ffi"}
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            work = Path(tmp)
            root = work / "src"
            (root / "Fake").mkdir(parents=True)
            (root / "Fake" / "Hsc.hsc").write_text(
                "module Fake.Hsc where\n", encoding="utf-8")
            (root / "Fake" / "Mod.hs").write_text(
                "module Fake.Mod where\n", encoding="utf-8")
            inputs = {"hsc2hs": "", "frontend": "/bin/false",
                      "tar_tarball": "", "zlib_tarball": "",
                      "hsc2hs_src": "", "happy_lib_src": ""}
            with mock.patch.object(E, "inventory", return_value=[batch]), \
                 mock.patch.object(E, "resolve_root", return_value=root):
                recs = E.do_compile(work, inputs, work / "jstg")
            self.assertEqual(len(recs), 1)
            rec = recs[0]
            self.assertTrue(rec["hsc_failed"], rec)
            self.assertTrue(rec["hsc_fail"], rec)
            self.assertFalse(rec["ok"], rec)

    def test_hsc_failure_with_frontend_ok_is_partial(self):
        batch = {"unit": "fake-1", "root": "/nonexistent",
                 "lang": ["-XHaskell2010"], "packages": [],
                 "mods": ["Fake.Mod"], "hsc_mods": ["Fake.Hsc"],
                 "kind": "posix-ffi"}
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            work = Path(tmp)
            out_dir = work / "jstg"
            out_dir.mkdir()
            root = work / "src"
            (root / "Fake").mkdir(parents=True)
            (root / "Fake" / "Hsc.hsc").write_text(
                "module Fake.Hsc where\n", encoding="utf-8")

            def fake_frontend(b, _root, _staged, _mirror, _fe, stage_out,
                              _obj):
                (stage_out / "Fake.Mod.jstg.json").write_text(
                    "{}", encoding="utf-8")
                return {"unit": b["unit"], "ok": True,
                        "emitted": ["Fake.Mod.jstg.json"],
                        "attempted": b["mods"] + b["hsc_mods"], "log": ""}

            inputs = {"hsc2hs": "/bin/false", "frontend": "frontend",
                      "tar_tarball": "", "zlib_tarball": "",
                      "hsc2hs_src": "", "happy_lib_src": ""}
            with mock.patch.object(E, "inventory", return_value=[batch]), \
                 mock.patch.object(E, "resolve_root", return_value=root), \
                 mock.patch.object(E, "run_frontend_batch",
                                   side_effect=fake_frontend):
                recs = E.do_compile(work, inputs, out_dir)
            self.assertEqual(len(recs), 1)
            rec = recs[0]
            self.assertTrue(rec["hsc_failed"], rec)
            self.assertTrue(rec["partial"], rec)
            self.assertFalse(rec["ok"], rec)


class TestReportPreserve(unittest.TestCase):
    """Regression: --mode report must not clobber summary.json."""

    def _marker_summary(self):
        d = E.discover()
        classes = {"ok": True, "classes": 3, "boot_classes": 2,
                   "ecosystem_classes": 1, "total_classes": 3,
                   "refused": 0, "refused_samples": [], "per_unit": {},
                   "boot_admitted": 0, "boot_refused": 0,
                   "ecosystem_admitted": 0, "ecosystem_refused": 0,
                   "log": "", "jar_sha256": ""}
        ghcup = {"ghcup_in_store": [], "store_dep_hits": {},
                 "oracle_pkgs": {}, "oracle_upper_missing": []}
        s = E.summarize(d, [], classes, [], {}, ghcup)
        s["batches"].append(
            {"unit": "marker-unit-9.9", "kind": "posix-ffi",
             "attempted": ["Marker.Mod"], "staged_hsc": [], "hsc_fail": "",
             "hsc_failed": False, "partial": False,
             "emitted": ["Marker.Mod.jstg.json"], "ok": True, "log": ""})
        return s

    def test_report_renders_without_overwrite(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            work = Path(tmp)
            spath = work / "summary.json"
            before = json.dumps(self._marker_summary(), indent=2,
                                sort_keys=True) + "\n"
            spath.write_text(before, encoding="utf-8")
            rpath = work / "ECO-GHCUP.md"
            rc = E.main(["--mode", "report", "--work", str(work)])
            self.assertEqual(rc, 0)
            self.assertEqual(spath.read_text(encoding="utf-8"), before)
            txt = rpath.read_text(encoding="utf-8")
            self.assertIn("marker-unit-9.9", txt)

    def test_report_without_summary_builds_fresh(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            rc = E.main(["--mode", "report", "--work", tmp,
                         "--summary", str(Path(tmp) / "fresh.json")])
            self.assertEqual(rc, 0)
            self.assertTrue((Path(tmp) / "fresh.json").is_file())


class TestInventoryModules(unittest.TestCase):
    """Regression: no module in two batches; CTimespec has one home."""

    def test_no_duplicate_modules_across_batches(self):
        seen: dict[str, str] = {}
        for b in E.inventory():
            for mod in b["mods"] + b.get("hsc_mods", []):
                self.assertNotIn(mod, seen,
                                 f"{mod} in {b['unit']} and {seen.get(mod)}")
                seen[mod] = b["unit"]

    def test_ctimespec_single_home(self):
        # CTimespec is needed transitively by the pure batch
        # (Easter -> Calendar -> Format -> SystemTime -> CTimespec).
        homes = [b["unit"] for b in E.inventory()
                 if "Data.Time.Clock.Internal.CTimespec"
                 in (b["mods"] + b.get("hsc_mods", []))]
        self.assertEqual(homes, ["time-1.15"])

    def test_compat_profile_exact_strings(self):
        c = E.COMPAT_PROFILE
        self.assertEqual(c["jstg_abi"], "jstg-2.2-draft")
        self.assertEqual(c["rts_abi"], "ghc-jvm-rts-0.4-draft")
        self.assertEqual(c["ghc_source_profile"], "stable-ghc-9.14")
        self.assertEqual(c["jvm_version"], "25")
        self.assertEqual(c["machine_model"], "64-bit")

    def test_unit_name_version_split(self):
        self.assertEqual(E._conf_name_version("tar-0.7.2.0"),
                         ("tar", "0.7.2.0"))
        self.assertEqual(E._conf_name_version("happy-lib-2.1.5"),
                         ("happy-lib", "2.1.5"))
        self.assertEqual(E._conf_name_version("time-1.15-ffi"),
                         ("time", "1.15-ffi"))
        self.assertEqual(E.unit_to_package("time-1.15-ffi"), "time")
        self.assertEqual(E.unit_to_package("ghc-internal"), "ghc-internal")


class TestRefusalAccounting(unittest.TestCase):
    """Per-package admitted/refused accounting from .link.json manifests."""

    def _make_jar(self, path: Path) -> None:
        def doc(unit, module, admitted, refused):
            bindings = [
                {"id": {"entity": "binding", "module": module,
                         "name": f"admit{i}", "ns": "v", "unit": unit},
                 "kind": "function", "refs": []}
                for i in range(admitted)]
            for i in range(refused):
                bindings.append(
                    {"id": {"entity": "binding", "module": module,
                             "name": f"nope{i}", "ns": "v", "unit": unit},
                     "kind": "refused", "refs": [],
                     "refusal": (f"value Missing.dep{i} from unit "
                                 "elsewhere-9 is not in the program")})
            return {"unit": unit, "module": module, "bindings": bindings,
                    "constructors": [], "format": 1}
        with zipfile.ZipFile(path, "w") as zf:
            zf.writestr("hs/tar/Tar.link.json",
                        json.dumps(doc("tar-9.9", "Tar.Mod", 2, 1)))
            zf.writestr("hs/time/Time.link.json",
                        json.dumps(doc("time-9.9", "Time.Mod", 3, 0)))
            zf.writestr("hs/boot/Boot.link.json",
                        json.dumps(doc("ghc-internal", "Boot.Mod", 5, 2)))

    def test_audit_groups_eco_vs_boot(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            jar = Path(tmp) / "probe.jar"
            self._make_jar(jar)
            audit = E.audit_link_jar(jar, {"tar-9.9", "time-9.9"})
        self.assertTrue(audit["ok"], audit)
        per = audit["per_unit"]
        self.assertEqual(per["tar-9.9"]["admitted"], 2)
        self.assertEqual(per["tar-9.9"]["refused"], 1)
        self.assertEqual(per["tar-9.9"]["package"], "tar")
        self.assertTrue(per["tar-9.9"]["ecosystem"])
        self.assertEqual(per["time-9.9"]["refused"], 0)
        self.assertFalse(per["ghc-internal"]["ecosystem"])
        t = audit["totals"]
        self.assertEqual(t["ecosystem_admitted"], 5)
        self.assertEqual(t["ecosystem_refused"], 1)
        self.assertEqual(t["boot_refused"], 2)
        self.assertEqual(t["ecosystem_manifests"], 2)
        self.assertEqual(t["boot_manifests"], 1)
        top = per["tar-9.9"]["top_refusals"]
        self.assertEqual(len(top), 1)
        self.assertEqual(top[0]["count"], 1)
        self.assertIn("not in the program", top[0]["reason"])

    def test_report_names_per_package_counts(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            jar = Path(tmp) / "probe.jar"
            self._make_jar(jar)
            audit = E.audit_link_jar(jar, {"tar-9.9", "time-9.9"})
        t = audit["totals"]
        classes = {"ok": True, "classes": t["manifests"],
                   "total_classes": t["manifests"],
                   "boot_classes": t["boot_manifests"],
                   "ecosystem_classes": t["ecosystem_manifests"],
                   "refused": t["refused"],
                   "ecosystem_refused": t["ecosystem_refused"],
                   "boot_refused": t["boot_refused"],
                   "ecosystem_admitted": t["ecosystem_admitted"],
                   "boot_admitted": t["boot_admitted"],
                   "refused_samples": [], "per_unit": audit["per_unit"],
                   "log": "", "jar_sha256": ""}
        summary = E.summarize({}, [], classes, [], {}, {
            "ghcup_in_store": [], "store_dep_hits": {},
            "oracle_pkgs": {}, "oracle_upper_missing": []})
        txt = E.render_report(summary)
        self.assertIn("| tar-9.9 | tar | ecosystem | 1 | 2 | 1 |", txt)
        self.assertIn("| ghc-internal | ghc-internal | boot/base |", txt)
        self.assertIn("refused bindings", txt)
        # The old false claim named boot bindings as the refusal source.
        self.assertNotIn("stay refused per ADR 0012", txt)


class TestSliceEcoImports(unittest.TestCase):
    """Verified (not trusted) ecosystem refs in the slice Main doc."""

    def test_parses_eco_units_and_ignores_main(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            doc = {
                "module": "Main",
                "bindings": [
                    {"binder": {"id": {"entity": "binding",
                                       "module": "Main", "name": "main",
                                       "ns": "v", "unit": "main"}}},
                    {"x": {"entity": "binding", "module": "Tar.Types",
                            "name": "f", "ns": "v",
                            "unit": "tar-0.7.2.0"}},
                    {"y": {"entity": "binding",
                            "module": "Data.ByteString.Internal.Type",
                            "name": "g", "ns": "v",
                            "unit": "bytestring-0.12.2.0"}},
                ],
            }
            p = Path(tmp) / "Main.jstg.json"
            p.write_text(json.dumps(doc), encoding="utf-8")
            got = E.slice_eco_imports(p, {"tar-0.7.2.0", "time-1.15"})
        self.assertEqual(got, ["tar-0.7.2.0 :: Tar.Types"])


if __name__ == "__main__":
    unittest.main()
