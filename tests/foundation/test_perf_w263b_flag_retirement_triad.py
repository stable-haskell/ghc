#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W263b-02 triad: retired hot-path flags in Apply/Fiber/Scheduler.

Regression: core RTS read the retired fast-mode property at class init and
per turn, so an unset property silently selected slow/discarding-off paths.
Positive (+): committed fast default holds with the property unset or false.
Negative (-): setting the retired properties false cannot disable fast
paths; dead test-only audit entries are pruned, live flags are kept.
"""
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO))
from tests.foundation import _jvm_test_cache as jtc  # noqa: E402

FAST = "ghcjvm." + "fastRuntime"
TAIL = "ghcjvm.rts." + "releaseBoundedTail"
CORE = [REPO / "jvm/rts/src/ghcjvm/rts/Apply.java",
        REPO / "jvm/rts/src/ghcjvm/rts/Fiber.java",
        REPO / "jvm/rts/src/ghcjvm/rts/Scheduler.java"]


def _audit():
    spec = importlib.util.spec_from_file_location(
        "audit_flag_sprawl", REPO / "scripts/audit_flag_sprawl.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules["audit_flag_sprawl"] = mod
    spec.loader.exec_module(mod)
    return mod


class FlagRetirementTriadTest(unittest.TestCase):
    def test_regression_no_retired_flag_reads_in_core_rts(self):
        for path in CORE:
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(FAST, text, path.name)
            self.assertNotIn(TAIL, text, path.name)
            self.assertNotIn("getBoolean", text.split("allowUserFfi")[0][-200:]
                             if "allowUserFfi" in text else "")
        sched = CORE[2].read_text(encoding="utf-8")
        self.assertIn("static boolean isFastRuntime() {\n    return true;", sched)
        fiber = CORE[1].read_text(encoding="utf-8")
        self.assertNotIn("releaseBoundedTailFlag", fiber)
        self.assertIn("public void leaveBoundedTail() {\n    Capability c = mountedCap;",
                      fiber)

    def test_positive_committed_fast_default_and_negative_disable_refused(self):
        rts_classes = REPO / ".build/jvm/rts"
        self.assertTrue((rts_classes / "ghcjvm/rts/Scheduler.class").is_file(),
                        "run make rts-build-fast first")
        probe = (
            "package ghcjvm.rts;\n"
            "public class W263bProbe {\n"
            "  public static void main(String[] a) {\n"
            "    System.setProperty(\"ghcjvm.\" + \"fastRuntime\", \"false\");\n"
            "    System.setProperty(\"ghcjvm.rts.\" + \"releaseBoundedTail\", \"false\");\n"
            "    Scheduler s = new Scheduler(1);\n"
            "    boolean ok = Scheduler.isFastRuntime() && !s.recordsTrace()\n"
            "        && !s.trace.add(\"x\") && s.trace.isEmpty();\n"
            "    System.out.println(\"w263b fast=\" + Scheduler.isFastRuntime()\n"
            "        + \" traceOff=\" + !s.recordsTrace() + \" ok=\" + ok);\n"
            "    if (!ok) { System.exit(1); }\n"
            "  }\n}\n")
        with tempfile.TemporaryDirectory(prefix="w263b-") as td:
            src = Path(td) / "W263bProbe.java"
            src.write_text(probe, encoding="utf-8")
            out = jtc.cached_javac([src], classpath=tuple([rts_classes]),
                                   cache_root=REPO / ".build/test-javac-cache")
            run = subprocess.run(
                ["java", "-cp", f"{rts_classes}:{out}", "ghcjvm.rts.W263bProbe"],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertIn("ok=true", run.stdout)

    def test_positive_audit_prunes_dead_test_only_keeps_live(self):
        audit = _audit()
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            files = {
                "jvm/rts/src/ghcjvm/rts/F.java":
                    'boolean v = Boolean.getBoolean("ghcjvm.fixture.liveFlag");\n',
                "tests/test_dead.py":
                    'import os\nx = os.environ.get("GHC_JVM_FIXTURE_DEAD")\n'
                    'y = "-fjvm-target"\n',
            }
            for rel, content in files.items():
                p = root / rel
                p.parent.mkdir(parents=True, exist_ok=True)
                p.write_text(content, encoding="utf-8")
            entries = audit.build_inventory(audit.scan_root(root))
            names = {(e.kind, e.name) for e in entries}
            self.assertIn(("sysprop", "ghcjvm.fixture.liveFlag"), names)
            self.assertNotIn(("env", "GHC_JVM_FIXTURE_DEAD"), names)
            self.assertIn(("compiler-flag", "-fjvm-target"), names)
            reg = root / "reg.json"
            rep = root / "rep.md"
            self.assertEqual(audit.cmd_write(root, reg, rep), 0)
            self.assertEqual(audit.cmd_check(root, reg), 0)
            doc = json.loads(reg.read_text(encoding="utf-8"))
            self.assertEqual(doc["summary"]["total"], len(doc["flags"]))


if __name__ == "__main__":
    unittest.main()
