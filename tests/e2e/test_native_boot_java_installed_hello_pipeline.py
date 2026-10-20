# SPDX-License-Identifier: Apache-2.0
"""Explicit boot-Java validation hello via the installed native CLI.

Acceptance for the FIRST current-candidate install trial (EARLY, no
broad claim): a fresh Main.hs OUTSIDE the checkout compiles via the
native-installed compiler command WITH the explicit boot-Java
validation triple plus --timings; the compiler stderr must show the
BootJava validation interval opened AND closed returned; the compile
must then succeed (rc 0, Main.jar present); ONLY the built program is
copied elsewhere and launched TWICE with exact bytes.

Profile under test (explicitly UNQUALIFIED trial profile, recorded
BEFORE the run; not a performance or compatibility claim): deadline
60000 ms, heap 2g, PATH /usr/bin:/bin. The older 2000 ms bound covered
only a small Java fixture and is NOT reused for this 207-doc trial.
The 60000 ms bound sits inside the existing CPU60 / tree-4GiB /
overall-600s caps. Default-off behavior is preserved: validation runs
here ONLY because the explicit triple is passed; plain no-flags UX
remains pending until automatic selection is proven wired (never
claimed by this file).

A timing END line with outcome=returned ALONE is not validation
PASS: this leg binds the actual caller route -- the gate ran, the
compile then succeeded, the artifact exists, the copy is hash-equal,
and both runs produce exact bytes. Pre/post tool-digest equality and
the complete doc set are enforced inside the compiler (any failure
refuses the build loudly); they are not re-proven here.

Leg (real execution under the admitted controller; SKIPS LOUDLY when
the admitted-controller env is absent, and a skip is NOT acceptance):

  boot-java-explicit-hello-twice: fresh Main.hs -> native-installed
      compile with the explicit triple + --timings -> BootJava
      BEGIN/END returned in compiler stderr + rc 0 -> ONLY the jar
      copied elsewhere -> two clean-env runs: exact `Hello JVM!\n`
      (11 B), empty stderr, rc 0 each.

Admission mirrors `native-installed-hello-check`: requires
`GHC_JVM_NATIVE_PLAN_LEASED=1` plus the installed native CLI
(`GHC_JVM_DEMO_CMD`) and the caller-bound compiler profile
(`GHC_JVM_TEST_COMPILER_PROFILE`); otherwise the leg SKIPS LOUDLY.
All Haskell sources are generated at runtime in owned tmp dirs
OUTSIDE the checkout (no fixture files).

Infrastructure: this file defines NO child-running helpers of its
own. It reuses the maintained CLI-basics helpers (`_prologue` for
admission/gating, `_compile` as the only compiler call site,
`_record_inputs` for exact argv/input bindings, `_stable_files`,
`_place_only_jar` for the copy-only rule, `_run_jar` as the only
program-run call site, `_assert_file_bindings` for the end-of-leg
stability check) plus `demo.fresh_work` / `demo.retain_build`. No
network. No historical /tmp artifacts at runtime.

Status: UNRUN in this shell (owed to the admitted heavy window owned
by Root). Run under the admitted controller as:
`python3 -B -u tests/e2e/test_native_boot_java_installed_hello_pipeline.py
NativeBootJavaInstalledHelloPipeline.test_explicit_boot_java_hello_twice -v`
"""
from __future__ import annotations

import importlib.util
import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASICS_SPEC = importlib.util.spec_from_file_location(
    "native_installed_cli_basics_for_boot_java",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert BASICS_SPEC is not None and BASICS_SPEC.loader is not None
basics = importlib.util.module_from_spec(BASICS_SPEC)
sys.modules[BASICS_SPEC.name] = basics
BASICS_SPEC.loader.exec_module(basics)

# Explicit trial profile, recorded BEFORE the run. Unqualified: the
# 2000 ms bound covered only a small fixture; 60000 ms is chosen for
# this first bulk-207 trial inside existing caps, not as a claim.
BOOT_DEADLINE_MS = "60000"
BOOT_HEAP = "2g"
BOOT_PATH = "/usr/bin:/bin"

# Complete-207 boot-doc set binding (recorded from Root's read of the
# original R5 index; the trial prefix must carry this exact set).
# The per-doc source/tool hashes plus the passing compile through
# the gate supply validation proof; this file adds no inventory.
EXPECTED_INDEX_BYTES = 32532
EXPECTED_INDEX_SCHEMA = 1
EXPECTED_INDEX_DOCS = 207


def _dir_names(root: Path) -> list[str]:
    """Owned-directory contents snapshot for the cleanup check."""
    return sorted(entry.name for entry in root.iterdir())


class NativeBootJavaInstalledHelloPipeline(unittest.TestCase):
    maxDiff = 4096

    def test_explicit_boot_java_hello_twice(self) -> None:
        """Fresh Main.hs -> explicit-triple + timings compile with
        BootJava BEGIN/END returned in compiler stderr -> ONLY the jar
        copied elsewhere -> two clean-env runs with exact bytes."""
        pro = basics._prologue(self, "bootjava")
        logdir = pro.logdir
        work = basics.demo.fresh_work(self, "native-cli-bootjava-")
        (work / "Main.hs").write_text(basics.HELLO_SRC, encoding="utf-8")
        # Copy dir pre-created so the recorded run commands name the
        # copied jar and match the actual run argv below.
        elsewhere = basics.demo.fresh_work(self, "native-cli-bootjava-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli),
                        "--boot-java-deadline-ms", BOOT_DEADLINE_MS,
                        "--boot-java-heap", BOOT_HEAP,
                        "--boot-java-path", BOOT_PATH,
                        "--timings", "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied)],
            "run-2": [str(pro.java), "-jar", str(copied)],
        }
        files = basics._stable_files(pro)
        files["acceptance_test"] = basics._file_binding(Path(__file__))
        # The boot-doc index lives in the installed prefix that provides
        # this CLI (prefix/bin/<command>); derive it, never guess it.
        prefix = Path(pro.cli).parent.parent
        index_path = prefix / "share" / "ghc-jvm" / "bootlib.index.json"
        files["bootlib_index"] = basics._file_binding(index_path)
        bindings = basics._record_inputs(self, logdir, files=files,
                                         commands=commands)
        # The trial must carry the complete 207-doc set, not one small
        # fixture. Shape only: per-doc source/tool hashes plus the
        # passing compile through the gate supply validation proof.
        index_bytes = index_path.read_bytes()
        self.assertEqual(len(index_bytes), EXPECTED_INDEX_BYTES,
                         f"bootlib index size changed: {len(index_bytes)}\nlog: {logdir}")
        index = json.loads(index_bytes.decode("utf-8"))
        self.assertEqual(index.get("schema"), EXPECTED_INDEX_SCHEMA,
                         f"bootlib index schema changed\nlog: {logdir}")
        docs = index.get("docs")
        self.assertIsInstance(docs, list)
        self.assertEqual(len(docs), EXPECTED_INDEX_DOCS,
                         f"bootlib index lists {len(docs)} docs, not 207\nlog: {logdir}")
        for entry in docs:
            self.assertIsInstance(entry.get("path"), str)
            self.assertTrue(entry["path"],
                            f"bootlib index entry without path\nlog: {logdir}")
            digest = entry.get("sha256")
            self.assertIsInstance(digest, str)
            self.assertRegex(digest, r"\A[0-9a-f]{64}\Z",
                             f"bootlib index entry without 64-hex sha256\nlog: {logdir}")
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        basics.demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"explicit-profile compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        # The gate ran through the actual caller route: exactly one
        # BootJava interval opened and then closed returned, in order,
        # AND the compile succeeded. An END line alone is NOT PASS.
        lines = cpl.stderr.split(b"\n")
        begin_at = [pos for pos, line in enumerate(lines)
                    if b"BEGIN boot-java-validation" in line]
        end_at = [pos for pos, line in enumerate(lines)
                  if b"END boot-java-validation" in line]
        self.assertEqual(len(begin_at), 1,
                         f"expected exactly one BootJava BEGIN, got {len(begin_at)}\nlog: {logdir}")
        self.assertEqual(len(end_at), 1,
                         f"expected exactly one BootJava END, got {len(end_at)}\nlog: {logdir}")
        self.assertLess(begin_at[0], end_at[0],
                        f"BootJava END precedes BEGIN\nlog: {logdir}")
        self.assertIn(b"outcome=returned", lines[end_at[0]],
                      f"BootJava END without returned: {lines[end_at[0]]!r}\nlog: {logdir}")
        basics._place_only_jar(self, pro, jar, copied)
        for label in ("run-1", "run-2"):
            before_tmp = _dir_names(pro.tmp)
            before_home = _dir_names(pro.home)
            run = basics._run_jar(self, pro, label, commands[label], elsewhere)
            self.assertEqual(run.returncode, 0,
                             f"{label} rc={run.returncode}\nlog: {logdir}")
            self.assertEqual(run.stdout, basics.HELLO_OUT,
                             f"{label} stdout={run.stdout!r}\nlog: {logdir}")
            self.assertEqual(len(run.stdout), 11)
            self.assertEqual(run.stderr, b"",
                             f"{label} stderr={run.stderr!r}\nlog: {logdir}")
            self.assertEqual(_dir_names(pro.tmp), before_tmp,
                             f"{label} left residue in owned tmp\nlog: {logdir}")
            self.assertEqual(_dir_names(pro.home), before_home,
                             f"{label} left residue in owned home\nlog: {logdir}")
        basics._assert_file_bindings(self, bindings)


if __name__ == "__main__":
    unittest.main()
