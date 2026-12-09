#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Pixel P0 ``bad exit code (3)`` bucket root cause (w263).

Live ``pixel-out/temurin-jar/junit.xml`` records 368 ``compile_and_run``
failures (``withFile001``, ``withBinaryFile001``, ``AtomicPrimops``,
``AtomicModifyIORef``, ``ado001``, ``ado-optimal``, ...) whose only
diagnostic is the bare ``bad exit code (3)``. Diagnosis (this slice):

* Run lane: ``ghc_testsuite_target_wrapper.py`` never returns 3 -- its
  refusals return 2 with an attributed ``UNSUPPORTED:`` line, and a
  successful launch is an ``execve`` of ``java -jar`` whose status is
  the JVM's own. A run-side exit 3 is therefore JarMain's link-refused
  verdict (``ghc-jvm: link refused: ...``, reproduced with a
  ``withFile``-shaped program on the pre-w250 jars: compile rc 0,
  run rc 3), never a wrapper invention.
* Compile lane (``scripts/ghc_jvm.py``): exit 3 is the validator
  refusal verdict, but three of its four sites were bare or silent --
  the receipt-fresh fingerprint mismatch returned 3 with no message
  at all, and the validator failures relied solely on relayed child
  output, so a validator that dies with empty output (crash, signal,
  import failure) surfaces as a bare exit 3 indistinguishable from
  the run lane's. That conflation is the spurious part fixable in
  the owned files: every validator refusal now emits an attributed
  stderr diagnostic (lane, validator rc, doc counts) before
  returning the unchanged exit 3. Successful builds stay
  byte-silent, so no golden output changes (INV-TEST-001/003).

Triad mapping:

* regression: a silently-failing validator (rc 1, empty output) and
  the receipt-fingerprint mismatch both returned bare/silent 3
  before the fix (parent source pinned via ``git show``); both now
  carry the ``validator refused`` attribution.
* positive (+): a succeeding validator still returns 0 silently; a
  real fresh-receipt build validates user docs only and returns 0;
  the wrapper still accepts a well-formed packaged JAR and returns
  no marker opts for a marker-free jar.
* negative (-): a failing validator with output keeps the relayed
  finding *and* gains attribution; a library mutation across full
  validation still refuses 3 (now attributed, original wording
  preserved); the demo-lane ``build_steps`` validator failure is
  attributed; wrapper refusals stay fail-closed at rc 2 (never 3,
  never a silent 0).

No Java compilation is needed (the wrapper legs are pure zipfile
checks; ``_jvm_test_cache.cached_javac`` is therefore unused) and no
test name is matched anywhere in the seam (INV-QUAL-006).
"""

from __future__ import annotations

import contextlib
import io
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT))

import ghc_jvm  # noqa: E402
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402

# Pre-change revision this slice was cut from (failing-first source legs
# load it via ``git show``; no checkout, no ``git log -S``).
_PRE_CHANGE_COMMIT = "cc58c5242546da372e952594e695252f15327bf2"


def _read_at_commit(relpath: str) -> str:
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (_PRE_CHANGE_COMMIT, relpath)],
        capture_output=True, cwd=str(ROOT))
    if proc.returncode != 0:
        raise unittest.SkipTest("git show unavailable: %s" % proc.stderr[:200])
    return proc.stdout.decode("utf-8")


def fake_validator_home(parent: Path, rc: int = 0, out: str = "") -> Path:
    """Stub ``jstg2`` package exiting ``rc`` and printing ``out``.

    Control travels by file because the child env is sanitized. An
    empty ``out`` with rc 1 is the silently-dying validator shape.
    """
    home = parent / "vhome"
    pkg = home / "jstg2"
    pkg.mkdir(parents=True)
    (pkg / "__init__.py").write_text("", encoding="utf-8")
    (pkg / "__main__.py").write_text(
        "import sys\n"
        "from pathlib import Path\n"
        "here = Path(__file__).resolve().parent\n"
        "outf = here / 'out.txt'\n"
        "if outf.is_file():\n"
        "    sys.stdout.write(outf.read_text(encoding='utf-8'))\n"
        "rcf = here / 'rc.txt'\n"
        "raise SystemExit(int(rcf.read_text(encoding='utf-8').strip()) "
        "if rcf.is_file() else 0)\n",
        encoding="utf-8")
    (pkg / "rc.txt").write_text("%d\n" % rc, encoding="utf-8")
    (pkg / "out.txt").write_text(out, encoding="utf-8")
    return home


class _ToolsBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="w263-exit3-"))
        self.addCleanup(lambda: __import__("shutil").rmtree(self.tmp, True))
        share = self.tmp / "share"
        share.mkdir()
        self.vhome = fake_validator_home(self.tmp)
        (self.tmp / "validator-pythonpath.txt").write_text("", encoding="utf-8")
        self.frontend = self.tmp / "frontend"
        self.frontend.write_bytes(b"fake-frontend")
        self.tools = {"bootlib_index": share / "bootlib.index.json",
                      "validator_home": self.vhome,
                      "validator_pythonpath": self.tmp / "validator-pythonpath.txt",
                      "frontend": self.frontend}
        self.lib = self.tmp / "Lib.jstg.json"
        self.lib.write_text("{}", encoding="utf-8")
        self.user = self.tmp / "User.jstg.json"
        self.user.write_text("{}", encoding="utf-8")

    def _validate(self, lib_docs, user_docs):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = ghc_jvm.validate_docs(self.tools, lib_docs, user_docs,
                                       60.0, lambda p: None, lambda p: None)
        return rc, err.getvalue()


class RegressionTest(_ToolsBase):
    """Regression: bare/silent validator exit 3 before the fix."""

    def test_regression_silent_validator_failure_is_attributed(self):
        (self.vhome / "jstg2" / "rc.txt").write_text("1\n", encoding="utf-8")
        rc, err = self._validate([str(self.lib)], [str(self.user)])
        self.assertEqual(rc, 3)
        self.assertIn("validator refused", err,
                      "silent validator failure must be attributed, got: %r" % err)
        self.assertIn("validator[full]", err)

    def test_regression_receipt_fingerprint_mismatch_is_attributed(self):
        before = ghc_jvm.docs_fingerprint([str(self.lib)])
        self.assertIsNotNone(before)
        mutated = ["0" * 64 for _ in before]
        err = io.StringIO()
        with mock.patch.object(ghc_jvm, "check_receipt",
                               return_value=(True, "fresh")), \
             mock.patch.object(ghc_jvm, "docs_fingerprint",
                               side_effect=[before, mutated]), \
             contextlib.redirect_stderr(err):
            rc = ghc_jvm.validate_docs(self.tools, [str(self.lib)], [],
                                       60.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 3)
        self.assertIn("validator refused", err.getvalue(),
                      "fingerprint refusal must not be silent, got: %r" % err.getvalue())

    def test_regression_parent_source_was_bare_and_silent(self):
        old = _read_at_commit("scripts/ghc_jvm.py")
        self.assertIn(
            "return 0 if docs_fingerprint(lib_docs) == before else 3", old)
        self.assertNotIn("validator refused:", old)
        self.assertNotIn("_validator_refusal", old)
        current = (ROOT / "scripts" / "ghc_jvm.py").read_text(encoding="utf-8")
        self.assertIn("validator refused:", current)
        self.assertIn("def _validator_refusal", current)


class PositiveTest(_ToolsBase):
    """Positive (+): success paths unchanged and silent."""

    def test_positive_succeeding_validator_returns_zero_silently(self):
        rc, err = self._validate([str(self.lib)], [str(self.user)])
        self.assertEqual(rc, 0)
        self.assertNotIn("validator refused", err)

    def test_positive_real_receipt_user_only_validation(self):
        import demo_bootlib_index
        try:
            from jstg2 import canonical
        except ImportError as exc:
            self.skipTest("jstg2 package not in this sparse checkout: %s" % exc)

        def lib_doc(module="Lib", unit="base"):
            return {
                "bindings": [], "constructors": [], "externals": [],
                "format": "jstg",
                "interface": {"hash": "0" * 32, "imports": []},
                "module": {"name": module, "unit": unit},
                "opt": "-O1", "opt_flags": [],
                "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
                "profile": {"jstg_abi": "jstg-2.2-draft",
                            "machine_model": "jvm64",
                            "profile_id": "stable-ghc-9.14",
                            "source_profile": "stable-ghc-9.14",
                            "word_bits": 64},
                "requires": [], "tycons": [], "version": "2.2-draft",
            }

        src = self.tmp / "src"
        src.mkdir()
        for name in ("LibA", "LibB"):
            (src / ("%s.jstg.json" % name)).write_bytes(
                canonical.render(lib_doc(module=name)))
        docs_list = self.tmp / "docs.txt"
        docs_list.write_text(
            "".join("%s/%s.jstg.json\n" % (src, n) for n in ("LibA", "LibB")),
            encoding="utf-8")
        snap = self.tmp / "snap"
        rc = demo_bootlib_index.main(
            ["build", "--docs-list", str(docs_list), "--snapshot-dir", str(snap),
             "--ghc-version", "9.14", "--ghc-src", "/nix/store/fake-src",
             "--frontend", str(self.frontend), "--jstg-abi", "jstg-2.2-draft",
             "--out", str(snap / "bootlib.index.json"),
             "--jstg2-home", str(ROOT)])
        self.assertEqual(rc, 0)
        self.assertTrue((snap / "validation-receipt.json").is_file())
        tools = {"bootlib_index": snap / "bootlib.index.json",
                 "validator_home": ROOT,
                 "validator_pythonpath": self.tmp / "validator-pythonpath.txt",
                 "frontend": self.frontend}
        user = self.tmp / "User.jstg.json"
        user.write_bytes(canonical.render(lib_doc(module="User")))
        lib_docs = [str(snap / "docs" / "LibA.jstg.json"),
                    str(snap / "docs" / "LibB.jstg.json")]
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = ghc_jvm.validate_docs(tools, lib_docs, [str(user)],
                                       120.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 0, err.getvalue())
        self.assertNotIn("validator refused", err.getvalue())

    def test_positive_wrapper_accepts_wellformed_jar(self):
        jar = self.tmp / "prog.jar"
        with zipfile.ZipFile(jar, "w") as zf:
            zf.writestr(zipfile.ZipInfo("META-INF/MANIFEST.MF"),
                        "Manifest-Version: 1.0\n"
                        "Main-Class: ghcjvm.rts.JarMain\n"
                        "Enable-Native-Access: ALL-UNNAMED\n\n")
        wrapper.check_target(str(jar))  # must not raise
        self.assertEqual(wrapper.prim_bounds_jvm_opts(str(jar)), [])
        self.assertEqual(wrapper.detect_target_kind(str(jar)), "jar")


class NegativeTest(_ToolsBase):
    """Negative (-): refusals fail closed, attributed, never silent 0."""

    def test_negative_failing_validator_output_preserved_and_attributed(self):
        (self.vhome / "jstg2" / "rc.txt").write_text("2\n", encoding="utf-8")
        (self.vhome / "jstg2" / "out.txt").write_text(
            "jstg2: Bad.jstg.json: invalid document\n", encoding="utf-8")
        rc, err = self._validate([str(self.lib)], [str(self.user)])
        self.assertEqual(rc, 3)
        self.assertIn("invalid document", err)
        self.assertIn("validator refused", err)
        self.assertIn("rc=2", err)

    def test_negative_mutation_across_full_validation_refuses(self):
        before = ghc_jvm.docs_fingerprint([str(self.lib)])
        self.assertIsNotNone(before)
        mutated = ["0" * 64 for _ in before]
        err = io.StringIO()
        with mock.patch.object(ghc_jvm, "docs_fingerprint",
                               side_effect=[before, mutated]), \
             contextlib.redirect_stderr(err):
            rc = ghc_jvm.validate_docs(self.tools, [str(self.lib)],
                                       [str(self.user)], 60.0,
                                       lambda p: None, lambda p: None)
        self.assertEqual(rc, 3)
        self.assertIn("library unreadable or changed during validation; refusing",
                      err.getvalue())
        self.assertIn("validator refused", err.getvalue())

    def test_negative_demo_lane_validator_failure_attributed(self):
        out = self.tmp / "out"
        out.mkdir()
        src = self.tmp / "Main.hs"
        src.write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
        for name in ("frontend", "compiler.jar", "rts.jar"):
            p = self.tmp / name
            p.write_bytes(b"x")
        args = SimpleNamespace(modules=[str(src)], opt="-O1",
                               initial_unique=None, unique_increment=None,
                               extra_frontend_args=[], boot_docs=None,
                               timeout=60.0, steps=None)

        def fake_step(a, name, argv, cwd):
            if name == "frontend":
                jstg_out = Path(argv[argv.index("--jstg-out") + 1])
                jstg_out.mkdir(parents=True, exist_ok=True)
                (jstg_out / "Main.jstg.json").write_text("{}", encoding="utf-8")
                return subprocess.CompletedProcess(argv, 0, "", "")
            self.assertEqual(name, "validator")
            return subprocess.CompletedProcess(argv, 1, "", "")

        err = io.StringIO()
        with mock.patch.object(ghc_jvm, "FRONTEND", self.tmp / "frontend"), \
             mock.patch.object(ghc_jvm, "COMPILER_JAR", self.tmp / "compiler.jar"), \
             mock.patch.object(ghc_jvm, "RTS_JAR", self.tmp / "rts.jar"), \
             mock.patch.object(ghc_jvm, "noted_step", side_effect=fake_step), \
             contextlib.redirect_stderr(err):
            rc = ghc_jvm.build_steps(args, out)
        self.assertEqual(rc, 3)
        self.assertIn("validator refused", err.getvalue())
        self.assertIn("rc=1", err.getvalue())
        self.assertFalse((out / "program.jar").exists())

    def test_negative_wrapper_refusal_is_two_never_three(self):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = wrapper.main([str(self.tmp / "missing.jar")], environ={})
        self.assertEqual(rc, 2)
        self.assertIn("UNSUPPORTED", err.getvalue())

    def test_negative_wrapper_empty_argv_refuses_two(self):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = wrapper.main([], environ={})
        self.assertEqual(rc, 2)
        self.assertIn("UNSUPPORTED", err.getvalue())
        self.assertIn("usage:", err.getvalue())


if __name__ == "__main__":
    unittest.main()
