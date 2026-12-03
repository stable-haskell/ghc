#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: serial ghc-config pre-warm for makefile tests.

See Note [Serial ghc-config pre-warm for makefile tests] in
``scripts/run_upstream_runtests.py``: every test ``Makefile`` includes
``$(TOP)/mk/boilerplate.mk``, which builds
``$(TOP)/ghc-config/ghc-config`` on demand and generates a per-compiler
``mk`` config via ``-include``.  On a fresh staged top both artifacts
are always missing, so the first parallel makefile tests race to build
them: losers die with make exit 2 before their recipe runs, and winners
capture the ``ghc --make`` progress chatter in the test's own
stdout/stderr.  Upstream CI is immune in steady state because its
persistent tree already carries both artifacts, so the runner now warms
both serially with the tree's own recipe semantics before spawning the
driver.

* regression: the per-compiler ``mk`` filename computed by
  :func:`ghc_config_mk_name` is byte-identical to real ``make``'s own
  expansion of the replicated ``sanitized_hc``/``test_hc_hash``
  computation (``make`` itself is the oracle); and warming a cold
  scratch tree with a fake compiler produces a working binary plus
  config ``mk`` (both missing before the fix, when no such function
  existed);
* positive (``+``): valid boundary corpus -- the warmed binary is
  built with the exact recipe argv, the ``mk`` content is byte-exact,
  a second warm-up is a no-op, a touched ``.hs`` rebuilds, a newer
  binary regenerates the ``mk``, and the pre-warm bounds stay sane;
* negative (``-``): multi-token ``TEST_HC`` commands, missing or
  non-executable compilers, a missing ``ghc-config.hs``, an
  unwritable top, and a failing build all refuse or fail open
  deterministically (warn and return ``False``, never raise, never
  half-write the ``mk``).

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003) or benchmark kernels (INV-TEST-004): the oracle is
the local ``make`` binary's own expansion plus fake-compiler scratch
trees, never the real driver or a real test name.
"""

from __future__ import annotations

import importlib.util
import io
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

# The replicated make-side computation (verbatim logic of
# testsuite/mk/boilerplate.mk's sanitized_hc/test_hc_hash/gh_config_mk
# lines, with TEST_HC arriving from the environment).  The oracle test
# below runs this with the real make binary.
MINI_MAKEFILE = """\
empty=
space=$(empty) $(empty)
sanitized_hc := $(subst $(space),_,$(subst :,_,$(subst /,_,$(subst \\\\,_,$(TEST_HC)))))
test_hc_hash := $(shell \\
  if command -v openssl >/dev/null 2>&1; then \\
    openssl dgst -sha256 $(TEST_HC) | awk '{print substr($$2, 1, 8)}'; \\
  elif command -v sha256sum >/dev/null 2>&1; then \\
    sha256sum $(TEST_HC) | awk '{print substr($$1, 1, 8)}'; \\
  elif command -v shasum >/dev/null 2>&1; then \\
    shasum -a 256 $(TEST_HC) | awk '{print substr($$1, 1, 8)}'; \\
  else \\
    echo "no_hash"; \\
  fi)
ghc_config_mk = $(test_hc_hash)_ghcconfig$(sanitized_hc).mk
.PHONY: print-name
print-name:
\t@echo '$(ghc_config_mk)'
"""

MAKE = shutil.which("make") or shutil.which("gmake")

# Fake compiler body: logs its argv, then acts as ``ghc --make`` by
# writing an executable canned-output script at the ``-o`` operand
# (``FAKE_RC`` nonzero makes the build fail without touching it).
FAKE_GHC = """\
#!/bin/sh
echo "$@" >> "$FAKE_LOG"
if [ "${FAKE_RC:-0}" != "0" ]; then exit 1; fi
prev=""
for a in "$@"; do
  if [ "$prev" = "-o" ]; then
    printf '#!/bin/sh\\necho "FAKE_BINDING := yes"\\n' > "$a"
    chmod +x "$a"
  fi
  prev="$a"
done
exit 0
"""


def _write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)


def _scratch_top() -> tempfile.TemporaryDirectory:
    tmp = tempfile.TemporaryDirectory(prefix="pixel-stock-3-residuals-")
    top = Path(tmp.name)
    (top / "ghc-config").mkdir()
    (top / "mk").mkdir()
    (top / "ghc-config" / "ghc-config.hs").write_text(
        "-- fake ghc-config source\n", encoding="utf-8")
    return tmp


def _env_for(fake: Path, path: str, extra: str = "-flag1 -flag2") -> dict:
    env = dict(os.environ)
    env["TEST_HC"] = str(fake)
    env["EXTRA_HC_OPTS"] = extra
    env["PATH"] = path
    env["FAKE_LOG"] = str(fake.parent / "argv.log")
    return env


class PrewarmRegressionTest(unittest.TestCase):
    """Regression: mk naming matches make; cold trees get warmed."""

    @unittest.skipUnless(
        MAKE and shutil.which("awk"), "needs make and awk for the oracle")
    def test_mk_name_matches_make_expansion(self):
        # Failing-first shape: before the fix no such function existed
        # (AttributeError); after the fix every name must equal make's
        # own expansion over path shapes make defines (slashes,
        # backslashes, colons; whitespace is out of scope by design).
        cases = []
        with tempfile.TemporaryDirectory() as tmp:
            real = Path(tmp) / "fake-ghc"
            real.write_bytes(b"fake-compiler-bytes")
            cases.append(str(real))
            cases.append(str(Path(tmp) / "no-such-compiler"))
            # Singles are kept, doubled backslashes are folded -- make
            # matches only the two-character sequence (see the Note).
            cases.append("single\\back:colon/slash")
            cases.append("doubled" + chr(92) * 2 + "back:colon/slash")
            (Path(tmp) / "mini.mk").write_text(MINI_MAKEFILE, encoding="utf-8")
            for case in cases:
                with self.subTest(case=case):
                    child = dict(os.environ, TEST_HC=case)
                    proc = subprocess.run(
                        [MAKE, "-s", "-f", str(Path(tmp) / "mini.mk"),
                         "print-name"],
                        cwd=tmp, env=child, capture_output=True, text=True,
                        timeout=120, check=False)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    oracle = proc.stdout.strip()
                    self.assertEqual(
                        runner.ghc_config_mk_name(case, child["PATH"]), oracle)

    def test_cold_tree_gets_binary_and_mk(self):
        # Failing-first shape: pre-change the runner warmed nothing,
        # so a fresh top keeps missing both artifacts; post-change the
        # warm-up builds them with a fake compiler.
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        fake = top / "ghc"
        _write_exe(fake, FAKE_GHC)
        env = _env_for(fake, os.environ.get("PATH", ""))
        self.assertTrue(runner.prewarm_ghc_config(top, str(fake), env))
        binary = top / "ghc-config" / "ghc-config"
        self.assertTrue(binary.is_file() and os.access(binary, os.X_OK))
        mk_files = list((top / "mk").glob("*_ghcconfig*.mk"))
        self.assertEqual(len(mk_files), 1)
        self.assertEqual(
            mk_files[0].name, runner.ghc_config_mk_name(str(fake)))
        self.assertEqual(
            mk_files[0].read_text(encoding="utf-8"), "FAKE_BINDING := yes\n")
        # The Note anchor the fix is documented under exists exactly
        # once, with a See-reference at the call site (INV-QUAL-004).
        body = (SCRIPTS / "run_upstream_runtests.py").read_text(
            encoding="utf-8")
        title = "Serial ghc-config pre-warm for makefile tests"
        self.assertEqual(body.count("Note [%s]" % title), 2)
        self.assertIn("See Note [%s]" % title, body)


class PrewarmPositiveTest(unittest.TestCase):
    """Positive (+): exact recipe, byte-exact mk, up-to-date no-op."""

    def _warmed(self, extra="-flag1 -flag2"):
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        fake = top / "ghc"
        _write_exe(fake, FAKE_GHC)
        env = _env_for(fake, os.environ.get("PATH", ""), extra)
        self.assertTrue(runner.prewarm_ghc_config(top, str(fake), env))
        return tmp, top, fake, env

    def test_build_uses_exact_recipe_argv(self):
        # The build command is byte-identical to boilerplate.mk's own
        # recipe: TEST_HC + EXTRA_HC_OPTS words + --make -o <bin> <hs>
        # (the fake logs ``$@``, i.e. everything after its own path).
        _tmp, top, fake, env = self._warmed()
        logged = (top / "argv.log").read_text(encoding="utf-8").strip()
        binary = top / "ghc-config" / "ghc-config"
        hs = top / "ghc-config" / "ghc-config.hs"
        self.assertEqual(
            logged,
            " ".join(["-flag1", "-flag2", "--make",
                      "-o", str(binary), str(hs)]))

    def test_staged_shape_warms_despite_readonly_top(self):
        # Boundary: a staged top keeps the store's 0555 mode on the
        # top directory while children are owner-writable -- warming
        # must proceed (the artifacts live in the children).
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        fake = top / "ghc"
        _write_exe(fake, FAKE_GHC)
        top.chmod(0o555)
        self.addCleanup(lambda: top.chmod(0o755))
        env = _env_for(fake, os.environ.get("PATH", ""))
        self.assertTrue(runner.prewarm_ghc_config(top, str(fake), env))
        self.assertTrue((top / "ghc-config" / "ghc-config").is_file())
        self.assertEqual(len(list((top / "mk").glob("*_ghcconfig*.mk"))), 1)

    def test_second_warm_is_noop(self):
        # Steady state: nothing rebuilt, compiler never re-invoked.
        _tmp, top, fake, env = self._warmed()
        log = top / "argv.log"
        before = log.read_bytes()
        binary = top / "ghc-config" / "ghc-config"
        mk = next((top / "mk").glob("*_ghcconfig*.mk"))
        before_bin, before_mk = binary.stat().st_mtime_ns, mk.stat().st_mtime_ns
        self.assertTrue(runner.prewarm_ghc_config(top, str(fake), env))
        self.assertEqual(log.read_bytes(), before)
        self.assertEqual(binary.stat().st_mtime_ns, before_bin)
        self.assertEqual(mk.stat().st_mtime_ns, before_mk)

    def test_touched_hs_rebuilds_and_regenerates(self):
        # Boundary: a newer .hs rebuilds the binary, and the newer
        # binary regenerates the mk (make -include remake semantics).
        _tmp, top, fake, env = self._warmed()
        log = top / "argv.log"
        calls_before = len(log.read_text(encoding="utf-8").splitlines())
        hs = top / "ghc-config" / "ghc-config.hs"
        binary = top / "ghc-config" / "ghc-config"
        mk = next((top / "mk").glob("*_ghcconfig*.mk"))
        mk_before = mk.stat().st_mtime_ns
        newer = max(binary.stat().st_mtime, mk.stat().st_mtime) + 5
        os.utime(hs, (newer, newer))
        self.assertTrue(runner.prewarm_ghc_config(top, str(fake), env))
        calls_after = len(log.read_text(encoding="utf-8").splitlines())
        # Exactly one rebuild (the ``ghc --make`` invocation logs; the
        # silent binary regeneration does not) plus a newer mk file.
        self.assertEqual(calls_after, calls_before + 1)
        self.assertGreater(mk.stat().st_mtime_ns, mk_before)

    def test_timeouts_are_bounded(self):
        self.assertIsInstance(runner.PREWARM_BUILD_TIMEOUT, int)
        self.assertIsInstance(runner.PREWARM_GEN_TIMEOUT, int)
        self.assertGreater(runner.PREWARM_BUILD_TIMEOUT, 0)
        self.assertGreater(runner.PREWARM_GEN_TIMEOUT, 0)
        self.assertLessEqual(runner.PREWARM_BUILD_TIMEOUT, 600)
        self.assertLessEqual(runner.PREWARM_GEN_TIMEOUT, 600)


class PrewarmNegativeTest(unittest.TestCase):
    """Negative (-): out-of-scope and broken inputs fail open."""

    def test_multi_token_test_hc_skips_silently(self):
        # Jar-adapter commands (and spaced paths) are out of scope:
        # silent False, nothing executed.
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        err = io.StringIO()
        with redirect_stderr(err):
            self.assertFalse(runner.prewarm_ghc_config(
                top, "python -B /path/to/adapter.py", dict(os.environ)))
        self.assertEqual(err.getvalue(), "")
        self.assertEqual(list((top / "mk").glob("*.mk")), [])
        self.assertFalse((top / "ghc-config" / "ghc-config").exists())

    def test_missing_and_non_executable_compilers_refuse(self):
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        dumb = top / "not-executable"
        dumb.write_text("x", encoding="utf-8")
        for bad in (str(top / "no-such-file"), str(dumb), "", None):
            with self.subTest(bad=bad):
                err = io.StringIO()
                with redirect_stderr(err):
                    self.assertFalse(
                        runner.prewarm_ghc_config(top, bad, dict(os.environ)))
                self.assertFalse((top / "ghc-config" / "ghc-config").exists())
                self.assertEqual(list((top / "mk").glob("*.mk")), [])

    def test_missing_hs_warns_and_skips(self):
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        (top / "ghc-config" / "ghc-config.hs").unlink()
        fake = top / "ghc"
        _write_exe(fake, FAKE_GHC)
        err = io.StringIO()
        with redirect_stderr(err):
            self.assertFalse(runner.prewarm_ghc_config(
                top, str(fake), _env_for(fake, os.environ.get("PATH", ""))))
        self.assertIn("ghc-config.hs", err.getvalue())
        self.assertFalse((top / "ghc-config" / "ghc-config").exists())

    def test_unwritable_artifact_dirs_skip(self):
        # The gate is on the directories make writes (a staged top
        # keeps the store's 0555 mode on the top itself while its
        # children are owner-writable, so the top's own mode must not
        # gate warming).
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        fake = top / "ghc"
        _write_exe(fake, FAKE_GHC)
        (top / "ghc-config").chmod(0o555)
        self.addCleanup(lambda: (top / "ghc-config").chmod(0o755))
        err = io.StringIO()
        with redirect_stderr(err):
            self.assertFalse(runner.prewarm_ghc_config(
                top, str(fake), _env_for(fake, os.environ.get("PATH", ""))))
        self.assertIn("not writable", err.getvalue())
        self.assertFalse((top / "ghc-config" / "ghc-config").exists())

    def test_failing_build_warns_without_mk(self):
        # Fail open: a deterministically broken toolchain warns and
        # returns False -- no raise, no half-written mk (the mk rule
        # removes its output on failure, mirrored here).
        tmp = _scratch_top()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        fake = top / "ghc"
        _write_exe(fake, FAKE_GHC)
        env = _env_for(fake, os.environ.get("PATH", ""))
        env["FAKE_RC"] = "1"
        err = io.StringIO()
        with redirect_stderr(err):
            self.assertFalse(runner.prewarm_ghc_config(top, str(fake), env))
        self.assertIn("pre-warm", err.getvalue())
        self.assertEqual(list((top / "mk").glob("*.mk")), [])


if __name__ == "__main__":
    unittest.main()
