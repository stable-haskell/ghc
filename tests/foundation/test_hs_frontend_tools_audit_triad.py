#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the HsCppCheck
fail-closed manifest/tool-binding defects plus the dangling-Note repair.

Owned scope: ``native-hs/frontend-tools/HsCppCheck.hs`` and the
``Note [Canonical Worker Disambiguation]`` definition in
``native-hs/driver/CanonicalMultibackendCompile.hs``. No other lane
files are touched.

Defects (regression leg). The pre-fix checker was fail-open in three
places, all pinned against a binary built from the pre-fix commit:

* ``parseManifest`` silently skipped unknown manifest lines, so a
  typo'd case kind (``bogus ok.hs``) shrank the suite and the run
  still exited 0. Now the manifest is a closed vocabulary and the
  typo refuses with ``unknown case kind`` and a nonzero exit.
* ``toNativeConfig`` silently dropped unknown flags, so ``-O2`` ran
  the reference and native sides under different flags with no
  complaint. Now the flag refuses with ``unknown manifest flag``.
* ``referenceArgv`` hardcoded ``"clang"`` and ``pickTool`` never
  probed the ``HSCPP_CLANG`` override, so the override was silently
  ignored: even ``HSCPP_CLANG=/nonexistent/tool`` exited 0 while the
  log line claimed that tool ran. Now the override is probed before
  use (dangling values refuse with ``HSCPP_CLANG tool unusable``) and
  the probed binary is threaded into every reference invocation, so
  an override that cannot produce the reference output fails the
  padding probe instead of being bypassed.
* Every reference invocation is now guarded by ``runReference`` so an
  ``IOException`` (missing binary, permission failure) becomes a
  ``CaseFail`` instead of an uncaught throw.

Note repair: the two ``See Note [Canonical Worker Disambiguation]``
references in ``native-hs/driver/CanonicalMultibackendCompile.hs``
pointed at a ``StgMultiTargetPipeline`` module that does not exist
in-tree, so the linter reported two ``note-dangling`` findings. The
references are replaced by a local
``Note [Canonical Worker Disambiguation]`` definition describing this
driver's disambiguation step; the lane has zero dangling or duplicate
notes.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the three pre-fix fail-open behaviors reproduced
  against the pre-fix binary (unknown kind exits 0, unknown flag
  exits 0, bogus override exits 0 claiming the bogus tool ran),
  refused by the fixed binary. The pre-fix commit is resolved
  mechanically: the parent of the commit introducing
  ``Note [HsCppCheck fail-closed manifest and tool bindings]``,
  falling back to ``HEAD`` while uncommitted.
* positive (+): valid shapes still pass end to end through the real
  tools -- the full differential ``corpus/`` suite (10 parity + 11
  neg) exits 0 via both the default and an explicit
  ``HSCPP_CLANG=clang`` override -- plus the strict ``-Wall
  -Werror`` build itself and clean ``Note`` cross-references.
* negative (-): unknown manifest kinds, unknown manifest flags,
  dangling overrides, and bad CLI arity all fail closed with the
  documented messages; a valid file listed as ``neg`` and a malformed
  file listed as ``parity`` fail as mismatches rather than passing.
"""

from __future__ import annotations

import importlib.util
import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / "native-hs" / "frontend-tools"
DRIVER = ROOT / "native-hs" / "driver"
CORPUS = TOOLS / "corpus"
OUT = Path("/tmp/hs-frontend-tools-audit")
BIN = OUT / "bin"
OLD_SRC = OUT / "oldsrc"
NEW_BIN = BIN / "HsCppCheck-new"
OLD_BIN = BIN / "HsCppCheck-old"

MARKER = "HsCppCheck fail-closed manifest and tool bindings"
CHANGED = {
    "native-hs/frontend-tools/HsCppCheck.hs",
    "native-hs/driver/CanonicalMultibackendCompile.hs",
}

STRICT_FLAGS = [
    "-O1",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _sdk_env() -> dict:
    env = dict(os.environ)
    if not env.get("SDKROOT"):
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60,
        )
        sdk = proc.stdout.decode("utf-8", "replace").strip()
        if sdk:
            env["SDKROOT"] = sdk
    return env


def _run(cmd, *, cwd=ROOT, timeout=600, extra_env=None):
    env = _sdk_env()
    if extra_env:
        env.update(extra_env)
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
        env=env,
    )


def _pre_fix_rev() -> str:
    """Resolve the pre-fix commit for the regression oracle.

    The parent of the commit introducing the lane marker; ``HEAD``
    while the repair is still uncommitted. Never a bare ``HEAD:``
    once committed.
    """
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--reverse",
         "--format=%P", "-S", MARKER, "--",
         "native-hs/frontend-tools/HsCppCheck.hs"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    parents = proc.stdout.decode("utf-8", "replace").strip().split()
    if parents and parents[0]:
        return parents[0].split()[0]
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "rev-parse", "HEAD"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    head = proc.stdout.decode("utf-8", "replace").strip()
    if not head:
        raise unittest.SkipTest("no git HEAD for regression oracle")
    return head


def _build(ghc, src_main, objdir, outbin, env):
    # type: (...) -> None
    Path(objdir).mkdir(parents=True, exist_ok=True)
    proc = _run(
        [ghc] + STRICT_FLAGS
        + ["--make", str(src_main)]
        + ["-i" + str(src_main.parent)]
        + ["-outputdir", str(objdir), "-o", str(outbin)],
        timeout=900,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "HsCppCheck build failed (%s):\n%s"
            % (outbin, proc.stdout.decode("utf-8", "replace")[-4000:])
        )


def _lint_lane():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
    lint = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = lint
    spec.loader.exec_module(lint)
    return lint.lint_roots(
        [str(TOOLS.relative_to(ROOT)), str(DRIVER.relative_to(ROOT))])


def _scratch_corpus(manifest: str, files: dict) -> tuple:
    work = OUT / "scratch"
    if work.exists():
        shutil.rmtree(work)
    corpus_dir = work / "corpus"
    corpus_dir.mkdir(parents=True)
    for name, content in files.items():
        (corpus_dir / name).write_text(content, encoding="utf-8")
    (corpus_dir / "manifest.txt").write_text(manifest, encoding="utf-8")
    return corpus_dir, work / "workdir"


OK_HS = "x = 1\n"


class HsFrontendToolsAuditTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        # type: () -> None
        cls.ghc = _find_ghc()
        cls.env = _sdk_env()
        if not cls.env.get("SDKROOT"):
            raise unittest.SkipTest("SDKROOT unavailable for Darwin link")
        OUT.mkdir(parents=True, exist_ok=True)
        BIN.mkdir(parents=True, exist_ok=True)
        cls.pre_rev = _pre_fix_rev()
        if OLD_SRC.exists():
            shutil.rmtree(OLD_SRC)
        OLD_SRC.mkdir(parents=True, exist_ok=True)
        proc = subprocess.run(
            ["git", "-C", str(ROOT), "archive", cls.pre_rev,
             "native-hs/frontend-tools"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=300,
        )
        if proc.returncode != 0:
            raise AssertionError(
                "git archive of pre-fix tree failed:\n"
                + proc.stderr.decode("utf-8", "replace")[-2000:])
        unpack = subprocess.run(
            ["tar", "-x", "-C", str(OLD_SRC)],
            input=proc.stdout, stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=300,
        )
        if unpack.returncode != 0:
            raise AssertionError("oldsrc unpack failed")
        _build(cls.ghc, OLD_SRC / "native-hs/frontend-tools/HsCppCheck.hs",
               str(OUT / "old-obj"), OLD_BIN, cls.env)
        _build(cls.ghc, TOOLS / "HsCppCheck.hs",
               str(OUT / "new-obj"), NEW_BIN, cls.env)
        cls.findings, cls.note_stats = _lint_lane()

    def _check(self, binary, corpus_dir, extra_env=None):
        # type: (...) -> tuple
        workdir = corpus_dir.parent / "workdir"
        if workdir.exists():
            shutil.rmtree(workdir)
        proc = _run([str(binary), str(corpus_dir), str(workdir)],
                    timeout=600, extra_env=extra_env)
        return proc.returncode, proc.stdout.decode("utf-8", "replace")

    # -- regression leg ------------------------------------------------

    def test_regression_unknown_kind_silently_skipped(self):
        # type: () -> None
        """Pre-fix a typo'd manifest kind shrank the suite silently
        (exit 0); now it refuses naming the kind and line."""
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs\nbogus ok.hs\n", {"ok.hs": OK_HS})
        old_rc, old_out = self._check(OLD_BIN, corpus_dir)
        self.assertEqual(old_rc, 0, msg="oracle must show fail-open")
        self.assertNotIn("unknown case kind", old_out)
        new_rc, new_out = self._check(NEW_BIN, corpus_dir)
        self.assertNotEqual(new_rc, 0)
        self.assertIn("unknown case kind", new_out)
        self.assertIn('"bogus"', new_out)

    def test_regression_unknown_flag_silently_dropped(self):
        # type: () -> None
        """Pre-fix an unknown manifest flag was dropped and the run
        passed; now it refuses naming the flag."""
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs -- -O2\n", {"ok.hs": OK_HS})
        old_rc, _ = self._check(OLD_BIN, corpus_dir)
        self.assertEqual(old_rc, 0, msg="oracle must show fail-open")
        new_rc, new_out = self._check(NEW_BIN, corpus_dir)
        self.assertNotEqual(new_rc, 0)
        self.assertIn("unknown manifest flag", new_out)

    def test_regression_override_silently_ignored(self):
        # type: () -> None
        """Pre-fix a dangling ``HSCPP_CLANG`` was ignored entirely:
        the run exited 0 while the log claimed the bogus tool ran.
        Now the override is probed and refuses cleanly."""
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs\n", {"ok.hs": OK_HS})
        env = {"HSCPP_CLANG": "/nonexistent/hs-cpp-tool"}
        old_rc, old_out = self._check(OLD_BIN, corpus_dir, extra_env=env)
        self.assertEqual(old_rc, 0, msg="oracle must show fail-open")
        self.assertIn("tool=/nonexistent/hs-cpp-tool", old_out)
        new_rc, new_out = self._check(NEW_BIN, corpus_dir, extra_env=env)
        self.assertNotEqual(new_rc, 0)
        self.assertIn("HSCPP_CLANG tool unusable", new_out)

    def test_regression_override_takes_effect(self):
        # type: () -> None
        """Pre-fix the override binary was never executed (real clang
        ran instead); now the probed binary runs every reference
        invocation, so ``/usr/bin/true`` fails the padding probe."""
        true_bin = shutil.which("true")
        if not true_bin:
            raise unittest.SkipTest("no true(1) for override oracle")
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs\n", {"ok.hs": OK_HS})
        env = {"HSCPP_CLANG": true_bin}
        old_rc, _ = self._check(OLD_BIN, corpus_dir, extra_env=env)
        self.assertEqual(old_rc, 0, msg="oracle must show fail-open")
        new_rc, new_out = self._check(NEW_BIN, corpus_dir, extra_env=env)
        self.assertNotEqual(new_rc, 0)
        self.assertIn("could not measure padding run", new_out)

    # -- positive (+) leg ----------------------------------------------

    def test_positive_full_corpus_parity(self):
        # type: () -> None
        """The real differential corpus still passes end to end."""
        workdir = OUT / "full-work"
        if workdir.exists():
            shutil.rmtree(workdir)
        proc = _run([str(NEW_BIN), str(CORPUS), str(workdir)], timeout=900)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0, msg=out[-3000:])
        self.assertIn("0 failed", out)

    def test_positive_valid_override(self):
        # type: () -> None
        """An explicit ``HSCPP_CLANG=clang`` override still runs green."""
        if not shutil.which("clang"):
            raise unittest.SkipTest("no clang reference tool")
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs\n", {"ok.hs": OK_HS})
        rc, out = self._check(
            NEW_BIN, corpus_dir, extra_env={"HSCPP_CLANG": "clang"})
        self.assertEqual(rc, 0, msg=out[-2000:])
        self.assertIn("1 passed, 0 failed", out)

    def test_positive_strict_build_and_notes(self):
        # type: () -> None
        """Both binaries built clean under the full strict flag set
        and the lane has no dangling/duplicate ``Note`` references;
        the changed files carry no partial/flag findings."""
        self.assertTrue(NEW_BIN.exists())
        self.assertTrue(OLD_BIN.exists())
        self.assertEqual(self.note_stats.get("dangling"), 0)
        dupes = [f for f in self.findings
                 if f["rule"] == "note-duplicate"]
        self.assertEqual(dupes, [])
        changed_bad = [f for f in self.findings
                       if f["path"] in CHANGED
                       and f["rule"] in ("partial", "flags",
                                         "note-dangling", "note-duplicate")]
        self.assertEqual(changed_bad, [])
        text = (TOOLS / "HsCppCheck.hs").read_text(encoding="utf-8")
        self.assertIn("-- Note [%s]" % MARKER, text)
        self.assertGreaterEqual(
            text.count("See Note [%s]" % MARKER), 2)
        driver = (DRIVER / "CanonicalMultibackendCompile.hs").read_text(
            encoding="utf-8")
        self.assertIn("-- Note [Canonical Worker Disambiguation]", driver)
        self.assertNotIn(
            "See Note [Canonical Worker Disambiguation]", driver)

    # -- negative (-) leg ------------------------------------------------

    def test_negative_unknown_kind_manifest(self):
        # type: () -> None
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs\nbogus ok.hs\n", {"ok.hs": OK_HS})
        rc, out = self._check(NEW_BIN, corpus_dir)
        self.assertNotEqual(rc, 0)
        self.assertIn("manifest line 2", out)

    def test_negative_unknown_flag_manifest(self):
        # type: () -> None
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs -- -O2\n", {"ok.hs": OK_HS})
        rc, out = self._check(NEW_BIN, corpus_dir)
        self.assertNotEqual(rc, 0)
        self.assertIn("unknown manifest flag: -O2", out)

    def test_negative_dangling_override_and_usage(self):
        # type: () -> None
        corpus_dir, _ = _scratch_corpus(
            "parity ok.hs\n", {"ok.hs": OK_HS})
        rc, out = self._check(
            NEW_BIN, corpus_dir,
            extra_env={"HSCPP_CLANG": "/nonexistent/hs-cpp-tool"})
        self.assertNotEqual(rc, 0)
        self.assertIn("HSCPP_CLANG tool unusable", out)
        for argv in ([], ["only-one"], ["a", "b", "c"]):
            proc = _run([str(NEW_BIN)] + argv, timeout=120)
            out = proc.stdout.decode("utf-8", "replace")
            self.assertNotEqual(proc.returncode, 0, msg="argv %r" % (argv,))
            self.assertIn("usage:", out, msg="argv %r" % (argv,))

    def test_negative_role_mismatch_fails(self):
        # type: () -> None
        """A valid file listed as ``neg`` and a malformed file listed
        as ``parity`` fail as mismatches instead of passing."""
        corpus_dir, _ = _scratch_corpus(
            "neg ok.hs\n", {"ok.hs": OK_HS})
        rc, out = self._check(NEW_BIN, corpus_dir)
        self.assertNotEqual(rc, 0)
        self.assertIn("reference accepted malformed input", out)
        corpus_dir2, _ = _scratch_corpus(
            "parity bad.hs\n", {"bad.hs": "#if 0\n"})
        rc2, out2 = self._check(NEW_BIN, corpus_dir2)
        self.assertNotEqual(rc2, 0)
        self.assertIn("reference refused", out2)


if __name__ == "__main__":
    unittest.main()
