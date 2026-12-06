# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Wave-1
``testsuite-pixel`` adapter ``-Werror=`` cluster (w150).

Failing-first shape (live upstream ``rename/should_compile`` row,
``normal`` way, plain ``compile`` lane): ``T17244A`` carries the
genuine GHC 9.14 warning payload
``-Wno-error=compat-unqualified-imports`` in per-test
``extra_hc_opts``, and ``scripts/ghc_testsuite_compiler_adapter.py``
refused it with ``unsupported compiler flag ...; not dropped or
translated`` before any frontend stage ran. The name is pinned GHC
vocabulary (``GHC.Driver.Flags.warnFlagNames``:
``Opt_WarnCompatUnqualifiedImports -> "compat-unqualified-imports"``;
``Session.hs`` ``depWarnSpec`` registers the ordinary ``FlagSpec``
spellings, so the pinned frontend validates every polarity loudly,
deprecated no-op included), and ``--show-options`` lists the
identical name set under ``-W``, ``-Werror=`` and ``-Wno-error=``
alike -- exactly the contract the ``-Werror=<name>`` /
``-Wno-error=<name>`` lane already pins.

Fix (general, zero per-test special-casing): the name joins the
shared ``_WARNING_NAMES`` vocabulary, so ``-W<name>`` /
``-Wno-<name>`` and the ``-Werror=<name>`` / ``-Wno-error=<name>``
payloads ride for it through the existing shared rules -- the same
pattern as the ``missing-methods`` drain, minus the CLI half. No new
table, no new branch, no test-name matching anywhere in the seam.

Scope (``INV-TEST-001..003``): only
``scripts/ghc_testsuite_compiler_adapter.py`` (one vocabulary entry
plus its evidence comment), the ``HELPERS`` pin in
``scripts/ghc_testsuite_run.py``, and this file change. End-to-end
unblocking additionally needs the installed CLI to carry the name in
its own warning vocabulary (the ``missing-methods`` drain did both
sides); that CLI half is a separate slice and is NOT claimed here.
No upstream ``.T`` file, golden, threshold, or normalizer is
touched.

Supersession note: pinning this genuine name supersedes the older
refusal pins that predate the Wave-1 evidence, owned by other
slices and left untouched here (w147 ``pkgflags`` precedent):
``test_negative_unknown_custom_category_warn_shapes_refuse`` in
``test_pixel_adapter_batch4_triad.py`` (the
``-Wno-error=compat-unqualified-imports`` subtest),
``STILL_REFUSED`` plus its ``stays`` comment in
``test_pixel_adapter_residual_triad.py``, and
``test_positive_werror_payload_vocabulary_matches_adapter`` /
``test_positive_werror_payload_parity_samples`` in
``test_pixel_temurin_cli_flags_triad.py`` (the adapter half of the
CLI parity now leads; the CLI half rides with the CLI owner's
vocabulary update). Every other pin in those files -- ``-Wfoo`` /
``-Wbar`` / ``-Wfoobar``, custom ``x-`` spellings, group/category
spellings, ``-Werror=x-dangerous`` / ``-Wwarn=...`` payloads,
``-O3``, ``-threaded`` -- is unaffected and stays green.

* regression: the exact failing-first ``T17244A`` driver argv
  refused on the pre-change sources (pinned commit below, loaded via
  ``git show``) and forwards on the current tree;
* positive (``+``): all four spellings ride verbatim in the ``-c``,
  ``--make`` link and ``--make`` multimod lanes with order/repeats
  preserved and the ``-O0`` default applied exactly once, beside
  the ``T22676`` working-directory shape, the ``-Werror=compat``
  default-line singleton and the warning groups; the pinned
  frontend accepts every forwarded spelling when an oracle is
  present (skipped otherwise);
* negative (``-``): ``-O3``, ``-threaded``, unknown warnings
  (``-Wfoo`` / ``-Wbar`` / ``-Wfoobar``), unpinned payloads,
  group/category spellings, empty payloads, case variants and
  NUL/newline smuggling refuse loudly, mixed admitted+refused
  invocations refuse without partial forwarding, and sourceless
  ``-c`` / ``--make`` invocations carrying the new spelling refuse
  on the profile check.

Execution note: all legs are in-process adapter calls
(milliseconds), except the pinned-source existence legs which read
the pinned GHC 9.14.1 source tree (skipped when absent) and the
genuine-frontend legs (skipped when no GHC 9.14 oracle is bound).
"""

from __future__ import annotations

import hashlib
import importlib.util as _ilu
import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ADAPTER_PATH = SCRIPTS / "ghc_testsuite_compiler_adapter.py"
RUNNER_PATH = SCRIPTS / "ghc_testsuite_run.py"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))

# Pre-change sources: the commit this slice was cut from. The
# regression legs load the adapter from this revision (via ``git
# show``, no checkout) and assert the exact failing-first refusal;
# the current tree must forward the same argv.
_PRE_CHANGE_COMMIT = "dab79e054"

# The upstream default compile line every driver compile carries
# (``testsuite/mk/test.mk`` TEST_HC_OPTS, split verbatim by
# ``testsuite/config/ghc``).
ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
          "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
          "-fshow-warning-groups -fdiagnostics-color=never "
          "-fno-diagnostics-show-caret -fprint-error-index-links=never "
          "-Werror=compat -dno-debug-output").split()

NAME = "compat-unqualified-imports"
FOUR_SPELLINGS = ("-W" + NAME, "-Wno-" + NAME,
                  "-Werror=" + NAME, "-Wno-error=" + NAME)

# The exact failing-first driver argv: testlib ``simple_build``
# assembles ``{{compiler}} -c T17244A.hs <defaults>
# -Wno-error=compat-unqualified-imports`` (``compile`` runner,
# ``normal`` way contributes no opt flag).
FAILING_FIRST = (["-c", "T17244A.hs", *ALWAYS,
                  "-Wno-error=" + NAME],
                 ["-O0", "-c", "T17244A.hs", *ALWAYS,
                  "-Wno-error=" + NAME])


def _load_adapter():
    spec = _ilu.spec_from_file_location("w150_cluster_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["w150_cluster_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_adapter_at_commit(commit):
    proc = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py"
         % commit],
        capture_output=True, check=True, cwd=str(REPO))
    mod = _ilu.module_from_spec(
        _ilu.spec_from_loader("w150_pre_" + commit, loader=None))
    sys.modules["w150_pre_" + commit] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(proc.stdout.decode("utf-8"),
                 "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


def _genuine_ghc():
    """A genuine GHC 9.14 frontend binary, else None (leg skips)."""
    candidates = []
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned:
        candidates.append(pinned)
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if found:
            candidates.append(found)
    for candidate in candidates:
        try:
            proc = subprocess.run(
                [candidate, "--numeric-version"],
                capture_output=True, text=True, timeout=60,
                env={"PATH": "/usr/bin:/bin"}, check=False)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"):
            return Path(candidate)
    return None


# Note [W150 compat-unqualified-imports warning vocabulary]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The name is genuine pinned-GHC vocabulary, not an adapter
# invention: ``GHC.Driver.Flags.warnFlagNames`` maps
# ``Opt_WarnCompatUnqualifiedImports`` to exactly
# ``"compat-unqualified-imports"``, ``Session.hs`` ``depWarnSpec``
# registers the ordinary ``FlagSpec`` spellings (so ``-W`` /
# ``-Wno-`` / ``-Werror=`` / ``-Wno-error=`` all validate loudly,
# deprecated no-op included), and a live upstream ``normal``-way
# ``compile`` row carries the ``-Wno-error=`` spelling in per-test
# ``extra_hc_opts``. The fix pins the name in ``_WARNING_NAMES``;
# every spelling then rides through the pre-existing shared
# ``_is_warning_flag`` / ``_is_warning_error_payload`` rules. No new
# table, no new branch, no per-test or per-name carving: the row
# identity below is test data, never a source branch (INV-QUAL-006
# leg asserts the identity stays out of the adapter).


class W150RegressionTest(unittest.TestCase):
    """Regression: the exact failing-first T17244A argv forwards."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_regression_failing_first_argv_forwards(self):
        argv, want = FAILING_FIRST
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)), want)

    def test_regression_refused_before_fix(self):
        # Failing-first proof: the pre-change adapter (pinned commit,
        # loaded via ``git show``) refuses the same argv.
        try:
            old = _load_adapter_at_commit(_PRE_CHANGE_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        argv, _ = FAILING_FIRST
        with self.assertRaisesRegex(old.AdapterError, "unsupported"):
            old.compile_arguments(list(argv))

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is the shared vocabulary entry, never
        # a per-test carve-out -- the row identity appears in this
        # triad as data, never in the adapter.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        self.assertNotIn("T17244A", text)
        self.assertIn(NAME, self.adapter._WARNING_NAMES)


class W150PositiveTest(unittest.TestCase):
    """Positive (+): the general repaired lanes."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_positive_all_four_spellings_ride_all_lanes(self):
        for flag in FOUR_SPELLINGS:
            with self.subTest(flag=flag):
                self.assertEqual(
                    self.adapter.compile_arguments(["-c", "M.hs", flag]),
                    ["-O0", "-c", "M.hs", flag])
                self.assertEqual(
                    self.adapter.compile_arguments(
                        ["--make", "-o", "prog", "M", "-O0", flag]),
                    ["--make", "-o", "prog", "M", "-O0", flag][1:])
                self.assertEqual(
                    self.adapter.compile_arguments(
                        ["--make", "M", "-O0", flag]),
                    ["M", "-O0", flag])

    def test_positive_order_repeats_and_default_preserved(self):
        adapter = self.adapter
        argv = ["-c", "M.hs", "-Werror=" + NAME,
                "-Wno-error=" + NAME, "-W" + NAME]
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         ["-O0", *argv])
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         adapter.compile_arguments(list(argv)))
        argv = ["-c", "M.hs", "-O1", "-Werror=" + NAME]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv)

    def test_positive_coexists_with_cluster_shapes(self):
        adapter = self.adapter
        # The T22676 working-directory shape beside the new payload.
        argv = ["--make", "src.hs", "-O0", "-working-dir", "src",
                "-Wmissing-home-modules", "-v0",
                "-Wno-error=" + NAME]
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         argv[1:])
        # The full upstream default line beside the new payload.
        argv = ["-c", "M.hs", *ALWAYS, "-Werror=" + NAME]
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         ["-O0", *argv])
        # Warning groups and the compat singleton beside the payload.
        argv = ["--make", "-o", "prog", "M", "-O0", "-W", "-Wall",
                "-Werror", "-Werror=compat", "-W" + NAME]
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         argv[1:])

    @unittest.skipUnless(_genuine_ghc() is not None,
                         "no genuine GHC 9.14 oracle bound")
    def test_positive_genuine_frontend_accepts_spellings(self):
        # The pinned frontend validates every forwarded spelling
        # loudly (acceptance, never a silent drop).
        ghc = _genuine_ghc()
        self.assertIsNotNone(ghc)
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text("module M where\n", encoding="utf-8")
            for flag in FOUR_SPELLINGS:
                with self.subTest(flag=flag):
                    proc = subprocess.run(
                        [str(ghc), "-c", str(src), flag, "-v0"],
                        capture_output=True, text=True, timeout=120,
                        cwd=tmp, check=False)
                    self.assertEqual(proc.returncode, 0, proc.stderr)


# Note [W150 fail-closed payload boundary]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinning one genuine name widens nothing else: the payload lane
# still refuses every unpinned, custom-category, group, empty, and
# smuggled shape, and the execution-model / unknown-warning
# boundaries (``-O3``, ``-threaded``, ``-Wfoo`` and siblings) hold
# exactly as before. A mixed admitted+refused invocation refuses as
# a whole -- no partial forwarding of the admitted sibling.


class W150NegativeTest(unittest.TestCase):
    """Negative (-): fail-closed boundaries hold."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_negative_protected_boundaries_refuse(self):
        # -O3, -threaded and unknown warnings stay refused in every
        # lane, with and without the new vocabulary entry beside them.
        for argv in (["-c", "M.hs", "-O0", "-O3"],
                     ["--make", "-o", "prog", "M", "-O0", "-O3"],
                     ["-c", "M.hs", "-O0", "-threaded"],
                     ["--make", "-o", "prog", "M", "-O0", "-threaded"],
                     ["-c", "M.hs", "-O0", "-Wfoo"],
                     ["-c", "M.hs", "-O0", "-Wbar"],
                     ["-c", "M.hs", "-O0", "-Wfoobar"],
                     ["-c", "M.hs", "-O0", "-Wno-error=" + NAME,
                      "-Wfoo"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_unpinned_payloads_refuse(self):
        adapter = self.adapter
        for flag in ("-Werror=x-dangerous",
                     "-Wno-error=x-harmless",
                     "-Wno-error=extra",
                     "-Werror=extra",
                     "-Werror=warnings-deprecations",
                     "-Werror=CompatUnqualifiedImports",
                     "-Wno-error=compat-unqualified-importsX",
                     "-Wwarn=" + NAME,
                     "-Werror=", "-Wno-error=",
                     "-Werror=compat-unqualified-imports\x00",
                     "-Wno-error=compat-unqualified-imports\n"):
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-O0", flag])

    def test_negative_groups_and_categories_refuse(self):
        adapter = self.adapter
        for flag in ("-Wextra", "-Weverything", "-Wdefault", "-Wcompat",
                     "-Wno-compat", "-Wdeprecations", "-Wno-deprecations",
                     "-Wextended-warnings", "-Wno-extended-warnings",
                     "-Wwarnings-deprecations", "-Wno-error=compat"):
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["--make", "-o", "prog", "M", "-O0", flag])

    def test_negative_sourceless_profile_refuses_with_new_spelling(self):
        adapter = self.adapter
        for argv in (["-c", "-O0", "-Wno-error=" + NAME],
                     ["--make", "-O0", "-Werror=" + NAME],
                     ["-c", "-working-dir", "src", "-O0"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))


class W150HelperPinTest(unittest.TestCase):
    """The thin entry binds the changed helper byte-exactly."""

    def test_pin_helper_matches_checkout_bytes(self):
        # The adapter changed in this slice, so the maintained entry
        # must bind the new bytes (fail-closed precedent: a stale pin
        # refuses the whole entry before any binding).
        sys.path.insert(0, str(SCRIPTS))
        try:
            import ghc_testsuite_run as runentry
        finally:
            sys.path.remove(str(SCRIPTS))
        digest = hashlib.sha256(
            ADAPTER_PATH.read_bytes()).hexdigest()
        self.assertEqual(
            runentry.HELPERS[
                "scripts/ghc_testsuite_compiler_adapter.py"],
            digest)


if __name__ == "__main__":
    unittest.main()
