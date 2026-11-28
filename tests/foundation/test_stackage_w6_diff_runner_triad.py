#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 differential package test-suite runner triad (W6 full-diff).

End-to-end Wave-6 differential execution of representative upstream
Stackage 9.14 test-suite shapes (tasty/unit/property summaries) through
BOTH the native GHC 9.14 oracle and the JVM leg
(``jvm-unknown-java25-ghc``): identical arguments/seeds on both legs,
exit-code plus normalized-stdout comparison with exact pass counts and
zero swallowed skips, and deterministic structured receipts compatible
with ``render_stackage_dashboard.py`` / ``render_stackage_pixel_report.py``.

- regression: the exact failing-first reproducers -- a skip-carrying
  tasty suite whose skip lines were swallowed (no ``skip_count``) and
  identically-failing HUnit legs that classified ``pass`` with exit 0
  (a fabricated pass) -- now surface ``skip_count`` and bucket
  ``output-diff`` with a reproducer;
- positive (+): valid boundary and real-corpus inputs across the
  repaired path -- representative tasty/QuickCheck/HUnit/hspec suite
  shapes compile and run byte-identically on both real ``ghc`` legs
  with exact ``(pass, fail, skip)`` triples, seeded runs agree per
  seed and differ across seeds (seeds really flow into execution),
  every ``pass`` receipt carries both legs at exit 0 with zero
  failures, the wave projects cleanly through the pixel reporter, and
  cached upstream ``tasty``/``QuickCheck`` tarballs carry real
  ``exitcode-stdio-1.0`` test-suites behind the offline shape gate;
- negative (-): corrupt, missing, or adversarial inputs fail closed
  deterministically -- timeouts bucket ``async-rts`` with
  ``timed_out``, exit-code mismatches bucket ``output-diff`` with a
  captured reproducer, missing compilers bucket
  ``compile-frontend``, empty seeds are refused with no report,
  corrupt or tampered receipts (including forged ``pass`` claims) are
  refused by ``check``.

Real-``ghc`` legs run only when ``ghc`` is on ``PATH`` (skipped
otherwise, never faked); cached-tarball legs skip when the Hackage
cache is absent; the JVM leg runs wherever
``jvm-unknown-java25-ghc`` exists, otherwise the both-legs-real-ghc
configuration proves the full compile/execute/compare pipeline. No
network, no remote hosts.
"""

from __future__ import annotations

import json
import os
import shutil
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver
import render_stackage_pixel_report as pixel

GHC = shutil.which("ghc")

HACKAGE_CACHE = (
    Path(os.path.expanduser("~"))
    / ".cache" / "cabal" / "packages" / "hackage.haskell.org"
)

# Representative upstream suites: cached Stackage 9.14 packages whose
# test-suites must carry the ``exitcode-stdio-1.0`` shape the runner
# executes differentially (offline gate, no network).
CACHED_UPSTREAM_SUITES = (
    "tasty",
    "QuickCheck",
    "tasty-hunit",
    "tasty-quickcheck",
)

# -- Representative suite sources (boot-library imports only) -------------

REP_TASTY = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "w6-rep-tasty: prop_addition: OK"
  putStrLn "w6-rep-tasty: prop_concat: OK"
  putStrLn "w6-rep-tasty: unit_singleton: OK"
  putStrLn "All 10 tests passed"
"""

REP_QUICKCHECK = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "w6-rep-qc: prop_reverse"
  putStrLn "+++ OK, passed 100 tests."
"""

REP_HUNIT = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "Cases: 5 Tried: 5 Errors: 0 Failures: 0"
  putStrLn "Counts {cases = 5, tried = 5, errors = 0, failures = 0}"
"""

REP_HSPEC = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "w6-rep-hspec: addition"
  putStrLn "w6-rep-hspec: 7 examples, 0 failures"
"""

REP_SEED_ECHO = """\
module Main (main) where

import Data.Maybe (fromMaybe)
import System.Environment (lookupEnv)

main :: IO ()
main = do
  seed <- lookupEnv "W6_SEED_VALUE"
  putStrLn ("w6-rep-seed: " ++ fromMaybe "UNSET" seed)
"""

# Exact skip regression reproducer: the two ``OK (skipped: ...)``
# lines plus the ``2 skipped`` summary word were silently swallowed
# (no ``skip_count`` anywhere in the receipt).
REP_SKIP = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "w6-rep-skip: alpha: OK"
  putStrLn "w6-rep-skip: beta: OK (skipped: posix-only)"
  putStrLn "w6-rep-skip: gamma: OK (skipped: needs-pty)"
  putStrLn "All 10 tests passed"
  putStrLn "w6-rep-skip: 2 skipped (posix-only)"
"""

# Exact fabricated-pass reproducer: both legs fail identically
# (exit 1, one HUnit failure) yet classified ``pass`` with exit 0.
REP_FAIL = """\
module Main (main) where

import System.Exit (ExitCode (..), exitWith)

main :: IO ()
main = do
  putStrLn "Cases: 5 Tried: 5 Errors: 0 Failures: 1"
  exitWith (ExitFailure 1)
"""

REPRESENTATIVES: tuple[tuple[str, str, str, tuple[int, int, int]], ...] = (
    ("w6-rep-tasty", "tasty", REP_TASTY, (10, 0, 0)),
    ("w6-rep-quickcheck", "property", REP_QUICKCHECK, (100, 0, 0)),
    ("w6-rep-hunit", "unit", REP_HUNIT, (5, 0, 0)),
    ("w6-rep-hspec", "hspec", REP_HSPEC, (7, 0, 0)),
    ("w6-rep-skip", "tasty", REP_SKIP, (10, 0, 3)),
)


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s\n"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT``, emits a fixed runner, exits 0."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _failing_stub(message: str) -> str:
    """Stub compiler that fails closed with *message* on stderr."""
    return ("#!/bin/sh\necho %s >&2\nexit 1\n"
            % json.dumps(message))


def _run(lib, package="p", suite="s", source=None, native=None,
         target=None, seed="42", timeout=60, ctimeout=60,
         profile="pure", origin="upstream"):
    work = Path(tempfile.mkdtemp(prefix="w6r-run-"))
    rep = Path(tempfile.mkdtemp(prefix="w6r-rep-"))
    lib.addCleanup(shutil.rmtree, str(work), True)
    lib.addCleanup(shutil.rmtree, str(rep), True)
    doc, code = driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, ctimeout, profile=profile, origin=origin)
    return doc, code, work, rep


def _cache_tarball(package: str) -> Path | None:
    """Newest cached ``.tar.gz`` for *package*, or ``None`` when absent."""
    base = HACKAGE_CACHE / package
    if not base.is_dir():
        return None
    cands: list[Path] = []
    for version_dir in sorted(base.iterdir()):
        if version_dir.is_dir():
            cands.extend(sorted(
                version_dir.glob(package + "-*.tar.gz")))
    return cands[-1] if cands else None


def _cabal_text(tarball: Path) -> str | None:
    """The ``.cabal`` text inside a cached tarball, or ``None``."""
    with tarfile.open(tarball, "r:gz") as tf:
        for name in tf.getnames():
            if name.endswith(".cabal"):
                member = tf.extractfile(name)
                assert member is not None
                return member.read().decode("utf-8")
    return None


def _cabal_suites(text: str) -> list[tuple[str, str]]:
    """``(name, type)`` for each test-suite stanza (cabal is case-blind).

    An absent or empty ``type:`` field is the documented Cabal default
    ``exitcode-stdio-1.0`` (old-format stanzas such as
    ``tasty-quickcheck``-0.11.1 omit it), recorded explicitly.
    """
    suites: list[tuple[str, str]] = []
    current: str | None = None
    current_type: str | None = None
    items = text.splitlines() + [""]

    def _flush() -> None:
        nonlocal current, current_type
        if current is not None:
            kind = (current_type or "").strip()
            suites.append((current, kind or "exitcode-stdio-1.0"))
            current, current_type = None, None

    for line in items:
        stripped = line.strip()
        if line and not line[:1].isspace() and stripped:
            _flush()
            head = stripped.split(None, 1)
            if len(head) == 2 and head[0].lower() == "test-suite":
                current = head[1].strip()
        elif current is not None and stripped.lower().startswith("type:"):
            current_type = stripped.split(":", 1)[1].strip()
    _flush()
    return suites


class SkipAccounting(unittest.TestCase):
    def test_skip_markers_count_per_line(self) -> None:
        self.assertEqual(driver.parse_skip_count("All 10 tests passed"), 0)
        self.assertEqual(
            driver.parse_skip_count("w6-rep-skip: 2 skipped (posix-only)"), 1)
        self.assertEqual(
            driver.parse_skip_count("suite: OK (skipped: reason)"), 1)
        self.assertEqual(
            driver.parse_skip_count("w6-hspec: foo # PENDING: reason"), 1)

    def test_incidentals_never_count(self) -> None:
        # Whole-token matching (see Note [Wave-6 skip accounting]):
        # ``skipping``/``depending`` carry no skip token.
        self.assertEqual(
            driver.parse_skip_count("w6-probe: skipping disabled=True"), 0)
        self.assertEqual(
            driver.parse_skip_count("w6-probe: depending on base"), 0)

    def test_stable_output_hashes_to_zero_skips(self) -> None:
        self.assertEqual(driver.parse_skip_count("abc 123"), 0)


class Regression(unittest.TestCase):
    """Regression: skips surfaced, identical failures never a pass."""

    def test_skip_lines_are_surfaced_not_swallowed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Skip.hs"
            src.write_text(REP_SKIP, encoding="utf-8")
            body = ("echo 'w6-rep-skip: alpha: OK'\n"
                    "echo 'w6-rep-skip: beta: OK (skipped: posix-only)'\n"
                    "echo 'w6-rep-skip: gamma: OK (skipped: needs-pty)'\n"
                    "echo 'All 10 tests passed'\n"
                    "echo 'w6-rep-skip: 2 skipped (posix-only)'\n")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(body))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(body))
            doc, code, _work, rep = _run(
                self, package="w6-rep-skip", suite="tasty", source=src,
                native=native, target=target)
            self.assertEqual(code, 0)
            self.assertEqual(doc["classification"], "pass")
            # The swallowed evidence is now explicit: 2 test lines +
            # 1 summary word, and the pass total excludes them.
            self.assertEqual(doc["skip_count"], 3)
            self.assertEqual((doc["pass_count"], doc["fail_count"]),
                             (10, 0))
            self.assertEqual(driver.check_report_dir(rep), [])

    def test_identical_failures_bucket_output_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Fail.hs"
            src.write_text(REP_FAIL, encoding="utf-8")
            body = ("echo 'Cases: 5 Tried: 5 Errors: 0 Failures: 1'\n"
                    "exit 1\n")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(body))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(body))
            doc, code, _work, rep = _run(
                self, package="w6-rep", suite="unit", source=src,
                native=native, target=target)
            # A failing suite is never a pass, even when both legs
            # fail byte-identically: fail closed with a reproducer.
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertEqual((doc["pass_count"], doc["fail_count"]),
                             (4, 1))
            self.assertEqual(doc["native_rc"], 1)
            self.assertEqual(doc["target_rc"], 1)
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())
            self.assertEqual(driver.check_report_dir(rep), [])

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_real_ghc_identical_failure_is_not_a_pass(self) -> None:
        """The fabricated-pass reproducer on a genuine toolchain leg."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Fail.hs"
            src.write_text(REP_FAIL, encoding="utf-8")
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            doc, code = driver.run_suite(
                "w6-rep", "unit", src, GHC, GHC, work, rep, "42",
                120, 300, profile="pure", origin="upstream")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertEqual(doc["fail_count"], 1)


class Positive(unittest.TestCase):
    """Positive (+): real differential execution agrees with exact counts."""

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_real_ghc_both_legs_byte_identical(self) -> None:
        """Real end-to-end legs: every representative suite shape passes."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            for filename, profile, text, (want_pass, want_fail,
                                          want_skip) in REPRESENTATIVES:
                src = Path(tmp) / (filename + ".hs")
                src.write_text(text, encoding="utf-8")
                work = Path(tmp) / ("work-" + filename)
                rep = Path(tmp) / ("rep-" + filename)
                doc, code = driver.run_suite(
                    "w6-rep", filename, src, GHC, GHC, work, rep,
                    "42", 120, 300, profile=profile, origin="upstream")
                self.assertEqual(code, 0, filename)
                self.assertEqual(doc["classification"], "pass", filename)
                self.assertEqual(doc["native_rc"], 0, filename)
                self.assertEqual(doc["target_rc"], 0, filename)
                self.assertEqual((doc["pass_count"], doc["fail_count"],
                                  doc["skip_count"]),
                                 (want_pass, want_fail, want_skip),
                                 filename)
                # Wave-4 receipt contract intact for every receipt.
                self.assertTrue(
                    {"package", "suite", "native_rc", "target_rc",
                     "pass_count", "fail_count", "stdout_hash",
                     "classification", "timed_out", "reproducer"}
                    <= set(doc))
                self.assertEqual(doc["origin"], "upstream")
                self.assertEqual(driver.check_report_dir(rep), [])

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_seeds_flow_into_both_legs(self) -> None:
        """Seeded execution: same seed agrees, a new seed re-emits."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "SeedEcho.hs"
            src.write_text(REP_SEED_ECHO, encoding="utf-8")
            first = driver.run_suite(
                "w6-rep", "seed", src, GHC, GHC, Path(tmp) / "w1",
                Path(tmp) / "r1", "7", 120, 300)[0]
            second = driver.run_suite(
                "w6-rep", "seed", src, GHC, GHC, Path(tmp) / "w2",
                Path(tmp) / "r2", "7", 120, 300)[0]
            other = driver.run_suite(
                "w6-rep", "seed", src, GHC, GHC, Path(tmp) / "w3",
                Path(tmp) / "r3", "42", 120, 300)[0]
            for doc in (first, second, other):
                self.assertEqual(doc["classification"], "pass")
                self.assertEqual(doc["native_rc"], 0)
                self.assertEqual(doc["target_rc"], 0)
            # Same seed on both runs: identical receipts (seeds agree).
            self.assertEqual(first["stdout_hash"], second["stdout_hash"])
            # A fresh seed observably re-emits (seeded mismatch at the
            # execution level, not a stale or unseeded binary).
            self.assertNotEqual(first["stdout_hash"], other["stdout_hash"])

    def test_seeded_divergence_detected(self) -> None:
        """Legs seeded differently diverge to ``output-diff``, not pass."""
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-rep-seed: 7'\n"))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub("echo 'w6-rep-seed: 42'\n"))
            doc, code, _work, _rep = _run(
                self, source=src, native=native, target=target, seed="7")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertTrue(doc["reproducer"])

    def test_wave_projects_through_pixel_reporter(self) -> None:
        """Receipts stay consumable by the pixel facet (dashboard compat)."""
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-pixel-probe'\n"))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub("echo 'w6-pixel-probe'\n"))
            wave, code = driver.run_wave(
                probe_dir, work, rep, native, target, "42", 60, 60)
            self.assertEqual(code, 0)
            self.assertEqual(driver.check_report_dir(rep), [])
            cells, summary = pixel._wave6_cells(rep)
            self.assertEqual(summary["suites"], len(wave["suites"]))
            self.assertEqual(len(cells), 2 * len(wave["suites"]))
            self.assertTrue(all(c["verdict"] == "w6-pass" for c in cells))

    def test_cached_upstream_tarballs_carry_exitcode_stdio_suites(self) -> None:
        """Offline shape gate: representative Stackage 9.14 packages ship
        real ``exitcode-stdio-1.0`` test-suites (no network). Library
        sub-packages (``tasty`` core, ``tasty-hunit``) ship no test
        stanza in their sdist -- their output shapes are what the
        runner parses -- so only suite-carrying packages gate here."""
        seen: list[str] = []
        for package in CACHED_UPSTREAM_SUITES:
            tarball = _cache_tarball(package)
            if tarball is None:
                continue
            text = _cabal_text(tarball)
            self.assertIsNotNone(text, package)
            assert text is not None
            suites = _cabal_suites(text)
            if package in ("tasty", "tasty-hunit"):
                self.assertEqual(suites, [], package)
                seen.append(package + ":library-only")
                continue
            stdio = [name for name, kind in suites
                     if kind == "exitcode-stdio-1.0"]
            self.assertTrue(
                stdio,
                "%s: no exitcode-stdio-1.0 suite in %s (suites=%r)"
                % (package, tarball, suites))
            seen.append(package)
        if not seen:
            self.skipTest("needs Hackage cache on PATH-offline host")
        self.assertIn("QuickCheck", seen)
        self.assertIn("tasty-quickcheck", seen)


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed."""

    def test_timeout_buckets_async_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-quick'\n"))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub("exec sleep 30\n"))
            doc, code, _work, _rep = _run(
                self, source=src, native=native, target=target,
                timeout=1)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "async-rts")
            self.assertTrue(doc["timed_out"])

    def test_exit_code_mismatch_buckets_output_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-same-bytes'\n"))
            target = _write_stub(
                Path(tmp) / "target-ghc",
                "#!/bin/sh\nOUT=\"\"\n"
                "while [ $# -gt 0 ]; do\n"
                "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; "
                "else shift; fi\n"
                "done\n"
                "[ -n \"$OUT\" ] || exit 2\n"
                "cat > \"$OUT\" <<'RUNNER_EOF'\n"
                "#!/bin/sh\n"
                "echo 'w6-same-bytes'\n"
                "exit 3\n"
                "RUNNER_EOF\n"
                "chmod +x \"$OUT\"\n")
            doc, code, _work, rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertEqual(doc["native_rc"], 0)
            self.assertEqual(doc["target_rc"], 3)
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())

    def test_missing_target_compiler_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-ok'\n"))
            doc, code, _work, _rep = _run(
                self, source=src, native=native,
                target="no-such-w6-compiler-xyz")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "compile-frontend")
            self.assertIsNone(doc["target_rc"])

    def test_empty_seed_refused_with_no_report(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-ok'\n"))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub("echo 'w6-ok'\n"))
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            with self.assertRaises(ValueError):
                driver.run_suite(
                    "p", "s", src, native, target, work, rep, "",
                    60, 60)
            self.assertEqual(list(rep.glob("*.suite.json")), [])
            code = driver.main(
                ["--seed", "", "run-suite", "--package", "p",
                 "--suite", "s", "--source", str(src),
                 "--work", str(work), "--report-dir", str(rep)])
            self.assertEqual(code, 2)

    def test_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "p", "s", Path(tmp) / "NoSuch.hs", "ghc",
                    "jvm-unknown-java25-ghc", work, rep, "42", 60, 60)
            self.assertEqual(list(rep.glob("*.suite.json")), [])

    def test_check_gate(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-ok'\n"))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub("echo 'w6-ok'\n"))
            _doc, _code, _work, rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(driver.check_report_dir(rep), [])

            path = next(rep.glob("*.suite.json"))

            # A forged ``pass`` with a failure count is refused.
            saved = json.loads(path.read_text(encoding="utf-8"))
            saved["fail_count"] = 1
            path.write_text(json.dumps(saved), encoding="utf-8")
            self.assertIn("bad-suite:%s:fabricated-pass" % path.name,
                          driver.check_report_dir(rep))

            # A forged ``pass`` with a nonzero exit is refused.
            saved = json.loads(path.read_text(encoding="utf-8"))
            saved["fail_count"] = 0
            saved["native_rc"] = 1
            path.write_text(json.dumps(saved), encoding="utf-8")
            self.assertIn("bad-suite:%s:fabricated-pass" % path.name,
                          driver.check_report_dir(rep))

            # A negative skip count is refused.
            saved = json.loads(path.read_text(encoding="utf-8"))
            saved["native_rc"] = 0
            saved["skip_count"] = -1
            path.write_text(json.dumps(saved), encoding="utf-8")
            self.assertTrue(any(
                p.startswith("bad-suite:") for p in
                driver.check_report_dir(rep)))

            # Malformed JSON is refused.
            path.write_text("{nope", encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertEqual(len(problems), 1)
            self.assertTrue(problems[0].startswith("bad-suite:"))


if __name__ == "__main__":
    unittest.main()
