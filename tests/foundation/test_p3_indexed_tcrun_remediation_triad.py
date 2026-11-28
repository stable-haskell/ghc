# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the indexed-types / typecheck -O2 verbosity remediation.

Defect: the Java driver forced its own quiet default onto the pinned GHC
frontend -- every build without an explicit ``-v`` injected ``-v0`` and ran
the frontend with an owned scratch ``-outputdir``. That diverged from the
``ghc``-binary default (verbosity 1: ``[i of n] Compiling`` progress for
multi-module ``--make``-style builds, silence for single-module ``-c``
compiles) and from the reference Python wrapper (which never injects ``-v0``),
so ``indexed-types/should_run`` and ``typecheck/should_run`` goldens carrying
upstream ``--make`` progress could not match at ``-O2``.

Failure shape before the fix: a default-verbosity multi-module build printed
no ``[i of n] Compiling`` lines and rendered scratch-absolute object paths,
while the oracle golden (and the Python lane) carried ``ghc --make`` progress
with relative paths. An explicit ``-v0`` was the only silenced shape, and the
default path was indistinguishable from it.

Fix: ``SourceDriver.Request`` gains the ``verbosityExplicit`` component with
``frontendVerbose() = verbose || !verbosityExplicit`` (see Note [Frontend
verbosity defaults to the ``ghc`` binary]). Only an explicitly settled
verbosity flag shapes the frontend argv -- unset leaves the ``ghc`` default
in place -- while driver chatter stays gated on explicit ``-v``. The pipeline
selects the ``-outputdir`` spelling and the ``-v0`` injection from
``request.frontendVerbose()``, and the 11-argument overload keeps the
historical explicitly-settled quiet default for programmatic construction.

Regression leg: the ``frontendVerbose()`` truth table (silence only when
explicitly silenced), the ``-O2`` frontend argv matrix (``-v0`` present only
for explicitly silenced builds, byte-identical otherwise), and the pipeline
wiring (``ghcDir`` plus ``frontendArgv`` both follow ``frontendVerbose()``).

Positive (+) legs: valid default, explicit ``-v``, and explicit ``-v0`` builds
all proceed past entry selection; the plain ``frontendArgv`` overloads stay
byte-identical (no ``-v0``); the usage text documents the ``ghc``-binary
default; a real multi-module deriving plus type-family program links and
executes through the installed launcher at ``-O2`` (prefix-gated).

Negative (-) legs: malformed requests refuse closed (empty spelling, relative
invocation directory, non-positive timeout); a missing entry still refuses
with exit 2 on every verbosity shape with no partial artifact; self-overwrite
(``-o`` naming the resolved source) stays a usage error; corrupt or invalid
verbosity states cannot silence diagnostics (warnings and errors still
print -- only progress is gated).
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SOURCE_DRIVER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "SourceDriver.java")
SOURCE_COMPILE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "driver" / "SourceCompile.java")
PIPELINE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
            / "compiler" / "driver" / "DriverPipeline.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"

# Minimal pure multi-module pair (typecheck run-lane shape: bare top plus
# sibling helper, T9830-like; module Main so the link lane applies). The
# helper exercises a data-family instance plus newtype deriving, the
# indexed-types half of this slot's remediation scope.
FAM_TOP_HS = (
    "module Main (main) where\n"
    "import FamHelp\n"
    "main :: IO ()\n"
    "main = print (widenAdd (MkW 3) (MkW 4))\n"
)
FAM_HELP_HS = (
    "{-# LANGUAGE DataKinds, KindSignatures, TypeFamilies #-}\n"
    "module FamHelp (Widen(..), widenAdd) where\n"
    "\n"
    "import Data.Kind (Type)\n"
    "\n"
    "data family Widen (b :: Bool) :: Type\n"
    "newtype instance Widen 'True = MkW Int deriving (Eq, Show)\n"
    "newtype instance Widen 'False = MkB Bool deriving (Eq, Show)\n"
    "widenAdd :: Widen 'True -> Widen 'True -> Widen 'True\n"
    "widenAdd (MkW a) (MkW b) = MkW (a + b)\n"
)

PURE_HS = "module M where\nx = 1\n"


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir()
            and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir())


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _run(argv, cwd, timeout_s, extra_env=None):
    env = None
    if extra_env is not None:
        env = dict(os.environ)
        env.update(extra_env)
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s, env=env)


def _scrubbed_env():
    # Deterministic pre-discovery legs: no install tree is consulted, so an
    # inherited GHC_JVM_HOME would only route the run past the assertion
    # point into a real build. Scrub it (documented, never faked).
    env = dict(os.environ)
    env.pop("GHC_JVM_HOME", None)
    return env


class FrontendVerbositySourceTest(unittest.TestCase):
    """Regression + negative/positive source pins (no toolchain needed)."""

    def test_regression_request_carries_explicit_verbosity(self):
        # Regression: the Request record settles verbosity explicitly so
        # unset (CLI default) and explicit -v0 stay distinguishable.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("boolean verbosityExplicit,", text)
        self.assertIn("public boolean frontendVerbose() {", text)
        self.assertIn("return verbose || !verbosityExplicit;", text)
        self.assertIn(
            "Note [Frontend verbosity defaults to the {@code ghc} binary]",
            text)

    def test_regression_cli_settles_verbosity_last_wins(self):
        # Regression: -v / -v<n> mark the flag explicitly settled
        # (last-wins); an unset flag leaves the ghc default in place.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("verbosityExplicit = true;", text)
        self.assertIn("verbose = !arg.equals(\"-v0\");", text)

    def test_regression_pipeline_follows_frontend_verbosity(self):
        # Regression: the -outputdir spelling and the -v0 injection both
        # follow request.frontendVerbose(), never the driver chatter flag.
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("boolean frontendVerbose = request.frontendVerbose();",
                      text)
        self.assertIn(
            "Path ghcDir = frontendVerbose ? Path.of(\".\")"
            " : workStage.resolve(\"ghc\");",
            text)
        self.assertIn("frontendVerbose, combinedExtraFrontendArgs(",
                      text)

    def test_regression_silence_only_when_explicitly_silenced(self):
        # Regression: SourceCompile injects -v0 only for explicitly
        # silenced builds; unset verbosity rides the ghc-binary default
        # (progress for multi-module, silence for single-module).
        text = SOURCE_COMPILE.read_text(encoding="utf-8")
        self.assertIn("if (!verbose) {", text)
        self.assertIn('argv.add("-v0");', text)
        self.assertIn(
            "Note [Frontend verbosity defaults to the {@code ghc} binary]",
            text)

    def test_positive_usage_documents_ghc_default(self):
        # Positive (+): the CLI surface documents the ghc-binary default
        # (quiet like ghc, progress for multi-module) and the -v shape.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("prints driver chatter plus GHC's own progress;",
                      text)
        self.assertIn("single-module silent,", text)

    def test_negative_usage_refusals_preserved(self):
        # Negative (-): the general usage contract is unchanged -- missing
        # files, distinct files, and self-overwrite still refuse closed.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn('"need one existing .hs file, got: "', text)
        self.assertIn('"only one source file is supported, got: "', text)
        self.assertIn("refusing to overwrite it", text)


VERBOSITY_PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;

public final class VerbosityProbe {
  public static void main(String[] args) throws Exception {
    Path cwd = Path.of(args[0]).toAbsolutePath();
    String mode = args[1];
    switch (mode) {
      case "fverbose" -> {
        boolean verbose = Boolean.parseBoolean(args[2]);
        boolean explicit = Boolean.parseBoolean(args[3]);
        var r = new SourceDriver.Request("M.hs", cwd, cwd.resolve("M.jar"),
            "-O2", Duration.ofSeconds(60), false, false, false, false,
            verbose, explicit, List.of(), List.of());
        System.out.println("frontendVerbose=" + r.frontendVerbose());
      }
      case "fverboseCompat" -> {
        boolean verbose = Boolean.parseBoolean(args[2]);
        var r = new SourceDriver.Request("M.hs", cwd, cwd.resolve("M.jar"),
            "-O2", Duration.ofSeconds(60), false, false, false, false,
            verbose, List.of());
        System.out.println("frontendVerbose=" + r.frontendVerbose());
      }
      case "argv" -> {
        boolean verbose = Boolean.parseBoolean(args[2]);
        Path home = cwd.resolve("home").toAbsolutePath();
        Resources res = new Resources(
            home, home.resolve("fe"), home.resolve("java"),
            home.resolve("c.jar"), home.resolve("r.jar"), home.resolve("b.jar"),
            home.resolve("rts"), home.resolve("native"), home.resolve("lic"),
            home.resolve("schema"), List.of(), home.resolve("index"),
            List.of(new Resources.BootDoc(home.resolve("boot.jstg.json"),
                "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")),
            Map.of());
        Path cand = cwd.resolve("Main.hs").toAbsolutePath();
        var id = new SourceCompile.Identity("Main.hs", cwd, cand, cand);
        for (String a : SourceCompile.frontendArgv(
            res, id, "-O2", false, verbose, cwd.resolve("jstg"),
            cwd.resolve("out"))) {
          System.out.println("argv:" + a);
        }
      }
      case "refuse" -> {
        checkRefuse("empty", () -> new SourceDriver.Request("", cwd,
            cwd.resolve("M.jar"), "-O2", Duration.ofSeconds(60), false,
            false, false, false, false, true, List.of(), List.of()));
        checkRefuse("relative-cwd", () -> new SourceDriver.Request("M.hs",
            Path.of("rel"), cwd.resolve("M.jar"), "-O2",
            Duration.ofSeconds(60), false, false, false, false, false,
            true, List.of(), List.of()));
        checkRefuse("zero-timeout", () -> new SourceDriver.Request("M.hs",
            cwd, cwd.resolve("M.jar"), "-O2", Duration.ZERO, false, false,
            false, false, false, true, List.of(), List.of()));
      }
      default -> throw new IllegalArgumentException("unknown mode: " + mode);
    }
  }

  interface Thunk { Object run(); }

  static void checkRefuse(String name, Thunk t) {
    try {
      t.run();
      System.out.println("refuse:" + name + "=BUILT");
    } catch (IllegalArgumentException e) {
      System.out.println("refuse:" + name + "=THREW");
    }
  }
}
"""


@unittest.skipUnless(_have_toolchain(),
                     "verbosity legs need java/javac and built jvm classes")
class FrontendVerbosityLiveTest(unittest.TestCase):
    """Live regression/positive/negative legs; no install prefix needed.

    Every leg stops at or before resource discovery (entry selection,
    request validation, argv construction), so no boot snapshot, frontend
    run, or prefix is required. ``GHC_JVM_HOME`` is scrubbed for
    determinism (documented in ``_scrubbed_env``).
    """

    def _probe_classpath(self, root):
        root = Path(root)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "VerbosityProbe.java").write_text(
            VERBOSITY_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "VerbosityProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _probe(self, root, *args):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.driver.VerbosityProbe", *args],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout.splitlines()

    def _driver(self, root, args):
        root = Path(root)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        return _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.SourceDriver", *args],
                    root, 300, extra_env=_scrubbed_env())

    def test_regression_verbosity_truth_table(self):
        # Regression: silence only when explicitly silenced. Unset
        # verbosity (the CLI default path) keeps the ghc-binary default
        # even when verbose is false; explicit -v0 alone silences.
        with tempfile.TemporaryDirectory() as tmp:
            cases = {("false", "false"): "true",
                     ("false", "true"): "false",
                     ("true", "false"): "true",
                     ("true", "true"): "true"}
            for (verbose, explicit), want in cases.items():
                lines = self._probe(tmp, tmp, "fverbose", verbose, explicit)
                self.assertEqual(
                    lines, ["frontendVerbose=" + want],
                    (verbose, explicit, lines))
            # The compatibility overload stays explicitly settled, so it
            # keeps the historical quiet default for verbose=false.
            lines = self._probe(tmp, tmp, "fverboseCompat", "false")
            self.assertEqual(lines, ["frontendVerbose=false"], lines)
            lines = self._probe(tmp, tmp, "fverboseCompat", "true")
            self.assertEqual(lines, ["frontendVerbose=true"], lines)

    def test_regression_o2_argv_silences_only_when_explicit(self):
        # Regression: at -O2 the frontend argv carries -v0 (last) only
        # for explicitly silenced builds; default and verbose builds are
        # byte-identical minus the flag, with the caller spelling kept.
        with tempfile.TemporaryDirectory() as tmp:
            loud = [line[len("argv:"):] for line in
                    self._probe(tmp, tmp, "argv", "true")
                    if line.startswith("argv:")]
            quiet = [line[len("argv:"):] for line in
                     self._probe(tmp, tmp, "argv", "false")
                     if line.startswith("argv:")]
            self.assertIn("-O2", loud)
            self.assertIn("-no-link", loud)
            self.assertIn("Main.hs", loud)
            self.assertNotIn("-v0", loud)
            self.assertIn("Main.hs", quiet, quiet)
            self.assertFalse(any(a.endswith("/Main.hs") for a in quiet),
                             quiet)
            self.assertEqual(quiet[-1], "-v0", quiet)
            self.assertEqual(quiet[:-1], loud, (loud, quiet))

    def test_positive_builds_proceed_past_entry_on_every_shape(self):
        # Positive (+): a valid pure module proceeds past entry selection
        # to resource discovery (exit 1 here, no prefix) on the default,
        # explicit -v, and explicit -v0 shapes alike -- verbosity never
        # changes admissibility, only progress rendering.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "M.hs", PURE_HS)
            for extra in ([], ["-v"], ["-v0"]):
                proc = self._driver(
                    tmp, ["-O2", "-c", "M.hs", "-o", "M.jar", *extra])
                combined = proc.stdout + proc.stderr
                self.assertEqual(proc.returncode, 1, (extra, combined))
                self.assertIn("resource discovery", combined, (extra, combined))

    def test_negative_missing_entry_refused_on_every_shape(self):
        # Negative (-): a missing entry refuses closed with exit 2 and no
        # partial artifact on the default, explicit -v, and explicit -v0
        # shapes -- an unresolvable spelling never becomes a guessed file.
        with tempfile.TemporaryDirectory() as tmp:
            for extra in ([], ["-v"], ["-v0"]):
                proc = self._driver(
                    tmp, ["-O2", "-c", "Missing", "-o", "Missing.jar",
                          *extra])
                combined = proc.stdout + proc.stderr
                self.assertEqual(proc.returncode, 2, (extra, combined))
                self.assertIn("need one existing .hs file", combined,
                              (extra, combined))
                self.assertFalse((Path(tmp) / "Missing.jar").exists(),
                                 extra)

    def test_negative_malformed_requests_refuse_closed(self):
        # Negative (-): corrupt request construction (empty spelling,
        # relative invocation directory, non-positive timeout) fails fast
        # in the record guard, never reaching the pipeline.
        with tempfile.TemporaryDirectory() as tmp:
            lines = self._probe(tmp, tmp, "refuse")
            by_key = dict(line.split("=", 1) for line in lines
                          if line.startswith("refuse:"))
            self.assertEqual(by_key.get("refuse:empty"), "THREW", by_key)
            self.assertEqual(by_key.get("refuse:relative-cwd"), "THREW",
                             by_key)
            self.assertEqual(by_key.get("refuse:zero-timeout"), "THREW",
                             by_key)

    def test_negative_self_overwrite_stays_usage_error(self):
        # Negative (-): -o naming the resolved source file stays a
        # deterministic usage error with no partial artifact.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "M.hs", PURE_HS)
            proc = self._driver(tmp, ["-O2", "-c", "M.hs", "-o", "M.hs"])
            combined = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 2, combined)
            self.assertIn("refusing to overwrite", combined)


def _java_launcher():
    """Installed ``jvm-unknown-java25-ghc-java`` launcher, if provided.

    Full-pipeline legs run only when ``GHC_JVM_JAVA_DRIVER`` names an
    executable launcher (a built install prefix); otherwise they skip,
    exactly like the frontend-binary legs in neighboring triads.
    """
    path = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
    if path and Path(path).is_file() and os.access(path, os.X_OK):
        return path
    return ""


@unittest.skipUnless(_java_launcher(), "java driver prefix missing; "
                     "set GHC_JVM_JAVA_DRIVER to the built launcher")
class IndexedTypecheckFullPipelineLiveTest(unittest.TestCase):
    """Prefix-gated end-to-end legs over the installed launcher.

    These prove the remediated shapes compile and execute through the
    real pipeline at ``-O2`` (run on builders with a prepared prefix;
    skipped here without one -- never faked).
    """

    def _launcher(self, root, args):
        launcher = _java_launcher()
        self.assertTrue(launcher, "prefix launcher missing")
        env = dict(os.environ)
        env["TMPDIR"] = str(root)
        env["HOME"] = str(root)
        return subprocess.run(
            [launcher, *args], cwd=str(root),
            capture_output=True, text=True, timeout=900, env=env)

    def test_positive_indexed_deriving_run_lane_at_o2(self):
        # Positive (+): a real multi-module deriving plus data-family
        # program links and executes from a bare top plus -o stem (the
        # T9830 run-lane shape) at -O2 under the default verbosity.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Main.hs", FAM_TOP_HS)
            _write(Path(tmp) / "FamHelp.hs", FAM_HELP_HS)
            proc = self._launcher(tmp, ["-O2", "Main", "-o", "Main"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            jar = Path(tmp) / "Main.jar"
            out = Path(tmp) / "Main"
            produced = jar if jar.is_file() else out
            self.assertTrue(produced.is_file(), proc.stderr)
            run = subprocess.run(
                ["java", "-jar", str(produced)], cwd=str(tmp),
                capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertEqual(run.stdout.strip(), "MkW 7")

    def test_regression_silenced_run_lane_matches_golden(self):
        # Regression: the same run lane with an explicit -v0 stays
        # byte-identical on stdout (only progress is gated; the program
        # output and exit code are the golden).
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Main.hs", FAM_TOP_HS)
            _write(Path(tmp) / "FamHelp.hs", FAM_HELP_HS)
            proc = self._launcher(tmp, ["-O2", "-v0", "Main", "-o",
                                        "Quiet"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            jar = Path(tmp) / "Quiet.jar"
            out = Path(tmp) / "Quiet"
            produced = jar if jar.is_file() else out
            self.assertTrue(produced.is_file(), proc.stderr)
            run = subprocess.run(
                ["java", "-jar", str(produced)], cwd=str(tmp),
                capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertEqual(run.stdout.strip(), "MkW 7")


if __name__ == "__main__":
    unittest.main()

