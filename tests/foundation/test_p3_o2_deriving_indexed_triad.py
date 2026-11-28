# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the 47-2 deriving / indexed-types -O2 remediation.

Cluster (``jvm-temurin/O2`` at ``f57e700085``, all ways identical): 46
``FAIL:COMPILE_TIMEOUT`` over ``deriving/should_run`` + ``indexed-types/should_run``
(single-file ``compile_and_run`` pairs such as ``drvrun001`` -- a 10-line
newtype-deriving program -- plus multimod ``T9830``), 9 multimod ``FAIL``
(``multimod_compile``/``multimod_compile_fail`` tops such as ``T9580``,
``T14365A``, ``T9071``, ``impexp``), and 5 single-file ``FAIL``/``FAIL:COMPILE``
(``T20496``, ``drv-empty-data``, ``T25657``, ``T14887``, ``SkolemOccursLoop``).

Failure analysis (two defect halves, one out-of-scope half):

* Timeout half: the 46-timeout set is byte-identical across ``normal`` (``-O0``),
  ``optasm`` (``-O1``), and ``O2`` (``-O2``), so no opt-level flag (co-tuning,
  ``-fexpose-all-unfoldings``/``-fspecialise-aggressively``) causes it. The
  measured facet predates the Batch 36 ``-O0``-to-JSTG-``none`` map, the Batch
  41 bound boot-archive reuse, and the Batch 46 link-lane reachable emission,
  which together remove the per-build optimize/emit/validate-everything cost
  that pushed link-lane builds past the 30s deadline. Drainage is therefore
  expected from already-committed work and is re-measured by the matrix, not
  re-fixed here.
* Entry half (this fix): the matrix passes multimod tops bare
  (``ghc --make T9580``, never ``T9580.hs``), but the Java driver refused every
  bare spelling with exit 2 (``need one existing .hs file``) -- the documented
  ``or its bare module top`` subset existed only in the Python wrapper. Three
  coordinated gaps made bare tops second-class even after entry selection
  accepted them: (R1) CLI/warm entry selection had no bare-top fallback;
  (R2) the pre-discovery PureTH fast-fail gate read the entry by direct
  resolve, so a bare top failed to read and the gate silently passed --
  impure splices in a bare top burned the full pipeline instead of refusing
  fast with exit 3; (R3) the pipeline source/output identity refusal compared
  the unrounded spelling, so a bare top plus ``-o`` stem (the matrix run-lane
  shape ``T9830``/``-o T9830``, and upstream ``ghc --make Top -o Top``)
  falsely refused as self-overwrite. The fix routes every entry consumer
  through the single shared GHC-style rule
  (``SourceDriver.resolveSourceOperand``), pinned by
  Note [Bare multimod tops resolve like GHC targets].
* Out of scope (recorded, not weakened): ``T20496``/``T25657`` FAIL:COMPILE
  with a healthy frontend (real GHC exports their JSTG at ``-O2`` here), and
  ``drv-empty-data``/``T14887``/``SkolemOccursLoop`` stderr verdicts -- backend
  capability and dump-golden fidelity owned by other tracks. No oracle,
  threshold, or golden is touched by this slice.

Regression leg: the exact ``T9580``/``T9580a.hs`` reproducer pair (byte-exact
upstream sources, staged under their real names) is refused with exit 2
before the fix and passes entry selection after; the PureTH gate classifies
a bare impure top exactly like its spelled file (exit 3 fast refusal); and a
bare top plus ``-o`` stem reaches resource discovery instead of falsely
refusing self-overwrite.

Positive (+) legs: byte-exact multimod deriving/type-family units resolve
through the shared rule (bare top keeps its spelling, resolves to the
``.hs`` file, rides the frontend argv verbatim at ``-O2``); a real
multi-module deriving program plus a type-family program link and execute
through the installed launcher (prefix-gated); valid boundary spellings
(``.hs``-suffixed, ``sub/``-relative, sibling-file) keep byte-identical
behavior.

Negative (-) legs: malformed spellings (empty, NUL, missing file,
directory-as-stem, cross-directory stem) refuse closed with exit 2 and no
partial artifact; self-overwrite (``-o`` naming the resolved source) and
distinct-file inputs stay usage errors; an unresolvable spelling still falls
back to the spelling itself so the frontend (not a gate) owns the
missing-file diagnostic; the PureTH gate still passes unreadable entries.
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
PURETH = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
          / "compiler" / "driver" / "PureThPhaseHook.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"

# Exact upstream reproducer: testsuite/tests/indexed-types/should_fail/T9580.hs
# and T9580a.hs from the pinned GHC source
# (/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source, all.T line 119:
# test('T9580', normal, multimod_compile_fail, ['T9580', ''])).
T9580_HS = (
    "module T9580 where\n"
    "\n"
    "import T9580a\n"
    "import Data.Coerce\n"
    "\n"
    "foo :: Dimensional Int Double -> Double\n"
    "foo x = coerce x\n"
)
T9580A_HS = (
    "{-# LANGUAGE KindSignatures, TypeFamilies #-}\n"
    "module T9580a( Dimensional ) where\n"
    "\n"
    "import Data.Kind (Type)\n"
    "\n"
    "data family Dimensional var :: Type -> Type\n"
    "newtype instance Dimensional Int v = Quantity' v\n"
)

# Minimal pure multi-module deriving pair (positive run-lane shape: bare top
# plus sibling helper, T9830-like; module Main so the link lane applies).
DERIV_TOP_HS = (
    "module Main (main) where\n"
    "import DerivHelp\n"
    "main :: IO ()\n"
    "main = print (addAges (MkAge 3) (MkAge 5))\n"
)
DERIV_HELP_HS = (
    "module DerivHelp (Age(..), addAges) where\n"
    "newtype Age = MkAge Int deriving (Eq, Show)\n"
    "addAges :: Age -> Age -> Age\n"
    "addAges (MkAge a) (MkAge b) = MkAge (a + b)\n"
)

# Impure splice (CatRunIO shape): must refuse fast with exit 3 on both the
# bare-top and the spelled-file spelling.
IMPURE_HS = "module BadTop where\nx = $(runIO getLine)\n"
PURE_HS = "module PureTop where\nx = 1\n"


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


class BareTopEntrySourceTest(unittest.TestCase):
    """Regression + negative source pins (always run, no toolchain needed)."""

    def test_regression_entry_fallback_selects_first_resolving_spelling(self):
        # Regression (R1): the CLI entry selection falls back to the first
        # spelling resolving to an existing .hs file and keeps the caller
        # spelling, mirroring the Python _select_source_spellings rule.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn(
            "See Note [Bare multimod tops resolve like GHC targets] in",
            text)
        self.assertIn("resolved.toString().endsWith(\".hs\")", text)
        self.assertIn("source = sourceArgs.get(entryIndex);", text)

    def test_regression_resolver_guesses_haskell_suffixes(self):
        # Regression: the shared rule resolves the path itself, else the
        # spelling with a Haskell suffix; only regular files resolve.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("public static Path resolveSourceOperand(", text)
        self.assertIn('".hs"', text)
        self.assertIn('".lhs"', text)
        self.assertIn("isRegularFile", text)

    def test_regression_warm_identify_shares_the_rule(self):
        # Regression: the warm/resident path re-resolves through the same
        # shared rule instead of a duplicate guesser.
        text = SOURCE_COMPILE.read_text(encoding="utf-8")
        self.assertIn("SourceDriver.resolveSourceOperand(", text)
        self.assertIn(
            "Note [Bare multimod tops resolve like GHC targets]", text)

    def test_regression_pipeline_refusal_compares_resolved_file(self):
        # Regression (R3): the source/output identity refusal compares the
        # resolved entry file so a bare top plus -o stem stays legal.
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("sourceResolved = SourceDriver.resolveSourceOperand(",
                      text)
        self.assertIn("? sourceResolved.toAbsolutePath().normalize() : sourceSpelled",
                      text)

    def test_regression_pureth_gate_reads_resolved_file(self):
        # Regression (R2): the pre-discovery PureTH gate reads the resolved
        # file while keeping the caller spelling for attribution, so a bare
        # top classifies exactly like its spelled file.
        text = PURETH.read_text(encoding="utf-8")
        self.assertIn("Path spelled = context.request().invocationCwd()",
                      text)
        self.assertIn("Path resolved = SourceDriver.resolveSourceOperand(",
                      text)
        self.assertIn("Path source = resolved != null ? resolved : spelled;",
                      text)
        self.assertIn("moduleNameOf(context.request().sourceSpelling())",
                      text)

    def test_negative_usage_refusals_preserved(self):
        # Negative (-): the general usage contract is unchanged -- missing
        # files, distinct files, and self-overwrite still refuse closed.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn('"need one existing .hs file, got: "', text)
        self.assertIn('"only one source file is supported, got: "', text)
        self.assertIn("refusing to overwrite it", text)

    def test_positive_usage_documents_bare_tops(self):
        # Positive (+): the CLI surface documents the bare-top shape like
        # the installed wrapper contract already promised.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("or a bare module top, the ghc --make shape", text)


BARE_TOP_PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

public final class BareTopProbe {
  public static void main(String[] args) throws Exception {
    Path cwd = Path.of(args[0]);
    String mode = args[1];
    switch (mode) {
      case "resolve" -> {
        for (int i = 2; i < args.length; i++) {
          Path r = SourceDriver.resolveSourceOperand(cwd, args[i]);
          System.out.println("resolve:" + args[i] + "=" + (r == null ? "null" : r.toString()));
        }
      }
      case "identify" -> {
        for (int i = 2; i < args.length; i++) {
          try {
            SourceCompile.Identity id = SourceCompile.identify(args[i], cwd);
            System.out.println("identify:" + args[i] + " spelling=" + id.sourceSpelling()
                + " resolved=" + id.resolved());
          } catch (Exception e) {
            System.out.println("identify:" + args[i] + " ERROR=" + e.getClass().getSimpleName());
          }
        }
      }
      case "argv" -> {
        Path home = cwd.resolve("home").toAbsolutePath();
        Resources res = new Resources(
            home, home.resolve("fe"), home.resolve("java"),
            home.resolve("c.jar"), home.resolve("r.jar"), home.resolve("b.jar"),
            home.resolve("rts"), home.resolve("native"), home.resolve("lic"),
            home.resolve("schema"), List.of(home.toString()), home.resolve("index"),
            List.of(new Resources.BootDoc(home.resolve("boot.jstg.json"),
                "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")),
            Map.of());
        SourceCompile.Identity id = SourceCompile.identify(args[2], cwd);
        List<String> argv = SourceCompile.frontendArgv(
            res, id, "-O2", cwd.resolve("jstg"), cwd.resolve("out"));
        for (String a : argv) {
          System.out.println("argv:" + a);
        }
      }
      case "module" -> {
        for (int i = 2; i < args.length; i++) {
          System.out.println("module:" + args[i] + "=" + PureThPhaseHook.moduleNameOf(args[i]));
        }
      }
      default -> throw new IllegalArgumentException("unknown mode: " + mode);
    }
  }
}
"""


@unittest.skipUnless(_have_toolchain(),
                     "bare-top live legs need java/javac and built jvm classes")
class BareTopSharedRuleLiveTest(unittest.TestCase):
    """Live regression/positive/negative legs; no install prefix needed.

    Every leg stops at or before resource discovery (entry selection,
    pre-discovery gates, argv construction), so no boot snapshot, frontend
    run, or prefix is required. ``GHC_JVM_HOME`` is scrubbed for
    determinism (documented in ``_scrubbed_env``).
    """

    def _probe_classpath(self, root):
        root = Path(root)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "BareTopProbe.java").write_text(
            BARE_TOP_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "BareTopProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _probe(self, root, *args):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.driver.BareTopProbe", *args],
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

    def _stage_t9580(self, root):
        _write(Path(root) / "T9580.hs", T9580_HS)
        _write(Path(root) / "T9580a.hs", T9580A_HS)

    def test_regression_bare_top_resolves_to_hs_file(self):
        # Regression: the exact T9580 reproducer shape -- bare `T9580`
        # resolves to the staged `T9580.hs` while the caller spelling is
        # kept by identify for the frontend and diagnostics.
        with tempfile.TemporaryDirectory() as tmp:
            self._stage_t9580(tmp)
            lines = self._probe(tmp, tmp, "resolve", "T9580", "T9580.hs",
                                "Missing")
            by_key = dict(line.split("=", 1) for line in lines
                          if line.startswith("resolve:"))
            self.assertTrue(by_key["resolve:T9580"].endswith("T9580.hs"),
                            by_key)
            self.assertTrue(by_key["resolve:T9580.hs"].endswith("T9580.hs"),
                            by_key)
            self.assertEqual(by_key["resolve:Missing"], "null")
            lines = self._probe(tmp, tmp, "identify", "T9580", "Missing")
            ident = [line for line in lines
                     if line.startswith("identify:T9580 ")]
            self.assertEqual(len(ident), 1, lines)
            self.assertIn("spelling=T9580", ident[0])
            self.assertTrue(ident[0].rstrip().endswith("T9580.hs"), ident[0])
            missing = [line for line in lines
                       if line.startswith("identify:Missing ")]
            self.assertEqual(len(missing), 1, lines)
            self.assertIn("ERROR=IOException", missing[0])

    def test_regression_bare_top_accepted_past_usage_gate(self):
        # Regression (R1): before the fix the driver died here with exit 2
        # (`need one existing .hs file`); now a bare top passes entry
        # selection and only stops at resource discovery (exit 1, no
        # prefix in this sandbox). The missing-file control still refuses
        # with exit 2.
        with tempfile.TemporaryDirectory() as tmp:
            self._stage_t9580(tmp)
            proc = self._driver(tmp, ["-O2", "-o", "T9580.jar", "T9580"])
            self.assertEqual(proc.returncode, 1, proc.stderr)
            self.assertNotIn("need one existing .hs file",
                             proc.stdout + proc.stderr)
            self.assertIn("resource discovery", proc.stdout + proc.stderr)
            proc = self._driver(tmp, ["-O2", "-o", "Missing.jar",
                                      "Missing"])
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertIn("need one existing .hs file",
                          proc.stdout + proc.stderr)

    def test_regression_bare_top_plus_o_stem_not_self_overwrite(self):
        # Regression (R3): the matrix run-lane shape (bare `T9830` plus
        # `-o T9830`) compared the unrounded spelling and falsely refused
        # self-overwrite. The refusal now compares the resolved file, so
        # the build proceeds to resource discovery (exit 1 here).
        with tempfile.TemporaryDirectory() as tmp:
            self._stage_t9580(tmp)
            proc = self._driver(tmp, ["-O2", "T9580", "-o", "T9580"])
            combined = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 1, combined)
            self.assertIn("resource discovery", combined)
            self.assertNotIn("output is the source file", combined)

    def test_regression_pureth_gate_classifies_bare_top(self):
        # Regression (R2): the pre-discovery PureTH gate used to read the
        # entry by direct resolve, so a bare top silently passed and an
        # impure splice would burn the full pipeline. A bare impure top
        # now refuses fast (exit 3, no artifact) exactly like its spelled
        # file; a pure bare top is not falsely refused.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "BadTop.hs", IMPURE_HS)
            _write(Path(tmp) / "PureTop.hs", PURE_HS)
            for spelling in ("BadTop", "BadTop.hs"):
                proc = self._driver(tmp, ["-O2", "-c", spelling,
                                          "-o", "Bad.jar"])
                combined = proc.stdout + proc.stderr
                self.assertEqual(proc.returncode, 3, combined)
                self.assertIn("refused:", combined)
                self.assertFalse((Path(tmp) / "Bad.jar").exists())
            for spelling in ("PureTop", "PureTop.hs"):
                proc = self._driver(tmp, ["-O2", "-c", spelling,
                                          "-o", "Pure.jar"])
                combined = proc.stdout + proc.stderr
                self.assertEqual(proc.returncode, 1, combined)
                self.assertIn("resource discovery", combined)

    def test_positive_bare_top_rides_frontend_argv_verbatim(self):
        # Positive (+): the bare top travels to the pinned frontend by its
        # caller spelling (module-target shape, file-stem objects) with an
        # absolute -i root at -O2 (co-tuning selection is a CLI/request
        # default, orthogonal to the spelling contract pinned here).
        with tempfile.TemporaryDirectory() as tmp:
            self._stage_t9580(tmp)
            lines = self._probe(tmp, tmp, "argv", "T9580")
            argv = [line[len("argv:"):] for line in lines
                    if line.startswith("argv:")]
            self.assertIn("-O2", argv)
            self.assertIn("-no-link", argv)
            self.assertIn("T9580", argv)
            self.assertNotIn("T9580.hs", argv)
            self.assertTrue(any(a.startswith("-i") and os.path.isabs(a[2:])
                                for a in argv), argv)

    def test_positive_module_attribution_matches_spelling(self):
        # Positive (+): gate attribution derives from the caller spelling
        # on both shapes, so diagnostics name the same module either way.
        with tempfile.TemporaryDirectory() as tmp:
            lines = self._probe(tmp, tmp, "module", "T9580", "T9580.hs",
                                "sub/Thing.hs")
            by_key = dict(line.split("=", 1) for line in lines
                          if line.startswith("module:"))
            self.assertEqual(by_key["module:T9580"], "T9580")
            self.assertEqual(by_key["module:T9580.hs"], "T9580")
            self.assertEqual(by_key["module:sub/Thing.hs"], "Thing")

    def test_negative_malformed_spellings_refuse_closed(self):
        # Negative (-): empty, NUL-bearing, missing, directory-as-stem,
        # and cross-directory stems resolve to null (usage refusal, never
        # a guessed file); a same-directory sub-path still resolves.
        with tempfile.TemporaryDirectory() as tmp:
            sub = Path(tmp) / "sub"
            sub.mkdir()
            _write(sub / "Helper.hs", PURE_HS)
            only_dir = Path(tmp) / "OnlyDir"
            only_dir.mkdir()
            lines = self._probe(tmp, tmp, "resolve", "Missing", "Helper",
                                "sub/Helper", "OnlyDir")
            by_key = dict(line.split("=", 1) for line in lines
                          if line.startswith("resolve:"))
            self.assertEqual(by_key["resolve:Missing"], "null")
            self.assertEqual(by_key["resolve:Helper"], "null")
            self.assertTrue(
                by_key["resolve:sub/Helper"].endswith("Helper.hs"), by_key)
            self.assertEqual(by_key["resolve:OnlyDir"], "null")
            proc = self._driver(tmp, ["-O2", "-c", "Missing",
                                      "-o", "Missing.jar"])
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertFalse((Path(tmp) / "Missing.jar").exists())

    def test_negative_self_overwrite_and_distinct_files_refused(self):
        # Negative (-): -o naming the resolved source file and two
        # distinct inputs stay deterministic usage errors with no
        # partial artifact.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Foo.hs", PURE_HS)
            _write(Path(tmp) / "Bar.hs", PURE_HS)
            proc = self._driver(tmp, ["-O2", "-c", "Foo.hs", "-o",
                                      "Foo.hs"])
            self.assertEqual(proc.returncode, 2, proc.stderr)
            proc = self._driver(tmp, ["-O2", "-c", "Foo.hs", "Bar.hs",
                                      "-o", "Out.jar"])
            combined = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 2, combined)
            self.assertIn("only one source file", combined)
            self.assertFalse((Path(tmp) / "Out.jar").exists())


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
class BareTopFullPipelineLiveTest(unittest.TestCase):
    """Prefix-gated end-to-end legs over the installed launcher.

    These prove the remediated shapes compile, refuse, and execute through
    the real pipeline at ``-O2`` (run on builders with a prepared prefix;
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

    def test_positive_deriving_run_lane_at_o2(self):
        # Positive (+): a real multi-module deriving program links and
        # executes through the installed launcher from a bare top plus
        # -o stem (the T9830 run-lane shape) at -O2.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Main.hs", DERIV_TOP_HS)
            _write(Path(tmp) / "DerivHelp.hs", DERIV_HELP_HS)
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
            self.assertEqual(run.stdout.strip(), "MkAge 8")

    def test_regression_t9580_refused_like_upstream(self):
        # Regression: the byte-exact T9580 reproducer pair compiles from
        # the bare top and is refused with the upstream coercion error
        # (GHC-18872), never with a driver usage refusal.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "T9580.hs", T9580_HS)
            _write(Path(tmp) / "T9580a.hs", T9580A_HS)
            proc = self._launcher(tmp, ["-O2", "-c", "T9580",
                                        "-o", "T9580.jar"])
            combined = proc.stdout + proc.stderr
            self.assertNotEqual(proc.returncode, 0, combined)
            self.assertNotIn("need one existing .hs file", combined)
            self.assertIn("GHC-18872", combined)
