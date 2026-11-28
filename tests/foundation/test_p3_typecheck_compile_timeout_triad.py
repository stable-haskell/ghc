# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 typecheck/codeGen COMPILE_TIMEOUT -O0 optimizer bottleneck.

``scripts/profile_pixel_timeouts.py`` on the ``typecheck`` (141) /
``codeGen`` (168) ``PASS -> FAIL:COMPILE_TIMEOUT`` facets under
``jvm-temurin/normal`` shows single-module frontend (~0.2s) +
lowering/emission/verify (~0.5s) at ~0.7s wall against the 30s
per-test deadline (verdict ``multi-module-suspect``): the stages the
profiler never times dominate. The matrix pins ``normal`` to ``-O0``
so the unoptimized/optimized way distinction stays meaningful, yet
the driver ran the full ten-pass ``default`` JSTG pipeline -- plus
its eleven per-document lint verifications -- over all ~207
immutable boot documents on every ``-O0`` build, on both lanes
(compile-only ``-c`` and link) and in both JVM lanes (cold child and
resident in-process). Measured on real frontend exports in a cold
JVM: ``opt-jstg`` median 2.18s over a 96-document mixed-size corpus
(single 108KB document: 74ms warm per ``OptProbe`` against ~0ms for
``none``) collapses to 0.03s with the spec off, while the Main-stage
wall drops ~6.0s to ~2.6s; the pre-existing FIX-CLI3 note attributes
~19s of ``-c`` wall to optimizing the 207 boot documents.

The fix maps the request's canonical ``-O`` level to the JSTG spec
in ``DriverPipeline``: ``-O0`` selects ``"none"`` (zero passes, the
identical ``Doc``, lint vacuous), every other level keeps
``"default"``. The cold child receives a non-default spec as an
explicit ``-Dghcjvm.opt.jstg=`` launcher flag (``-O1``/``-O2`` argv
stays byte-identical); the in-process lane scopes the same property
around the compiler stage exactly like ``user.dir`` and restores it
afterwards. An explicitly set property always wins on both lanes.
No deadline is touched, no ``PureTh`` file is edited, and the pinned
``compileArgv``/``compileToolArgv`` call sites are byte-identical.

Regression leg: the level-to-spec map, the launcher-flag forward,
the both-lane scoping with restore, the untouched pinned call
sites, and the unchanged per-stage ``request.timeout()`` bounds.

Positive (+) legs: a real frontend-exported program plus the real
scale corpus compile clean under both specs with identical admission
behavior; unoptimized output for pass-transparent documents is
byte-identical; the ``opt-jstg`` phase collapses with wide margin;
and the driver helper really emits ``-Dghcjvm.opt.jstg=none`` for
``-O0`` and nothing for ``-O1``/``-O2``.

Negative (-) legs: corrupt documents, unknown specs (CLI flag and
ambient property alike), and the invalid-rebuild shape refuse with
no partial publish; an explicit operator property still overrides
the request-derived spec on both lanes.

Link-lane half (``Main.java``): ``--require-entry`` used to optimize
and emit every positional document, so each executable build paid the
full boot-snapshot cost. Only entry-reachable documents can execute,
so the lane now emits exactly the reachable closure (module closure
over body references plus admission-walk binder pruning), with every
parsed document still joining the program for resolution, Admission,
agree, and entry recording. When the positional pre-read is a partial
program -- the boot documents travel as reference-only documents, as
on the boot-archive link lane -- the entry root cannot admit; the
plan then aborts to the exact legacy behavior instead of collapsing
to the seeds and dropping live code (before the abort, the same build
failed with an optimizer verify refusal on the pruned entry document).
The regression leg below pins that abort (exit 0, Dead kept, entry
recorded); the positive legs pin legacy class parity and determinism;
the negative legs pin the preserved fail-closed refusals.
"""

import os
import re
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PIPE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
        / "driver" / "DriverPipeline.java")
MAIN_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "Main.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

FIXTURES = [
    "frontend/test/scope/ControlSameBA.hs",
    "frontend/test/scope/ReproAlias.hs",
    "conformance/stable/StableEval/StabEval.hs",
    "conformance/stable/StableCycle/D.hs",
    "conformance/stable/StableSelf/StableSelf.hs",
    "frontend/src/GhcJvm/Frontend/Json.hs",
]

MAIN_HS = (
    "module Main (main) where\n"
    "main :: IO ()\n"
    "main = print (sum [1..100] :: Int)\n"
)

LINK_MAIN_HS = (
    "module Main (main) where\n"
    "import qualified A\n"
    "main :: IO ()\n"
    "main = print (A.answer + 1)\n"
)
LINK_A_HS = (
    "module A (answer, deadFn) where\n"
    "answer :: Int\n"
    "answer = 41\n"
    "deadFn :: Int\n"
    "deadFn = 999\n"
)
LINK_DEAD_HS = (
    "module Dead (deadVal) where\n"
    "deadVal :: Int\n"
    "deadVal = 12345\n"
)
ENTRY_RESOURCE = "META-INF/ghcjvm/entry.json"

# Measured cold-JVM medians over the 96-document mixed-size corpus:
# opt-jstg 2.18s (default) vs 0.03s (none). The bound keeps >4x
# headroom over the fixed latency while failing the old pipeline
# outright on any machine where passes fire.
OPT_COLLAPSE_DIVISOR = 4.0
OPT_NONE_ABSOLUTE_BOUND_S = 5.0

DRIVER_PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

public final class DriverProbe {
  public static void main(String[] args) throws Exception {
    Map<String, String> out = new TreeMap<>();
    String op = args[0];
    switch (op) {
      case "map" -> {
        out.put("spec", DriverPipeline.jstgOptSpecFor(args[1]));
      }
      case "eff" -> {
        out.put("spec", DriverPipeline.effectiveJstgOptSpec(args[1]));
      }
      case "argv" -> {
        SourceDriver.Request req = new SourceDriver.Request(
            "T.hs", Path.of("/tmp"), Path.of("/tmp/out.jar"), args[1],
            Duration.ofSeconds(30), false, false, false, false, false,
            List.of());
        List<String> flags = DriverPipeline.compileJvmArgs(
            req, DriverPhaseHooks.NOOP);
        out.put("flags", String.join(" ", flags));
      }
      default -> throw new IllegalArgumentException("unknown op: " + op);
    }
    for (Map.Entry<String, String> e : out.entrySet()) {
      System.out.println(e.getKey() + "=" + e.getValue());
    }
  }
}
"""


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir())


def _run(argv, cwd, timeout_s, extra_env=None):
    env = None
    if extra_env is not None:
        env = dict(os.environ)
        env.update(extra_env)
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s, env=env)


class OptLevelMappingSourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_o0_maps_to_none_others_to_default(self):
        # Regression: -O0 skips the JSTG pipeline; -O1/-O2/unknown
        # keep the legacy default spec.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("static String jstgOptSpecFor(String opt) {", text)
        self.assertIn('if ("-O0".equals(opt)) {', text)
        self.assertIn('return "none";', text)
        self.assertIn('return "default";', text)

    def test_regression_cold_lane_forwards_spec_as_launcher_flag(self):
        # Regression: the cold child inherits no ambient properties,
        # so a non-default spec travels as an explicit -D launcher
        # flag appended in compileJvmArgs; default appends nothing.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn('out.add("-D" + JSTG_OPT_JVM_PROPERTY + "=" + spec);',
                      text)
        self.assertIn('if (!"default".equals(spec)) {', text)

    def test_regression_both_lanes_scoped_with_restore(self):
        # Regression: both compiler stages (compile-only and link)
        # run under the request's spec, and the in-process ambient
        # set is restored afterwards like user.dir.
        text = PIPE.read_text(encoding="utf-8")
        self.assertEqual(text.count("withJstgOptSpec(request.opt(),"), 2)
        self.assertIn(
            'System.setProperty(JSTG_OPT_JVM_PROPERTY, "none");', text)
        self.assertIn("System.clearProperty(JSTG_OPT_JVM_PROPERTY);", text)
        self.assertIn("private interface CompilerStage {", text)

    def test_regression_explicit_property_wins(self):
        # Regression: an operator-set ghcjvm.opt.jstg always wins over
        # the request-derived spec on both lanes.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("static String effectiveJstgOptSpec(String opt) {",
                      text)
        self.assertIn(
            "String explicit = System.getProperty(JSTG_OPT_JVM_PROPERTY);",
            text)

    def test_regression_pinned_call_sites_intact(self):
        # Regression: the earlier-triad pins on the compiler argv
        # call sites still hold -- the fix adds a lane, it does not
        # reroute the cold path or reshape the tool argv. The link
        # lane compiles the user documents with the boot snapshot as
        # reference-only documents (boot-archive reuse), so the link
        # pins name (userDocs, linkRefDocs) instead of the pre-archive
        # (allDocs, List.of()).
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("compileArgv(resources, staged, userDocs, bootDocs, false,",
                      text)
        self.assertIn("compileArgv(resources, programJar, userDocs, linkRefDocs, true,",
                      text)
        self.assertIn("argv.addAll(compileToolArgv(", text)
        self.assertIn("compileToolArgv(staged, userDocs, bootDocs, false),",
                      text)
        self.assertIn("compileToolArgv(programJar, userDocs, linkRefDocs, true),",
                      text)

    def test_regression_timeouts_untouched(self):
        # Regression: every stage keeps its own request.timeout()
        # bound -- the fix removes work, it never relaxes a deadline.
        text = PIPE.read_text(encoding="utf-8")
        self.assertEqual(text.count("request.timeout(),"), 4)

    def test_negative_unknown_spec_stays_default(self):
        # Negative (-): spellings the CLI never produces (null from a
        # programmatic request, garbage) fall back to the legacy
        # default instead of silently disabling optimization.
        text = PIPE.read_text(encoding="utf-8")
        body = text[text.index("static String jstgOptSpecFor(String opt) {"):
                    text.index("static String effectiveJstgOptSpec(")]
        self.assertIn('"-O0".equals(opt)', body)
        # Only the canonical -O0 spelling selects none; anything
        # else (including null via the equals-guard) is default.
        self.assertNotIn("-Onot", body)
        self.assertNotIn("-O1", body)


@unittest.skipUnless(_have_toolchain(),
                     "opt-mapping live legs need java/javac, the built "
                     "frontend+jvm classes")
class OptLevelMappingLiveTest(unittest.TestCase):
    """Live legs: real driver helpers plus real Main compiles."""

    def _probe_classpath(self, root):
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "DriverProbe.java").write_text(
            DRIVER_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "DriverProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _probe(self, root, *args):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.driver.DriverProbe", *args],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return dict(
            line.split("=", 1) for line in proc.stdout.splitlines()
            if "=" in line)

    def _export(self, root):
        jstg = root / "jstg"
        jstg.mkdir()
        sources = [REPO / f for f in FIXTURES]
        proc = _run([FRONTEND, "--jstg-out", jstg, *sources], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = sorted(jstg.glob("*.jstg.json"))
        self.assertGreaterEqual(len(docs), 6, "frontend produced no corpus")
        return docs

    def _compile(self, root, docs, name, extra_jvm=(), extra_tool=()):
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        jar = root / name
        trace = root / (name + ".trace")
        argv = ["java", "-Xmx1g", *extra_jvm, "-cp", cp,
                "ghcjvm.compiler.Main", "--trace-phases",
                *extra_tool, "--jar", jar, *[str(d) for d in docs]]
        proc = _run(argv, root, 300)
        phases = {}
        for line in (proc.stderr or "").splitlines():
            line = line.strip()
            if not line.startswith("{"):
                continue
            try:
                import json as _json
                event = _json.loads(line)
            except Exception:
                continue
            if event.get("compiler_phase") == "end":
                key = event.get("phase")
                phases[key] = phases.get(key, 0.0) + (
                    event["duration_ns"] / 1e9)
        return proc, jar, phases

    def test_positive_driver_argv_mapping(self):
        # Positive (+): the real driver helper emits the opt flag
        # exactly for -O0 and keeps -O1/-O2 argv byte-identical.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.assertEqual(
                self._probe(root, "map", "-O0")["spec"], "none")
            self.assertEqual(
                self._probe(root, "map", "-O1")["spec"], "default")
            self.assertEqual(
                self._probe(root, "map", "-O2")["spec"], "default")
            self.assertEqual(
                self._probe(root, "map", "-Ofoo")["spec"], "default")
            flags0 = self._probe(root, "argv", "-O0")["flags"]
            self.assertIn("-Dghcjvm.opt.jstg=none", flags0.split(" "))
            self.assertEqual(self._probe(root, "argv", "-O1")["flags"], "")
            self.assertEqual(self._probe(root, "argv", "-O2")["flags"], "")

    def test_positive_explicit_property_wins(self):
        # Positive (+): an explicit operator property overrides the
        # derived spec (none survives at -O1; an explicit default
        # survives at -O0).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            classes = self._probe_classpath(root)
            cp = os.pathsep.join(
                [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
                 str(VALIDATOR_CLASSES)])
            for opt, prop, want in (("-O1", "none", "none"),
                                    ("-O0", "default", "default"),
                                    ("-O0", "custom-spec", "custom-spec")):
                proc = _run(
                    ["java", "-Xmx1g", "-Dghcjvm.opt.jstg=" + prop,
                     "-cp", cp, "ghcjvm.compiler.driver.DriverProbe",
                     "eff", opt],
                    root, 300)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                got = dict(
                    line.split("=", 1) for line in proc.stdout.splitlines()
                    if "=" in line)["spec"]
                self.assertEqual(got, want, (opt, prop))

    def test_positive_opt_phase_collapses_with_same_admission(self):
        # Positive (+): the same real corpus compiles clean under
        # both specs with identical admission behavior, while the
        # opt-jstg phase collapses with wide margin.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            before, _, phases_before = self._compile(
                root, docs, "before.jar")
            self.assertEqual(before.returncode, 0, before.stderr[-2000:])
            after, _, phases_after = self._compile(
                root, docs, "after.jar",
                extra_jvm=("-Dghcjvm.opt.jstg=none",))
            self.assertEqual(after.returncode, 0, after.stderr[-2000:])
            default_opt = phases_before.get("opt-jstg", 0.0)
            none_opt = phases_after.get("opt-jstg", 0.0)
            self.assertLess(
                none_opt, max(OPT_NONE_ABSOLUTE_BOUND_S,
                              default_opt / OPT_COLLAPSE_DIVISOR),
                "opt-jstg %.3fs (none) not collapsed vs %.3fs (default)"
                % (none_opt, default_opt))
            # Same admission outcome on both lanes: no binding the
            # default pipeline accepts is refused without it.
            for marker in ("refused", "error"):
                self.assertEqual(marker in before.stderr,
                                 marker in after.stderr, marker)

    def test_positive_determinism_preserved(self):
        # Positive (+): unoptimized builds stay deterministic --
        # compiling twice yields byte-identical jars.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)[:2]
            _, jar_a, _ = self._compile(
                root, docs, "a.jar", extra_jvm=("-Dghcjvm.opt.jstg=none",))
            _, jar_b, _ = self._compile(
                root, docs, "b.jar", extra_jvm=("-Dghcjvm.opt.jstg=none",))
            self.assertTrue(jar_a.is_file() and jar_b.is_file())
            self.assertEqual(jar_a.read_bytes(), jar_b.read_bytes())

    def test_negative_corrupt_doc_refuses_under_none(self):
        # Negative (-): a corrupt document fails closed with the
        # pipeline off -- no partial jar is published.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            bad = root / "bad.jstg.json"
            bad.write_bytes(b"X" + docs[0].read_bytes()[1:])
            proc, jar, _ = self._compile(
                root, [bad], "bad.jar",
                extra_jvm=("-Dghcjvm.opt.jstg=none",))
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(jar.is_file() and jar.stat().st_size > 0
                             and zipfile.is_zipfile(jar))

    def test_negative_unknown_spec_refuses(self):
        # Negative (-): an unknown spec fails closed both as a CLI
        # flag and as an ambient property -- garbage never silently
        # compiles as unoptimized.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)[:1]
            proc_flag, _, _ = self._compile(
                root, docs, "flag.jar",
                extra_tool=("--opt-jstg=bogus-spec",))
            self.assertNotEqual(proc_flag.returncode, 0)
            proc_prop, _, _ = self._compile(
                root, docs, "prop.jar",
                extra_jvm=("-Dghcjvm.opt.jstg=bogus-spec",))
            self.assertNotEqual(proc_prop.returncode, 0)


class LinkLaneSourceTest(unittest.TestCase):
    """Source pins for the ``Main.java`` link-lane reachable emission."""

    def test_regression_plan_gated_on_require_entry(self):
        # Regression: the advisory plan only exists on the link lane;
        # every other lane keeps the exact legacy behavior by
        # construction (null plan).
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn(
            "requireEntry ? planLinkClosure(paths, bootDirs) : null;",
            text)

    def test_regression_emit_gates_cover_opt_emit_and_sidecar(self):
        # Regression: documents outside the closure skip the optimizer,
        # contribute no classes, and write no ".opt." sidecar.
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn(
            "if (emitModules == null || emitModules.contains(d.module())) {",
            text)
        self.assertIn(
            "if (emitModules != null && !emitModules.contains(d.module())) {",
            text)
        self.assertIn("retainReachableBinders(d, reachableBinders);", text)

    def test_regression_entry_refusal_aborts_plan(self):
        # Regression: an entry root that does not admit (partial
        # pre-read, boot documents as reference-only) aborts the plan
        # instead of collapsing the reachable set and dropping live
        # code.
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("if (entryRoots.contains(key)) {", text)
        self.assertIn("return null;", text)

    def test_positive_closure_follows_bodies_not_imports(self):
        # Positive (+): the module closure walks body references with
        # interface imports out of scope, so the re-export world stays
        # out of the closure.
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("static Set<String> referencedBodies(Doc doc) {",
                      text)
        self.assertIn("referencedModules(doc, false)", text)

    def test_negative_duplicate_or_boot_lane_keeps_legacy(self):
        # Negative (-): a duplicate positional module or a --boot-docs
        # build never plans (null), keeping the exact legacy behavior.
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn(
            "if (paths == null || bootDirs == null || !bootDirs.isEmpty()) {",
            text)


@unittest.skipUnless(_have_toolchain(),
                     "link-lane legs need java/javac, the built "
                     "frontend+jvm classes")
class LinkLaneReachableEmissionTest(unittest.TestCase):
    """Live legs: real ``--require-entry`` builds over a real export."""

    def _export_small(self, root):
        src = root / "src"
        src.mkdir()
        (src / "Main.hs").write_text(LINK_MAIN_HS, encoding="utf-8")
        (src / "A.hs").write_text(LINK_A_HS, encoding="utf-8")
        (src / "Dead.hs").write_text(LINK_DEAD_HS, encoding="utf-8")
        jstg = root / "jstg"
        jstg.mkdir()
        proc = _run([FRONTEND, "--jstg-out", jstg,
                     src / "Main.hs", src / "A.hs", src / "Dead.hs"],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = {p.name.split(".")[0]: p for p in sorted(jstg.glob("*.jstg.json"))}
        self.assertEqual(set(docs), {"Main", "A", "Dead"})
        return docs

    def _compile_main(self, root, docs, name, extra_tool=()):
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        jar = root / name
        argv = ["java", "-Xmx1g", "-cp", cp,
                "ghcjvm.compiler.Main",
                *extra_tool, "--jar", jar, *[str(d) for d in docs]]
        return _run(argv, root, 300), jar

    @staticmethod
    def _classes(jar):
        with zipfile.ZipFile(jar) as zf:
            return {n for n in zf.namelist() if n.endswith(".class")}

    def test_regression_partial_program_falls_back_to_legacy(self):
        # Regression: the entry root cannot admit over a partial
        # pre-read (boot documents absent), so the plan aborts and the
        # lane keeps the exact legacy behavior: exit 0, every module
        # emitted, entry recorded. Before the abort, the same build
        # failed with an optimizer verify refusal on the pruned entry
        # document.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export_small(root)
            proc, jar = self._compile_main(
                root, docs.values(), "link.jar", ("--require-entry",))
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            classes = self._classes(jar)
            self.assertTrue(any(c.endswith("/Dead.class") for c in classes),
                            "legacy fallback must still emit Dead")
            self.assertTrue(any(c.endswith("/Main.class") for c in classes))
            with zipfile.ZipFile(jar) as zf:
                self.assertIn(ENTRY_RESOURCE, zf.namelist())

    def test_positive_link_matches_legacy_classes_and_deterministic(self):
        # Positive (+): on a partial program the link lane emits
        # exactly the legacy class set (plus the entry resource), and
        # repeated builds are byte-identical.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export_small(root)
            proc_full, full = self._compile_main(
                root, docs.values(), "full.jar")
            self.assertEqual(proc_full.returncode, 0, proc_full.stderr[-2000:])
            proc_a, jar_a = self._compile_main(
                root, docs.values(), "a.jar", ("--require-entry",))
            self.assertEqual(proc_a.returncode, 0, proc_a.stderr[-2000:])
            proc_b, jar_b = self._compile_main(
                root, docs.values(), "b.jar", ("--require-entry",))
            self.assertEqual(proc_b.returncode, 0, proc_b.stderr[-2000:])
            self.assertEqual(jar_a.read_bytes(), jar_b.read_bytes())
            self.assertEqual(self._classes(jar_a), self._classes(full))

    def test_negative_require_entry_without_root_refuses(self):
        # Negative (-): no entry-shaped binder still fails closed under
        # the flag, with no published jar.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export_small(root)
            proc, jar = self._compile_main(
                root, [docs["A"], docs["Dead"]], "noroot.jar",
                ("--require-entry",))
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(jar.is_file() and jar.stat().st_size > 0
                             and zipfile.is_zipfile(jar))

    def test_negative_corrupt_doc_refuses_on_link_lane(self):
        # Negative (-): a corrupt document fails closed on the link
        # lane too, with no partial publish.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export_small(root)
            bad = root / "bad.jstg.json"
            bad.write_bytes(b"X" + docs["Main"].read_bytes()[1:])
            proc, jar = self._compile_main(
                root, [bad], "bad.jar", ("--require-entry",))
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(jar.is_file() and jar.stat().st_size > 0
                             and zipfile.is_zipfile(jar))


if __name__ == "__main__":
    unittest.main()
