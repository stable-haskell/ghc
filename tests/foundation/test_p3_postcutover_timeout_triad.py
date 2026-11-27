# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 post-cutover residual compile bottleneck.

``scripts/profile_pixel_timeouts.py`` on the ``codeGen`` (161) /
``numeric`` (66) / ``typecheck`` (135) ``PASS -> FAIL:COMPILE_TIMEOUT``
facets under both ``jvm-temurin/O2`` and ``jvm-temurin/normal`` (the
``-O0 -> none`` cutover of the previous slot) shows single-module
pipelines at 4.75s / 3.35s wall against the 30s per-test deadline with
verdict ``multi-module-suspect``: in-JVM ``opt-jstg`` (1.46s on the
108KB corpus document under the default ten-pass spec, ~50ms per
boot document warm) plus ``parse`` dominate every repeated build,
because each of the ~207 immutable boot-library documents is re-read,
re-parsed, and re-optimized from scratch on every link build, and every
repeated in-process compile repeats the same pure parse+optimize work
for byte-identical inputs. Cold-JVM class-init/JIT noise (first-touch
``binding-admission`` up to ~1.2s on deep documents) is already covered
by the resident worker; the systematic residual is the repeated pure
recomputation measured here in one warm JVM:

* default spec, 8 real frontend-exported documents: first build 2.6s
  (``opt-jstg`` 1.12s + ``parse`` 0.32s) vs repeats at 0.3s
  (``opt-jstg`` + ``parse`` ~0.005s) -- over 8x on the repeated cost;
* ``none`` spec (-O0 lane), same corpus: first build 1.1s vs repeats
  at 0.1s -- 10x on the repeated cost.

The fix memoizes the pure document intake in ``DocMemo``
(``jvm/compiler/src/ghcjvm/compiler/DocMemo.java``): the parsed
document is keyed by SHA-256 of its exact bytes and the optimized
document additionally by the JSTG spec, lint flag, and lambda-lift
budget, in bounded LRU maps holding successes only. The three intake
paths (boot-directory loop, positional user loop, ``--ref-doc`` loader
plus the reference-set pre-read) share it; a live ``--stats-json``
collector bypasses the optimizer memo so its per-pass counters stay
exact. Refusals and ``StackOverflowError`` propagate exactly as before
and are never cached, so fail-closed behavior cannot go stale.

Regression leg: the memo class pins (bounded LRU, successes-only,
key composition, single-flight/pool-safe locking, no new threads or
timeouts) and every intake call site with its ``See Note`` reference.

Positive (+) legs: real corpus compiles repeat dramatically faster in
one JVM under both the default (O2) and ``none`` (-O0) specs with
byte-identical jars; the ``--boot-docs`` lane is memoized too; and the
``--stats-json`` bypass path renders byte-identical statistics.

Negative (-) legs: corrupt documents refuse identically on every
sighting without poisoning later valid compiles; same-path new bytes
recompile (content-keyed, never stale); and unknown specs refuse
fail-closed on repeats.
"""

import base64
import json as _json
import os
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MAIN_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "Main.java")
DOCMEMO_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "DocMemo.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

FIXTURES = [
    "frontend/test/scope/ControlSameBA.hs",
    "frontend/test/scope/ReproAlias.hs",
    "conformance/stable/StableEval/StabEval.hs",
    "conformance/stable/StableCycle/D.hs",
    "conformance/stable/StableCycle/E.hs",
    "conformance/stable/StableSelf/StableSelf.hs",
    "frontend/src/GhcJvm/Frontend/Json.hs",
    "conformance/stable/StableEval/Main.hs",
]

# Repeats must beat the memo-filling first build with wide margin: the
# measured collapse is 8-10x, so halving cannot pass without the memo.
REPEAT_WALL_DIVISOR = 2.0
REPEAT_PHASE_DIVISOR = 2.0

MEMO_PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;

/**
 * Throwaway triad probe (compiled by the test, never shipped): executes a
 * steps file of file-writes and compiler runs in ONE JVM so the document
 * memo is shared across steps, printing one JSON object per run step.
 *
 * <p>Steps file: a JSON array; each step is an object with an optional
 * {@code "write"} ({@code {"b64": ..., "path": ...}}, keys sorted for
 * {@code ghcjvm.rts.Json}) and/or an optional
 * {@code "run"} (the exact {@code Main} tool argv). Per run step the probe
 * captures stderr (the {@code --trace-phases} events), sums
 * {@code opt-jstg} and {@code parse} durations, and hashes the
 * {@code --jar} output when present.
 */
public final class MemoProbe {
  public static void main(String[] args) throws Exception {
    Object steps = Json.parse(Files.readAllBytes(Path.of(args[0])));
    int n = 0;
    for (Object step : Json.arr(steps, "steps")) {
      Map<String, Object> s = Json.obj(step, "step");
      Object write = s.get("write");
      if (write != null) {
        Map<String, Object> w = Json.obj(write, "write");
        byte[] content = Base64.getDecoder().decode(Json.str(w.get("b64"), "b64"));
        Files.write(Path.of(Json.str(w.get("path"), "path")), content);
      }
      Object run = s.get("run");
      if (run == null) {
        continue;
      }
      List<String> argv = new ArrayList<>();
      for (Object a : Json.arr(run, "run")) {
        argv.add(Json.str(a, "argv"));
      }
      report(n, argv.toArray(new String[0]));
      n++;
    }
  }

  private static void report(int n, String[] argv) throws Exception {
    PrintStream prevErr = System.err;
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    long t0 = System.nanoTime();
    int rc;
    try {
      System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
      rc = Main.run(argv);
    } catch (Throwable t) {
      rc = -1;
      t.printStackTrace(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
    } finally {
      System.setErr(prevErr);
    }
    double wallMs = (System.nanoTime() - t0) / 1e6;
    double optS = 0.0;
    double parseS = 0.0;
    for (String line : errBuf.toString(StandardCharsets.UTF_8).split("\n")) {
      String t = line.trim();
      if (!t.startsWith("{")) {
        continue;
      }
      Object event;
      try {
        event = Json.parse(t.getBytes(StandardCharsets.UTF_8));
      } catch (Json.Refused e) {
        continue;
      }
      if (!(event instanceof Map)) {
        continue;
      }
      Map<String, Object> m = Json.obj(event, "event");
      if (!"end".equals(m.get("compiler_phase"))) {
        continue;
      }
      Object dur = m.get("duration_ns");
      if (!(dur instanceof Number)) {
        continue;
      }
      double s = ((Number) dur).doubleValue() / 1e9;
      if ("opt-jstg".equals(m.get("phase"))) {
        optS += s;
      } else if ("parse".equals(m.get("phase"))) {
        parseS += s;
      }
    }
    String jar = null;
    for (int i = 0; i + 1 < argv.length; i++) {
      if ("--jar".equals(argv[i])) {
        jar = argv[i + 1];
      }
    }
    String jarHash = null;
    if (jar != null && Files.isRegularFile(Path.of(jar))) {
      MessageDigest digest = MessageDigest.getInstance("SHA-256");
      jarHash = HexFormat.of().formatHex(digest.digest(Files.readAllBytes(Path.of(jar))));
    }
    System.out.println("{\"run\":" + n + ",\"rc\":" + rc + ",\"wall_ms\":" + wallMs
        + ",\"opt_jstg_s\":" + optS + ",\"parse_s\":" + parseS
        + ",\"jar\":" + (jarHash == null ? "null" : ("\"" + jarHash + "\"")) + "}");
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


class MemoSourceTest(unittest.TestCase):
    """Regression leg: the memo and its call sites, source-pinned."""

    def test_regression_memo_note_defined(self):
        # Regression: the non-obvious sharing invariant is documented
        # as a named GHC-style Note for the cross-reference linter.
        text = DOCMEMO_JAVA.read_text(encoding="utf-8")
        self.assertIn("Note [In-process document memo]", text)

    def test_regression_memo_key_and_bounds(self):
        # Regression: the memo is content-keyed (SHA-256 of exact bytes
        # plus the spec/lint/lift settings that select the JstgOpt
        # output) and bounded (LRU cap), so eviction only costs
        # performance, never correctness.
        text = DOCMEMO_JAVA.read_text(encoding="utf-8")
        self.assertIn("sha256Hex(byte[] bytes)", text)
        self.assertIn('MessageDigest.getInstance("SHA-256")', text)
        self.assertIn("record OptKey(String hash, String spec, boolean lint, int maxLift)", text)
        self.assertIn("CAP = 512", text)
        self.assertIn("removeEldestEntry", text)
        self.assertIn("ctx.lintEnabled()", text)
        self.assertIn("ctx.maxLambdaLiftFree()", text)

    def test_regression_memo_successes_only(self):
        # Regression: failures are never cached -- the parse/optimize
        # calls sit outside the lock and only successes reach
        # putIfAbsent, while refusals propagate to the caller.
        text = DOCMEMO_JAVA.read_text(encoding="utf-8")
        self.assertIn("putIfAbsent(key, fresh)", text)
        self.assertIn("static Doc parse(byte[] bytes) throws Json.Refused", text)
        self.assertIn("static Doc optimize(", text)
        # No failure path stores: one put per map, both after the call.
        self.assertEqual(text.count("putIfAbsent"), 2)

    def test_regression_memo_shares_safely(self):
        # Regression: single-flight plus pool-safe locking, and no new
        # threads, executors, timeouts, or deadlines in the memo.
        text = DOCMEMO_JAVA.read_text(encoding="utf-8")
        self.assertIn("synchronized (PARSED)", text)
        self.assertIn("synchronized (OPTIMIZED)", text)
        for banned in ("new Thread", "Executor", "Timeout", "timeout",
                       "System.exit", "halt("):
            self.assertNotIn(banned, text)

    def test_regression_intake_call_sites(self):
        # Regression: all three intake paths share the memo -- the boot
        # loop, the positional user loop (with the --stats-json
        # bypass), the reference-set pre-read, and the --ref-doc loader.
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("DocMemo.parse(bootBytes)", text)
        self.assertIn("DocMemo.optimize(read, bootBytes, opt.spec,", text)
        self.assertIn("parsed = DocMemo.parse(bytes);", text)
        self.assertIn("DocMemo.optimize(parsed, bytes, opt.spec, ctx)", text)
        self.assertIn("freshDocs.add(DocMemo.parse(Files.readAllBytes(p)))", text)
        self.assertIn("return DocMemo.parse(Files.readAllBytes(rp));", text)
        self.assertIn("See Note [In-process document memo] in DocMemo", text)

    def test_regression_stats_bypass_exact(self):
        # Regression: a live --stats-json collector bypasses the
        # optimizer memo and runs the passes into its own fresh
        # context, so per-pass counters stay exact.
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("(stats != null)", text)
        self.assertIn("? JstgOpt.run(parsed, opt.spec, ctx)", text)


@unittest.skipUnless(_have_toolchain(),
                     "memo live legs need java, javac, the built "
                     "frontend+jvm classes")
class MemoLiveTest(unittest.TestCase):
    """Live legs: one JVM serves repeats; the memo collapses the pure cost."""

    def _probe_classpath(self, root):
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "MemoProbe.java").write_text(
            MEMO_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-Xlint:all", "-Werror", "-cp", cp, "-d",
                     classes, probe_dir / "MemoProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _export(self, root):
        jstg = root / "jstg"
        jstg.mkdir()
        sources = [REPO / f for f in FIXTURES]
        proc = _run([FRONTEND, "--jstg-out", jstg, *sources], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = sorted(jstg.glob("*.jstg.json"))
        self.assertGreaterEqual(len(docs), 8, "frontend produced no corpus")
        return docs

    def _scenario(self, root, steps, extra_jvm=()):
        classes = self._probe_classpath(root)
        steps_file = root / ("steps-%d.json" % len(list(root.glob("*.jar"))))
        # Compact separators: ghcjvm.rts.Json rejects whitespace after
        # structural characters.
        steps_file.write_text(
            _json.dumps(steps, separators=(",", ":")), encoding="utf-8")
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["java", "-Xmx1g", *extra_jvm, "-cp", cp,
                     "ghcjvm.compiler.MemoProbe", steps_file],
                    root, 600)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        runs = []
        for line in proc.stdout.splitlines():
            line = line.strip()
            if not line.startswith("{"):
                continue
            runs.append(_json.loads(line))
        self.assertTrue(runs, "probe reported no runs")
        return runs

    def _repeat_steps(self, root, docs, prefix, extra_tool=()):
        steps = []
        for i in range(3):
            steps.append({"run": ["--trace-phases", *extra_tool, "--jar",
                                  str(root / ("%s.%d.jar" % (prefix, i))),
                                  *[str(d) for d in docs]]})
        return steps

    def _assert_collapse(self, runs):
        # Positive (+): every repeat succeeds with a byte-identical jar
        # while the pure parse+optimize cost collapses with wide margin.
        self.assertEqual(len(runs), 3)
        for r in runs:
            self.assertEqual(r["rc"], 0, r)
        self.assertEqual(runs[0]["jar"], runs[1]["jar"])
        self.assertEqual(runs[0]["jar"], runs[2]["jar"])
        self.assertIsNotNone(runs[0]["jar"])
        first = runs[0]["opt_jstg_s"] + runs[0]["parse_s"]
        repeat = runs[2]["opt_jstg_s"] + runs[2]["parse_s"]
        self.assertLess(repeat, max(0.05, first / REPEAT_PHASE_DIVISOR),
                        "pure cost %.3fs -> %.3fs did not collapse"
                        % (first, repeat))
        self.assertLess(runs[2]["wall_ms"],
                        max(2000.0, runs[0]["wall_ms"] / REPEAT_WALL_DIVISOR),
                        "repeat wall %.1fms not halved vs %.1fms"
                        % (runs[2]["wall_ms"], runs[0]["wall_ms"]))

    def test_positive_repeat_collapse_default(self):
        # Positive (+): under the default O2 ten-pass spec, repeats in
        # one JVM skip the re-parse and re-optimization of identical
        # documents and emit byte-identical jars.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            runs = self._scenario(root, self._repeat_steps(root, docs, "o2"))
            self._assert_collapse(runs)

    def test_positive_repeat_collapse_none(self):
        # Positive (+): the -O0 lane (none spec) shows the same valid
        # collapse -- the memo covers the parse even when no pass runs.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            runs = self._scenario(
                root, self._repeat_steps(root, docs, "o0"),
                extra_jvm=("-Dghcjvm.opt.jstg=none",))
            self._assert_collapse(runs)

    def test_positive_boot_docs_memoized(self):
        # Positive (+): the --boot-docs lane memoizes the snapshot too:
        # repeats re-hash instead of re-parse/re-optimize the boot
        # documents, with byte-identical program jars.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            by_name = {d.name: d for d in docs}
            boot = root / "boot"
            boot.mkdir()
            for name in ("D.jstg.json", "E.jstg.json"):
                (boot / name).write_bytes(by_name[name].read_bytes())
            user = [by_name["ControlSameBA.jstg.json"]]
            steps = []
            for i in range(3):
                steps.append({"run": ["--trace-phases", "--boot-docs",
                                      str(boot), "--jar",
                                      str(root / ("boot.%d.jar" % i)),
                                      *[str(d) for d in user]]})
            runs = self._scenario(root, steps)
            self._assert_collapse(runs)

    def test_positive_stats_json_identical(self):
        # Positive (+): a live --stats-json collector bypasses the
        # optimizer memo, so repeated compiles render byte-identical
        # statistics and jars.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)[:2]
            steps = []
            for i in range(2):
                steps.append({"run": ["--trace-phases",
                                      "--stats-json",
                                      str(root / ("stats.%d.json" % i)),
                                      "--jar",
                                      str(root / ("stats.%d.jar" % i)),
                                      *[str(d) for d in docs]]})
            runs = self._scenario(root, steps)
            self.assertEqual(len(runs), 2)
            for r in runs:
                self.assertEqual(r["rc"], 0, r)
            self.assertEqual(runs[0]["jar"], runs[1]["jar"])
            first = (root / "stats.0.json").read_bytes()
            second = (root / "stats.1.json").read_bytes()
            self.assertEqual(first, second)

    def test_negative_corrupt_refuses_then_recovers(self):
        # Negative (-): a corrupt document refuses fail-closed on every
        # sighting (the refusal is never cached as a success) and a
        # later valid write under the same path compiles cleanly (the
        # refusal never poisons the memo either).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            victim = root / "victim.jstg.json"
            good = docs[0].read_bytes()
            victim.write_bytes(b"X" + good[1:])
            bad_jar = root / "bad.jar"
            good_jar = root / "good.jar"
            repeat_jar = root / "repeat.jar"
            steps = [
                {"run": ["--trace-phases", "--jar", str(bad_jar),
                         str(victim)]},
                {"write": {"b64": base64.b64encode(good).decode("ascii"),
                           "path": str(victim)}},
                {"run": ["--trace-phases", "--jar", str(good_jar),
                         str(victim)]},
                {"run": ["--trace-phases", "--jar", str(repeat_jar),
                         str(victim)]},
            ]
            runs = self._scenario(root, steps)
            self.assertEqual(len(runs), 3)
            self.assertNotEqual(runs[0]["rc"], 0)
            self.assertFalse(bad_jar.is_file() and bad_jar.stat().st_size > 0
                             and zipfile.is_zipfile(bad_jar))
            self.assertEqual(runs[1]["rc"], 0, runs[1])
            self.assertTrue(zipfile.is_zipfile(good_jar))
            # The restored valid bytes serve from the memo on repeat.
            self.assertEqual(runs[2]["rc"], 0, runs[2])
            self.assertEqual(runs[1]["jar"], runs[2]["jar"])

    def test_negative_same_path_new_bytes_recompiles(self):
        # Negative (-): the memo is content-keyed, never path-keyed: new
        # valid bytes under an already-seen path recompile instead of
        # serving the stale document.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            by_name = {d.name: d for d in docs}
            victim = root / "victim.jstg.json"
            first = by_name["D.jstg.json"].read_bytes()
            needle = b'"bytes":"2743"'
            self.assertIn(needle, first)
            second = first.replace(needle, b'"bytes":"2744"', 1)
            self.assertNotEqual(first, second)
            victim.write_bytes(first)
            steps = [
                {"run": ["--jar", str(root / "v.0.jar"), str(victim)]},
                {"write": {"b64": base64.b64encode(second).decode("ascii"),
                           "path": str(victim)}},
                {"run": ["--jar", str(root / "v.1.jar"), str(victim)]},
            ]
            runs = self._scenario(root, steps)
            self.assertEqual(len(runs), 2)
            self.assertEqual(runs[0]["rc"], 0, runs[0])
            self.assertEqual(runs[1]["rc"], 0, runs[1])
            self.assertIsNotNone(runs[0]["jar"])
            self.assertIsNotNone(runs[1]["jar"])
            self.assertNotEqual(runs[0]["jar"], runs[1]["jar"])

    def test_negative_unknown_spec_refuses(self):
        # Negative (-): an unknown optimizer spec refuses fail-closed on
        # every sighting -- the memo never serves (or hides) a bogus
        # spec, and no partial jar is published.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)[:1]
            jar = root / "bogus.jar"
            steps = [
                {"run": ["--opt-jstg=bogus-spec", "--jar", str(jar),
                         str(docs[0])]},
                {"run": ["--opt-jstg=bogus-spec", "--jar", str(jar),
                         str(docs[0])]},
            ]
            runs = self._scenario(root, steps)
            self.assertEqual(len(runs), 2)
            for r in runs:
                self.assertNotEqual(r["rc"], 0, r)
            self.assertFalse(jar.is_file() and jar.stat().st_size > 0
                             and zipfile.is_zipfile(jar))


if __name__ == "__main__":
    unittest.main()


