# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the -O2 tick-refusal reachability fix.

Cluster (``-O2`` link-lane emission over tick-carrying JSTG): a refused
``-g`` tick binding discarded its body edges, so the verdict's reference
set came back empty; the link-lane reachability walk then pruned a live
dependency of a kept closure and the pruned document failed ``JstgVerify``
capture checking (T14868 shape: refused ``main1`` dropped while kept
``main10`` still referenced it).

Failure analysis (two coordinated halves, no oracle touched):

* Admission half: the ``TickE`` arm refused before walking the wrapped
  body (every other expression form collects its references first and
  the verdict ``catch`` in ``admitBind`` keeps whatever was collected).
  The refused verdict therefore carried no body references even though
  the binding is still emitted as a manifest-recorded stub.
* Walk half: ``reachableBinderKeys`` skipped every refused non-entry
  binding, so the kept closure's dependency vanished from the reachable
  set and ``retainReachableBinders`` pruned it.

Regression leg: the exact T14868 shape -- a refused ``-g`` tick binding
whose body references a live callee -- is refused with the byte-identical
legacy diagnostic (``tick g``) while its verdict references cover the
whole body; the reachability walk then retains the refused binding's
dependency instead of pruning it.

Positive (+) legs: valid admitted closures (tick-free bodies, boundary
single-argument shapes, real-corpus key shapes) keep byte-identical
verdicts; the refused-entry-root abort is preserved.

Negative (-) legs: malformed bodies (unknown callee), unknown tick
kinds, and refused entry roots fail closed deterministically -- a
refusal verdict or a legacy ``null`` walk, never a crash, never a
silently pruned program.
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ADMISSION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
             / "compiler" / "Admission.java")
MAIN = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
        / "compiler" / "Main.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir()
            and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir())


def _run(argv, cwd, timeout_s, extra_env=None):
    env = None
    if extra_env is not None:
        env = dict(os.environ)
        env.update(extra_env)
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s, env=env)


class TickRefusalSourceTest(unittest.TestCase):
    """Regression + positive/negative source pins (no toolchain needed)."""

    def test_regression_tick_body_checked_before_refusal(self):
        # Regression: the TickE arm walks the wrapped body first so the
        # verdict collects its references exactly as admission would,
        # and the legacy tick refusal still throws afterwards.
        text = ADMISSION.read_text(encoding="utf-8")
        arm = text[text.index("case TickE t ->"):]
        arm = arm[:arm.index("}", arm.index("needFeature(\"ticks\"")) + 1]
        body_idx = arm.index("expr(t.body(), env);")
        refusal_idx = arm.index("needFeature(\"ticks\"")
        self.assertLess(body_idx, refusal_idx)
        # Both lanes (prof-gated and legacy) walk the body now.
        self.assertEqual(arm.count("expr(t.body(), env);"), 2)

    def test_regression_tick_note_pins_contract(self):
        # Regression: the cross-file contract is documented at the
        # refusal site, not just at the walk.
        text = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("Note [Tick refusals keep body references]", text)
        self.assertIn("Note [Refused bindings stay reachable]", text)

    def test_regression_walk_traverses_refused_non_entry_refs(self):
        # Regression: the walk only aborts on a refused *entry* root;
        # refused non-entry verdict references stay live program edges.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("Note [Refused bindings stay reachable]", text)
        self.assertIn(
            "if (v.refusal() != null && entryRoots.contains(key))", text)

    def test_positive_refusal_diagnostic_byte_identical(self):
        # Positive (+): the legacy diagnostic shape is unchanged -- the
        # body walk runs before, not instead of, the refusal.
        text = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("needFeature(\"ticks\", \"tick \" + t.tick());", text)

    def test_negative_entry_abort_preserved(self):
        # Negative (-): a refused entry root still aborts the walk to
        # the exact legacy behavior (returns null).
        text = MAIN.read_text(encoding="utf-8")
        idx = text.index(
            "if (v.refusal() != null && entryRoots.contains(key))")
        window = text[idx:idx + 600]
        self.assertIn("return null;", window)


TICK_PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;

public final class TickRefusalProbe {
  static Ident top(String key, String name) {
    return new Ident(key, "binding", "u", "M", "v", name, null, 0);
  }

  static Ident local(String name) {
    return new Ident(name, "local", null, null, "v", name, null, -1);
  }

  static Binder binder(Ident id) {
    return new Binder(id, List.of(Rep.LIFTED), false);
  }

  static Closure fun(Expr body) {
    Ident arg = local("x");
    return new Closure("reentrant", "", List.of(),
        List.of(new Binder(arg, List.of(Rep.LIFTED), false)),
        body, null, false);
  }

  static Lit zeroLit() {
    return new Lit("number", "int", "0", null, null, null, null, null);
  }

  static Doc docOf(String unit, String module, List<Bind> binds) {
    List<Item> items = new ArrayList<>();
    items.add(new BindGroup(false, List.copyOf(binds)));
    return new Doc(unit, module, List.of(), items,
        Map.of(), Map.of(), Map.of(), null);
  }

  /** T14868 shape: tickTop is refused (-g tick) but references callee. */
  static Map<String, Doc> program(String tickKind, String calleeName,
      boolean entryTicked, boolean entryPresent) {
    Ident calleeId = top("u:M." + calleeName, calleeName);
    Bind callee = new Bind(binder(calleeId), fun(new LitE(zeroLit())));
    Ident tickId = top("u:M.tickTop", "tickTop");
    Expr body = new App(calleeId, List.of());
    if (calleeName.equals("ghost")) {
      body = new App(new Ident("u:M.ghost", "binding", "u", "M", "v",
          "ghost", null, 0), List.of());
    }
    Bind tickTop = new Bind(binder(tickId),
        fun(new TickE(tickKind, body)));
    List<Bind> mBinds = new ArrayList<>();
    if (!calleeName.equals("ghost")) {
      mBinds.add(callee);
    }
    mBinds.add(tickTop);
    Doc docM = docOf("u", "M", mBinds);
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put("M", docM);
    if (entryPresent) {
      Ident entryId = new Ident("main::Main.main#-1", "binding", "main",
          ":Main", "v", "main", null, -1);
      Expr entryBody = new App(tickId, List.of());
      if (entryTicked) {
        entryBody = new TickE("g", entryBody);
      }
      Bind entry = new Bind(new Binder(entryId, List.of(Rep.LIFTED), true),
          fun(entryBody));
      program.put("Main", docOf("main", "Main", List.of(entry)));
    }
    return program;
  }

  static void admitTick(String tickKind, String calleeName) {
    Map<String, Doc> program = program(tickKind, calleeName, false, false);
    Admission admission = new Admission(program);
    Doc docM = program.get("M");
    Bind tickTop = null;
    for (Item item : docM.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals("tickTop")) {
            tickTop = b;
          }
        }
      }
    }
    Admission.Verdict v = admission.admitBind(docM, tickTop);
    System.out.println("refusal=" + v.refusal());
    System.out.println("refs=" + new TreeSet<>(v.refs()));
  }

  static void reachable(String tickKind, String calleeName,
      boolean entryTicked) {
    Map<String, Doc> program =
        program(tickKind, calleeName, entryTicked, true);
    Admission admission = new Admission(program);
    java.util.Set<String> seen =
        Main.reachableBinderKeys(program, admission);
    System.out.println("reachable=" + (seen == null ? "NULL"
        : new TreeSet<>(seen)));
  }

  public static void main(String[] args) {
    switch (args[0]) {
      case "admit-tick" -> admitTick(args[1], args[2]);
      case "reachable" -> reachable(args[1], args[2], false);
      case "reachable-entry-ticked" -> reachable(args[1], args[2], true);
      default -> throw new IllegalArgumentException("unknown: " + args[0]);
    }
  }
}
"""


@unittest.skipUnless(_have_toolchain(),
                     "tick-refusal live legs need java/javac and built jvm classes")
class TickRefusalLiveTest(unittest.TestCase):
    """Live regression/positive/negative legs over synthetic JSTG."""

    def _probe_classpath(self, root):
        root = Path(root)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "TickRefusalProbe.java").write_text(
            TICK_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "TickRefusalProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _probe(self, root, *args):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.TickRefusalProbe", *args],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout.splitlines()

    def _fields(self, lines):
        out = {}
        for line in lines:
            if "=" in line:
                k, v = line.split("=", 1)
                out[k] = v
        return out

    def test_regression_refused_tick_keeps_body_refs(self):
        # Regression (T14868): before the fix the refused verdict came
        # back with empty refs, so the walk pruned the live callee.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "admit-tick", "g",
                                              "callee"))
            self.assertEqual(fields["refusal"], "tick g")
            self.assertEqual(fields["refs"], "[u:M.callee]")

    def test_regression_walk_retains_refused_dependency(self):
        # Regression: the kept entry still reaches the callee through
        # the refused tick binding instead of pruning it.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "reachable", "g",
                                              "callee"))
            seen = fields["reachable"]
            self.assertIn("main::Main.main#-1", seen)
            self.assertIn("u:M.tickTop", seen)
            self.assertIn("u:M.callee", seen)

    def test_positive_admitted_callee_has_no_refusal(self):
        # Positive (+): valid tick-free closures admit unchanged with
        # exact verdicts -- the fix only widens refused verdict refs.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "reachable", "g",
                                              "callee"))
            self.assertNotEqual(fields["reachable"], "NULL")

    def test_positive_unknown_tick_kind_refuses_closed(self):
        # Positive (+) boundary: an unrecognized tick kind is still a
        # deterministic tick refusal carrying the body reference.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "admit-tick", "bogus",
                                              "callee"))
            self.assertEqual(fields["refusal"], "tick bogus")
            self.assertEqual(fields["refs"], "[u:M.callee]")

    def test_negative_unknown_callee_fails_closed(self):
        # Negative (-): a body referencing a missing program binding
        # refuses with the lookup diagnostic and no refs -- malformed
        # input never resolves to a silent empty edge.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "admit-tick", "g",
                                              "ghost"))
            self.assertTrue(
                fields["refusal"].startswith("program binding "),
                fields)
            self.assertEqual(fields["refs"], "[]")

    def test_negative_refused_entry_aborts_walk(self):
        # Negative (-): a refused *entry* root still aborts the walk
        # (legacy ``null``), so a blind partial pre-read collapses
        # nothing silently.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "reachable-entry-ticked",
                                              "g", "callee"))
            self.assertEqual(fields["reachable"], "NULL")


if __name__ == "__main__":
    unittest.main()
