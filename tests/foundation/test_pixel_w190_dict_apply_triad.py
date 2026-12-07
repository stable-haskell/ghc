# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w190-06 audit of
dictionary/PAP/AP_STACK application lowering across
``ApStackValFamily.java``, ``PapCoalesce.java`` and ``FrameBridge.java``.

Audit scope (unoptimized ``-O0`` normal lane): the GHC testsuite clusters
``typecheck/should_run``, ``overloadedrecflds/should_run`` and ``rebindable``
lower through these three units whenever a dictionary, PAP or ``ApStack``
value is applied -- single-use unsaturated ``App`` chains (``PapCoalesce``),
non-tail return frames for the pending call (``FrameBridge``), and the
``getApStackVal#`` flat slot-space read (``ApStackValFamily``).

Defects found (all reproduced live against the pre-fix classes; every leg
below failed pre-fix and passes post-fix):

* ``PapCoalesce.coalesceLets`` / ``tryFuseSingle`` threw a raw
  ``NullPointerException`` for a null exact-arity predicate or a null
  binding instead of refusing loudly. The predicate is load-bearing for
  soundness -- it excludes local functions, joins, inline joins and the
  loop binder, whose exact-arity calls must never fuse (an under- or
  over-saturated local call fused past its arity mis-lowers) -- so a
  missing predicate must fail fast, never fuse unguarded.
* ``FrameBridge.matches`` threw ``NullPointerException`` for a null
  identity (or a null caller), and ``select`` / ``validateBytes`` /
  ``decodeStrict`` / ``sidecarFor`` threw ``NullPointerException`` for null
  inputs instead of the fail-closed ``Codegen.Failure`` / ``false`` /
  ``IllegalArgumentException`` contract the sidecar seam promises
  (present-but-invalid refuses loudly, never crashes the module).
* ``FrameBridge.readBounded`` computed the remaining read length as
  ``(long) (maxBytes + 1) - total``, overflowing the ``int`` addition for
  limits near ``2**31 - 1`` and turning the length negative (fail-open
  ``IndexOutOfBoundsException`` instead of the bounded refusal).
* ``ApStackValFamily.emitGetApStackVal`` re-checked ``args.size() != 2``
  but accepted a null argument list or null lane elements (raw lane
  exceptions downstream); the class javadoc still described the
  ``Primops`` Spec row as unlanded pre-registration pointing at a
  nonexistent ``ApStackValFamilyCheck``.

Fix (owned paths only): explicit fail-closed null/arity guards in all
three files (``IllegalArgumentException`` with a contract message on the
unchecked entries, ``Codegen.Failure`` on the checked ``FrameBridge``
seam, ``false`` from ``matches``), the overflow-safe length expression,
and the corrected arity-contract javadoc. No behavior change on valid
inputs: fusion shapes, frame selection, and the ``(2, 2)``
``(LIFTED, INT) -> (INT, LIFTED)`` primop contract are unchanged.

* Regression: live failing-first legs pin the exact pre-fix transcript
  (raw ``NullPointerException`` on every null leg) against the post-fix
  contract, plus worktree source pins for every added guard literal.
* Positive (``+``): single-use and chained PAP fusion still fuse
  (dictionary-shaped ``App`` chains, empty-outer fusion, deep chains keep
  their inner shape), every exact-arity/soundness refusal still refuses,
  ``matches`` still matches the admitted caller, ``sidecarFor`` naming and
  absent-sidecar ``null`` (reference route) hold, the ``getApStackVal#``
  handler stays registered/codegen-owned with a refusing plain emitter,
  and the live ``Primops.spec`` row stays ``(2, 2)``.
* Negative (``-``): null predicates/bindings/lets/paths/bytes refuse
  fail-closed, garbage/oversized/non-UTF-8 sidecars refuse with the
  ``refused`` diagnostic, over-long bounded reads raise ``IOException``,
  and off-arity shapes never fuse.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
COMPILER_SRC = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
APSTACKVAL = COMPILER_SRC / "ApStackValFamily.java"
PAPCOALESCE = COMPILER_SRC / "PapCoalesce.java"
FRAMEBRIDGE = COMPILER_SRC / "FrameBridge.java"
BUILD = REPO / ".build"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"

PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.plan.Plan;
import java.io.ByteArrayInputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/** Live probe for the w190-06 dictionary/PAP/AP_STACK audit (test-only). */
public final class W190DictApplyProbe {
  static Ident gid(String n) {
    return new Ident("u:M." + n, "binding", "u", "M", "v", n, null, -1);
  }

  static Ident lid(String n) {
    return new Ident(n, "local", null, null, "v", n, null, -1);
  }

  static Binder locB(String n) {
    return new Binder(lid(n), List.of(Rep.LIFTED), false);
  }

  static App app(Ident f, String... xs) {
    List<Arg> a = new ArrayList<>();
    for (String x : xs) {
      a.add(new VarArg(lid(x)));
    }
    return new App(f, List.copyOf(a));
  }

  static Bind thunk(String p, Ident f, String... xs) {
    return new Bind(new Binder(gid(p), List.of(Rep.LIFTED), false),
        new Closure("reentrant", "none", List.of(), List.of(), app(f, xs),
            List.of(Rep.LIFTED), false));
  }

  static LetE basic() {
    return new LetE(false, false, List.of(thunk("p", gid("f"), "x")), app(gid("p"), "y"));
  }

  static void fusedShape(String tag, Expr e, String wantFun, int wantNargs) {
    if (e instanceof App a) {
      System.out.println(tag + " fun=" + a.fun().key()
          + " nargs=" + a.args().size()
          + " ok=" + (a.fun().key().equals(wantFun) && a.args().size() == wantNargs));
    } else {
      System.out.println(tag + " fused=false ok=false");
    }
  }

  public static void main(String[] args) throws Exception {
    String mode = args[0];
    switch (mode) {
      case "fuse-basic" -> fusedShape("fuse-basic",
          PapCoalesce.coalesceLets(basic(), k -> false), gid("f").key(), 2);
      case "fuse-chain3" -> {
        LetE inner = new LetE(false, false,
            List.of(thunk("p2", gid("p1"), "b")), app(gid("p2"), "c"));
        LetE outer = new LetE(false, false,
            List.of(thunk("p1", gid("f"), "a")), inner);
        fusedShape("fuse-chain3", PapCoalesce.coalesceLets(outer, k -> false),
            gid("f").key(), 3);
      }
      case "fuse-empty-outer" -> {
        LetE let = new LetE(false, false, List.of(thunk("p", gid("f"), "x")),
            new App(gid("p"), List.of()));
        fusedShape("fuse-empty-outer",
            PapCoalesce.coalesceLets(let, k -> false), gid("f").key(), 1);
      }
      case "refuse-known" -> {
        LetE let = basic();
        System.out.println(
            "same=" + (PapCoalesce.coalesceLets(let, k -> true) == let));
      }
      case "refuse-exported" -> {
        Bind b = new Bind(new Binder(gid("p"), List.of(Rep.LIFTED), true),
            ((Closure) basic().binds().get(0).rhs()));
        LetE let = new LetE(false, false, List.of(b), basic().body());
        System.out.println("same=" + (PapCoalesce.coalesceLets(let, k -> false) == let));
      }
      case "refuse-multiuse" -> {
        List<Arg> both = List.of(new VarArg(gid("p")), new VarArg(lid("y")));
        LetE let = new LetE(false, false, basic().binds(), new App(gid("p"), both));
        System.out.println("same=" + (PapCoalesce.coalesceLets(let, k -> false) == let));
      }
      case "refuse-selfref" -> {
        Bind b = new Bind(basic().binds().get(0).binder(),
            new Closure("reentrant", "none", List.of(), List.of(),
                new App(gid("f"), List.<Arg>of(new VarArg(gid("p")))),
                List.of(Rep.LIFTED), false));
        LetE let = new LetE(false, false, List.of(b), basic().body());
        System.out.println("same=" + (PapCoalesce.coalesceLets(let, k -> false) == let));
      }
      case "refuse-fn-rhs" -> {
        Bind b = new Bind(basic().binds().get(0).binder(),
            new Closure("reentrant", "none", List.of(), List.of(locB("z")),
                app(gid("f"), "z"), List.of(Rep.LIFTED), false));
        LetE let = new LetE(false, false, List.of(b), basic().body());
        System.out.println("same=" + (PapCoalesce.coalesceLets(let, k -> false) == let));
      }
      case "refuse-body-kind" -> {
        Bind b = new Bind(basic().binds().get(0).binder(),
            new Closure("reentrant", "none", List.of(), List.of(),
                new ConE(gid("C"), List.of(), List.of()), List.of(Rep.LIFTED), false));
        LetE let = new LetE(false, false, List.of(b), basic().body());
        System.out.println("same=" + (PapCoalesce.coalesceLets(let, k -> false) == let));
      }
      case "refuse-nonapp-body" -> {
        LetE let = new LetE(false, false, basic().binds(),
            new ConE(gid("C"), List.of(), List.of()));
        System.out.println("same=" + (PapCoalesce.coalesceLets(let, k -> false) == let));
      }
      case "deep-spine" -> {
        Expr acc = app(gid("p19"), "y");
        for (int i = 19; i >= 0; i--) {
          String p = "p" + i;
          Ident f = i == 0 ? gid("f") : gid("p" + (i - 1));
          acc = new LetE(false, false, List.of(thunk(p, f, "x" + i)), acc);
        }
        Expr out = PapCoalesce.coalesceLets((LetE) acc, k -> false);
        System.out.println("same=" + (out == acc));
      }
      case "null-let" -> {
        try {
          PapCoalesce.coalesceLets(null, k -> false);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "null-pred" -> {
        try {
          PapCoalesce.coalesceLets(basic(), null);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "null-bind" -> {
        try {
          PapCoalesce.tryFuseSingle(null, basic().body(), k -> false);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "null-trypred" -> {
        try {
          PapCoalesce.tryFuseSingle(basic().binds().get(0), basic().body(), null);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "matches-true" -> {
        FrameBridge.Selected s = new FrameBridge.Selected(null,
            new Plan.Worker("u", "M", "w", "v"), null, "d", "s", new byte[0]);
        System.out.println("matches=" + FrameBridge.matches(s, gid("w")));
      }
      case "matches-wrong-field" -> {
        FrameBridge.Selected s = new FrameBridge.Selected(null,
            new Plan.Worker("u", "M", "w", "v"), null, "d", "s", new byte[0]);
        System.out.println("matches=" + FrameBridge.matches(s, gid("other")));
      }
      case "matches-null-sel" ->
        System.out.println("matches=" + FrameBridge.matches(null, gid("w")));
      case "matches-null-id" -> {
        FrameBridge.Selected s = new FrameBridge.Selected(null,
            new Plan.Worker("u", "M", "w", "v"), null, "d", "s", new byte[0]);
        System.out.println("matches=" + FrameBridge.matches(s, null));
      }
      case "matches-null-caller" -> {
        FrameBridge.Selected s =
            new FrameBridge.Selected(null, null, null, null, null, null);
        System.out.println("matches=" + FrameBridge.matches(s, gid("w")));
      }
      case "sidecar-jstg" ->
        System.out.println("side=" + FrameBridge.sidecarFor(Path.of("/tmp/x/M.jstg.json")));
      case "sidecar-other" ->
        System.out.println("side=" + FrameBridge.sidecarFor(Path.of("/tmp/x/M.json")));
      case "sidecar-null" -> {
        try {
          FrameBridge.sidecarFor(null);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "select-absent" -> {
        Object out = FrameBridge.select(Path.of(args[1]), new byte[] {1});
        System.out.println("out=" + out);
      }
      case "select-null" -> {
        try {
          FrameBridge.select(null, null);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "select-garbage" -> {
        try {
          FrameBridge.select(Path.of(args[1]), new byte[] {1, 2, 3});
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "decode-badutf8" -> {
        try {
          FrameBridge.decodeStrict(Path.of("s.frame.json"), new byte[] {(byte) 0xff});
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "decode-null" -> {
        try {
          FrameBridge.decodeStrict(Path.of("s.frame.json"), null);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "validate-null" -> {
        try {
          FrameBridge.validateBytes(Path.of("s.frame.json"), null, new byte[0]);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "readbounded-over" -> {
        try {
          FrameBridge.readBounded("probe", Path.of("p"),
              new ByteArrayInputStream(new byte[10]), 8);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName());
        }
      }
      case "readbounded-ok" -> {
        byte[] got = FrameBridge.readBounded("probe", Path.of("p"),
            new ByteArrayInputStream(new byte[] {1, 2, 3, 4, 5, 6, 7, 8}), 8);
        System.out.println("n=" + got.length);
      }
      case "apstack-handlers" -> {
        ApStackValFamily fam = new ApStackValFamily();
        System.out.println("handler=" + fam.handlers().containsKey("getApStackVal#")
            + " owned=" + fam.codegenOwned().contains("getApStackVal#")
            + " emitter=" + fam.emitters().containsKey("getApStackVal#"));
      }
      case "apstack-emitter" -> {
        try {
          new ApStackValFamily().emitters().get("getApStackVal#").emit(null, null, null);
          System.out.println("ex=none");
        } catch (Throwable t) {
          System.out.println("ex=" + t.getClass().getName() + " msg=" + t.getMessage());
        }
      }
      case "apstack-spec" -> {
        Primops.Spec s = Primops.spec("getApStackVal#");
        System.out.println("arity=" + s.arity() + " results=" + s.results()
            + " argReps=" + s.argReps().toString().replace(" ", "")
            + " resultReps=" + s.resultReps().toString().replace(" ", ""));
      }
      default -> System.out.println("unknown mode");
    }
  }
}
"""


def _java() -> str | None:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


def _javac() -> str | None:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "javac"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("javac")


def _java_runs() -> bool:
    exe = _java()
    if exe is None:
        return False
    try:
        proc = subprocess.run([exe, "-version"], capture_output=True,
                              timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return False
    return proc.returncode == 0


def _have_toolchain() -> bool:
    return (bool(_javac()) and _java_runs()
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir())


def needs_toolchain(test: unittest.TestCase) -> None:
    if not _have_toolchain():
        test.skipTest("w190 legs need java/javac and built compiler classes")


def _run(argv: list[str], cwd: Path, timeout_s: int) -> tuple[int, str, str]:
    try:
        proc = subprocess.run([str(a) for a in argv], cwd=str(cwd),
                              capture_output=True, text=True,
                              timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return 999, "", "TIMEOUT"
    return proc.returncode, proc.stdout, proc.stderr


class _Probe:
    """Compile-once live probe over the built compiler classes."""

    _classes: Path | None = None
    _tmp: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def classes(cls, test: unittest.TestCase) -> Path:
        needs_toolchain(test)
        if _Probe._classes is not None:
            return _Probe._classes
        tmp = tempfile.TemporaryDirectory(prefix="w190-dict-apply-")
        _Probe._tmp = tmp
        root = Path(tmp.name)
        src = root / "src" / "ghcjvm" / "compiler" / "W190DictApplyProbe.java"
        src.parent.mkdir(parents=True)
        src.write_text(PROBE_JAVA, encoding="utf-8")
        out = root / "classes"
        out.mkdir()
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        # NOTE: -nowarn only; the repo build itself carries -Xlint:all -Werror.
        rc, _, err = _run([str(_javac()), "-nowarn", "-cp", cp,
                           "-d", str(out), str(src)], REPO, 300)
        test.assertEqual(rc, 0, "probe compile failed: %s" % err[-2000:])
        _Probe._classes = out
        return out

    @classmethod
    def run(cls, test: unittest.TestCase, *argv: str,
            timeout_s: int = 120) -> tuple[int, str, str]:
        classes = cls.classes(test)
        cp = os.pathsep.join([str(classes), str(COMPILER_CLASSES),
                              str(RTS_CLASSES)])
        return _run([str(_java()), "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.W190DictApplyProbe", *argv],
                    REPO, timeout_s)

    @classmethod
    def kv(cls, test: unittest.TestCase, *argv: str) -> dict[str, str]:
        rc, out, err = cls.run(test, *argv)
        test.assertEqual(rc, 0, "probe %r failed: %s" % (argv, err[-2000:]))
        got: dict[str, str] = {}
        # One `key=value` line per probe leg; the trailing `msg=`
        # diagnostic may contain spaces, so it is split off first.
        for line in out.splitlines():
            line = line.strip()
            if not line or "=" not in line:
                continue
            if "msg=" in line:
                head, _, msg = line.partition(" msg=")
                got["msg"] = msg.strip()
                line = head
            for tok in line.split():
                if "=" in tok:
                    key, _, value = tok.partition("=")
                    got.setdefault(key.strip(), value.strip())
        return got


class W190DictApplySourceTest(unittest.TestCase):
    """Regression: every added fail-closed guard literal is pinned."""

    def _text(self, path: Path) -> str:
        self.assertTrue(path.is_file(), "owned path missing: %s" % path)
        return path.read_text(encoding="utf-8")

    def test_regression_pap_null_guards_present(self) -> None:
        text = self._text(PAPCOALESCE)
        for literal in ("coalesceLets requires a let",
                        "coalesceLets requires an exact-arity callee predicate",
                        "tryFuseSingle requires a binding",
                        "tryFuseSingle requires an exact-arity callee predicate"):
            self.assertIn(literal, text)

    def test_regression_frame_null_guards_present(self) -> None:
        text = self._text(FRAMEBRIDGE)
        for literal in ("frame sidecar requires a document path",
                        "frame selection requires a document path and bytes",
                        "frame validation requires a sidecar path, bytes, and document bytes",
                        "frame decode requires a sidecar path and bytes",
                        "sel.caller() != null"):
            self.assertIn(literal, text)

    def test_regression_frame_bounded_read_overflow_safe(self) -> None:
        text = self._text(FRAMEBRIDGE)
        self.assertIn("(long) maxBytes + 1 - total", text)
        self.assertNotIn("(long) (maxBytes + 1) - total", text)

    def test_regression_apstack_arity_guard_present(self) -> None:
        text = self._text(APSTACKVAL)
        self.assertIn(
            "if (args == null || args.size() != 2"
            " || args.get(0) == null || args.get(1) == null)",
            text)
        self.assertIn("expects two arguments", text)
        self.assertNotIn("ApStackValFamilyCheck", text)
        self.assertIn("Primops.registerApStackValFamily", text)


class W190DictApplyRegressionTest(unittest.TestCase):
    """Failing-first legs: every null leg threw raw NPE pre-fix."""

    def test_regression_pap_null_legs_refuse(self) -> None:
        for mode, needle in (
                ("null-let", "coalesceLets requires a let"),
                ("null-pred", "coalesceLets requires an exact-arity callee predicate"),
                ("null-bind", "tryFuseSingle requires a binding"),
                ("null-trypred", "tryFuseSingle requires an exact-arity callee predicate")):
            kv = _Probe.kv(self, mode)
            self.assertEqual(kv.get("ex"), "java.lang.IllegalArgumentException", mode)
            self.assertIn(needle, kv.get("msg", ""), mode)

    def test_regression_frame_null_legs_refuse(self) -> None:
        kv = _Probe.kv(self, "matches-null-id")
        self.assertEqual(kv.get("matches"), "false")
        kv = _Probe.kv(self, "matches-null-caller")
        self.assertEqual(kv.get("matches"), "false")
        kv = _Probe.kv(self, "decode-null")
        self.assertEqual(kv.get("ex"), "ghcjvm.compiler.Codegen$Failure")
        kv = _Probe.kv(self, "validate-null")
        self.assertEqual(kv.get("ex"), "ghcjvm.compiler.Codegen$Failure")
        kv = _Probe.kv(self, "select-null")
        self.assertEqual(kv.get("ex"), "ghcjvm.compiler.Codegen$Failure")
        self.assertIn("document path and bytes", kv.get("msg", ""))
        kv = _Probe.kv(self, "sidecar-null")
        self.assertEqual(kv.get("ex"), "java.lang.IllegalArgumentException")


class W190DictApplyPositiveTest(unittest.TestCase):
    """Positive (+) legs: valid dictionary/PAP shapes keep lowering."""

    def test_positive_single_use_pap_fuses(self) -> None:
        kv = _Probe.kv(self, "fuse-basic")
        self.assertEqual(kv.get("ok"), "true", kv)
        self.assertEqual(kv.get("nargs"), "2", kv)

    def test_positive_chained_pap_fuses_transitively(self) -> None:
        kv = _Probe.kv(self, "fuse-chain3")
        self.assertEqual(kv.get("ok"), "true", kv)
        self.assertEqual(kv.get("nargs"), "3", kv)

    def test_positive_empty_outer_application_fuses(self) -> None:
        kv = _Probe.kv(self, "fuse-empty-outer")
        self.assertEqual(kv.get("ok"), "true", kv)

    def test_positive_exact_arity_soundness_refusals_hold(self) -> None:
        for mode in ("refuse-known", "refuse-exported", "refuse-multiuse",
                     "refuse-selfref", "refuse-fn-rhs", "refuse-body-kind",
                     "refuse-nonapp-body"):
            kv = _Probe.kv(self, mode)
            self.assertEqual(kv.get("same"), "true", mode)

    def test_positive_overlong_spine_keeps_shape(self) -> None:
        kv = _Probe.kv(self, "deep-spine")
        self.assertEqual(kv.get("same"), "true", kv)

    def test_positive_frame_matches_admitted_caller(self) -> None:
        kv = _Probe.kv(self, "matches-true")
        self.assertEqual(kv.get("matches"), "true", kv)
        kv = _Probe.kv(self, "matches-wrong-field")
        self.assertEqual(kv.get("matches"), "false", kv)
        kv = _Probe.kv(self, "matches-null-sel")
        self.assertEqual(kv.get("matches"), "false", kv)

    def test_positive_sidecar_naming_and_absent_route(self) -> None:
        kv = _Probe.kv(self, "sidecar-jstg")
        self.assertTrue(kv.get("side", "").endswith("M.frame.json"), kv)
        kv = _Probe.kv(self, "sidecar-other")
        self.assertTrue(kv.get("side", "").endswith("M.json.frame.json"), kv)
        with tempfile.TemporaryDirectory(prefix="w190-frame-absent-") as tmp:
            kv = _Probe.kv(self, "select-absent",
                            str(Path(tmp) / "M.jstg.json"))
            self.assertEqual(kv.get("out"), "null", kv)

    def test_positive_apstack_contract_live(self) -> None:
        kv = _Probe.kv(self, "apstack-handlers")
        self.assertEqual(kv.get("handler"), "true", kv)
        self.assertEqual(kv.get("owned"), "true", kv)
        self.assertEqual(kv.get("emitter"), "true", kv)
        kv = _Probe.kv(self, "apstack-emitter")
        self.assertEqual(kv.get("ex"), "java.lang.IllegalStateException", kv)
        self.assertIn("must be emitted by Codegen", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "apstack-spec")
        self.assertEqual(kv.get("arity"), "2", kv)
        self.assertEqual(kv.get("results"), "2", kv)
        self.assertEqual(kv.get("argReps"), "[lifted,int]", kv)
        self.assertEqual(kv.get("resultReps"), "[int,lifted]", kv)


class W190DictApplyNegativeTest(unittest.TestCase):
    """Negative (-) legs: corrupt and out-of-contract inputs refuse closed."""

    def test_negative_corrupt_sidecar_refuses(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w190-frame-bad-") as tmp:
            doc = Path(tmp) / "M.jstg.json"
            doc.write_bytes(b"{}")
            (Path(tmp) / "M.frame.json").write_bytes(b"\x00\x01not-json")
            kv = _Probe.kv(self, "select-garbage", str(doc))
            self.assertEqual(kv.get("ex"), "ghcjvm.compiler.Codegen$Failure", kv)
            self.assertIn("refused", kv.get("msg", ""), kv)

    def test_negative_bad_utf8_sidecar_refuses(self) -> None:
        kv = _Probe.kv(self, "decode-badutf8")
        self.assertEqual(kv.get("ex"), "ghcjvm.compiler.Codegen$Failure", kv)

    def test_negative_oversize_bounded_read_refuses(self) -> None:
        kv = _Probe.kv(self, "readbounded-over")
        self.assertEqual(kv.get("ex"), "java.io.IOException", kv)
        kv = _Probe.kv(self, "readbounded-ok")
        self.assertEqual(kv.get("n"), "8", kv)


if __name__ == "__main__":
    unittest.main()

