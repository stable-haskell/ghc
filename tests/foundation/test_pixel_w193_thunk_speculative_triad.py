# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w193-01 pixel
thunk/speculative slice.

Harden ``SelectorThunkLowering.java``, ``SingleEntryThunkLowering.java``,
and ``SpeculativeIsLoopLowering.java``: fail closed on null inputs and
closures, negative field/selector indices, self-loop/invalid frame
states, with strict ``-Xlint:all -Werror`` hygiene.

Defects found (reproduced live against the pre-fix classes; every
``r-`` leg below threw a raw ``NullPointerException`` or silently
accepted a corrupt shape before the fix, and refuses cleanly after):

* ``SelectorThunkLowering.match`` dereferenced ``bind``/``binder``
  (a null ``rhs`` already emptied through the ``instanceof``, kept as a
  pin) and, past that gate, the closure ``args``/``body``, the scrutinee
  callee and argument list, the target identity, the alternative list
  and alternative, binder ids and reps lanes, and every ``collectFree``
  fun/args read without a null check, so any malformed JSTG frame
  escaped as a raw ``NullPointerException`` instead of
  ``Optional.empty()``; the ``Spec`` record accepted a negative
  ``fieldRefIndex`` (which can never address a reference lane) and a
  null target.
* ``SingleEntryThunkLowering.isEligible`` dereferenced ``let``/``binds``/
  ``body``/``binder`` and ``Closure.args()`` (inside
  ``isSingleEntryThunk``) without a null check, so malformed groups
  escaped as raw ``NullPointerException`` instead of ``false``; sibling
  entries, ``rhsUses`` free/args reads, the ``pathUses`` callee/args/
  alts/binds frames, the membership scans, and ``containsSuspiciousOp``
  (null operators, alternative lists, binding groups) had the same
  hole, so one corrupt frame crashed the whole eligibility proof.
* ``SpeculativeIsLoopLowering.rewriteLet``/``fuse`` dereferenced a null
  ``let``/``ctors``/``avoid``/``binds``/``binder``/closure/args frame, so
  corrupt loop groups surfaced as ``internal: java.lang.NullPointer...``
  refusals (or escaped nulls) instead of attributed fail-closed
  refusals; the entry-body gate, mention walkers, the tail-spine
  resolver, and the update matcher had the same hole on self-loop and
  invalid frames, and the sharing-gate sweep (``countUses``) could
  undercount past a malformed node instead of refusing.

Fix (owned paths only): explicit fail-closed entry guards with
attributed refusals at every choke point (``match`` returns
``Optional.empty()``, ``isEligible`` returns ``false``,
``rewriteLet`` returns its input unchanged with a named refusal);
``Spec`` validates its invariant in a compact constructor
(``IllegalArgumentException`` on null target/negative index);
corrupt-detail walkers either skip null leaves (best-effort mention/key
sweeps, still refused downstream by the strict matchers) or veto/refuse
outright where an undercount could fuse a shared temporary. No behavior
change on valid inputs: the existing compiler checks
(``Wave22APromotedIsoAndBootCotuneCheck``,
``Wave32E33BSpeculativeAndValhallaCheck``,
``PerfSelectorSingleEntryB3Check``) stay green.

* Regression: the guard literals below are present now and absent at
  the pre-fix parent (``git show HEAD``); pre-fix the probe legs threw
  bare ``NullPointerException`` / built negative specs / recorded
  ``internal: ...`` refusals.
* Positive (``+``): valid selector shapes (first-field, word-lane
  numbering, tick-transparent bodies) still match with exact indices;
  valid single-entry shapes (single force, dead binding) stay eligible;
  non-loop groups pass through ``rewriteLet`` identical with named
  refusals and zero fused loops.
* Negative (``-``): null bindings/closures/argument lists/alternative
  lists/binder frames, negative selector indices, single-entry theft,
  arity mismatches, extra captures, double forces, heap escapes,
  continuation captures, null siblings, self-loops with wrong entry
  arity, null scopes/avoid sets, and non-variable recursive-call
  arguments all fail closed with the attributed refusal/empty/false.

Platform note: this harness compiles and runs pure-JDK probes only
(``javac``/``java`` from ``JAVA_HOME`` or ``PATH``); it compiles no
Haskell and links no OpenSSL, so the probe legs run unchanged on macOS
and Linux under ``nix develop --offline``. The ``_ghc_link_flags``
helper below carries the platform rule for any CAS/OpenSSL link step
(``-optl-lcrypto`` on Linux, nothing on macOS) and is pinned by
``test_link_flags_match_platform`` so the suite stays honest on both.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
COMPILER_SRC = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
SEL = COMPILER_SRC / "SelectorThunkLowering.java"
SINGLE = COMPILER_SRC / "SingleEntryThunkLowering.java"
SPEC = COMPILER_SRC / "SpeculativeIsLoopLowering.java"
BUILD = REPO / ".build"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"

# Guard literals introduced by the fix (regression pins).
GUARDS: tuple[str, ...] = (
    "selector Spec needs a target and a non-negative field index",
    "Fail closed on null inputs: a missing binding, binder, or closure",
    "is never a selector (previously a raw NullPointerException)",
    "Fail closed on null inputs and malformed groups",
    "veto (never eligible)",
    "saturated non-forcing count",
    "null loop group",
    "no constructor scope",
    "null avoid set",
    "loop group has no bindings",
    "update-chain binder is malformed",
    "loop frame is malformed",
    "refuse instead of undercounting",
)


def _ghc_link_flags() -> list[str]:
    """Extra GHC link flags for CAS/OpenSSL steps, by platform.

    Linux runners link ``libcrypto`` explicitly (``-optl-lcrypto``);
    macOS Nix shells provide it via the framework closure already.
    The w193-01 probe legs are pure JDK and pass these through only
    when a link step exists, so both platforms stay green.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(REPO), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the lane's marker landed (sibling-triad pattern)."""
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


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
        test.skipTest("w193 legs need java/javac and built classes")


def _run(argv: list[str], cwd: Path, timeout_s: int) -> tuple[int, str, str]:
    try:
        proc = subprocess.run([str(a) for a in argv], cwd=str(cwd),
                              capture_output=True, text=True,
                              timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return 999, "", "TIMEOUT"
    return proc.returncode, proc.stdout, proc.stderr

PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/** Live probe for the w193-01 thunk/speculative fail-closed audit (test-only). */
public final class W193ThunkSpeculativeProbe {
  private W193ThunkSpeculativeProbe() {}

  static Ident id(String k) {
    return new Ident(k, "value", null, null, "var", k, null, 0);
  }

  static Binder binder(String k, List<Rep> reps) {
    return new Binder(id(k), reps, false);
  }

  static Lit one() {
    return new Lit("number", "int", "1", null, null, null, null, null);
  }

  static Map<String, Constructor> ctors(String conKey, List<Rep> fieldReps) {
    return Map.of(conKey, new Constructor(id(conKey), id(conKey + "Ty"),
        0, fieldReps.size(), fieldReps, null));
  }

  static Closure selectorClosure(String tgt, List<Binder> binders, String proj,
      String update) {
    Expr rhs = new App(id(proj), List.of());
    Alt alt = new Alt("data", id("Pair"), null, binders, rhs);
    Expr body = new CaseE(new App(id(tgt), List.of()), null, null, List.of(alt));
    return new Closure(update, "none", List.of(id(tgt)), List.of(), body, null, false);
  }

  static void selectorLegs() {
    Map<String, Constructor> ctors2 =
        ctors("Pair", List.of(Rep.LIFTED, Rep.LIFTED));
    try {
      Optional<SelectorThunkLowering.Spec> o =
          SelectorThunkLowering.match(null, Map.of());
      System.out.println("r-selector-null-bind empty=" + o.isEmpty());
    } catch (Throwable t) {
      System.out.println("r-selector-null-bind THROW " + t.getClass().getName());
    }
    try {
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(
          new Bind(binder("sel", List.of(Rep.LIFTED)), null), ctors2);
      System.out.println("r-selector-null-rhs empty=" + o.isEmpty());
    } catch (Throwable t) {
      System.out.println("r-selector-null-rhs THROW " + t.getClass().getName());
    }
    try {
      Closure cl = new Closure("updatable", "none", List.of(id("tgt")), null,
          new LitE(one()), null, false);
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(
          new Bind(binder("sel", List.of(Rep.LIFTED)), cl), ctors2);
      System.out.println("r-selector-null-args empty=" + o.isEmpty());
    } catch (Throwable t) {
      System.out.println("r-selector-null-args THROW " + t.getClass().getName());
    }
    try {
      SelectorThunkLowering.Spec s = new SelectorThunkLowering.Spec("t", -1, null);
      System.out.println("r-selector-negative-index BUILT index=" + s.fieldRefIndex());
    } catch (Throwable t) {
      System.out.println("r-selector-negative-index THROW " + t.getClass().getName()
          + " msg=" + t.getMessage());
    }
    try {
      List<Binder> binders = List.of(
          binder("a", List.of(Rep.LIFTED)), binder("b", List.of(Rep.LIFTED)));
      Bind b = new Bind(binder("sel", List.of(Rep.LIFTED)),
          selectorClosure("tgt", binders, "a", "updatable"));
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(b, ctors2);
      System.out.println("p-selector-fst present=" + o.isPresent()
          + (o.isPresent()
              ? " index=" + o.get().fieldRefIndex() + " con=" + o.get().conKey() : ""));
    } catch (Throwable t) {
      System.out.println("p-selector-fst THROW " + t.getClass().getName());
    }
    try {
      List<Binder> binders = List.of(
          binder("a", List.of(Rep.LIFTED)),
          binder("w", List.of(Rep.WORD)),
          binder("b", List.of(Rep.LIFTED)));
      Bind b = new Bind(binder("sel", List.of(Rep.LIFTED)),
          selectorClosure("tgt", binders, "b", "updatable"));
      Map<String, Constructor> ctors3 =
          ctors("Pair", List.of(Rep.LIFTED, Rep.WORD, Rep.LIFTED));
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(b, ctors3);
      System.out.println("p-selector-word-lane present=" + o.isPresent()
          + (o.isPresent() ? " index=" + o.get().fieldRefIndex() : ""));
    } catch (Throwable t) {
      System.out.println("p-selector-word-lane THROW " + t.getClass().getName());
    }
    try {
      List<Binder> binders = List.of(
          binder("a", List.of(Rep.LIFTED)), binder("b", List.of(Rep.LIFTED)));
      Closure base = selectorClosure("tgt", binders, "b", "updatable");
      Closure ticked = new Closure(base.update(), base.ccs(), base.free(), base.args(),
          new TickE("scc", base.body()), base.typeReps(), base.deadEnd());
      Bind b = new Bind(binder("sel", List.of(Rep.LIFTED)), ticked);
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(b, ctors2);
      System.out.println("p-selector-tick present=" + o.isPresent()
          + (o.isPresent() ? " index=" + o.get().fieldRefIndex() : ""));
    } catch (Throwable t) {
      System.out.println("p-selector-tick THROW " + t.getClass().getName());
    }
    try {
      List<Binder> binders = List.of(
          binder("a", List.of(Rep.LIFTED)), binder("b", List.of(Rep.LIFTED)));
      Bind b = new Bind(binder("sel", List.of(Rep.LIFTED)),
          selectorClosure("tgt", binders, "b", "single-entry"));
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(b, ctors2);
      System.out.println("n-selector-single-entry empty=" + o.isEmpty());
    } catch (Throwable t) {
      System.out.println("n-selector-single-entry THROW " + t.getClass().getName());
    }
    try {
      List<Binder> binders = List.of(
          binder("a", List.of(Rep.LIFTED)), new Binder(id("b"), null, false));
      Bind b = new Bind(binder("sel", List.of(Rep.LIFTED)),
          selectorClosure("tgt", binders, "b", "updatable"));
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(b, ctors2);
      System.out.println("n-selector-null-reps empty=" + o.isEmpty());
    } catch (Throwable t) {
      System.out.println("n-selector-null-reps THROW " + t.getClass().getName());
    }
    try {
      List<Binder> binders = List.of(
          binder("a", List.of(Rep.LIFTED)), binder("b", List.of(Rep.LIFTED)));
      Bind b = new Bind(binder("sel", List.of(Rep.LIFTED)),
          selectorClosure("tgt", binders, "b", "updatable"));
      Map<String, Constructor> ctors3 =
          ctors("Pair", List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED));
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(b, ctors3);
      System.out.println("n-selector-arity empty=" + o.isEmpty());
    } catch (Throwable t) {
      System.out.println("n-selector-arity THROW " + t.getClass().getName());
    }
    try {
      Closure cell = new Closure("updatable", "none", List.of(), List.of(),
          new App(id("extra"), List.of()), null, false);
      Expr rhs = new LetE(false, false,
          List.of(new Bind(binder("c", List.of(Rep.LIFTED)), cell)),
          new App(id("b"), List.of()));
      Alt alt = new Alt("data", id("Pair"), null,
          List.of(binder("a", List.of(Rep.LIFTED)), binder("b", List.of(Rep.LIFTED))),
          rhs);
      Expr body = new CaseE(new App(id("tgt"), List.of()), null, null, List.of(alt));
      Closure cl = new Closure("updatable", "none", List.of(id("tgt")), List.of(),
          body, null, false);
      Bind b = new Bind(binder("sel", List.of(Rep.LIFTED)), cl);
      Optional<SelectorThunkLowering.Spec> o = SelectorThunkLowering.match(b, ctors2);
      System.out.println("n-selector-extra-capture empty=" + o.isEmpty());
    } catch (Throwable t) {
      System.out.println("n-selector-extra-capture THROW " + t.getClass().getName());
    }
  }

  static Closure singleThunk(Expr body) {
    return new Closure("single-entry", "none", List.of(), List.of(), body, null, false);
  }

  static Expr forceOnce(String x, Expr rhs) {
    return new CaseE(new App(id(x), List.of()), null, null,
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  static void singleEntryLegs() {
    Bind xb = new Bind(binder("x", List.of(Rep.LIFTED)),
        singleThunk(new App(id("k"), List.of())));
    LetE okLet = new LetE(false, false, List.of(xb), forceOnce("x", new LitE(one())));
    try {
      System.out.println("r-singleentry-null-let eligible="
          + SingleEntryThunkLowering.isEligible(null, xb));
    } catch (Throwable t) {
      System.out.println("r-singleentry-null-let THROW " + t.getClass().getName());
    }
    try {
      Bind nullBinder = new Bind(null,
          singleThunk(new App(id("k"), List.of())));
      LetE let = new LetE(false, false, List.of(nullBinder),
          forceOnce("x", new LitE(one())));
      System.out.println("r-singleentry-null-binder eligible="
          + SingleEntryThunkLowering.isEligible(let, nullBinder));
    } catch (Throwable t) {
      System.out.println("r-singleentry-null-binder THROW " + t.getClass().getName());
    }
    try {
      Closure nullArgs = new Closure("single-entry", "none", List.of(), null,
          new App(id("k"), List.of()), null, false);
      Bind nb = new Bind(binder("x", List.of(Rep.LIFTED)), nullArgs);
      LetE let = new LetE(false, false, List.of(nb), new LitE(one()));
      System.out.println("r-singleentry-null-args eligible="
          + SingleEntryThunkLowering.isEligible(let, nb));
    } catch (Throwable t) {
      System.out.println("r-singleentry-null-args THROW " + t.getClass().getName());
    }
    try {
      System.out.println("p-singleentry-eligible eligible="
          + SingleEntryThunkLowering.isEligible(okLet, xb));
    } catch (Throwable t) {
      System.out.println("p-singleentry-eligible THROW " + t.getClass().getName());
    }
    try {
      LetE dead = new LetE(false, false, List.of(xb), new LitE(one()));
      System.out.println("p-singleentry-dead eligible="
          + SingleEntryThunkLowering.isEligible(dead, xb));
    } catch (Throwable t) {
      System.out.println("p-singleentry-dead THROW " + t.getClass().getName());
    }
    try {
      Expr twice = new CaseE(new App(id("x"), List.of()), null, null, List.of(
          new Alt("default", null, null, List.of(), new App(id("x"), List.of())),
          new Alt("default", null, null, List.of(), new App(id("x"), List.of()))));
      LetE let = new LetE(false, false, List.of(xb), twice);
      System.out.println("n-singleentry-double eligible="
          + SingleEntryThunkLowering.isEligible(let, xb));
    } catch (Throwable t) {
      System.out.println("n-singleentry-double THROW " + t.getClass().getName());
    }
    try {
      Expr esc = new ConE(id("Pair"), List.of(new VarArg(id("x"))),
          List.of(List.of(Rep.LIFTED)));
      LetE let = new LetE(false, false, List.of(xb), esc);
      System.out.println("n-singleentry-escape eligible="
          + SingleEntryThunkLowering.isEligible(let, xb));
    } catch (Throwable t) {
      System.out.println("n-singleentry-escape THROW " + t.getClass().getName());
    }
    try {
      Op ctl = new Op("primop", "control0#", null, null, null, null, null);
      Bind cb = new Bind(binder("x", List.of(Rep.LIFTED)),
          singleThunk(new OpE(ctl, List.of(), List.of(Rep.INT), null)));
      LetE let = new LetE(false, false, List.of(cb), forceOnce("x", new LitE(one())));
      System.out.println("n-singleentry-control eligible="
          + SingleEntryThunkLowering.isEligible(let, cb));
    } catch (Throwable t) {
      System.out.println("n-singleentry-control THROW " + t.getClass().getName());
    }
    try {
      LetE let = new LetE(false, false,
          java.util.Arrays.asList(xb, null), forceOnce("x", new LitE(one())));
      System.out.println("n-singleentry-null-sibling eligible="
          + SingleEntryThunkLowering.isEligible(let, xb));
    } catch (Throwable t) {
      System.out.println("n-singleentry-null-sibling THROW " + t.getClass().getName());
    }
  }

  static LetE passthroughLet() {
    return new LetE(false, false, List.of(), new LitE(one()));
  }

  static LetE recGroup(Expr goBody, Expr entryBody) {
    Binder goB = binder("go", List.of(Rep.LIFTED));
    Closure goCl = new Closure("updatable", "none", List.of(),
        List.of(binder("acc", List.of(Rep.LIFTED)), binder("i", List.of(Rep.INT))),
        goBody, null, false);
    return new LetE(true, true, List.of(new Bind(goB, goCl)), entryBody);
  }

  static void specLegs() {
    try {
      LetE out = SpeculativeIsLoopLowering.rewriteLet(null, Map.of(), Set.of());
      System.out.println("r-spec-null-let out=null-" + (out == null)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("r-spec-null-let THROW " + t.getClass().getName());
    }
    try {
      LetE in = new LetE(true, true, null, new LitE(one()));
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, Map.of(), Set.of());
      System.out.println("r-spec-null-binds same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("r-spec-null-binds THROW " + t.getClass().getName());
    }
    try {
      Closure goCl = new Closure("updatable", "none", List.of(),
          List.of(binder("acc", List.of(Rep.LIFTED)), binder("i", List.of(Rep.INT))),
          new LitE(one()), null, false);
      LetE in = new LetE(true, true, List.of(new Bind(null, goCl)), new LitE(one()));
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, Map.of(), Set.of());
      System.out.println("r-spec-null-binder same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("r-spec-null-binder THROW " + t.getClass().getName());
    }
    try {
      LetE in = passthroughLet();
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, Map.of(), Set.of());
      System.out.println("p-spec-passthrough same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("p-spec-passthrough THROW " + t.getClass().getName());
    }
    try {
      Ident go = id("go");
      LetE in = recGroup(
          new App(go, List.of(new VarArg(id("acc")), new VarArg(id("i")))),
          new App(go, List.of(new VarArg(id("a0")), new VarArg(id("i0")))));
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, Map.of(), Set.of());
      System.out.println("p-spec-nonloop-attributed same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("p-spec-nonloop-attributed THROW " + t.getClass().getName());
    }
    try {
      Ident go = id("go");
      LetE in = recGroup(
          new App(go, List.of(new VarArg(id("acc")), new VarArg(id("i")))),
          new App(go, List.of(new VarArg(id("a0")))));
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, Map.of(), Set.of());
      System.out.println("n-spec-entry-arity same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("n-spec-entry-arity THROW " + t.getClass().getName());
    }
    try {
      LetE in = passthroughLet();
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, null, Set.of());
      System.out.println("n-spec-null-ctors same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("n-spec-null-ctors THROW " + t.getClass().getName());
    }
    try {
      LetE in = passthroughLet();
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, Map.of(), null);
      System.out.println("n-spec-null-avoid same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("n-spec-null-avoid THROW " + t.getClass().getName());
    }
    try {
      Ident go = id("go");
      Ident acc = id("acc");
      Ident idx = id("i");
      Alt exitDefault =
          new Alt("default", null, null, List.of(), new App(acc, List.of()));
      App tailCall = new App(go, List.of(new LitArg(one()), new LitArg(one())));
      Alt recArm = new Alt("data", id("IS"), null, List.of(), tailCall);
      Expr exit = new CaseE(new App(idx, List.of()), null, null,
          List.of(exitDefault, recArm));
      Expr forcing = new CaseE(new App(acc, List.of()), null, null,
          List.of(new Alt("default", null, null, List.of(), exit)));
      Closure goCl = new Closure("updatable", "none", List.of(),
          List.of(binder("acc", List.of(Rep.LIFTED)), binder("i", List.of(Rep.INT))),
          forcing, null, false);
      LetE in = new LetE(true, true,
          List.of(new Bind(binder("go", List.of(Rep.LIFTED)), goCl)),
          new App(go, List.of(new VarArg(id("a0")), new VarArg(id("i0")))));
      LetE out = SpeculativeIsLoopLowering.rewriteLet(in, Map.of(), Set.of());
      System.out.println("n-spec-rec-args same=" + (out == in)
          + " msg=" + SpeculativeIsLoopLowering.drainRefusal());
    } catch (Throwable t) {
      System.out.println("n-spec-rec-args THROW " + t.getClass().getName());
    }
  }

  public static void main(String[] args) {
    SpeculativeIsLoopLowering.drainStats();
    SpeculativeIsLoopLowering.drainRefusal();
    selectorLegs();
    singleEntryLegs();
    specLegs();
    System.out.println("final fused=" + SpeculativeIsLoopLowering.drainStats().fusedLoops());
  }
}
"""

class _Probe:
    """Compile-once live probe over the built compiler+RTS classes."""

    _classes: Path | None = None
    _tmp: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def classes(cls, test: unittest.TestCase) -> Path:
        needs_toolchain(test)
        if _Probe._classes is not None:
            return _Probe._classes
        tmp = tempfile.TemporaryDirectory(prefix="w193-thunk-speculative-")
        _Probe._tmp = tmp
        root = Path(tmp.name)
        src = root / "src" / "ghcjvm" / "compiler" / "W193ThunkSpeculativeProbe.java"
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
            timeout_s: int = 300) -> tuple[int, str, str]:
        classes = cls.classes(test)
        cp = os.pathsep.join([str(classes), str(COMPILER_CLASSES),
                              str(RTS_CLASSES)])
        return _run([str(_java()), "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.W193ThunkSpeculativeProbe", *argv],
                    REPO, timeout_s)

    @classmethod
    def kv(cls, test: unittest.TestCase, *argv: str,
           timeout_s: int = 300) -> dict[str, str]:
        rc, out, err = cls.run(test, *argv, timeout_s=timeout_s)
        test.assertEqual(rc, 0, "probe %r failed: %s" % (argv, err[-2000:]))
        got: dict[str, str] = {}
        # One `tag key=value ...` line per probe leg; the trailing `msg=`
        # diagnostic may contain spaces, so it is split off first.
        for line in out.splitlines():
            line = line.strip()
            if not line or "=" not in line:
                continue
            if "msg=" in line:
                head, _, msg = line.partition(" msg=")
                got[line.split(" ", 1)[0] + ".msg"] = msg.strip()
                line = head
            tag, _, rest = line.partition(" ")
            if tag and rest:
                if rest.startswith("THROW"):
                    got[tag + ".THROW"] = rest
                for tok in rest.split():
                    if "=" in tok:
                        key, _, value = tok.partition("=")
                        got[tag + "." + key.strip()] = value.strip()
        return got


class W193SourceTest(unittest.TestCase):
    """Regression source pins: every added guard literal is present."""

    def _text(self, path: Path) -> str:
        return path.read_text(encoding="utf-8")

    def test_guard_literals_present(self) -> None:
        texts = {p: self._text(p) for p in (SEL, SINGLE, SPEC)}
        for literal in GUARDS:
            self.assertTrue(any(literal in t for t in texts.values()),
                            "missing guard: " + literal)

    # Per-file introducing markers plus the literals each file must gain.
    _FILE_MARKERS: tuple[tuple[Path, str, tuple[str, ...]], ...] = (
        (SEL, "selector Spec needs a target and a non-negative field index", (
            "selector Spec needs a target and a non-negative field index",
            "Fail closed on null inputs: a missing binding, binder, or closure",
            "is never a selector (previously a raw NullPointerException)")),
        (SINGLE, "Fail closed on null inputs and malformed groups", (
            "Fail closed on null inputs and malformed groups",
            "veto (never eligible)",
            "saturated non-forcing count")),
        (SPEC, "null loop group", (
            "null loop group",
            "no constructor scope",
            "null avoid set",
            "loop group has no bindings",
            "update-chain binder is malformed",
            "loop frame is malformed")),
    )

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: none of the guard shapes existed pre-fix."""
        for path, marker, literals in self._FILE_MARKERS:
            rel = str(path.relative_to(REPO))
            parent = _fix_parent(marker, rel)
            old = _show(parent, rel)
            for literal in literals:
                self.assertNotIn(literal, old,
                                 "guard predates the fix: %s" % literal)

    def test_no_raw_npe_seams(self) -> None:
        for path in (SEL, SINGLE, SPEC):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("catch (NullPointerException", text,
                             "exception-driven control flow in " + path.name)
            self.assertNotIn(".printStackTrace()", text,
                             "stack-trace leak in " + path.name)


class W193RegressionTest(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_null_inputs_refuse_empty(self) -> None:
        out = _Probe.kv(self)
        for tag in ("r-selector-null-bind",
                    "r-selector-null-rhs",
                    "r-selector-null-args"):
            self.assertIn(tag + ".empty", out, "probe missing " + tag)
            self.assertNotIn(tag + ".THROW", out,
                             "raw JVM failure for " + tag + ": "
                             + str(out.get(tag + ".THROW")))
            self.assertEqual(out[tag + ".empty"], "true",
                             "null input admitted for " + tag)

    def test_negative_index_throws_attributed(self) -> None:
        out = _Probe.kv(self)
        self.assertIn("r-selector-negative-index.THROW", out)
        line = out["r-selector-negative-index.THROW"]
        self.assertIn("IllegalArgumentException", line, line)
        self.assertIn("r-selector-negative-index.msg", out)
        self.assertIn("non-negative field index",
                      out["r-selector-negative-index.msg"])

    def test_singleentry_null_shapes_ineligible(self) -> None:
        out = _Probe.kv(self)
        for tag in ("r-singleentry-null-let",
                    "r-singleentry-null-binder",
                    "r-singleentry-null-args"):
            self.assertIn(tag + ".eligible", out, "probe missing " + tag)
            self.assertEqual(out[tag + ".eligible"], "false",
                             "null shape eligible for " + tag)

    def test_spec_null_groups_refuse_attributed(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("r-spec-null-let.out"), "null-true",
                         "null loop group did not return null: %s" % out)
        for tag, fault in (
                ("r-spec-null-let", "null loop group"),
                ("r-spec-null-binds", "loop group has no bindings"),
                ("r-spec-null-binder", "loop member is not a closure")):
            self.assertIn(tag + ".msg", out, "probe missing " + tag)
            self.assertIn(fault, out[tag + ".msg"],
                          "wrong attribution for " + tag + ": "
                          + out[tag + ".msg"])
            self.assertNotIn("internal:", out[tag + ".msg"],
                             "raw internal refusal for " + tag)


class W193PositiveTest(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_selector_first_field_matches(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("p-selector-fst.present"), "true",
                         "valid selector refused: %s" % out)
        self.assertEqual(out.get("p-selector-fst.index"), "0")
        self.assertEqual(out.get("p-selector-fst.con"), "Pair")

    def test_selector_word_lane_numbering(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("p-selector-word-lane.present"), "true",
                         "word-lane selector refused: %s" % out)
        self.assertEqual(out.get("p-selector-word-lane.index"), "1")

    def test_selector_tick_transparent(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("p-selector-tick.present"), "true",
                         "tick-transparent selector refused: %s" % out)
        self.assertEqual(out.get("p-selector-tick.index"), "1")

    def test_singleentry_eligible_shapes(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("p-singleentry-eligible.eligible"), "true",
                         "valid single-entry refused: %s" % out)
        self.assertEqual(out.get("p-singleentry-dead.eligible"), "true",
                         "dead binding refused: %s" % out)

    def test_spec_passthrough_identical(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("p-spec-passthrough.same"), "true",
                         "passthrough rebuilt the input: %s" % out)
        self.assertIn("not a single-binding no-escape recursive group",
                      out.get("p-spec-passthrough.msg", ""),
                      "wrong passthrough refusal: %s" % out)

    def test_spec_nonloop_attributed(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("p-spec-nonloop-attributed.same"), "true",
                         "non-loop group rebuilt: %s" % out)
        self.assertIn("loop body is not a forcing case on the accumulator",
                      out.get("p-spec-nonloop-attributed.msg", ""),
                      "wrong non-loop refusal: %s" % out)

    def test_no_fused_loops(self) -> None:
        out = _Probe.kv(self)
        self.assertEqual(out.get("final.fused"), "0",
                         "a refusal leg fused a loop: %s" % out)


class W193NegativeTest(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_selector_malformed_empty(self) -> None:
        out = _Probe.kv(self)
        for tag in ("n-selector-single-entry",
                    "n-selector-null-reps",
                    "n-selector-arity",
                    "n-selector-extra-capture"):
            self.assertIn(tag + ".empty", out, "probe missing " + tag)
            self.assertEqual(out[tag + ".empty"], "true",
                             "malformed selector admitted for " + tag)

    def test_singleentry_malformed_ineligible(self) -> None:
        out = _Probe.kv(self)
        for tag in ("n-singleentry-double",
                    "n-singleentry-escape",
                    "n-singleentry-control",
                    "n-singleentry-null-sibling"):
            self.assertIn(tag + ".eligible", out, "probe missing " + tag)
            self.assertEqual(out[tag + ".eligible"], "false",
                             "malformed single-entry admitted for " + tag)

    def test_spec_selfloop_and_frames_refuse(self) -> None:
        out = _Probe.kv(self)
        for tag, fault in (
                ("n-spec-entry-arity",
                 "let body is not a direct two-argument loop call"),
                ("n-spec-null-ctors", "no constructor scope"),
                ("n-spec-null-avoid", "null avoid set"),
                ("n-spec-rec-args",
                 "recursive call arguments are not variables")):
            self.assertIn(tag + ".same", out, "probe missing " + tag)
            self.assertEqual(out[tag + ".same"], "true",
                             "refusal rebuilt the input for " + tag)
            self.assertIn(tag + ".msg", out, "probe missing refusal " + tag)
            self.assertIn(fault, out[tag + ".msg"],
                          "wrong attribution for " + tag + ": "
                          + out[tag + ".msg"])

    def test_link_flags_match_platform(self) -> None:
        flags = _ghc_link_flags()
        if sys.platform.startswith("linux"):
            self.assertEqual(flags, ["-optl-lcrypto"],
                             "Linux CAS/OpenSSL link must carry -optl-lcrypto")
        else:
            self.assertEqual(flags, [],
                             "macOS carries no extra link flag")


if __name__ == "__main__":
    unittest.main()
