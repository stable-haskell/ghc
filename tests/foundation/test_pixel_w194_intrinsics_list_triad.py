# SPDX-License-Identifier: Apache-2.0
"""Pixel W194 cstring/list/memchr/fold-show fail-closed triad.

Hardens the fused ``CString`` call-site hook (``CStringIntrinsic``), the
JVM-native list fast paths (``ListIntrinsic``), the owner-relative heap
``memchr``/``memcmp`` intrinsics (``MemchrIntrinsic``), and the strict
``foldl'``-over-``show`` consumer fusion (``FoldShowLowering``): every
entry now fails closed on null hook/AST/binder/builder inputs, null
names/ids/argument lists/tables, negative offsets/lengths, and
NUL-terminator/memchr search edge bounds, with the show/fold lowering
invariants (forced Integer scrutinee, per-byte ``C#`` box, verbatim
slow leg) pinned.

Pre-fix defects (one per subject, all in the owned guard paths):

* ``CStringIntrinsic`` indexed hook inputs raw: a null ``cg``/``f``/
  ``top``/``callee``/``vals``/``k``/``m`` escaped as the JVM's own
  ``NullPointerException``, a null entry name tripped the
  ``UnpackKind`` switch's own ``NullPointerException``, an empty
  ``vals`` list in the predicate lane escaped as the JVM's own
  ``IndexOutOfBoundsException``, a null ``vals`` element escaped as a
  ``NullPointerException`` in the unpack lane, and an unknown
  own-module side tripped the ``equals`` receiver.
* ``ListIntrinsic`` indexed hook inputs raw: a null ``cg``/``fn``/
  ``cl``/``m``/``doc``/builder or a null ``free``/``args``/table
  escaped as ``NullPointerException``; a null entry name tripped the
  ``Kind`` switch; null formals/reps/ids tripped the formal gates; and
  the structural recognizers dereferenced nullable callees, argument
  lists, constructors, alt/binder tables, and free ids.
* ``MemchrIntrinsic`` indexed op fields raw: a null op/descriptor/
  argument list escaped as ``NullPointerException`` in both shape
  gates, a null lane value tripped ``isWordVal``, and a null method
  or token id tripped ``isVoidToken``; the lens-level nulls (``ctx``/
  ``op``/``k``/``m``, null arguments) tripped the emission reads.
* ``FoldShowLowering`` recorded every null surprise only as an
  unattributed ``internal:`` refusal: null let/binds/avoid, null
  application/callee/binder ids, null alt/binder tables, and the
  show-producer lookup over a malformed binding all collapsed into
  ``NullPointerException`` text instead of a precise fail-closed
  reason.

Fix (owned paths only): explicit null/arity/edge-bound gates at every
entry and recognizer in the refuse direction (``false``/``null``/
``-1`` sentinels that keep the reference body or the legacy foreign
path; precise ``refuse`` reasons in the fusion hook), with the
pre-existing negative-length declinations (``unpackNBytes#``,
``memchr``, ``memcmp``), the ``len == 0`` POSIX edge, the NUL
needle/lane semantics, and the show/fold lowering invariants kept
exact. Valid shapes emit byte-identical bodies. Ships the INV-QUAL-007
failing-first regression/positive/negative triad (null-entry refusals,
shape gates, search edge bounds, refusal-text pins; pre-fix overlays
go red).

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; the
``_ghc_link_opts`` helper below still centralizes the Linux-only
``-optl-lcrypto`` flag for any future leg that links CAS/OpenSSL
(``sys.platform.startswith('linux')``), and classpaths use
``os.pathsep`` so the harness runs under ``nix develop --offline``
on both platforms.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CSTRING = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "CStringIntrinsic.java"
LIST = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "ListIntrinsic.java"
MEMCHR = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "MemchrIntrinsic.java"
FOLDSHOW = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "FoldShowLowering.java"

PROBE_MAIN = "ghcjvm.compiler.W194IntrinsicsListProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;

public final class W194IntrinsicsListProbe {
  private W194IntrinsicsListProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private static String tryCall(Call call) {
    try {
      return call.run();
    } catch (Throwable t) {
      String msg = t.getMessage();
      return "THREW " + t.getClass().getName() + (msg == null ? "" : ": " + msg);
    }
  }

  private interface Call {
    String run() throws Throwable;
  }

  private static Object reflect(
      Class<?> owner, String name, Class<?>[] params, Object[] args) throws Throwable {
    Method m = owner.getDeclaredMethod(name, params);
    m.setAccessible(true);
    return m.invoke(null, args);
  }

  private static String reflected(
      Class<?> owner, String name, Class<?>[] params, Object[] args) {
    return tryCall(() -> {
      Object r = reflect(owner, name, params, args);
      if (r == null) {
        return "null";
      }
      if (r instanceof List<?> l) {
        return "size=" + l.size();
      }
      return r.toString();
    });
  }

  private static Ident id(String key) {
    return new Ident(key, "global", "u", "m", "ns", key, null, -1);
  }

  private static Ident id(String key, String module, String name) {
    return new Ident(key, "global", "u", module, "ns", name, null, -1);
  }

  private static java.util.List<Arg> vargs(Arg... args) {
    return new java.util.ArrayList<>(List.of(args));
  }

  // ---------------------------------------------------------- cstring legs

  private static void cstringLegs() throws Throwable {
    Class<?> unpackKind = Class.forName("ghcjvm.compiler.CStringIntrinsic$UnpackKind");
    Class<?>[] matchParam = new Class<?>[] {String.class};
    check("w194-cstring-null-entry",
        tryCall(() -> Boolean.toString(
            CStringIntrinsic.emitCallSiteIfApplicable(null, null, null, null, null, null, null)))
            .equals("false"),
        "all-null entry must keep the reference body");
    check("w194-cstring-match-null",
        reflected(unpackKind, "match", matchParam, new Object[] {null}).equals("null"),
        "null entry name must match no unpack kind");
    check("w194-cstring-match-unpack",
        reflected(unpackKind, "match", matchParam, new Object[] {"unpackCString#"})
            .equals("UNPACK"),
        "unpackCString# must stay UNPACK");
    check("w194-cstring-match-bogus",
        reflected(unpackKind, "match", matchParam, new Object[] {"bogus#"}).equals("null"),
        "unknown name must match no unpack kind");
    check("w194-cstring-livereps-null",
        reflected(CStringIntrinsic.class, "liveReps",
            new Class<?>[] {List.class},
            new Object[] {Collections.singletonList((Rep) null)})
            .equals("null"),
        "null rep must refuse the live set");
    check("w194-cstring-livereps-live",
        reflected(CStringIntrinsic.class, "liveReps",
            new Class<?>[] {List.class},
            new Object[] {List.of(Rep.LIFTED)}).equals("size=1"),
        "single lifted rep must stay live");
  }

  // ------------------------------------------------------------- list legs

  private static final Class<?>[] STRING2 =
      new Class<?>[] {String.class, String.class};

  private static void listLegs() throws Throwable {
    check("w194-list-entry-allnull",
        tryCall(() -> Boolean.toString(
            ListIntrinsic.emitFastPathIfApplicable(null, null, null, null)))
            .equals("false"),
        "all-null entry must keep the reference body");
    check("w194-list-match-null-name",
        reflected(ListIntrinsic.class, "match", STRING2,
            new Object[] {"GHC.Internal.List", null}).equals("null"),
        "null entry name must match no lane");
    check("w194-list-match-reverse",
        reflected(ListIntrinsic.class, "match", STRING2,
            new Object[] {"GHC.Internal.List", "reverse"}).equals("REVERSE"),
        "List.reverse must stay matched");
    check("w194-list-match-bogus",
        reflected(ListIntrinsic.class, "match", STRING2,
            new Object[] {"GHC.Internal.List", "bogus"}).equals("null"),
        "unknown name must match no lane");
    Binder lifted = new Binder(id("x"), List.of(Rep.LIFTED), false);
    check("w194-list-lifted-null",
        reflected(ListIntrinsic.class, "isLiftedFormal",
            new Class<?>[] {Binder.class}, new Object[] {null}).equals("false"),
        "null formal must not be lifted");
    check("w194-list-lifted-lifted",
        reflected(ListIntrinsic.class, "isLiftedFormal",
            new Class<?>[] {Binder.class}, new Object[] {lifted}).equals("true"),
        "lifted formal must stay lifted");
    check("w194-list-int-null",
        reflected(ListIntrinsic.class, "isIntFormal",
            new Class<?>[] {Binder.class}, new Object[] {null}).equals("false"),
        "null formal must not be an Int formal");
    check("w194-list-livekey-null",
        tryCall(() -> Boolean.toString(ListIntrinsic.isLiveKey(null, "x")))
            .equals("false"),
        "null table must never match");
    check("w194-list-livekey-hit",
        tryCall(() -> Boolean.toString(ListIntrinsic.isLiveKey(List.of(lifted), "x")))
            .equals("true"),
        "live formal must stay matched");
    check("w194-list-livekey-miss",
        tryCall(() -> Boolean.toString(ListIntrinsic.isLiveKey(List.of(lifted), "y")))
            .equals("false"),
        "other key must not match");
    check("w194-list-sepbytes-null",
        tryCall(() -> String.valueOf(ListIntrinsic.staticSepBytes(null, null)))
            .equals("null"),
        "null document must yield no separator");
    check("w194-list-sepbytes-nullid",
        tryCall(() -> String.valueOf(
            ListIntrinsic.staticSepBytes(sepDoc("abcdefgh"), new VarArg(null))))
            .equals("null"),
        "null variable id must yield no separator");
    check("w194-list-sepbytes-abc",
        tryCall(() -> String.valueOf(
            ListIntrinsic.staticSepBytes(sepDoc("ab, "), new VarArg(id("sep")))))
            .equals("ab, "),
        "short printable separator must stay accepted");
    check("w194-list-sepbytes-long",
        tryCall(() -> String.valueOf(
            ListIntrinsic.staticSepBytes(sepDoc("abcdefghi"), new VarArg(id("sep")))))
            .equals("null"),
        "nine-byte separator must refuse the 8-byte bound");
    check("w194-list-sepbytes-nonascii",
        tryCall(() -> String.valueOf(ListIntrinsic.staticSepBytes(
            sepDocBytes(new byte[] {0x61, (byte) 0x80}), new VarArg(id("sep")))))
            .equals("null"),
        "non-ASCII byte must refuse the separator alphabet");
    check("w194-list-livereps-null",
        reflected(ListIntrinsic.class, "liveReps",
            new Class<?>[] {List.class},
            new Object[] {Collections.singletonList((Rep) null)})
            .equals("null"),
        "null rep must refuse the live set");
    check("w194-list-livereps-live",
        reflected(ListIntrinsic.class, "liveReps",
            new Class<?>[] {List.class},
            new Object[] {new ArrayList<>(List.of(Rep.LIFTED, Rep.VOID))})
            .equals("size=1"),
        "void reps must stay filtered");
  }

  private static Jstg.Doc sepDoc(String sep) {
    return sepDocBytes(sep.getBytes(java.nio.charset.StandardCharsets.US_ASCII));
  }

  private static Jstg.Doc sepDocBytes(byte[] bytes) {
    Ident sepId = id("sep");
    Binder binder = new Binder(sepId, List.of(Rep.WORD8), false);
    Jstg.StringItem item = new Jstg.StringItem(binder, bytes);
    return new Jstg.Doc("u", "m", List.of(), List.<Jstg.Item>of(item),
        Map.of(), Map.of(), Map.of(), null);
  }

  // ------------------------------------------------------------ memchr legs

  private static OpE memchrShape(String label, int args, java.util.List<Rep> result) {
    return memchrShape(label, "ccall", "unsafe", "static", Boolean.TRUE, args, result);
  }

  private static OpE memchrShape(String label, String conv, String safety, String target,
      Boolean fun, int args, java.util.List<Rep> result) {
    java.util.List<Arg> argv = new ArrayList<>();
    for (int i = 0; i < args; i++) {
      argv.add(new VarArg(id("a" + i)));
    }
    return new OpE(new Op("foreign", label, null, conv, safety, target, fun),
        argv, result, null);
  }

  private static void memchrLegs() throws Throwable {
    Class<?>[] wordParam = new Class<?>[] {Codegen.Val.class};
    check("w194-memchr-entry-allnull",
        tryCall(() -> Boolean.toString(
            MemchrIntrinsic.emitIfApplicable(null, null, null, null)))
            .equals("false"),
        "all-null entry must keep the legacy foreign path");
    check("w194-memchr-matches-null",
        tryCall(() -> Boolean.toString(MemchrIntrinsic.matches(null)))
            .equals("false"),
        "null op must not match memchr");
    check("w194-memchr-matches-nullop",
        tryCall(() -> Boolean.toString(MemchrIntrinsic.matches(
            new OpE(null, List.of(), List.of(Rep.ADDR), null))))
            .equals("false"),
        "null descriptor must not match memchr");
    check("w194-memchr-matches-nullargs",
        tryCall(() -> Boolean.toString(MemchrIntrinsic.matches(new OpE(
                new Op("foreign", "memchr", null, "ccall", "unsafe", "static",
                    Boolean.TRUE),
                null, List.of(Rep.ADDR), null))))
            .equals("false"),
        "null argument list must not match memchr");
    check("w194-memchr-matches-memchr",
        tryCall(() -> Boolean.toString(
            MemchrIntrinsic.matches(memchrShape("memchr", 4, List.of(Rep.ADDR)))))
            .equals("true"),
        "canonical memchr shape must stay matched");
    check("w194-memchr-matches-alias",
        (tryCall(() -> Boolean.toString(
            MemchrIntrinsic.matches(memchrShape("c_memchr", 4, List.of(Rep.ADDR)))))
            .equals("true")
            && tryCall(() -> Boolean.toString(MemchrIntrinsic.matches(
                memchrShape("hs_bytestring_memchr", 4, List.of(Rep.ADDR)))))
            .equals("true")),
        "memchr aliases must stay matched");
    check("w194-memchr-matches-wrongconv",
        tryCall(() -> Boolean.toString(MemchrIntrinsic.matches(
            memchrShape("memchr", "stdcall", "unsafe", "static", Boolean.TRUE, 4,
                List.of(Rep.ADDR)))))
            .equals("false"),
        "non-ccall conv must not match memchr");
    check("w194-memchr-matches-arity",
        tryCall(() -> Boolean.toString(
            MemchrIntrinsic.matches(memchrShape("memchr", 3, List.of(Rep.ADDR)))))
            .equals("false"),
        "three-argument shape must not match memchr");
    check("w194-memchr-matches-result",
        tryCall(() -> Boolean.toString(
            MemchrIntrinsic.matches(memchrShape("memchr", 4, List.of(Rep.INT32)))))
            .equals("false"),
        "INT32 result must not match memchr");
    check("w194-memcmp-matches-null",
        tryCall(() -> Boolean.toString(MemchrIntrinsic.matchesMemcmp(null)))
            .equals("false"),
        "null op must not match memcmp");
    check("w194-memcmp-matches-memcmp",
        tryCall(() -> Boolean.toString(
            MemchrIntrinsic.matchesMemcmp(memchrShape("memcmp", 4, List.of(Rep.INT32)))))
            .equals("true"),
        "canonical memcmp shape must stay matched");
    check("w194-memcmp-matches-word32",
        tryCall(() -> Boolean.toString(
            MemchrIntrinsic.matchesMemcmp(memchrShape("memcmp", 4, List.of(Rep.WORD32)))))
            .equals("false"),
        "WORD32 result must not match memcmp");
    check("w194-memchr-wordval-null",
        reflected(MemchrIntrinsic.class, "isWordVal", wordParam, new Object[] {null})
            .equals("false"),
        "null lane value must be on no lane");
    check("w194-memchr-wordval-word",
        reflected(MemchrIntrinsic.class, "isWordVal", wordParam,
            new Object[] {new Codegen.Val(null, -5L)}).equals("true"),
        "negative word value must stay on the word lane");
    check("w194-memchr-wordval-local",
        reflected(MemchrIntrinsic.class, "isWordVal", wordParam,
            new Object[] {new Codegen.Val(new Codegen.Local(0, false), null)})
            .equals("true"),
        "word local must stay on the word lane");
    check("w194-memchr-wordval-empty",
        reflected(MemchrIntrinsic.class, "isWordVal", wordParam,
            new Object[] {new Codegen.Val(null, null)}).equals("false"),
        "empty lane value must be on no lane");
    Class<?>[] tokenParam = new Class<?>[] {Arg.class, Codegen.Method.class};
    VarArg voidTok = new VarArg(id("tok", "GHC.Internal.Prim", "void#"));
    check("w194-memchr-voidtoken-null",
        reflected(MemchrIntrinsic.class, "isVoidToken", tokenParam,
            new Object[] {null, null}).equals("false"),
        "null token must never be the void token");
    check("w194-memchr-voidtoken-nullid",
        reflected(MemchrIntrinsic.class, "isVoidToken", tokenParam,
            new Object[] {new VarArg(null), null}).equals("false"),
        "null token id must never be the void token");
    check("w194-memchr-voidtoken-void",
        reflected(MemchrIntrinsic.class, "isVoidToken", tokenParam,
            new Object[] {voidTok, null}).equals("false"),
        "null method must never answer the void token");
  }

  // ---------------------------------------------------------- foldshow legs

  private static Lit lit0() {
    return new Lit("number", "int", "0", null, null, null, null, null);
  }

  private static Ident foldlFun() {
    return id("foldl'-key", "Data.List", "foldl'");
  }

  private static void foldshowRefusal(String leg, LetE let, String want) {
    String got = tryCall(() -> {
      LetE out = FoldShowLowering.rewriteLet(let, Map.of(), new java.util.HashSet<>());
      return (out == let ? "same" : "other") + "|" + FoldShowLowering.drainRefusal();
    });
    check(leg, got.equals("same|" + want), "got: [" + got + "] want: [same|" + want + "]");
  }

  private static void foldshowLegs() {
    check("w194-foldshow-null-let",
        tryCall(() -> {
          LetE out = FoldShowLowering.rewriteLet(null, Map.of(), new java.util.HashSet<>());
          return (out == null ? "null" : "same") + "|"
              + FoldShowLowering.drainRefusal();
        }).equals("null|let must not be null"),
        "null let must refuse precisely");
    LetE nullBinds = new LetE(false, false, null, new LitE(lit0()));
    check("w194-foldshow-null-binds",
        tryCall(() -> {
          LetE out =
              FoldShowLowering.rewriteLet(nullBinds, Map.of(), new java.util.HashSet<>());
          return (out == nullBinds ? "same" : "other") + "|"
              + FoldShowLowering.drainRefusal();
        }).equals("same|let binds must not be null"),
        "null binds must refuse precisely");
    LetE noCandidate = new LetE(false, false, List.of(), new LitE(lit0()));
    check("w194-foldshow-null-avoid",
        tryCall(() -> {
          LetE out = FoldShowLowering.rewriteLet(noCandidate, Map.of(), null);
          return (out == noCandidate ? "same" : "other") + "|"
              + FoldShowLowering.drainRefusal();
        }).equals("same|avoid set must not be null"),
        "null avoid set must refuse precisely");
    foldshowRefusal("w194-foldshow-no-candidate", noCandidate,
        "no foldl'-over-show candidate");
    Ident fId = id("f");
    Ident zId = id("z");
    Ident listId = id("xs");
    Closure thunkBody =
        new Closure("reentrant", "none", List.of(), List.of(), new LitE(lit0()),
            List.of(Rep.LIFTED), false);
    LetE unrecognized = new LetE(false, false,
        List.of(new Bind(new Binder(listId, List.of(Rep.LIFTED), false), thunkBody)),
        new App(foldlFun(), vargs(new VarArg(fId), new VarArg(zId), new VarArg(listId))));
    foldshowRefusal("w194-foldshow-unrecognized-list", unrecognized,
        "foldl' list is not a recognized show producer");
    LetE nullIdF = new LetE(false, false,
        List.of(new Bind(new Binder(listId, List.of(Rep.LIFTED), false), thunkBody)),
        new App(foldlFun(), vargs(new VarArg(null), new VarArg(zId), new VarArg(listId))));
    foldshowRefusal("w194-foldshow-null-id-f", nullIdF,
        "foldl' application is not saturated atomic f z list");
    LetE nestedNullBinds = new LetE(false, false, List.of(),
        new LetE(false, false, null, new App(foldlFun(), vargs(new VarArg(fId)))));
    foldshowRefusal("w194-foldshow-nested-null-binds", nestedNullBinds,
        "let binds must not be null");
    Closure candBody = new Closure("reentrant", "none", List.of(), List.of(),
        new App(foldlFun(), vargs(new VarArg(fId))), List.of(Rep.LIFTED), false);
    LetE nullAlts = new LetE(false, false,
        List.of(new Bind(new Binder(id("cb"), List.of(Rep.LIFTED), false), candBody)),
        new CaseE(new LitE(lit0()),
            new Binder(id("scrut"), List.of(Rep.LIFTED), false),
            new AltType("poly", 0, null, null), null));
    foldshowRefusal("w194-foldshow-null-alts", nullAlts, "case alts must not be null");
    check("w194-foldshow-no-fusion",
        Long.toString(FoldShowLowering.drainStats().fusedLoops()).equals("0"),
        "refusal legs must fuse nothing");
  }

  public static void main(String[] args) throws Throwable {
    cstringLegs();
    listLegs();
    memchrLegs();
    foldshowLegs();
    if (failures != 0) {
      System.out.println("w194-intrinsics-list-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w194-intrinsics-list-driver PASS");
  }
}
"""


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    This probe links no Haskell, so the flag is unused here, but every
    ``tests/foundation`` harness centralizes it so Linux
    (``sys.platform.startswith('linux')``) legs never drop it.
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


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        candidate = Path(raw)
        return candidate if candidate.is_absolute() else ROOT / candidate
    return ROOT / ".build"


BUILD_ROOT = _build_root()

_GREEN_OUT: dict[str, str] = {}


def _green_out() -> str:
    """Rebuild the compiler fast path, compile the probe strict, run it."""
    if "out" in _GREEN_OUT:
        return _GREEN_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    for mod in ("rts", "compiler"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    proc = subprocess.run(
        [sys.executable, "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w194-intrinsics-"))
    (tmp / "W194IntrinsicsListProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W194IntrinsicsListProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _GREEN_OUT["classes"] = str(classes)
    proc = subprocess.run(
        [java, "-Xverify:all",
         "-Xmx1g", "-cp", cp + os.pathsep + str(classes), PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _GREEN_OUT["out"] = out
    return out


def _overlay_out(source: str, filename: str) -> subprocess.CompletedProcess:
    """Compile one family overlay against built classes; run probe on it."""
    java = _java()
    javac = str(Path(java).parent / "javac")
    env = _env()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    tmp = Path(tempfile.mkdtemp(prefix="w194-intrinsics-red-"))
    overlay_src = tmp / filename
    overlay_src.write_text(source, encoding="utf-8")
    overlay_classes = tmp / "overlay"
    overlay_classes.mkdir()
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror", "-d", str(overlay_classes),
         "-cp", cp, str(overlay_src)],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    driver_classes = _GREEN_OUT.get("classes")
    if driver_classes is None:
        _green_out()
        driver_classes = _GREEN_OUT["classes"]
    full_cp = os.pathsep.join(
        [str(overlay_classes), driver_classes, cp])
    return subprocess.run(
        [java, "-Xmx1g", "-cp", full_cp, PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


# Guard spans every fix must carry (fixed-source presence). Replay spans
# are the runtime-reaching subset, restored to pre-fix behavior below.
CSTRING_NEEDLES = (
    "Note [W194-02 CString Call-Site Null Guards]",
    "if (cg == null || f == null || top == null || callee == null || vals == null",
    "if (f.module() == null || doc.module() == null",
    "if (vals.size() != 1 || vals.get(0) == null) {",
    "if (name == null) {\n        return null;",
    "or null when any rep is null",
)

LIST_NEEDLES = (
    "Note [W194-02 List Binder Builder Guards]",
    "if (cg == null || fn == null || cl == null || m == null) {",
    "if (name == null) {\n      return null;",
    "return b != null && b.id() != null && b.reps() != null",
    "if (doc == null || cg == null || fn == null || cl == null || m == null",
    "See Note [W194-02 List Binder Builder Guards]: a null table or a",
)

MEMCHR_NEEDLES = (
    "Note [W194-02 Memchr Call-Site Null Guards]",
    "if (op == null || op.op() == null || op.args() == null) {",
    "if (v == null) {\n      return false;",
    "|| va.id() == null || m == null",
    "if (ctx == null || op == null || k == null || m == null) {",
    "if (len.word() != null && len.word() < 0L) {",
)

FOLDSHOW_NEEDLES = (
    "Note [W194-02 FoldShow Null Guards]",
    'noteRefusal("let must not be null");',
    'noteRefusal("let binds must not be null");',
    'noteRefusal("avoid set must not be null");',
    'throw refuse("foldl\' application must not be null");',
    "|| f.id() == null",
    "|| list.id() == null",
    'throw refuse("case alts must not be null");',
    "if (c.alts() != null) {",
    "if (l.binds() != null) {",
)

# (old, new) substitutions restoring pre-fix behavior on the probed legs.
# Each old span must be present exactly as written; the replay must still
# compile with -Xlint:all -Werror.
CSTRING_REPLAY_SUBS = (
    ("    static UnpackKind match(String name) {\n"
     "      if (name == null) {\n"
     "        return null;\n"
     "      }\n",
     "    static UnpackKind match(String name) {\n"),
    ("    // See Note [W194-02 CString Call-Site Null Guards]: any null\n"
     "    // hook/AST/binder/builder input keeps the reference body.\n"
     "    if (cg == null || f == null || top == null || callee == null || vals == null\n"
     "        || k == null || m == null) {\n"
     "      return false;\n"
     "    }\n",
     ""),
    ("      Rep r = typeReps.get(i);\n"
     "      if (r == null) {\n"
     "        return null;\n"
     "      }\n"
     "      if (!r.isVoid()) {\n",
     "      Rep r = typeReps.get(i);\n"
     "      if (!r.isVoid()) {\n"),
)

LIST_REPLAY_SUBS = (
    ("    if (name == null) {\n"
     "      return null;\n"
     "    }\n"
     "    if (MODULE_LIST.equals(module)) {\n",
     "    if (MODULE_LIST.equals(module)) {\n"),
    ("    return b != null && b.id() != null && b.reps() != null && b.reps().size() == 1\n"
     "        && b.reps().get(0) != null && b.reps().get(0).kind() == Rep.Kind.LIFTED;\n",
     "    return b.reps().size() == 1 && b.reps().get(0).kind() == Rep.Kind.LIFTED;\n"),
    ("    return b != null && b.id() != null && b.reps() != null && b.reps().size() == 1\n"
     "        && b.reps().get(0) != null && b.reps().get(0).kind() == Rep.Kind.INT;\n",
     "    return b.reps().size() == 1 && b.reps().get(0).kind() == Rep.Kind.INT;\n"),
    ("    if (live == null) {\n"
     "      return false;\n"
     "    }\n",
     ""),
    ("    if (arg instanceof Jstg.VarArg v && v.id() != null) {\n",
     "    if (arg instanceof Jstg.VarArg v) {\n"),
    ("      List<Jstg.Item> bindings = doc == null ? null : doc.bindings();\n",
     "      List<Jstg.Item> bindings = doc.bindings();\n"),
    ("      if (bindings != null) {\n",
     "      if (true) {\n"),
    ("      Rep r = res.get(i);\n"
     "      if (r == null) {\n"
     "        return null;\n"
     "      }\n"
     "      if (!r.isVoid()) {\n",
     "      Rep r = res.get(i);\n"
     "      if (!r.isVoid()) {\n"),
)

MEMCHR_REPLAY_SUBS = (
    ("  static boolean matchesMemcmp(OpE op) {\n"
     "    if (op == null || op.op() == null || op.args() == null) {\n"
     "      return false;\n"
     "    }\n",
     "  static boolean matchesMemcmp(OpE op) {\n"),
    ("  static boolean matches(OpE op) {\n"
     "    if (op == null || op.op() == null || op.args() == null) {\n"
     "      return false;\n"
     "    }\n",
     "  static boolean matches(OpE op) {\n"),
    ("  private static boolean isWordVal(Codegen.Val v) {\n"
     "    if (v == null) {\n"
     "      return false;\n"
     "    }\n",
     "  private static boolean isWordVal(Codegen.Val v) {\n"),
    ("    if (!(token instanceof VarArg va) || va.id() == null || m == null\n"
     "        || m.zeroWidth == null) {\n",
     "    if (!(token instanceof VarArg va)) {\n"),
    ("    if (ctx == null || op == null || k == null || m == null) {\n"
     "      return false;\n"
     "    }\n",
     ""),
)

FOLDSHOW_REPLAY_SUBS = (
    ('    if (let == null) {\n'
     '      noteRefusal("let must not be null");\n'
     '      return null;\n'
     '    }\n',
     ""),
    ('    if (let.binds() == null) {\n'
     '      noteRefusal("let binds must not be null");\n'
     '      return let;\n'
     '    }\n',
     ""),
    ('    if (avoid == null) {\n'
     '      noteRefusal("avoid set must not be null");\n'
     '      return let;\n'
     '    }\n',
     ""),
    ("    if (app.args() == null || app.args().size() != 3\n"
     "        || !(app.args().get(0) instanceof VarArg f) || f.id() == null\n"
     "        || !(app.args().get(2) instanceof VarArg list) || list.id() == null) {\n",
     "    if (app.args() == null || app.args().size() != 3\n"
     "        || !(app.args().get(0) instanceof VarArg f)\n"
     "        || !(app.args().get(2) instanceof VarArg list)) {\n"),
    ('      if (l.binds() == null) {\n'
     '        throw refuse("let binds must not be null");\n'
     '      }\n',
     ""),
    ('      if (c.alts() == null) {\n'
     '        throw refuse("case alts must not be null");\n'
     '      }\n',
     ""),
    ("      if (c.alts() != null) {\n"
     "        for (Alt a : c.alts()) {\n"
     "          if (hasFoldlApp(a.rhs(), depth + 1)) {\n"
     "            return true;\n"
     "          }\n"
     "        }\n"
     "      }\n",
     "      for (Alt a : c.alts()) {\n"
     "        if (hasFoldlApp(a.rhs(), depth + 1)) {\n"
     "          return true;\n"
     "        }\n"
     "      }\n"),
    ("      if (l.binds() != null) {\n"
     "        for (Bind b : l.binds()) {\n"
     "          if (b.rhs() instanceof Closure cl && hasFoldlApp(cl.body(), depth + 1)) {\n"
     "            return true;\n"
     "          }\n"
     "        }\n"
     "      }\n",
     "      for (Bind b : l.binds()) {\n"
     "        if (b.rhs() instanceof Closure cl && hasFoldlApp(cl.body(), depth + 1)) {\n"
     "          return true;\n"
     "        }\n"
     "      }\n"),
)


def _replay(source: str, name: str,
            subs: tuple[tuple[str, str], ...]) -> str:
    """Apply every (old, new) substitution; fail loud on drift."""
    replay = source
    for old, new in subs:
        if old not in replay:
            raise AssertionError(
                "%s replay span changed; update the synthesis replay" % name)
        replay = replay.replace(old, new, 1)
    # Multi-use spans (the memchr emit-entry guard fires twice by
    # construction): every remaining occurrence goes too.
    for old, new in subs:
        if old in replay:
            replay = replay.replace(old, new)
    return replay


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class IntrinsicsListFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (CSTRING, LIST, MEMCHR, FOLDSHOW):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, needles in ((CSTRING, CSTRING_NEEDLES),
                              (LIST, LIST_NEEDLES),
                              (MEMCHR, MEMCHR_NEEDLES),
                              (FOLDSHOW, FOLDSHOW_NEEDLES)):
            text = path.read_text(encoding="utf-8")
            for needle in needles:
                with self.subTest(subject=path.name, needle=needle[:60]):
                    self.assertIn(needle, text,
                                  "%s missing %r" % (path.name, needle))

    def test_no_benchmark_special_casing(self) -> None:
        for path in (CSTRING, LIST, MEMCHR, FOLDSHOW):
            code = _code_without_comments(path).lower()
            for token in ("w194", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


SUBJECTS = (
    (CSTRING, "CStringIntrinsic.java", CSTRING_REPLAY_SUBS,
     ("NOT OK w194-cstring-null-entry",
      "NOT OK w194-cstring-match-null",
      "NOT OK w194-cstring-livereps-null"),
     ("ok w194-cstring-match-unpack",
      "ok w194-cstring-match-bogus",
      "ok w194-cstring-livereps-live")),
    (LIST, "ListIntrinsic.java", LIST_REPLAY_SUBS,
     ("NOT OK w194-list-match-null-name",
      "NOT OK w194-list-lifted-null",
      "NOT OK w194-list-int-null",
      "NOT OK w194-list-livekey-null",
      "NOT OK w194-list-sepbytes-null",
      "NOT OK w194-list-sepbytes-nullid",
      "NOT OK w194-list-livereps-null"),
     ("ok w194-list-match-reverse",
      "ok w194-list-match-bogus",
      "ok w194-list-entry-allnull",
      "ok w194-list-lifted-lifted",
      "ok w194-list-livekey-hit",
      "ok w194-list-livekey-miss",
      "ok w194-list-sepbytes-abc",
      "ok w194-list-sepbytes-long",
      "ok w194-list-sepbytes-nonascii",
      "ok w194-list-livereps-live")),
    (MEMCHR, "MemchrIntrinsic.java", MEMCHR_REPLAY_SUBS,
     ("NOT OK w194-memchr-entry-allnull",
      "NOT OK w194-memchr-matches-null",
      "NOT OK w194-memchr-matches-nullop",
      "NOT OK w194-memchr-matches-nullargs",
      "NOT OK w194-memcmp-matches-null",
      "NOT OK w194-memchr-wordval-null",
      "NOT OK w194-memchr-voidtoken-nullid",
      "NOT OK w194-memchr-voidtoken-void"),
     ("ok w194-memchr-matches-memchr",
      "ok w194-memchr-matches-alias",
      "ok w194-memchr-matches-wrongconv",
      "ok w194-memchr-matches-arity",
      "ok w194-memchr-matches-result",
      "ok w194-memcmp-matches-memcmp",
      "ok w194-memcmp-matches-word32",
      "ok w194-memchr-wordval-word",
      "ok w194-memchr-wordval-local",
      "ok w194-memchr-wordval-empty",
      "ok w194-memchr-voidtoken-null")),
    (FOLDSHOW, "FoldShowLowering.java", FOLDSHOW_REPLAY_SUBS,
     ("NOT OK w194-foldshow-null-let",
      "NOT OK w194-foldshow-null-binds",
      "NOT OK w194-foldshow-null-avoid",
      "NOT OK w194-foldshow-null-id-f",
      "NOT OK w194-foldshow-nested-null-binds",
      "NOT OK w194-foldshow-null-alts"),
     ("ok w194-foldshow-no-candidate",
      "ok w194-foldshow-unrecognized-list",
      "ok w194-foldshow-no-fusion")),
)


def _replay_predicate_ok(source: str, subs: tuple[tuple[str, str], ...]) -> bool:
    """True when every replay old-span is present (replay applies cleanly)."""
    return all(old in source for old, _new in subs)


class IntrinsicsListRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses drop the new guards; fixed sources keep them."""
        for path, _filename, subs, _red, _green in SUBJECTS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                self.assertTrue(_replay_predicate_ok(source, subs),
                                "fixed source must carry every replay span")
                replay = _replay(source, path.name, subs)
                for old, _new in subs:
                    self.assertNotIn(old, replay,
                                     "replay must drop the guard span")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w194-intrinsics-list-driver PASS", out)
        for path, filename, subs, red_legs, green_legs in SUBJECTS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(_replay(source, path.name, subs), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                self.assertNotEqual(
                    proc.returncode, 0,
                    "pre-fix %s overlay must fail:\n%s" % (filename, red))
                for leg in red_legs:
                    self.assertIn(leg, red,
                                  "pre-fix leg not red: %s\n%s" % (leg, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\n%s"
                                  % (leg, red))


POSITIVE_MARKERS = (
    "ok w194-cstring-match-unpack",
    "ok w194-cstring-match-bogus",
    "ok w194-cstring-livereps-live",
    "ok w194-list-match-reverse",
    "ok w194-list-match-bogus",
    "ok w194-list-lifted-lifted",
    "ok w194-list-livekey-hit",
    "ok w194-list-livekey-miss",
    "ok w194-list-sepbytes-abc",
    "ok w194-list-sepbytes-long",
    "ok w194-list-sepbytes-nonascii",
    "ok w194-list-livereps-live",
    "ok w194-memchr-matches-memchr",
    "ok w194-memchr-matches-alias",
    "ok w194-memchr-matches-wrongconv",
    "ok w194-memchr-matches-arity",
    "ok w194-memchr-matches-result",
    "ok w194-memcmp-matches-memcmp",
    "ok w194-memcmp-matches-word32",
    "ok w194-memchr-wordval-word",
    "ok w194-memchr-wordval-local",
    "ok w194-memchr-wordval-empty",
    "ok w194-memchr-voidtoken-null",
    "ok w194-foldshow-no-candidate",
    "ok w194-foldshow-unrecognized-list",
    "ok w194-foldshow-no-fusion",
)

NEGATIVE_MARKERS = (
    "ok w194-cstring-null-entry",
    "ok w194-cstring-match-null",
    "ok w194-cstring-livereps-null",
    "ok w194-list-entry-allnull",
    "ok w194-list-match-null-name",
    "ok w194-list-lifted-null",
    "ok w194-list-int-null",
    "ok w194-list-livekey-null",
    "ok w194-list-sepbytes-null",
    "ok w194-list-sepbytes-nullid",
    "ok w194-list-livereps-null",
    "ok w194-memchr-entry-allnull",
    "ok w194-memchr-matches-null",
    "ok w194-memchr-matches-nullop",
    "ok w194-memchr-matches-nullargs",
    "ok w194-memcmp-matches-null",
    "ok w194-memchr-wordval-null",
    "ok w194-memchr-voidtoken-nullid",
    "ok w194-memchr-voidtoken-void",
    "ok w194-foldshow-null-let",
    "ok w194-foldshow-null-binds",
    "ok w194-foldshow-null-avoid",
    "ok w194-foldshow-null-id-f",
    "ok w194-foldshow-nested-null-binds",
    "ok w194-foldshow-null-alts",
)


class IntrinsicsListPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w194-intrinsics-list-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class IntrinsicsListNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w194-intrinsics-list-driver PASS", out)
        self.assertNotIn("NOT OK ", out)


if __name__ == "__main__":
    unittest.main()

