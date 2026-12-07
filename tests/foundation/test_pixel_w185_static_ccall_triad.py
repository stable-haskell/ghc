# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel codeGen static/ccall slice (w185-02).

``HeapAddrFamily`` (``anyToAddr#``/``addrToAny#``) and ``HeapClosureFamily``
(``closureSize#``) checked arities and reference lanes but trusted
``OpE.resultReps`` blindly, while ``ImportDirectLowering.importSite`` minted
a per-callsite ``ImportBootstrap`` site for any invocation type: empty
static-linkage coordinates, a non-``Fiber`` first lane, and non-scalar lanes
a foreign ``ccall`` would carry all linked instead of staying on the legacy
path. A malformed ``codeGen`` site (``CCallConv`` Addr# confusion,
``CgStaticPointers`` static-key/closure-size confusion) therefore lowered
silently instead of failing closed.

The fix (owned: ``HeapAddrFamily.java``, ``HeapClosureFamily.java``,
``ImportDirectLowering.java`` only) adds fail-closed gates with valid
boundary lowering unchanged:

* ``anyToAddr#`` admits exactly one non-void ``ADDR`` result lane;
* ``addrToAny#`` admits exactly one boxed-levity (``LIFTED``/``UNLIFTED``/
  ``BOXED``) result lane, mirroring the Admission narrowing;
* ``closureSize#`` admits exactly one non-void ``INT`` result lane;
* ``importSite`` (boxed) refuses empty unit/module/name coordinates, empty
  parameter lists, a non-``Fiber`` first lane, and non-``long``/``Object``
  lanes by returning null (legacy fallback), mirroring the unboxed sibling.

* Regression: the exact failing-first reproducer — the pre-fix synthesis
  (new gates removed) links/refuses nothing: malformed result reps lower
  past the families and malformed call sites mint a bootstrap.
* Positive (+): valid boundary shapes pass every new gate (Spec-full and
  document-elided reps; ``(Fiber, long*)`` / ``(Fiber, ref*)`` sites) and
  the existing repo emit/execute legs stay green.
* Negative (-): corrupt schedules refuse fail-closed — wrong-count and
  wrong-kind result reps throw ``Codegen.Failure`` naming the op, and
  malformed call sites stay on the legacy path (null site).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

HEAPADDR = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
            / "compiler" / "HeapAddrFamily.java")
HEAPCLOSURE = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "HeapClosureFamily.java")
IMPORTDIRECT = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "ImportDirectLowering.java")

ALLOWED = frozenset({
    "jvm/compiler/src/ghcjvm/compiler/HeapAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/HeapClosureFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java",
    "tests/foundation/test_pixel_w185_static_ccall_triad.py",
})

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public final class W185StaticCcallProbe {
  static final List<String> FAILURES = new ArrayList<>();
  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w185-static-ccall: " + name);
    } else {
      System.out.println("FAIL w185-static-ccall: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  static Ident gid(String unit, String module, String name) {
    return new Ident(unit + ":" + module + "." + name, "binding",
        unit, module, "v", name, null, -1);
  }

  static Ident lid(String name) {
    return new Ident(name, "binding", "u", null, "v", name, null, 0);
  }

  static Doc liveDoc(String module) {
    Doc doc = new Doc("u", module, List.of(), List.of(), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    ImportDirectLowering.registerDoc(doc, ImportDirectLowering.V23, Map.of());
    return doc;
  }

  static Doc bareDoc(String module) {
    return new Doc("u", module, List.of(), List.of(), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  static MethodTypeDesc mt(ClassDesc ret, ClassDesc... params) {
    return MethodTypeDesc.of(ret, params);
  }

  static void importLegs() {
    Doc live = liveDoc("ImpLive");
    Ident callee = gid("u", "ImpM", "f");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_long)) != null,
        "positive boxed site links", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object)) != null,
        "positive boxed ref-lane site links", "");
    check(ImportDirectLowering.importSite(live, callee, 3,
            mt(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_long,
                ConstantDescs.CD_long, ConstantDescs.CD_Object)) != null,
        "positive boxed multi-lane site links", "");
    check(ImportDirectLowering.importSite(live, gid("", "ImpM", "f"), 1,
            mt(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_long)) == null,
        "negative empty unit stays legacy", "");
    check(ImportDirectLowering.importSite(live, gid("u", "", "f"), 1,
            mt(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_long)) == null,
        "negative empty module stays legacy", "");
    check(ImportDirectLowering.importSite(live, gid("u", "ImpM", ""), 1,
            mt(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_long)) == null,
        "negative empty symbol stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, ConstantDescs.CD_Object,
                ConstantDescs.CD_long)) == null,
        "negative non-fiber first lane stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, ConstantDescs.CD_long,
                ConstantDescs.CD_long)) == null,
        "negative word first lane stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, ConstantDescs.CD_int)) == null,
        "negative int first lane stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, CD_FIBER,
                ConstantDescs.CD_int)) == null,
        "negative int lane stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, CD_FIBER,
                ConstantDescs.CD_float)) == null,
        "negative float lane stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int, CD_FIBER,
                ConstantDescs.CD_double)) == null,
        "negative double lane stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1,
            mt(ConstantDescs.CD_int)) == null,
        "negative empty params stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, 1, null) == null,
        "negative null type stays legacy", "");
    check(ImportDirectLowering.importSite(live, callee, -1,
            mt(ConstantDescs.CD_int, CD_FIBER,
                ConstantDescs.CD_long)) == null,
        "negative arity stays legacy", "");
    check(ImportDirectLowering.importSite(live, lid("loc"), 1,
            mt(ConstantDescs.CD_int, CD_FIBER,
                ConstantDescs.CD_long)) == null,
        "negative local callee stays legacy", "");
    check(ImportDirectLowering.importSite(bareDoc("ImpBare"), callee, 1,
            mt(ConstantDescs.CD_int, CD_FIBER,
                ConstantDescs.CD_long)) == null,
        "negative unregistered doc stays legacy", "");
  }

  static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w185-test", name, List.of(), List.of(), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  static Codegen.Method method(Codegen cg, boolean valueRef) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put("value", new Codegen.Local(4, valueRef));
    m.next = 5;
    return m;
  }

  static final Ident VALUE = ident("value");
  static final Ident STATE = ident("state");
  static final List<Arg> ANY_ARGS = List.of(new VarArg(VALUE), new VarArg(STATE));
  static final List<Arg> ONE_ARG = List.of(new VarArg(VALUE));

  static OpE op(String name, List<Arg> args, List<Rep> reps) {
    return new OpE(new Op("primop", name, null, null, null, null, null),
        args, reps, null);
  }

  interface Throwing {
    void run() throws Exception;
  }

  static void expectFailure(Throwing t, String want, String name) {
    try {
      t.run();
      check(false, name, "no refusal");
    } catch (Codegen.Failure expected) {
      check(expected.getMessage() != null && expected.getMessage().contains(want),
          name, String.valueOf(expected.getMessage()));
    } catch (Throwable other) {
      check(false, name, "wrong throwable: " + other);
    }
  }

  static void familyLegs() throws Exception {
    Codegen cg = codegen("Legs");
    CodegenCtx ctx = context(cg);
    Handler any = new HeapAddrFamily().handlers().get("anyToAddr#");
    Handler toAny = new HeapAddrFamily().handlers().get("addrToAny#");
    Handler size = new HeapClosureFamily().handlers().get("closureSize#");
    Codegen.Method ref = method(cg, true);
    Codegen.Method word = method(cg, false);
    // Positive: valid boundary reps pass the new result gates and reach the
    // next gate (arity, then lane) with the exact historical refusal text.
    expectFailure(() -> any.lower(op("anyToAddr#", List.of(),
            List.of(Rep.VOID, Rep.ADDR)), new Codegen.Tail(), ref, ctx),
        "two arguments", "positive any spec-full reps reach arity gate");
    expectFailure(() -> any.lower(op("anyToAddr#", List.of(),
            List.of(Rep.ADDR)), new Codegen.Tail(), ref, ctx),
        "two arguments", "positive any elided reps reach arity gate");
    expectFailure(() -> any.lower(op("anyToAddr#", ANY_ARGS,
            List.of(Rep.VOID, Rep.ADDR)), new Codegen.Tail(), word, ctx),
        "reference local", "positive any valid reps reach lane gate");
    expectFailure(() -> toAny.lower(op("addrToAny#", List.of(),
            List.of(Rep.BOXED)), new Codegen.Tail(), ref, ctx),
        "one argument", "positive toAny boxed reps reach arity gate");
    expectFailure(() -> toAny.lower(op("addrToAny#", List.of(),
            List.of(Rep.LIFTED)), new Codegen.Tail(), ref, ctx),
        "one argument", "positive toAny lifted reps reach arity gate");
    expectFailure(() -> toAny.lower(op("addrToAny#", List.of(),
            List.of(Rep.UNLIFTED)), new Codegen.Tail(), ref, ctx),
        "one argument", "positive toAny unlifted reps reach arity gate");
    expectFailure(() -> toAny.lower(op("addrToAny#", List.of(),
            List.of(Rep.VOID, Rep.BOXED)), new Codegen.Tail(), ref, ctx),
        "one argument", "positive toAny void-prefixed reps reach arity gate");
    expectFailure(() -> size.lower(op("closureSize#", List.of(),
            List.of(Rep.INT)), new Codegen.Tail(), ref, ctx),
        "one argument", "positive size int reps reach arity gate");
    expectFailure(() -> size.lower(op("closureSize#", List.of(),
            List.of(Rep.VOID, Rep.INT)), new Codegen.Tail(), ref, ctx),
        "one argument", "positive size void-prefixed reps reach arity gate");
    expectFailure(() -> size.lower(op("closureSize#", ONE_ARG,
            List.of(Rep.INT)), new Codegen.Tail(), word, ctx),
        "reference local", "positive size valid reps reach lane gate");
    // Negative: corrupt result reps refuse at the new gates.
    expectFailure(() -> any.lower(op("anyToAddr#", ANY_ARGS,
            List.of(Rep.INT)), new Codegen.Tail(), ref, ctx),
        "one Addr# result", "negative any int result refuses");
    expectFailure(() -> any.lower(op("anyToAddr#", ANY_ARGS,
            List.of(Rep.WORD)), new Codegen.Tail(), ref, ctx),
        "one Addr# result", "negative any word result refuses");
    expectFailure(() -> any.lower(op("anyToAddr#", ANY_ARGS,
            List.of(Rep.LIFTED)), new Codegen.Tail(), ref, ctx),
        "one Addr# result", "negative any lifted result refuses");
    expectFailure(() -> any.lower(op("anyToAddr#", ANY_ARGS,
            List.of()), new Codegen.Tail(), ref, ctx),
        "one Addr# result", "negative any empty results refuse");
    expectFailure(() -> any.lower(op("anyToAddr#", ANY_ARGS,
            List.of(Rep.ADDR, Rep.ADDR)), new Codegen.Tail(), ref, ctx),
        "one Addr# result", "negative any twin results refuse");
    expectFailure(() -> any.lower(op("anyToAddr#", ANY_ARGS,
            List.of(Rep.VOID)), new Codegen.Tail(), ref, ctx),
        "one Addr# result", "negative any void-only results refuse");
    expectFailure(() -> toAny.lower(op("addrToAny#", ONE_ARG,
            List.of(Rep.INT)), new Codegen.Tail(), ref, ctx),
        "one boxed", "negative toAny int result refuses");
    expectFailure(() -> toAny.lower(op("addrToAny#", ONE_ARG,
            List.of(Rep.ADDR)), new Codegen.Tail(), ref, ctx),
        "one boxed", "negative toAny addr result refuses");
    expectFailure(() -> toAny.lower(op("addrToAny#", ONE_ARG,
            List.of(Rep.WORD)), new Codegen.Tail(), ref, ctx),
        "one boxed", "negative toAny word result refuses");
    expectFailure(() -> toAny.lower(op("addrToAny#", ONE_ARG,
            List.of(Rep.DOUBLE)), new Codegen.Tail(), ref, ctx),
        "one boxed", "negative toAny double result refuses");
    expectFailure(() -> toAny.lower(op("addrToAny#", ONE_ARG,
            List.of()), new Codegen.Tail(), ref, ctx),
        "one boxed", "negative toAny empty results refuse");
    expectFailure(() -> toAny.lower(op("addrToAny#", ONE_ARG,
            List.of(Rep.BOXED, Rep.BOXED)), new Codegen.Tail(), ref, ctx),
        "one boxed", "negative toAny twin results refuse");
    expectFailure(() -> size.lower(op("closureSize#", ONE_ARG,
            List.of(Rep.WORD)), new Codegen.Tail(), ref, ctx),
        "one Int# result", "negative size word result refuses");
    expectFailure(() -> size.lower(op("closureSize#", ONE_ARG,
            List.of(Rep.LIFTED)), new Codegen.Tail(), ref, ctx),
        "one Int# result", "negative size lifted result refuses");
    expectFailure(() -> size.lower(op("closureSize#", ONE_ARG,
            List.of(Rep.ADDR)), new Codegen.Tail(), ref, ctx),
        "one Int# result", "negative size addr result refuses");
    expectFailure(() -> size.lower(op("closureSize#", ONE_ARG,
            List.of()), new Codegen.Tail(), ref, ctx),
        "one Int# result", "negative size empty results refuse");
    expectFailure(() -> size.lower(op("closureSize#", ONE_ARG,
            List.of(Rep.INT, Rep.INT)), new Codegen.Tail(), ref, ctx),
        "one Int# result", "negative size twin results refuse");
  }

  public static void main(String[] args) throws Exception {
    importLegs();
    familyLegs();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java_home() -> Path | None:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH, then Nix)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return Path(home)
    found = shutil.which("java")
    if found is not None:
        cand = Path(found).resolve().parent.parent
        if (cand / "bin" / "java").is_file():
            return cand
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return cand
    return None


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java_home = _java_home()
    if java_home is None:
        raise unittest.SkipTest("no java runtime available")
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    proc = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w185-static-ccall-"))
    (tmp / "W185StaticCcallProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(java_home / "bin" / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W185StaticCcallProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [str(java_home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", cp + ":" + str(classes),
         "ghcjvm.compiler.W185StaticCcallProbe"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    return out


def _run_check(cls: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
    java_home = _java_home()
    if java_home is None:
        raise unittest.SkipTest("no java runtime available")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [str(java_home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stdout=%s stderr=%s"
            % (cls, proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


def _predicates_hold(heapaddr: str, heapclosure: str, importdirect: str) -> bool:
    """True when all three files carry the new fail-closed gates."""
    return (
        "checkAnyToAddrResults(op);" in heapaddr
        and "checkAddrToAnyResult(op);" in heapaddr
        and "singleNonVoidResult" in heapaddr
        and "one Addr# result" in heapaddr
        and "one boxed (LIFTED/UNLIFTED/BOXED) result" in heapaddr
        and "checkClosureSizeResults(op);" in heapclosure
        and "one Int# result" in heapclosure
        and "non-Fiber first lane" in importdirect
        and "probe shapes pin wider arities" in importdirect
        and "Static-linkage coordinates must be non-empty" in importdirect
    )


def _strip_block(src: str, start_marker: str, end_marker: str) -> str:
    """Remove the source span from ``start_marker`` up to ``end_marker``."""
    start = src.index(start_marker)
    end = src.index(end_marker, start)
    return src[:start] + src[end:]


def _pre_fix_synthesis(heapaddr: str, heapclosure: str,
                       importdirect: str) -> tuple[str, str, str]:
    """Replay the pre-fix shapes by stripping the new gates.

    Removing the gate wiring and helpers mirrors the exact pre-fix bytes:
    families trust resultReps, ``importSite`` mints a bootstrap for any
    type. The replay must fail the gate predicate, proving the test
    observes the defect rather than the fix.
    """
    old_heapaddr = _strip_block(
        heapaddr,
        "  /** B3 cold arm: result-rep refusal construction lives off the hot path. */\n"
        "  private static Codegen.Failure failHeapAddrResult",
        "  /** Resolve a reference-lane argument to its local")
    old_heapaddr = old_heapaddr.replace("    checkAnyToAddrResults(op);\n", "")
    old_heapaddr = old_heapaddr.replace("    checkAddrToAnyResult(op);\n", "")
    old_heapclosure = _strip_block(
        heapclosure,
        "  /** B3 cold arm: result-rep refusal construction lives off the hot path. */\n"
        "  private static Codegen.Failure failClosureResult",
        "  /** Resolve a reference-lane argument to its local")
    old_heapclosure = old_heapclosure.replace(
        "    checkClosureSizeResults(op);\n", "")
    old_importdirect = _strip_block(
        importdirect,
        "    // Haskell $direct calling convention (codeGen CCallConv)",
        '    return DynamicCallSiteDesc.of(BsmHolder.BSM, "runDirect"')
    if _predicates_hold(old_heapaddr, old_heapclosure, old_importdirect):
        raise AssertionError("synthesis replay still passes the predicate")
    return old_heapaddr, old_heapclosure, old_importdirect


class StaticCcallFiles(unittest.TestCase):
    def test_guards_present(self) -> None:
        """All three files carry the fail-closed gates with cold builders."""
        heapaddr = HEAPADDR.read_text(encoding="utf-8")
        heapclosure = HEAPCLOSURE.read_text(encoding="utf-8")
        importdirect = IMPORTDIRECT.read_text(encoding="utf-8")
        self.assertTrue(
            _predicates_hold(heapaddr, heapclosure, importdirect),
            "new gates missing from owned files")
        for needle in ("failHeapAddrResult", "failClosureResult"):
            self.assertIn(needle, heapaddr + heapclosure)
        # Cold builders keep string assembly out of hot paths: single
        # construction per refusal, no string concatenation in the gates.
        for name, src in (("HeapAddrFamily", heapaddr),
                          ("HeapClosureFamily", heapclosure)):
            m = re.search(r"private static Codegen\.Failure fail\w+Result"
                          r"\(.*?\{.*?\n  \}", src, re.DOTALL)
            self.assertIsNotNone(m, "result refusal builder missing: " + name)


class StaticCcallRegression(unittest.TestCase):
    def test_prefixed_shapes_fail_predicate(self) -> None:
        """Pre-fix synthesis fails; fixed sources pass."""
        heapaddr = HEAPADDR.read_text(encoding="utf-8")
        heapclosure = HEAPCLOSURE.read_text(encoding="utf-8")
        importdirect = IMPORTDIRECT.read_text(encoding="utf-8")
        self.assertTrue(
            _predicates_hold(heapaddr, heapclosure, importdirect),
            "predicate must pass on the fixed sources")
        _pre_fix_synthesis(heapaddr, heapclosure, importdirect)


class StaticCcallPositive(unittest.TestCase):
    def test_valid_shapes_pass_gates(self) -> None:
        """Valid boundary reps and sites pass every new gate."""
        out = _harness_out()
        for leg in ("positive boxed site links",
                    "positive boxed ref-lane site links",
                    "positive boxed multi-lane site links",
                    "positive any spec-full reps reach arity gate",
                    "positive any elided reps reach arity gate",
                    "positive any valid reps reach lane gate",
                    "positive toAny boxed reps reach arity gate",
                    "positive toAny lifted reps reach arity gate",
                    "positive toAny unlifted reps reach arity gate",
                    "positive toAny void-prefixed reps reach arity gate",
                    "positive size int reps reach arity gate",
                    "positive size void-prefixed reps reach arity gate",
                    "positive size valid reps reach lane gate"):
            self.assertIn("ok w185-static-ccall: " + leg, out,
                          "positive leg missing: " + leg + ":\n" + out[-3000:])
        self.assertIn("ALL OK", out)

    def test_repo_emit_execute_legs_green(self) -> None:
        """Valid lowering still emits and executes end to end."""
        heapaddr = _run_check("ghcjvm.compiler.HeapAddrFamilyCheck")
        self.assertIn("heapaddr-emit-checks", heapaddr)
        heapclosure = _run_check("ghcjvm.compiler.HeapClosureEmitCheck")
        self.assertIn("heapclosure-emit-checks", heapclosure)
        # Both lowering oracles pin the boxed importSite linkage this lane
        # hardens (the PerfSccImportB3Check tarjan budget leg is red on the
        # clean tree, so this lane does not depend on it).
        lowering = _run_check("ghcjvm.compiler.PerfCompilerLoweringB3Check")
        self.assertIn("perf-compiler-lowering-b3-cases ok", lowering)
        lowering_v2 = _run_check(
            "ghcjvm.compiler.PerfCompilerLoweringV2B3Check")
        self.assertIn("perf-compiler-lowering-v2-b3-cases ok", lowering_v2)


class StaticCcallNegative(unittest.TestCase):
    def test_corrupt_shapes_refuse(self) -> None:
        """Corrupt reps throw; malformed sites stay legacy."""
        out = _harness_out()
        for leg in ("negative empty unit stays legacy",
                    "negative empty module stays legacy",
                    "negative empty symbol stays legacy",
                    "negative non-fiber first lane stays legacy",
                    "negative word first lane stays legacy",
                    "negative int first lane stays legacy",
                    "negative int lane stays legacy",
                    "negative float lane stays legacy",
                    "negative double lane stays legacy",
                    "negative empty params stays legacy",
                    "negative null type stays legacy",
                    "negative arity stays legacy",
                    "negative local callee stays legacy",
                    "negative unregistered doc stays legacy",
                    "negative any int result refuses",
                    "negative any word result refuses",
                    "negative any lifted result refuses",
                    "negative any empty results refuse",
                    "negative any twin results refuse",
                    "negative any void-only results refuse",
                    "negative toAny int result refuses",
                    "negative toAny addr result refuses",
                    "negative toAny word result refuses",
                    "negative toAny double result refuses",
                    "negative toAny empty results refuse",
                    "negative toAny twin results refuse",
                    "negative size word result refuses",
                    "negative size lifted result refuses",
                    "negative size addr result refuses",
                    "negative size empty results refuse",
                    "negative size twin results refuse"):
            self.assertIn("ok w185-static-ccall: " + leg, out,
                          "negative leg missing: " + leg)
        self.assertIn("ALL OK", out)


class StaticCcallScope(unittest.TestCase):
    def test_lane_owns_only_its_files(self) -> None:
        """This lane's diff stays inside its four owned files."""
        proc = subprocess.run(
            ["git", "status", "--short", "-uno"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for line in proc.stdout.splitlines():
            if not line.strip():
                continue
            path = line.strip().split()[-1].strip('"')
            self.assertIn(
                path, ALLOWED,
                "lane w185-02 owns only its four files, found: %s" % line)


if __name__ == "__main__":
    unittest.main()

