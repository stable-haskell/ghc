# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w261 pinned ``createAdjustor`` slice.

Live Pixel failure (``conc040``)::

    ghc-jvm: link refused: reachable binding Main.$wmain is refused:
    foreign operation createAdjustor

``MallocOps`` already implemented the ``createAdjustor`` stub mechanics
(generic ``invokeForeign`` arm + ``createAdjustorStub`` upcall arena), but
neither ``Admission`` nor ``Codegen`` admitted or lowered the compiled
foreign call shape, so every program reaching ``GHC.Internal.Ptr``
``mkFunPtr`` (``foreign import ccall unsafe static createAdjustor``) died
at link time. The exact GHC 9.14 JSTG shape (pinned fixture
``ffi-downcall-upcall/Main.jstg.json``, ``mkCallback`` worker) is::

    createAdjustor(addr, addr, addr, void#) -> addr   [ccall unsafe static]

i.e. stable-pointer carrier, wrapper function-label literal, type-string
``Addr#``, state token — there is no integer cconv argument in the 9.14
shape (the cconv-prefixed spelling exists only in the generic
``invokeForeign`` adapter's ``args.length >= 4`` arm).

* Regression: the exact refused spelling now admits and serves — the
  pinned leg builds a live FFM upcall stub over the stable-pointer
  closure, ``<dynamic>`` invokes it from the generic foreign path, and
  ``freeHaskellFunPtr`` releases it.
* Positive (+): ``MallocOps.createAdjustor(carrier, wptr, typeStr)``
  round-trips end to end (creation, dynamic invocation returning the
  closure's answer, release), tolerates a null/ignored wrapper pointer
  exactly as the compiled lowering passes it, and the legacy generic
  ``invokeForeign("createAdjustor", "addr,addr,addr->addr", ...)`` path
  still serves.
* Negative (-): null stable pointer and null type string refuse loudly
  (``REFUSED: createAdjustor ...``), double release refuses, and the
  admission predicate fails closed on every other shape (safe/interruptible
  safety, different arity including a 5-arg cconv-prefixed form, non-addr
  lanes, non-function/data targets) while the wrapper-label exemption
  applies only positionally to arg 1 of the pinned shape.

Java compilation rides ``_jvm_test_cache.cached_javac`` (no rebuilds of
the rts/compiler modules inside the test; run
``make rts-build-fast compiler-build-fast`` first).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))

from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

MALLOC_OPS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MallocOps.java"
ADMISSION = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
             / "compiler" / "Admission.java")
CODEGEN = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
           / "compiler" / "Codegen.java")

_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java runtime available")


def _segment(text: str, start: str, end: str) -> str:
    i = text.index(start)
    j = text.index(end, i)
    return text[i:j]


HARNESS_JAVA = r"""
package ghcjvm.rts;

public final class W261CreateAdjustorProbe {
  static int failures = 0;

  static void check(boolean cond, String name) {
    System.out.println((cond ? "ok w261-adjustor: " : "FAIL w261-adjustor: ") + name);
    if (!cond) {
      failures++;
    }
  }

  static void refused(Runnable body, String name) {
    try {
      body.run();
      check(false, name);
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null
          && expected.getMessage().contains("REFUSED"), name);
    } catch (Throwable t) {
      check(false, name + " saw " + t);
    }
  }

  static Addr cString(String s) {
    Addr a = MallocOps.malloc(s.length() + 1);
    for (int i = 0; i < s.length(); i++) {
      a.writeInt8Off(i, (byte) s.charAt(i));
    }
    a.writeInt8Off(s.length(), (byte) 0);
    return a;
  }

  static Object carrier42() {
    Info info = Info.constructor("ghcjvm-rts:W261Probe.answer", 0, new byte[0], new String[0]);
    return StablePtrOps.make(new Con.W1(info, 42L));
  }

  static void positivePinnedLeg() {
    Addr typeAddr = cString("l");
    Object carrier = carrier42();
    Addr stub = null;
    try {
      stub = MallocOps.createAdjustor(carrier, Addr.nullAddr(), typeAddr);
      check(stub != null, "positive pinned-stub-created");
      Object res = MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {stub});
      check(res instanceof Number n && n.longValue() == 42L, "positive pinned-stub-invoked");
    } finally {
      MallocOps.free(typeAddr);
      if (stub != null) {
        MallocOps.freeHaskellFunPtr(stub);
      }
    }
    check(true, "positive pinned-stub-released");
  }

  static void positiveWrapperIgnored() {
    Addr typeAddr = cString("l");
    Addr wptr = MallocOps.malloc(8);
    Object carrier = carrier42();
    Addr stub = null;
    try {
      stub = MallocOps.createAdjustor(carrier, wptr, typeAddr);
      check(stub != null && stub != wptr, "positive wrapper-ptr-ignored");
      Object res = MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {stub});
      check(res instanceof Number n && n.longValue() == 42L, "positive wrapper-stub-invoked");
    } finally {
      MallocOps.free(typeAddr);
      MallocOps.free(wptr);
      if (stub != null) {
        MallocOps.freeHaskellFunPtr(stub);
      }
    }
  }

  static void positiveGenericPath() {
    Addr typeAddr = cString("l");
    Object carrier = carrier42();
    Addr stub = null;
    try {
      Object raw = MallocOps.invokeForeign(
          "createAdjustor", "addr,addr,addr->addr",
          new Object[] {carrier, 0L, typeAddr});
      check(raw instanceof Addr, "positive generic-stub-created");
      stub = (Addr) raw;
      Object res = MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {stub});
      check(res instanceof Number n && n.longValue() == 42L, "positive generic-stub-invoked");
    } finally {
      MallocOps.free(typeAddr);
      if (stub != null) {
        MallocOps.freeHaskellFunPtr(stub);
      }
    }
  }

  static void negativeNulls() {
    Addr typeAddr = cString("l");
    Object carrier = carrier42();
    try {
      refused(() -> MallocOps.createAdjustor(null, Addr.nullAddr(), typeAddr),
          "negative null-hptr");
      refused(() -> MallocOps.createAdjustor(carrier, Addr.nullAddr(), null),
          "negative null-typeStr");
    } finally {
      MallocOps.free(typeAddr);
      try {
        StablePtrOps.free(carrier);
      } catch (RuntimeException ignored) {
      }
    }
  }

  static void regressionDoubleFree() {
    Addr typeAddr = cString("v");
    Object carrier = StablePtrOps.make(new Object());
    Addr stub = null;
    try {
      stub = MallocOps.createAdjustor(carrier, Addr.nullAddr(), typeAddr);
      check(stub != null, "regression stub-created");
    } finally {
      MallocOps.free(typeAddr);
    }
    MallocOps.freeHaskellFunPtr(stub);
    check(true, "regression stub-free-served");
    final Addr freedStub = stub;
    refused(() -> MallocOps.freeHaskellFunPtr(freedStub), "regression double-free-refused");
  }

  public static void main(String[] args) {
    positivePinnedLeg();
    positiveWrapperIgnored();
    positiveGenericPath();
    negativeNulls();
    regressionDoubleFree();
    System.out.println(failures == 0 ? "ALL OK" : failures + " FAILURES");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
"""


def _probe_out() -> str:
    if "out" in _OUT:
        return _OUT["out"]
    build_root = ROOT / ".build" / "jvm"
    cp_entries = []
    for mod in ("rts", "compiler"):
        if not (build_root / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s); run "
                "make rts-build-fast compiler-build-fast" % mod)
        cp_entries.append(str(build_root / mod))
    bcprov = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    if bcprov.is_file():
        cp_entries.append(str(bcprov))
    java = _java()
    tmp = Path(tempfile.mkdtemp(prefix="w261-create-adjustor-"))
    try:
        src_dir = tmp / "ghcjvm" / "rts"
        src_dir.mkdir(parents=True)
        src = src_dir / "W261CreateAdjustorProbe.java"
        src.write_text(HARNESS_JAVA, encoding="utf-8")
        classes = cached_javac(
            [src], classpath=[Path(p) for p in cp_entries],
            javac_bin=str(Path(os.environ.get("JAVA_HOME", "/nonexistent"),
                               "bin", "javac"))
            if Path(os.environ.get("JAVA_HOME", ""), "bin",
                    "javac").is_file() else None)
        proc = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-cp", str(classes) + ":" + ":".join(cp_entries),
             "ghcjvm.rts.W261CreateAdjustorProbe"],
            cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300, check=False)
        if proc.returncode != 0:
            raise AssertionError(
                "probe rc=%d stdout=%s stderr=%s"
                % (proc.returncode,
                   proc.stdout.decode("utf-8", "replace")[-4000:],
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
        out = proc.stdout.decode("utf-8", "replace")
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out
    return out


class CreateAdjustorFiles(unittest.TestCase):
    def test_admission_pinned_row(self) -> None:
        text = ADMISSION.read_text(encoding="utf-8")
        for needle in ('CREATE_ADJUSTOR_LABEL = "createAdjustor"',
                       "createAdjustorForeign(op)",
                       '"unsafe".equals(o.safety())',
                       "(addr, addr, addr, void#) -> addr"):
            self.assertIn(needle, text, "missing Admission row: " + needle)
        seg = _segment(text, "boolean createAdjustorForeign",
                       "boolean isWord64orInt64")
        for needle in ("CREATE_ADJUSTOR_LABEL.equals(o.name())",
                       '"ccall".equals(o.conv())',
                       '"unsafe".equals(o.safety())',
                       '"static".equals(o.target())',
                       "Boolean.TRUE.equals(o.isFunction())",
                       "op.args().size() != 4",
                       "ONE_ADDR.equals(op.resultReps())",
                       "ONE_ADDR.equals(argReps(op.args().get(0)))",
                       "ONE_ADDR.equals(argReps(op.args().get(1)))",
                       "ONE_ADDR.equals(argReps(op.args().get(2)))",
                       "foreignToken(argReps(op.args().get(3)))"):
            self.assertIn(needle, seg, "predicate missing guard: " + needle)

    def test_admission_wrapper_label_positional_only(self) -> None:
        text = ADMISSION.read_text(encoding="utf-8")
        seg = _segment(text, "boolean adjustor = createAdjustorForeign(op);",
                       'needFeature("ffi", "foreign operation "')
        for needle in ("ai == 1", "LitArg", '"label".equals(la.lit().kind())',
                       '"function".equals(la.lit().labelWhat())',
                       "continue;"):
            self.assertIn(needle, seg, "wrapper-label exemption missing: "
                          + needle)

    def test_codegen_pinned_emitter(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        for needle in ("MT_MALLOCOPS_CREATE_ADJUSTOR",
                       "emitCreateAdjustor(op, k, m)",
                       "private void emitCreateAdjustor",
                       '"createAdjustor", MT_MALLOCOPS_CREATE_ADJUSTOR',
                       '"nullAddr", MT_ADDR_NULL_ADDR',
                       "Admission.CREATE_ADJUSTOR_LABEL.equals(label)"):
            self.assertIn(needle, text, "missing Codegen emitter: " + needle)
        seg = _segment(text, "private void emitCreateAdjustor",
                       "private void emitMemmoveCopy")
        for needle in ('"ccall".equals(op.op().conv())',
                       '"unsafe".equals(op.op().safety())',
                       '"static".equals(op.op().target())',
                       "op.args().size() != 4",
                       "List.of(Rep.ADDR).equals(op.resultReps())",
                       "refuseForeignReached(label)",
                       "zeroWidthArg(token, m)"):
            self.assertIn(needle, seg, "emitter guard missing: " + needle)
        # Arg 0 (stable-pointer carrier) must ride as Object, never Addr.
        self.assertNotIn("load(hptr, cb);\n    cb.checkcast(CD_ADDR)", seg)

    def test_rts_leg(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        for needle in (
                "public static Addr createAdjustor(Object hptr, Addr wptr, Addr typeStr)",
                "REFUSED: createAdjustor of null stable pointer",
                "REFUSED: createAdjustor of null type string",
                "return createAdjustorStub(hptr, typeStr);",
                '(addr, addr, addr, void#) -> addr'):
            self.assertIn(needle, text, "missing RTS leg: " + needle)

    def test_no_banned_git_log_s(self) -> None:
        hits = find_banned_git_log_s([Path(__file__)])
        self.assertEqual(hits, [], "banned slow scan in triad: %r" % (hits,))


class CreateAdjustorProbe(unittest.TestCase):
    def test_positive(self) -> None:
        out = _probe_out()
        for needle in ("positive pinned-stub-created",
                       "positive pinned-stub-invoked",
                       "positive pinned-stub-released",
                       "positive wrapper-ptr-ignored",
                       "positive wrapper-stub-invoked",
                       "positive generic-stub-created",
                       "positive generic-stub-invoked"):
            self.assertIn("ok w261-adjustor: " + needle, out)

    def test_negative(self) -> None:
        out = _probe_out()
        for needle in ("negative null-hptr", "negative null-typeStr"):
            self.assertIn("ok w261-adjustor: " + needle, out)

    def test_regression(self) -> None:
        out = _probe_out()
        for needle in ("regression stub-created", "regression stub-free-served",
                       "regression double-free-refused", "ALL OK"):
            self.assertIn(needle, out)
        self.assertNotIn("FAIL w261-adjustor:", out)


if __name__ == "__main__":
    unittest.main()
