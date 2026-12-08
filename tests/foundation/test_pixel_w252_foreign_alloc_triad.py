# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w252-09 pinned alloc-family slice.

Live Pixel failure (job-1676 & job-1678, 31 tests including
``performGC001``): GHC ``Foreign.Marshal.Alloc`` / ``Foreign.Ptr``
programs died at link time with::

    refused GHC.Internal.Foreign.Marshal.Alloc.calloc1: foreign operation calloc
    ghc-jvm-compiler: ...Alloc: refused ...calloc: foreign operation calloc
    ghc-jvm-compiler: ...Alloc: refused ...$wrealloc: foreign operation realloc
    ghc-jvm-compiler: ...Alloc: refused ...finalizerFree: literal label is not supported
    ghc-jvm-compiler: ...Ptr: refused ...freeHaskellFunPtr: foreign operation freeHaskellFunctionPtr

Only ``malloc``/``free`` had pinned admission rows; ``calloc``,
``realloc``, the ``&free`` literal (``finalizerFree``, the
``mallocForeignPtr`` finalizer), and ``freeHaskellFunctionPtr`` fell
through to the ``ffi`` needFeature refusal (link-refusal ProcExit 152).
The fix adds host-managed owner-rooted RTS legs
(``MallocOps.calloc``/``realloc``/``finalizerFreeAddress``/
``freeHaskellFunPtr``; See Note [W252-09 Pinned alloc family]),
pinned admission rows plus lowering (``emitAllocExtended``,
``&free`` literal), and runtime-Linker static-label materialization.

* Regression: the four exact refused spellings now admit and serve —
  calloc/realloc are served by the new legs, ``&free`` materializes to
  the finalizer address whose C-finalizer leg frees the pointer, and
  ``freeHaskellFunPtr`` releases a wrapper-allocated ``FunPtr``.
* Positive (+): valid allocations run end to end at the RTS seam —
  ``calloc`` bytes read back zeroed, ``realloc`` grow/shrink preserve
  the prefix, null-alloc and zero-free match C, the finalizer address
  frees host and libc-heap owners, and a wrapper-allocated ``FunPtr``
  closes cleanly.
* Negative (-): negative/overflowing sizes, interior/closed/non-native
  resizes, unknown C symbols, unknown/double ``FunPtr`` releases, and
  foreign frees all refuse or fail closed loudly — never wrap, leak,
  over-read, or double-free.

See Note [W252-09 Pinned alloc family] in MallocOps.
"""

from __future__ import annotations

import glob as _glob
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MALLOC_OPS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MallocOps.java"
ADMISSION = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
             / "compiler" / "Admission.java")
CODEGEN = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
           / "compiler" / "Codegen.java")
LINKER = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Linker.java"


def _safe_isfile(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (job-1646)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """``glob`` that fails closed on store-layout errors."""
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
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


def _runnable_java(cand: str) -> bool:
    """Whether ``cand`` starts a JVM (rejects bare OS install stubs)."""
    try:
        proc = subprocess.run(
            [cand, "-version"], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=60, check=False)
        return proc.returncode == 0
    except OSError:
        return False


def _java() -> str:
    """Resolve a working JDK ``java`` (JAVA_HOME first, then PATH, then Nix)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and _safe_isfile(Path(home, "bin", "java")):
        cand = str(Path(home, "bin", "java"))
        if _runnable_java(cand):
            return cand
    found = shutil.which("java")
    if found is not None and _runnable_java(found):
        return found
    # Nix-store fallback (same layout the repo pins via nix develop).
    for hit in _safe_glob("/nix/store/*-temurin-bin-25*/bin/java"):
        if _safe_isfile(Path(hit)) and _runnable_java(hit):
            return hit
    raise unittest.SkipTest("no java runtime available")


def _jdk_home(java: str) -> str:
    """JDK home for ``java`` (its ``bin`` parent) for child javac builds."""
    return str(Path(java).resolve().parent.parent)


HARNESS_JAVA = r"""
package ghcjvm.rts;

public final class W252ForeignAllocProbe {
  static int failures = 0;

  static void check(boolean cond, String name) {
    System.out.println((cond ? "ok w252-alloc: " : "FAIL w252-alloc: ") + name);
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

  static void positiveCallocZeroed() {
    Addr p = MallocOps.calloc(16, 8);
    try {
      boolean zeroed = true;
      for (long i = 0; i < 128; i++) {
        if (p.readInt8Off(i) != 0) {
          zeroed = false;
        }
      }
      check(zeroed, "positive calloc-zeroed");
      for (long i = 0; i < 128; i++) {
        p.writeInt8Off(i, (byte) (i & 0x7f));
      }
      boolean rw = true;
      for (long i = 0; i < 128; i++) {
        if (p.readInt8Off(i) != (byte) (i & 0x7f)) {
          rw = false;
        }
      }
      check(rw, "positive calloc-writable");
    } finally {
      MallocOps.free(p);
    }
    Addr z0 = MallocOps.calloc(0, 8);
    Addr z1 = MallocOps.calloc(8, 0);
    try {
      check(((NativeSegment) z0.owner).byteSize() == 0
          && ((NativeSegment) z1.owner).byteSize() == 0,
          "positive calloc-zero-size");
    } finally {
      MallocOps.free(z0);
      MallocOps.free(z1);
    }
  }

  static void positiveRealloc() {
    Addr p = MallocOps.calloc(16, 8);
    for (long i = 0; i < 128; i++) {
      p.writeInt8Off(i, (byte) (i & 0x7f));
    }
    Addr grown = MallocOps.realloc(p, 256);
    try {
      boolean kept = true;
      for (long i = 0; i < 128; i++) {
        if (grown.readInt8Off(i) != (byte) (i & 0x7f)) {
          kept = false;
        }
      }
      check(kept, "positive realloc-grow-preserves");
      check(((NativeSegment) grown.owner).byteSize() == 256,
          "positive realloc-grow-size");
      check(((NativeSegment) p.owner).isClosed(), "positive realloc-old-closed");
      Addr shrunk = MallocOps.realloc(grown, 16);
      try {
        boolean prefix = true;
        for (long i = 0; i < 16; i++) {
          if (shrunk.readInt8Off(i) != (byte) (i & 0x7f)) {
            prefix = false;
          }
        }
        check(prefix, "positive realloc-shrink-preserves");
        Addr viaNull = MallocOps.realloc(null, 32);
        try {
          check(((NativeSegment) viaNull.owner).byteSize() == 32,
              "positive realloc-null-alloc");
        } finally {
          MallocOps.free(viaNull);
        }
        Addr empty = MallocOps.realloc(null, 0);
        check(((NativeSegment) empty.owner).byteSize() == 0,
            "positive realloc-null-zero-empty");
        MallocOps.free(empty);
        Addr victim = MallocOps.malloc(24);
        Addr nulled = MallocOps.realloc(victim, 0);
        check(nulled.profile() == Addr.Profile.PURE && nulled.token == 0L,
            "positive realloc-zero-null");
        check(((NativeSegment) victim.owner).isClosed(),
            "positive realloc-zero-closed");
        MallocOps.free(shrunk);
      } catch (RuntimeException t) {
        try {
          MallocOps.free(shrunk);
        } catch (RuntimeException ignored) {
        }
        throw t;
      }
    } catch (RuntimeException t) {
      try {
        MallocOps.free(grown);
      } catch (RuntimeException ignored) {
      }
      throw t;
    }
  }

  static void positiveFinalizer() {
    Addr fun = MallocOps.finalizerFreeAddress();
    check(fun.profile() == Addr.Profile.NATIVE, "positive finalizer-addr-native");
    Addr host = MallocOps.malloc(32);
    for (long i = 0; i < 32; i++) {
      host.writeInt8Off(i, (byte) 9);
    }
    MallocOps.invokeCFinalizer(fun, host, 0, Addr.nullAddr());
    check(((NativeSegment) host.owner).isClosed(),
        "positive cfinalizer-frees-host");
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Addr libc =
          (Addr) MallocOps.invokeForeign(
              "calloc", "word64,word64->addr", new Object[] {4L, 8L});
      check(lcZeroed(libc), "positive libc-calloc-zeroed");
      MallocOps.invokeCFinalizer(fun, libc, 0, Addr.nullAddr());
      check(((NativeSegment) libc.owner).isClosed(),
          "positive cfinalizer-frees-libc");
      Addr lb =
          (Addr) MallocOps.invokeForeign(
              "malloc", "word64->addr", new Object[] {64L});
      for (long i = 0; i < 64; i++) {
        lb.writeInt8Off(i, (byte) 'Q');
      }
      Addr grown = MallocOps.realloc(lb, 200);
      try {
        check(grown.readInt8Off(0) == (byte) 'Q'
            && grown.readInt8Off(63) == (byte) 'Q',
            "positive libc-realloc-preserves");
      } finally {
        MallocOps.free(grown);
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  static boolean lcZeroed(Addr libc) {
    for (long i = 0; i < 32; i++) {
      if (libc.readInt8Off(i) != 0) {
        return false;
      }
    }
    return true;
  }

  static void positiveFunPtr() {
    MallocOps.freeHaskellFunPtr(null);
    MallocOps.freeHaskellFunPtr(Addr.nullAddr());
    check(true, "positive funptr-null-noop");
    Object carrier = StablePtrOps.make(new Object());
    Addr typeAddr = MallocOps.malloc(2);
    typeAddr.writeInt8Off(0, (byte) 'v');
    typeAddr.writeInt8Off(1, (byte) 0);
    Addr stub;
    try {
      stub =
          (Addr)
              MallocOps.invokeForeign(
                  "createAdjustor",
                  "addr,addr,addr->addr",
                  new Object[] {carrier, 0L, typeAddr});
    } finally {
      MallocOps.free(typeAddr);
    }
    MallocOps.freeHaskellFunPtr(stub);
    check(true, "positive funptr-release");
  }

  static void negativeSizes() {
    refused(() -> MallocOps.calloc(-1, 8), "negative calloc-neg-count");
    refused(() -> MallocOps.calloc(8, -1), "negative calloc-neg-each");
    refused(() -> MallocOps.calloc(1L << 32, 1L << 32),
        "negative calloc-overflow");
    Addr p = MallocOps.malloc(32);
    try {
      refused(() -> MallocOps.realloc(p, -5), "negative realloc-neg-size");
      p.writeInt8Off(0, (byte) 7);
      check(p.readInt8Off(0) == 7, "negative realloc-refused-old-usable");
      final Addr interior = p.plus(8);
      refused(() -> MallocOps.realloc(interior, 64), "negative realloc-interior");
      refused(() -> MallocOps.realloc(Addr.pure(16), 8),
          "negative realloc-non-native");
    } finally {
      MallocOps.free(p);
    }
    refused(() -> MallocOps.realloc(p, 64), "negative realloc-closed");
    refused(() -> MallocOps.free(Addr.pure(16)), "negative free-non-native");
  }

  static void negativeFunPtrAndSymbols() {
    Addr stray = MallocOps.malloc(8);
    try {
      refused(() -> MallocOps.freeHaskellFunPtr(stray),
          "negative funptr-unknown");
    } finally {
      MallocOps.free(stray);
    }
    Object carrier = StablePtrOps.make(new Object());
    Addr typeAddr = MallocOps.malloc(2);
    typeAddr.writeInt8Off(0, (byte) 'v');
    typeAddr.writeInt8Off(1, (byte) 0);
    Addr stub;
    try {
      stub =
          (Addr)
              MallocOps.invokeForeign(
                  "createAdjustor",
                  "addr,addr,addr->addr",
                  new Object[] {carrier, 0L, typeAddr});
    } finally {
      MallocOps.free(typeAddr);
    }
    MallocOps.freeHaskellFunPtr(stub);
    refused(() -> MallocOps.freeHaskellFunPtr(stub), "negative funptr-double");
    try {
      MallocOps.resolveLabel("w252_no_such_xyz_symbol");
      check(false, "negative unknown-label");
    } catch (Throwable t) {
      check(true, "negative unknown-label");
    }
  }

  static void regressionOps() {
    Addr c = MallocOps.calloc(4, 8);
    try {
      check(c.readInt8Off(31) == 0, "regression op-calloc-served");
    } finally {
      MallocOps.free(c);
    }
    Addr base = MallocOps.malloc(16);
    for (long i = 0; i < 16; i++) {
      base.writeInt8Off(i, (byte) (0x40 + i));
    }
    Addr moved = MallocOps.realloc(base, 64);
    try {
      check(moved.readInt8Off(15) == (byte) (0x40 + 15),
          "regression op-realloc-served");
    } finally {
      MallocOps.free(moved);
    }
    Addr fun = MallocOps.finalizerFreeAddress();
    Addr fin = MallocOps.malloc(16);
    MallocOps.invokeCFinalizer(fun, fin, 0, Addr.nullAddr());
    check(((NativeSegment) fin.owner).isClosed(),
        "regression op-finalizerFree-served");
    Object carrier = StablePtrOps.make(new Object());
    Addr typeAddr = MallocOps.malloc(2);
    typeAddr.writeInt8Off(0, (byte) 'v');
    typeAddr.writeInt8Off(1, (byte) 0);
    Addr stub;
    try {
      stub =
          (Addr)
              MallocOps.invokeForeign(
                  "createAdjustor",
                  "addr,addr,addr->addr",
                  new Object[] {carrier, 0L, typeAddr});
    } finally {
      MallocOps.free(typeAddr);
    }
    MallocOps.freeHaskellFunPtr(stub);
    check(true, "regression op-freeHaskellFunctionPtr-served");
  }

  public static void main(String[] args) {
    positiveCallocZeroed();
    positiveRealloc();
    positiveFinalizer();
    positiveFunPtr();
    negativeSizes();
    negativeFunPtrAndSymbols();
    regressionOps();
    System.out.println(failures == 0 ? "ALL OK" : failures + " FAILURES");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
"""
_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build rts+compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    # Rebuild through the repo fast path so the probe exercises the fix.
    # The pinned javac rides inside JAVA_HOME (macOS /usr/bin stubs fail).
    env["JAVA_HOME"] = _jdk_home(java)
    for mod in ("validator", "rts", "compiler"):
        target = build_root / "jvm" / mod
        if mod != "validator" or not target.is_dir():
            proc = subprocess.run(
                ["python3", "scripts/jvm_module_build_fast.py", mod],
                cwd=ROOT, env=env, stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, timeout=900, check=False)
            if proc.returncode != 0:
                raise AssertionError(
                    "jvm_module_build_fast.py %s rc=%d stderr=%s"
                    % (mod, proc.returncode,
                       proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w252-foreign-alloc-"))
    try:
        src_dir = tmp / "ghcjvm" / "rts"
        src_dir.mkdir(parents=True)
        (src_dir / "W252ForeignAllocProbe.java").write_text(
            HARNESS_JAVA, encoding="utf-8")
        classes = tmp / "classes"
        classes.mkdir()
        cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
        bcprov = build_root / "deps" / "bcprov-jdk18on-1.83.jar"
        if _safe_isfile(bcprov):
            cp = cp + ":" + str(bcprov)
        javac = str(Path(_jdk_home(java), "bin", "javac"))
        proc = subprocess.run(
            [javac, "-Xlint:all", "-Werror",
             "-d", str(classes), "-cp", cp,
             str(src_dir / "W252ForeignAllocProbe.java")],
            cwd=ROOT, env=env, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300, check=False)
        if proc.returncode != 0:
            raise AssertionError(
                "probe javac rc=%d stderr=%s"
                % (proc.returncode,
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
        proc = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-cp", cp + ":" + str(classes),
             "ghcjvm.rts.W252ForeignAllocProbe"],
            cwd=ROOT, env=env, stdout=subprocess.PIPE,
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
    _HARNESS_OUT["out"] = out
    return out


class AllocFiles(unittest.TestCase):
    def test_rts_alloc_family_present(self) -> None:
        """The pinned RTS legs exist with their fail-closed contract."""
        text = MALLOC_OPS.read_text(encoding="utf-8")
        for needle in ("public static Addr calloc(long count, long each)",
                       "public static Addr realloc(Addr ptr, long newSize)",
                       "public static Addr finalizerFreeAddress()",
                       "public static void freeHaskellFunPtr(Addr fp)",
                       "Note [W252-09 Pinned alloc family]",
                       "See Note [W252-09 Pinned alloc family]",
                       "REFUSED: calloc of negative",
                       "REFUSED: calloc size overflow",
                       "REFUSED: realloc of negative size",
                       "REFUSED: realloc of interior pointer",
                       "REFUSED: realloc of closed segment (use-after-free)",
                       "REFUSED: realloc of non-native Addr",
                       "REFUSED: freeHaskellFunPtr of unknown FunPtr",
                       "initLibcRealloc"):
            self.assertIn(needle, text, "missing RTS leg: " + needle)
        here = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("See Note [W252-09 Pinned alloc family]", here)

    def test_admission_alloc_rows_wired(self) -> None:
        """Admission admits exactly the four previously-refused spellings."""
        text = ADMISSION.read_text(encoding="utf-8")
        for needle in ('static final String CALLOC_LABEL = "calloc"',
                       'static final String REALLOC_LABEL = "realloc"',
                       'static final String FREE_HASKELL_FUN_PTR_LABEL'
                       ' = "freeHaskellFunctionPtr"',
                       'static final String FINALIZER_FREE_LABEL = "free"',
                       "callocForeign(op)",
                       "reallocForeign(op)",
                       "freeHaskellFunPtrForeign(op)",
                       "FINALIZER_FREE_LABEL.equals(l.labelName())"):
            self.assertIn(needle, text, "missing admission row: " + needle)
        # The &free function label joins the pinned literal set; every
        # other label still refuses.
        self.assertIn("literal label is not supported", text)

    def test_codegen_alloc_emitters_wired(self) -> None:
        """Codegen lowers the new rows to the pinned RTS legs."""
        text = CODEGEN.read_text(encoding="utf-8")
        for needle in ("MT_MALLOCOPS_CALLOC",
                       "MT_MALLOCOPS_REALLOC",
                       "MT_MALLOCOPS_FREE_HASKELL_FUN_PTR",
                       "MT_MALLOCOPS_FINALIZER_FREE",
                       "emitAllocExtended(op, k, m)",
                       '"calloc", MT_MALLOCOPS_CALLOC',
                       '"realloc", MT_MALLOCOPS_REALLOC',
                       '"freeHaskellFunPtr", MT_MALLOCOPS_FREE_HASKELL_FUN_PTR',
                       '"finalizerFreeAddress", MT_MALLOCOPS_FINALIZER_FREE',
                       "FINALIZER_FREE_LABEL.equals(name)"):
            self.assertIn(needle, text, "missing codegen leg: " + needle)

    def test_linker_static_label_materializes_free(self) -> None:
        """The runtime Linker materializes static &free without user FFI."""
        text = LINKER.read_text(encoding="utf-8")
        for needle in ('&& !"free".equals(name)',
                       'if ("free".equals(name)) {',
                       "return MallocOps.finalizerFreeAddress();"):
            self.assertIn(needle, text, "missing linker leg: " + needle)


class AllocPositive(unittest.TestCase):
    def test_pinned_alloc_family_runs(self) -> None:
        """Positive (+): zeroed calloc, preserving realloc, finalizer, FunPtr."""
        out = _harness_out()
        for leg in ("positive calloc-zeroed",
                    "positive calloc-writable",
                    "positive calloc-zero-size",
                    "positive realloc-grow-preserves",
                    "positive realloc-grow-size",
                    "positive realloc-old-closed",
                    "positive realloc-shrink-preserves",
                    "positive realloc-null-alloc",
                    "positive realloc-null-zero-empty",
                    "positive realloc-zero-null",
                    "positive realloc-zero-closed",
                    "positive finalizer-addr-native",
                    "positive cfinalizer-frees-host",
                    "positive libc-calloc-zeroed",
                    "positive cfinalizer-frees-libc",
                    "positive libc-realloc-preserves",
                    "positive funptr-null-noop",
                    "positive funptr-release"):
            self.assertIn("ok w252-alloc: " + leg, out,
                          "positive leg failed: " + leg + ":\n" + out[-3000:])
        self.assertIn("ALL OK", out)


class AllocNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): bad sizes/handles/symbols fail closed loudly."""
        out = _harness_out()
        for leg in ("negative calloc-neg-count",
                    "negative calloc-neg-each",
                    "negative calloc-overflow",
                    "negative realloc-neg-size",
                    "negative realloc-refused-old-usable",
                    "negative realloc-interior",
                    "negative realloc-non-native",
                    "negative realloc-closed",
                    "negative free-non-native",
                    "negative funptr-unknown",
                    "negative funptr-double",
                    "negative unknown-label"):
            self.assertIn("ok w252-alloc: " + leg, out,
                          "negative leg failed: " + leg + ":\n" + out[-3000:])


class AllocRegression(unittest.TestCase):
    def test_refused_ops_now_link_and_run(self) -> None:
        """Regression: the exact job-1676/1678 refusals now serve.

        ``performGC001``-style allocation plus a finalizer symbol
        reference links instead of dying with ProcExit 152: each
        previously-refused op spelling is served by its pinned leg.
        """
        out = _harness_out()
        for leg in ("regression op-calloc-served",
                    "regression op-realloc-served",
                    "regression op-finalizerFree-served",
                    "regression op-freeHaskellFunctionPtr-served"):
            self.assertIn("ok w252-alloc: " + leg, out,
                          "regression leg failed: " + leg + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


if __name__ == "__main__":
    unittest.main()
