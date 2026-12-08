#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: P0 Pixel ``LinuxOFD.lockImpl1`` fcntl refusal (w253).

Live P0 (Pixel ``temurin-jar`` sweep): 31 tests (``CtzClz0``,
``conc002``, handle locking tests) died with::

    refused ... LinuxOFD.lockImpl1: foreign operation
    ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl

``GHC.Internal.IO.Handle.Lock.LinuxOFD`` performs OFD locking through a
single pinned import (``LinuxOFD.hsc``)::

    foreign import capi interruptible "fcntl.h fcntl"
      c_fcntl :: CInt -> CInt -> Ptr FLock -> IO CInt

whose wrapper is ZC0 (the module's sole capi import) with shape
``(int32, int32, addr, void#) -> int32`` and ``interruptible`` safety
(the blocking ``F_OFD_SETLKW`` must stay killable). No admission,
codegen, or RTS leg covered that shape, so the exact pinned call
reached the ``refuseForeignReached`` cold path instead of linking.

Fix (owned paths only): ``Admission`` admits exactly the ZC0
interruptible ``(int32, int32, addr, void#) -> int32`` shape (unsafe /
safe twins, every other label / conv / target / arity / rep still
refuse), ``Codegen`` lowers it to the synchronous
``PosixFdOps.fcntlOfdLock`` leg, ``JvmDirectWorkerLowering`` lists the
new label, and the RTS emulates whole-file OFD state in-process
(``F_OFD_SETLK`` / ``F_OFD_SETLKW`` lock, ``F_OFD_GETLK`` query,
``F_UNLCK`` release over Linux-layout ``struct flock`` storage with
kernel-authoritative ``(dev, ino)`` identity, ``EAGAIN`` on nonblocking
conflict, ``EINVAL`` on unknown commands / ranges / bad types, errno
preserved on success; deterministic on Linux and macOS hosts, which
have no ``F_OFD_*`` commands). See Note [W253 OFD File Locking] in
``PosixFdOps``.

Triad mapping (all legs live in this module):

* regression: the new markers (``FCNTL_OFD_LOCK_LABEL`` /
  ``fcntlOfdLock`` in ``Admission``, ``emitFcntlOfdLock`` in
  ``Codegen``, the ``FCNTL_OFD_LOCK_LABEL`` lowering entry,
  ``fcntlOfdLock`` / ``F_OFD_SETLK`` / ``ofdReleaseLocked`` in
  ``PosixFdOps``) are present now and absent at the pre-fix parent
  (failing-first proof: on the parent tree the exact ZC0 shape below
  had no admission row, so the P0 refusal was the only outcome);
  dynamically, the exact ``LinuxOFD.lockImpl1`` fixture compiles with
  no ``foreign operation ...LinuxOFDZCfcntl`` refusal recorded and
  links, which failed before the fix.
* positive (+): the exact ZC0 interruptible fixture admits, records no
  foreign-operation refusal, lowers to ``PosixFdOps.fcntlOfdLock``,
  and links; at runtime the leg runs the ``lockImpl`` / ``unlockImpl``
  contract on real files (exclusive acquire, cross-fd conflict,
  ``EAGAIN`` nonblocking refusal, ``GETLK`` blocker report, unlock,
  shared-shared compatibility, blocking ``SETLKW`` acquire after
  release, close-release of holds, errno preserved on success).
* negative (-): every conv/safety/label/arity/lane/result mutation of
  the admitted envelope still refuses with the pinned
  ``foreign operation <label>`` needle at compile time and at link
  time; at runtime unknown commands / bad types / ranges / bad whence
  answer -1 with errno set, a closed fd answers -1 with ``EBADF``, and
  null / non-NATIVE / short-span / out-of-lane inputs refuse loudly,
  all without a kernel call on the refusal paths.

Portability: the link probe compiles scratch JSTG fixtures (tempdir,
never committed) against the built compiler classes with
``javac -Xlint:all -Werror`` and runs on the build JVM; the run probe
exercises the emulated OFD registry on real temp files and runs with
``--enable-native-access=ALL-UNNAMED`` for the ``fstat`` identity
downcall (the emulation itself is host-identical on Linux and
macOS). Path probes use ``_safe_isfile`` (fail closed on ``OSError``)
so the linux9 permission triad stays green. No Haskell compilation
and no OpenSSL linkage is involved.
"""

from __future__ import annotations

import glob
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
ADMISSION = COMP / "Admission.java"
CODEGEN = COMP / "Codegen.java"
LOWERING = COMP / "JvmDirectWorkerLowering.java"
FDOPS = RTS / "PosixFdOps.java"
TEMPLATE = (
    ROOT
    / "jvm/compiler/test/ghcjvm/compiler/fixtures/clock-monotonic/ClockMonotonicOk.jstg.json"
)

OFD_LABEL = (
    "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl"
)
INTERNALS_FCNTL_READ_LABEL = (
    "ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
)

# (row, label, conv, safety, physical args, result rep, class needle,
#  method needle, link arg reps).
OK_ROWS: tuple[tuple[str, str, str, str, tuple[tuple[str, str], ...], str, str, str, list[str]], ...] = (
    ("OfdLock", OFD_LABEL, "capi", "interruptible",
     (("fd", "int32"), ("cmd", "int32"), ("flock", "addr")), "int32",
     "ghcjvm/rts/PosixFdOps", "fcntlOfdLock", ["int32", "int32", "addr"]),
)

# (mutant row, base row, mutated label/conv/safety/args/result).
# Each must refuse with ``foreign operation <mutant label>``.
MUTANTS: tuple[tuple[str, str, str, str, str, tuple[tuple[str, str], ...], str], ...] = (
    ("OfdUnsafe", "OfdLock", OFD_LABEL, "capi", "unsafe",
     (("fd", "int32"), ("cmd", "int32"), ("flock", "addr")), "int32"),
    ("OfdSafe", "OfdLock", OFD_LABEL, "capi", "safe",
     (("fd", "int32"), ("cmd", "int32"), ("flock", "addr")), "int32"),
    ("OfdCcall", "OfdLock", OFD_LABEL, "ccall", "interruptible",
     (("fd", "int32"), ("cmd", "int32"), ("flock", "addr")), "int32"),
    ("OfdBogus", "OfdLock", OFD_LABEL + "_bogus", "capi", "interruptible",
     (("fd", "int32"), ("cmd", "int32"), ("flock", "addr")), "int32"),
    ("OfdWrongModule", "OfdLock", INTERNALS_FCNTL_READ_LABEL, "capi",
     "interruptible", (("fd", "int32"), ("cmd", "int32"), ("flock", "addr")),
     "int32"),
    ("OfdArity", "OfdLock", OFD_LABEL, "capi", "interruptible",
     (("fd", "int32"), ("cmd", "int32")), "int32"),
    ("OfdLane", "OfdLock", OFD_LABEL, "capi", "interruptible",
     (("fd", "int32"), ("cmd", "int32"), ("flock", "int32")), "int32"),
    ("OfdResult", "OfdLock", OFD_LABEL, "capi", "interruptible",
     (("fd", "int32"), ("cmd", "int32"), ("flock", "addr")), "word"),
)

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, "FCNTL_OFD_LOCK_LABEL"),
    (ADMISSION, "fcntlOfdLock"),
    (CODEGEN, "emitFcntlOfdLock"),
    (CODEGEN, "FCNTL_OFD_LOCK_LABEL"),
    (LOWERING, "FCNTL_OFD_LOCK_LABEL"),
    (FDOPS, "fcntlOfdLock"),
    (FDOPS, "F_OFD_SETLK"),
    (FDOPS, "ofdReleaseLocked"),
)

_JDK: tuple[str, str] | None | bool = None


def _safe_isfile(path: str | Path) -> bool:
    """Fail-closed existence probe (stays green under stat denial)."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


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
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the lane's marker landed (sibling pattern)."""
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _jdk() -> tuple[str, str]:
    """Verified (javac, java) pair, or raise SkipTest when unavailable."""
    global _JDK
    if isinstance(_JDK, tuple):
        return _JDK
    if _JDK is not None:
        raise unittest.SkipTest("no JDK available")
    cands: list[tuple[str, str]] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append((str(Path(home) / "bin" / "javac"),
                      str(Path(home) / "bin" / "java")))
    if shutil.which("javac") and shutil.which("java"):
        cands.append((str(shutil.which("javac")), str(shutil.which("java"))))
    try:
        for java in sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java")):
            if _safe_isfile(java):
                cands.append((str(Path(java).parent / "javac"), java))
    except OSError:
        pass
    for javac, java in cands:
        if not (_safe_isfile(javac) and _safe_isfile(java)):
            continue
        probe = subprocess.run(
            [java, "-version"], env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=120, check=False)
        if probe.returncode == 0:
            _JDK = (javac, java)
            return _JDK
    _JDK = False
    raise unittest.SkipTest("no runnable JDK (need Temurin 25 javac+java)")


def _built_classes() -> tuple[Path, Path]:
    """Built RTS + compiler class dirs, or raise SkipTest."""
    rts = ROOT / ".build" / "jvm" / "rts"
    comp = ROOT / ".build" / "jvm" / "compiler"
    if not rts.is_dir() or not comp.is_dir():
        raise unittest.SkipTest("built classes unavailable (.build/jvm/...)")
    return (rts, comp)


VOID_VAR = {"var": {"entity": "binding", "module": "GHC.Internal.Prim",
                    "name": "void#", "ns": "v", "unit": "ghc-internal"}}


def _load_template() -> dict:
    if not _safe_isfile(TEMPLATE):
        raise unittest.SkipTest("clock Ok fixture template unavailable")
    doc = json.loads(TEMPLATE.read_text(encoding="utf-8"))
    blob = json.dumps(doc)
    for anchor in ("getMonotonicNSec", "MkSolo#", "void#"):
        if anchor not in blob:
            raise AssertionError("fixture template drifted (missing %s)" % anchor)
    return doc


def make_fixture(mod: str, label: str, conv: str, safety: str,
                 args: tuple[tuple[str, str], ...], result: str) -> dict:
    """Build one foreign-op JSTG fixture from the clock Ok template."""
    doc = _load_template()
    doc["module"] = {"name": mod, "unit": "main"}
    bind = doc["bindings"][0]["binds"][0]
    bind["binder"]["id"]["module"] = mod
    if args:
        bind["rhs"]["args"] = [
            {"id": {"entity": "binding", "name": n, "ns": "v", "ord": i},
             "reps": [rep]}
            for i, (n, rep) in enumerate(args)
        ]
    # else: keep the template's single dummy int entry arg.
    # The template body is the single scrutinizing case (no outer wrapper).
    inner = bind["rhs"]["body"]
    inner["binder"]["reps"] = [result]
    inner["alts"][0]["binders"] = [
        {"id": {"entity": "binding", "name": "ds", "ns": "v", "ord": 0},
         "reps": [result]}]
    scrut_args: list[dict] = [
        {"var": {"entity": "binding", "name": n, "ns": "v", "ord": i}}
        for i, (n, _rep) in enumerate(args)
    ]
    scrut_args.append(VOID_VAR)
    inner["scrut"] = {
        "args": scrut_args,
        "e": "op",
        "op": {"conv": conv, "is_function": True, "k": "foreign",
               "label": label, "safety": safety, "target": "static"},
        "result_reps": [result],
    }
    return doc


PROBE_LINK_JAVA = r"""
package ghcjvm.compiler;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** w253 link probe: JSTG fixture admission/link/lowering legs. */
public final class PixelProbe253Link {
  private PixelProbe253Link() {}

  static final class Plan {
    String file;
    String module;
    int arity;
    List<String> argReps;
    String classNeedle;
    String methodNeedle;
    String expect; // "admit" or "refuse:<needle>"
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 1) {
      linkAll(Path.of(args[0]));
      return;
    }
    throw new IllegalArgumentException("want <fixtures dir>");
  }

  static Plan parsePlan(String line) {
    String[] f = line.split("\t", -1);
    Plan p = new Plan();
    p.file = f[0];
    p.module = f[1];
    p.arity = Integer.parseInt(f[2]);
    p.argReps = f[3].isEmpty() ? List.of() : List.of(f[3].split(","));
    p.classNeedle = f[4];
    p.methodNeedle = f[5];
    p.expect = f[6];
    return p;
  }

  static void linkAll(Path dir) throws Exception {
    List<String> planLines = Files.readAllLines(dir.resolve("plan.txt"),
        StandardCharsets.UTF_8);
    for (String line : planLines) {
      if (line.isEmpty()) {
        continue;
      }
      linkOne(dir, parsePlan(line));
    }
  }

  static void linkOne(Path dir, Plan p) {
    String manifestNote;
    String linkNote;
    String lowerNote;
    Path tmp = null;
    Path jar = null;
    Throwable failure = null;
    try {
      Path src = dir.resolve(p.file);
      Map<String, byte[]> entries =
          Main.compile(List.of(src));
      tmp = Files.createTempDirectory("w253-link-");
      jar = tmp.resolve("out.jar");
      Main.writeJar(jar, entries);
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
        while (en.hasMoreElements()) {
          java.util.jar.JarEntry e = en.nextElement();
          if (!e.isDirectory()) {
            try (java.io.InputStream in = jf.getInputStream(e)) {
              jarFiles.put(e.getName(), in.readAllBytes());
            }
          }
        }
      }
      byte[] raw = jarFiles.get("hs/main/" + p.module + ".link.json");
      String manifest = raw == null ? ""
          : new String(raw, StandardCharsets.UTF_8);
      manifestNote = manifest.contains("foreign operation") ? "foreign"
          : "clean";
      try {
        Object entry = new ghcjvm.rts.Linker(jarFiles).link(
            p.module, "entry", p.arity, p.argReps, List.of("lifted"));
        linkNote = entry == null ? "null-entry" : "ok";
      } catch (ghcjvm.rts.Linker.Refused bad) {
        linkNote = "refused:" + bad.getMessage();
      }
      byte[] code = jarFiles.get("hs/main/" + p.module + ".class");
      String blob = code == null ? ""
          : new String(code, StandardCharsets.ISO_8859_1);
      lowerNote = (blob.contains(p.classNeedle)
          && blob.contains(p.methodNeedle)) ? "yes" : "no";
    } catch (Throwable t) {
      failure = t;
      manifestNote = "compile-fail";
      linkNote = "compile-fail:" + t.getClass().getSimpleName();
      lowerNote = "no";
    } finally {
      try {
        if (jar != null) {
          Files.deleteIfExists(jar);
        }
        if (tmp != null) {
          Files.deleteIfExists(tmp);
        }
      } catch (java.io.IOException ignored) {
        // Best-effort scratch cleanup; the OS temp sweeper owns the rest.
      }
    }
    if (failure == null) {
      System.out.println("PLAN " + p.file + " manifest=" + manifestNote
          + " link=" + linkNote.replace('\t', ' ').replace(' ', '+')
          + " lower=" + lowerNote);
      return;
    }
    String msg = String.valueOf(failure.getMessage());
    System.out.println("PLAN " + p.file + " manifest=" + manifestNote
        + " link=" + linkNote.replace('\t', ' ').replace(' ', '+')
        + " lower=" + lowerNote
        + " note=" + msg.replace('\t', ' ').replace('\n', ' '));
  }

}
"""


PROBE_RUN_JAVA = r"""
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;

/** w253 run probe: RTS OFD-lock legs on real files (lockImpl contract). */
public final class PixelProbe253Run {
  private PixelProbe253Run() {}

  static void check(boolean ok, String leg, String detail) {
    if (ok) {
      System.out.println("RUN " + leg + " ok " + detail);
      return;
    }
    System.out.println("RUN " + leg + " FAIL " + detail);
    throw new AssertionError(leg + ": " + detail);
  }

  static Addr pathAddr(String text) {
    byte[] raw = text.getBytes(StandardCharsets.UTF_8);
    Addr p = MallocOps.malloc(raw.length + 1L);
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) {
      mem.set(ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    }
    mem.set(ValueLayout.JAVA_BYTE, p.token + raw.length, (byte) 0);
    return p;
  }

  /** Linux-layout struct flock (32 bytes) with the given type; caller frees. */
  static Addr flockAddr(int type) {
    Addr p = MallocOps.malloc(32L);
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    mem.set(ValueLayout.JAVA_SHORT, p.token + 0, (short) type);
    mem.set(ValueLayout.JAVA_SHORT, p.token + 2, (short) 0);
    mem.set(ValueLayout.JAVA_LONG, p.token + 8, 0L);
    mem.set(ValueLayout.JAVA_LONG, p.token + 16, 0L);
    mem.set(ValueLayout.JAVA_INT, p.token + 24, 0);
    return p;
  }

  static int flockType(Addr p) {
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    return Short.toUnsignedInt(mem.get(ValueLayout.JAVA_SHORT, p.token + 0));
  }

  static void runAll(Path dir) {
    // Same phased startup as production: fd + stdio lanes before use,
    // plus the termios/stat lane for the fstat identity downcall.
    NativeBootstrap.selectNativeCritical();
    PosixTermOps.selectNativeProfile();
    check(PosixFdOps.F_OFD_GETLK == 36, "const-ofd-getlk", "36");
    check(PosixFdOps.F_OFD_SETLK == 37, "const-ofd-setlk", "37");
    check(PosixFdOps.F_OFD_SETLKW == 38, "const-ofd-setlkw", "38");
    check(PosixFdOps.F_RDLCK == 0, "const-rdlck", "0");
    check(PosixFdOps.F_WRLCK == 1, "const-wrlck", "1");
    check(PosixFdOps.F_UNLCK == 2, "const-unlck", "2");

    Path file = dir.resolve("w253-lock.dat");
    int fd1 = PosixFdOps.open(pathAddr(file.toString()),
        (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat()), 420L);
    check(fd1 >= 0, "open-fd1", "fd=" + fd1);
    int fd2 = PosixFdOps.open(pathAddr(file.toString()), PosixFdOps.oRdwr(), 0L);
    check(fd2 >= 0, "open-fd2", "fd=" + fd2);

    // lockImpl exclusive (blocking form, free file): True.
    Addr ex1 = flockAddr(PosixFdOps.F_WRLCK);
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_SETLKW, ex1) == 0,
        "setlkw-excl-free", "rc=0");

    // hTryLock exclusive on a second description: conflict -> -1/EAGAIN
    // (the Haskell side maps EWOULDBLOCK to False).
    Addr ex2 = flockAddr(PosixFdOps.F_WRLCK);
    int busy = PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_SETLK, ex2);
    check(busy == -1 && DeviceErrno.get() == DeviceErrno.EAGAIN,
        "setlk-excl-busy", "rc=-1 errno=" + DeviceErrno.get());

    // GETLK reports the blocker type without mutating.
    Addr q = flockAddr(PosixFdOps.F_WRLCK);
    check(PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_GETLK, q) == 0
        && flockType(q) == PosixFdOps.F_WRLCK, "getlk-blocker", "WRLCK");

    // errno preserved on success: the EAGAIN above must survive a
    // succeeding unlock.
    Addr un1 = flockAddr(PosixFdOps.F_UNLCK);
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_SETLK, un1) == 0
        && DeviceErrno.get() == DeviceErrno.EAGAIN, "unlock-preserves",
        "rc=0 errno=" + DeviceErrno.get());

    // Freed file: exclusive + shared-shared compatibility.
    check(PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_SETLK, ex2) == 0,
        "setlk-excl-after-unlock", "rc=0");
    Addr un2 = flockAddr(PosixFdOps.F_UNLCK);
    check(PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_SETLK, un2) == 0,
        "unlock-fd2", "rc=0");
    Addr sh1 = flockAddr(PosixFdOps.F_RDLCK);
    Addr sh2 = flockAddr(PosixFdOps.F_RDLCK);
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_SETLK, sh1) == 0,
        "setlk-shared-1", "rc=0");
    check(PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_SETLK, sh2) == 0,
        "setlk-shared-2", "rc=0");
    Addr q2 = flockAddr(PosixFdOps.F_RDLCK);
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_GETLK, q2) == 0
        && flockType(q2) == PosixFdOps.F_UNLCK, "getlk-shared-free",
        "UNLCK");
    // Shared request against the shared pair: still free.
    Addr q3 = flockAddr(PosixFdOps.F_RDLCK);
    check(PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_GETLK, q3) == 0
        && flockType(q3) == PosixFdOps.F_UNLCK, "getlk-shared-free-2",
        "UNLCK");
    // Exclusive request against a shared pair: blocked.
    Addr q4 = flockAddr(PosixFdOps.F_WRLCK);
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_GETLK, q4) == 0
        && flockType(q4) == PosixFdOps.F_RDLCK, "getlk-excl-blocked",
        "RDLCK");

    // Blocking SETLKW parks until the holder releases (helper thread).
    Addr unS1 = flockAddr(PosixFdOps.F_UNLCK);
    Addr unS2 = flockAddr(PosixFdOps.F_UNLCK);
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_SETLK, unS1) == 0,
        "unlock-shared-1", "rc=0");
    check(PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_SETLK, unS2) == 0,
        "unlock-shared-2", "rc=0");
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_SETLKW, ex1) == 0,
        "setlkw-excl-refree", "rc=0");
    Thread releaser = new Thread(() -> {
      try {
        Thread.sleep(300);
      } catch (InterruptedException ignored) {
        // Fall through: still release so the waiter never hangs.
      }
      Addr u = flockAddr(PosixFdOps.F_UNLCK);
      PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_SETLK, u);
      MallocOps.free(u);
    });
    releaser.setDaemon(true);
    releaser.start();
    long t0 = System.nanoTime();
    int wrc = PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_SETLKW, ex2);
    long waitedMs = (System.nanoTime() - t0) / 1_000_000L;
    try {
      releaser.join(10_000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check(wrc == 0 && !releaser.isAlive() && waitedMs >= 200,
        "setlkw-blocks-until-release",
        "rc=" + wrc + " waitedMs=" + waitedMs);
    check(PosixFdOps.fcntlOfdLock(fd2, PosixFdOps.F_OFD_SETLK, un2) == 0,
        "unlock-after-block", "rc=0");

    // Close releases the hold: a recycled description locks free.
    check(PosixFdOps.fcntlOfdLock(fd1, PosixFdOps.F_OFD_SETLKW, ex1) == 0,
        "setlkw-before-close", "rc=0");
    check(PosixFdOps.close(fd1) == 0, "close-releases", "rc=0");
    int fd3 = PosixFdOps.open(pathAddr(file.toString()), PosixFdOps.oRdwr(), 0L);
    check(fd3 >= 0, "open-fd3", "fd=" + fd3);
    Addr ex3 = flockAddr(PosixFdOps.F_WRLCK);
    check(PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, ex3) == 0,
        "setlk-after-close-free", "rc=0");
    Addr un3 = flockAddr(PosixFdOps.F_UNLCK);
    check(PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, un3) == 0,
        "unlock-fd3", "rc=0");
    check(PosixFdOps.close(fd2) == 0, "close-fd2", "rc=0");
    check(PosixFdOps.close(fd3) == 0, "close-fd3", "rc=0");

    // Negative runtime legs: no crash, no hang, errno/refusal discipline.
    int bad = PosixFdOps.open(
        pathAddr(dir.resolve("w253-no-such-dir").resolve("f.txt").toString()),
        PosixFdOps.oRdonly(), 0L);
    check(bad == -1 && DeviceErrno.get() != 0, "open-missing",
        "rc=-1 errno=" + DeviceErrno.get());
    Addr lk = flockAddr(PosixFdOps.F_WRLCK);
    int badFd = PosixFdOps.fcntlOfdLock(-1L, PosixFdOps.F_OFD_SETLK, lk);
    check(badFd == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
        "ofd-badfd", "rc=-1 errno=" + DeviceErrno.get());
    int badCmd = PosixFdOps.fcntlOfdLock(fd3, 12345L, lk);
    check(badCmd == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "ofd-badcmd", "rc=-1 errno=" + DeviceErrno.get());
    Addr badType = flockAddr(7);
    int badTypeRc = PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, badType);
    check(badTypeRc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "ofd-badtype", "rc=-1 errno=" + DeviceErrno.get());
    Addr ranged = flockAddr(PosixFdOps.F_WRLCK);
    ((NativeSegment) ranged.owner).segment().set(
        ValueLayout.JAVA_LONG, ranged.token + 16, 8L);
    int rangeRc = PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, ranged);
    check(rangeRc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "ofd-range", "rc=-1 errno=" + DeviceErrno.get());
    Addr badWhence = flockAddr(PosixFdOps.F_WRLCK);
    ((NativeSegment) badWhence.owner).segment().set(
        ValueLayout.JAVA_SHORT, badWhence.token + 2, (short) 3);
    int whenceRc =
        PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, badWhence);
    check(whenceRc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "ofd-whence", "rc=-1 errno=" + DeviceErrno.get());
    boolean pureRefused = false;
    try {
      PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, Addr.pure(0L));
    } catch (IllegalStateException expected) {
      pureRefused = true;
    }
    check(pureRefused, "ofd-pure-addr", "refused");
    boolean shortRefused = false;
    Addr tiny = MallocOps.malloc(8L);
    try {
      PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, tiny);
    } catch (IllegalStateException expected) {
      shortRefused = true;
    } finally {
      MallocOps.free(tiny);
    }
    check(shortRefused, "ofd-short-span", "refused");
    boolean laneRefused = false;
    try {
      PosixFdOps.fcntlOfdLock(1L << 40, PosixFdOps.F_OFD_SETLK, lk);
    } catch (IllegalStateException expected) {
      laneRefused = true;
    }
    check(laneRefused, "ofd-fd-lane", "refused");
    boolean nullRefused = false;
    try {
      PosixFdOps.fcntlOfdLock(fd3, PosixFdOps.F_OFD_SETLK, null);
    } catch (IllegalStateException expected) {
      nullRefused = true;
    }
    check(nullRefused, "ofd-null", "refused");
    MallocOps.free(ex1);
    MallocOps.free(ex2);
    MallocOps.free(ex3);
    MallocOps.free(sh1);
    MallocOps.free(sh2);
    MallocOps.free(q);
    MallocOps.free(q2);
    MallocOps.free(q3);
    MallocOps.free(q4);
    MallocOps.free(un1);
    MallocOps.free(un2);
    MallocOps.free(un3);
    MallocOps.free(unS1);
    MallocOps.free(unS2);
    MallocOps.free(lk);
    MallocOps.free(badType);
    MallocOps.free(ranged);
    MallocOps.free(badWhence);
    System.out.println("RUN w253-ofd done");
  }

  public static void main(String[] args) {
    if (args.length == 1) {
      runAll(Path.of(args[0]));
      return;
    }
    throw new IllegalArgumentException("want <work dir>");
  }
}
"""


def _compile_probe(tmp: Path, cp: str) -> Path:
    """Compile both probes into tmp; return the probe class dir."""
    javac, _java = _jdk()
    link_src = tmp / "PixelProbe253Link.java"
    link_src.write_text(PROBE_LINK_JAVA, encoding="utf-8")
    run_src = tmp / "PixelProbe253Run.java"
    run_src.write_text(PROBE_RUN_JAVA, encoding="utf-8")
    out = tmp / "classes"
    out.mkdir()
    build = subprocess.run(
        [javac, "-Xlint:all", "-Werror", "-cp", cp, "-d", str(out),
         str(link_src), str(run_src)],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=300, check=False)
    if build.returncode != 0:
        raise AssertionError("probe javac failed: %s" % build.stderr[-2000:])
    return out


def _write_fixtures(tmp: Path) -> Path:
    """Materialize ok + mutant fixtures and the probe plan; return dir."""
    fx = tmp / "fixtures"
    fx.mkdir()
    plan: list[str] = []
    for row, label, conv, safety, args, result, _cls, _mtd, _reps in OK_ROWS:
        mod = "W253" + row
        doc = make_fixture(mod, label, conv, safety, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for mrow, base, label, conv, safety, args, result in MUTANTS:
        mod = "W253" + mrow
        doc = make_fixture(mod, label, conv, safety, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for row, label, _conv, _safety, _args, _res, cls, mtd, reps in OK_ROWS:
        mod = "W253" + row
        arity = len([a for a in _args]) if _args else 1
        plan.append("\t".join([mod + ".jstg.json", mod, str(arity),
                                ",".join(reps), cls, mtd, "admit"]))
    base_of = {r[0]: r for r in OK_ROWS}
    for mrow, base, label, _conv, _safety, args, _res in MUTANTS:
        mod = "W253" + mrow
        _brow, _blabel, _bconv, _bsafety, bargs, _bres, _bcls, _bmtd, breps = \
            base_of[base]
        arity = len(args) if args else 1
        reps = ",".join([rep for _n, rep in args]) if args else ",".join(breps)
        plan.append("\t".join([mod + ".jstg.json", mod, str(arity), reps,
                                "none", "none",
                                "refuse:foreign operation " + label]))
    (fx / "plan.txt").write_text("\n".join(plan) + "\n", encoding="utf-8")
    return fx


def _run_probe(classes: Path, cls: str, workdir: Path) -> list[str]:
    """Run one probe class; return stdout lines (assert rc 0)."""
    _javac, java = _jdk()
    _rts, _comp = _built_classes()
    cp = os.pathsep.join([str(_rts), str(_comp), str(classes)])
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp", cp,
         cls, str(workdir)],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s failed rc=%d stderr=%s stdout=%s"
            % (cls, proc.returncode, proc.stderr[-2000:],
               proc.stdout[-2000:]))
    return proc.stdout.splitlines()


_LINK_CACHE: dict[str, list[str]] = {}


def _link_lines() -> list[str]:
    """Compile+link every fixture once per session (tempdirs auto-clean)."""
    if "lines" in _LINK_CACHE:
        return _LINK_CACHE["lines"]
    _jdk()
    rts, comp = _built_classes()
    cp = os.pathsep.join([str(rts), str(comp)])
    with tempfile.TemporaryDirectory(prefix="pixel-w253-linuxofd-") as raw:
        tmp = Path(raw)
        out = _compile_probe(tmp, cp)
        fx = _write_fixtures(tmp)
        lines = _run_probe(out, "ghcjvm.compiler.PixelProbe253Link", fx)
    _LINK_CACHE["lines"] = lines
    return lines


def _parse_plans(lines: list[str]) -> dict[str, dict[str, str]]:
    out: dict[str, dict[str, str]] = {}
    for line in lines:
        parts = line.split(" ")
        if len(parts) < 5 or parts[0] != "PLAN":
            continue
        fields: dict[str, str] = {}
        for tok in parts[2:]:
            if "=" in tok:
                k, v = tok.split("=", 1)
                fields[k] = v
        out[parts[1]] = fields
    return out


class PixelRegression(unittest.TestCase):
    """The P0 defect fails these checks before the fix, passes after."""

    def test_markers_present_now(self) -> None:
        for path, marker in MARKERS:
            self.assertIn(marker, path.read_text(encoding="utf-8"),
                          "missing %s in %s" % (marker, path.name))

    def test_markers_absent_before_fix(self) -> None:
        """Failing-first: the admission/codegen/RTS rows postdate the fix.

        On the parent tree the exact ok shape below had no admission
        row, so compiling it could only end in the P0
        ``foreign operation ...LinuxOFDZCfcntl`` refusal (exit code 3).
        """
        for path, marker in MARKERS:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _git("show", "%s:%s" % (parent, rel))
            self.assertNotIn(marker, old,
                             "marker %s predates the fix in %s"
                             % (marker, path.name))

    def test_ofd_ok_fixture_admits_and_links(self) -> None:
        """The exact P0 symptom shape links now (red before the fix)."""
        plans = _parse_plans(_link_lines())
        got = plans.get("W253OfdLock.jstg.json", {})
        self.assertEqual(got.get("manifest"), "clean", got)
        self.assertEqual(got.get("link"), "ok", got)
        self.assertEqual(got.get("lower"), "yes", got)


class PixelPositive(unittest.TestCase):
    """Valid boundary inputs exercise the repaired path end to end."""

    def test_all_ok_rows_admit_link_and_lower(self) -> None:
        plans = _parse_plans(_link_lines())
        for row, _label, _conv, _safety, _args, _res, _cls, _mtd, _reps in OK_ROWS:
            key = "W253" + row + ".jstg.json"
            self.assertIn(key, plans, "probe missing " + key)
            got = plans[key]
            self.assertEqual(got.get("manifest"), "clean", key + " " + str(got))
            self.assertEqual(got.get("link"), "ok", key + " " + str(got))
            self.assertEqual(got.get("lower"), "yes", key + " " + str(got))

    def test_rts_ofd_lock_contract(self) -> None:
        """fcntlOfdLock runs the lockImpl/unlockImpl contract on files."""
        _jdk()
        rts, comp = _built_classes()
        cp = os.pathsep.join([str(rts), str(comp)])
        with tempfile.TemporaryDirectory(prefix="pixel-w253-linuxofd-") as raw:
            tmp = Path(raw)
            out = _compile_probe(tmp, cp)
            work = tmp / "work"
            work.mkdir()
            lines = _run_probe(out, "ghcjvm.rts.PixelProbe253Run", work)
        runs: dict[str, str] = {}
        for line in lines:
            parts = line.split(" ", 3)
            if len(parts) >= 3 and parts[0] == "RUN" and parts[2] == "ok":
                runs[parts[1]] = parts[3] if len(parts) > 3 else ""
        for leg in ("const-ofd-getlk", "const-ofd-setlk", "const-ofd-setlkw",
                    "const-rdlck", "const-wrlck", "const-unlck", "open-fd1",
                    "open-fd2", "setlkw-excl-free", "setlk-excl-busy",
                    "getlk-blocker", "unlock-preserves",
                    "setlk-excl-after-unlock", "unlock-fd2",
                    "setlk-shared-1", "setlk-shared-2", "getlk-shared-free",
                    "getlk-shared-free-2", "getlk-excl-blocked",
                    "unlock-shared-1", "unlock-shared-2",
                    "setlkw-excl-refree", "setlkw-blocks-until-release",
                    "unlock-after-block", "setlkw-before-close",
                    "close-releases", "open-fd3", "setlk-after-close-free",
                    "unlock-fd3", "close-fd2", "close-fd3", "open-missing",
                    "ofd-badfd", "ofd-badcmd", "ofd-badtype", "ofd-range",
                    "ofd-whence", "ofd-pure-addr", "ofd-short-span",
                    "ofd-fd-lane", "ofd-null"):
            self.assertIn(leg, runs, "run leg missing: " + leg)


class PixelNegative(unittest.TestCase):
    """Corrupt/out-of-contract inputs fail closed deterministically."""

    def test_mutants_refuse_at_manifest_and_link(self) -> None:
        plans = _parse_plans(_link_lines())
        for mrow, _base, label, _conv, _safety, _args, _res in MUTANTS:
            key = "W253" + mrow + ".jstg.json"
            self.assertIn(key, plans, "probe missing " + key)
            got = plans[key]
            needle = ("foreign operation " + label).replace(" ", "+")
            self.assertEqual(got.get("manifest"), "foreign",
                             key + " " + str(got))
            self.assertIn(needle, got.get("link"), key + " " + str(got))

    def test_no_unlowered_foreign_survives_ok_manifests(self) -> None:
        """Admitted manifests record no refusal of any kind."""
        for line in _link_lines():
            if "manifest=clean" in line:
                self.assertNotIn("foreign operation", line, line)


if __name__ == "__main__":
    unittest.main()

