#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: P0 Pixel ``withFile``/``__hscore_f_getfl`` link+run (w250).

Live P0 (Pixel): any ``System.IO.withFile`` / ``withBinaryFile`` user
(``withFile001`` first) died with exit code 3::

    refused: foreign operation __hscore_f_getfl

The ``setNonBlockingFD`` fcntl chain (``F_GETFL``/``F_SETFL`` with
``O_NONBLOCK`` over the ``capi`` wrappers), the ``__hscore_open`` /
``lockFile`` / ``rts_isThreaded`` legs of ``openFile``, and the nine
nullary ``__hscore_f_``/``__hscore_o_`` command/flag consts had no
admission, codegen, or RTS legs, so the exact pinned shapes reached the
``refuseForeignReached`` cold path instead of linking.

Fix (owned paths only): ``Admission`` admits exactly the seven pinned
shape families (consts, fcntl-read, fcntl-write, open safe/
interruptible, lockFile, rts_isThreaded; every other conv/safety/
target/label/arity/rep still refuses), ``Codegen`` lowers them to the
synchronous ``PosixFdOps`` / ``PosixFdTable`` / ``ThreadLabelOps`` legs,
``JvmDirectWorkerLowering`` lists the new labels, and the RTS adds the
direct ``open(2)`` / ``fcntl(2)`` downcalls, the OS-pinned const legs,
``noteOpened`` lifecycle commit, and the ``rts_isThreaded`` target bit.

Triad mapping (all legs live in this module):

* regression: the six new markers (``FCNTL_GETFL_LABEL`` /
  ``fcntlFlagConst`` in ``Admission``, ``emitFcntlConst`` in
  ``Codegen``, the ``FCNTL_GETFL_LABEL`` lowering entry,
  ``fcntlRead`` in ``PosixFdOps``, ``noteOpened`` in
  ``PosixFdTable``, ``rtsIsThreaded`` in ``ThreadLabelOps``) are
  present now and absent at the pre-fix parent (failing-first proof:
  on the parent tree the exact ok shapes below had no admission row,
  so the P0 refusal was the only outcome); dynamically, the exact ok
  ``__hscore_f_getfl`` fixture compiles with no
  ``foreign operation __hscore_f_getfl`` refusal recorded and links,
  which failed before the fix.
* positive (+): every admitted row (2 consts sampled, fcntl-read,
  fcntl-write, open, lockFile, rts_isThreaded) compiles, records no
  foreign-operation refusal, lowers to its exact RTS target, and
  links; at runtime the const legs answer the pinned values, a
  ``withFile``-shaped text round trip and a ``withBinaryFile``-shaped
  binary round trip (open / fcntl-read / fcntl-write /
  set-``O_NONBLOCK`` / write / read-back / close) match byte for
  byte, and ``rts_isThreaded`` answers 1.
* negative (-): every conv/safety/label/arity/lane/result mutation of
  the admitted envelope still refuses with the pinned
  ``foreign operation <label>`` needle at compile time and at link
  time; at runtime a missing path answers -1 with errno set, a bad fd
  answers -1, a pure (non-NATIVE) path ``Addr`` refuses, and
  out-of-int32 open flags refuse, all without a native call on the
  refusal paths.

Portability: the link probe compiles scratch JSTG fixtures (tempdir,
never committed) against the built compiler classes with
``javac -Xlint:all -Werror`` and runs on the build JVM; the run probe
exercises real ``open(2)``/``fcntl(2)`` and runs with
``--enable-native-access=ALL-UNNAMED`` for the FFM downcalls. Path
probes use ``_safe_isfile`` (fail closed on ``OSError``) so the
linux9 permission triad stays green. No Haskell compilation and no
OpenSSL linkage is involved.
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
FDTABLE = RTS / "PosixFdTable.java"
THREADLABEL = RTS / "ThreadLabelOps.java"
TEMPLATE = (
    ROOT
    / "jvm/compiler/test/ghcjvm/compiler/fixtures/clock-monotonic/ClockMonotonicOk.jstg.json"
)

F_GETFL_LABEL = "__hscore_f_getfl"
F_SETFL_LABEL = "__hscore_f_setfl"
O_NONBLOCK_LABEL = "__hscore_o_nonblock"
FCNTL_READ_LABEL = (
    "ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
)
FCNTL_WRITE_LABEL = (
    "ghczuwrapperZC16ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
)
OPEN_LABEL = "__hscore_open"
LOCK_LABEL = "lockFile"
THREADED_LABEL = "rts_isThreaded"

# (row, label, conv, safety, physical args, result rep, class needle,
#  method needle, link arg reps). The ``*-Const`` rows keep the template's
# single dummy int entry arg (never scrutinized); multi-arg rows bind the
# physical lanes as entry args.
OK_ROWS: tuple[tuple[str, str, str, str, tuple[tuple[str, str], ...], str, str, str, list[str]], ...] = (
    ("GetflConst", F_GETFL_LABEL, "ccall", "unsafe", (), "int32",
     "ghcjvm/rts/PosixFdOps", "fcntlGetfl", ["int"]),
    ("NonblockConst", O_NONBLOCK_LABEL, "ccall", "unsafe", (), "int32",
     "ghcjvm/rts/PosixFdOps", "oNonblock", ["int"]),
    ("FcntlRead", FCNTL_READ_LABEL, "capi", "unsafe",
     (("fd", "int32"), ("cmd", "int32")), "int32",
     "ghcjvm/rts/PosixFdOps", "fcntlRead", ["int32", "int32"]),
    ("FcntlWrite", FCNTL_WRITE_LABEL, "capi", "unsafe",
     (("fd", "int32"), ("cmd", "int32"), ("arg", "int64")), "int32",
     "ghcjvm/rts/PosixFdOps", "fcntlWrite", ["int32", "int32", "int64"]),
    ("Open", OPEN_LABEL, "ccall", "safe",
     (("path", "addr"), ("flags", "int32"), ("mode", "word16")), "int32",
     "ghcjvm/rts/PosixFdOps", "(Lghcjvm/rts/Addr;JJ)I",
     ["addr", "int32", "word16"]),
    ("LockFile", LOCK_LABEL, "ccall", "unsafe",
     (("dev", "word64"), ("ino", "word64"), ("sz", "word64"), ("op", "int32")),
     "int32", "ghcjvm/rts/PosixFdTable", "lockFile",
     ["word64", "word64", "word64", "int32"]),
    ("Threaded", THREADED_LABEL, "ccall", "unsafe", (), "int",
     "ghcjvm/rts/ThreadLabelOps", "rtsIsThreaded", ["int"]),
)

# (mutant row, base row, mutated label/conv/safety/args/result).
# Each must refuse with ``foreign operation <mutant label>``.
MUTANTS: tuple[tuple[str, str, str, str, str, tuple[tuple[str, str], ...], str], ...] = (
    ("GetflCapi", "GetflConst", F_GETFL_LABEL, "capi", "unsafe", (), "int32"),
    ("GetflSafe", "GetflConst", F_GETFL_LABEL, "ccall", "safe", (), "int32"),
    ("GetflBogus", "GetflConst", "__hscore_f_getfl_bogus", "ccall", "unsafe",
     (), "int32"),
    ("FcntlReadArity", "FcntlRead", FCNTL_READ_LABEL, "capi", "unsafe",
     (("fd", "int32"),), "int32"),
    ("FcntlWriteLane", "FcntlWrite", FCNTL_WRITE_LABEL, "capi", "unsafe",
     (("fd", "int32"), ("cmd", "int32"), ("arg", "int32")), "int32"),
    ("OpenUnsafe", "Open", OPEN_LABEL, "ccall", "unsafe",
     (("path", "addr"), ("flags", "int32"), ("mode", "word16")), "int32"),
    ("OpenModeRep", "Open", OPEN_LABEL, "ccall", "safe",
     (("path", "addr"), ("flags", "int32"), ("mode", "word32")), "int32"),
    ("ThreadedResult", "Threaded", THREADED_LABEL, "ccall", "unsafe",
     (), "word"),
)

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, "FCNTL_GETFL_LABEL"),
    (ADMISSION, "fcntlFlagConst"),
    (CODEGEN, "emitFcntlConst"),
    (CODEGEN, "emitFdOpen"),
    (LOWERING, "FCNTL_GETFL_LABEL"),
    (FDOPS, "fcntlRead"),
    (FDOPS, "noteOpened"),
    (FDTABLE, "noteOpened"),
    (THREADLABEL, "rtsIsThreaded"),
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

/** w250 link probe: JSTG fixture admission/link/lowering legs. */
public final class PixelProbe250Link {
  private PixelProbe250Link() {}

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
      tmp = Files.createTempDirectory("w250-link-");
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
import java.util.Arrays;
import java.util.Locale;

/** w250 run probe: RTS open/fcntl/read/write/close legs on real files. */
public final class PixelProbe250Run {
  private PixelProbe250Run() {}

  public static void main(String[] args) {
    if (args.length == 1) {
      runAll(Path.of(args[0]));
      return;
    }
    throw new IllegalArgumentException("want <work dir>");
  }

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

  static Addr bytesAddr(byte[] raw) {
    Addr p = MallocOps.malloc(raw.length == 0 ? 1L : raw.length);
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) {
      mem.set(ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    }
    return p;
  }

  static void runAll(Path dir) {
    // Same phased startup as production: fd + stdio lanes before use.
    NativeBootstrap.selectNativeCritical();
    check(PosixFdOps.fcntlGetfl() == 3, "const-f-getfl", "F_GETFL=3");
    check(PosixFdOps.fcntlSetfl() == 4, "const-f-setfl", "F_SETFL=4");
    check(PosixFdOps.oRdonly() == 0, "const-o-rdonly", "O_RDONLY=0");
    check(PosixFdOps.oWronly() == 1, "const-o-wronly", "O_WRONLY=1");
    check(PosixFdOps.oRdwr() == 2, "const-o-rdwr", "O_RDWR=2");
    // O_NOCTTY is 0 on Linux, 0x20000 on macOS (pinned per-OS header value).
    String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
    int wantNoctty = os.contains("mac") ? 0x20000 : 0;
    check(PosixFdOps.oNoctty() == wantNoctty, "const-o-noctty",
        "O_NOCTTY=" + PosixFdOps.oNoctty());
    check(PosixFdOps.oNonblock() != 0, "const-o-nonblock-pin", "pinned");
    check(PosixFdOps.oAppend() != 0, "const-o-append-pin", "pinned");
    check(PosixFdOps.oCreat() != 0, "const-o-creat-pin", "pinned");
    check(ThreadLabelOps.rtsIsThreaded() == 1L, "threaded", "rts=threaded");

    // withFile-shaped text round trip.
    Path text = dir.resolve("w250-withfile.txt");
    int fd = PosixFdOps.open(pathAddr(text.toString()),
        (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat()), 420L);
    check(fd >= 0, "open-text", "fd=" + fd);
    int fl = PosixFdOps.fcntlRead(fd, PosixFdOps.fcntlGetfl());
    check(fl >= 0, "fcntl-read-text", "flags=" + fl);
    int setRc = PosixFdOps.fcntlWrite(
        fd, PosixFdOps.fcntlSetfl(), fl | PosixFdOps.oNonblock());
    check(setRc == 0, "fcntl-setfl-text", "rc=0");
    int fl2 = PosixFdOps.fcntlRead(fd, PosixFdOps.fcntlGetfl());
    check((fl2 & PosixFdOps.oNonblock()) != 0, "nonblock-set", "flags=" + fl2);
    byte[] hello = "withFile-payload\n".getBytes(StandardCharsets.UTF_8);
    long wrote = PosixFdOps.write(fd, bytesAddr(hello), hello.length);
    check(wrote == hello.length, "write-text", "n=" + wrote);
    long at = PosixFdOps.lseek(fd, 0L, PosixFdOps.seekSet());
    check(at == 0L, "lseek-text", "at=0");
    Addr rbuf = MallocOps.malloc(hello.length);
    long got = PosixFdOps.read(fd, rbuf, hello.length);
    check(got == hello.length, "read-text", "n=" + got);
    MemorySegment rmem = ((NativeSegment) rbuf.owner).segment();
    byte[] back = new byte[hello.length];
    for (int i = 0; i < back.length; i++) {
      back[i] = rmem.get(ValueLayout.JAVA_BYTE, rbuf.token + i);
    }
    check(Arrays.equals(hello, back), "roundtrip-text", "match");
    check(PosixFdOps.close(fd) == 0, "close-text", "rc=0");

    // withBinaryFile-shaped binary round trip (all 256 byte values).
    Path bin = dir.resolve("w250-withbinaryfile.bin");
    byte[] blob = new byte[256];
    for (int i = 0; i < 256; i++) {
      blob[i] = (byte) i;
    }
    int bfd = PosixFdOps.open(pathAddr(bin.toString()),
        (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat()), 384L);
    check(bfd >= 0, "open-binary", "fd=" + bfd);
    long bw = PosixFdOps.write(bfd, bytesAddr(blob), blob.length);
    check(bw == blob.length, "write-binary", "n=" + bw);
    check(PosixFdOps.lseek(bfd, 0L, PosixFdOps.seekSet()) == 0L,
        "lseek-binary", "at=0");
    Addr bbuf = MallocOps.malloc(blob.length);
    long bg = PosixFdOps.read(bfd, bbuf, blob.length);
    check(bg == blob.length, "read-binary", "n=" + bg);
    MemorySegment bmem = ((NativeSegment) bbuf.owner).segment();
    byte[] bback = new byte[blob.length];
    for (int i = 0; i < bback.length; i++) {
      bback[i] = bmem.get(ValueLayout.JAVA_BYTE, bbuf.token + i);
    }
    check(Arrays.equals(blob, bback), "roundtrip-binary", "match");
    check(PosixFdOps.close(bfd) == 0, "close-binary", "rc=0");

    // Negative runtime legs: no crash, no hang, errno/refusal discipline.
    Path missing = dir.resolve("w250-no-such-dir").resolve("f.txt");
    int bad = PosixFdOps.open(
        pathAddr(missing.toString()), PosixFdOps.oRdonly(), 0L);
    check(bad == -1 && DeviceErrno.get() != 0, "open-missing",
        "rc=-1 errno=" + DeviceErrno.get());
    int badFcntl = PosixFdOps.fcntlRead(-1L, PosixFdOps.fcntlGetfl());
    check(badFcntl == -1, "fcntl-badfd", "rc=-1");
    boolean pureRefused = false;
    try {
      PosixFdOps.open(Addr.pure(0L), PosixFdOps.oRdonly(), 0L);
    } catch (IllegalStateException expected) {
      pureRefused = true;
    }
    check(pureRefused, "open-pure-addr", "refused");
    boolean flagsRefused = false;
    try {
      PosixFdOps.open(pathAddr(text.toString()), 1L << 40, 420L);
    } catch (IllegalStateException expected) {
      flagsRefused = true;
    }
    check(flagsRefused, "open-flags-lane", "refused");
    System.out.println("RUN w250-io done");
  }
}
"""


def _compile_probe(tmp: Path, cp: str) -> Path:
    """Compile both probes into tmp; return the probe class dir."""
    javac, _java = _jdk()
    link_src = tmp / "PixelProbe250Link.java"
    link_src.write_text(PROBE_LINK_JAVA, encoding="utf-8")
    run_src = tmp / "PixelProbe250Run.java"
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
        mod = "W250" + row
        doc = make_fixture(mod, label, conv, safety, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for mrow, base, label, conv, safety, args, result in MUTANTS:
        mod = "W250" + mrow
        doc = make_fixture(mod, label, conv, safety, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for row, label, _conv, _safety, _args, _res, cls, mtd, reps in OK_ROWS:
        mod = "W250" + row
        arity = len([a for a in _args]) if _args else 1
        plan.append("\t".join([mod + ".jstg.json", mod, str(arity),
                                ",".join(reps), cls, mtd, "admit"]))
    base_of = {r[0]: r for r in OK_ROWS}
    for mrow, base, label, _conv, _safety, args, _res in MUTANTS:
        mod = "W250" + mrow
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
    with tempfile.TemporaryDirectory(prefix="pixel-w250-hscore-") as raw:
        tmp = Path(raw)
        out = _compile_probe(tmp, cp)
        fx = _write_fixtures(tmp)
        lines = _run_probe(out, "ghcjvm.compiler.PixelProbe250Link", fx)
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

        On the parent tree the exact ok shapes below had no admission
        row, so compiling them could only end in the P0
        ``foreign operation __hscore_f_getfl`` refusal (exit code 3).
        """
        for path, marker in MARKERS:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _git("show", "%s:%s" % (parent, rel))
            self.assertNotIn(marker, old,
                             "marker %s predates the fix in %s"
                             % (marker, path.name))

    def test_getfl_ok_fixture_admits_and_links(self) -> None:
        """The exact P0 symptom shape links now (red before the fix)."""
        plans = _parse_plans(_link_lines())
        got = plans.get("W250GetflConst.jstg.json", {})
        self.assertEqual(got.get("manifest"), "clean", got)
        self.assertEqual(got.get("link"), "ok", got)
        self.assertEqual(got.get("lower"), "yes", got)


class PixelPositive(unittest.TestCase):
    """Valid boundary inputs exercise the repaired path end to end."""

    def test_all_ok_rows_admit_link_and_lower(self) -> None:
        plans = _parse_plans(_link_lines())
        for row, _label, _conv, _safety, _args, _res, _cls, _mtd, _reps in OK_ROWS:
            key = "W250" + row + ".jstg.json"
            self.assertIn(key, plans, "probe missing " + key)
            got = plans[key]
            self.assertEqual(got.get("manifest"), "clean", key + " " + str(got))
            self.assertEqual(got.get("link"), "ok", key + " " + str(got))
            self.assertEqual(got.get("lower"), "yes", key + " " + str(got))

    def test_rts_io_round_trip(self) -> None:
        """open/fcntl/write/read/close legs run (withFile-shaped)."""
        _jdk()
        rts, comp = _built_classes()
        cp = os.pathsep.join([str(rts), str(comp)])
        with tempfile.TemporaryDirectory(prefix="pixel-w250-hscore-") as raw:
            tmp = Path(raw)
            out = _compile_probe(tmp, cp)
            work = tmp / "work"
            work.mkdir()
            lines = _run_probe(out, "ghcjvm.rts.PixelProbe250Run", work)
        runs: dict[str, str] = {}
        for line in lines:
            parts = line.split(" ", 3)
            if len(parts) >= 3 and parts[0] == "RUN" and parts[2] == "ok":
                runs[parts[1]] = parts[3] if len(parts) > 3 else ""
        for leg in ("const-f-getfl", "const-f-setfl", "const-o-rdonly",
                    "const-o-wronly", "const-o-rdwr", "const-o-noctty",
                    "const-o-nonblock-pin", "const-o-append-pin",
                    "const-o-creat-pin", "threaded", "open-text",
                    "fcntl-read-text", "fcntl-setfl-text", "nonblock-set",
                    "write-text", "lseek-text", "read-text", "roundtrip-text",
                    "close-text", "open-binary", "write-binary",
                    "lseek-binary", "read-binary", "roundtrip-binary",
                    "close-binary", "open-missing", "fcntl-badfd",
                    "open-pure-addr", "open-flags-lane"):
            self.assertIn(leg, runs, "run leg missing: " + leg)


class PixelNegative(unittest.TestCase):
    """Corrupt/out-of-contract inputs fail closed deterministically."""

    def test_mutants_refuse_at_manifest_and_link(self) -> None:
        plans = _parse_plans(_link_lines())
        for mrow, _base, label, _conv, _safety, _args, _res in MUTANTS:
            key = "W250" + mrow + ".jstg.json"
            self.assertIn(key, plans, "probe missing " + key)
            got = plans[key]
            needle = ("foreign operation " + label).replace(" ", "+")
            self.assertEqual(got.get("manifest"), "foreign",
                             key + " " + str(got))
            self.assertIn(needle, got.get("link", ""),
                          key + " " + str(got))

    def test_no_unlowered_foreign_survives_ok_manifests(self) -> None:
        """Admitted manifests record no refusal of any kind."""
        for line in _link_lines():
            if "manifest=clean" in line:
                self.assertNotIn("foreign operation", line, line)


if __name__ == "__main__":
    unittest.main()

