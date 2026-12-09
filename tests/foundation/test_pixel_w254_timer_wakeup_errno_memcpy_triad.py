#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w254 timer/wakeup-fd, set-errno, memcpy Pixel refusals.

Live P0 (Pixel ``temurin-jar`` sweep): four foreign-operation refusal
clusters block >100 Pixel tests (every cluster clears the ``>=10``
threshold)::

    refused ... setTimerManagerControlFd (69 hits)
    refused ... setIOManagerWakeupFd (54 hits)
    refused ... __hscore_set_errno (48 hits)
    refused ... memcpy (28 hits)

Pinned GHC 9.14 declarations behind the four labels:

* ``GHC.Internal.Event.TimerManager``::
      foreign import ccall unsafe "setTimerManagerControlFd"
        setTimerManagerControlFd :: CInt -> IO ()
  direct C symbol, ``ccall unsafe static``, shape ``(int32, void#)``,
  empty result (``IO ()``).
* ``GHC.Internal.Event.Thread``::
      foreign import ccall unsafe "setIOManagerWakeupFd"
        setIOManagerWakeupFd :: CInt -> IO ()
  direct C symbol, ``ccall unsafe static``, shape ``(int32, void#)``,
  empty result.
* ``GHC.Internal.Foreign.C.Error``::
      foreign import ccall unsafe "__hscore_set_errno"
        set_errno :: CInt -> IO ()
  direct C symbol, ``ccall unsafe static``, shape ``(int32, void#)``,
  empty result (the write twin of the admitted ``__hscore_get_errno``
  read row).
* base ``memcpy`` (``GHC.Internal.Event.Array`` /
  ``GHC.Internal.IO.Handle.Text`` share the one C
  ``memcpy(dst, src, n)`` declaration, destination first): the
  boot-archive closure admits ``(addr, addr, word64|int64, void#) ->
  addr``, but C-size call sites (``CSize`` as ``word``, ``CInt`` as
  ``int32``, plain ``Int#`` as ``int``) arrive on narrower integer
  lanes and refuse.

Fix (owned paths only): ``Admission`` admits exactly the three
``(int32, void#) -> []`` void-setter shapes plus the widened memcpy
length lane (every C integer rep; float/double/vector/reference lanes
stay refused); ``Codegen`` lowers the setters to the synchronous
``PosixFdOps`` registry/errno legs and keeps ``memcpy`` on the
``MemMoveOps.move`` leg; the RTS publishes timer/wakeup fds into
process-wide atomics (``-1`` = unbound sentinel, errno untouched)
and routes ``__hscore_set_errno`` into the fiber/host errno cell the
``get_errno`` leg reads.

Triad mapping (all legs live in this module):

* regression: the new markers (``TIMER_MANAGER_CONTROL_FD_LABEL`` /
  ``IO_MANAGER_WAKEUP_FD_LABEL`` / ``FD_SET_ERRNO_LABEL`` /
  ``timerManagerControlFd`` / ``ioManagerWakeupFd`` / ``fdSetErrno`` /
  ``voidInt32Foreign`` / ``intSizeLane`` in ``Admission``,
  ``emitTimerManagerControlFd`` / ``emitIOManagerWakeupFd`` /
  ``emitFdSetErrno`` / ``emitVoidInt32Foreign`` in ``Codegen``,
  ``setTimerManagerControlFd`` / ``setIOManagerWakeupFd`` /
  ``setErrno`` / ``getTimerManagerControlFd`` in ``PosixFdOps``) are
  present now and absent at the pre-fix parent (failing-first proof:
  on the parent tree the exact shapes below had no admission row, so
  the P0 refusal was the only outcome); dynamically, the exact
  symptom fixtures compile with no ``foreign operation`` refusal
  recorded and link, which failed before the fix.
* positive (+): every ok fixture (3 void setters, 5 memcpy lanes
  incl. the pre-existing word64/int64 rows) admits, records no
  foreign-operation refusal, lowers to its pinned leg, and links; at
  runtime the registry round-trips fds (verbatim incl. 0/1/2, ``-1``
  rebind, setter independence, errno untouched), ``setErrno``
  round-trips through ``DeviceErrno.get`` (verbatim incl. 0 and
  negatives), and ``MemMoveOps.move`` copies bytes with dst identity
  (incl. zero-length and the widened word/int/int32 lanes).
* negative (-): every conv/safety/label/arity/lane/result mutation of
  the admitted envelopes still refuses with the pinned
  ``foreign operation <label>`` needle at manifest and link time; at
  runtime out-of-int32-lane setter values refuse loudly, and the copy
  leg refuses null bases, negative lengths, overruns, and oversized
  spans without a partial write.

Portability: the link probe compiles scratch JSTG fixtures (tempdir,
never committed) against the built compiler classes with
``javac -Xlint:all -Werror`` and runs on the build JVM; the run probe
exercises the registry/errno/copy legs with no kernel objects and no
downcalls (the emulation is host-identical on Linux and macOS) and
runs with ``--enable-native-access=ALL-UNNAMED``. Path probes use
``_safe_isfile`` (fail closed on ``OSError``). No Haskell compilation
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
FDOPS = RTS / "PosixFdOps.java"
VOID_TEMPLATE = (
    ROOT
    / "jvm/compiler/test/ghcjvm/compiler/fixtures/stable/StableFreeOk.jstg.json"
)
MEMCPY_TEMPLATE = (
    ROOT
    / "jvm/compiler/test/ghcjvm/compiler/fixtures/w182-libm-memcpy-getenv/MemcpyOk.jstg.json"
)

TIMER_LABEL = "setTimerManagerControlFd"
WAKEUP_LABEL = "setIOManagerWakeupFd"
SET_ERRNO_LABEL = "__hscore_set_errno"
MEMCPY_LABEL = "memcpy"

# (row, label, kind, conv, safety, physical args, result reps, class
# needle, method needle, descriptor needle, link arg reps).
OK_ROWS: tuple[tuple[str, str, str, str, str, tuple[tuple[str, str], ...], list[str], str, str, str, list[str]], ...] = (
    ("TimerControlFd", TIMER_LABEL, "void", "ccall", "unsafe",
     (("fd", "int32"),), [], "ghcjvm/rts/PosixFdOps",
     "setTimerManagerControlFd", "(J)V", ["int32"]),
    ("IOManagerWakeupFd", WAKEUP_LABEL, "void", "ccall", "unsafe",
     (("fd", "int32"),), [], "ghcjvm/rts/PosixFdOps",
     "setIOManagerWakeupFd", "(J)V", ["int32"]),
    ("SetErrno", SET_ERRNO_LABEL, "void", "ccall", "unsafe",
     (("value", "int32"),), [], "ghcjvm/rts/PosixFdOps",
     "setErrno", "(J)V", ["int32"]),
    ("MemcpyWord", MEMCPY_LABEL, "copy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "word")), ["addr"],
     "ghcjvm/rts/MemMoveOps", "move",
     "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;",
     ["addr", "addr", "word"]),
    ("MemcpyInt", MEMCPY_LABEL, "copy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "int")), ["addr"],
     "ghcjvm/rts/MemMoveOps", "move",
     "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;",
     ["addr", "addr", "int"]),
    ("MemcpyInt32", MEMCPY_LABEL, "copy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "int32")), ["addr"],
     "ghcjvm/rts/MemMoveOps", "move",
     "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;",
     ["addr", "addr", "int32"]),
    ("MemcpyWord64", MEMCPY_LABEL, "copy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "word64")), ["addr"],
     "ghcjvm/rts/MemMoveOps", "move",
     "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;",
     ["addr", "addr", "word64"]),
    ("MemcpyInt64", MEMCPY_LABEL, "copy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "int64")), ["addr"],
     "ghcjvm/rts/MemMoveOps", "move",
     "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;",
     ["addr", "addr", "int64"]),
)

# (mutant row, base row, kind, mutated label/conv/safety/args/result).
# Each must refuse with ``foreign operation <mutant label>``.
MUTANTS: tuple[tuple[str, str, str, str, str, str, tuple[tuple[str, str], ...], list[str]], ...] = (
    ("TimerSafe", "TimerControlFd", "void", TIMER_LABEL, "ccall", "safe",
     (("fd", "int32"),), []),
    ("TimerInterruptible", "TimerControlFd", "void", TIMER_LABEL, "ccall",
     "interruptible", (("fd", "int32"),), []),
    ("TimerCapi", "TimerControlFd", "void", TIMER_LABEL, "capi", "unsafe",
     (("fd", "int32"),), []),
    ("TimerBogus", "TimerControlFd", "void", TIMER_LABEL + "_bogus", "ccall",
     "unsafe", (("fd", "int32"),), []),
    ("TimerToken", "TimerControlFd", "void", TIMER_LABEL, "ccall", "unsafe",
     (("fd", "int32"), ("tok", "int32")), []),
    ("TimerLane", "TimerControlFd", "void", TIMER_LABEL, "ccall", "unsafe",
     (("fd", "int64"),), []),
    ("TimerResult", "TimerControlFd", "void", TIMER_LABEL, "ccall", "unsafe",
     (("fd", "int32"),), ["int32"]),
    ("WakeupSafe", "IOManagerWakeupFd", "void", WAKEUP_LABEL, "ccall",
     "safe", (("fd", "int32"),), []),
    ("WakeupBogus", "IOManagerWakeupFd", "void", WAKEUP_LABEL + "_bogus",
     "ccall", "unsafe", (("fd", "int32"),), []),
    ("WakeupLane", "IOManagerWakeupFd", "void", WAKEUP_LABEL, "ccall",
     "unsafe", (("fd", "addr"),), []),
    ("ErrnoSafe", "SetErrno", "void", SET_ERRNO_LABEL, "ccall", "safe",
     (("value", "int32"),), []),
    ("ErrnoCapi", "SetErrno", "void", SET_ERRNO_LABEL, "capi", "unsafe",
     (("value", "int32"),), []),
    ("ErrnoBogus", "SetErrno", "void", SET_ERRNO_LABEL + "_bogus", "ccall",
     "unsafe", (("value", "int32"),), []),
    ("ErrnoResult", "SetErrno", "void", SET_ERRNO_LABEL, "ccall", "unsafe",
     (("value", "int32"),), ["int32"]),
    ("MemcpySafe", "MemcpyWord", "copy", MEMCPY_LABEL, "ccall", "safe",
     (("dst", "addr"), ("src", "addr"), ("len", "word")), ["addr"]),
    ("MemcpyCapi", "MemcpyWord", "copy", MEMCPY_LABEL, "capi", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "word")), ["addr"]),
    ("MemcpyFloat", "MemcpyWord", "copy", MEMCPY_LABEL, "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "float")), ["addr"]),
    ("MemcpyDouble", "MemcpyWord", "copy", MEMCPY_LABEL, "ccall",
     "unsafe", (("dst", "addr"), ("src", "addr"), ("len", "double")),
     ["addr"]),
    ("MemcpyResult", "MemcpyWord", "copy", MEMCPY_LABEL, "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "word")), ["int32"]),
    ("MemcpyArity", "MemcpyWord", "copy", MEMCPY_LABEL, "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr")), ["addr"]),
    ("MemcpyBogus", "MemcpyWord", "copy", MEMCPY_LABEL + "_bogus", "ccall",
     "unsafe", (("dst", "addr"), ("src", "addr"), ("len", "word")),
     ["addr"]),
)

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, "TIMER_MANAGER_CONTROL_FD_LABEL"),
    (ADMISSION, "IO_MANAGER_WAKEUP_FD_LABEL"),
    (ADMISSION, "FD_SET_ERRNO_LABEL"),
    (ADMISSION, "timerManagerControlFd"),
    (ADMISSION, "ioManagerWakeupFd"),
    (ADMISSION, "fdSetErrno"),
    (ADMISSION, "voidInt32Foreign"),
    (ADMISSION, "intSizeLane"),
    (CODEGEN, "emitTimerManagerControlFd"),
    (CODEGEN, "emitIOManagerWakeupFd"),
    (CODEGEN, "emitFdSetErrno"),
    (CODEGEN, "emitVoidInt32Foreign"),
    (CODEGEN, "TIMER_MANAGER_CONTROL_FD_LABEL"),
    (FDOPS, "setTimerManagerControlFd"),
    (FDOPS, "setIOManagerWakeupFd"),
    (FDOPS, "setErrno"),
    (FDOPS, "getTimerManagerControlFd"),
    (FDOPS, "getIOManagerWakeupFd"),
    (FDOPS, "W254 Timer Wakeup Errno"),
)

_JDK: tuple[str, str] | bool | None = None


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


def _load_template(path: Path, *anchors: str) -> dict:
    if not _safe_isfile(path):
        raise unittest.SkipTest("fixture template unavailable: %s" % path)
    doc = json.loads(path.read_text(encoding="utf-8"))
    blob = json.dumps(doc)
    for anchor in anchors:
        if anchor not in blob:
            raise AssertionError("fixture template drifted (missing %s in %s)"
                                 % (anchor, path.name))
    return doc


def make_void_fixture(mod: str, label: str, conv: str, safety: str,
                      args: tuple[tuple[str, str], ...],
                      result: list[str]) -> dict:
    """Build one ``(int32, void#) -> []`` void-setter JSTG fixture."""
    doc = _load_template(VOID_TEMPLATE, "hs_free_stable_ptr", "(##)")
    doc["module"] = {"name": mod, "unit": "main"}
    bind = doc["bindings"][0]["binds"][0]
    bind["binder"]["id"]["module"] = mod
    bind["rhs"]["args"] = [
        {"id": {"entity": "binding", "name": n, "ns": "v", "ord": i},
         "reps": [rep]}
        for i, (n, rep) in enumerate(args)
    ]
    inner = bind["rhs"]["body"]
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
        "result_reps": list(result),
    }
    return doc


def make_copy_fixture(mod: str, label: str, conv: str, safety: str,
                      args: tuple[tuple[str, str], ...],
                      result: list[str]) -> dict:
    """Build one ``(addr, addr, intlen, void#) -> addr`` memcpy fixture."""
    doc = _load_template(MEMCPY_TEMPLATE, "memcpy", "word64")
    doc["module"] = {"name": mod, "unit": "main"}
    bind = doc["bindings"][0]["binds"][0]
    bind["binder"]["id"]["module"] = mod
    bind["rhs"]["args"] = [
        {"id": {"entity": "binding", "name": n, "ns": "v", "ord": i},
         "reps": [rep]}
        for i, (n, rep) in enumerate(args)
    ]
    inner = bind["rhs"]["body"]
    inner["binder"]["reps"] = list(result)
    inner["alts"][0]["binders"] = [
        {"id": {"entity": "binding", "name": "ds", "ns": "v", "ord": 0},
         "reps": list(result)}] if result else []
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
        "result_reps": list(result),
    }
    return doc


def make_fixture(mod: str, kind: str, label: str, conv: str, safety: str,
                 args: tuple[tuple[str, str], ...],
                 result: list[str]) -> dict:
    if kind == "void":
        return make_void_fixture(mod, label, conv, safety, args, result)
    return make_copy_fixture(mod, label, conv, safety, args, result)


PROBE_LINK_JAVA = r"""
package ghcjvm.compiler;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** w254 link probe: JSTG fixture admission/lowering/link legs. */
public final class PixelProbe254Link {
  private PixelProbe254Link() {}

  static final class Plan {
    String file;
    String module;
    int arity;
    List<String> argReps;
    String classNeedle;
    String methodNeedle;
    String descNeedle;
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
    p.descNeedle = f[6];
    p.expect = f[7];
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
      tmp = Files.createTempDirectory("w254-link-");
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
            p.module, "entry", p.arity, p.argReps, List.of("int"));
        linkNote = entry == null ? "null-entry" : "ok";
      } catch (ghcjvm.rts.Linker.Refused bad) {
        linkNote = "refused:" + bad.getMessage();
      }
      byte[] code = jarFiles.get("hs/main/" + p.module + ".class");
      String blob = code == null ? ""
          : new String(code, StandardCharsets.ISO_8859_1);
      lowerNote = (blob.contains(p.classNeedle)
          && blob.contains(p.methodNeedle)
          && blob.contains(p.descNeedle)) ? "yes" : "no";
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
import java.nio.file.Path;

/** w254 run probe: RTS timer/wakeup registry, errno, and copy legs. */
public final class PixelProbe254Run {
  private PixelProbe254Run() {}

  static void check(boolean ok, String leg, String detail) {
    if (ok) {
      System.out.println("RUN " + leg + " ok " + detail);
      return;
    }
    System.out.println("RUN " + leg + " FAIL " + detail);
    throw new AssertionError(leg + ": " + detail);
  }

  static void fill(Addr p, int base, int n) {
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < n; i++) {
      mem.set(ValueLayout.JAVA_BYTE, p.token + i, (byte) (base + i));
    }
  }

  static void expectBytes(Addr p, int base, int n, String leg) {
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < n; i++) {
      byte want = (byte) (base + i);
      byte got = mem.get(ValueLayout.JAVA_BYTE, p.token + i);
      check(got == want, leg, "byte " + i + " want=" + want + " got=" + got);
    }
  }

  static void runAll(Path dir) {
    // Registry boots unbound on both sentinels.
    check(PosixFdOps.getTimerManagerControlFd() == -1, "timer-init", "-1");
    check(PosixFdOps.getIOManagerWakeupFd() == -1, "wakeup-init", "-1");

    // Valid publishes round-trip verbatim (0/1/2 are ordinary fds here).
    int errnoBefore = DeviceErrno.get();
    PosixFdOps.setTimerManagerControlFd(7L);
    check(PosixFdOps.getTimerManagerControlFd() == 7, "timer-set-7", "7");
    check(DeviceErrno.get() == errnoBefore, "timer-errno-clean",
        "errno=" + DeviceErrno.get());
    PosixFdOps.setIOManagerWakeupFd(9L);
    check(PosixFdOps.getIOManagerWakeupFd() == 9, "wakeup-set-9", "9");
    check(PosixFdOps.getTimerManagerControlFd() == 7, "timer-kept",
        "independent cells");
    // Rebind and stdio-range values store verbatim; -1 rebinds disabled.
    PosixFdOps.setTimerManagerControlFd(2L);
    check(PosixFdOps.getTimerManagerControlFd() == 2, "timer-set-2", "2");
    check(PosixFdOps.getIOManagerWakeupFd() == 9, "wakeup-kept", "9");
    PosixFdOps.setTimerManagerControlFd(-1L);
    check(PosixFdOps.getTimerManagerControlFd() == -1, "timer-rebind-neg1",
        "-1");
    PosixFdOps.setIOManagerWakeupFd(0L);
    check(PosixFdOps.getIOManagerWakeupFd() == 0, "wakeup-set-0", "0");

    // Out-of-int32-lane setter values refuse before any store.
    boolean timerLane = false;
    try {
      PosixFdOps.setTimerManagerControlFd(1L << 40);
    } catch (IllegalStateException expected) {
      timerLane = true;
    }
    check(timerLane, "timer-fd-lane", "refused");
    check(PosixFdOps.getTimerManagerControlFd() == -1, "timer-kept-neg1",
        "-1");
    boolean wakeupLane = false;
    try {
      PosixFdOps.setIOManagerWakeupFd(-(1L << 40));
    } catch (IllegalStateException expected) {
      wakeupLane = true;
    }
    check(wakeupLane, "wakeup-fd-lane", "refused");
    check(PosixFdOps.getIOManagerWakeupFd() == 0, "wakeup-kept-0", "0");

    // setErrno round-trips through the get_errno cell, verbatim.
    PosixFdOps.setErrno(2L);
    check(DeviceErrno.get() == 2, "errno-set-2", "2");
    PosixFdOps.setErrno(0L);
    check(DeviceErrno.get() == 0, "errno-set-0", "0");
    PosixFdOps.setErrno(-1L);
    check(DeviceErrno.get() == -1, "errno-set-neg1", "-1");
    PosixFdOps.setErrno(11L);
    check(DeviceErrno.get() == 11, "errno-set-11", "11");
    boolean errnoLane = false;
    try {
      PosixFdOps.setErrno(1L << 40);
    } catch (IllegalStateException expected) {
      errnoLane = true;
    }
    check(errnoLane, "errno-value-lane", "refused");
    check(DeviceErrno.get() == 11, "errno-kept-11", "11");

    // memcpy leg: exact copy with dst identity over word/int/int32 lanes.
    Addr src = MallocOps.malloc(16L);
    Addr dst = MallocOps.malloc(16L);
    try {
      fill(src, 0x30, 16);
      Addr ret = MemMoveOps.move(dst, src, 16L);
      check(ret == dst, "memcpy-identity", "dst");
      expectBytes(dst, 0x30, 16, "memcpy-bytes");
      // Zero-length copies nothing and still answers dst.
      fill(src, 0x70, 16);
      Addr ret0 = MemMoveOps.move(dst, src, 0L);
      check(ret0 == dst, "memcpy-zero-identity", "dst");
      expectBytes(dst, 0x30, 16, "memcpy-zero-kept");
      // Small copy into a slice offset.
      Addr late = MallocOps.malloc(8L);
      try {
        Addr r2 = MemMoveOps.move(late, src, 8L);
        check(r2 == late, "memcpy-small-identity", "late");
        expectBytes(late, 0x70, 8, "memcpy-small-bytes");
      } finally {
        MallocOps.free(late);
      }
    } finally {
      MallocOps.free(src);
      MallocOps.free(dst);
    }

    // Copy refusals: no partial write, no crash, no hang.
    Addr a = MallocOps.malloc(16L);
    Addr b = MallocOps.malloc(16L);
    try {
      fill(a, 0x41, 16);
      fill(b, 0x61, 16);
      boolean negLen = false;
      try {
        MemMoveOps.move(b, a, -1L);
      } catch (IndexOutOfBoundsException expected) {
        negLen = true;
      }
      check(negLen, "memcpy-neg-len", "refused");
      expectBytes(b, 0x61, 16, "memcpy-neg-kept");
      boolean over = false;
      try {
        MemMoveOps.move(b, a, 17L);
      } catch (RuntimeException expected) {
        over = true;
      }
      check(over, "memcpy-overrun", "refused");
      expectBytes(b, 0x61, 16, "memcpy-over-kept");
      boolean huge = false;
      try {
        MemMoveOps.move(b, a, 1L << 40);
      } catch (IndexOutOfBoundsException expected) {
        huge = true;
      }
      check(huge, "memcpy-oversized", "refused");
      boolean nullDst = false;
      try {
        MemMoveOps.move(null, a, 4L);
      } catch (RuntimeException expected) {
        nullDst = true;
      }
      check(nullDst, "memcpy-null-dst", "refused");
      boolean nullSrc = false;
      try {
        MemMoveOps.move(b, null, 4L);
      } catch (RuntimeException expected) {
        nullSrc = true;
      }
      check(nullSrc, "memcpy-null-src", "refused");
      boolean pureSrc = false;
      try {
        MemMoveOps.move(b, Addr.pure(0L), 4L);
      } catch (RuntimeException expected) {
        pureSrc = true;
      }
      check(pureSrc, "memcpy-pure-src", "refused");
      expectBytes(b, 0x61, 16, "memcpy-refusals-kept");
    } finally {
      MallocOps.free(a);
      MallocOps.free(b);
    }
    System.out.println("RUN w254-timer-wakeup-errno-memcpy done");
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
    link_src = tmp / "PixelProbe254Link.java"
    link_src.write_text(PROBE_LINK_JAVA, encoding="utf-8")
    run_src = tmp / "PixelProbe254Run.java"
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
    for row, label, kind, conv, safety, args, result, _cls, _mtd, _desc, _reps in OK_ROWS:
        mod = "W254" + row
        doc = make_fixture(mod, kind, label, conv, safety, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for mrow, base, kind, label, conv, safety, args, result in MUTANTS:
        mod = "W254" + mrow
        doc = make_fixture(mod, kind, label, conv, safety, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for row, _label, _kind, _conv, _safety, args, _res, cls, mtd, desc, reps in OK_ROWS:
        mod = "W254" + row
        plan.append("\t".join([mod + ".jstg.json", mod, str(len(args)),
                                ",".join(reps), cls, mtd, desc, "admit"]))
    base_of = {r[0]: r for r in OK_ROWS}
    for mrow, base, _kind, label, _conv, _safety, args, _res in MUTANTS:
        mod = "W254" + mrow
        brow, _blabel, _bkind, _bconv, _bsafety, _bargs, _bres, bcls, bmtd, bdesc, breps = \
            base_of[base]
        reps = ",".join([rep for _n, rep in args]) if args else ""
        plan.append("\t".join([mod + ".jstg.json", mod, str(len(args)), reps,
                                "none", "none", "none",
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
    with tempfile.TemporaryDirectory(prefix="pixel-w254-twem-") as raw:
        tmp = Path(raw)
        out = _compile_probe(tmp, cp)
        fx = _write_fixtures(tmp)
        lines = _run_probe(out, "ghcjvm.compiler.PixelProbe254Link", fx)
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
        ``foreign operation ...`` refusal.
        """
        for path, marker in MARKERS:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _git("show", "%s:%s" % (parent, rel))
            self.assertNotIn(marker, old,
                             "marker %s predates the fix in %s"
                             % (marker, path.name))

    def test_all_ok_fixtures_admit_and_link(self) -> None:
        """The exact P0 symptom shapes link now (red before the fix)."""
        plans = _parse_plans(_link_lines())
        for row, _label, _kind, _conv, _safety, _args, _res, _cls, _mtd, _desc, _reps in OK_ROWS:
            key = "W254" + row + ".jstg.json"
            self.assertIn(key, plans, "probe missing " + key)
            got = plans[key]
            self.assertEqual(got.get("manifest"), "clean", key + " " + str(got))
            self.assertEqual(got.get("link"), "ok", key + " " + str(got))
            self.assertEqual(got.get("lower"), "yes", key + " " + str(got))


class PixelPositive(unittest.TestCase):
    """Valid boundary inputs exercise the repaired path end to end."""

    def test_rts_timer_wakeup_errno_memcpy_contract(self) -> None:
        """Registry, errno cell, and copy legs run their contracts."""
        _jdk()
        rts, comp = _built_classes()
        cp = os.pathsep.join([str(rts), str(comp)])
        with tempfile.TemporaryDirectory(prefix="pixel-w254-twem-") as raw:
            tmp = Path(raw)
            out = _compile_probe(tmp, cp)
            work = tmp / "work"
            work.mkdir()
            lines = _run_probe(out, "ghcjvm.rts.PixelProbe254Run", work)
        runs: dict[str, str] = {}
        for line in lines:
            parts = line.split(" ", 3)
            if len(parts) >= 3 and parts[0] == "RUN" and parts[2] == "ok":
                runs[parts[1]] = parts[3] if len(parts) > 3 else ""
        for leg in ("timer-init", "wakeup-init", "timer-set-7",
                    "timer-errno-clean", "wakeup-set-9", "timer-kept",
                    "timer-set-2", "wakeup-kept", "timer-rebind-neg1",
                    "wakeup-set-0", "timer-fd-lane", "timer-kept-neg1",
                    "wakeup-fd-lane", "wakeup-kept-0", "errno-set-2",
                    "errno-set-0", "errno-set-neg1", "errno-set-11",
                    "errno-value-lane", "errno-kept-11", "memcpy-identity",
                    "memcpy-bytes", "memcpy-zero-identity",
                    "memcpy-zero-kept", "memcpy-small-identity",
                    "memcpy-small-bytes", "memcpy-neg-len",
                    "memcpy-neg-kept", "memcpy-overrun", "memcpy-over-kept",
                    "memcpy-oversized", "memcpy-null-dst", "memcpy-null-src",
                    "memcpy-pure-src", "memcpy-refusals-kept"):
            self.assertIn(leg, runs, "run leg missing: " + leg)


class PixelNegative(unittest.TestCase):
    """Corrupt/out-of-contract inputs fail closed deterministically."""

    def test_mutants_refuse_at_manifest_and_link(self) -> None:
        plans = _parse_plans(_link_lines())
        for mrow, _base, _kind, label, _conv, _safety, _args, _res in MUTANTS:
            key = "W254" + mrow + ".jstg.json"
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


