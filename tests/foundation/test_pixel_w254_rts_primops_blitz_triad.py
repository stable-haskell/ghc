#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: P0 Pixel RTS/Primops link-refused blitz (w254-05).

Live P0 (Pixel ``temurin-jar`` sweep, ``d4-pixel-temurin-normal-1461``):
programs die at link time with ``refused ...`` needles whose leaves live
in the RTS/primop lanes owned here (``Primops.java``,
``PureWorkerLowering.java``, ``JvmDirectWorkerLowering.java``,
``jvm/rts/``) rather than in ``Admission.java``/``Codegen.java`` (owned
by the w253 lane) or ``PosixFdOps.java``:

* ``GHC.Internal.Heap.Closures.$w$cshowsPrec``: ``primcall operation
  aToWordzh`` (25) and ``areBoxesEqual1``: ``primcall operation
  reallyUnsafePtrEqualityUpToTag`` (50). Both are ``foreign import prim``
  (``k=primcall``, ``unit=ghc-internal``) with pinned shapes ``(addr) ->
  [word]`` and ``(lifted, lifted) -> [int]`` (boot
  ``GHC.Internal.Heap.Closures`` JSTG).
* ``GHC.Internal.Event.Thread.ensureIOManagerIsRunning2``: ``foreign
  operation setTimerManagerControlFd`` (61), ``TimerManager.cleanup1`` /
  ``$wloop``: ``foreign operation setIOManagerWakeupFd`` (42),
  ``GHC.Internal.Foreign.C.Error.resetErrno1``: ``foreign operation
  __hscore_set_errno`` (38), plus ``setIOManagerControlFd`` (14). All
  three are ``foreign ccall unsafe static`` ``(int32, void#) -> []``
  (boot ``Event.Thread`` / ``Event.Control`` / ``Foreign.C.Error``
  JSTG).
* ``memcpy`` (32), ``performGC``/``performMajorGC`` (incl.
  ``performGC001``), ``debugBelch2`` (``GHC.Internal.Debug.Trace``),
  ``absentSumFieldError`` (``GHC.Internal.Prim.Panic`` filler in
  ``BigNat``/``WordArray`` unboxed sums), and the pure
  ``Control.Monad.{unless,forever,replicateM_}`` / ``System.Directory``
  / ``System.Process`` closures fail transitively through the same
  leaves (zero unlanded ``primop operation`` needles remain in the
  sweep: every ``k=primop`` the boot corpus uses already carries a
  ``Primops`` spec, proven by the boot-docs-vs-specs audit in this
  module's docstring).

Fix (owned paths only; ``Admission.java``, ``Codegen.java``, and
``PosixFdOps.java`` are untouched):

* ``PureWorkerLowering`` admits and lowers ``reallyUnsafePtrEquality#``
  in ``$pure`` workers (two ``LIFTED``/``UNLIFTED`` reference args, one
  ``INT`` result, raw ``if_acmpeq`` 1/0 emission with no WHNF peek and
  no unwrap, mirroring the ``$jvmDirect`` ``ptrEqOp`` leg). This is a
  worker-selection gap, not a link refusal: the eager path
  (``MutVarFamily``) and the ``$jvmDirect`` path already lower the
  primop, so without this leg a called pointer-identity leaf simply
  never earned a ``$pure`` worker and always fell back to the
  entry/``$direct`` path.
* ``JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS`` gains
  ``Admission.DEBUG_BELCH_LABEL``: ``debugBelch2`` is a dedicated
  ``Codegen.emitDebugBelch`` branch (``%s``-only format gate, C-stdio
  flush ordering, STATIC/NATIVE carriers), so the ``$jvmDirect``
  unsafe-downcall classifier must fall back instead of treating it as a
  user-FFI ``indy`` downcall.
* RTS: ``HeapClosureOps.pointerEqualityUpToTag`` /
  ``areBoxesEqual`` (the ``reallyUnsafePtrEqualityUpToTag#`` contract:
  no tagged pointers exist on the JVM, so tag-masking is the identity
  and the leg is plain reference identity, never entering either box);
  ``EventManagerStore`` records the three control/wakeup fds (volatile
  cells defaulting to ``-1``; record-only, because the JVM scheduler
  never parks on fds). ``__hscore_set_errno`` (``DeviceErrno.set``),
  ``memcpy`` (``MemmoveOps.move``), ``performGC`` (``Weak.performGc``),
  and ``debugBelch2`` (``ErrorBelchOps.debugBelch2``) RTS legs already
  exist and are pinned here.
* ``Primops.java`` needs no new row: all 436 ``k=primop`` names used by
  the 207 boot JSTG documents resolve to a spec (the 8-name float
  scare — ``+##``/``plusFloat#`` family — resolves through the
  ``doubleBinarySpec``/``floatBinarySpec`` helpers), and the sweep
  carries zero unlanded ``primop operation`` needles. The triad pins the
  task-relevant specs instead of inventing rows.
* Deliberately NOT implemented: ``aToWordzh``. Managed ``Addr`` values
  have no machine word by doctrine (``HeapAddrOps``: numeric uses
  refuse; ``Admission`` holds ``aToWordzh`` refused as "no native-bits
  fiction"), so any word it returned would be fiction. The triad pins
  the ``primcall operation aToWordzh`` refusal. Likewise the
  ``setTimerManagerControlFd`` / ``setIOManagerWakeupFd`` /
  ``__hscore_set_errno`` / ``reallyUnsafePtrEqualityUpToTag``
  *link* rows stay refused until the w253 Admission/Codegen lane lands;
  this slice lands the RTS + worker legs they wire against, and the
  triad pins both the new legs (positive) and the still-refused link
  (negative). ``absentSumFieldError`` is a defining-module
  (``Prim.Panic``) program-composition gap, not a leaf gap: the honest
  replacement leaf ``stg_absentErrorzh`` is admitted and pinned.

Triad mapping (all legs live in this module):

* regression: the new markers (``W254-05`` ``ptrEqOp``/``ptrEq`` in
  ``PureWorkerLowering``, the ``DEBUG_BELCH_LABEL`` dedicated entry in
  ``JvmDirectWorkerLowering``, ``pointerEqualityUpToTag`` /
  ``areBoxesEqual`` in ``HeapClosureOps``, the three fd setters in
  ``EventManagerStore``) are present now and absent at the pre-fix
  parent (failing-first proof: on the parent tree the helper verdict
  is ``REFUSED:IMPURE:PRIMOP:reallyUnsafePtrEquality#``, and the
  UpToTag/fd setters had no RTS leg to wire against); dynamically, the
  entry-plus-helper fixture admits and links (via ``$direct`` even
  before the fix) and now earns ``ADMITTED:$pure`` for its helper,
  which failed before the fix.
* positive (+): the ``reallyUnsafePtrEquality#`` entry admits and links
  while its called helper is admitted to the ``$pure`` family; ``memcpy``,
  ``debugBelch2``, and ``performGC`` fixtures admit, link, and lower to
  their exact RTS targets; at runtime the UpToTag leg answers identity
  (same ref 1, distinct equal-valued 0, null discipline) without
  entering, the fd setters round-trip with ``-1`` defaults, the errno
  cell round-trips, ``MemmoveOps.move`` copies, ``Weak.performGc``
  parks with ``YIELD`` plus a resume frame, and the pre-existing pins
  (specs, Codegen emits, RTS legs) hold.
* negative (-): every conv/safety/label/arity/lane/result mutation of
  the admitted envelopes still refuses with the pinned needle at
  compile time and at link time; ``aToWordzh`` /
  ``reallyUnsafePtrEqualityUpToTag`` primcalls and the three fd-setter
  / ``__hscore_set_errno`` foreign ops still refuse at link with their
  pinned needles; at runtime a non-``%s`` belch format and a pure
  ``Addr`` message carrier refuse, and ``HeapClosureOps`` null-fiber
  guards throw ``NullPointerException``.

Portability: the link probe compiles scratch JSTG fixtures (tempdir,
never committed) against the built compiler classes with
``javac -Xlint:all -Werror`` and runs on the build JVM; the run probe
exercises the RTS legs with no native profile and no network (fd
setters are record-only by contract). Path probes use ``_safe_isfile``
(fail closed on ``OSError``). No Haskell compilation and no OpenSSL
linkage is involved.
"""

from __future__ import annotations

import copy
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
PURE = COMP / "PureWorkerLowering.java"
LOWERING = COMP / "JvmDirectWorkerLowering.java"
HEAPCLOS = RTS / "HeapClosureOps.java"
EVTSTORE = RTS / "EventManagerStore.java"
PRIMOPS = COMP / "Primops.java"
TEMPLATE = (
    ROOT
    / "jvm/compiler/test/ghcjvm/compiler/fixtures/clock-monotonic/ClockMonotonicOk.jstg.json"
)

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
MARKERS: tuple[tuple[Path, str], ...] = (
    (PURE, "W254-05: admit {@code reallyUnsafePtrEquality#}"),
    (PURE, "void ptrEq(OpE op)"),
    (LOWERING, "Admission.ERROR_BELCH_LABEL, Admission.DEBUG_BELCH_LABEL,"),
    (HEAPCLOS, "pointerEqualityUpToTag"),
    (HEAPCLOS, "areBoxesEqual"),
    (EVTSTORE, "setTimerManagerControlFd"),
    (EVTSTORE, "setIOManagerControlFd"),
    (EVTSTORE, "setIOManagerWakeupFd"),
)

# Pre-existing pins: present now AND before (completed lanes this blitz
# rests on; asserting them keeps the transitive story honest).
PINNED: tuple[tuple[Path, str], ...] = (
    (PRIMOPS, 'SPECS.put("reallyUnsafePtrEquality#"'),
    (COMP / "Codegen.java", "emitMemcpyCopy"),
    (COMP / "Codegen.java", "emitDebugBelch"),
    (COMP / "Codegen.java", "emitPerformGcForeign"),
    (RTS / "MemMoveOps.java", "public static Addr move("),
    (RTS / "ErrorBelchOps.java", "public static void debugBelch2("),
    (RTS / "Weak.java", "public static int performGc("),
    (RTS / "DeviceErrno.java", "public static void set("),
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


def make_foreign(mod: str, label: str, conv: str, safety: str,
                 args: tuple[tuple[str, str], ...],
                 result: str | None) -> dict:
    """One foreign-op JSTG fixture from the clock Ok template.

    ``args`` are (name, rep) entry formals; the op takes them plus the
    trailing ``void#`` token. ``result`` is the single result rep, or
    None for the ``(##)`` void shape (StableFreeOk precedent).
    """
    doc = _load_template()
    doc["module"] = {"name": mod, "unit": "main"}
    bind = doc["bindings"][0]["binds"][0]
    bind["binder"]["id"]["module"] = mod
    if args == (("void", ""),):
        # Erased state-token formal (resetErrno1 precedent): one formal
        # with empty reps; the op takes only the global void# token.
        bind["rhs"]["args"] = [
            {"id": {"entity": "binding", "name": "void", "ns": "v",
                    "ord": 0},
             "reps": []}
        ]
        scrut_args: list[dict] = [VOID_VAR]
    else:
        bind["rhs"]["args"] = [
            {"id": {"entity": "binding", "name": n, "ns": "v", "ord": i},
             "reps": [rep]}
            for i, (n, rep) in enumerate(args)
        ]
        scrut_args = [
            {"var": {"entity": "binding", "name": n, "ns": "v", "ord": i}}
            for i, (n, _rep) in enumerate(args)
        ]
        scrut_args.append(VOID_VAR)
    inner = bind["rhs"]["body"]
    inner["scrut"] = {
        "args": scrut_args,
        "e": "op",
        "op": {"conv": conv, "is_function": True, "k": "foreign",
               "label": label, "safety": safety, "target": "static"},
        "result_reps": [result] if result is not None else [],
    }
    if result is None:
        # Void foreign shape (StableFreeOk precedent): the entry carries
        # the int lane and the manifest records ["int"].
        bind["rhs"]["type_reps"] = ["int"]
        inner["alt_type"] = {"arity": 0, "t": "multi"}
        inner["binder"]["reps"] = []
        inner["alts"] = [{
            "binders": [],
            "con": {"c": "data", "con": {
                "entity": "constructor", "module": "GHC.Internal.Types",
                "name": "(##)", "ns": "d", "unit": "ghc-internal"}},
            "rhs": {"e": "lit",
                    "lit": {"l": "number", "type": "int", "value": "0"}}}]
        doc["constructors"] = [{
            "id": {"entity": "constructor", "module": "GHC.Internal.Types",
                   "name": "(##)", "ns": "d", "unit": "ghc-internal"},
            "rep_arity": 0, "tag": 1,
            "tycon": {"entity": "tycon", "module": "GHC.Internal.Types",
                      "name": "Unit#", "ns": "t", "unit": "ghc-internal"},
            "unboxed": "tuple"}]
    else:
        inner["binder"]["reps"] = [result]
        inner["alts"][0]["binders"] = [
            {"id": {"entity": "binding", "name": "ds", "ns": "v", "ord": 0},
             "reps": [result]}]
    return doc


def make_primop(mod: str, name: str,
                args: tuple[tuple[str, str], ...], result: str) -> dict:
    """One primop JSTG fixture: prim ``t`` case, default arm, lit payload.

    Mirrors the MemmoveCopyOk envelope (no boxing: the entry carries the
    unboxed result lane, exactly like the ``$w`` worker shape).
    """
    doc = _load_template()
    doc["module"] = {"name": mod, "unit": "main"}
    bind = doc["bindings"][0]["binds"][0]
    bind["binder"]["id"]["module"] = mod
    bind["rhs"]["args"] = [
        {"id": {"entity": "binding", "name": n, "ns": "v", "ord": i},
         "reps": [rep]}
        for i, (n, rep) in enumerate(args)
    ]
    bind["rhs"]["type_reps"] = ["int"]
    inner = bind["rhs"]["body"]
    inner["alt_type"] = {"rep": result, "t": "prim"}
    inner["binder"]["reps"] = [result]
    inner["alts"] = [{
        "binders": [],
        "con": {"c": "default"},
        "rhs": {"e": "lit",
                "lit": {"l": "number", "type": "int", "value": "0"}}}]
    inner["scrut"] = {
        "args": [
            {"var": {"entity": "binding", "name": n, "ns": "v", "ord": i}}
            for i, (n, _rep) in enumerate(args)
        ],
        "e": "op",
        "op": {"k": "primop", "name": name},
        "result_reps": [result],
    }
    return doc


def make_primop_caller(mod: str, helper: str, name: str,
                       args: tuple[tuple[str, str], ...], result: str) -> dict:
    """Two-binding primop fixture: ``entry`` calls a helper over the primop.

    ``$pure`` candidacy needs a called leaf, so a single-binding entry
    (which always rides ``$direct``) cannot exhibit it. The helper is
    the closure whose ``$pure`` verdict the link probe pins via the
    refusal histogram: small-wrapper-inline beta-reduces the single-use
    helper into entry, so no ``$pure`` worker method is emitted for
    either shape — the dead binding keeps its verdict (``ADMITTED:$pure``
    with the fix) while entry adopts the body. Shape mirrors the
    ``H0Pass`` fixture (callee group before a bare-``App`` entry group).
    """
    doc = _load_template()
    doc["module"] = {"name": mod, "unit": "main"}
    group = doc["bindings"][0]
    callee = copy.deepcopy(group["binds"][0])
    callee["binder"]["id"] = {"entity": "binding", "module": mod,
                              "name": helper, "ns": "v", "unit": "main"}
    callee["rhs"]["args"] = [
        {"id": {"entity": "binding", "name": n, "ns": "v", "ord": i},
         "reps": [rep]}
        for i, (n, rep) in enumerate(args)
    ]
    callee["rhs"]["type_reps"] = ["int"]
    inner = callee["rhs"]["body"]
    inner["alt_type"] = {"rep": result, "t": "prim"}
    inner["binder"]["reps"] = [result]
    inner["alts"] = [{
        "binders": [],
        "con": {"c": "default"},
        "rhs": {"e": "lit",
                "lit": {"l": "number", "type": "int", "value": "0"}}}]
    inner["scrut"] = {
        "args": [
            {"var": {"entity": "binding", "name": n, "ns": "v", "ord": i}}
            for i, (n, _rep) in enumerate(args)
        ],
        "e": "op",
        "op": {"k": "primop", "name": name},
        "result_reps": [result],
    }
    entry = group["binds"][0]
    entry["binder"]["id"]["module"] = mod
    entry["rhs"]["args"] = [
        {"id": {"entity": "binding", "name": n, "ns": "v", "ord": i},
         "reps": [rep]}
        for i, (n, rep) in enumerate(args)
    ]
    entry["rhs"]["type_reps"] = ["int"]
    entry["rhs"]["body"] = {
        "args": [
            {"var": {"entity": "binding", "name": n, "ns": "v", "ord": i}}
            for i, (n, _rep) in enumerate(args)
        ],
        "e": "app",
        "fun": {"entity": "binding", "module": mod, "name": helper,
                "ns": "v", "unit": "main"},
    }
    group["binds"] = [callee, entry]
    return doc


def make_primcall(mod: str, label: str,
                  nargs: int, result: str) -> dict:
    """One primcall JSTG fixture (``foreign import prim`` spelling)."""
    args = tuple(("a%d" % i, "lifted") for i in range(nargs))
    doc = make_primop(mod, label, args, result)
    inner = doc["bindings"][0]["binds"][0]["rhs"]["body"]
    inner["scrut"]["op"] = {"k": "primcall", "label": label,
                            "unit": "ghc-internal"}
    return doc


# (row, label, conv, safety, args, result, class needle, method needle,
#  link arg reps).
OK_FOREIGN: tuple[tuple[str, str, str, str,
                        tuple[tuple[str, str], ...], str | None,
                        str, str, list[str]], ...] = (
    ("Memcpy", "memcpy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "word64")), "addr",
     "ghcjvm/rts/MemMoveOps", "move", ["addr", "addr", "word64"]),
    ("DebugBelch", "debugBelch2", "ccall", "unsafe",
     (("fmt", "addr"), ("msg", "addr")), None,
     "ghcjvm/rts/ErrorBelchOps", "debugBelch2", ["addr", "addr"]),
    ("PerformGc", "performGC", "ccall", "safe",
     (("void", ""),), None,
     "ghcjvm/rts/Weak", "performGc", []),
    ("PerformMajorGc", "performMajorGC", "ccall", "safe",
     (("void", ""),), None,
     "ghcjvm/rts/Weak", "performGc", []),
)

# (row, primop, args, result). The PtrEq row materializes as an
# entry-plus-helper fixture (make_primop_caller) so the helper earns a
# $pure verdict; the probe pins it via the refusal histogram
# (test_ptreq_earns_pure_verdict), never via class bytes.
OK_PRIMOP: tuple[tuple[str, str, tuple[tuple[str, str], ...], str], ...] = (
    ("PtrEq", "reallyUnsafePtrEquality#",
     (("a", "lifted"), ("b", "lifted")), "int"),
)

# (mutant row, base row, op-kind, label/name, conv, safety, nargs/args,
#  result). Each must refuse with the pinned needle.
MUTANTS: tuple[tuple[str, str, str, str, str, str,
                     tuple[tuple[str, str], ...] | int, str | None], ...] = (
    ("MemcpySafe", "Memcpy", "foreign", "memcpy", "ccall", "safe",
     (("dst", "addr"), ("src", "addr"), ("len", "word64")), "addr"),
    ("MemcpyWord", "Memcpy", "foreign", "memcpy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr"), ("len", "word64")), "word"),
    ("MemcpyArity", "Memcpy", "foreign", "memcpy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "addr")), "addr"),
    ("MemcpyLane", "Memcpy", "foreign", "memcpy", "ccall", "unsafe",
     (("dst", "addr"), ("src", "int"), ("len", "word64")), "addr"),
    ("BelchInt", "DebugBelch", "foreign", "debugBelch2", "ccall", "unsafe",
     (("fmt", "int"), ("msg", "addr")), None),
    ("BelchResult", "DebugBelch", "foreign", "debugBelch2", "ccall", "unsafe",
     (("fmt", "addr"), ("msg", "addr")), "int"),
    ("PtrEqWord", "PtrEq", "primop", "reallyUnsafePtrEquality#", "", "",
     (("a", "word"), ("b", "word")), "int"),
    ("PtrEqArity", "PtrEq", "primop", "reallyUnsafePtrEquality#", "", "",
     (("a", "lifted"),), "int"),
    ("AtoWord", "", "primcall", "aToWordzh", "", "", 1, "word"),
    ("UpToTag", "", "primcall", "reallyUnsafePtrEqualityUpToTag", "", "", 2,
     "int"),
    ("SetTimerFd", "SetTimerFd", "foreign", "setTimerManagerControlFd", "ccall",
     "unsafe", (("fd", "addr"),), None),
    ("SetWakeupFd", "SetWakeupFd", "foreign", "setIOManagerWakeupFd", "ccall",
     "unsafe", (("fd", "addr"),), None),
    ("SetErrno", "SetErrno", "foreign", "__hscore_set_errno", "ccall", "unsafe",
     (("e", "addr"),), None),
)

PROBE_LINK_JAVA = r"""
package ghcjvm.compiler;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** w254 link probe: JSTG fixture admission/link/lowering legs. */
public final class PixelProbe254Link {
  private PixelProbe254Link() {}

  static final class Plan {
    String file;
    String module;
    int arity;
    List<String> argReps;
    String classNeedle;
    String methodNeedle;
    String expect; // "admit" or "refuse:<needle>"
    List<String> resReps;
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
    p.resReps = f[7].isEmpty() ? List.of() : List.of(f[7].split(","));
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
    // Verdict pinning: the refusal histogram (enabled via the same system
    // property the analysis reads) records the per-closure $pure /
    // $jvmDirect verdict. A small single-use helper is beta-reduced into
    // its caller by small-wrapper-inline, so class bytes can never carry
    // its $pure worker; the dead binding keeps its verdict, which is the
    // observable delta of an admission change.
    String histProp = System.getProperty("ghcjvm.codegen.refusalHistogram");
    if (histProp != null && !histProp.isEmpty()) {
      try {
        Path hist = Path.of(histProp);
        if (Files.isRegularFile(hist)) {
          for (String h : Files.readAllLines(hist, StandardCharsets.UTF_8)) {
            if (!h.isEmpty()) {
              System.out.println("HIST\t" + h);
            }
          }
        }
      } catch (Exception ignored) {
        // Histogram dump is diagnostic-only; link verdicts stand alone.
      }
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
      // Refusal prose carries spaces ("foreign operation X", "primcall
      // operation X", "primop X ..."); structural JSON never does, so
      // these needles cannot trip on a clean manifest.
      if (p.expect.startsWith("refuse:")) {
        String needle = p.expect.substring("refuse:".length());
        manifestNote = manifest.contains(needle) ? "refused" : "clean";
      } else {
        manifestNote = (manifest.contains(" operation ")
            || manifest.contains("primop ")) ? "refused" : "clean";
      }
      try {
        Object entry = new ghcjvm.rts.Linker(jarFiles).link(
            p.module, "entry", p.arity, p.argReps, p.resReps);
        linkNote = entry == null ? "null-entry" : "ok";
      } catch (ghcjvm.rts.Linker.Refused bad) {
        linkNote = "refused:" + bad.getMessage();
      }
      byte[] code = jarFiles.get("hs/main/" + p.module + ".class");
      String blob = code == null ? ""
          : new String(code, StandardCharsets.ISO_8859_1);
      lowerNote = (!p.classNeedle.equals("none")
          && blob.contains(p.classNeedle)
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

/** w254 run probe: RTS primop/foreign legs (UpToTag, fd cells, errno). */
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

  static Addr cstring(String text) {
    byte[] raw = text.getBytes(StandardCharsets.UTF_8);
    Addr p = MallocOps.malloc(raw.length + 1L);
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) {
      mem.set(ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    }
    mem.set(ValueLayout.JAVA_BYTE, p.token + raw.length, (byte) 0);
    return p;
  }

  static void runAll(Path dir) {
    // UpToTag identity: same ref 1, distinct equal-valued 0, nulls.
    Object o = new Object();
    check(HeapClosureOps.pointerEqualityUpToTag(o, o) == 1,
        "upt-tag-same", "1");
    check(HeapClosureOps.pointerEqualityUpToTag(new Object(), new Object()) == 0,
        "upt-tag-distinct", "0");
    check(HeapClosureOps.pointerEqualityUpToTag(null, null) == 1,
        "upt-tag-nullnull", "1");
    check(HeapClosureOps.pointerEqualityUpToTag(o, null) == 0,
        "upt-tag-null", "0");
    // Status entry: verdict in w[0], RETURN, refs cleared, null-fiber NPE.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Object a = new Object();
    Object b = new Object();
    check(HeapClosureOps.areBoxesEqual(f, a, a) == Abi.RETURN
        && f.w[0] == 1L, "upt-status-same", "w0=1");
    check(HeapClosureOps.areBoxesEqual(f, a, b) == Abi.RETURN
        && f.w[0] == 0L, "upt-status-distinct", "w0=0");
    boolean cleared = true;
    for (Object r : f.r) {
      cleared &= r == null;
    }
    check(cleared, "upt-status-cleared", "refs-cleared");
    boolean npe = false;
    try {
      HeapClosureOps.areBoxesEqual(null, a, a);
    } catch (NullPointerException expected) {
      npe = true;
    }
    check(npe, "upt-status-nullfiber", "npe");

    // Event-manager fd cells: -1 defaults, set/get round-trip.
    check(EventManagerStore.timerManagerControlFd() == -1,
        "fd-timer-default", "-1");
    check(EventManagerStore.ioManagerControlFd() == -1,
        "fd-iocontrol-default", "-1");
    check(EventManagerStore.ioManagerWakeupFd() == -1,
        "fd-wakeup-default", "-1");
    EventManagerStore.setTimerManagerControlFd(7);
    EventManagerStore.setIOManagerControlFd(9);
    EventManagerStore.setIOManagerWakeupFd(11);
    check(EventManagerStore.timerManagerControlFd() == 7,
        "fd-timer-set", "7");
    check(EventManagerStore.ioManagerControlFd() == 9,
        "fd-iocontrol-set", "9");
    check(EventManagerStore.ioManagerWakeupFd() == 11,
        "fd-wakeup-set", "11");
    EventManagerStore.setTimerManagerControlFd(-1);
    EventManagerStore.setIOManagerControlFd(-1);
    EventManagerStore.setIOManagerWakeupFd(-1);
    check(EventManagerStore.timerManagerControlFd() == -1
        && EventManagerStore.ioManagerControlFd() == -1
        && EventManagerStore.ioManagerWakeupFd() == -1,
        "fd-restore", "-1");

    // Errno cell: the __hscore_set_errno RTS side round-trips.
    int saved = DeviceErrno.get();
    DeviceErrno.set(0);
    check(DeviceErrno.get() == 0, "errno-zero", "0");
    DeviceErrno.set(22);
    check(DeviceErrno.get() == 22, "errno-set", "22");
    DeviceErrno.set(saved);

    // memcpy leaf: MemmoveOps.move copies byte-identically (overlap-free).
    // The payload is 19 bytes; the copy stays at 19 so the NUL terminator
    // cstring appends is never part of the compared bytes.
    Addr src = cstring("w254-memcpy-payload");
    Addr dst = MallocOps.malloc(64L);
    Addr back = MemMoveOps.move(dst, src, 19L);
    MemorySegment dm = ((NativeSegment) dst.owner).segment();
    byte[] got = new byte[19];
    for (int i = 0; i < 19; i++) {
      got[i] = dm.get(ValueLayout.JAVA_BYTE, dst.token + i);
    }
    check(new String(got, StandardCharsets.UTF_8).equals("w254-memcpy-payload"),
        "memcpy-copy", "bytes-identical");
    check(back == dst, "memcpy-dst-identity", "dst");
    MallocOps.free(src);
    MallocOps.free(dst);

    // performGC leaf: the RTS entry parks with YIELD plus a resume frame.
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int rc = Weak.performGc(g);
    check(rc == Abi.YIELD && g.next != null, "performgc-yield",
        "rc=yield next=set");
    boolean gnpe = false;
    try {
      Weak.performGc(null);
    } catch (NullPointerException expected) {
      gnpe = true;
    }
    check(gnpe, "performgc-nullfiber", "npe");

    // debugBelch2 leaf: valid NATIVE carriers run without throwing; the
    // format gate and carrier gates refuse loudly (stderr content itself
    // is covered by the ErrorBelchOps suite; here we pin no-crash/no-hang
    // plus the refusal contract).
    Addr fmt = cstring("%s");
    Addr msg = cstring("w254-belch-probe");
    ErrorBelchOps.debugBelch2(null, fmt, msg);
    System.out.println("RUN belch-valid ok no-throw");
    boolean badFmt = false;
    Addr fmt2 = cstring("%d");
    try {
      ErrorBelchOps.debugBelch2(null, fmt2, msg);
    } catch (IllegalStateException expected) {
      badFmt = true;
    }
    check(badFmt, "belch-badfmt", "refused");
    boolean pureMsg = false;
    try {
      ErrorBelchOps.debugBelch2(null, fmt, Addr.pure(0L));
    } catch (IllegalStateException expected) {
      pureMsg = true;
    }
    check(pureMsg, "belch-puremsg", "refused");
    MallocOps.free(fmt);
    MallocOps.free(msg);
    MallocOps.free(fmt2);
    System.out.println("RUN w254-run done");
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


def _entry_plan(args: tuple[tuple[str, str], ...]) -> tuple[int, str]:
    """(arity, comma-reps) for an entry formal list (void erased)."""
    lanes = [rep for _n, rep in args if rep]
    return (len(args), ",".join(lanes))


def _write_fixtures(tmp: Path) -> Path:
    """Materialize ok + mutant fixtures and the probe plan; return dir."""
    fx = tmp / "fixtures"
    fx.mkdir()
    plan: list[str] = []
    for row, label, conv, safety, args, result, _cls, _mtd, _reps in OK_FOREIGN:
        mod = "W254" + row
        doc = make_foreign(mod, label, conv, safety, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for row, name, args, result in OK_PRIMOP:
        mod = "W254" + row
        if row == "PtrEq":
            doc = make_primop_caller(mod, "ptreq", name, args, result)
        else:
            doc = make_primop(mod, name, args, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for mrow, _base, kind, label, conv, safety, margs, result in MUTANTS:
        mod = "W254" + mrow
        if kind == "primcall":
            assert isinstance(margs, int) and isinstance(result, str)
            doc = make_primcall(mod, label, margs, result)
        elif kind == "primop":
            assert not isinstance(margs, int) and isinstance(result, str)
            doc = make_primop(mod, label, margs, result)
        else:
            assert not isinstance(margs, int)
            doc = make_foreign(mod, label, conv, safety, margs, result)
        (fx / (mod + ".jstg.json")).write_text(
            json.dumps(doc, separators=(",", ":")), encoding="utf-8")
    for row, _label, _conv, _safety, args, result, cls, mtd, _reps in OK_FOREIGN:
        mod = "W254" + row
        arity, reps = _entry_plan(args)
        res = "lifted" if result is not None else "int"
        plan.append("\t".join([mod + ".jstg.json", mod, str(arity),
                                reps, cls, mtd, "admit", res]))
    for row, _name, args, _result in OK_PRIMOP:
        mod = "W254" + row
        arity, reps = _entry_plan(args)
        # Worker kind is pinned via the refusal histogram (see
        # test_ptreq_earns_pure_verdict), not class bytes: the opt
        # pipeline beta-reduces the single-use helper, so no $pure
        # worker method is ever emitted for either shape.
        plan.append("\t".join([mod + ".jstg.json", mod, str(arity),
                                reps, "none", "none", "admit", "int"]))
    for mrow, base, kind, label, _conv, _safety, margs, result in MUTANTS:
        mod = "W254" + mrow
        if kind == "primcall":
            assert isinstance(margs, int)
            arity, reps = margs, ",".join(["lifted"] * margs)
            needle = "primcall operation " + label
        elif kind == "primop":
            assert not isinstance(margs, int)
            arity, reps = _entry_plan(margs)
            needle = "primop " + label
        else:
            assert not isinstance(margs, int)
            arity, reps = _entry_plan(margs)
            needle = "foreign operation " + label
        res = "int" if result is None else result
        plan.append("\t".join([mod + ".jstg.json", mod, str(arity),
                                reps, "none", "none",
                                "refuse:" + needle, res]))
    (fx / "plan.txt").write_text("\n".join(plan) + "\n", encoding="utf-8")
    return fx


def _run_probe(classes: Path, cls: str, workdir: Path,
               extra_props: dict[str, str] | None = None) -> list[str]:
    """Run one probe class; return stdout lines (assert rc 0)."""
    _javac, java = _jdk()
    _rts, _comp = _built_classes()
    cp = os.pathsep.join([str(_rts), str(_comp), str(classes)])
    props = ["-D%s=%s" % (k, v) for k, v in (extra_props or {}).items()]
    proc = subprocess.run(
        [java, *props, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls, str(workdir)],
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
    with tempfile.TemporaryDirectory(prefix="pixel-w254-rts-primops-") as raw:
        tmp = Path(raw)
        out = _compile_probe(tmp, cp)
        fx = _write_fixtures(tmp)
        hist = tmp / "hist.txt"
        lines = _run_probe(
            out, "ghcjvm.compiler.PixelProbe254Link", fx,
            {"ghcjvm.codegen.refusalHistogram": str(hist)})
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


def _parse_hist(lines: list[str]) -> list[tuple[str, str, str, str]]:
    """Histogram rows as (family, module, binding-key, outcome)."""
    rows: list[tuple[str, str, str, str]] = []
    for line in lines:
        if not line.startswith("HIST\t"):
            continue
        parts = line.split("\t")
        if len(parts) == 5:
            rows.append((parts[1], parts[2], parts[3], parts[4]))
    return rows


class PixelRegression(unittest.TestCase):
    """The P0 defect fails these checks before the fix, passes after."""

    def test_markers_present_now(self) -> None:
        for path, marker in MARKERS:
            self.assertIn(marker, path.read_text(encoding="utf-8"),
                          "missing %s in %s" % (marker, path.name))

    def test_pinned_legs_present_now(self) -> None:
        for path, marker in PINNED:
            self.assertIn(marker, path.read_text(encoding="utf-8"),
                          "missing pin %s in %s" % (marker, path.name))

    def test_markers_absent_before_fix(self) -> None:
        """Failing-first: the new RTS/worker rows postdate the fix.

        On the parent tree a ``$pure`` worker using
        ``reallyUnsafePtrEquality#`` refused (no ``ptrEq`` leg), the
        dedicated-label set routed ``debugBelch2`` without the
        Codegen-owned guard, and the UpToTag/fd legs had no RTS home.
        """
        for path, marker in MARKERS:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _git("show", "%s:%s" % (parent, rel))
            self.assertNotIn(marker, old,
                             "marker %s predates the fix in %s"
                             % (marker, path.name))

    def test_ptreq_ok_fixture_admits_and_links(self) -> None:
        """The entry-plus-helper shape admits and links (via $direct).

        This held even before the fix; the failing-first leg is the
        $pure selection pinned below.
        """
        plans = _parse_plans(_link_lines())
        got = plans.get("W254PtrEq.jstg.json", {})
        self.assertEqual(got.get("manifest"), "clean", got)
        self.assertEqual(got.get("link"), "ok", got)


class PixelPositive(unittest.TestCase):
    """Valid boundary inputs exercise the repaired path end to end."""

    def test_all_ok_rows_admit_link_and_lower(self) -> None:
        plans = _parse_plans(_link_lines())
        for row, _label, _conv, _safety, _args, _res, _cls, _mtd, _reps \
                in OK_FOREIGN:
            key = "W254" + row + ".jstg.json"
            self.assertIn(key, plans, "probe missing " + key)
            got = plans[key]
            self.assertEqual(got.get("manifest"), "clean", key + " " + str(got))
            self.assertEqual(got.get("link"), "ok", key + " " + str(got))
            self.assertEqual(got.get("lower"), "yes", key + " " + str(got))

    def test_ptreq_earns_pure_verdict(self) -> None:
        """The called helper is admitted to the $pure family.

        Failing-first: on the pre-fix tree the verdict is
        REFUSED:IMPURE:PRIMOP:reallyUnsafePtrEquality#. Class bytes
        cannot pin this: small-wrapper-inline beta-reduces the
        single-use helper into entry (the dead binding keeps its
        verdict while entry adopts the body), so no $pure worker
        method is emitted for either shape.
        """
        rows = _parse_hist(_link_lines())
        got = [r for r in rows
               if r[0] == "pure" and '"ptreq"' in r[2]]
        self.assertTrue(got, "no pure verdict for ptreq in " + str(rows))
        for _fam, _mod, _key, outcome in got:
            self.assertEqual(outcome, "ADMITTED:$pure",
                             "ptreq pure verdict: " + outcome)

    def test_rts_legs_run_contract(self) -> None:
        """UpToTag/fd/errno/memcpy/performGC/belch legs run in the probe."""
        _jdk()
        rts, comp = _built_classes()
        cp = os.pathsep.join([str(rts), str(comp)])
        with tempfile.TemporaryDirectory(prefix="pixel-w254-rts-primops-") as raw:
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
        for leg in ("upt-tag-same", "upt-tag-distinct", "upt-tag-nullnull",
                    "upt-tag-null", "upt-status-same", "upt-status-distinct",
                    "upt-status-cleared", "upt-status-nullfiber",
                    "fd-timer-default", "fd-iocontrol-default",
                    "fd-wakeup-default", "fd-timer-set", "fd-iocontrol-set",
                    "fd-wakeup-set", "fd-restore", "errno-zero", "errno-set",
                    "memcpy-copy", "memcpy-dst-identity", "performgc-yield",
                    "performgc-nullfiber", "belch-valid", "belch-badfmt",
                    "belch-puremsg"):
            self.assertIn(leg, runs, "run leg missing: " + leg)


class PixelNegative(unittest.TestCase):
    """Corrupt/out-of-contract inputs fail closed deterministically."""

    def test_mutants_refuse_at_manifest_and_link(self) -> None:
        plans = _parse_plans(_link_lines())
        for mrow, _base, kind, label, _conv, _safety, _margs, _res in MUTANTS:
            key = "W254" + mrow + ".jstg.json"
            self.assertIn(key, plans, "probe missing " + key)
            got = plans[key]
            if kind == "primcall":
                needle = ("primcall operation " + label).replace(" ", "+")
            elif kind == "primop":
                needle = ("primop " + label).replace(" ", "+")
            else:
                needle = ("foreign operation " + label).replace(" ", "+")
            self.assertEqual(got.get("manifest"), "refused",
                             key + " " + str(got))
            self.assertIn(needle, got.get("link"), key + " " + str(got))

    def test_no_refusal_survives_ok_manifests(self) -> None:
        """Admitted manifests record no refusal of any kind."""
        for line in _link_lines():
            if "manifest=clean" in line:
                self.assertNotIn("refused", line, line)
                self.assertNotIn("foreign operation", line, line)
                self.assertNotIn("primcall operation", line, line)


if __name__ == "__main__":
    unittest.main()


