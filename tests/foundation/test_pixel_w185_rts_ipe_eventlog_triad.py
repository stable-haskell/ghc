# SPDX-License-Identifier: Apache-2.0
"""Pixel W185 JVM RTS IPE + startup/event-log triad.

Cluster (``testsuite-pixel`` JVM RTS slice, owned: ``jvm/rts/src/ghcjvm/rts/``
``IpeOps.java`` / ``IpeRegistry.java`` / ``StartupEvents.java`` /
``SymbolDictionaryEvent.java`` plus this module): upstream GHC testsuite
``rts/ipe/ipeMap`` + ``rts/ipe/T24005`` (IPE map publication, lookup
materialization, and malformed-entry handling) and the startup/event-logging
pair ``InitEventLogging`` + ``GcStaticPointers`` (deterministic event-log
init at startup; storage-only provenance that survives Java GC).

Gaps fixed (all inside the four owned files):

* ``IpeRegistry.publish`` validated fields only through
  ``StackDecodeItbl.encodeCString``: a null field died with a bare
  ``NullPointerException("null CString")`` naming no field, and an unpaired
  surrogate died with a bare ``IllegalArgumentException`` naming no field.
  Both now refuse loudly as field-named ``IllegalStateException``
  (``REFUSED: publishIPE field <name> ...``) via ``encodeField`` (see
  Note [IPE field refusal shape]), before anything is built or stored.
  Empty strings and embedded NULs stay legal: the former is the explicit
  unknown marker, the latter truncates at native peek by faithful C
  semantics (both pinned by the existing ``IpeCheck`` legs).
* ``IpeOps.publishThunkPapIpe`` silently dropped a non-null PAP name while
  publishing the fixed generic ``PAP/PAP`` entry: per-value PAP provenance
  vanished without a sound. A non-null PAP name now refuses loudly.
* ``StartupEvents`` had no startup entry for the user-event log: the
  ``TraceSink`` gate was only flippable ad hoc, so no deterministic
  ``initEventLogging`` step existed. ``initEventLogging(boolean)`` now sets
  the gate deterministically (same input, same gate; repeat calls no-op).
* ``SymbolDictionaryEvent`` had no fail-closed construction: a synthetic
  ``0L`` ID or a null string reached the JFR stream unchecked.
  ``create(...)`` refuses both (see Note [Symbol dictionary entry shape])
  and ``emitIfEnabled(...)`` validates identically, then commits only when
  a recording arms the event (``false`` otherwise, nothing committed).

INV-QUAL-007 triad mapping (all legs live in this module plus a throwaway
``/tmp`` probe that is never committed):

* regression: pre-fix syntheses (raw ``encodeCString`` calls back in
  ``IpeRegistry``, the PAP-name guard excised from ``IpeOps``,
  ``initEventLogging`` / ``create`` / ``emitIfEnabled`` removed) fail the
  source predicates, and the same probe goes red at runtime over the
  pre-fix overlays (unnamed ``NullPointerException`` /
  ``IllegalArgumentException`` where a field-named refusal belongs, silent
  PAP-name accept, ``NoSuchMethodError`` on the missing entries) while the
  fixed tree runs the probe green end to end.
* positive (+): the fixed sources carry exactly one definition each of
  Note [IPE field refusal shape] and Note [Symbol dictionary entry shape]
  with ``See`` references at the use sites; the probe passes every valid
  leg (publish/lookup roundtrip with empty fields, idempotent republish,
  deterministic re-lookup bytes, post-``System.gc()`` hit, THUNK
  descriptor-identity publication, ``initEventLogging`` toggle/idempotence/
  restore, symbol factory roundtrip with empty fields, disabled-record
  ``emitIfEnabled`` answering ``false``).
* negative (-): malformed inputs fail closed deterministically at runtime
  (null field and lone surrogate refuse with the field name, conflicting
  entry refuses with the stored entry intact, unknown/foreign/closed keys
  refuse at publish and miss without touching the out buffer, non-null PAP
  name / bad kind / null THUNK name refuse, null schedulers refuse,
  null symbol strings and synthetic ``0L`` refuse), and every refusal
  stores or commits nothing.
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
SCRIPTS = ROOT / "scripts"

IPEOPS = ROOT / "jvm/rts/src/ghcjvm/rts/IpeOps.java"
IPEREG = ROOT / "jvm/rts/src/ghcjvm/rts/IpeRegistry.java"
STARTUP = ROOT / "jvm/rts/src/ghcjvm/rts/StartupEvents.java"
SYMDICT = ROOT / "jvm/rts/src/ghcjvm/rts/SymbolDictionaryEvent.java"

NOTE_IPE = "IPE field refusal shape"
NOTE_SYM = "Symbol dictionary entry shape"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"

_PINNED_JAVA_HOME = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    "/Library/Java/JavaVirtualMachines/temurin-25.jdk/Contents/Home")


def _resolve_tool(name: str) -> str | None:
    jh = os.environ.get("JAVA_HOME")
    if jh:
        cand = Path(jh) / "bin" / name
        if cand.is_file():
            return str(cand)
    pinned = _PINNED_JAVA_HOME / "bin" / name
    if pinned.is_file():
        return str(pinned)
    return shutil.which(name)


JAVA = _resolve_tool("java")
JAVAC = _resolve_tool("javac")


def _load(name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

PROBE = r"""// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Throwaway runtime probe for the w185 triad (never committed): exercises the
 * fixed IPE publish/lookup, THUNK/PAP, startup event-log init, and symbol
 * dictionary legs against the built RTS, or against pre-fix overlays shadowing
 * it first on the classpath. Prints "ok <name>" per leg and
 * "w185-probe <n> ok" at the end; a failed leg prints "FAIL <name>: <detail>"
 * and the run exits 1.
 */
public final class W185Probe {
  private W185Probe() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      FAILURES.add(name);
      System.out.println(
          "FAIL " + name + ": expected " + type.getSimpleName() + " got " + failure);
      return;
    }
    FAILURES.add(name);
    System.out.println("FAIL " + name + ": expected " + type.getSimpleName() + ", nothing thrown");
  }

  private static byte[] snapAll(NativeSegment seg) {
    byte[] out = new byte[(int) seg.byteSize()];
    for (int i = 0; i < out.length; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  private static byte[] rawBytes(Addr addr, int len) {
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = addr.readInt8Off(i);
    }
    return out;
  }

  /**
   * Builds one single-frame fiber, snapshots it, and returns {struct, key}.
   * Payload pushes match the frame's declared extents exactly (mirrors the
   * pinned IpeCheck key builder; synthetic vectors only, no provenance
   * claims).
   */
  private static Addr[] keyPair(Info frameInfo) throws Throwable {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    if (!f.reserve(frameInfo.wordSlots, frameInfo.refSlots + 1)) {
      throw new AssertionError("reserve failed for " + frameInfo.name);
    }
    for (int i = 0; i < frameInfo.wordSlots; i++) {
      f.pushW(0x1000L + i);
    }
    for (int i = 0; i < frameInfo.refSlots; i++) {
      f.pushR(new Object());
    }
    f.pushInfo(frameInfo);
    StackClone.Snapshot snap = StackClone.snapshot(f);
    StackClone.Segment seg = snap.segment(0);
    Fiber rf = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    rf.pushInfo(Stop.frame(0, 1));
    StackDecodeItbl.getInfoTableAddrs(rf, seg, 0);
    return new Addr[] {(Addr) rf.r[0], (Addr) rf.r[1]};
  }

  private static final String[] FIELDS = {
    "syn-w185-table", "SynTyDesc", "", "syn-unit-185", "Syn.Mod.W185", "Syn185.hs", "1:2-3:4"
  };
  private static final int DESC = 0x1AE5;

  private static Addr k1;
  private static Addr k2;

  private static void publishK1() {
    IpeRegistry.publish(
        k1, FIELDS[0], FIELDS[1], FIELDS[2], FIELDS[3], FIELDS[4], FIELDS[5], FIELDS[6], DESC);
  }

  private static void ipeRoundTrip() throws Throwable {
    Addr[] pair = keyPair(Stop.frame(0, 1));
    k1 = pair[1];
    check("ipe-key-resolves", StackDecodeItbl.lookupImageByKey(k1) != null, "key missed");
    publishK1();
    check("ipe-publish", true, "");
    String[] copy = new String[FIELDS.length];
    for (int i = 0; i < copy.length; i++) {
      copy[i] = new String(FIELDS[i]);
    }
    IpeRegistry.publish(
        k1, copy[0], copy[1], copy[2], copy[3], copy[4], copy[5], copy[6], DESC);
    check("ipe-idempotent", true, "");
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr buf = out.addr(0);
      check("ipe-hit", IpeOps.lookup(k1, buf), "miss");
      check(
          "ipe-desc",
          buf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == DESC
              && buf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC + 4) == 0,
          "desc word moved");
      Addr label = buf.readAddrOff(IpeOps.OFF_LABEL / 8);
      byte[] expectLabel = StackDecodeItbl.encodeCString(FIELDS[2]);
      check(
          "ipe-empty-label-exact",
          Arrays.equals(rawBytes(label, expectLabel.length), expectLabel),
          "empty label image moved");
      check("ipe-relookup-hits", IpeOps.lookup(k1, buf), "second miss");
      Addr labelAgain = buf.readAddrOff(IpeOps.OFF_LABEL / 8);
      check("ipe-relookup-hits-again", IpeOps.lookup(k1, buf), "third miss");
      Addr labelThird = buf.readAddrOff(IpeOps.OFF_LABEL / 8);
      // Snapshots are private per lookup (fresh cells, distinct addresses);
      // determinism is equal field bytes, never equal raw words.
      check(
          "ipe-deterministic-bytes",
          Arrays.equals(rawBytes(labelAgain, expectLabel.length), expectLabel)
              && Arrays.equals(rawBytes(labelThird, expectLabel.length), expectLabel),
          "hit field bytes moved between lookups");
    }
    // Storage-only entries survive Java GC (GcStaticPointers leg).
    System.gc();
    System.gc();
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr buf = out.addr(0);
      check("ipe-post-gc-hit", IpeOps.lookup(k1, buf), "miss after gc");
      Addr label = buf.readAddrOff(IpeOps.OFF_LABEL / 8);
      byte[] expectLabel = StackDecodeItbl.encodeCString(FIELDS[2]);
      check(
          "ipe-post-gc-bytes",
          buf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == DESC
              && Arrays.equals(rawBytes(label, expectLabel.length), expectLabel),
          "image moved across gc");
    }
    // Miss legs leave the out buffer byte-identical.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      byte[] before = snapAll(out);
      try (NativeSegment foreign = new NativeSegment(32)) {
        check(
            "ipe-miss-unknown",
            !IpeOps.lookup(foreign.addr(16), out.addr(0)),
            "unknown owner hit");
      }
      check(
          "ipe-miss-untouched",
          Arrays.equals(before, snapAll(out)),
          "miss wrote the out buffer");
    }
  }

  private static void ipeRefusals() throws Throwable {
    Addr[] pair = keyPair(Stop.frame(1, 1));
    k2 = pair[1];
    expect(
        "ipe-null-tableName-refuses",
        IllegalStateException.class,
        () -> IpeRegistry.publish(k2, null, FIELDS[1], FIELDS[2], FIELDS[3],
            FIELDS[4], FIELDS[5], FIELDS[6], DESC));
    try {
      IpeRegistry.publish(k2, null, FIELDS[1], FIELDS[2], FIELDS[3],
          FIELDS[4], FIELDS[5], FIELDS[6], DESC);
      check("ipe-null-names-field", false, "no throw");
    } catch (RuntimeException refused) {
      check(
          "ipe-null-names-field",
          refused instanceof IllegalStateException
              && refused.getMessage() != null
              && refused.getMessage().contains("tableName"),
          String.valueOf(refused));
    }
    final String lone = "v-" + Character.toString((char) 0xD800) + "-ok";
    expect(
        "ipe-lone-surrogate-refuses",
        IllegalStateException.class,
        () -> IpeRegistry.publish(k2, FIELDS[0], lone, FIELDS[2], FIELDS[3],
            FIELDS[4], FIELDS[5], FIELDS[6], DESC));
    try {
      IpeRegistry.publish(k2, FIELDS[0], lone, FIELDS[2], FIELDS[3],
          FIELDS[4], FIELDS[5], FIELDS[6], DESC);
      check("ipe-surrogate-names-field", false, "no throw");
    } catch (RuntimeException refused) {
      check(
          "ipe-surrogate-names-field",
          refused instanceof IllegalStateException
              && refused.getMessage() != null
              && refused.getMessage().contains("tyDesc"),
          String.valueOf(refused));
    }
    // Refused publishes store nothing: the fresh key still misses.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      check("ipe-refused-no-entry", !IpeOps.lookup(k2, out.addr(0)), "refused entry stored");
    }
    // Conflicting entry refuses and the stored entry is unchanged.
    String[] conflict = FIELDS.clone();
    conflict[2] = "conflicting-label";
    expect(
        "ipe-conflict-refuses",
        IllegalStateException.class,
        () -> IpeRegistry.publish(k1, conflict[0], conflict[1], conflict[2],
            conflict[3], conflict[4], conflict[5], conflict[6], DESC));
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr buf = out.addr(0);
      check("ipe-post-conflict-hits", IpeOps.lookup(k1, buf), "miss after refused conflict");
      Addr label = buf.readAddrOff(IpeOps.OFF_LABEL / 8);
      byte[] expectLabel = StackDecodeItbl.encodeCString(FIELDS[2]);
      check(
          "ipe-post-conflict-intact",
          Arrays.equals(rawBytes(label, expectLabel.length), expectLabel),
          "stored entry moved under refused conflict");
    }
  }

  private static void thunkPap() throws Throwable {
    Addr pap = StackDecodeItbl.papKeyAddr();
    check("pap-key-resolves", StackDecodeItbl.lookupImageByKey(pap) != null, "pap key missed");
    expect(
        "pap-name-refuses",
        IllegalArgumentException.class,
        () -> IpeOps.publishThunkPapIpe(pap, Abi.PAP, "bogus-per-value-name",
            ThunkPapLayout.TAG_PAP));
    IpeOps.publishThunkPapIpe(pap, Abi.PAP, null, ThunkPapLayout.TAG_PAP);
    check("pap-null-idempotent", true, "");
    Addr[] pair = keyPair(Stop.frame(3, 0));
    final Addr k = pair[1];
    expect(
        "thunkpap-bad-kind-refuses",
        IllegalArgumentException.class,
        () -> IpeOps.publishThunkPapIpe(k, 999, "x", 0));
    expect(
        "thunk-null-name-refuses",
        NullPointerException.class,
        () -> IpeOps.publishThunkPapIpe(k, Abi.THUNK, null, 11));
    IpeOps.publishThunkPapIpe(k, Abi.THUNK, "syn-thunk-desc", 11);
    check("thunk-published", true, "");
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr buf = out.addr(0);
      check("thunk-hit", IpeOps.lookup(k, buf), "thunk miss");
      byte[] expectName = StackDecodeItbl.encodeCString("syn-thunk-desc");
      Addr table = buf.readAddrOff(IpeOps.OFF_TABLE_NAME / 8);
      Addr label = buf.readAddrOff(IpeOps.OFF_LABEL / 8);
      check(
          "thunk-descriptor-identity",
          Arrays.equals(rawBytes(table, expectName.length), expectName)
              && Arrays.equals(rawBytes(label, expectName.length), expectName),
          "tableName/label diverged from descriptor name");
      byte[] expectEmpty = StackDecodeItbl.encodeCString("");
      Addr ty = buf.readAddrOff(IpeOps.OFF_TY_DESC / 8);
      check(
          "thunk-unknown-empty",
          Arrays.equals(rawBytes(ty, expectEmpty.length), expectEmpty),
          "unknown field not empty");
    }
  }

  private static void startup() throws Exception {
    boolean was = TraceSink.isEnabled();
    StartupEvents.initEventLogging(true);
    check("startup-init-enables", TraceSink.isEnabled(), "gate off after init(true)");
    StartupEvents.initEventLogging(true);
    check("startup-init-idempotent", TraceSink.isEnabled(), "gate moved on repeat enable");
    StartupEvents.initEventLogging(false);
    check("startup-init-disables", !TraceSink.isEnabled(), "gate on after init(false)");
    StartupEvents.initEventLogging(was);
    check("startup-init-restores", TraceSink.isEnabled() == was, "restore failed");
    expect(
        "startup-attach-null",
        NullPointerException.class,
        () -> StartupEvents.attach(null));
    expect(
        "startup-timers-null",
        NullPointerException.class,
        () -> StartupEvents.attachTimers(null));
    expect(
        "startup-nio-null",
        NullPointerException.class,
        () -> StartupEvents.attachNio(null));
  }

  private static void symbols() {
    SymbolDictionaryEvent ev = SymbolDictionaryEvent.create(
        7L, "base", "Data.List", "foldl", "Data/List.hs:142:1", "H_mstg:9f2c");
    check(
        "symbol-fields",
        ev.costCenterId == 7L
            && "base".equals(ev.unit)
            && "Data.List".equals(ev.module)
            && "foldl".equals(ev.binder)
            && "Data/List.hs:142:1".equals(ev.srcSpan)
            && "H_mstg:9f2c".equals(ev.semanticHash),
        "fields moved");
    SymbolDictionaryEvent empty =
        SymbolDictionaryEvent.create(9L, "", "", "", "", "");
    check(
        "symbol-empty-legal",
        "".equals(empty.unit)
            && "".equals(empty.module)
            && "".equals(empty.binder)
            && "".equals(empty.srcSpan)
            && "".equals(empty.semanticHash),
        "empty unknown marker refused");
    expect(
        "symbol-null-refuses",
        NullPointerException.class,
        () -> SymbolDictionaryEvent.create(7L, null, "m", "b", "s", "h"));
    try {
      SymbolDictionaryEvent.create(7L, null, "m", "b", "s", "h");
      check("symbol-null-names-field", false, "no throw");
    } catch (RuntimeException missing) {
      check(
          "symbol-null-names-field",
          missing instanceof NullPointerException
              && missing.getMessage() != null
              && missing.getMessage().contains("unit"),
          String.valueOf(missing));
    }
    expect(
        "symbol-synthetic-refuses",
        IllegalArgumentException.class,
        () -> SymbolDictionaryEvent.create(0L, "u", "m", "b", "s", "h"));
    check(
        "symbol-emit-disabled",
        !SymbolDictionaryEvent.emitIfEnabled(
            7L, "base", "Data.List", "foldl", "Data/List.hs:142:1", "H_mstg:9f2c"),
        "committed without an armed recording");
  }

  public static void main(String[] args) throws Throwable {
    ipeRoundTrip();
    ipeRefusals();
    thunkPap();
    startup();
    symbols();
    if (!FAILURES.isEmpty()) {
      System.out.println("w185-probe FAILURES: " + FAILURES);
      System.exit(1);
    }
    System.out.println("w185-probe " + checks + " ok");
  }
}
"""


def _ipe_registry_predicate(source: str) -> bool:
    """True when publish routes every field through the fail-closed guard."""
    fields = ("tableName", "tyDesc", "label", "unitId", "module", "srcFile", "srcSpan")
    return all('encodeField(%s, "%s")' % (f, f) in source for f in fields)


def _ipe_ops_predicate(source: str) -> bool:
    """True when a non-null PAP name refuses instead of dropping silently."""
    return "throw refusePapName();" in source


def _startup_predicate(source: str) -> bool:
    """True when the deterministic event-log init entry exists."""
    return "public static void initEventLogging(boolean enable)" in source


def _symbol_predicate(source: str) -> bool:
    """True when the fail-closed factory and deterministic emitter exist."""
    return (
        "public static SymbolDictionaryEvent create(" in source
        and "public static boolean emitIfEnabled(" in source)


def _pre_fix_iregistry(source: str) -> str:
    """Replay raw encodeCString calls (unnamed refusals) back into publish."""
    replay = source
    for field in ("tableName", "tyDesc", "label", "unitId", "module", "srcFile", "srcSpan"):
        fixed = 'encodeField(%s, "%s")' % (field, field)
        if fixed not in replay:
            raise AssertionError(
                "encodeField call for %s changed; update the synthesis replay" % field)
        replay = replay.replace(
            fixed, "StackDecodeItbl.encodeCString(%s)" % field, 1)
    if _ipe_registry_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


_PAP_GUARD_SPAN = """\
      if (name != null) {
        // See Note [IPE Lookup Cold-Refusal Outlining].
        throw refusePapName();
      }
"""


def _pre_fix_ipeops(source: str) -> str:
    """Excise the PAP-name guard so a per-value name drops silently again."""
    if _PAP_GUARD_SPAN not in source:
        raise AssertionError("PAP-name guard span changed; update the synthesis replay")
    replay = source.replace(_PAP_GUARD_SPAN, "", 1)
    if _ipe_ops_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


def _pre_fix_startup(source: str) -> str:
    """Rename the init entry away so the probe hits a missing entry."""
    fixed = "public static void initEventLogging(boolean enable)"
    if fixed not in source:
        raise AssertionError("initEventLogging signature changed; update the synthesis replay")
    replay = source.replace(fixed, "public static void removedInitEventLogging(boolean enable)", 1)
    if _startup_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


def _pre_fix_symbol(source: str) -> str:
    """Rename the factory/emitter away so the probe hits missing entries."""
    replay = source
    for fixed, removed in (
        ("public static SymbolDictionaryEvent create(",
         "public static SymbolDictionaryEvent removedCreate("),
        ("public static boolean emitIfEnabled(",
         "public static boolean removedEmitIfEnabled("),
        ("        create(costCenterId, unit, module, binder, srcSpan, semanticHash);",
         "        removedCreate(costCenterId, unit, module, binder, srcSpan, semanticHash);"),
    ):
        if fixed not in replay:
            raise AssertionError(
                "symbol entry point changed (%s); update the synthesis replay" % fixed)
        replay = replay.replace(fixed, removed, 1)
    if _symbol_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


def _compile_probe(workdir: Path, rts_classes: Path) -> Path:
    """Compile the throwaway probe against the built RTS with strict lints."""
    srcdir = workdir / "probe-src" / "ghcjvm" / "rts"
    srcdir.mkdir(parents=True, exist_ok=True)
    outdir = workdir / "probe-classes"
    outdir.mkdir(parents=True, exist_ok=True)
    src = srcdir / "W185Probe.java"
    src.write_text(PROBE, encoding="utf-8")
    proc = subprocess.run(
        [JAVAC, "-Xlint:all", "-Werror", "-d", str(outdir),
         "-cp", str(rts_classes), str(src)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError("probe javac failed:\n" + proc.stdout + proc.stderr)
    return outdir


def _compile_overlays(workdir: Path, rts_classes: Path, replays: dict[str, str]) -> Path:
    """Compile pre-fix overlays shadowing the built RTS (strict lints)."""
    srcdir = workdir / "overlay-src"
    srcdir.mkdir(parents=True, exist_ok=True)
    outdir = workdir / "overlay-classes"
    outdir.mkdir(parents=True, exist_ok=True)
    files = []
    for name, text in replays.items():
        src = srcdir / name
        src.write_text(text, encoding="utf-8")
        files.append(str(src))
    proc = subprocess.run(
        [JAVAC, "-Xlint:all", "-Werror", "-d", str(outdir),
         "-cp", str(rts_classes)] + files,
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError("overlay javac failed:\n" + proc.stdout + proc.stderr)
    return outdir


def _run_probe(classpath: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [JAVA, "-Xmx1g", "-Xverify:all", "-cp", classpath, "ghcjvm.rts.W185Probe"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)


class PixelW185RtsIpeEventlogTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [p for p in (RTS, RTS_TEST) if not p.exists()]
        if missing or not JAVA or not JAVAC:
            raise unittest.SkipTest(
                "missing build inputs (run $MAKE rts-build-fast "
                "rts-test-build-fast): %s" % missing)
        cls.ireg = IPEREG.read_text(encoding="utf-8")
        cls.ipeops = IPEOPS.read_text(encoding="utf-8")
        cls.startup = STARTUP.read_text(encoding="utf-8")
        cls.symdict = SYMDICT.read_text(encoding="utf-8")

    def test_regression_predicates_fail_prefixed_pass_fixed(self):
        """Pre-fix syntheses fail every predicate; fixed sources pass all."""
        self.assertFalse(_ipe_registry_predicate(_pre_fix_iregistry(self.ireg)))
        self.assertTrue(_ipe_registry_predicate(self.ireg))
        self.assertFalse(_ipe_ops_predicate(_pre_fix_ipeops(self.ipeops)))
        self.assertTrue(_ipe_ops_predicate(self.ipeops))
        self.assertFalse(_startup_predicate(_pre_fix_startup(self.startup)))
        self.assertTrue(_startup_predicate(self.startup))
        self.assertFalse(_symbol_predicate(_pre_fix_symbol(self.symdict)))
        self.assertTrue(_symbol_predicate(self.symdict))

    def test_regression_runtime_red_then_green(self):
        """Probe goes red over pre-fix overlays, green over the fixed tree."""
        with tempfile.TemporaryDirectory(prefix="w185-") as tmp:
            workdir = Path(tmp)
            probe = _compile_probe(workdir, RTS)
            overlays = _compile_overlays(workdir, RTS, {
                "IpeRegistry.java": _pre_fix_iregistry(self.ireg),
                "IpeOps.java": _pre_fix_ipeops(self.ipeops),
                "StartupEvents.java": _pre_fix_startup(self.startup),
                "SymbolDictionaryEvent.java": _pre_fix_symbol(self.symdict),
            })
            red = _run_probe(
                str(probe) + os.pathsep + str(overlays)
                + os.pathsep + str(RTS) + os.pathsep + str(RTS_TEST))
        self.assertNotEqual(
            red.returncode, 0,
            "pre-fix overlays must fail:\n" + red.stdout + red.stderr)
        for leg in ("FAIL ipe-null-tableName-refuses",
                    "FAIL ipe-lone-surrogate-refuses",
                    "FAIL pap-name-refuses"):
            with self.subTest(leg=leg):
                self.assertIn(leg, red.stdout)
        green = _run_probe(
            str(_compile_probe(Path(tempfile.mkdtemp(prefix="w185-green-")), RTS))
            + os.pathsep + str(RTS) + os.pathsep + str(RTS_TEST))
        self.assertEqual(
            green.returncode, 0,
            "fixed tree must pass:\n" + green.stdout + green.stderr)
        self.assertIn("w185-probe", green.stdout)

    def test_positive_note_discipline(self):
        """Exactly one definition per new Note with See references at uses."""
        for path, rel, title, minimum_refs in (
            (IPEREG, "jvm/rts/src/ghcjvm/rts/IpeRegistry.java", NOTE_IPE, 2),
            (SYMDICT, "jvm/rts/src/ghcjvm/rts/SymbolDictionaryEvent.java", NOTE_SYM, 2),
        ):
            with self.subTest(note=title):
                defs, refs = lint.scan_notes(path, rel, ".java")
                mine_defs = [d for d in defs if d["title"] == title]
                mine_refs = [r for r in refs if r["title"] == title]
                self.assertEqual(
                    len(mine_defs), 1,
                    "expected exactly one Note [%s], got %s" % (title, mine_defs))
                self.assertGreaterEqual(
                    len(mine_refs), minimum_refs,
                    "expected See references for Note [%s], got %s" % (title, mine_refs))

    def test_positive_boundary_shape(self):
        """Guards cover every field; raw paths and silent drops are gone."""
        for field in ("tableName", "tyDesc", "label", "unitId", "module", "srcFile", "srcSpan"):
            with self.subTest(field=field):
                self.assertIn('encodeField(%s, "%s")' % (field, field), self.ireg)
        self.assertEqual(
            self.ireg.count("StackDecodeItbl.encodeCString"), 1,
            "publish must encode only through encodeField")
        self.assertIn(
            'throw new IllegalStateException("REFUSED: publishIPE field " + field + " is null")',
            self.ireg)
        self.assertIn("not IPE-encodable: ", self.ireg)
        self.assertIn(
            'Objects.requireNonNull(name, "null THUNK descriptor name")', self.ipeops)
        self.assertIn("takes no PAP name", self.ipeops)
        self.assertIn("TraceSink.setEnabled(enable);", self.startup)
        for field in ("unit", "module", "binder", "srcSpan", "semanticHash"):
            with self.subTest(symbol_field=field):
                self.assertIn('"null SymbolDictionary %s"' % field, self.symdict)
        self.assertIn("needs a nonzero cost-center ID", self.symdict)
        self.assertIn("if (!ev.isEnabled()) {", self.symdict)

    def test_positive_probe_green(self):
        """Probe passes every valid leg end to end on the fixed tree."""
        with tempfile.TemporaryDirectory(prefix="w185-pos-") as tmp:
            probe = _compile_probe(Path(tmp), RTS)
            proc = _run_probe(
                str(probe) + os.pathsep + str(RTS) + os.pathsep + str(RTS_TEST))
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for leg in ("ok ipe-publish",
                    "ok ipe-idempotent",
                    "ok ipe-hit",
                    "ok ipe-deterministic-bytes",
                    "ok ipe-post-gc-hit",
                    "ok ipe-post-gc-bytes",
                    "ok thunk-descriptor-identity",
                    "ok startup-init-enables",
                    "ok startup-init-idempotent",
                    "ok startup-init-restores",
                    "ok symbol-fields",
                    "ok symbol-empty-legal",
                    "ok symbol-emit-disabled"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout)

    def test_negative_probe_refusals(self):
        """Malformed inputs fail closed with named refusals, storing nothing."""
        with tempfile.TemporaryDirectory(prefix="w185-neg-") as tmp:
            probe = _compile_probe(Path(tmp), RTS)
            proc = _run_probe(
                str(probe) + os.pathsep + str(RTS) + os.pathsep + str(RTS_TEST))
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for leg in ("ok ipe-null-tableName-refuses",
                    "ok ipe-null-names-field",
                    "ok ipe-lone-surrogate-refuses",
                    "ok ipe-surrogate-names-field",
                    "ok ipe-refused-no-entry",
                    "ok ipe-conflict-refuses",
                    "ok ipe-post-conflict-intact",
                    "ok ipe-miss-unknown",
                    "ok ipe-miss-untouched",
                    "ok pap-name-refuses",
                    "ok thunkpap-bad-kind-refuses",
                    "ok thunk-null-name-refuses",
                    "ok startup-attach-null",
                    "ok startup-timers-null",
                    "ok startup-nio-null",
                    "ok symbol-null-refuses",
                    "ok symbol-null-names-field",
                    "ok symbol-synthetic-refuses"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout)

    def test_lane_owns_only_its_files(self):
        """This lane's diff stays inside its five owned files."""
        allowed = {
            "jvm/rts/src/ghcjvm/rts/IpeOps.java",
            "jvm/rts/src/ghcjvm/rts/IpeRegistry.java",
            "jvm/rts/src/ghcjvm/rts/StartupEvents.java",
            "jvm/rts/src/ghcjvm/rts/SymbolDictionaryEvent.java",
            "tests/foundation/test_pixel_w185_rts_ipe_eventlog_triad.py",
        }
        owned_dirty = subprocess.run(
            ["git", "status", "--short", "-uno", "--", *sorted(allowed)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(owned_dirty.returncode, 0, owned_dirty.stderr)
        if not owned_dirty.stdout.strip():
            # Already committed on history: verify the introducing commit scope.
            for title in (NOTE_IPE, NOTE_SYM):
                with self.subTest(note=title):
                    commit = subprocess.run(
                        ["git", "log", "-n", "1", "--name-only", "--format=",
                         "-S", "Note [%s]" % title, "--",
                         "jvm/rts/src/ghcjvm/rts/IpeRegistry.java",
                         "jvm/rts/src/ghcjvm/rts/SymbolDictionaryEvent.java"],
                        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
                    self.assertEqual(commit.returncode, 0, commit.stderr)
                    lines = [p.strip() for p in commit.stdout.splitlines() if p.strip()]
                    self.assertTrue(
                        lines, "expected commit introducing Note [%s]" % title)
                    for path in lines:
                        self.assertIn(
                            path, allowed,
                            "lane w185 owns only its five files, found: %s" % path)
            return
        proc = subprocess.run(
            ["git", "status", "--short", "-uno"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for line in proc.stdout.splitlines():
            path = line.strip().split()[-1]
            self.assertIn(
                path, allowed,
                "lane w185 owns only its five files, found: %s" % line)


if __name__ == "__main__":
    unittest.main()

