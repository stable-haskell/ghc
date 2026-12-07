# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w193-03 stable-pointer fail-closed slice.

``StableNameFamily``, ``StablePtrFamily`` and ``StablePtrCellFamily``
emitters previously dereferenced the ``CodeBuilder``/slot arrays raw: a
null builder or null slot array escaped as a bare ``NullPointerException``
and a short slot array as the JVM's own bounds refusal, neither naming
the offending primop. ``StablePtrCellFamily`` had no guard at all. On the
RTS side ``StableTable.mkPtr`` accepted a null referent (surfacing as a
far NPE at ``deRef``) and installed entries with a plain ``put`` that
would silently overwrite a live entry on an id-allocation race.

* Regression: every emitter row refuses null builders, null slot
  arrays, off-arity slots and negative slots with an op-naming
  ``IllegalArgumentException``; the table refuses null ``mkPtr``/``mkName``
  referents and stale ``deRef``/``free`` ids (double-free included).
* Positive (+): valid physical arities emit byte-identical bodies; live
  ``mkPtr``/``deRef``/``free`` and ``mkName``/``stableNameToInt`` round
  trips hold; concurrent ``mkPtr`` storms mint unique ids that all
  dereference coherently.
* Negative (-): oversized/empty slot shapes, non-carrier and foreign-table
  carriers, non-``StableName`` ``stableNameToInt#`` inputs, and
  use-after-free dereferences all refuse loudly with no silent overwrite.

# See Note [W193-03 StablePtr fail-closed table] in StableTable.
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

STABLENAME_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                     / "compiler" / "StableNameFamily.java")
STABLEPTR_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "StablePtrFamily.java")
STABLEPTRCELL_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                        / "compiler" / "StablePtrCellFamily.java")
STABLE_TABLE = (ROOT / "jvm" / "rts" / "src" / "ghcjvm"
                / "rts" / "StableTable.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
STABLENAME_ROWS = {
    "makeStableName#": (1, 1),
    "stableNameToInt#": (1, 1),
}

STABLEPTR_ROWS = {
    "makeStablePtr#": (1, 1),
    "deRefStablePtr#": (1, 1),
    "eqStablePtr#": (2, 1),
}

STABLEPTRCELL_ROWS = {
    "indexStablePtrArray#": (2, 1),
    "readStablePtrArray#": (2, 1),
    "indexWord8ArrayAsStablePtr#": (2, 1),
    "readWord8ArrayAsStablePtr#": (2, 1),
    "writeStablePtrArray#": (3, 0),
    "writeWord8ArrayAsStablePtr#": (3, 0),
    "indexStablePtrOffAddr#": (2, 1),
    "readStablePtrOffAddr#": (2, 1),
    "indexWord8OffAddrAsStablePtr#": (2, 1),
    "readWord8OffAddrAsStablePtr#": (2, 1),
    "writeStablePtrOffAddr#": (3, 0),
    "writeWord8OffAddrAsStablePtr#": (3, 0),
}

HARNESS_ROWS = (
    tuple(("stablename", op, a, r) for op, (a, r) in STABLENAME_ROWS.items())
    + tuple(("stableptr", op, a, r) for op, (a, r) in STABLEPTR_ROWS.items())
    + tuple(("stableptrcell", op, a, r)
            for op, (a, r) in STABLEPTRCELL_ROWS.items())
)


def _stable_link_flags() -> list[str]:
    """Linker flags for CAS/OpenSSL-bearing links.

    Linux needs the explicit crypto link; macOS frameworks do not.
    """
    return ["-optl-lcrypto"] if sys.platform.startswith("linux") else []


HARNESS_JAVA = r"""
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.StableNameFamily;
import ghcjvm.compiler.StablePtrCellFamily;
import ghcjvm.compiler.StablePtrFamily;
import ghcjvm.rts.StablePtrOps;
import ghcjvm.rts.StableTable;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;

public final class W193StablePtrProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w193-stable-ptr: " + name);
    } else {
      System.out.println("FAIL w193-stable-ptr: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String family, String op, int args, int results) {}

  static final List<Row> ROWS = List.of(
      new Row("stablename", "makeStableName#", 1, 1),
      new Row("stablename", "stableNameToInt#", 1, 1),
      new Row("stableptr", "makeStablePtr#", 1, 1),
      new Row("stableptr", "deRefStablePtr#", 1, 1),
      new Row("stableptr", "eqStablePtr#", 2, 1),
      new Row("stableptrcell", "indexStablePtrArray#", 2, 1),
      new Row("stableptrcell", "readStablePtrArray#", 2, 1),
      new Row("stableptrcell", "indexWord8ArrayAsStablePtr#", 2, 1),
      new Row("stableptrcell", "readWord8ArrayAsStablePtr#", 2, 1),
      new Row("stableptrcell", "writeStablePtrArray#", 3, 0),
      new Row("stableptrcell", "writeWord8ArrayAsStablePtr#", 3, 0),
      new Row("stableptrcell", "indexStablePtrOffAddr#", 2, 1),
      new Row("stableptrcell", "readStablePtrOffAddr#", 2, 1),
      new Row("stableptrcell", "indexWord8OffAddrAsStablePtr#", 2, 1),
      new Row("stableptrcell", "readWord8OffAddrAsStablePtr#", 2, 1),
      new Row("stableptrcell", "writeStablePtrOffAddr#", 3, 0),
      new Row("stableptrcell", "writeWord8OffAddrAsStablePtr#", 3, 0));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "stablename" -> new StableNameFamily().emitters().get(row.op());
      case "stableptr" -> new StablePtrFamily().emitters().get(row.op());
      case "stableptrcell" -> new StablePtrCellFamily().emitters().get(row.op());
      default -> null;
    };
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + row.op());
    }
    return e;
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static String tryEmitShape(Primops.Emitter e, int[] args, int[] results, boolean nullCb) {
    try {
      if (nullCb) {
        e.emit(null, args, results);
        return "emitted";
      }
      final int[] useArgs = args;
      final int[] useResults = results;
      ClassDesc cd = ClassDesc.of("w193.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, useArgs, useResults);
            cb.return_();
          }));
      return "emitted";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ":" + (msg == null ? "<null>" : msg);
    }
  }

  static void regressionNullBuilder(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdict = tryEmitShape(e, slots(row.args()), slots(row.results()), true);
    check(verdict.startsWith("IAE:") && verdict.contains(row.op())
        && verdict.contains("null CodeBuilder"),
        "regression null-builder " + row.op(), "saw " + verdict);
  }

  static void regressionNullArrays(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdictA = tryEmitShape(e, null, slots(row.results()), false);
    check(verdictA.startsWith("IAE:") && verdictA.contains(row.op())
        && verdictA.contains("arity") && verdictA.contains("(-1,"),
        "regression null-args " + row.op(), "saw " + verdictA);
    String verdictR = tryEmitShape(e, slots(row.args()), null, false);
    check(verdictR.startsWith("IAE:") && verdictR.contains(row.op())
        && verdictR.contains("arity") && verdictR.contains(",-1)"),
        "regression null-results " + row.op(), "saw " + verdictR);
  }

  static void regressionArity(Row row) {
    Primops.Emitter e = emitterOf(row);
    int useArgs = row.args() > 0 ? row.args() - 1 : 1;
    String verdict = tryEmitShape(e, slots(useArgs), slots(row.results()), false);
    check(verdict.startsWith("IAE:") && verdict.contains("arity")
        && verdict.contains(row.op()),
        "regression arity-refusal " + row.op(), "saw " + verdict);
    int useResults = row.results() > 0 ? row.results() - 1 : 1;
    String verdictR = tryEmitShape(e, slots(row.args()), slots(useResults), false);
    check(verdictR.startsWith("IAE:") && verdictR.contains("arity")
        && verdictR.contains(row.op()),
        "regression result-arity-refusal " + row.op(), "saw " + verdictR);
  }

  static void regressionNegSlot(Row row) {
    Primops.Emitter e = emitterOf(row);
    int[] args = slots(row.args());
    int[] results = slots(row.results());
    if (args.length > 0) {
      args[0] = -1;
    } else {
      results[0] = -1;
    }
    String verdict = tryEmitShape(e, args, results, false);
    check(verdict.startsWith("IAE:") && verdict.contains("bad physical slot")
        && verdict.contains(row.op()),
        "regression negative-slot " + row.op(), "saw " + verdict);
    int[] argsR = slots(row.args());
    int[] resultsR = slots(row.results());
    if (resultsR.length > 0) {
      resultsR[0] = -7;
    } else {
      argsR[argsR.length - 1] = -7;
    }
    String verdictR = tryEmitShape(e, argsR, resultsR, false);
    check(verdictR.startsWith("IAE:") && verdictR.contains("bad physical slot")
        && verdictR.contains(row.op()),
        "regression negative-result-slot " + row.op(), "saw " + verdictR);
  }

  static void positiveEmit(Row row) {
    String verdict = tryEmitShape(emitterOf(row), slots(row.args()),
        slots(row.results()), false);
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void negativeShapes(Row row) {
    Primops.Emitter e = emitterOf(row);
    String over = tryEmitShape(e, slots(row.args() + 2), slots(row.results()), false);
    check(over.startsWith("IAE:") && over.contains(row.op()),
        "negative oversized-args " + row.op(), "saw " + over);
    String overR = tryEmitShape(e, slots(row.args()), slots(row.results() + 2), false);
    check(overR.startsWith("IAE:") && overR.contains(row.op()),
        "negative oversized-results " + row.op(), "saw " + overR);
    String empty = tryEmitShape(e, new int[0], new int[0], false);
    check(empty.startsWith("IAE:") && empty.contains(row.op()),
        "negative empty-slots " + row.op(), "saw " + empty);
  }

  static void positivePtrRoundTrip() {
    StableTable table = new StableTable();
    Object payload = new Object();
    StableTable.StablePtr carrier = table.mkPtr(payload);
    check(table.deRef(carrier.id) == payload, "positive ptr roundtrip", "");
    boolean seen = false;
    for (StableTable.StablePtr sp : table.livePtrs()) {
      if (sp.id == carrier.id) {
        seen = true;
      }
    }
    check(seen, "positive ptr live-enumerated", "");
    long fresh = table.mkPtr(new Object()).id;
    check(fresh != carrier.id, "positive ptr ids unique", "fresh=" + fresh);
  }

  static void positiveNameRoundTrip() {
    StableTable table = new StableTable();
    Object payload = new Object();
    StableTable.StableName first = table.mkName(payload);
    StableTable.StableName second = table.mkName(payload);
    check(first.id == second.id, "positive name same-entry", "");
    check(StableTable.stableNameToInt(first) == first.id, "positive name to-int", "");
    check(table.mkName(new Object()).id != first.id, "positive name distinct", "");
    Object made = StableTable.makeStableName(payload);
    check(made instanceof StableTable.StableName, "positive name static entry", "");
  }

  static void positiveConcurrentUnique() throws Exception {
    StableTable table = new StableTable();
    int threads = 8;
    int perThread = 250;
    Set<Long> ids = ConcurrentHashMap.newKeySet();
    CountDownLatch gate = new CountDownLatch(1);
    Thread[] workers = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      workers[t] = new Thread(() -> {
        try {
          gate.await();
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
          return;
        }
        for (int k = 0; k < perThread; k++) {
          StableTable.StablePtr c = table.mkPtr(new Object());
          ids.add(c.id);
        }
      });
      workers[t].start();
    }
    gate.countDown();
    for (Thread w : workers) {
      w.join(60_000);
    }
    check(ids.size() == threads * perThread,
        "positive concurrent unique ids", "size=" + ids.size());
    boolean coherent = true;
    for (long id : ids) {
      try {
        if (table.deRef(id) == null) {
          coherent = false;
          break;
        }
      } catch (Throwable t) {
        coherent = false;
        break;
      }
    }
    check(coherent, "positive concurrent deref coherent", "");
  }

  static void regressionMkPtrNull() {
    try {
      new StableTable().mkPtr(null);
      check(false, "regression mkptr null refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null && expected.getMessage().contains("REFUSED"),
          "regression mkptr null refuses", String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check(false, "regression mkptr null refuses", "saw " + t);
    }
  }

  static void regressionMkNameNull() {
    try {
      new StableTable().mkName(null);
      check(false, "regression mkname null refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null && expected.getMessage().contains("REFUSED"),
          "regression mkname null refuses", String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check(false, "regression mkname null refuses", "saw " + t);
    }
  }

  static void regressionStaleRefusals() {
    StableTable table = new StableTable();
    try {
      table.deRef(987654321L);
      check(false, "regression deref stale refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(true, "regression deref stale refuses", "");
    } catch (Throwable t) {
      check(false, "regression deref stale refuses", "saw " + t);
    }
    try {
      table.free(987654321L);
      check(false, "regression free stale refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(true, "regression free stale refuses", "");
    } catch (Throwable t) {
      check(false, "regression free stale refuses", "saw " + t);
    }
    StableTable.StablePtr carrier = table.mkPtr(new Object());
    table.free(carrier.id);
    try {
      table.free(carrier.id);
      check(false, "regression double free refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(true, "regression double free refuses", "");
    } catch (Throwable t) {
      check(false, "regression double free refuses", "saw " + t);
    }
  }

  static void negativeOpsCarriers() {
    try {
      StablePtrOps.make(null);
      check(false, "negative ops make null refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(true, "negative ops make null refuses", "");
    } catch (Throwable t) {
      check(false, "negative ops make null refuses", "saw " + t);
    }
    try {
      StablePtrOps.deRef("not-a-carrier");
      check(false, "negative ops deref noncarrier refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null
          && expected.getMessage().contains("non-StablePtr"),
          "negative ops deref noncarrier refuses",
          String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check(false, "negative ops deref noncarrier refuses", "saw " + t);
    }
    StableTable foreign = new StableTable();
    Object carrier = foreign.mkPtr(new Object());
    try {
      StablePtrOps.deRef(carrier);
      check(false, "negative ops deref foreign refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(true, "negative ops deref foreign refuses", "");
    } catch (Throwable t) {
      check(false, "negative ops deref foreign refuses", "saw " + t);
    }
    try {
      StablePtrOps.free(carrier);
      check(false, "negative ops free foreign refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(true, "negative ops free foreign refuses", "");
    } catch (Throwable t) {
      check(false, "negative ops free foreign refuses", "saw " + t);
    }
    try {
      StableTable.stableNameToInt("not-a-name");
      check(false, "negative name toint nonname refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null
          && expected.getMessage().contains("non-StableName"),
          "negative name toint nonname refuses",
          String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check(false, "negative name toint nonname refuses", "saw " + t);
    }
    StableTable table = new StableTable();
    StableTable.StablePtr live = table.mkPtr(new Object());
    table.free(live.id);
    try {
      table.deRef(live.id);
      check(false, "negative deref after free refuses", "no refusal");
    } catch (IllegalStateException expected) {
      check(true, "negative deref after free refuses", "");
    } catch (Throwable t) {
      check(false, "negative deref after free refuses", "saw " + t);
    }
  }

  public static void main(String[] args) throws Exception {
    for (Row row : ROWS) {
      regressionNullBuilder(row);
    }
    for (Row row : ROWS) {
      regressionNullArrays(row);
    }
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      regressionNegSlot(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    for (Row row : ROWS) {
      negativeShapes(row);
    }
    positivePtrRoundTrip();
    positiveNameRoundTrip();
    positiveConcurrentUnique();
    regressionMkPtrNull();
    regressionMkNameNull();
    regressionStaleRefusals();
    negativeOpsCarriers();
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


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    # Nix-store fallback (same layout the repo pins via nix develop).
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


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
    for mod in ("rts", "compiler"):
        proc = subprocess.run(
            ["python3", "scripts/jvm_module_build_fast.py", mod],
            cwd=ROOT, env=env, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=600, check=False)
        if proc.returncode != 0:
            raise AssertionError(
                "jvm_module_build_fast.py %s rc=%d stderr=%s"
                % (mod, proc.returncode,
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w193-stable-ptr-"))
    (tmp / "W193StablePtrProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W193StablePtrProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W193StablePtrProbe"],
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


def _ghc() -> str | None:
    """Resolve GHC for the link-flag leg (nix develop provides it)."""
    found = shutil.which("ghc")
    if found is not None:
        return found
    for cand in sorted(Path("/nix/store").glob("*-ghc-*/bin/ghc")):
        if cand.is_file():
            return str(cand)
    return None


class StablePtrFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every stable emitter row is null/arity/slot guarded in its family."""
        for family, rows in (
                (STABLENAME_FAMILY, STABLENAME_ROWS),
                (STABLEPTR_FAMILY, STABLEPTR_ROWS),
                (STABLEPTRCELL_FAMILY, STABLEPTRCELL_ROWS)):
            text = family.read_text(encoding="utf-8")
            for needle in ("refuseArity", "refuseBuilder", "refuseSlot",
                           "slotCount", "requireSlots",
                           "checked(String op"):
                self.assertIn(needle, text,
                              "missing %s in %s" % (needle, family.name))
            for op in rows:
                self.assertIn('"%s"' % op, text, "lost row: " + op)
            # Null sides saw -1 (never 0); null builders name the op.
            self.assertIn("slots == null ? -1 : slots.length",
                          text, "missing null sentinel in " + family.name)
            self.assertIn("emitter null CodeBuilder",
                          text, "missing null-builder refusal in " + family.name)
            self.assertIn("emitter bad physical slot: saw ",
                          text, "missing slot-bounds refusal in " + family.name)
        stablename = STABLENAME_FAMILY.read_text(encoding="utf-8")
        for needle in ('checked("makeStableName#", 1, 1,',
                       'checked("stableNameToInt#", 1, 1,'):
            self.assertIn(needle, stablename, "unguarded row: " + needle)
        stableptr = STABLEPTR_FAMILY.read_text(encoding="utf-8")
        for needle in ('checked("makeStablePtr#", 1, 1,',
                       'checked("deRefStablePtr#", 1, 1,',
                       'checked("eqStablePtr#", 2, 1,'):
            self.assertIn(needle, stableptr, "unguarded row: " + needle)
        cell = STABLEPTRCELL_FAMILY.read_text(encoding="utf-8")
        for op, (args, results) in STABLEPTRCELL_ROWS.items():
            self.assertIn('checked("%s", %d, %d,' % (op, args, results),
                          cell, "unguarded cell row: " + op)

    def test_table_fail_closed(self) -> None:
        """The table refuses null/stale/duplicate ids and names its Note."""
        text = STABLE_TABLE.read_text(encoding="utf-8")
        for needle in ("REFUSED: makeStablePtr# on null referent",
                       "putIfAbsent", "idReuseFailure",
                       "REFUSED: StablePtr id reuse ",
                       "Note [W193-03 StablePtr fail-closed table]"):
            self.assertIn(needle, text, "missing table guard: " + needle)
        self.assertIn("See Note [W193-03 StablePtr fail-closed table]", text)
        # INV-HEAP-003: no host weak references on the stable path.
        self.assertNotIn("import java.lang.ref", text,
                         "host weak-ref import in StableTable")
        self.assertNotIn("WeakReference", text,
                         "host WeakReference in StableTable")
        # The cross-reference target lives in this triad file.
        here = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("See Note [W193-03 StablePtr fail-closed table]", here)


class StablePtrRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_attribution(self) -> None:
        """Regression: null/truncated/negative slots fail closed naming op."""
        out = _harness_out()
        for _, op, _, _ in HARNESS_ROWS:
            for leg in ("regression null-builder %s",
                        "regression null-args %s",
                        "regression null-results %s",
                        "regression arity-refusal %s",
                        "regression result-arity-refusal %s",
                        "regression negative-slot %s",
                        "regression negative-result-slot %s"):
                self.assertIn("ok w193-stable-ptr: " + leg % op, out,
                              "regression leg failed: " + leg % op + ":\n"
                              + out[-3000:])
        for leg in ("regression mkptr null refuses",
                    "regression mkname null refuses",
                    "regression deref stale refuses",
                    "regression free stale refuses",
                    "regression double free refuses"):
            self.assertIn("ok w193-stable-ptr: " + leg, out,
                          "regression table leg failed: " + leg + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class StablePtrPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_tables_run(self) -> None:
        """Positive (+): valid arities emit; table round trips run exact."""
        out = _harness_out()
        for _, op, _, _ in HARNESS_ROWS:
            self.assertIn("ok w193-stable-ptr: positive emit %s" % op,
                          out, "positive emit failed for " + op)
        for leg in ("positive ptr roundtrip",
                    "positive ptr live-enumerated",
                    "positive ptr ids unique",
                    "positive name same-entry",
                    "positive name to-int",
                    "positive name distinct",
                    "positive name static entry",
                    "positive concurrent unique ids",
                    "positive concurrent deref coherent"):
            self.assertIn("ok w193-stable-ptr: " + leg, out,
                          "positive leg missing: " + leg)


class StablePtrNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): oversized/empty/corrupt/foreign inputs refuse."""
        out = _harness_out()
        for _, op, _, _ in HARNESS_ROWS:
            for leg in ("negative oversized-args %s",
                        "negative oversized-results %s",
                        "negative empty-slots %s"):
                self.assertIn("ok w193-stable-ptr: " + leg % op, out,
                              "negative leg missing: " + leg % op)
        for leg in ("negative ops make null refuses",
                    "negative ops deref noncarrier refuses",
                    "negative ops deref foreign refuses",
                    "negative ops free foreign refuses",
                    "negative name toint nonname refuses",
                    "negative deref after free refuses"):
            self.assertIn("ok w193-stable-ptr: " + leg, out,
                          "negative table leg missing: " + leg)


class StablePtrLinkFlags(unittest.TestCase):
    def test_stable_link_flags_per_platform(self) -> None:
        """CAS/OpenSSL links carry -optl-lcrypto on Linux only."""
        want = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []
        self.assertEqual(_stable_link_flags(), want)
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc available for link-flag leg")
        with tempfile.TemporaryDirectory(prefix="w193-stable-link-") as td:
            src = Path(td) / "W193StableLinkProbe.hs"
            src.write_text("main :: IO ()\nmain = print (1 + 1 :: Int)\n",
                           encoding="utf-8")
            objdir = Path(td) / "obj"
            objdir.mkdir()
            binary = Path(td) / "probe"
            build = subprocess.run(
                [ghc, "--make", "-O0", "-Wall", "-Werror",
                 *_stable_link_flags(),
                 str(src), "-outputdir", str(objdir), "-o", str(binary)],
                capture_output=True, text=True, timeout=600, cwd=str(ROOT))
            self.assertEqual(build.returncode, 0,
                             "ghc link with platform flags failed:\n"
                             + build.stderr[-2000:])
            run = subprocess.run([str(binary)], capture_output=True,
                                 text=True, timeout=60, cwd=str(ROOT))
            self.assertEqual(run.stdout.strip(), "2")


if __name__ == "__main__":
    unittest.main()
