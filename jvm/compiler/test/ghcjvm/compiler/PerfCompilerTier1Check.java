// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * Tier-1 compiler/perf regression gate (OPT-01 sharding, OPT-02-revert
 * single-dispatch guard, D-073, D-078, D-116, sharded dispatch, validator
 * D-115/D-118 via reflective delegation to ValidatorPerfTier1Check).
 */
public final class PerfCompilerTier1Check {
  private PerfCompilerTier1Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    shardConstants();
    familyPruning();
    importOrdinal();
    manifestIndex();
    dispatchLoop();
    shardedDispatch();
    validatorTier1();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void shardConstants() {
    check("tier1: RUN_SHARD_BLOCKS == 250", ClassLimits.RUN_SHARD_BLOCKS == 250,
        String.valueOf(ClassLimits.RUN_SHARD_BLOCKS));
    check("tier1: SHARD_BLOCKS == 1818 preserved", ClassLimits.SHARD_BLOCKS == 1818,
        String.valueOf(ClassLimits.SHARD_BLOCKS));
    // OPT-02 reverted: the per-block run sequence is back to tableswitch
    // slot (4) + aload_0/aload_2/invokevirtual/ireturn (6), so the bound is
    // exact again, not merely under the envelope.
    check("tier1: RUN_BYTES_PER_BLOCK_MAX == 10", ClassLimits.RUN_BYTES_PER_BLOCK_MAX == 10,
        String.valueOf(ClassLimits.RUN_BYTES_PER_BLOCK_MAX));
    check("tier1: run shard ~2500B under HugeMethodLimit",
        (long) ClassLimits.RUN_SHARD_BLOCKS * ClassLimits.RUN_BYTES_PER_BLOCK_MAX + 64 < 8000,
        "bytes=" + ((long) ClassLimits.RUN_SHARD_BLOCKS * ClassLimits.RUN_BYTES_PER_BLOCK_MAX + 64));
    int[][] counts = {{0, 1}, {1, 1}, {249, 1}, {250, 1}, {251, 2}, {500, 2}, {501, 3}};
    for (int[] c : counts) {
      check("tier1: run count n=" + c[0],
          ClassLimits.shardCount(c[0], ClassLimits.RUN_SHARD_BLOCKS) == c[1],
          "got " + ClassLimits.shardCount(c[0], ClassLimits.RUN_SHARD_BLOCKS));
    }
  }

  private static void familyPruning() {
    check("tier1: isArrayFamily newArray#", Primops.isArrayFamily("newArray#"), "flag");
    boolean noException = false;
    boolean noMutVar = false;
    boolean noMVar = false;
    boolean noStm = false;
    boolean noByteArray = false;
    try {
      Primops.class.getDeclaredMethod("isExceptionFamily", String.class);
    } catch (NoSuchMethodException e) {
      noException = true;
    }
    try {
      Primops.class.getDeclaredMethod("isMutVarFamily", String.class);
    } catch (NoSuchMethodException e) {
      noMutVar = true;
    }
    try {
      Primops.class.getDeclaredMethod("isMVarFamily", String.class);
    } catch (NoSuchMethodException e) {
      noMVar = true;
    }
    try {
      Primops.class.getDeclaredMethod("isStmFamily", String.class);
    } catch (NoSuchMethodException e) {
      noStm = true;
    }
    try {
      Primops.class.getDeclaredMethod("isByteArrayFamily", String.class);
    } catch (NoSuchMethodException e) {
      noByteArray = true;
    }
    check("tier1: D-116 isExceptionFamily removed", noException, "still present");
    check("tier1: D-116 isMutVarFamily removed", noMutVar, "still present");
    check("tier1: D-116 isMVarFamily removed", noMVar, "still present");
    check("tier1: D-116 isStmFamily removed", noStm, "still present");
    check("tier1: D-116 isByteArrayFamily removed", noByteArray, "still present");
  }

  private static void importOrdinal() {
    boolean hasIndex = false;
    try {
      for (var c : Codegen.Import.class.getRecordComponents()) {
        if (c.getName().equals("index")) {
          hasIndex = true;
        }
      }
    } catch (Exception e) {
      check("tier1: D-073 Import.index present", false, e.toString());
      return;
    }
    check("tier1: D-073 Import.index present", hasIndex, "no index component");
  }

  private static Ident top(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident local(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, -1);
  }

  private static Jstg.Lit numberLit(String type, String value) {
    return new Jstg.Lit("number", type, value, null, null, null, null, null);
  }

  private static Doc shardDoc(int n) {
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident f = top("f" + i);
      Binder dummy = new Binder(local("x" + i), List.of(Jstg.Rep.INT), false);
      binds.add(new Bind(new Binder(f, List.of(Jstg.Rep.INT), true),
          new Closure("reentrant", "none", List.of(), List.of(dummy),
              new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                  List.of(new Jstg.LitArg(numberLit("int", Integer.toString(i))),
                      new Jstg.LitArg(numberLit("int", "0"))),
                  List.of(Jstg.Rep.INT), null),
              List.of(Jstg.Rep.INT), false)));
    }
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static byte[] shardCompile(String tag, Doc doc, List<Verdict> orderOut, String[] manifestOut) {
    try {
      Admission admission = new Admission(Map.of("M", doc));
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      List<Verdict> order = new ArrayList<>();
      for (Item item : doc.bindings()) {
        BindGroup g = (BindGroup) item;
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
      for (Verdict v : order) {
        if (v.refusal() != null) {
          check(tag + ": admitted", false, v.id().pretty() + ": " + v.refusal());
          return null;
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] bytes = cg.compile();
      orderOut.addAll(order);
      manifestOut[0] = cg.manifest(order);
      return bytes;
    } catch (Throwable t) {
      check(tag + ": compiles", false, t.toString());
      return null;
    }
  }

  private static void manifestIndex() {
    List<Verdict> order = new ArrayList<>();
    String[] manifest = new String[1];
    byte[] bytes = shardCompile("tier1: manifest", shardDoc(10), order, manifest);
    if (bytes == null) {
      return;
    }
    check("tier1: D-078 manifest has 10 bindings", manifest[0] != null && manifest[0].contains("f9"),
        manifest[0] == null ? "null" : manifest[0].substring(0, Math.min(200, manifest[0].length())));
    try {
      Object parsed = Json.parse(manifest[0].getBytes(StandardCharsets.UTF_8));
      check("tier1: D-078 manifest parses", parsed != null, "null");
    } catch (Exception e) {
      check("tier1: D-078 manifest parses", false, e.toString());
    }
  }

  private static void dispatchLoop() {
    List<Verdict> order = new ArrayList<>();
    String[] manifest = new String[1];
    byte[] bytes = shardCompile("tier1: dispatch", shardDoc(3), order, manifest);
    if (bytes == null) {
      return;
    }
    try {
      ClassFile cf = ClassFile.of();
      cf.verify(bytes);
      check("tier1: dispatch verifies", true, "");
    } catch (Throwable t) {
      check("tier1: dispatch verifies", false, t.toString());
      return;
    }
    try {
      // OPT-02-revert guard: generated run/runRange$k dispatchers must touch
      // no Fiber state, so every block boundary returns to
      // Dispatcher.runInner, which owns the INV-RTS-002 block-boundary
      // async/delivery checks. Any re-introduced in-method loop reads
      // Fiber.next here and trips this check.
      List<String> fiberReads = new ArrayList<>();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        String name = m.methodName().stringValue();
        if (!name.equals("run") && !name.startsWith("runRange$")) {
          continue;
        }
        Optional<CodeModel> code = m.code();
        if (code.isEmpty()) {
          continue;
        }
        for (CodeElement el : code.get()) {
          if (el instanceof FieldInstruction fi
              && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
            fiberReads.add(name + " reads Fiber." + fi.field().name().stringValue());
          }
        }
      }
      check("tier1: run touches no Fiber state (single-dispatch, INV-RTS-002)",
          fiberReads.isEmpty(), String.join("; ", fiberReads));
    } catch (Throwable t) {
      check("tier1: dispatch structure", false, t.toString());
      return;
    }
    try {
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      jarFiles.put("hs/u/M.class", bytes);
      jarFiles.put("hs/u/M.link.json", manifest[0].getBytes(StandardCharsets.UTF_8));
      ghcjvm.rts.Linker linker = new ghcjvm.rts.Linker(jarFiles);
      for (int label : new int[] {0, 1, 2}) {
        ghcjvm.rts.Info entry = linker.link("M", "f" + label, 1, List.of("int"), List.of("int"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(0, 1)) {
          check("tier1: dispatch label " + label, false, "reserve: " + f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = 0;
        f.next = entry;
        int st = Dispatcher.run(f);
        check("tier1: dispatch label " + label + " reaches block",
            st == Abi.DONE && f.w[0] == label, "status=" + st + " w0=" + f.w[0]);
      }
    } catch (Throwable t) {
      check("tier1: dispatch loop link+run", false, t.toString());
    }
  }

  /**
   * Sharded dispatch coverage (P2: the runSharded shape above
   * RUN_SHARD_BLOCKS). A 260-block module must compile, verify, expose one
   * runRange$k helper per shard, link, and execute entries on both sides of
   * the shard boundary (shard 0 via f0, shard 1 via f259).
   */
  private static void shardedDispatch() {
    List<Verdict> order = new ArrayList<>();
    String[] manifest = new String[1];
    byte[] bytes = shardCompile("tier1: sharded", shardDoc(260), order, manifest);
    if (bytes == null) {
      return;
    }
    try {
      ClassFile.of().verify(bytes);
      check("tier1: sharded verifies", true, "");
    } catch (Throwable t) {
      check("tier1: sharded verifies", false, t.toString());
      return;
    }
    try {
      List<String> helpers = new ArrayList<>();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().startsWith("runRange$")) {
          helpers.add(m.methodName().stringValue());
        }
      }
      check("tier1: sharded exposes runRange$0 and runRange$1",
          helpers.contains("runRange$0") && helpers.contains("runRange$1"),
          String.valueOf(helpers));
    } catch (Throwable t) {
      check("tier1: sharded helpers", false, t.toString());
      return;
    }
    try {
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      jarFiles.put("hs/u/M.class", bytes);
      jarFiles.put("hs/u/M.link.json", manifest[0].getBytes(StandardCharsets.UTF_8));
      ghcjvm.rts.Linker linker = new ghcjvm.rts.Linker(jarFiles);
      for (int label : new int[] {0, 259}) {
        ghcjvm.rts.Info entry = linker.link("M", "f" + label, 1, List.of("int"), List.of("int"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(0, 1)) {
          check("tier1: sharded label " + label, false, "reserve: " + f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = 0;
        f.next = entry;
        int st = Dispatcher.run(f);
        check("tier1: sharded label " + label + " executes across shards",
            st == Abi.DONE && f.w[0] == label, "status=" + st + " w0=" + f.w[0]);
      }
    } catch (Throwable t) {
      check("tier1: sharded link+run", false, t.toString());
    }
  }

  /**
   * Validator tier-1 (D-115 pattern cache, D-118 missing field_reps) via
   * reflective delegation to ValidatorPerfTier1Check. Reflection keeps this
   * module compiling without validator on the compiler-test build
   * classpath; the gate fails closed when the validator gate class is
   * absent from the runtime classpath instead of silently skipping the
   * D-115/D-118 assertions.
   */
  private static void validatorTier1() {
    try {
      Class<?> gate = Class.forName("ghcjvm.validator.ValidatorPerfTier1Check");
      int n = ((Integer) gate.getMethod("run").invoke(null)).intValue();
      check("tier1: ValidatorPerfTier1Check green", n == 0, "failures=" + n);
    } catch (ClassNotFoundException e) {
      check("tier1: ValidatorPerfTier1Check on classpath", false,
          "ghcjvm.validator.ValidatorPerfTier1Check not found; run with the validator class tree "
              + "on -cp (validator-build-fast) so D-115/D-118 execute");
    } catch (Exception e) {
      check("tier1: ValidatorPerfTier1Check green", false, String.valueOf(e));
    }
  }
}
