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
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Method-size brake for O2-duplicated code, corrected by the P2 slot3
 * perf-regression remediation.
 *
 * <p>History: WO-NOFIB-O2-C2-BAILOUT diagnosed an {@code -O2} slowdown
 * ({@code spectral/puzzle} 6604 ms -&gt; 13804 ms) as block-transition cost
 * through the {@code run}-&gt;{@code runRange$k}-&gt;{@code bN} trampoline
 * with every {@code runRange$k} near 2524 B, and cut {@code RUN_SHARD_BLOCKS}
 * 250 -&gt; 24 so every shard would sit under C2 {@code FreqInlineSize}
 * (325 B) and the dispatch would inline and collapse. Measured against the
 * audit (Wave 39 {@code 1f13cecec} {@code ->} Wave 40 {@code 41f279802})
 * the collapse did not materialize: 10x more shard boundaries added one
 * {@code run}-&gt;{@code runRange$k} round-trip (plus {@code idiv} and an
 * extra switch) to every block transition and 10x more methods to load,
 * verify, and JIT-compile, regressing every tier-1 cell and every NoFib
 * category warm and cold ({@code integer-divmod} warm {@code 1.89x ->
 * 12.38x}). The restored contract is the last-known-good one: 250 blocks
 * per shard (every {@code runRange$k} under {@code HugeMethodLimit} 8000 B),
 * single-level dispatch for realistic modules, and the two-level
 * {@code runMid$g} valve past {@link ClassLimits#RUN_SINGLE_LEVEL_SHARDS_MAX}
 * shards so no dispatcher level grows without bound.
 *
 * <p>This check pins the restored contract on synthetic shapes (many trivial
 * blocks; no benchmark-specific content): realistic modules stay
 * single-level with every {@code runRange$k} under {@code HugeMethodLimit}
 * 8000 B, pathological modules keep the two-level valve with every
 * {@code runMid$g} small, {@link Loader} accepts every class, and entries on
 * both sides of several shard boundaries link and execute to identical
 * deterministic results.
 */
public final class Wave40MethodSizeAndO2Check {
  private Wave40MethodSizeAndO2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    envelopeDerivation();
    singleLevelEmission();
    valveEmission();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave40-method-size-o2-cases " + n);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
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
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Jstg.Lit numberLit(String type, String value) {
    return new Jstg.Lit("number", type, value, null, null, null, null, null);
  }

  /**
   * Synthetic valve module: {@code n} trivial integer bindings alternating
   * one-word and two-word formals. The two shapes route to different
   * {@code runDirectW*} dispatchers, so no single worker dispatcher grows
   * with {@code n}; block count still grows ~1 per bind, forcing 25+ shards
   * past {@code RUN_SINGLE_LEVEL_SHARDS_MAX} without tripping the 64 KiB
   * method cap on an unrelated dispatcher.
   */
  private static Doc valveBlockDoc(int n) {
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident f = top("f" + i);
      Binder dummy = new Binder(local("x" + i), List.of(Jstg.Rep.INT), false);
      Jstg.Expr body = new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
          List.of(new Jstg.LitArg(numberLit("int", Integer.toString(i))),
              new Jstg.LitArg(numberLit("int", "0"))),
          List.of(Jstg.Rep.INT), null);
      List<Binder> formals;
      if ((i & 1) == 0) {
        formals = List.of(dummy);
      } else {
        Binder dummy2 = new Binder(local("y" + i), List.of(Jstg.Rep.INT), false);
        formals = List.of(dummy, dummy2);
      }
      binds.add(new Bind(new Binder(f, List.of(Jstg.Rep.INT), true),
          new Closure("reentrant", "none", List.of(), formals, body,
              List.of(Jstg.Rep.INT), false)));
    }
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  /** Synthetic O2-like module: {@code n} trivial integer bindings. */
  private static Doc manyBlockDoc(int n) {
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

  /** Worst-case shard estimate must sit under the HotSpot method-size cap. */
  private static void envelopeDerivation() {
    long worst =
        (long) ClassLimits.RUN_SHARD_BLOCKS * ClassLimits.RUN_BYTES_PER_BLOCK_MAX + 64;
    check("wave40: shard envelope under HugeMethodLimit", worst < 8000,
        "bytes=" + worst);
  }

  /** One compiled synthetic module: helpers, mids, and run size by method. */
  private record Emission(byte[] bytes, String manifest, Map<String, Integer> helpers,
      Map<String, Integer> mids, int maxHelper, int maxMid, int runLen) {}

  /** Compile {@code binds} trivial bindings; null with a check on refusal. */
  private static Emission emit(int binds) {
    return emitDoc(manyBlockDoc(binds));
  }

  /** Compile one synthetic module doc; null with a check on refusal. */
  private static Emission emitDoc(Doc doc) {
    Admission admission = new Admission(Map.of("M", doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    List<Verdict> order = new ArrayList<>();
    try {
      for (Item item : doc.bindings()) {
        BindGroup g = (BindGroup) item;
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            check("wave40: admitted", false, v.id().pretty() + ": " + v.refusal());
            return null;
          }
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] bytes = cg.compile();
      String manifest = cg.manifest(order);
      Map<String, Integer> helpers = new LinkedHashMap<>();
      Map<String, Integer> mids = new LinkedHashMap<>();
      int maxHelper = 0;
      int maxMid = 0;
      int runLen = -1;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        String name = m.methodName().stringValue();
        if (name.startsWith("runRange$") || name.startsWith("runMid$")) {
          if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
            check("wave40: helper has code " + name, false, "no Code attribute");
            return null;
          }
          if (name.startsWith("runMid$")) {
            mids.put(name, attr.codeLength());
            maxMid = Math.max(maxMid, attr.codeLength());
          } else {
            helpers.put(name, attr.codeLength());
            maxHelper = Math.max(maxHelper, attr.codeLength());
          }
        } else if (name.equals("run")) {
          if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
            runLen = attr.codeLength();
          }
        }
      }
      return new Emission(bytes, manifest, helpers, mids, maxHelper, maxMid, runLen);
    } catch (Throwable t) {
      check("wave40: compiles", false, t.toString());
      return null;
    }
  }

  /** Execute entries on both sides of several shard boundaries; all must agree. */
  private static void executeBoundaries(Emission emission, int binds, int[] labels) {
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    jarFiles.put("hs/u/M.class", emission.bytes());
    jarFiles.put("hs/u/M.link.json", emission.manifest().getBytes(StandardCharsets.UTF_8));
    Linker linker;
    try {
      linker = new Linker(jarFiles);
    } catch (Throwable t) {
      check("wave40: link plan", false, t.toString());
      return;
    }
    for (int label : labels) {
      try {
        Info entry = linker.link("M", "f" + label, 1, List.of("int"), List.of("int"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(0, 1)) {
          check("wave40: label " + label, false, "reserve: " + f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = 0;
        f.next = entry;
        int st = Dispatcher.run(f);
        check("wave40: label " + label + " executes identically",
            st == Abi.DONE && f.w[0] == label, "status=" + st + " w0=" + f.w[0]);
      } catch (Throwable t) {
        check("wave40: label " + label, false, t.toString());
      }
    }
  }

  /**
   * 600 trivial blocks stay single-level (3 shards at 250 blocks per shard):
   * the restored last-known-good shape keeps hot loops shard-local. Every
   * helper stays verifiable and runnable; no mid level is emitted.
   */
  private static void singleLevelEmission() {
    int binds = 600;
    Emission emission = emit(binds);
    if (emission == null) {
      return;
    }
    int shards = ClassLimits.shardCount(binds, ClassLimits.RUN_SHARD_BLOCKS);
    check("wave40: one helper per shard", emission.helpers().size() == shards,
        "helpers=" + emission.helpers().size() + " shards=" + shards);
    check("wave40: every runRange under HugeMethodLimit", emission.maxHelper() < 8000,
        "max=" + emission.maxHelper());
    check("wave40: single-level emits no mid helpers", emission.mids().isEmpty(),
        "mids=" + emission.mids().size());
    check("wave40: run stays a small dispatcher",
        emission.runLen() >= 0 && emission.runLen() <= 512, "run=" + emission.runLen());
    try {
      Loader.check("hs/u/M", "hs/u/M", emission.bytes());
      check("wave40: Loader.check clean", true, "");
    } catch (Loader.Rejected rej) {
      check("wave40: Loader.check clean", false, String.valueOf(rej));
      return;
    }
    int shard = ClassLimits.RUN_SHARD_BLOCKS;
    int mid = binds / 2;
    executeBoundaries(emission, binds,
        new int[] {0, shard - 1, shard, mid - 1, mid, binds - 1});
  }

  /**
   * Pathological modules keep the two-level valve: enough binds for 25+
   * shards (past {@code RUN_SINGLE_LEVEL_SHARDS_MAX}) force {@code run} over
   * {@code runMid$g} over {@code runRange$k}, so every dispatcher level stays
   * small no matter how large the module gets.
   */
  private static void valveEmission() {
    int binds = 6300;
    Emission emission = emitDoc(valveBlockDoc(binds));
    if (emission == null) {
      return;
    }
    int shards = emission.helpers().size();
    check("wave40: valve engages past the single-level budget", shards > 24,
        "helpers=" + shards);
    int groups = (shards + ClassLimits.RUN_MID_FANOUT - 1) / ClassLimits.RUN_MID_FANOUT;
    check("wave40: one mid helper per group", emission.mids().size() == groups,
        "mids=" + emission.mids().size() + " groups=" + groups);
    check("wave40: every runMid at/under FreqInlineSize",
        emission.maxMid() <= HotMethodOutliner.FREQ_INLINE_SIZE, "max=" + emission.maxMid());
    check("wave40: every runRange under HugeMethodLimit", emission.maxHelper() < 8000,
        "max=" + emission.maxHelper());
    check("wave40: run stays a small dispatcher",
        emission.runLen() >= 0 && emission.runLen() <= 512, "run=" + emission.runLen());
    try {
      Loader.check("hs/u/M", "hs/u/M", emission.bytes());
      check("wave40: Loader.check clean", true, "");
    } catch (Loader.Rejected rej) {
      check("wave40: Loader.check clean", false, String.valueOf(rej));
      return;
    }
    // Even labels only: the valve doc alternates one-word and two-word
    // formals, and odd binds take two arguments.
    executeBoundaries(emission, binds, new int[] {0, 248, 250, 3148, 3150, 6298});
  }
}
