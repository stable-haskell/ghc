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
 * WO-NOFIB-O2-C2-BAILOUT: general method-size brake for O2-duplicated code.
 *
 * <p>Diagnosis (darwin-3, fast, forks=3): GHC {@code -O2} (SpecConstr /
 * LiberateCase / aggressive unfolding) multiplied emitted blocks
 * ({@code spectral/puzzle} 1001 -&gt; 1770 hs/main methods) and inflated hot
 * blocks (top 2584 B -&gt; 3484 B). C2 logged zero {@code COMPILE SKIPPED} /
 * bailouts at either level; the slowdown (puzzle 6604 ms -&gt; 13804 ms,
 * veritas 4072 ms -&gt; 5407 ms) came from ~2x more block transitions through
 * the {@code run}-&gt;{@code runRange$k}-&gt;{@code bN} trampoline while every
 * {@code runRange$k} sat at ~2524 B, far above C2 {@code FreqInlineSize}
 * (325 B), so the dispatch never inlined ({@code failed to inline: callee is
 * too large / too big}). The cure is purely metric-driven: cap
 * {@code run} shards at {@link ClassLimits#RUN_SHARD_BLOCKS} blocks so every
 * {@code runRange$k} worst case stays under {@link HotMethodOutliner#FREQ_INLINE_SIZE},
 * and past {@link ClassLimits#RUN_MID_FANOUT} shards dispatch two-level
 * ({@code run} over {@code runMid$g} over {@code runRange$k}) so
 * {@code run} itself stays a small dispatcher instead of growing a case per
 * shard (84 shards reached 956 B).
 *
 * <p>This check pins the brake on synthetic O2-like shapes (many trivial
 * blocks forcing many shards; no benchmark-specific content): every
 * {@code runRange$k} must measure under {@code HugeMethodLimit} 8000 B and at
 * or under {@code FREQ_INLINE_SIZE}, {@link Loader} must accept the class,
 * and entries on both sides of several shard boundaries must link and
 * execute to identical deterministic results.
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
    shardedEmission();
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

  /** Worst-case shard estimate must sit under the C2 hot-inline budget. */
  private static void envelopeDerivation() {
    long worst =
        (long) ClassLimits.RUN_SHARD_BLOCKS * ClassLimits.RUN_BYTES_PER_BLOCK_MAX + 64;
    check("wave40: shard envelope under FreqInlineSize",
        worst <= HotMethodOutliner.FREQ_INLINE_SIZE, "bytes=" + worst);
    check("wave40: shard envelope well under HugeMethodLimit", worst < 8000,
        "bytes=" + worst);
  }

  /** 600 trivial blocks force 25 shards; every helper stays small, clean, and runnable. */
  private static void shardedEmission() {
    int blocks = 600;
    Doc doc = manyBlockDoc(blocks);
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
            return;
          }
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] bytes = cg.compile();
      String manifest = cg.manifest(order);

      int shards = ClassLimits.shardCount(blocks, ClassLimits.RUN_SHARD_BLOCKS);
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
            return;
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
      check("wave40: one helper per shard", helpers.size() == shards,
          "helpers=" + helpers.size() + " shards=" + shards);
      check("wave40: every runRange under HugeMethodLimit", maxHelper < 8000,
          "max=" + maxHelper);
      check("wave40: every runRange at/under FreqInlineSize",
          maxHelper <= HotMethodOutliner.FREQ_INLINE_SIZE, "max=" + maxHelper);
      // 600 blocks at 24 per shard = 25 shards > RUN_MID_FANOUT, so run goes
      // two-level: run stays a small dispatcher and every mid stays small.
      int groups = (shards + ClassLimits.RUN_MID_FANOUT - 1) / ClassLimits.RUN_MID_FANOUT;
      check("wave40: one mid helper per group", mids.size() == groups,
          "mids=" + mids.size() + " groups=" + groups);
      check("wave40: every runMid at/under FreqInlineSize",
          maxMid <= HotMethodOutliner.FREQ_INLINE_SIZE, "max=" + maxMid);
      check("wave40: run stays a small dispatcher", runLen >= 0 && runLen <= 512,
          "run=" + runLen);
      try {
        Loader.check("hs/u/M", "hs/u/M", bytes);
        check("wave40: Loader.check clean", true, "");
      } catch (Loader.Rejected rej) {
        check("wave40: Loader.check clean", false, String.valueOf(rej));
        return;
      }
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      jarFiles.put("hs/u/M.class", bytes);
      jarFiles.put("hs/u/M.link.json", manifest.getBytes(StandardCharsets.UTF_8));
      Linker linker = new Linker(jarFiles);
      int last = blocks - 1;
      int mid = blocks / 2;
      int shard = ClassLimits.RUN_SHARD_BLOCKS;
      for (int label : new int[] {0, shard - 1, shard, mid - 1, mid, last}) {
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
    } catch (Throwable t) {
      check("wave40: compiles", false, t.toString());
    }
  }
}
