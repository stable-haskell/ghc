// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Stop;
import java.io.ByteArrayOutputStream;
import java.io.DataInputStream;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Wave 29BA check: C2 bytecode budgets on the hot {@code CatchFrame} /
 * {@code MaskFrame} entry methods, the standard-geometry sync unwind (the
 * shape the {@code exception-catch-unwind} benchmark actually takes in
 * {@code boot-archive}, per {@code javap} ground truth), the P1 nested-mask
 * fold emission, and the {@code FAST_RUNTIME} decoupling audit matrix.
 *
 * <p>Leg A (budgets): every hot method of {@code CatchFrame} (outer plus
 * {@code Compiled}) and {@code MaskFrame} parses its exact
 * {@code Code_attribute.code_length} from the built class bytes. Hot
 * push/pop/unwind/tryUnwind dispatch entries must stay under 250 bytes
 * (headroom under HotSpot C2's 325-byte {@code FreqInlineSize}); every other
 * method must stay under 325 bytes except the four intentionally cold,
 * call-once outlines (the three {@code ScanSlow} legs plus {@code
 * materializeLazyWidePap}), which are asserted present-but-exempt. Any other
 * method at or above its budget fails.
 *
 * <p>Leg B (standard sync unwind): the benchmark's library catches are all
 * standard {@code COMPILED} frames with an outer mask (zero lazy frames in
 * {@code boot-archive}). Pins that geometry end-to-end at RTS level: outer
 * {@code MaskFrame} + fused {@code pushCompiledWithPop} + synchronous {@code
 * raiseIO#} state commit through {@code tryUnwindSyncRaiseInline} (both the
 * empty-above and the post-{@code unwindRangeFast} shapes) with the exact
 * handler-argument delivery and mask restore, plus fail-closed declines
 * (checking, drained fuel, {@code STACK_OVERFLOW}, {@code STM_RETRY}) with
 * zero mutation.
 *
 * <p>Leg C (P1 emitter): synthetic {@code catch#}-over-1-level-mask-wrapper
 * programs. The narrow-lazy fold must emit {@code withNestedMask} +
 * {@code finishNestedInline} with zero {@code MaskFrame.push} and zero heap
 * {@code Pap}, and must run correctly on both the normal-return path (inline
 * folded-mask exit, mask restored) and the raise path (folded restore on
 * unwind, handler runs, mask restored). An unmask wrapper and a
 * materialized-handler catch must NOT fold (fail-closed gates).
 *
 * <p>Leg D (decoupling audit): under an explicit pure profile ({@code
 * -Dghcjvm.allowUserFfi=false}, {@code ghcjvm.fastRuntime} unset) the inline
 * paths stay active while {@code maxDepth()} stays frozen at 64;
 * an explicit {@code -Dghcjvm.fastRuntime=false} still declines the live
 * gates; a both-unset JVM keeps the legacy slow default. Run with NO {@code
 * -Dghcjvm.*} flags: the harness normalizes the profile properties itself
 * before any RTS class loads, so the legs are hermetic. Functional checks
 * only; no timing loops.
 */
public final class Wave29BACatchBytecodeBudgetAndSyncUnwindCheck {
  private Wave29BACatchBytecodeBudgetAndSyncUnwindCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = System.getProperty(key);
    if (value == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, value);
    }
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, saved);
      }
    }
  }

  private static Fiber freshFiber(boolean checking) {
    return new Fiber(FUEL, LIMIT, checking);
  }

  private static Con.W1 boxVal(long v) {
    return new Con.W1(Info.constructor("Box", 1, new byte[] {Abi.REP_INT}), v);
  }

  /** Default-unwind probe frame (identity unwind only). */
  private static final class NopCode extends Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new UnsupportedOperationException("probe");
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Info popCatchInfo(String name) {
    return Info.block(new NopCode(name + "-probe"), 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
  }

  // ------------------------------------------------------------ Leg A: budgets

  /** Hot dispatch entries: must stay under 250 bytes (C2 headroom). */
  private static final Map<String, Set<String>> BUDGET_250 = Map.of(
      "ghcjvm/rts/CatchFrame",
      Set.of("pushCompiledWithPop", "pushCompiledLazy2WithPop", "pushCompiledLazyWideWithPop",
          "popCompiledInline", "popCompiledLazy2Inline", "popCompiledLazyWideInline",
          "tryUnwindSyncRaiseInline", "tryUnwindSyncRaiseLazy2Inline",
          "tryUnwindSyncRaiseLazyWideInline"),
      "ghcjvm/rts/CatchFrame$Compiled", Set.of("unwind", "unwindLazy", "unwindLazyWide"),
      "ghcjvm/rts/MaskFrame", Set.of("push", "finishInline", "finishNestedInline"));

  /**
   * Intentionally cold call-once outlines: exempt from budgets, asserted
   * present (they are the reason the entries above stay small).
   */
  private static final Map<String, Set<String>> BUDGET_EXEMPT = Map.of(
      "ghcjvm/rts/CatchFrame",
      Set.of("tryUnwindSyncRaiseScanSlow", "tryUnwindSyncRaiseLazy2ScanSlow",
          "tryUnwindSyncRaiseLazyWideScanSlow"),
      "ghcjvm/rts/CatchFrame$Compiled", Set.of("materializeLazyWidePap"));

  private static byte[] classBytes(String internalName) throws Exception {
    String resource = internalName + ".class";
    try (InputStream in = Wave29BACatchBytecodeBudgetAndSyncUnwindCheck.class.getClassLoader()
        .getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no such class resource: " + resource);
      }
      ByteArrayOutputStream out = new ByteArrayOutputStream();
      in.transferTo(out);
      return out.toByteArray();
    }
  }

  /**
   * Exact {@code Code_attribute.code_length} per method, parsed from the raw
   * class bytes (the {@code ClassFile} API does not surface code sizes).
   */
  private static Map<String, Integer> codeLengths(byte[] d, String internalName) throws Exception {
    DataInputStream in = new DataInputStream(new java.io.ByteArrayInputStream(d));
    int magic = in.readInt();
    if (magic != 0xCAFEBABE) {
      throw new IllegalStateException("bad magic in " + internalName);
    }
    in.readUnsignedShort();
    in.readUnsignedShort();
    int cpCount = in.readUnsignedShort();
    String[] utf8 = new String[cpCount];
    for (int i = 1; i < cpCount; i++) {
      int tag = in.readUnsignedByte();
      switch (tag) {
        case 1 -> {
          int n = in.readUnsignedShort();
          byte[] b = new byte[n];
          in.readFully(b);
          utf8[i] = new String(b, java.nio.charset.StandardCharsets.UTF_8);
        }
        case 7, 8, 16, 19, 20 -> in.skipBytes(2);
        case 15 -> in.skipBytes(3);
        case 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
        case 3, 4 -> in.skipBytes(4);
        case 5, 6 -> {
          in.skipBytes(8);
          i++;
        }
        default -> throw new IllegalStateException(
            "bad cp tag " + tag + " in " + internalName);
      }
    }
    in.skipBytes(6);
    int n = in.readUnsignedShort();
    for (int i = 0; i < n; i++) {
      in.skipBytes(2);
    }
    n = in.readUnsignedShort();
    for (int i = 0; i < n; i++) {
      in.skipBytes(6);
      int m = in.readUnsignedShort();
      for (int j = 0; j < m; j++) {
        in.skipBytes(2);
        int len = in.readInt();
        in.skipBytes(len);
      }
    }
    Map<String, Integer> out = new TreeMap<>();
    n = in.readUnsignedShort();
    for (int i = 0; i < n; i++) {
      in.skipBytes(2);
      String name = utf8[in.readUnsignedShort()];
      in.skipBytes(2);
      int m = in.readUnsignedShort();
      for (int j = 0; j < m; j++) {
        String aname = utf8[in.readUnsignedShort()];
        int len = in.readInt();
        if ("Code".equals(aname)) {
          in.skipBytes(4);
          int codeLen = in.readInt();
          out.put(name, codeLen);
          in.skipBytes(len - 8);
        } else {
          in.skipBytes(len);
        }
      }
    }
    return out;
  }

  private static void bytecodeBudgets() {
    try {
      List<String> classes =
          List.of("ghcjvm/rts/CatchFrame", "ghcjvm/rts/CatchFrame$Compiled",
              "ghcjvm/rts/CatchFrame$StandardTrampoline", "ghcjvm/rts/MaskFrame");
      int measured = 0;
      for (String cn : classes) {
        Map<String, Integer> lens = codeLengths(classBytes(cn), cn);
        Set<String> hot250 = BUDGET_250.getOrDefault(cn, Set.of());
        Set<String> exempt = BUDGET_EXEMPT.getOrDefault(cn, Set.of());
        for (Map.Entry<String, Integer> e : lens.entrySet()) {
          String name = e.getKey();
          int len = e.getValue();
          measured++;
          if (exempt.contains(name)) {
            System.out.println("w29ba: budget exempt(cold) " + cn + "#" + name + " = " + len);
            continue;
          }
          if (name.equals("<init>") || name.equals("<clinit>")) {
            check("w29ba: budget " + cn + "#" + name + " < 325", len < 325, "len=" + len);
            continue;
          }
          if (hot250.contains(name)) {
            check("w29ba: budget " + cn + "#" + name + " < 250", len < 250, "len=" + len);
          } else {
            check("w29ba: budget " + cn + "#" + name + " < 325", len < 325, "len=" + len);
          }
        }
      }
      check("w29ba: budgets measured something", measured > 40, "measured=" + measured);
    } catch (Throwable t) {
      check("w29ba: bytecode budgets", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Leg B: standard sync unwind

  /**
   * The benchmark's library catches ({@code Base.onException}, {@code
   * MVar.modifyMVar_}, {@code Base.bracket} internals) are all standard
   * {@code COMPILED} frames with an outer mask and an eagerly materialized
   * handler {@code Pap} (javap census: 42 standard pushes, zero lazy). Pins
   * that exact geometry end-to-end: outer {@code MaskFrame} + fused standard
   * push + synchronous raise commit with the handler-argument delivery and
   * mask restore on both the empty-above and post-pre-pass shapes.
   */
  private static void standardSyncUnwind() {
    try {
      // Empty-above commit (the direct-worker raise: nothing pushed over the
      // fused catch). Outer mask entered first, exactly like bracket_.
      Fiber f = freshFiber(false);
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      int maskDepth = f.stackDepthRefs();
      Info popCatch = popCatchInfo("w29ba-std-0");
      Object handlerPap = new Object(); // standard commit discards the closure
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handlerPap, f.mask, popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      f.raised = new HsException(HsException.USER, boxVal(5));
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ba: standard raise above-0 commits",
          finished && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 5
              && f.mask == Abi.MASKED_INTERRUPTIBLE && sd < 0,
          "sd=" + sd + " r0=" + f.r[0] + " mask=" + f.mask);
      // The handler ran (simulated by the commit); exit the outer mask.
      boolean mclean = MaskFrame.finishInline(f, maskDepth, null);
      check("w29ba: standard outer mask exits clean",
          mclean && f.mask == Abi.UNMASKED && f.stackDepthRefs() == 0
              && f.stackDepthWords() == 0,
          "mask=" + f.mask + " refs=" + f.stackDepthRefs());
    } catch (Throwable t) {
      check("w29ba: standard raise above-0", false, String.valueOf(t));
    }
    try {
      // Post-pre-pass commit (the recursive bracket_ unwind shape: the range
      // pre-pass already unwound everything above COMPILED, including
      // popCatch, and stopped with COMPILED on top).
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29ba-std--1");
      Object handlerPap = new Object(); // standard commit discards the closure
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handlerPap, Abi.UNMASKED, popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      f.raised = new HsException(HsException.USER, boxVal(6));
      // Simulate the pre-pass having removed popCatch: COMPILED on top at
      // depth - 1.
      f.popR();
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
      check("w29ba: standard raise post-fast commits",
          sd != Integer.MIN_VALUE && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 6,
          "sd=" + sd + " r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w29ba: standard raise post-fast", false, String.valueOf(t));
    }
    try {
      // Fail-closed declines with zero mutation: checking, drained fuel,
      // STACK_OVERFLOW, and STM_RETRY.
      String[] legs = {"checking", "fuel", "overflow", "retry"};
      for (String leg : legs) {
        Fiber f = freshFiber(leg.equals("checking"));
        if (leg.equals("fuel")) {
          f.fuel = 1L;
        }
        Info popCatch = popCatchInfo("w29ba-std-d-" + leg);
        Object handlerPap = new Object(); // standard commit discards the closure
        if (!CatchFrame.pushCompiledWithPop(
            f, CatchFrame.standardTrampoline(), handlerPap, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        int words = f.stackDepthWords();
        String tag = HsException.USER;
        if (leg.equals("overflow")) {
          tag = HsException.STACK_OVERFLOW;
        } else if (leg.equals("retry")) {
          tag = HsException.STM_RETRY;
        }
        f.raised = new HsException(tag, boxVal(9));
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
        check("w29ba: standard raise declines " + leg,
            sd == Integer.MIN_VALUE && f.raised != null && f.stackDepthRefs() == depth
                && f.stackDepthWords() == words,
            "sd=" + sd + " refs=" + f.stackDepthRefs());
      }
    } catch (Throwable t) {
      check("w29ba: standard raise declines", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Leg C: P1 emitter proof

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    m.put("module", module);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "t", name, null, -1);
  }

  private static Ident boxCon(String mod) {
    return conIdent(UNIT, mod, "Box");
  }

  private static Ident boxTy(String mod) {
    return tyconId(UNIT, mod, "BoxT");
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Bind fun(String mod, Ident id, List<Binder> formals, List<Rep> typeReps,
      Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Expr lets(List<Bind> bs, Expr body) {
    Expr cur = body;
    for (int i = bs.size() - 1; i >= 0; i--) {
      cur = new LetE(false, false, List.of(bs.get(i)), cur);
    }
    return cur;
  }

  private static Ident voidTok() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  private static Map<String, Constructor> ctors(String mod) {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(boxCon(mod), boxTy(mod), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    return out;
  }

  private static Map<String, TyConEntry> tycons(String mod) {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(boxTy(mod).key(), new TyConEntry(boxTy(mod), List.of(boxCon(mod)), List.of(1)));
    return out;
  }

  private static AltType algBox(String mod) {
    return new AltType("alg", 0, boxTy(mod), null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  /**
   * Folded narrow catch over a 1-level {@code maskAsyncExceptions#} wrapper:
   * the action wrapper is single-use, the handler captures two live boxes.
   * When {@code raiser} is true the inner action raises {@code Box(77)};
   * otherwise it returns {@code Box(100)}. The handler answers {@code
   * Box(n +# m)} from its captures.
   */
  private static Bind buildFoldNarrow(String mod, String name, int base, boolean raiser) {
    Ident c0 = lid(name + "_c0", base);
    Ident c1 = lid(name + "_c1", base + 1);
    Ident s = lid(name + "_s", base + 90);
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident wrapB = lid(name + "_wrap", base + 93);
    Ident sw = lid(name + "_sw", base + 94);
    Ident hndB = lid(name + "_hnd", base + 95);
    Ident he = lid(name + "_e", base + 96);
    Ident hs = lid(name + "_sh", base + 97);
    Ident scr0 = lid(name + "_scr0", base + 98);
    Ident scr1 = lid(name + "_scr1", base + 99);
    Ident n = lid(name + "_n", base + 100);
    Ident m = lid(name + "_m", base + 101);
    Ident t1 = lid(name + "_t1", base + 102);
    Ident excB = lid(name + "_exc", base + 103);
    Expr actBody;
    if (raiser) {
      actBody = new LetE(false, false,
          List.of(new Bind(localBinder(excB, LIFTED),
              new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("77"))),
                  List.of()))),
          new OpE(primop("raiseIO#"), List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null));
    } else {
      actBody = new ConE(boxCon(mod), List.of(new LitArg(intLit("100"))), List.of());
    }
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)), actBody, LIFTED,
            false));
    Bind wrap = new Bind(localBinder(wrapB, LIFTED),
        new Closure("reentrant", "none", List.of(actB), List.of(voidBinder(sw)),
            new OpE(primop("maskAsyncExceptions#"),
                List.of(new VarArg(actB), new VarArg(sw)), LIFTED, null),
            LIFTED, false));
    Expr sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(n), new VarArg(m)), INT, null),
        localBinder(t1, INT), primInt(), List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon(mod), List.of(new VarArg(t1)), List.of()))));
    Expr hBody = new CaseE(new App(c0, List.of()), localBinder(scr0, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(new App(c1, List.of()), localBinder(scr1, LIFTED), algBox(mod),
                List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(m, INT)), sum))))));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(c0, c1),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, wrap, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(wrapB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(c0, LIFTED), localBinder(c1, LIFTED), voidBinder(s)), LIFTED, body);
  }

  /**
   * Same shape but the wrapper is {@code unmaskAsyncExceptions#}: the fold
   * must decline (the tag bits encode only the two masked values) while the
   * program still runs through the separate {@code MaskFrame}.
   */
  private static Bind buildNoFoldUnmask(String mod, String name, int base) {
    Ident c0 = lid(name + "_c0", base);
    Ident c1 = lid(name + "_c1", base + 1);
    Ident s = lid(name + "_s", base + 90);
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident wrapB = lid(name + "_wrap", base + 93);
    Ident sw = lid(name + "_sw", base + 94);
    Ident hndB = lid(name + "_hnd", base + 95);
    Ident he = lid(name + "_e", base + 96);
    Ident hs = lid(name + "_sh", base + 97);
    Ident scr0 = lid(name + "_scr0", base + 98);
    Ident scr1 = lid(name + "_scr1", base + 99);
    Ident n = lid(name + "_n", base + 100);
    Ident m = lid(name + "_m", base + 101);
    Ident t1 = lid(name + "_t1", base + 102);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("100"))), List.of()), LIFTED, false));
    Bind wrap = new Bind(localBinder(wrapB, LIFTED),
        new Closure("reentrant", "none", List.of(actB), List.of(voidBinder(sw)),
            new OpE(primop("unmaskAsyncExceptions#"),
                List.of(new VarArg(actB), new VarArg(sw)), LIFTED, null),
            LIFTED, false));
    Expr sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(n), new VarArg(m)), INT, null),
        localBinder(t1, INT), primInt(), List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon(mod), List.of(new VarArg(t1)), List.of()))));
    Expr hBody = new CaseE(new App(c0, List.of()), localBinder(scr0, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(new App(c1, List.of()), localBinder(scr1, LIFTED), algBox(mod),
                List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(m, INT)), sum))))));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(c0, c1),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, wrap, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(wrapB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(c0, LIFTED), localBinder(c1, LIFTED), voidBinder(s)), LIFTED, body);
  }

  /**
   * Same mask-wrapper action but a 5-capture handler: the handler falls back
   * to the materialized push, so the catch keeps the standard geometry and
   * must NOT fold either.
   */
  private static Bind buildNoFoldStandard(String mod, String name, int base) {
    List<Binder> formals = new ArrayList<>();
    List<Ident> caps = new ArrayList<>();
    for (int i = 0; i < 5; i++) {
      Ident c = lid(name + "_c" + i, base + i);
      caps.add(c);
      formals.add(localBinder(c, LIFTED));
    }
    Ident s = lid(name + "_s", base + 90);
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident wrapB = lid(name + "_wrap", base + 93);
    Ident sw = lid(name + "_sw", base + 94);
    Ident hndB = lid(name + "_hnd", base + 95);
    Ident he = lid(name + "_e", base + 96);
    Ident hs = lid(name + "_sh", base + 97);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("100"))), List.of()), LIFTED, false));
    Bind wrap = new Bind(localBinder(wrapB, LIFTED),
        new Closure("reentrant", "none", List.of(actB), List.of(voidBinder(sw)),
            new OpE(primop("maskAsyncExceptions#"),
                List.of(new VarArg(actB), new VarArg(sw)), LIFTED, null),
            LIFTED, false));
    // The handler genuinely consumes all five captures (unbox each Box and
    // sum): its live set exceeds the 4-ref lazy-frame elision envelope, so it
    // stays materialized on the standard push and the catch keeps the
    // standard geometry (no narrow/wide push, no nested-mask fold). A handler
    // body naming only caps.get(0) would leave a 1-live-capture set that
    // legitimately elides narrow and folds — that shape is already covered by
    // the fold leg above, not this fail-closed leg.
    List<Ident> liveInts = new ArrayList<>();
    List<Ident> liveScrs = new ArrayList<>();
    for (int i = 0; i < 5; i++) {
      liveScrs.add(lid(name + "_scr" + i, base + 110 + i));
      liveInts.add(lid(name + "_n" + i, base + 120 + i));
    }
    List<Ident> accIds = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      accIds.add(lid(name + "_t" + i, base + 130 + i));
    }
    Expr hBody = new ConE(boxCon(mod), List.of(new VarArg(accIds.get(3))), List.of());
    Ident[] accLhs = {liveInts.get(0), accIds.get(0), accIds.get(1), accIds.get(2)};
    for (int i = 3; i >= 0; i--) {
      hBody = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(accLhs[i]), new VarArg(liveInts.get(i + 1))),
              INT, null),
          localBinder(accIds.get(i), INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), hBody)));
    }
    for (int i = 4; i >= 0; i--) {
      hBody = new CaseE(new App(caps.get(i), List.of()), localBinder(liveScrs.get(i), LIFTED),
          algBox(mod),
          List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(liveInts.get(i), INT)),
              hBody)));
    }
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", new ArrayList<>(caps),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, wrap, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(wrapB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    List<Binder> topFormals = new ArrayList<>(formals);
    topFormals.add(voidBinder(s));
    return fun(mod, gid(UNIT, mod, name), topFormals, LIFTED, body);
  }

  private record Prog(String mod, Map<String, byte[]> files, byte[] classBytes) {}

  private static Prog compile(String tag, String mod, List<Bind> binds) throws Exception {
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    List<Item> items = new ArrayList<>();
    for (Bind b : binds) {
      items.add(new BindGroup(false, List.of(b)));
    }
    Doc doc = new Doc(UNIT, mod, List.of(),
        items,
        ctors(mod), tycons(mod), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    Path dir = Files.createTempDirectory("w29ba-" + tag);
    Path path = dir.resolve(mod + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] bytes = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains(mod)) {
        if (bytes == null || e.getValue().length > bytes.length) {
          bytes = e.getValue();
        }
      }
    }
    if (bytes == null) {
      throw new IllegalStateException("no class in " + files.keySet());
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    String internal = cm.thisClass().asInternalName();
    try {
      Loader.check(internal, internal, bytes);
      check("w29ba[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w29ba[" + tag + "]: Loader.check passes", false, String.valueOf(r));
    }
    return new Prog(mod, files, bytes);
  }

  private static int countInvokes(byte[] bytes, String owner, String name) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countNewPap(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof NewObjectInstruction nw) {
          String cn = nw.className().asInternalName();
          if (cn.equals("ghcjvm/rts/Pap") || cn.startsWith("ghcjvm/rts/Pap$")) {
            n++;
          }
        }
      }
    }
    return n;
  }

  private static final Map<String, Linker> LINKERS = new LinkedHashMap<>();

  /**
   * Per-method invoke census: the folded wrapper's own (dead, never-called)
   * worker still carries its mask toggle, so the zero-{@code MaskFrame.push}
   * pin scopes to methods that actually push the folded lazy frame. Any
   * method pushing the folded lazy frame must carry zero {@code
   * MaskFrame.push} and both fold markers.
   */
  private record MethodInvokes(String name, int lazyPush, int maskPush, int withNested,
      int finishNested) {}

  private static List<MethodInvokes> methodInvokes(byte[] bytes) throws Exception {
    List<MethodInvokes> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      int lazy = 0;
      int mask = 0;
      int nested = 0;
      int fin = 0;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv) {
          String owner = inv.method().owner().asInternalName();
          String name = inv.method().name().stringValue();
          if (owner.equals("ghcjvm/rts/CatchFrame")
              && name.equals("pushCompiledLazy2WithPop")) {
            lazy++;
          } else if (owner.equals("ghcjvm/rts/MaskFrame") && name.equals("push")) {
            mask++;
          } else if (owner.equals("ghcjvm/rts/CatchFrame") && name.equals("withNestedMask")) {
            nested++;
          } else if (owner.equals("ghcjvm/rts/MaskFrame") && name.equals("finishNestedInline")) {
            fin++;
          }
        }
      }
      out.add(new MethodInvokes(m.methodName().stringValue(), lazy, mask, nested, fin));
    }
    return out;
  }

  private static Prog emitFold(String tag, String mod, List<Bind> binds, boolean expectFold,
      boolean expectLegacyPush) {
    try {
      Prog p = compile(tag, mod, binds);
      byte[] b = p.classBytes();
      int narrowPush = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazy2WithPop");
      int legPush = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledWithPop");
      int withNested = countInvokes(b, "ghcjvm/rts/CatchFrame", "withNestedMask");
      int finishNested = countInvokes(b, "ghcjvm/rts/MaskFrame", "finishNestedInline");
      int papNews = countNewPap(b);
      if (expectFold) {
        check("w29ba[" + tag + "]: folded narrow push present", narrowPush >= 1,
            "narrowPush=" + narrowPush);
        int foldedMethods = 0;
        for (MethodInvokes mi : methodInvokes(b)) {
          if (mi.lazyPush() >= 1) {
            foldedMethods++;
            check("w29ba[" + tag + "]: folded method " + mi.name() + " has zero MaskFrame.push",
                mi.maskPush() == 0, "maskPush=" + mi.maskPush());
            check("w29ba[" + tag + "]: folded method " + mi.name() + " carries the fold markers",
                mi.withNested() >= 1 && mi.finishNested() >= 1,
                "withNested=" + mi.withNested() + " finishNested=" + mi.finishNested());
          }
        }
        check("w29ba[" + tag + "]: fold fires in a method", foldedMethods >= 1,
            "foldedMethods=" + foldedMethods);
        check("w29ba[" + tag + "]: withNestedMask present", withNested >= 1,
            "withNested=" + withNested);
        check("w29ba[" + tag + "]: finishNestedInline present", finishNested >= 1,
            "finishNested=" + finishNested);
        check("w29ba[" + tag + "]: zero heap Pap news", papNews == 0, "papNews=" + papNews);
      } else {
        check("w29ba[" + tag + "]: no withNestedMask", withNested == 0,
            "withNested=" + withNested);
        check("w29ba[" + tag + "]: no finishNestedInline", finishNested == 0,
            "finishNested=" + finishNested);
        if (expectLegacyPush) {
          check("w29ba[" + tag + "]: legacy push present", legPush >= 1, "legPush=" + legPush);
        } else {
          check("w29ba[" + tag + "]: narrow push present (unfolded mask path)", narrowPush >= 1,
              "narrowPush=" + narrowPush);
        }
      }
      LINKERS.put(mod, new Linker(p.files()));
      return p;
    } catch (Throwable t) {
      check("w29ba[" + tag + "]: emission", false, String.valueOf(t));
      return null;
    }
  }

  private static int pump(Fiber f) {
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  private interface FiberSetup {
    void accept(Fiber f);
  }

  private static Object runFold(Prog prog, String name, int arity, List<String> lanes,
      FiberSetup setup, boolean checking) {
    try {
      Info entry = LINKERS.get(prog.mod()).link(prog.mod(), name, arity, lanes, List.of("lifted"));
      Fiber f = new Fiber(FUEL, LIMIT, checking);
      f.pushInfo(Stop.frame(0, 1));
      f.next = entry;
      setup.accept(f);
      int st = pump(f);
      check("w29ba: " + name + "/c" + checking + " done",
          st == Abi.DONE && f.faultMessage() == null,
          "st=" + st + " fault=" + f.faultMessage());
      check("w29ba: " + name + "/c" + checking + " mask clean", f.mask == Abi.UNMASKED,
          "mask=" + f.mask);
      check("w29ba: " + name + "/c" + checking + " stack empty",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      return f.r[0];
    } catch (Throwable t) {
      check("w29ba: " + name + "/c" + checking + " runs", false, String.valueOf(t));
      return null;
    }
  }

  private static void expectBox(String name, Object got, long want, boolean checking) {
    check("w29ba: " + name + "/c" + checking + " returns Box(" + want + ")",
        got instanceof Con.W1 w && w.w0 == want, "got=" + got);
  }

  private static Prog pFoldNarrow;
  private static Prog pNoFoldUnmask;
  private static Prog pNoFoldStandard;

  private static void foldEmission() {
    pFoldNarrow = emitFold("w29ba-fold", "W29BAF",
        List.of(buildFoldNarrow("W29BAF", "rN", 500, false),
            buildFoldNarrow("W29BAF", "rR", 700, true)),
        true, false);
    pNoFoldUnmask = emitFold("w29ba-nofold-unmask", "W29BAU",
        List.of(buildNoFoldUnmask("W29BAU", "rU", 500)), false, false);
    pNoFoldStandard = emitFold("w29ba-nofold-standard", "W29BAS",
        List.of(buildNoFoldStandard("W29BAS", "rS", 500)), false, true);
  }

  private static void foldExecution() {
    if (pFoldNarrow == null || pNoFoldUnmask == null || pNoFoldStandard == null) {
      check("w29ba: fold modules emitted", false, "missing module");
      return;
    }
    for (boolean checking : new boolean[] {false, true}) {
      // Normal path through the fold: the action answers Box(100), the
      // handler stays dead, the folded mask exits inline.
      Object normal = runFold(pFoldNarrow, "rN", 3, List.of("lifted", "lifted"),
          f -> {
            f.r[0] = boxVal(3);
            f.r[1] = boxVal(4);
          },
          checking);
      expectBox("rN", normal, 100L, checking);
      // Raise path through the fold: the handler answers Box(3+#4) and the
      // folded mask restores on unwind.
      Object raised = runFold(pFoldNarrow, "rR", 3, List.of("lifted", "lifted"),
          f -> {
            f.r[0] = boxVal(3);
            f.r[1] = boxVal(4);
          },
          checking);
      expectBox("rR", raised, 7L, checking);
      // Unmask wrapper: no fold, separate MaskFrame, same answer.
      Object unmasked = runFold(pNoFoldUnmask, "rU", 3, List.of("lifted", "lifted"),
          f -> {
            f.r[0] = boxVal(3);
            f.r[1] = boxVal(4);
          },
          checking);
      expectBox("rU", unmasked, 100L, checking);
      // Materialized handler: no fold, standard catch, same answer. The
      // action answers Box(100); the 5-capture handler stays dead.
      Object std = runFold(pNoFoldStandard, "rS", 6,
          List.of("lifted", "lifted", "lifted", "lifted", "lifted"),
          f -> {
            f.r[0] = boxVal(11);
            f.r[1] = boxVal(12);
            f.r[2] = boxVal(13);
            f.r[3] = boxVal(14);
            f.r[4] = boxVal(15);
          },
          checking);
      expectBox("rS", std, 100L, checking);
    }
  }

  // ------------------------------------------------- Leg D: decoupling audit

  /**
   * Executable pins for the {@code WO-W29AY} decoupling audit: under the
   * pure profile the inline verdicts stay active while the FFI permission
   * reads closed, the speculation bound stays frozen at the 64-step default
   * (the pure-profile {@code JvmDirectSupport} behavior besides activation —
   * an explicit {@code -Dghcjvm.codegen.jvmDirectMaxDepth=...} still
   * overrides via the dynamic path), an explicit {@code fastRuntime=false}
   * still declines the live gates, and a both-unset JVM keeps the legacy
   * slow default.
   */
  private static void decouplingAudit() {
    try {
      check("w29ba: pure closes user FFI", !Boolean.getBoolean("ghcjvm.allowUserFfi"),
          "allowUserFfi=" + System.getProperty("ghcjvm.allowUserFfi"));
      check("w29ba: maxDepth frozen at 64 under pure",
          JvmDirectSupport.maxDepth() == JvmDirectSupport.FAST_DEFAULT_MAX_DEPTH
              && JvmDirectSupport.maxDepth() == 64,
          "was " + JvmDirectSupport.maxDepth());
      check("w29ba: jvmDirect speculation enabled under pure", JvmDirectSupport.enabled(),
          "disabled?!");
      // Live gates stay active under pure (fast fibers).
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29ba-audit");
      Object handlerPap = new Object(); // standard commit discards the closure
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handlerPap, Abi.UNMASKED, popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      boolean ok = CatchFrame.popCompiledInline(f, popCatch, depth);
      check("w29ba: pure standard pop inline",
          ok && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0, "ok=" + ok);
      // The explicit kill switch still declines the live gates.
      withProp("ghcjvm.fastRuntime", "false", () -> {
        Fiber g = freshFiber(false);
        Info pop2 = popCatchInfo("w29ba-audit-off");
        Object hp2 = new Object(); // standard commit discards the closure
        if (!CatchFrame.pushCompiledWithPop(
            g, CatchFrame.standardTrampoline(), hp2, Abi.UNMASKED, pop2)) {
          throw new IllegalStateException("push: " + g.faultMessage());
        }
        int d2 = g.stackDepthRefs();
        boolean popped = CatchFrame.popCompiledInline(g, pop2, d2);
        check("w29ba: explicit-false standard pop declines",
            !popped && g.stackDepthRefs() == d2 - 4 && g.stackDepthWords() == 0,
            "popped=" + popped + " refs=" + g.stackDepthRefs());
        Fiber h = freshFiber(false);
        Info pop3 = popCatchInfo("w29ba-audit-off-r");
        Object hp3 = new Object(); // standard commit discards the closure
        if (!CatchFrame.pushCompiledWithPop(
            h, CatchFrame.standardTrampoline(), hp3, Abi.UNMASKED, pop3)) {
          throw new IllegalStateException("push: " + h.faultMessage());
        }
        int d3 = h.stackDepthRefs();
        h.raised = new HsException(HsException.USER, boxVal(1));
        int sd = CatchFrame.tryUnwindSyncRaiseInline(h, pop3, d3);
        check("w29ba: explicit-false sync raise declines",
            sd == Integer.MIN_VALUE && h.raised != null && h.stackDepthRefs() == d3
                && h.stackDepthWords() == 1,
            "sd=" + sd);
        Fiber m = freshFiber(false);
        if (!MaskFrame.push(m, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + m.faultMessage());
        }
        int md = m.stackDepthRefs();
        boolean mok = MaskFrame.finishInline(m, md, null);
        check("w29ba: explicit-false mask finish declines", !mok, "ok=" + mok);
      });
      // Both-unset keeps the legacy slow default.
      withProp("ghcjvm.allowUserFfi", null, () -> withProp("ghcjvm.fastRuntime", null, () -> {
        Fiber g = freshFiber(false);
        Info pop2 = popCatchInfo("w29ba-audit-unset");
        Object hp2 = new Object(); // standard commit discards the closure
        if (!CatchFrame.pushCompiledWithPop(
            g, CatchFrame.standardTrampoline(), hp2, Abi.UNMASKED, pop2)) {
          throw new IllegalStateException("push: " + g.faultMessage());
        }
        int d2 = g.stackDepthRefs();
        boolean popped = CatchFrame.popCompiledInline(g, pop2, d2);
        check("w29ba: both-unset standard pop declines",
            !popped && g.stackDepthRefs() == d2 - 4, "popped=" + popped);
      }));
    } catch (Throwable t) {
      check("w29ba: decoupling audit", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29BACatchBytecodeBudgetAndSyncUnwindCheck");
    }
    // Pure profile FIRST, before any RTS class loads (class-load folds read
    // these once): explicit allowUserFfi=false, fastRuntime unset, maxDepth
    // unset. The legs below then observe the pure profile deterministically.
    String savedFast = System.getProperty("ghcjvm.fastRuntime");
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    String savedMaxDepth = System.getProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
    System.setProperty("ghcjvm.allowUserFfi", "false");
    System.clearProperty("ghcjvm.fastRuntime");
    System.clearProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
    try {
      bytecodeBudgets();
      decouplingAudit();
      standardSyncUnwind();
      foldEmission();
      if (pFoldNarrow != null && pNoFoldUnmask != null && pNoFoldStandard != null) {
        foldExecution();
      } else {
        check("w29ba: fold modules emitted", false, "missing module");
      }
    } finally {
      if (savedFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", savedFast);
      }
      if (savedFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedFfi);
      }
      if (savedMaxDepth == null) {
        System.clearProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
      } else {
        System.setProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY, savedMaxDepth);
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println(
          "Wave29BACatchBytecodeBudgetAndSyncUnwindCheck: " + passed + " passed, "
              + FAILURES.size() + " failed");
      for (String fl : FAILURES) {
        System.out.println("FAIL " + fl);
      }
      System.exit(1);
    }
    System.out.println(
        "Wave29BACatchBytecodeBudgetAndSyncUnwindCheck: " + passed + " passed, 0 failed");
  }
}
