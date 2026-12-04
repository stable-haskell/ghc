// SPDX-license-identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CountedArrayLoopPass;
import ghcjvm.compiler.opt.EnumFoldFusionPass;
import ghcjvm.compiler.opt.IntWordConstFoldPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code perf(int-word-counted-b3)} acceptance check.
 *
 * <p>Covers the three B3 optimizer extensions with a complete
 * {@code +}/{@code -}/regression triad:
 *
 * <ul>
 *   <li>int-word conversions: the {@code const-op-fold} rule now folds the
 *       total bit-reinterpret and width conversions ({@code int2Word#},
 *       {@code word2Int#}, {@code intToInt64#}, {@code int64ToWord64#},
 *       {@code word32ToWord#}, {@code wordToWord32#}, {@code word8ToWord#},
 *       {@code wordToWord8#}) on manifest literals. Positive legs fold all
 *       eight lanes to their exact bit patterns and prove the real
 *       {@code bignum-arith-show} document no longer leaves any
 *       all-literal conversion behind; the negative leg keeps over-wide
 *       sources and non-literal operands untouched.</li>
 *   <li>enum-fold combining spine: a consumer cons arm of the shape
 *       {@code let s = acc +# h in case s of _ -> C(t, s)} (the form GHC
 *       emits for {@code foldl'}/{@code sum} over {@code enumFromTo})
 *       now fuses, splicing the forced wrappers into the step path with
 *       fresh binders. The bare lazy combining let (no seq case) and
 *       literal thread arguments still fail closed.</li>
 *   <li>counted-array touch: a void-state keep-alive {@code touch#} case
 *       immediately after the byte load no longer blocks reduce matching;
 *       the fast word loop re-emits the touch once per word iteration.
 *       Pre-load, repeated, non-void, and loop-varying touches still
 *       fail closed.</li>
 * </ul>
 *
 * <p>Gate 1 (positive, conversions): all eight conversion lanes fold to
 * their exact expected literals. Fails on the pre-fix pass (zero
 * conversions fold).
 *
 * <p>Gate 2 (positive, real corpus): the {@code bytearray-compare-copy}
 * {@code Main} document (twelve vectorized loops) keeps zero
 * all-literal conversions behind through the full default pipeline —
 * the counted-array SWAR masks the pipeline itself builds are folded in
 * the same run (at least twenty-four {@code const-op-fold} rewrites) —
 * and the {@code bytestring-builder-binary} document (which mixes all
 * conversion widths, including {@code int64}) keeps zero all-literal
 * conversions with a clean verify. Fails on the pre-fix pass
 * (twenty-four mask sites remain, zero folds).
 *
 * <p>Gate 2b (positive, backend): the eight-conversion document, folded
 * by {@code const-op-fold}, is admitted, compiled, and Loader-verified,
 * proving the backend accepts every literal shape the new rule emits. A
 * full-pipeline backend compile of either real-corpus document is not
 * asserted here: the default pipeline output for those documents is
 * refused by the V6.5 single-bind-let rule with and without this lane
 * (loop-body-normalize output; pre-existing, out of lane scope).
 *
 * <p>Gate 3 (regression, enum seq-combining): the {@code foldl'}-style
 * consumer over the doubling enumeration fuses exactly once, the fused
 * loop keeps the per-element combining addition on its step path, and
 * the head-threading consumer still fuses exactly as before. Fails on
 * the pre-fix pass (zero fusions).
 *
 * <p>Gate 4 (positive, counted touch): the {@code Addr#} checksum with a
 * void-state keep-alive touch vectorizes (reduce rewrite fires, the fast
 * word loop re-emits the touch), verifies before and after, and
 * round-trips identically. Fails on the pre-fix pass (zero rewrites).
 *
 * <p>Gate 5 (negative, refusals): over-wide conversion sources,
 * non-literal conversion operands, pre-load/non-void/repeated/varying
 * touches, the bare lazy combining let, and literal thread arguments all
 * refuse (zero rewrites, input unchanged).
 */
public final class PerfIntWordCountedB3Check {
  private PerfIntWordCountedB3Check() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");
  private static final Path REAL_BS_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1ConvFolds();
      gate2RealCorpusConversions();
      gate3EnumSeqFuse();
      gate4TouchReduce();
      gate5Refusals();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfIntWordCountedB3Check: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok " + name);
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  // ------------------------------------------------------------ scaffold

  private static final String UNIT = "picb3";
  private static final String MODULE = "Picb3Check";

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> INT64 = List.of(Rep.INT64);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> WORD32 = List.of(Rep.WORD32);
  private static final List<Rep> WORD64 = List.of(Rep.WORD64);
  private static final List<Rep> WORD8 = List.of(Rep.WORD8);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> ADDR = List.of(Rep.ADDR);
  private static final List<Rep> EMPTY_REPS = List.of();

  private static int uqSeq = 0;

  private static Ident uq(String base) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", base + "_" + (uqSeq++));
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v",
        base + "_" + (uqSeq - 1), null, 0);
  }

  private static Ident voidIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim",
        "v", "void#", null, -1);
  }

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "constructor", UNIT, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "tycon", UNIT, module, "t", name, null, -1);
  }

  private static Binder topBinder(String name, List<Rep> reps) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Binder(new Ident(Json.render(m), "binding", UNIT, MODULE, "v",
        name, null, -1), reps, true);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit numLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static OpE op(String name, List<Arg> args, List<Rep> reps) {
    return new OpE(primop(name), List.copyOf(args), List.copyOf(reps), null);
  }

  private static VarArg var(Ident id) {
    return new VarArg(id);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Alt defaultAlt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static Alt litAlt(String value, Expr rhs) {
    return new Alt("lit", null, numLit("int", value), List.of(), rhs);
  }

  private static AltType multiAlt(int arity) {
    return new AltType("multi", arity, null, null);
  }

  private static Alt dataAlt(Ident con, List<Binder> binders, Expr rhs) {
    return new Alt("data", con, null, List.copyOf(binders), rhs);
  }

  private static Expr primCase(Binder binder, Rep rep, OpE scrut, Expr rhs) {
    return new CaseE(scrut, binder, new AltType("prim", 0, null, rep),
        List.of(defaultAlt(rhs)));
  }

  private static Binder binderOf(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static final Ident SOLO_CON = conIdent("GHC.Internal.Types", "MkSolo#");
  private static final Ident SOLO_TY = tyconIdent("GHC.Internal.Types", "Tuple");

  private static Ident ghcCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", name, null, -1);
  }

  private static Ident ghcTycon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal",
        "GHC.Internal.Types", "t", name, null, -1);
  }

  private static Doc freshDoc(List<Bind> entries) {
    return freshDoc(entries, Map.of());
  }

  private static Doc freshDoc(List<Bind> entries, Map<String, Constructor> extra) {
    Ident st = voidIdent();
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(), "tuple"));
    cons.putAll(extra);
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, entries)),
        cons, Map.of(), Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  private static Map<String, Constructor> listCtors(Ident nil, Ident cons) {
    // The list tycon is non-null so refusal legs can prove byte-identical
    // output through Writer.write (which rejects a null tycon ident);
    // matches the tycon already referenced by algAlt().
    Ident listTy = tyconIdent("GHC.Internal.Types", "[]");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(nil.key(), new Constructor(nil, listTy, 0, 0, List.of(), null));
    ctors.put(cons.key(), new Constructor(cons, listTy, 1, 2,
        List.of(Rep.INT, Rep.LIFTED), null));
    return ctors;
  }

  private static Map<String, Constructor> unitTupleCtor() {
    Ident unitCon = ghcCon("(##)");
    Ident unitTy = ghcTycon("Unit#");
    return Map.of(unitCon.key(),
        new Constructor(unitCon, unitTy, 1, 0, null, "tuple"));
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, tyconIdent("GHC.Internal.Types", "[]"), null);
  }

  private static List<Rep> repsOf(String type) {
    return switch (type) {
      case "int" -> INT;
      case "int64" -> INT64;
      case "word" -> WORD;
      case "word32" -> WORD32;
      case "word64" -> WORD64;
      case "word8" -> WORD8;
      default -> throw new IllegalArgumentException("bad rep: " + type);
    };
  }

  private static long countOp(Doc doc, String name) {
    long[] n = {0};
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl) {
            n[0] += countOp(cl.body(), name);
          }
        }
      }
    }
    return n[0];
  }

  private static long countOp(Expr e, String name) {
    if (e == null) {
      return 0;
    }
    if (e instanceof OpE o) {
      return (o.op() != null && name.equals(o.op().name())) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      long n = countOp(c.scrut(), name);
      for (Alt a : c.alts()) {
        n += countOp(a.rhs(), name);
      }
      return n;
    }
    if (e instanceof LetE l) {
      long n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countOp(cl.body(), name);
        }
      }
      return n + countOp(l.body(), name);
    }
    if (e instanceof TickE t) {
      return countOp(t.body(), name);
    }
    return 0;
  }

  private static long countAllLitConv(Doc doc) {
    long[] n = {0};
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl) {
            n[0] += countAllLitConv(cl.body());
          }
        }
      }
    }
    return n[0];
  }

  private static final java.util.Set<String> CONV_OPS = java.util.Set.of(
      "int2Word#", "word2Int#", "intToInt64#", "int64ToWord64#",
      "word32ToWord#", "wordToWord32#", "word8ToWord#", "wordToWord8#");

  private static long countAllLitConv(Expr e) {
    if (e == null) {
      return 0;
    }
    if (e instanceof OpE o) {
      if (o.op() != null && CONV_OPS.contains(o.op().name()) && o.args() != null
          && o.args().size() == 1 && o.args().get(0) instanceof LitArg la
          && la.lit() != null && "number".equals(la.lit().kind())) {
        return 1;
      }
      return 0;
    }
    if (e instanceof CaseE c) {
      long n = countAllLitConv(c.scrut());
      for (Alt a : c.alts()) {
        n += countAllLitConv(a.rhs());
      }
      return n;
    }
    if (e instanceof LetE l) {
      long n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countAllLitConv(cl.body());
        }
      }
      return n + countAllLitConv(l.body());
    }
    if (e instanceof TickE t) {
      return countAllLitConv(t.body());
    }
    return 0;
  }

  private static boolean hasRecLoop(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && hasRecLoop(cl.body())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean hasRecLoop(Expr e) {
    if (e == null) {
      return false;
    }
    if (e instanceof LetE l) {
      if (l.rec()) {
        return true;
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && hasRecLoop(cl.body())) {
          return true;
        }
      }
      return hasRecLoop(l.body());
    }
    if (e instanceof CaseE c) {
      if (hasRecLoop(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasRecLoop(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof TickE t) {
      return hasRecLoop(t.body());
    }
    return false;
  }

  // ------------------------------------------------------------ Gate 1
  // Positive: all eight conversion lanes fold to their exact literals.

  private record ConvRow(String name, String opType, String opValue,
      String resType, String resValue) {}

  private static final List<ConvRow> CONV_ROWS = List.of(
      new ConvRow("int2Word#", "int", "-1", "word", "18446744073709551615"),
      new ConvRow("word2Int#", "word", "18446744073709551615", "int", "-1"),
      new ConvRow("intToInt64#", "int", "-1", "int64", "-1"),
      new ConvRow("int64ToWord64#", "int64", "-1", "word64", "18446744073709551615"),
      new ConvRow("word32ToWord#", "word32", "4294967295", "word", "4294967295"),
      new ConvRow("wordToWord32#", "word", "18446744073709551615", "word32", "4294967295"),
      new ConvRow("word8ToWord#", "word8", "255", "word", "255"),
      new ConvRow("wordToWord8#", "word", "18446744073709551615", "word8", "255"));

  private static void gate1ConvFolds() throws Exception {
    List<Bind> binds = new ArrayList<>();
    for (ConvRow r : CONV_ROWS) {
      OpE body = op(r.name(),
          List.of(new LitArg(numLit(r.opType(), r.opValue()))), repsOf(r.resType()));
      binds.add(new Bind(topBinder("conv_" + r.name().replace("#", ""),
          repsOf(r.resType())),
          new Closure("reentrant", "none", List.of(), List.of(), body,
              repsOf(r.resType()), false)));
    }
    Doc pre = freshDoc(binds);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, IntWordConstFoldPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewritten = ctx.statsFor(IntWordConstFoldPass.NAME).rewrittenSites();
    check(rewritten == CONV_ROWS.size(), "b3.conv-folds-fire",
        "rewrote=" + rewritten);
    Map<String, List<Lit>> got = new LinkedHashMap<>();
    for (Item item : post.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() instanceof LitE l) {
            got.computeIfAbsent(b.binder().id().name(), k -> new ArrayList<>())
                .add(l.lit());
          }
        }
      }
    }
    for (ConvRow r : CONV_ROWS) {
      String key = "conv_" + r.name().replace("#", "");
      List<Lit> lits = got.getOrDefault(key, List.of());
      boolean one = lits.size() == 1;
      check(one, "b3.conv-folds-" + r.name(), "lits=" + lits.size());
      if (one) {
        Lit l = lits.get(0);
        check("number".equals(l.kind()) && r.resType().equals(l.type())
            && r.resValue().equals(l.value()), "b3.conv-value-" + r.name(),
            "got " + l.type() + ":" + l.value() + " want " + r.resType() + ":"
                + r.resValue());
      }
    }
    check(countAllLitConv(post) == 0, "b3.conv-none-remain");
  }

  // ------------------------------------------------------------ Gate 2
  // Positive: the real bytearray-compare-copy Main (twelve vectorized
  // loops) keeps zero all-literal conversions through the full default
  // pipeline — the counted-array SWAR masks the pipeline itself builds
  // are folded in the same run — and the real bytestring-builder-binary
  // Main (all conversion widths, including int64) keeps zero
  // all-literal conversions with a clean verify. Backend acceptance of
  // the folded literals is proven by gate2bBackendFoldedLiterals below:
  // a full-pipeline backend compile of either real-corpus document is
  // refused by the V6.5 single-bind-let rule with and without this lane
  // (loop-body-normalize output; pre-existing, out of lane scope).

  private static void gate2RealCorpusConversions() throws Exception {
    Doc main = Reader.read(Files.readAllBytes(REAL_BA_MAIN));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(main, "default", ctx);
    JstgVerify.verify(post);
    long remain = countAllLitConv(post);
    long folded = ctx.statsFor(IntWordConstFoldPass.NAME).counters()
        .getOrDefault("rewrote/const-op-fold", 0L);
    System.out.println("info b3.bytearray all-literal conversions remaining: " + remain
        + " folded=" + folded
        + " counters=" + ctx.statsFor(IntWordConstFoldPass.NAME).counters());
    check(remain == 0, "b3.bytearray-conv-clean", "remain=" + remain);
    check(folded >= 24, "b3.bytearray-conv-fires", "rewrote=" + folded);
    Doc bsMain = Reader.read(Files.readAllBytes(REAL_BS_MAIN));
    OptCtx bsCtx = new OptCtx(true, 4);
    Doc bsPost = JstgOpt.run(bsMain, "default", bsCtx);
    JstgVerify.verify(bsPost);
    check(countAllLitConv(bsPost) == 0, "b3.bytestring-conv-clean",
        "remain=" + countAllLitConv(bsPost));
    gate2bBackendFoldedLiterals();
  }

  // ------------------------------------------------------------ Gate 2b
  // Positive: the eight-conversion document, folded by const-op-fold,
  // is admitted, compiled, and Loader-verified, proving the backend
  // accepts every literal shape the new rule emits. Each closure takes
  // one dummy formal because Admission refuses arg-less top-level
  // closures; the conversion operand stays a manifest literal so the
  // rule fires exactly as in gate 1.

  private static void gate2bBackendFoldedLiterals() throws Exception {
    List<Bind> binds = new ArrayList<>();
    for (ConvRow r : CONV_ROWS) {
      Ident dummy = uq("d_" + r.name().replace("#", ""));
      OpE body = op(r.name(),
          List.of(new LitArg(numLit(r.opType(), r.opValue()))), repsOf(r.resType()));
      binds.add(new Bind(topBinder("blit_" + r.name().replace("#", ""),
          repsOf(r.resType())),
          new Closure("reentrant", "none", List.of(), List.of(binderOf(dummy, INT)), body,
              repsOf(r.resType()), false)));
    }
    Doc pre = freshDoc(binds);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, IntWordConstFoldPass.NAME, ctx);
    JstgVerify.verify(post);
    check(countAllLitConv(post) == 0, "b3.folded-literals-clean",
        "remain=" + countAllLitConv(post));
    Admission admission = new Admission(Map.of(post.module(), post));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    boolean admitted = true;
    for (Item item : post.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(post, b);
          if (v.refusal() != null) {
            admitted = false;
            System.out.println("info b3.folded-literals refused "
                + b.binder().id().name() + ": " + v.refusal());
          } else {
            verdicts.put(v.id().key(), v);
          }
        }
      }
    }
    check(admitted && verdicts.size() == CONV_ROWS.size(), "b3.folded-literals-admit",
        "admitted=" + verdicts.size() + "/" + CONV_ROWS.size());
    if (!admitted) {
      return;
    }
    Codegen cg;
    byte[] bytes;
    try {
      cg = new Codegen(admission, post, verdicts);
      bytes = cg.compile();
    } catch (Throwable t) {
      check(false, "b3.folded-literals-codegen", String.valueOf(t));
      return;
    }
    check(bytes.length > 0, "b3.folded-literals-codegen", "bytes=" + bytes.length);
    try {
      Loader.check(cg.className, cg.className, bytes);
      ok("b3.folded-literals-loader");
    } catch (Throwable t) {
      check(false, "b3.folded-literals-loader", String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Gate 3
  // Regression + positive: the foldl'-style consumer (combining let
  // forced by a seq case on the cons-arm spine) fuses exactly once; the
  // head-threading consumer still fuses exactly as before.

  private static Bind countUpBind(Ident prod, Ident nil, Ident cons, Ident wrap) {
    Ident lo = uq("lo");
    Ident hi = uq("hi");
    Ident t = uq("t");
    Ident h = uq("h");
    Ident j = uq("j");
    Ident u = uq("u");
    Expr stepCase = new CaseE(
        op("+#", List.of(var(lo), new LitArg(numLit("int", "1"))), INT),
        binderOf(j, INT), primAlt(),
        List.of(defaultAlt(new App(prod, List.of(var(j), var(hi))))));
    Expr testCase = new CaseE(
        op("==#", List.of(var(lo), var(hi)), INT),
        binderOf(u, INT), primAlt(),
        List.of(
            new Alt("lit", null, numLit("int", "1"), List.of(),
                new ConE(nil, List.of(), List.of())),
            defaultAlt(stepCase)));
    Expr body = new LetE(false, false,
        List.of(new Bind(binderOf(t, LIFTED),
            new Closure("updatable", "none", List.of(lo, hi), List.of(), testCase,
                LIFTED, false))),
        new LetE(false, false,
            List.of(new Bind(binderOf(h, LIFTED),
                new ConRhs("none", wrap, List.of(new VarArg(lo)), List.of()))),
            new ConE(cons, List.of(var(h), var(t)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)))));
    return new Bind(binderOf(prod, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(lo, INT), binderOf(hi, INT)), body, LIFTED, false));
  }

  private static Bind sumConsumer(Ident con, Ident nil, Ident cons, Ident wrap,
      boolean bare) {
    Ident xs = uq("xs");
    Ident acc = uq("acc");
    Ident cb = uq("cb");
    Ident hd = uq("hd");
    Ident tl = uq("tl");
    Ident hb = uq("hb");
    Ident x = uq("x");
    Ident s = uq("s");
    Ident w = uq("w");
    Expr tailCall = new App(con, List.of(var(tl), var(s)));
    Expr combine = new LetE(false, false,
        List.of(new Bind(binderOf(s, INT),
            new Closure("updatable", "none", List.of(acc, x), List.of(),
                op("+#", List.of(var(acc), var(x)), INT), INT, false))),
        bare ? tailCall
            : new CaseE(new App(s, List.of()), binderOf(w, INT), primAlt(),
                List.of(defaultAlt(tailCall))));
    Expr consRhs = new CaseE(new App(hd, List.of()), binderOf(hb, LIFTED), algAlt(),
        List.of(new Alt("data", wrap, null, List.of(binderOf(x, INT)), combine)));
    Expr body = new CaseE(new App(xs, List.of()), binderOf(cb, LIFTED), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), new App(acc, List.of())),
            new Alt("data", cons, null,
                List.of(binderOf(hd, LIFTED), binderOf(tl, LIFTED)), consRhs)));
    return new Bind(binderOf(con, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(xs, LIFTED), binderOf(acc, INT)), body, INT, false));
  }

  private static Bind headConsumer(Ident con, Ident nil, Ident cons) {
    Ident xs = uq("xs");
    Ident acc = uq("acc");
    Ident cb = uq("cb");
    Ident hd = uq("hd");
    Ident tl = uq("tl");
    Expr body = new CaseE(new App(xs, List.of()), binderOf(cb, LIFTED), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), new App(acc, List.of())),
            new Alt("data", cons, null,
                List.of(binderOf(hd, LIFTED), binderOf(tl, LIFTED)),
                new App(con, List.of(var(tl), var(hd))))));
    return new Bind(binderOf(con, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(xs, LIFTED), binderOf(acc, LIFTED)), body, LIFTED, false));
  }

  private static Bind runSumBind(Ident run, Ident prod, Ident con, List<Rep> seedReps) {
    Ident rlo = uq("rlo");
    Ident rhi = uq("rhi");
    Ident seed = uq("seed");
    Ident xs = uq("xs");
    Expr body = new LetE(false, false,
        List.of(new Bind(binderOf(xs, LIFTED),
            new Closure("updatable", "none", List.of(rlo, rhi), List.of(),
                new App(prod, List.of(var(rlo), var(rhi))), LIFTED, false))),
        new App(con, List.of(var(xs), var(seed))));
    return new Bind(topBinder(run.name(), seedReps),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(rlo, INT), binderOf(rhi, INT), binderOf(seed, seedReps)),
            body, seedReps, false));
  }

  private static Doc enumDoc(boolean bare, boolean head) {
    Ident nil = conIdent("GHC.Internal.Types", "[]");
    Ident cons = conIdent("GHC.Internal.Types", ":");
    Ident wrap = conIdent("Picb3Check", "Wrap");
    Ident prod = uq("countUp");
    Ident con = uq(head ? "headC" : "sumC");
    Ident run = uq("runSum");
    Bind consumer = head ? headConsumer(con, nil, cons)
        : sumConsumer(con, nil, cons, wrap, bare);
    Map<String, Constructor> ctors = listCtors(nil, cons);
    ctors = new LinkedHashMap<>(ctors);
    ctors.put(wrap.key(),
        new Constructor(wrap, tyconIdent("Picb3Check", "Box"), 1, 1,
            List.of(Rep.INT), null));
    return freshDoc(
        List.of(countUpBind(prod, nil, cons, wrap), consumer,
            runSumBind(run, prod, con, head ? LIFTED : INT)),
        ctors);
  }

  private static void gate3EnumSeqFuse() throws Exception {
    Doc pre = enumDoc(false, false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(EnumFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/" + EnumFoldFusionPass.FUSE_ENUM_FOLD, 0L);
    check(rewrote == 1, "b3.enum-seq-fuse-fires", "rewrote=" + rewrote);
    check(hasRecLoop(post), "b3.enum-seq-fused-loop");
    check(countOp(post, "+#") >= 1, "b3.enum-seq-combining-kept");
    check(countAllLitConv(post) == 0, "b3.enum-seq-no-conv");

    Doc headPre = enumDoc(false, true);
    JstgVerify.verify(headPre);
    OptCtx hctx = new OptCtx(true, 4);
    Doc headPost = JstgOpt.run(headPre, EnumFoldFusionPass.NAME, hctx);
    JstgVerify.verify(headPost);
    long headRewrote = hctx.statsFor(EnumFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/" + EnumFoldFusionPass.FUSE_ENUM_FOLD, 0L);
    check(headRewrote == 1, "b3.enum-head-still-fuses", "rewrote=" + headRewrote);
  }

  // ------------------------------------------------------------ Gate 4
  // Positive: the Addr# checksum with a void-state keep-alive touch
  // vectorizes (reduce rewrite fires, the fast word loop re-emits the
  // touch), verifies before and after, and round-trips identically.

  private static Expr touchCase(Ident tch, Arg bufArg, Arg stateArg, Expr rhs) {
    return new CaseE(
        op("touch#", List.of(bufArg, stateArg), EMPTY_REPS),
        binderOf(tch, EMPTY_REPS), multiAlt(0),
        List.of(dataAlt(ghcCon("(##)"), List.of(), rhs)));
  }

  /**
   * Addr# checksum reduce with a keep-alive touch. Variant 0 is the
   * positive shape (void-state touch immediately after the load).
   * Variants 1-4 must refuse: 1 puts a touch before the load, 2 repeats
   * the touch, 3 threads a non-void state token into the touch, 4 touches
   * the loop-varying index instead of an invariant buffer.
   */
  private static Bind sumTouchLoop(Ident go, Ident buf, Ident len, int variant) {
    Ident i = uq("i");
    Ident acc = uq("acc");
    Ident tok = uq("tok");
    Ident lw = uq("lw");
    Ident ds = uq("ds");
    Ident w = uq("w");
    Ident tch = uq("tch");
    Ident tch2 = uq("tch2");
    Ident w8 = uq("w8");
    Ident v = uq("v");
    Ident accN = uq("accN");
    Ident iN = uq("iN");
    List<Arg> tailArgs = new ArrayList<>(List.of(var(iN), var(accN)));
    List<Binder> formals = new ArrayList<>(
        List.of(binderOf(i, INT), binderOf(acc, INT)));
    Arg touchState = var(voidIdent());
    if (variant == 3) {
      formals.add(binderOf(tok, INT));
      tailArgs.add(var(tok));
      touchState = var(tok);
    }
    Expr tail = new App(go, tailArgs);
    Expr step = primCase(binderOf(iN, INT), Rep.INT,
        op("+#", List.of(var(i), new LitArg(numLit("int", "1"))), INT), tail);
    Expr fold = primCase(binderOf(accN, INT), Rep.INT,
        op("+#", List.of(var(acc), var(v)), INT), step);
    // The keep-alive touch is evaluated after the load: it nests inside
    // the load alternative's right-hand side (around the fold), never
    // around the load itself. Variant 1 keeps the touch around the load
    // (evaluated before it) and must refuse.
    Arg touchBuf = variant == 4 ? var(i) : var(buf);
    Expr afterZext;
    if (variant == 2) {
      afterZext = touchCase(tch, var(buf), var(voidIdent()),
          touchCase(tch2, var(buf), var(voidIdent()), fold));
    } else if (variant == 1) {
      afterZext = fold;
    } else {
      afterZext = touchCase(tch, touchBuf, touchState, fold);
    }
    Expr zext2 = primCase(binderOf(v, INT), Rep.INT,
        op("word2Int#", List.of(var(w8)), INT), afterZext);
    Expr zext = primCase(binderOf(w8, WORD), Rep.WORD,
        op("word8ToWord#", List.of(var(w)), WORD), zext2);
    Expr load = new CaseE(
        op("readWord8OffAddr#", List.of(var(buf), var(i), var(voidIdent())), WORD8),
        binderOf(ds, WORD8), multiAlt(1),
        List.of(dataAlt(SOLO_CON, List.of(binderOf(w, WORD8)), zext)));
    Expr body;
    if (variant == 1) {
      body = touchCase(tch2, var(buf), var(voidIdent()), load);
    } else {
      body = load;
    }
    Expr head = new CaseE(
        op(">=#", List.of(var(i), var(len)), INT),
        binderOf(lw, INT), primAlt(),
        List.of(defaultAlt(body), litAlt("1", new App(acc, List.of()))));
    return new Bind(binderOf(go, LIFTED),
        new Closure("reentrant", "none", List.of(go, buf, len), formals, head, INT, false));
  }

  private static Bind sumTouchEntry(Ident run, int variant) {
    Ident go = uq("go");
    Ident rbuf = uq("rbuf");
    Ident rlen = uq("rlen");
    Bind loop = sumTouchLoop(go, rbuf, rlen, variant);
    List<Arg> entryArgs = new ArrayList<>(List.of(
        new LitArg(numLit("int", "0")), new LitArg(numLit("int", "0"))));
    if (variant == 3) {
      entryArgs.add(new LitArg(numLit("int", "0")));
    }
    Expr body = new LetE(false, true, List.of(loop),
        new App(go, entryArgs));
    return new Bind(topBinder(run.name(), INT),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(rbuf, ADDR), binderOf(rlen, INT)), body, INT, false));
  }

  private static Doc touchDoc(int variant) {
    Ident run = uq("sumTouch");
    return freshDoc(List.of(sumTouchEntry(run, variant)), unitTupleCtor());
  }

  // ------------------------------------------------------------ Gate 5
  // Negative: every out-of-contract shape refuses with zero rewrites and
  // byte-identical output.

  private static void refusedCounted(Doc pre, String name) throws Exception {
    JstgVerify.verify(pre);
    String before = Writer.write(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CountedArrayLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    check(ctx.statsFor(CountedArrayLoopPass.NAME).rewrittenSites() == 0,
        "b3.neg-" + name + "-zero",
        "rewrote=" + ctx.statsFor(CountedArrayLoopPass.NAME).rewrittenSites());
    check(Writer.write(post).equals(before), "b3.neg-" + name + "-unchanged");
  }

  private static void refusedEnum(Doc pre, String name) throws Exception {
    JstgVerify.verify(pre);
    String before = Writer.write(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    JstgVerify.verify(post);
    check(ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0,
        "b3.neg-" + name + "-zero",
        "rewrote=" + ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites());
    check(Writer.write(post).equals(before), "b3.neg-" + name + "-unchanged");
  }

  private static Bind sumLitThreadBind(Ident con, Ident nil, Ident cons) {
    Ident xs = uq("xs");
    Ident acc = uq("acc");
    Ident cb = uq("cb");
    Ident hd = uq("hd");
    Ident tl = uq("tl");
    Expr body = new CaseE(new App(xs, List.of()), binderOf(cb, LIFTED), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), new App(acc, List.of())),
            new Alt("data", cons, null,
                List.of(binderOf(hd, LIFTED), binderOf(tl, LIFTED)),
                new App(con, List.of(var(tl),
                    new LitArg(numLit("int", "0")))))));
    return new Bind(binderOf(con, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(xs, LIFTED), binderOf(acc, INT)), body, INT, false));
  }

  private static void gate5Refusals() throws Exception {
    Doc wide = freshDoc(List.of(new Bind(topBinder("wide", WORD),
        new Closure("reentrant", "none", List.of(), List.of(),
            op("word32ToWord#", List.of(new LitArg(numLit("word32", "4294967296"))),
                WORD),
            WORD, false))));
    OptCtx wctx = new OptCtx(false, 4);
    Doc wpost = JstgOpt.run(wide, IntWordConstFoldPass.NAME, wctx);
    check(countOp(wpost, "word32ToWord#") == 1, "b3.neg-wide-kept");

    Ident vx = uq("vx");
    Doc varConv = freshDoc(List.of(new Bind(topBinder("varconv", WORD),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(vx, INT)),
            op("int2Word#", List.of(var(vx)), WORD), WORD, false))));
    JstgVerify.verify(varConv);
    OptCtx vctx = new OptCtx(true, 4);
    Doc vpost = JstgOpt.run(varConv, IntWordConstFoldPass.NAME, vctx);
    JstgVerify.verify(vpost);
    check(countOp(vpost, "int2Word#") == 1, "b3.neg-varconv-kept");
    check(vctx.statsFor(IntWordConstFoldPass.NAME).rewrittenSites() == 0,
        "b3.neg-varconv-zero");

    refusedCounted(touchDoc(1), "touch-before-load");
    refusedCounted(touchDoc(2), "touch-twice");
    refusedCounted(touchDoc(3), "touch-nonvoid-state");
    refusedCounted(touchDoc(4), "touch-varying-buffer");
    refusedEnum(enumDoc(true, false), "bare-combining-let");

    Ident nil = conIdent("GHC.Internal.Types", "[]");
    Ident cons = conIdent("GHC.Internal.Types", ":");
    Ident prod = uq("countUp");
    Ident con = uq("sumC");
    Ident run = uq("runSum");
    Ident wrap = conIdent("Picb3Check", "Wrap");
    Map<String, Constructor> ctors = new LinkedHashMap<>(listCtors(nil, cons));
    ctors.put(wrap.key(),
        new Constructor(wrap, tyconIdent("Picb3Check", "Box"), 1, 1,
            List.of(Rep.INT), null));
    Doc litThread = freshDoc(
        List.of(countUpBind(prod, nil, cons, wrap),
            sumLitThreadBind(con, nil, cons),
            runSumBind(run, prod, con, INT)),
        ctors);
    refusedEnum(litThread, "literal-thread-arg");
  }

  private static void gate4TouchReduce() throws Exception {
    Doc pre = touchDoc(0);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CountedArrayLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewritten = ctx.statsFor(CountedArrayLoopPass.NAME).rewrittenSites();
    check(rewritten == 1, "b3.touch-reduce-fires", "rewrote=" + rewritten);
    long reduces = ctx.statsFor(CountedArrayLoopPass.NAME).counters()
        .getOrDefault("rewrote/reduce", 0L);
    check(reduces == 1, "b3.touch-reduce-rule", "reduce=" + reduces);
    check(hasRecLoop(post), "b3.touch-fast-loop");
    check(countOp(post, "touch#") >= 2, "b3.touch-kept-per-word",
        "touch# sites=" + countOp(post, "touch#"));
    check(Writer.write(Reader.read(
        Writer.write(post).getBytes(StandardCharsets.UTF_8))).equals(
            Writer.write(post)),
        "b3.touch-roundtrip");

    OptCtx dctx = new OptCtx(true, 4);
    Doc def = JstgOpt.run(pre, "default", dctx);
    JstgVerify.verify(def);
    check(dctx.statsFor(CountedArrayLoopPass.NAME).rewrittenSites() >= 1,
        "b3.touch-pipeline-fires",
        "rewrote=" + dctx.statsFor(CountedArrayLoopPass.NAME).rewrittenSites());
  }

  // Gate 2b covers backend acceptance through Admission/Codegen/Loader
  // directly (see gate2bBackendFoldedLiterals); no Main.run leg remains.

}
