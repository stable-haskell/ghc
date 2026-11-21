// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Wave 17 {@code jstg-2.3-draft} {@code OptFacts} local-key collision guard.
 *
 * <p>Provenance: NoFib {@code real/hpg} {@code GenVal.jstg.json}. Local JSTG
 * binder ordinals reset per top-level closure, so {@code ("v", "x1", 1)} in
 * one closure is distinct from {@code ("v", "x1", 1)} in a sibling closure.
 * Closure #29 holds a nested 2-arg function with {@code tag_sig: "whnf"}
 * while closure #27 binds {@code x1#1} as a lazy data-alternative field and
 * returns it in tail position. The flat per-key facts map let #29's facts
 * shadow #27's, so #27 skipped its {@code instanceof Thunk} probe and
 * returned a raw {@code Thunk$W1R1} where the caller ({@code ++}) demanded a
 * {@code Con}: {@code ClassCastException}.
 *
 * <p>Document order below is load-bearing: {@code f1} (whose nested
 * {@code x1#1} carries the {@code whnf} facts) is filed last so the legacy
 * flat map ends shadowed exactly like {@code GenVal}. The post-fix
 * identity-keyed intake must be order-insensitive.
 *
 * <p>Output contract: every line printed by {@link #run} starts with
 * {@code ok }; a failure prints {@code FAIL ...} and {@link #run} returns
 * nonzero.
 */
public final class Wave17OptFactsLocalCollisionCheck {
  private Wave17OptFactsLocalCollisionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs the single collision scenario; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      localKeyCollision();
    } catch (Throwable t) {
      check("w17o-collision-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- JSON builders

  /** Sorted map: rendered keys are always canonical regardless of put order. */
  private static Map<String, Object> m(Object... kv) {
    Map<String, Object> out = new TreeMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      out.put((String) kv[i], kv[i + 1]);
    }
    return out;
  }

  private static Map<String, Object> gid(String unit, String module, String name) {
    return m("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  private static Map<String, Object> lid(String name, int ord) {
    return m("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  private static Map<String, Object> conId(String unit, String module, String name) {
    return m("entity", "constructor", "module", module, "name", name, "ns", "d", "unit", unit);
  }

  private static Map<String, Object> topBinder(String unit, String module, String name) {
    return m("exported", true, "id", gid(unit, module, name), "reps", List.of("lifted"));
  }

  private static Map<String, Object> localBinder(String name, int ord) {
    return m("id", lid(name, ord), "reps", List.of("lifted"));
  }

  private static Map<String, Object> facts(
      String tagSig, List<Boolean> oneShot, List<String> strictness) {
    Map<String, Object> f = new TreeMap<>();
    if (tagSig != null) {
      f.put("tag_sig", tagSig);
    }
    if (oneShot != null) {
      f.put("one_shot", oneShot);
    }
    if (strictness != null) {
      f.put("strictness", strictness);
    }
    return f;
  }

  private static Map<String, Object> bindEntry(
      Map<String, Object> binder, Map<String, Object> rhs, Map<String, Object> optFacts) {
    Map<String, Object> e = new TreeMap<>();
    e.put("binder", binder);
    e.put("rhs", rhs);
    if (optFacts != null) {
      e.putAll(optFacts);
    }
    return e;
  }

  private static Map<String, Object> closureRhs(List<Object> args, Object body) {
    return m(
        "args", args,
        "body", body,
        "ccs", "dont-care",
        "free", List.of(),
        "kind", "closure",
        "type_reps", List.of("lifted"),
        "update", "reentrant");
  }

  private static Map<String, Object> app(Object fun, List<Object> args) {
    return m("args", args, "e", "app", "fun", fun);
  }

  private static Map<String, Object> varArg(Map<String, Object> id) {
    return m("var", id);
  }

  private static Map<String, Object> letOne(Object bind, Object body) {
    return m("binds", List.of(bind), "body", body, "e", "let", "rec", false);
  }

  private static Map<String, Object> bindItem(Object bind) {
    return m("binds", List.of(bind), "kind", "bind", "rec", false);
  }

  /**
   * The collision document: four top-level functions sharing the local key
   * {@code ("v", "x1", 1)}.
   *
   * <ul>
   *   <li>{@code f2}: cases on {@code MkBox}, binds the lazy field to
   *       {@code x1#1}, returns it in tail position.
   *   <li>{@code f3}: nested {@code let x1#1 = \p -> p} (1 arg) with 1-arg
   *       {@code one_shot}/{@code strictness} facts.
   *   <li>{@code f4}: nested {@code let x1#1 = \z -> z} (1 arg) with no facts.
   *   <li>{@code f1}: nested {@code let x1#1 = \p q -> p} (2 args) with
   *       {@code tag_sig: "whnf"} facts, filed last so the legacy flat map
   *       ends shadowed (GenVal #29 shadows #27).
   * </ul>
   *
   * <p>Validator V3.4 numbers local ordinals per top-level right-hand side
   * in pre-order, so every right-hand side binds {@code x1#0} before its
   * {@code x1#1} (as the real GenVal closures do): a second formal on
   * {@code f1}/{@code f3}/{@code f4} and the case binder on {@code f2}.
   *
   * <p>{@code f1} itself carries non-colliding {@code tag_sig: "whnf"}
   * facts on its unique global binder and must stay WHNF throughout.
   */
  private static byte[] collisionDoc() {
    Map<String, Object> f1Nested = bindEntry(localBinder("x1", 1),
        closureRhs(List.of(localBinder("p", 0), localBinder("q", 0)), app(lid("p", 0), List.of())),
        facts("whnf", List.of(false, false), List.of("L", "L")));
    Map<String, Object> f1Body = letOne(f1Nested,
        app(lid("x1", 1), List.of(varArg(lid("x1", 0)), varArg(lid("a", 0)))));
    Map<String, Object> f1 = bindEntry(topBinder("u", "W17O", "f1"),
        closureRhs(List.of(localBinder("x1", 0), localBinder("a", 0)), f1Body),
        facts("whnf", List.of(true, true), List.of("S", "S")));

    Map<String, Object> f2Alt = m("binders", List.of(localBinder("x1", 1)),
        "con", m("c", "data", "con", conId("u", "W17O", "MkBox")),
        "rhs", app(lid("x1", 1), List.of()));
    Map<String, Object> f2Body = m(
        "alt_type", m("t", "alg", "tycon",
            m("entity", "tycon", "module", "W17O", "name", "Box", "ns", "t", "unit", "u")),
        "alts", List.of(f2Alt),
        "binder", localBinder("x1", 0),
        "e", "case",
        "scrut", app(lid("w", 0), List.of()));
    Map<String, Object> f2 = bindEntry(topBinder("u", "W17O", "f2"),
        closureRhs(List.of(localBinder("w", 0)), f2Body), null);

    Map<String, Object> f3Nested = bindEntry(localBinder("x1", 1),
        closureRhs(List.of(localBinder("p", 0)), app(lid("p", 0), List.of())),
        facts(null, List.of(true), List.of("S")));
    Map<String, Object> f3 = bindEntry(topBinder("u", "W17O", "f3"),
        closureRhs(List.of(localBinder("x1", 0), localBinder("a", 0)),
            letOne(f3Nested, app(lid("x1", 1), List.of(varArg(lid("a", 0)))))),
        null);

    Map<String, Object> f4Nested = bindEntry(localBinder("x1", 1),
        closureRhs(List.of(localBinder("z", 0)), app(lid("z", 0), List.of())), null);
    Map<String, Object> f4 = bindEntry(topBinder("u", "W17O", "f4"),
        closureRhs(List.of(localBinder("x1", 0), localBinder("a", 0)),
            letOne(f4Nested, app(lid("x1", 1), List.of(varArg(lid("a", 0)))))),
        null);

    List<Object> ctors = List.of(m("field_reps", List.of("lifted"),
        "id", conId("u", "W17O", "MkBox"), "rep_arity", 1, "tag", 1,
        "tycon", m("entity", "tycon", "module", "W17O", "name", "Box", "ns", "t", "unit", "u")));
    List<Object> tycons = List.of(m(
        "constructors", List.of(m("id", conId("u", "W17O", "MkBox"), "tag", 1)),
        "id", m("entity", "tycon", "module", "W17O", "name", "Box", "ns", "t", "unit", "u")));
    Map<String, Object> doc = m(
        "bindings", List.of(bindItem(f2), bindItem(f3), bindItem(f4), bindItem(f1)),
        "constructors", ctors,
        "externals", List.of(),
        "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of()),
        "module", m("name", "W17O", "unit", "u"),
        "opt", "-O1",
        "opt_flags", List.of(),
        "producer", m("frontend", "w17o-check", "ghc", "9.14"),
        "profile", m(
            "jstg_abi", "jstg-2.3-draft",
            "machine_model", "jvm64",
            "profile_id", "stable-ghc-9.14",
            "source_profile", "stable-ghc-9.14",
            "word_bits", 64),
        "requires", List.of(),
        "tycons", tycons,
        "version", "2.3-draft");
    return Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  // ------------------------------------------------------- reflective validator

  /** Validate canonical bytes; null when the validator is unreachable. */
  private static Boolean validatorValid(byte[] doc) throws Exception {
    Class<?> validator;
    try {
      validator = Class.forName("ghcjvm.validator.Validator");
    } catch (ClassNotFoundException e) {
      return null;
    }
    Object validation =
        validator.getMethod("validate", byte[].class).invoke(null, (Object) doc);
    return (boolean) validation.getClass().getMethod("isValid").invoke(validation);
  }

  /** First finding rendered for diagnostics; best effort, never throws. */
  private static String firstFinding(byte[] doc) {
    try {
      Class<?> validator = Class.forName("ghcjvm.validator.Validator");
      Object validation =
          validator.getMethod("validate", byte[].class).invoke(null, (Object) doc);
      Object findings = validation.getClass().getMethod("findings").invoke(validation);
      if (findings instanceof List<?> list && !list.isEmpty()) {
        return String.valueOf(list.get(0));
      }
      return "(no findings)";
    } catch (Throwable t) {
      return "(validator unreachable: " + t + ")";
    }
  }

  // ------------------------------------------------------------- model helpers

  /** Every {@link Bind} in the document: top-level plus nested. */
  private static List<Bind> allBindsDeep(Doc doc) {
    List<Bind> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b);
          collectNested(b, out);
        }
      }
    }
    return out;
  }

  private static void collectNested(Bind b, List<Bind> out) {
    if (b.rhs() instanceof Closure c) {
      collectNestedExpr(c.body(), out);
    }
  }

  private static void collectNestedExpr(Expr e, List<Bind> out) {
    switch (e) {
      case CaseE c -> {
        collectNestedExpr(c.scrut(), out);
        for (var a : c.alts()) {
          collectNestedExpr(a.rhs(), out);
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          out.add(b);
          collectNested(b, out);
        }
        collectNestedExpr(l.body(), out);
      }
      case TickE t -> collectNestedExpr(t.body(), out);
      default -> {}
    }
  }

  /** Top-level bind by binder name. */
  private static Bind findTop(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals(name)) {
            return b;
          }
        }
      }
    }
    return null;
  }

  /** First nested bind under the named top-level bind (or null). */
  private static Bind findNested(Doc doc, String topName) {
    Bind top = findTop(doc, topName);
    if (top == null) {
      return null;
    }
    List<Bind> nested = new ArrayList<>();
    collectNested(top, nested);
    return nested.isEmpty() ? null : nested.get(0);
  }

  /** Admits every bind; returns the refusal texts (empty when clean). */
  private static List<String> admitProblems(Doc doc, List<Bind> binds) {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    List<String> problems = new ArrayList<>();
    for (Bind b : binds) {
      Admission.Verdict v = admission.admitBind(doc, b);
      if (v.refusal() != null) {
        problems.add(b.binder().id().pretty() + ": " + v.refusal());
      }
    }
    return problems;
  }

  private static String factsText(OptFacts f) {
    if (f == null) {
      return "null";
    }
    return "tag=" + f.tagSig() + " oneShot=" + f.oneShot() + " strict=" + f.strictness();
  }

  // ------------------------------------------------------------------ scenario

  private static void localKeyCollision() throws Exception {
    byte[] doc = collisionDoc();
    Boolean valid = validatorValid(doc);
    if (valid == null) {
      check("w17o-validator-present", false, "validator classes absent from -cp");
    } else {
      check("w17o-validator", valid, firstFinding(doc));
    }

    Doc parsed;
    try {
      parsed = Reader.read(doc);
    } catch (Json.Refused r) {
      check("w17o-read", false, r.getMessage());
      return;
    }
    check("w17o-read", true, null);

    List<Bind> binds = allBindsDeep(parsed);
    List<String> problems = admitProblems(parsed, binds);
    check("w17o-admit-clean", problems.isEmpty(),
        problems.isEmpty() ? binds.size() + " binds admitted" : String.valueOf(problems));

    String x1Key = Reader.ident(lid("x1", 1)).key();
    String f1Key = Reader.ident(gid("u", "W17O", "f1")).key();
    check("w17o-x1-not-whnf", !ImportDirectLowering.isProvablyWhnf(parsed, x1Key),
        "colliding x1#1 claimed WHNF");
    check("w17o-f1-whnf", ImportDirectLowering.isProvablyWhnf(parsed, f1Key),
        "non-colliding whnf function f1 not WHNF");

    Bind f1x = findNested(parsed, "f1");
    Bind f3x = findNested(parsed, "f3");
    Bind f4x = findNested(parsed, "f4");
    check("w17o-nested-found", f1x != null && f3x != null && f4x != null, "missing nested x1#1");
    if (f1x == null || f3x == null || f4x == null) {
      return;
    }
    OptFacts f1Facts = ImportDirectLowering.optFactsFor(parsed, f1x);
    OptFacts f3Facts = ImportDirectLowering.optFactsFor(parsed, f3x);
    check("w17o-f1-facts",
        f1Facts != null && "whnf".equals(f1Facts.tagSig())
            && List.of(false, false).equals(f1Facts.oneShot())
            && List.of("L", "L").equals(f1Facts.strictness()),
        factsText(f1Facts));
    check("w17o-f3-facts",
        f3Facts != null && f3Facts.tagSig() == null && List.of(true).equals(f3Facts.oneShot())
            && List.of("S").equals(f3Facts.strictness()),
        factsText(f3Facts));
    check("w17o-f4-no-facts", ImportDirectLowering.optFactsFor(parsed, f4x) == null,
        factsText(ImportDirectLowering.optFactsFor(parsed, f4x)));
    check("w17o-key-omitted", ImportDirectLowering.optFactsFor(parsed, x1Key) == null,
        "collided key still filed at key level");

    byte[] roundTrip = Writer.write(parsed).getBytes(StandardCharsets.UTF_8);
    Boolean revalid = validatorValid(roundTrip);
    if (revalid == null) {
      check("w17o-rt-validator-present", false, "validator classes absent from -cp");
    } else {
      check("w17o-rt-validator", revalid, firstFinding(roundTrip));
    }
    Doc parsed2;
    try {
      parsed2 = Reader.read(roundTrip);
    } catch (Json.Refused r) {
      check("w17o-rt-read", false, r.getMessage());
      return;
    }
    check("w17o-rt-read", true, null);
    check("w17o-rt-x1-not-whnf", !ImportDirectLowering.isProvablyWhnf(parsed2, x1Key),
        "colliding x1#1 claimed WHNF after round-trip");
    OptFacts f3Facts2 = ImportDirectLowering.optFactsFor(parsed2, findNested(parsed2, "f3"));
    OptFacts f1Facts2 = ImportDirectLowering.optFactsFor(parsed2, findNested(parsed2, "f1"));
    check("w17o-rt-f3-facts",
        f3Facts2 != null && List.of(true).equals(f3Facts2.oneShot())
            && List.of("S").equals(f3Facts2.strictness()) && f3Facts2.tagSig() == null,
        factsText(f3Facts2));
    check("w17o-rt-f1-facts",
        f1Facts2 != null && "whnf".equals(f1Facts2.tagSig())
            && List.of(false, false).equals(f1Facts2.oneShot()),
        factsText(f1Facts2));
    check("w17o-rt-f4-no-facts",
        ImportDirectLowering.optFactsFor(parsed2, findNested(parsed2, "f4")) == null,
        "f4 x1#1 gained facts in round-trip");

    Doc optDoc = JstgOpt.run(parsed, "default", new OptCtx());
    check("w17o-opt-x1-not-whnf", !ImportDirectLowering.isProvablyWhnf(optDoc, x1Key),
        "colliding x1#1 claimed WHNF after JstgOpt");
    List<Bind> optBinds = allBindsDeep(optDoc);
    List<String> optProblems = admitProblems(optDoc, optBinds);
    check("w17o-opt-admit-clean", optProblems.isEmpty(), String.valueOf(optProblems));

    endToEndThunkProbe(parsed);
  }

  // ------------------------------------------------- end-to-end: f2 enters the field

  /** Entered-counting thunk evaluating to a fixed {@code Con}. */
  public static final class EnterOnce extends Code {
    final Object value;
    int enters;
    private final Info self = Info.thunk(this, 0, "w17o.enterOnce");

    EnterOnce(Object v) {
      value = v;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      enters++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * {@code f2(MkBox(thunkW1R1))}: the lazy field must be entered exactly
   * once and deliver the {@code Con} (pre-fix the raw {@code Thunk$W1R1}
   * was returned: {@code ClassCastException} on the caller's {@code Con}
   * cast).
   */
  private static void endToEndThunkProbe(Doc parsed) throws Exception {
    Admission admission = new Admission(Map.of(parsed.module(), parsed));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : parsed.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(parsed, b);
          if (v.refusal() != null) {
            check("w17o-e2e-admit", false, b.binder().id() + ": " + v.refusal());
            return;
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, parsed, verdicts);
    Compiled compiled = new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));

    Con conMkU = Con.make(
        Info.constructor("W17O.Box.MkU", 1, new byte[0]), new long[0], new Object[0]);
    EnterOnce code = new EnterOnce(conMkU);
    Thunk thunkW1R1 = Thunk.ofWord1Ref1(code.entry(), 42L, conMkU);
    Con conBox = Con.make(Info.constructor("W17O.Box.MkBox", 1, new byte[0]), new long[0],
        new Object[] {thunkW1R1});
    Fiber f;
    try {
      f = runEntry(compiled, "W17O", "f2", 1, List.of("lifted"), List.of("lifted"), new long[0],
          new Object[] {conBox});
    } catch (ClassCastException e) {
      check("w17o-e2e-exact", false, "ClassCastException: " + e.getMessage());
      return;
    }
    check("w17o-e2e-entered", code.enters == 1, "enters=" + code.enters);
    boolean exact = false;
    String detail = "r0=" + f.r[0];
    try {
      Con got = (Con) f.r[0];
      exact = got == conMkU;
      if (!exact) {
        detail = "wrong con: " + f.r[0];
      }
    } catch (ClassCastException e) {
      detail = "ClassCastException: " + e.getMessage();
    }
    check("w17o-e2e-exact", exact, detail);
  }

  // ------------------------------------------------------------- compile helpers

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  /** Run to completion across scheduler-quantum yields; returns yield count. */
  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, arity, argReps, resultReps);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }
}
