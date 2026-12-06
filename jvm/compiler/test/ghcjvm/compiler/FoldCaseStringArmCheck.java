// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for the fold-case refused-arm P0 slice
// (pixel-w160-compiler-opt): FoldCasePass deleted a must-refuse
// string case alternative, laundering malformed input past Admission.
//
// A `lit` alternative over a string literal is never a matchable
// value (a string alternative is not an Addr value; Admission
// refuses any case carrying one with `literal string is not
// supported`). The H1Alt shape -- `case n of wild { "hello" -> n;
// default -> n }` with identical right-hand sides -- collapsed to a
// single default arm under the same-rhs rule, so the pipeline
// accepted a program its own contract refuses: no refusal in the
// manifest and the link succeeded. The fix fails closed up front in
// `foldCase` (see Note [Fold case preserves refused arms] in
// FoldCasePass): a case carrying a string `lit` arm stays verbatim
// for Admission to refuse. Well-typed programs never carry string
// arms, so accepted programs are unaffected.
//
// No workload, module, symbol, literal, or constant is recognized
// anywhere in these expectations. See Note [Fold case preserves
// refused arms] in FoldCasePass.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.FoldCasePass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * {@code FoldCaseStringArmCheck}: the {@code +} / {@code -} /
 * regression triad for the fold-case refused-arm fix.
 *
 * <ul>
 *   <li>Regression: the H1Alt shape (a string {@code lit} arm beside
 *       a default arm with an identical right-hand side) survives
 *       {@code fold-case} verbatim, and still refuses end to end
 *       with {@code literal string is not supported}.</li>
 *   <li>Positive ({@code +}): well-typed folds still fire -- a
 *       number-literal same-rhs collapse, a literal-match narrowing,
 *       and legitimate wrapper inlining over non-string formals (a
 *       synthetic all-used {@code Int#} wrapper beta-reduces to the
 *       direct primop) all behave exactly as before; the H1Pass call
 *       whose string formals are unused stays a call (its string
 *       statics survive; see Note [Wrapper inline preserves string literal actuals]
 *       in {@code SmallWrapperInlinePass}), and the surviving H1Pass
 *       entry still links and runs.</li>
 *   <li>Negative ({@code -}): malformed shapes stay fail-closed --
 *       a string arm beside a default over a manifest literal, and
 *       duplicated string arms, all survive the pass for
 *       {@code Admission} to refuse.</li>
 * </ul>
 */
public final class FoldCaseStringArmCheck {
  private FoldCaseStringArmCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionH1AltSurvivesFoldCase();
    regressionH1AltRefusesEndToEnd();
    positiveNumberSameRhsCollapses();
    positiveLitMatchNarrows();
    positiveWrapperInlineIntact();
    positiveH1PassRuns();
    negativeLitCaseStringArmPreserved();
    negativeDuplicateStringArmsPreserved();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("foldcase-string-arm-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ builders

  private static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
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

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit num(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit str(byte[] bytes) {
    return new Lit("string", null, null, null, bytes, null, null, null);
  }

  private static AltType primIntAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Expr topBody(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl) {
            return cl.body();
          }
        }
      }
    }
    return null;
  }

  private static Path h1Fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/h1-expr-write/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/h1-expr-write/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Map<String, byte[]> compileJar(Path src, String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    Path jstg = dir.resolve(src.getFileName());
    Files.copy(src, jstg);
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return jarFiles;
  }

  private static Fiber runIntEntry(Info entry, long n, String label) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      check(label + " reserve", false, f.faultMessage());
      return f;
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.next = entry;
    int status = Dispatcher.run(f);
    check(label + " DONE", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    return f;
  }

  /** One top-level `entry` closure over the given body, prim-int case binder shape. */
  private static Doc oneEntryDoc(String unit, String module, Expr body) {
    Ident entry = topId(unit, module, "entry");
    Ident n = lid("n", 0);
    Closure cl = new Closure("reentrant", "dont-care", List.of(), List.of(lb(n, List.of(Rep.INT))),
        body, List.of(Rep.INT), false);
    return new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(entry, List.of(Rep.LIFTED)), cl)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // ------------------------------------------------------------ regression

  /**
   * Regression: the exact H1Alt shape survives {@code fold-case}
   * verbatim. Before the fix the same-rhs rule collapsed it to a
   * single default arm, deleting the refused string alternative.
   */
  private static void regressionH1AltSurvivesFoldCase() {
    try {
      Path src = h1Fixture("H1Alt.jstg.json");
      if (src == null) {
        check("fsa: H1Alt fixture present", false, "H1Alt.jstg.json");
        return;
      }
      Doc pre = Reader.read(Files.readAllBytes(src));
      Doc post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
      check("fsa: H1Alt fold-case verifies", true, "");
      check("fsa: H1Alt fold-case keeps its shape", post == pre, "fold-case rewrote a refused case");
      Expr body = topBody(post, "entry");
      boolean kept = body instanceof CaseE c && c.alts().size() == 2
          && "lit".equals(c.alts().get(0).c()) && c.alts().get(0).lit() != null
          && "string".equals(c.alts().get(0).lit().kind())
          && "default".equals(c.alts().get(1).c());
      check("fsa: H1Alt string arm survives", kept, String.valueOf(body));
    } catch (Throwable t) {
      check("fsa: H1Alt fold-case shape", false, String.valueOf(t));
    }
  }

  /**
   * Regression end to end: the preserved string arm still refuses
   * with the genuine diagnostic, in the manifest and at the link.
   */
  private static void regressionH1AltRefusesEndToEnd() {
    try {
      Path src = h1Fixture("H1Alt.jstg.json");
      if (src == null) {
        check("fsa: H1Alt fixture present", false, "H1Alt.jstg.json");
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, "fsa-h1alt-");
      String manifest = "";
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".link.json")) {
          manifest = new String(e.getValue(), StandardCharsets.UTF_8);
        }
      }
      check("fsa: refusal recorded", manifest.contains("literal string is not supported"), manifest);
      boolean refused = false;
      String msg = "";
      try {
        new Linker(jarFiles).link("H1Alt", "entry", 1, List.of("int"), List.of("int"));
      } catch (Linker.Refused r) {
        refused = true;
        msg = r.getMessage();
      }
      check("fsa: link refuses", refused && msg.contains("literal string is not supported"), msg);
    } catch (Throwable t) {
      check("fsa: H1Alt end-to-end refusal", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ positive

  /**
   * Positive: a well-typed same-rhs case over number literals still
   * collapses to the single default arm. The gate only fires on
   * string arms.
   */
  private static void positiveNumberSameRhsCollapses() {
    Ident wild = lid("wild", 1);
    Ident n = lid("n", 0);
    Expr rhs = new LitE(num("7"));
    CaseE body = new CaseE(new App(n, List.of()), lb(wild, List.of(Rep.INT)), primIntAlt(),
        List.of(new Alt("lit", null, num("1"), List.of(), rhs),
            new Alt("default", null, null, List.of(), new LitE(num("7")))));
    Doc pre = oneEntryDoc("fx", "FxSameRhs", body);
    try {
      JstgVerify.verify(pre);
    } catch (Throwable t) {
      check("fsa: number same-rhs fixture verifies", false, String.valueOf(t));
      return;
    }
    Doc post;
    try {
      post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
    } catch (Throwable t) {
      check("fsa: number same-rhs fold verifies", false, String.valueOf(t));
      return;
    }
    Expr out = topBody(post, "entry");
    boolean collapsed = out instanceof CaseE c && c.alts().size() == 1
        && "default".equals(c.alts().get(0).c());
    check("fsa: number same-rhs still collapses", collapsed, String.valueOf(out));
  }

  /**
   * Positive: a literal match over a manifest number still narrows
   * to the single taken arm.
   */
  private static void positiveLitMatchNarrows() {
    Ident wild = lid("wild", 1);
    CaseE body = new CaseE(new LitE(num("2")), lb(wild, List.of(Rep.INT)), primIntAlt(),
        List.of(new Alt("lit", null, num("2"), List.of(), new LitE(num("7"))),
            new Alt("default", null, null, List.of(), new LitE(num("8")))));
    Doc pre = oneEntryDoc("fx", "FxLitMatch", body);
    try {
      JstgVerify.verify(pre);
    } catch (Throwable t) {
      check("fsa: lit-match fixture verifies", false, String.valueOf(t));
      return;
    }
    Doc post;
    try {
      post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
    } catch (Throwable t) {
      check("fsa: lit-match fold verifies", false, String.valueOf(t));
      return;
    }
    Expr out = topBody(post, "entry");
    boolean narrowed = out instanceof CaseE c && c.alts().size() == 1
        && "lit".equals(c.alts().get(0).c()) && c.alts().get(0).lit() != null
        && "2".equals(c.alts().get(0).lit().value());
    check("fsa: lit-match still narrows", narrowed, String.valueOf(out));
  }

  /**
   * Positive: legitimate wrapper inlining is untouched by the
   * string-literal gate. A synthetic small wrapper over non-string
   * formals -- {@code w x y = x +# y}, both formals used, called
   * with {@code 100#} and {@code n} -- still beta-reduces to the
   * direct primop through the full default pipeline.
   *
   * <p>The H1Pass fixture deliberately does NOT inline: its wrapper
   * {@code f} leaves both string formals unused, so inlining would
   * delete two string-literal actuals (two static {@code Addr}s).
   * That site fails closed per Note [Wrapper inline preserves string
   * literal actuals] in {@code SmallWrapperInlinePass} and stays a
   * call; the pin below guards that fail-closed shape.
   */
  private static void positiveWrapperInlineIntact() {
    Ident w = topId("fx", "FxWrapInline", "w");
    Ident entryId = topId("fx", "FxWrapInline", "entry");
    Ident x = lid("x", 10);
    Ident y = lid("y", 11);
    Ident n = lid("n", 12);
    Closure wrap = new Closure("reentrant", "dont-care", List.of(),
        List.of(lb(x, List.of(Rep.INT)), lb(y, List.of(Rep.INT))),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)),
            List.of(Rep.INT), null),
        List.of(Rep.INT), false);
    Closure entryCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(lb(n, List.of(Rep.INT))),
        new App(w, List.of(new LitArg(num("100")), new VarArg(n))),
        List.of(Rep.INT), false);
    Doc pre = new Doc("fx", "FxWrapInline", List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(w, List.of(Rep.LIFTED)), wrap),
            new Bind(tb(entryId, List.of(Rep.LIFTED)), entryCl)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    try {
      JstgVerify.verify(pre);
    } catch (Throwable t) {
      check("fsa: wrapper inline intact", false, "fixture refuses: " + t);
      return;
    }
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx());
    } catch (Throwable t) {
      check("fsa: wrapper inline intact", false, String.valueOf(t));
      return;
    }
    Expr out = topBody(post, "entry");
    boolean inlined = out instanceof OpE o && o.op() != null && "+#".equals(o.op().name());
    check("fsa: wrapper inline intact", inlined, String.valueOf(out));
    try {
      Path src = h1Fixture("H1Pass.jstg.json");
      if (src == null) {
        check("fsa: H1Pass fixture present", false, "H1Pass.jstg.json");
        return;
      }
      Doc h1pre = Reader.read(Files.readAllBytes(src));
      Doc h1post = JstgOpt.run(h1pre, "default", new OptCtx());
      Expr h1out = topBody(h1post, "entry");
      boolean kept = h1out instanceof App a && a.args().size() == 3
          && a.args().get(0) instanceof LitArg la0 && "string".equals(la0.lit().kind())
          && a.args().get(1) instanceof LitArg la1 && "string".equals(la1.lit().kind())
          && a.args().get(2) instanceof VarArg;
      check("fsa: H1Pass string actuals preserved", kept, String.valueOf(h1out));
    } catch (Throwable t) {
      check("fsa: H1Pass string actuals preserved", false, String.valueOf(t));
    }
  }

  /**
   * Positive: the surviving H1Pass entry still links and runs after
   * the fix (dead pure actuals drop soundly; the value is exact).
   */
  private static void positiveH1PassRuns() {
    try {
      Path src = h1Fixture("H1Pass.jstg.json");
      if (src == null) {
        check("fsa: H1Pass fixture present", false, "H1Pass.jstg.json");
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, "fsa-h1pass-");
      Info entry = new Linker(jarFiles).link("H1Pass", "entry", 1, List.of("int"), List.of("int"));
      Fiber f = runIntEntry(entry, 5, "fsa: H1 pass");
      check("fsa: H1 pass returns i +# 100#", f.w[0] == 105, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("fsa: H1 pass runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ negative

  /**
   * Negative: a string arm beside a default over a manifest literal
   * (the rule-1 shape) stays verbatim for Admission to refuse.
   */
  private static void negativeLitCaseStringArmPreserved() {
    Ident sat = lid("sat", 1);
    byte[] hello = {0x48, 0x69};
    CaseE body = new CaseE(new LitE(num("1")), lb(sat, List.of(Rep.INT)), primIntAlt(),
        List.of(new Alt("lit", null, str(hello), List.of(), new LitE(num("7"))),
            new Alt("default", null, null, List.of(), new LitE(num("8")))));
    Doc pre = oneEntryDoc("fx", "FxLitStr", body);
    Doc post;
    try {
      post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx());
    } catch (Throwable t) {
      check("fsa: lit-case string arm stays", false, String.valueOf(t));
      return;
    }
    check("fsa: lit-case string arm stays", post == pre, "fold-case rewrote a refused case");
  }

  /**
   * Negative: duplicated string arms all stay (fail closed); the
   * duplicate rule must not partially launder the refusal either.
   */
  private static void negativeDuplicateStringArmsPreserved() {
    Ident wild = lid("wild", 1);
    Ident n = lid("n", 0);
    byte[] hello = {0x48, 0x69};
    Expr rhs = new LitE(num("7"));
    CaseE body = new CaseE(new App(n, List.of()), lb(wild, List.of(Rep.INT)), primIntAlt(),
        List.of(new Alt("lit", null, str(hello), List.of(), rhs),
            new Alt("lit", null, str(hello), List.of(), new LitE(num("7"))),
            new Alt("default", null, null, List.of(), new LitE(num("7")))));
    Doc pre = oneEntryDoc("fx", "FxDupStr", body);
    Doc post;
    try {
      post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx());
    } catch (Throwable t) {
      check("fsa: duplicate string arms stay", false, String.valueOf(t));
      return;
    }
    Expr out = topBody(post, "entry");
    boolean kept = out instanceof CaseE c && c.alts().size() == 3;
    check("fsa: duplicate string arms stay", post == pre && kept, String.valueOf(out));
  }
}
