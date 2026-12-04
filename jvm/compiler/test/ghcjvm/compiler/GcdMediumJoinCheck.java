// SPDX-License-Identifier: Apache-2.0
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
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * {@code integerGcd} call-site medium join (branch-range P0): the GCD leg of
 * {@code emitIntegerCallSite} must bind its own medium/done join labels
 * instead of jumping to a sibling leg's join. Before the fix the leg emitted
 * {@code goto mediumBC} while {@code mediumBC} was bound only inside the
 * sibling compare/binary legs, so any saturated {@code integerGcd} call in a
 * document carrying IP/IN descriptors failed class construction with
 * {@code Detected branch target out of bytecode range} (live: {@code
 * GHC.Internal.Real} {@code b66(Fiber)} under {@code -O1}, via {@code gcd}).
 */
public final class GcdMediumJoinCheck {
  private GcdMediumJoinCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    gcdMediumJoin();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("gcd-medium-join-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> LIFTED2 = List.of(Rep.LIFTED, Rep.LIFTED);

  private static Ident integerFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static External integerExternal(String name, int arity, List<Rep> reps) {
    return new External(integerFun(name), arity, "function", "", reps, false);
  }

  private static Map<String, Constructor> integerCtors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident is = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    out.put(is.key(), new Constructor(is, null, 1, 1, List.of(Rep.INT), null));
    Ident ip = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IP");
    out.put(ip.key(), new Constructor(ip, null, 2, 1, List.of(Rep.UNLIFTED), null));
    Ident in = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IN");
    out.put(in.key(), new Constructor(in, null, 3, 1, List.of(Rep.UNLIFTED), null));
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    return out;
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void withBootstrapForce(ThrowingRunnable body) {
    String key = "ghcjvm.codegen.importBootstrapForce";
    String before = System.getProperty(key);
    System.setProperty(key, "true");
    try {
      body.run();
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Exception e) {
      throw new IllegalStateException(e);
    } finally {
      if (before == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, before);
      }
    }
  }

  @FunctionalInterface
  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static Doc integerGcdStub(Map<String, Constructor> ctors) {
    Constructor is = ctors.get(conIdent("ghc-internal",
        "GHC.Internal.Bignum.Integer", "IS").key());
    List<Bind> binds = new ArrayList<>();
    Ident a = lid("gcdB-a");
    Ident b = lid("gcdB-b");
    // Slow-path sentinel only: the medium path serves small operands, so
    // this import target never fires here -- it just satisfies the link.
    binds.add(fun(integerFun("integerGcd"),
        List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
        new ConE(is.id(), List.of(new LitArg(intLit("999"))),
            List.of(List.of(Rep.INT)))));
    return docOfUnit("ghc-internal", "GHC.Internal.Bignum.Integer",
        List.of(new BindGroup(false, binds)), ctors, Map.of());
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, Map<String, Doc> extraModules) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extraModules != null) {
      all.putAll(extraModules);
    }
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("gcd: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      try {
        java.nio.file.Files.write(java.nio.file.Path.of("/tmp/gcdt-fail.class"),
            c.bytes());
      } catch (Exception ignored) {
      }
      check("gcd: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static Fiber runWith(Info info, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    int refResults = 0;
    for (String rep : resultReps) {
      if (!rep.equals("int")) {
        refResults++;
      }
    }
    f.pushInfo(refResults == 0
        ? ghcjvm.rts.Stop.frame(1, 0)
        : ghcjvm.rts.Stop.frame(0, refResults));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " next=" + f.next + " depth=" + f.directDepth);
    }
    return f;
  }

  private static BigInteger toBig(Object c) {
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    throw new IllegalStateException("not a small Integer: " + c);
  }

  /**
   * The GCD leg must bind its own medium/done join: compile a saturated
   * {@code integerGcd} call in a document carrying IP/IN descriptors, verify
   * the class builds (the live failure refused it here), the medium helper
   * is wired, the loader accepts it, and the call evaluates exactly.
   */
  private static void gcdMediumJoin() {
    withBootstrapForce(() -> {
      try {
        Map<String, Constructor> ctors = integerCtors();
        Constructor is = ctors.get(conIdent("ghc-internal",
            "GHC.Internal.Bignum.Integer", "IS").key());
        Map<String, External> externals = new LinkedHashMap<>();
        externals.put(integerFun("integerGcd").key(),
            integerExternal("integerGcd", 2, LIFTED2));

        Ident a = lid("gcd-a");
        Ident b = lid("gcd-b");
        Ident r = lid("gcd-r");
        Ident w12 = lid("gcd-w12");
        Ident w8 = lid("gcd-w8");
        // Scrutinee position (mirrors the integer pipeline): the saturated
        // call is emitted in the case block, which is where the call-site
        // legs fire. Entering the bound result mirrors the pipeline's
        // innermost application.
        Expr gcdCall = new App(integerFun("integerGcd"),
            List.of(new VarArg(a), new VarArg(b)));
        Bind gcdBind = fun(gid("u", "GCDT", "gcd2"),
            List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
            new CaseE(gcdCall, localBinder(r, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(),
                    new App(r, List.of())))));
        // Boxes are built in the caller module so they carry the
        // caller's own IS identity, exactly like production call sites.
        Bind mk12 = fun(gid("u", "GCDT", "mk12"),
            List.of(voidBinder(w12)), LIFTED,
            new ConE(is.id(), List.of(new LitArg(intLit("12"))),
                List.of(List.of(Rep.INT))));
        Bind mk8 = fun(gid("u", "GCDT", "mk8"),
            List.of(voidBinder(w8)), LIFTED,
            new ConE(is.id(), List.of(new LitArg(intLit("8"))),
                List.of(List.of(Rep.INT))));
        Doc doc = docOfUnit("u", "GCDT",
            List.of(new BindGroup(false, List.of(gcdBind, mk12, mk8))),
            ctors, externals);

        Doc stub = integerGcdStub(integerCtors());

        Compiled c;
        Compiled cs;
        try {
          c = compileDoc(doc, Map.of(stub.module(), stub));
          cs = compileDoc(stub, Map.of(doc.module(), doc));
        } catch (Codegen.Failure f) {
          check("gcd: class builds (no branch-target-out-of-range)", false,
              String.valueOf(f));
          return;
        }
        check("gcd: class builds (no branch-target-out-of-range)", true, "");
        checkLoader(c, "gcd module");
        check("gcd: medium path wired via IntegerFastOps.evalGcdOrNull",
            hasInvoke(c.bytes(), "ghcjvm/rts/IntegerFastOps", "evalGcdOrNull"),
            "no evalGcdOrNull invoke");

        Map<String, byte[]> files = new LinkedHashMap<>();
        files.put(c.cg().className + ".class", c.bytes());
        files.put(c.cg().className + ".link.json", c.cg().manifest(c.order())
            .getBytes(java.nio.charset.StandardCharsets.UTF_8));
        files.put(cs.cg().className + ".class", cs.bytes());
        files.put(cs.cg().className + ".link.json", cs.cg().manifest(cs.order())
            .getBytes(java.nio.charset.StandardCharsets.UTF_8));
        Linker linker = new Linker(files);
        Info[] makers = linker.linkUnion("GCDT", "mk12", 1, List.of(), List.of("lifted"),
            "GCDT", "mk8", 1, List.of(), List.of("lifted"));
        Fiber f12 = runWith(makers[0], List.of("lifted"), new long[0], new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber f8 = runWith(makers[1], List.of("lifted"), new long[0], new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Info[] go = linker.linkUnion("GCDT", "gcd2", 2,
            List.of("lifted", "lifted"), List.of("lifted"),
            "GCDT", "mk12", 1, List.of(), List.of("lifted"));
        Fiber fg = runWith(go[0], List.of("lifted", "lifted"), new long[0],
            new Object[] {f12.r[0], f8.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        check("gcd: gcd(12, 8) is exact",
            toBig(fg.r[0]).equals(BigInteger.valueOf(4)), String.valueOf(fg.r[0]));
        check("gcd: call leaves no depth", fg.directDepth == 0,
            "depth=" + fg.directDepth);
      } catch (Throwable t) {
        check("gcd: medium join", false, String.valueOf(t));
      }
    });
  }
}
