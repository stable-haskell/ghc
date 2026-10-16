// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.ThreadId;
import java.lang.classfile.ClassFile;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code threadobserve} family emit/admission check: frozen {@code
 * listThreads#} Spec shape, the inline refusal battery, the committed
 * fixtures, live registration pins, and emitter call-shape pins.
 *
 * <p>Modes: {@code family} (default) pins the production {@link
 * ThreadObserveFamily} emitter through test-local shapes plus a standalone
 * hidden-class execution (green before coordinator registration); {@code
 * registered} proves live {@code Primops.spec} shape, direct admission (good
 * shape admits, malformed shapes refuse), and {@code Main.compile} emission
 * (fails before registration with {@code unsupported primop}, which is the
 * failing-first red).
 *
 * <p>Fixtures resolve under {@code repoRoot}, first in this slice's
 * allowlisted home ({@code tests/primops/fixtures/threadobserve/jstg/}),
 * then in the compiler tree (where the coordinator may relocate them at
 * integration).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.compiler.ThreadObserveEmitCheck [family|registered] [repoRoot]}
 * (fixtures resolve under {@code repoRoot}, default the working directory).
 */
public final class ThreadObserveEmitCheck {
  private ThreadObserveEmitCheck() {}

  private static int checks;
  private static Path repoRoot = Path.of(".");

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkRefused(String name, String op, String refusal, String diagnostic) {
    check(name, refusal != null && refusal.contains(op) && refusal.contains(diagnostic));
  }

  private static final String OP = "listThreads#";

  /** Frozen Spec shape: arity, results, argument reps, result reps. */
  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  private static final Shape SHAPE = new Shape(1, 2,
      List.of(Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED));

  private static Primops.Spec localSpec() {
    Primops.Emitter emitter = new ThreadObserveFamily().emitters().get(OP);
    if (emitter == null) {
      throw new AssertionError("missing emitter " + OP);
    }
    return new Primops.Spec(SHAPE.arity(), SHAPE.results(), SHAPE.args(), SHAPE.res(), emitter);
  }

  private static void specShapes() {
    Primops.Spec s = localSpec();
    check("shape-arity", s.arity() == 1 && s.results() == 2);
    check("shape-slots", s.argSlots() == 0 && s.resultSlots() == 1);
    check("shape-reps", s.argReps().equals(List.of(Rep.VOID))
        && s.resultReps().equals(List.of(Rep.VOID, Rep.UNLIFTED)));
    check("shape-lanes", !s.resultIsRef(0) && s.resultIsRef(1));
    check("family-id", new ThreadObserveFamily().id().equals("threadobserve"));
    check("family-emitters",
        new ThreadObserveFamily().emitters().keySet().equals(Set.of(OP)));
    check("family-sets-empty", new ThreadObserveFamily().handlers().isEmpty()
        && new ThreadObserveFamily().codegenOwned().isEmpty()
        && new ThreadObserveFamily().controlEffects().isEmpty());
  }

  private static String admit(List<Rep> argReps, List<Rep> docResults) {
    Ident top = new Ident("top", "binding", "u", "M", "v", "f", null, -1);
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Rep rep = argReps.get(i);
      Ident id = new Ident("p" + i, "binding", null, null, "v", "x" + i, null, i);
      // State# actuals carry empty reps (the zero-width JSTG encoding).
      params.add(new Binder(id, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(id));
    }
    if (params.isEmpty()) {
      // A closure with no arguments refuses before the primop shape is
      // reached; keep one dummy parameter so the battery always exercises
      // the primop path itself (the MinMax single-parameter precedent).
      Ident dummy = new Ident("dummy", "binding", null, null, "v", "xd", null, 99);
      params.add(new Binder(dummy, List.of(Rep.INT), false));
    }
    OpE body = new OpE(new Op("primop", OP, null, null, null, null, null),
        args, docResults, null);
    // Synthetic function binder is LIFTED (like every real closure); closure
    // typeReps stay the requested results verbatim, including empty, so each
    // negative's intended primop diagnostic discriminates.
    Bind bind = new Bind(new Binder(top, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind).refusal();
  }

  private static List<Rep> docResults() {
    List<Rep> out = new ArrayList<>();
    for (Rep r : SHAPE.res()) {
      if (!r.isVoid()) {
        out.add(r);
      }
    }
    return out;
  }

  private static void refusalBattery() {
    List<Rep> docRes = docResults();
    checkRefused("listthreads-zero-args", OP, admit(List.of(), docRes), "arity");
    List<Rep> surplus = new ArrayList<>(SHAPE.args());
    surplus.add(Rep.INT);
    checkRefused("listthreads-surplus-args", OP, admit(surplus, docRes), "arity");
    List<Rep> noState = new ArrayList<>(SHAPE.args());
    noState.remove(noState.size() - 1);
    checkRefused("listthreads-missing-state", OP, admit(noState, docRes), "arity");
    List<Rep> shortRes = new ArrayList<>(docRes);
    shortRes.remove(shortRes.size() - 1);
    checkRefused("listthreads-short-results", OP, admit(SHAPE.args(), shortRes), "results");
    List<Rep> longRes = new ArrayList<>(docRes);
    longRes.add(Rep.INT);
    checkRefused("listthreads-long-results", OP, admit(SHAPE.args(), longRes), "results");
    List<Rep> wrongRes = new ArrayList<>(docRes);
    wrongRes.set(0, Rep.INT);
    checkRefused("listthreads-wrong-result-lane", OP, admit(SHAPE.args(), wrongRes), "expects");
  }

  private static Path fixture(String name) {
    Path[] candidates = {
      repoRoot.resolve("tests/primops/fixtures/threadobserve/jstg/" + name),
      repoRoot.resolve("jvm/compiler/test/ghcjvm/compiler/fixtures/threadobserve/" + name),
      repoRoot.resolve("test/ghcjvm/compiler/fixtures/threadobserve/" + name),
    };
    for (Path candidate : candidates) {
      if (Files.isRegularFile(candidate)) {
        return candidate;
      }
    }
    return null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture-present-" + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  /** Registration-independent structural pins over the committed fixtures. */
  private static void fixtureStructure() throws Exception {
    Doc pos = readFixture("LPositive.jstg.json");
    check("positive-single-bind-group", pos.bindings().size() == 1);
    BindGroup group = (BindGroup) pos.bindings().get(0);
    check("positive-single-bind", group.binds().size() == 1);
    Bind bind = group.binds().get(0);
    Closure closure = (Closure) bind.rhs();
    OpE op = (OpE) closure.body();
    check("positive-op", op.op().name().equals(OP));
    check("positive-doc-results", op.resultReps().equals(List.of(Rep.UNLIFTED)));
    check("positive-type-reps", closure.typeReps().equals(List.of(Rep.UNLIFTED)));
    check("positive-state-param", closure.args().size() == 1
        && closure.args().get(0).reps().isEmpty());
    for (String name : List.of("LRefuseArity.jstg.json", "LRefuseArity2.jstg.json",
        "LRefuseResult.jstg.json")) {
      Doc doc = readFixture(name);
      check(name + "-single-bind-group", doc.bindings().size() == 1);
      BindGroup g = (BindGroup) doc.bindings().get(0);
      OpE refused = (OpE) ((Closure) g.binds().get(0).rhs()).body();
      check(name + "-op", refused.op().name().equals(OP));
    }
  }

  private static long countInvokes(byte[] bytes, String owner, String method) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals(owner)
            && invoke.method().name().stringValue().equals(method))
        .count();
  }

  /**
   * Standalone emitter execution (AddrArith precedent): build a hidden class
   * whose static method carries the running fiber in slot 1 and the single
   * result slot after the parameters, verify the bytes, pin the call shape,
   * then execute against a live scheduler.
   */
  private static void emitterExec() throws Throwable {
    Primops.Emitter emitter = new ThreadObserveFamily().emitters().get(OP);
    check("emitter-present", emitter != null);
    ClassDesc cdFiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc cdHsArray = ClassDesc.of("ghcjvm.rts.HsArray");
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.ThreadObserveListThreadsProbe"),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(cdHsArray,
                java.lang.constant.ConstantDescs.CD_Object, cdFiber),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[0], new int[] {2});
              cb.aload(2);
              cb.areturn();
            }));
    check("emitter-verify", ClassFile.of().verify(bytes).isEmpty());
    check("emitter-call-shape",
        countInvokes(bytes, "ghcjvm/rts/ThreadObserveOps", "listThreads") == 1);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    var handle = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(HsArray.class, Object.class, Fiber.class));
    Scheduler s = new Scheduler(2);
    Fiber a = s.newFiber(0);
    Fiber b = s.newFiber(1);
    HsArray got = (HsArray) handle.invoke((Object) null, a);
    check("emitter-exec-length", got.length() == 2);
    check("emitter-exec-canonical",
        got.read(0) == ThreadId.forFiber(a) && got.read(1) == ThreadId.forFiber(b));
    check("emitter-exec-frozen", got.isFrozen());
    HsArray again = (HsArray) handle.invoke((Object) null, b);
    check("emitter-exec-fresh", again != got && again.length() == 2
        && again.read(0) == got.read(0) && again.read(1) == got.read(1));
  }

  private static void familyMode() throws Throwable {
    specShapes();
    fixtureStructure();
    emitterExec();
    System.out.println("threadobserve-emit-checks " + checks);
  }

  private static void registeredFixtures() throws Exception {
    Doc pos = readFixture("LPositive.jstg.json");
    int binds = 0;
    for (Item item : pos.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MListThreads", pos)).admitBind(pos, bind).refusal();
        check("positive-admits-" + bind.binder().id().name(), refusal == null);
        binds++;
      }
    }
    check("positive-covers-op", binds == 1);
    int files = 0;
    for (String name : List.of("LRefuseArity.jstg.json", "LRefuseArity2.jstg.json",
        "LRefuseResult.jstg.json")) {
      Doc doc = readFixture(name);
      for (Item item : doc.bindings()) {
        BindGroup group = (BindGroup) item;
        for (Bind bind : group.binds()) {
          String refusal =
              new Admission(Map.of("MListThreads", doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          String diagnostic = name.contains("Result") ? "expects" : "arity";
          checkRefused("fixture-" + name + "-" + op, op, refusal, diagnostic);
          files++;
        }
      }
    }
    check("three-refusal-fixtures-consumed", files == 3);
  }

  private static void registeredEmission() throws Exception {
    Path path = fixture("LPositive.jstg.json");
    check("emission-fixture-present", path != null);
    Map<String, byte[]> classes = Main.compile(List.of(path));
    long n = 0;
    for (Map.Entry<String, byte[]> entry : classes.entrySet()) {
      if (entry.getKey().endsWith(".class")) {
        n += countInvokes(entry.getValue(), "ghcjvm/rts/ThreadObserveOps", "listThreads");
      }
    }
    check("emission-listthreads-once", n == 1);
  }

  private static void registeredMode() throws Exception {
    check("registered-supported", Primops.supported(OP));
    Primops.Spec s = Primops.spec(OP);
    Primops.Spec local = localSpec();
    check("registered-shape", s.arity() == local.arity()
        && s.results() == local.results()
        && s.argReps().equals(local.argReps())
        && s.resultReps().equals(local.resultReps()));
    refusalBattery();
    registeredFixtures();
    registeredEmission();
    System.out.println("threadobserve-registered " + checks);
  }

  public static void main(String[] args) throws Throwable {
    String mode = args.length == 0 ? "family" : args[0];
    if (args.length == 2) {
      repoRoot = Path.of(args[1]);
    } else if (args.length > 2) {
      throw new IllegalArgumentException("usage: ThreadObserveEmitCheck [family|registered] [repoRoot]");
    }
    if (mode.equals("family")) {
      familyMode();
    } else if (mode.equals("registered")) {
      registeredMode();
    } else {
      throw new IllegalArgumentException("unknown mode " + mode);
    }
  }
}
