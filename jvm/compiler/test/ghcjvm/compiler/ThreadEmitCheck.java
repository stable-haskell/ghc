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
import java.lang.classfile.ClassFile;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code thread} family emit/admission check (Goal 0024 fork slice):
 * frozen {@code myThreadId#}/{@code threadStatus#}/{@code labelThread#}/
 * {@code threadLabel#}/{@code isCurrentThreadBound#} Spec shapes, the
 * inline refusal battery, the committed fixtures, live registration pins,
 * and emitter call-shape pins over the compiled positive fixture.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.compiler.ThreadEmitCheck} from the repository root (fixtures
 * resolve relative to it).
 */
public final class ThreadEmitCheck {
  private ThreadEmitCheck() {}

  private static int checks;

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

  private static final Set<String> NAMES = Set.of("myThreadId#", "threadStatus#", "killThread#",
      "labelThread#", "threadLabel#", "isCurrentThreadBound#");

  /** Frozen Spec shapes: arity, results, argument reps, result reps. */
  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  private static final Map<String, Shape> SHAPES = Map.ofEntries(
      Map.entry("myThreadId#", new Shape(1, 2,
          List.of(Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED))),
      Map.entry("threadStatus#", new Shape(2, 4,
          List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.INT, Rep.INT))),
      Map.entry("killThread#", new Shape(3, 1,
          List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID))),
      Map.entry("labelThread#", new Shape(3, 1,
          List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID))),
      Map.entry("threadLabel#", new Shape(2, 3,
          List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.UNLIFTED))),
      Map.entry("isCurrentThreadBound#", new Shape(1, 2,
          List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT))));

  private static Primops.Spec localSpec(String name) {
    Shape shape = SHAPES.get(name);
    if (shape == null) {
      throw new AssertionError("unknown op " + name);
    }
    Primops.Emitter emitter = new ThreadFamily().emitters().get(name);
    if (emitter == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return new Primops.Spec(shape.arity(), shape.results(), shape.args(), shape.res(), emitter);
  }

  private static void specShapes() {
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = localSpec(name);
      Shape shape = SHAPES.get(name);
      int argSlots = 0;
      for (Rep r : shape.args()) {
        if (!r.isVoid()) {
          argSlots++;
        }
      }
      int resultSlots = 0;
      for (Rep r : shape.res()) {
        if (!r.isVoid()) {
          resultSlots++;
        }
      }
      check("shape-" + name, s.arity() == shape.arity() && s.results() == shape.results()
          && s.argSlots() == argSlots && s.resultSlots() == resultSlots);
    }
    check("family-id", new ThreadFamily().id().equals("thread"));
    check("family-sets-owned", new ThreadFamily().handlers().keySet().equals(Set.of("killThread#"))
        && new ThreadFamily().codegenOwned().equals(Set.of("killThread#"))
        && new ThreadFamily().controlEffects().equals(Set.of("killThread#")));
  }

  private static String admit(String op, List<Rep> argReps, List<Rep> docResults) {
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
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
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

  private static List<Rep> docResults(String op) {
    List<Rep> out = new ArrayList<>();
    for (Rep r : SHAPES.get(op).res()) {
      if (!r.isVoid()) {
        out.add(r);
      }
    }
    return out;
  }

  private static void refusalBattery(String op) {
    Shape shape = SHAPES.get(op);
    List<Rep> docRes = docResults(op);
    String tag = op.replace("#", "");
    checkRefused(tag + "-zero-args", op, admit(op, List.of(), docRes), "arity");
    List<Rep> surplus = new ArrayList<>(shape.args());
    surplus.add(Rep.INT);
    checkRefused(tag + "-surplus-args", op, admit(op, surplus, docRes), "arity");
    if (shape.args().contains(Rep.VOID)) {
      List<Rep> noState = new ArrayList<>(shape.args());
      noState.remove(noState.size() - 1);
      checkRefused(tag + "-missing-state", op, admit(op, noState, docRes), "arity");
    }
    if (!docRes.isEmpty()) {
      List<Rep> shortRes = new ArrayList<>(docRes);
      shortRes.remove(shortRes.size() - 1);
      checkRefused(tag + "-short-results", op, admit(op, shape.args(), shortRes), "results");
    }
    List<Rep> longRes = new ArrayList<>(docRes);
    longRes.add(Rep.INT);
    checkRefused(tag + "-long-results", op, admit(op, shape.args(), longRes), "results");
    if (!docRes.isEmpty()) {
      List<Rep> wrongRes = new ArrayList<>(docRes);
      wrongRes.set(0, docRes.get(0) == Rep.INT ? Rep.UNLIFTED : Rep.INT);
      checkRefused(tag + "-wrong-result-lane", op, admit(op, shape.args(), wrongRes), "expects");
    }
  }

  private static Path fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/thread/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/thread/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture-present-" + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  private static void fixtures() throws Exception {
    Doc pos = readFixture("TPositive.jstg.json");
    Map<String, Shape> seen = new HashMap<>();
    for (Item item : pos.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MThread", pos)).admitBind(pos, bind).refusal();
        check("positive-admits-" + bind.binder().id().name(), refusal == null);
        OpE op = (OpE) ((Closure) bind.rhs()).body();
        seen.put(op.op().name(), SHAPES.get(op.op().name()));
      }
    }
    check("positive-covers-both-ops",
        seen.keySet().equals(Set.of("myThreadId#", "threadStatus#")));
    Doc kpos = readFixture("KillThreadPositive.jstg.json");
    for (Item item : kpos.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MThreadKill", kpos)).admitBind(kpos, bind).refusal();
        check("kill-positive-admits-" + bind.binder().id().name(), refusal == null);
        OpE op = (OpE) ((Closure) bind.rhs()).body();
        seen.put(op.op().name(), SHAPES.get(op.op().name()));
      }
    }
    check("positive-covers-killthread", seen.containsKey("killThread#"));
    Doc lpos = readFixture("LabelPositive.jstg.json");
    for (Item item : lpos.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MThreadLabel", lpos)).admitBind(lpos, bind).refusal();
        check("label-positive-admits-" + bind.binder().id().name(), refusal == null);
        OpE op = (OpE) ((Closure) bind.rhs()).body();
        seen.put(op.op().name(), SHAPES.get(op.op().name()));
      }
    }
    check("positive-covers-label-ops",
        seen.keySet().containsAll(
            Set.of("labelThread#", "threadLabel#", "isCurrentThreadBound#")));
    int files = 0;
    for (String name : List.of("TRefuseArity.jstg.json", "TRefuseArity2.jstg.json",
        "TRefuseResult.jstg.json", "KillThreadRefuseArity.jstg.json",
        "KillThreadRefuseResult.jstg.json", "LabelRefuseArity.jstg.json",
        "LabelRefuseArity2.jstg.json", "LabelRefuseResult.jstg.json")) {
      Doc doc = readFixture(name);
      check(name + "-single-bind-group", doc.bindings().size() == 1);
      for (Item item : doc.bindings()) {
        BindGroup group = (BindGroup) item;
        for (Bind bind : group.binds()) {
          String refusal =
              new Admission(Map.of("MThread", doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          // "expect" covers both result-shape diagnostics ("expects" lane
          // mismatch and "expected N non-void" count mismatch).
          String diagnostic = name.contains("Result") ? "expect" : "arity";
          checkRefused("fixture-" + name + "-" + op, op, refusal, diagnostic);
          files++;
        }
      }
    }
    check("eight-refusal-fixtures-consumed", files == 8);
  }

  private static long countInvokes(Map<String, byte[]> classes, String owner, String method) {
    long n = 0;
    for (Map.Entry<String, byte[]> entry : classes.entrySet()) {
      if (!entry.getKey().endsWith(".class")) {
        continue;
      }
      n += ClassFile.of().parse(entry.getValue()).methods().stream()
          .flatMap(m -> m.code().stream())
          .flatMap(code -> code.elementStream())
          .filter(e -> e instanceof InvokeInstruction invoke
              && invoke.method().owner().asInternalName().equals(owner)
              && invoke.method().name().stringValue().equals(method))
          .count();
    }
    return n;
  }

  private static void emission() throws Exception {
    Path path = fixture("TPositive.jstg.json");
    check("emission-fixture-present", path != null);
    Map<String, byte[]> classes = Main.compile(List.of(path));
    check("emission-forFiber-once",
        countInvokes(classes, "ghcjvm/rts/ThreadId", "forFiber") == 1);
    check("emission-status-once",
        countInvokes(classes, "ghcjvm/rts/ThreadOps", "status") == 1);
    Map<String, byte[]> kill = Main.compile(List.of(fixture("KillThreadPositive.jstg.json")));
    check("emission-kill-once",
        countInvokes(kill, "ghcjvm/rts/KillThreadOps", "killThread") == 1);
    check("emission-clear-twice",
        countInvokes(kill, "ghcjvm/rts/Fiber", "clearResultBank") == 2);
    Map<String, byte[]> label = Main.compile(List.of(fixture("LabelPositive.jstg.json")));
    check("emission-setLabel-once",
        countInvokes(label, "ghcjvm/rts/ThreadLabelOps", "setLabel") == 1);
    check("emission-label-once",
        countInvokes(label, "ghcjvm/rts/ThreadLabelOps", "label") == 1);
    check("emission-isBound-once",
        countInvokes(label, "ghcjvm/rts/ThreadLabelOps", "isCurrentThreadBound") == 1);
  }

  private static void registered() {
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = Primops.spec(name);
      Primops.Spec local = localSpec(name);
      check("registered-" + name, s.arity() == local.arity()
          && s.results() == local.results()
          && s.argReps().equals(local.argReps())
          && s.resultReps().equals(local.resultReps()));
    }
  }

  private static void run() throws Exception {
    specShapes();
    for (String op : NAMES.stream().sorted().toList()) {
      refusalBattery(op);
    }
    fixtures();
    registered();
    emission();
    System.out.println("thread-emit-checks " + checks);
  }

  public static void main(String[] args) throws Exception {
    run();
  }
}
