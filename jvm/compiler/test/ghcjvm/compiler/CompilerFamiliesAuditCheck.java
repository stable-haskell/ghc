// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Compiler-families audit check (lane compiler-families-audit): every
 * {@code *Family} codegen handler that indexes its argument list must refuse
 * a short or long argument list with {@link Codegen.Failure} (fail-closed)
 * instead of throwing a raw {@code IndexOutOfBoundsException}, and an
 * exact-arity call must sail past the arity gate into the next lane check
 * (valid shapes keep working).
 *
 * <p>Covered handlers and pinned arities (against live {@link Primops#spec}):
 * {@code takeMVar#}/{@code readMVar#} (2), {@code putMVar#} (3), {@code
 * killThread#} (3), {@code mkWeak#} (4), {@code mkWeakNoFinalizer#} (3),
 * {@code addCFinalizerToWeak#} (6), {@code deRefWeak#}/{@code finalizeWeak#}
 * (2), {@code whereFrom#} (3), {@code annotateStack#} (3), {@code catchSTM#}
 * (3), {@code catch#} (3), the three mask primops (2), {@code atomically#}
 * (2), {@code catchRetry#} (3), {@code dataToTagSmall#}/{@code
 * dataToTagLarge#} (1), {@code tagToEnum#} (1).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <rts>:<compiler>:<compiler-test> ghcjvm.compiler.CompilerFamiliesAuditCheck}.
 */
public final class CompilerFamiliesAuditCheck {
  private CompilerFamiliesAuditCheck() {}

  /** One audited handler: family, primop, pinned arity, next-gate witness. */
  private record Case(PrimopFamilySpi family, String op, int arity, String laneFragment) {}

  private static final List<Case> CASES = List.of(
      new Case(new MVarFamily(), "takeMVar#", 2, "MVar# reference local"),
      new Case(new MVarFamily(), "putMVar#", 3, "MVar# reference local"),
      new Case(new MVarFamily(), "readMVar#", 2, "MVar# reference local"),
      new Case(new ThreadFamily(), "killThread#", 3, "ThreadId# reference local"),
      new Case(new WeakFamily(), "mkWeak#", 4, "key"),
      new Case(new WeakFamily(), "mkWeakNoFinalizer#", 3, "key"),
      new Case(new WeakFamily(), "addCFinalizerToWeak#", 6, "function"),
      new Case(new WeakFamily(), "deRefWeak#", 2, "weak"),
      new Case(new WeakFamily(), "finalizeWeak#", 2, "weak"),
      new Case(new WhereFromFamily(), "whereFrom#", 3, "closure"),
      new Case(new AnnotateStackFamily(), "annotateStack#", 3, "reference-lane annotation"),
      new Case(new CatchStmFamily(), "catchSTM#", 3, "reference-lane action"),
      new Case(new ExceptionFamily(), "catch#", 3, "reference-lane io"),
      new Case(new ExceptionFamily(), "maskAsyncExceptions#", 2, "reference-lane action local"),
      new Case(new ExceptionFamily(), "maskUninterruptible#", 2, "reference-lane action local"),
      new Case(new ExceptionFamily(), "unmaskAsyncExceptions#", 2, "reference-lane action local"),
      new Case(new StmFamily(), "atomically#", 2, "reference-lane action local"),
      new Case(new StmFamily(), "catchRetry#", 3, "reference-lane left"),
      new Case(new TagFamily(), "dataToTagSmall#", 1, "reference-lane argument local"),
      new Case(new TagFamily(), "dataToTagLarge#", 1, "reference-lane argument local"),
      new Case(new TagToEnumFamily(), "tagToEnum#", 1, "non-lifted result"));

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompilerFamiliesAuditCheck: " + name);
    }
    checks++;
  }

  private static Ident ident(int i) {
    String name = "audit" + i;
    return new Ident(name, "value", null, null, "var", name, null, i);
  }

  private static OpE operation(String op, int argc, List<Rep> results) {
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argc; i++) {
      args.add(new VarArg(ident(i)));
    }
    return new OpE(new Op("primop", op, null, null, null, null, null), args, results, null);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("families-audit-test", name, List.of(), List.of(), Map.of(), Map.of(),
        Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  /** Method with every probe ident registered as a word-lane local. */
  private static Codegen.Method wordMethod(Codegen cg, int argc) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    for (int i = 0; i < argc; i++) {
      m.locals.put(ident(i).key(), new Codegen.Local(16 + i, false));
    }
    m.next = 64;
    return m;
  }

  private static void registries() {
    for (Case c : CASES) {
      Handler handler = c.family().handlers().get(c.op());
      check(c.op() + " handler registered", handler != null);
      check(c.op() + " codegen-owned", c.family().codegenOwned().contains(c.op()));
      Primops.Spec spec = Primops.specOrNull(c.op());
      check(c.op() + " spec registered", spec != null);
      check(c.op() + " spec arity " + c.arity(), spec.arity() == c.arity());
      Primops.Emitter emitter = c.family().emitters().get(c.op());
      if (emitter != null) {
        try {
          emitter.emit(null, new int[0], new int[0]);
          throw new AssertionError("plain " + c.op() + " emitter admitted");
        } catch (IllegalStateException expected) {
          check(c.op() + " plain emitter refuses",
              expected.getMessage() != null && expected.getMessage().contains("Codegen"));
        }
      } else {
        checks++;
      }
    }
  }

  private static void arityRefusals() throws Exception {
    Codegen cg = codegen("Arity");
    CodegenCtx ctx = context(cg);
    for (Case c : CASES) {
      Handler handler = c.family().handlers().get(c.op());
      List<Integer> bad = new ArrayList<>(List.of(0, c.arity() + 1, c.arity() + 2));
      if (c.arity() >= 2) {
        bad.add(c.arity() - 1);
      }
      for (int argc : bad) {
        Codegen.Method m = wordMethod(cg, argc);
        try {
          handler.lower(operation(c.op(), argc, List.of()), new Codegen.Tail(), m, ctx);
          throw new AssertionError(c.op() + " admitted arity " + argc);
        } catch (Codegen.Failure expected) {
          check(c.op() + " refuses arity " + argc,
              expected.getMessage() != null && expected.getMessage().contains("argument"));
        }
      }
    }
  }

  private static void gatePassThrough() throws Exception {
    Codegen cg = codegen("PassThrough");
    CodegenCtx ctx = context(cg);
    for (Case c : CASES) {
      Handler handler = c.family().handlers().get(c.op());
      Codegen.Method m = wordMethod(cg, c.arity());
      List<Rep> results =
          c.op().equals("tagToEnum#") ? List.of(Rep.INT) : List.of();
      try {
        handler.lower(operation(c.op(), c.arity(), results), new Codegen.Tail(), m, ctx);
        throw new AssertionError(c.op() + " admitted all-word lanes");
      } catch (Codegen.Failure expected) {
        // The exact-arity call must sail past the arity gate into the next
        // lane check: the lane witness (never the arity wording) proves it.
        // An over-strict gate would throw the arity message here instead,
        // which never contains the lane fragment.
        String message = expected.getMessage() == null ? "" : expected.getMessage();
        check(c.op() + " reaches lane gate", message.contains(c.laneFragment()));
      }
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CompilerFamiliesAuditCheck");
    }
    registries();
    arityRefusals();
    gatePassThrough();
    System.out.println("families-audit-checks " + checks);
  }
}
