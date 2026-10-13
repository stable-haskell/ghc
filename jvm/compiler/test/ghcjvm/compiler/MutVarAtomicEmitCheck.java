// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Compiler-side checks for the W2-ATOMIC emitters ({@code atomicSwapMutVar#},
 * {@code atomicModifyMutVar2#}, {@code atomicModifyMutVar_#}): direct emitter
 * emit/verify/run over the reference lane, plus the Spec/admission gate. The
 * runtime install/evaluate behavior lives in {@code MutVarAtomicCheck}; this
 * class proves the emitted call shapes (descriptors, stores, lanes).
 *
 * <p>Swap's levpoly value travels as a raw {@code Object}: admission narrows
 * the generic poly acceptance to reference lanes ({@code atomicSwapShape}),
 * and the unlifted-carrier positive below pins it. The modify rows are
 * lifted-only per the vendor types.
 */
public final class MutVarAtomicEmitCheck {
  private MutVarAtomicEmitCheck() {}

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /** Emit a 1-result swap stub, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitSwap(Primops.Emitter emitter) throws Throwable {
    require(emitter != null, "missing family emitter: atomicSwapMutVar#");
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.MutVarSwapStub"),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(ConstantDescs.CD_Object,
                ConstantDescs.CD_Object, ConstantDescs.CD_Object),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[] {0, 1}, new int[] {2});
              cb.aload(2);
              cb.areturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: atomicSwapMutVar#");
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Object.class, Object.class, Object.class));
  }

  /** Emit a 2-result modify stub returning the stored pair, then verify and invoke it. */
  private static MethodHandle emitModify(String name, Primops.Emitter emitter) throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.MutVarModifyStub"),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;)[Ljava/lang/Object;"),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[] {0, 1}, new int[] {2, 3});
              cb.bipush(2);
              cb.anewarray(ConstantDescs.CD_Object);
              cb.dup();
              cb.iconst_0();
              cb.aload(2);
              cb.aastore();
              cb.dup();
              cb.iconst_1();
              cb.aload(3);
              cb.aastore();
              cb.areturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Object[].class, Object.class, Object.class));
  }

  private static void swapSuite() throws Throwable {
    MethodHandle op = emitSwap(new MutVarFamily().emitters().get("atomicSwapMutVar#"));
    // Round-trip identities over distinct objects.
    for (int i = 0; i < 8; i++) {
      Object old = new Object();
      Object next = new Object();
      MutVar mv = new MutVar(old);
      Object got = (Object) op.invokeExact((Object) mv, next);
      require(got == old, "swap old identity " + i);
      require(mv.read() == next, "swap cell update " + i);
    }
    // Unlifted carrier payload (levpoly positive at runtime): a MutVar# cell
    // swaps through an outer cell without entering anything.
    MutVar inner1 = new MutVar("one");
    MutVar inner2 = new MutVar("two");
    MutVar outer = new MutVar(inner1);
    Object swapped = (Object) op.invokeExact((Object) outer, (Object) inner2);
    require(swapped == inner1, "swap unlifted old identity");
    require(outer.read() == inner2, "swap unlifted cell update");
    require(((MutVar) outer.read()).read().equals("two"), "swap unlifted payload intact");
    // A thunk value is never forced by the exchange (entering it would run
    // the apply path and move it off UNEVALUATED).
    Thunk lazy = new Thunk(MutVar.AtomicApply.APP_INFO,
        new long[0], new Object[] {new Object(), new Object()});
    MutVar cell = new MutVar("seed");
    Object prev = (Object) op.invokeExact((Object) cell, (Object) lazy);
    require(prev.equals("seed"), "swap thunk old");
    require(cell.read() == lazy, "swap thunk installed");
    require(lazy.stateAcquire() == Thunk.UNEVALUATED, "swap forced the thunk");
    System.out.println("ok atomicSwapMutVar# verified emit/run");
  }

  private static void modifySuite(String name, boolean installsSelector) throws Throwable {
    MethodHandle op = emitModify(name, new MutVarFamily().emitters().get(name));
    for (int i = 0; i < 4; i++) {
      Object old = new Object();
      Object fn = new Object();
      MutVar mv = new MutVar(old);
      Object[] res = (Object[]) op.invokeExact((Object) mv, fn);
      require(res != null && res.length == 2, name + " result pair " + i);
      require(res[0] == old, name + " raw old identity " + i);
      require(res[1] instanceof Thunk z
          && z.info == MutVar.AtomicApply.APP_INFO
          && z.refs().length == 2
          && z.refs()[0] == fn
          && z.refs()[1] == old
          && z.stateAcquire() == Thunk.UNEVALUATED,
          name + " shared z shape " + i + ": " + res[1]);
      Object installed = mv.read();
      if (installsSelector) {
        require(installed instanceof Thunk y
            && y.info == MutVar.AtomicSelectEnter.SEL_INFO
            && y.refs().length == 1
            && y.refs()[0] == res[1]
            && y.stateAcquire() == Thunk.UNEVALUATED,
            name + " installed selector " + i + ": " + installed);
      } else {
        require(installed == res[1], name + " installs z itself " + i);
      }
    }
    System.out.println("ok " + name + " verified emit/run");
  }

  private static Admission.Verdict admit(
      String name, List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registered() {
    // Shapes.
    Primops.Spec swap = Primops.spec("atomicSwapMutVar#");
    require(swap.arity() == 3 && swap.results() == 2
        && swap.argReps().equals(List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID))
        && swap.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED)),
        "wrong swap shape");
    Primops.Spec mod2 = Primops.spec("atomicModifyMutVar2#");
    require(mod2.arity() == 3 && mod2.results() == 3
        && mod2.argReps().equals(List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID))
        && mod2.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED, Rep.LIFTED)),
        "wrong modify2 shape");
    Primops.Spec mod = Primops.spec("atomicModifyMutVar_#");
    require(mod.arity() == 3 && mod.results() == 3
        && mod.argReps().equals(List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID))
        && mod.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED, Rep.LIFTED)),
        "wrong modify_ shape");
    // Swap positives: lifted and unlifted carriers admit (poly + narrowing).
    require(admit("atomicSwapMutVar#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.LIFTED)).refusal() == null,
        "swap lifted positive refused");
    require(admit("atomicSwapMutVar#",
        List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.VOID), List.of(Rep.UNLIFTED)).refusal() == null,
        "swap unlifted positive refused");
    // Swap negatives: unboxed lanes refuse (narrowing), plus arity/count.
    require(admit("atomicSwapMutVar#",
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.LIFTED)).refusal() != null,
        "swap INT value admitted");
    require(admit("atomicSwapMutVar#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.INT)).refusal() != null,
        "swap INT result admitted");
    // Swap narrowing is exact boxed (LIFTED/UNLIFTED): ADDR is not BoxedRep.
    require(admit("atomicSwapMutVar#",
        List.of(Rep.UNLIFTED, Rep.ADDR, Rep.VOID), List.of(Rep.LIFTED)).refusal() != null,
        "swap ADDR value admitted");
    require(admit("atomicSwapMutVar#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.ADDR)).refusal() != null,
        "swap ADDR result admitted");
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.LIFTED), List.of(Rep.LIFTED, Rep.LIFTED)).refusal() != null,
        "modify2 short arity admitted");
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.LIFTED)).refusal() != null,
        "modify2 short results admitted");
    // Modify rows are lifted-only: unboxed/unlifted functions refuse.
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.WORD, Rep.VOID),
        List.of(Rep.LIFTED, Rep.LIFTED)).refusal() != null,
        "modify2 WORD function admitted");
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.LIFTED, Rep.LIFTED)).refusal() != null,
        "modify2 UNLIFTED function admitted");
    require(admit("atomicModifyMutVar_#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.LIFTED, Rep.LIFTED)).refusal() == null,
        "modify_ positive refused");
    // Modify results are source-lifted (a/c :: Type): non-LIFTED refuses.
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.INT, Rep.INT)).refusal() != null,
        "modify2 INT/INT results admitted");
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.LIFTED, Rep.INT)).refusal() != null,
        "modify2 LIFTED/INT results admitted");
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.INT, Rep.LIFTED)).refusal() != null,
        "modify2 INT/LIFTED results admitted");
    require(admit("atomicModifyMutVar2#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.UNLIFTED, Rep.LIFTED)).refusal() != null,
        "modify2 UNLIFTED/LIFTED results admitted");
    require(admit("atomicModifyMutVar_#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.INT, Rep.INT)).refusal() != null,
        "modify_ INT/INT results admitted");
    require(admit("atomicModifyMutVar_#",
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.ADDR, Rep.ADDR)).refusal() != null,
        "modify_ ADDR/ADDR results admitted");
    System.out.println("ok atomic Spec shapes and admission");
  }

  public static void main(String[] args) throws Throwable {
    swapSuite();
    modifySuite("atomicModifyMutVar2#", true);
    modifySuite("atomicModifyMutVar_#", false);
    registered();
    System.out.println("MutVarAtomicEmitCheck: PASS");
  }
}
