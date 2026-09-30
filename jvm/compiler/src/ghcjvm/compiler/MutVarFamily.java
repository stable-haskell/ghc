// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_void;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code mutvar} family (SPEC-GEN S2b, R2): MutVar plus pointer identity under {@code stg_call_arity}. Emitters moved from
 * {@code Primops}; {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/mutvar.json}.
 */
public final class MutVarFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "mutvar";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_MUTVAR = ClassDesc.of("ghcjvm.rts.MutVar");
  private static final MethodTypeDesc MT_MUTVAR_INIT =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_READ =
      MethodTypeDesc.of(CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_WRITE =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_CAX =
      MethodTypeDesc.of(CD_Object, CD_Object, CD_Object);
  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  private static final MethodTypeDesc O_O = MethodTypeDesc.of(CD_Object, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // newMutVar#: a → State# → (# State#, MutVar# #)
    out.put("newMutVar#", (cb, a, r) -> {
      cb.new_(CD_MUTVAR);
      cb.dup();
      cb.aload(a[0]);
      cb.invokespecial(CD_MUTVAR, "<init>", MT_MUTVAR_INIT);
      cb.astore(r[0]);
    });

    // readMutVar#: MutVar# → State# → (# State#, a #)
    out.put("readMutVar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_MUTVAR);
      cb.invokevirtual(CD_MUTVAR, "read", MT_MUTVAR_READ);
      cb.astore(r[0]);
    });

    // writeMutVar#: MutVar# → a → State# → State#
    out.put("writeMutVar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_MUTVAR);
      cb.aload(a[1]);
      cb.invokevirtual(CD_MUTVAR, "write", MT_MUTVAR_WRITE);
    });

    // casMutVar#: mv → old → new → State# → (# State#, Int#, a #)
    // GHC: 0# = swapped, 1# = no swap; result a is final cell value.
    // XS-OD-4: the success check resolves published link holders on both
    // sides first (the shared Thunk.derefLinkHolder helper), matching the
    // holder-transparent swap in MutVar.compareAndExchange.
    out.put("casMutVar#", (cb, a, r) -> {
      Label ok = cb.newLabel();
      Label done = cb.newLabel();
      cb.aload(a[0]);
      cb.checkcast(CD_MUTVAR);
      cb.aload(a[1]);
      cb.aload(a[2]);
      cb.invokevirtual(CD_MUTVAR, "compareAndExchange", MT_MUTVAR_CAX);
      // stack: prev
      cb.dup(); // prev, prev
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.aload(a[1]); // prev, deref(prev), expect
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.if_acmpeq(ok);
      // fail: flag=1, result=prev
      cb.lconst_1();
      cb.lstore(r[0]);
      cb.astore(r[1]);
      cb.goto_(done);
      cb.labelBinding(ok);
      // success: flag=0, result=update (final cell value)
      cb.pop(); // drop prev
      cb.lconst_0();
      cb.lstore(r[0]);
      cb.aload(a[2]);
      cb.astore(r[1]);
      cb.labelBinding(done);
    });

    // reallyUnsafePtrEquality#: a → b → Int#  (sameMutVar# desugars here).
    // XS-OD-3: both sides resolve published link holders first, so identity
    // through a linked constructor cycle matches native. Ordinary thunks
    // pass through untouched (derefLinkHolder never enters).
    out.put("reallyUnsafePtrEquality#", (cb, a, r) -> {
      Label yes = cb.newLabel();
      Label done = cb.newLabel();
      cb.aload(a[0]);
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.aload(a[1]);
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.if_acmpeq(yes);
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(yes);
      cb.lconst_1();
      cb.labelBinding(done);
      cb.lstore(r[0]);
    });
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }
}
