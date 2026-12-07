// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code stablename} family (HELLO-STABLENAME, Goal 0025 AC8):
 * {@code makeStableName#} names a heap object (IND-chasing in
 * {@link ghcjvm.rts.StableTable#mkName}) and {@code stableNameToInt#}
 * projects the unique live-entry id. Neither parks nor needs Codegen-owned
 * dispatch; both fit the ordinary Spec-lane ABI. {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/stablename.json}.
 *
 * <p>GHC shapes (pinned {@code primops.txt.pp}): {@code makeStableName#
 * :: a_levpoly -> State# RealWorld -> (# State# RealWorld, StableName#
 * a_levpoly #)} saturates at (2, 2) and {@code stableNameToInt# ::
 * StableName# a_levpoly -> Int#} at (1, 1). The state positions are
 * zero-width, so the physical emitter slots are (1, 1) and (1, 1),
 * guarded by {@link #checked}.
 *
 * <p>{@code eqStableName# :: StableName# a -> StableName# b -> Int#} is
 * intentionally NOT a family row: it is not a GenPrimOp (no Spec row is
 * valid for it). The boot archive pins it as a library binding in
 * {@code GHC.Internal.Prim.PtrEq} whose body is a
 * {@code reallyUnsafePtrEquality#} primop application, so its lowering
 * flows through that guarded path instead of this family.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared emitter per shape, cold builders via
 * {@code .concat(...)}.
 */
public final class StableNameFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "stablename";
  }

  /**
   * B3 shared registries: the empty handler/ownership/effect queries each
   * built a fresh immutable per call; one static each serves every call.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> NO_OWNED = Set.of();
  private static final Set<String> NO_FX = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return EMPTY_HANDLERS;
  }

  private static final ClassDesc CD_STABLE_TABLE = ClassDesc.of("ghcjvm.rts.StableTable");
  private static final MethodTypeDesc MT_MAKE =
      MethodTypeDesc.of(CD_Object, CD_Object);
  private static final MethodTypeDesc MT_TO_INT =
      MethodTypeDesc.of(CD_long, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /** Fail closed on malformed physical slots, mirroring sibling families. */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "stablename ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // makeStableName#: a -> State# -> (# State#, StableName# #)
    out.put("makeStableName#", checked("makeStableName#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_TABLE, "makeStableName", MT_MAKE);
      cb.astore(r[0]);
    }));

    // stableNameToInt#: StableName# -> Int#
    out.put("stableNameToInt#", checked("stableNameToInt#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_TABLE, "stableNameToInt", MT_TO_INT);
      cb.lstore(r[0]);
    }));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_FX;
  }
}
