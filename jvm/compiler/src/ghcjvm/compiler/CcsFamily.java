// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code ccs} family (PRIMOP-FAM-CCS, post-S2b): {@code getCurrentCCS#}
 * ({@code a -> State# s -> (# State# s, Addr# #)}, saturated shape (2, 2))
 * in the supported nonprofiling profile. Pinned semantics
 * (primops.txt.pp, {@code StgToCmm/Prim.hs}): without profiling the call
 * returns NULL; the dummy argument prevents floating and must not be
 * forced. The representative Spec argument is {@link Jstg.Rep#LIFTED} and
 * the position is rep-polymorphic ({@link Primops#argRepPoly}), so
 * admission accepts any non-void document lane; the emitter never reads
 * the argument slot, so no lane assumption and no ENTER can occur. The
 * lowering materializes {@link ghcjvm.rts.Addr#nullAddr()} (the pure zero
 * token) without running user code. No profiling stack is fabricated and
 * no profiling support is claimed. {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/ccs.json}.
 */
public final class CcsFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "ccs";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_NULLADDR = MethodTypeDesc.of(CD_ADDR);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // getCurrentCCS#: a -> State# -> (# State#, Addr#) — the State#
    // positions are zero-width, so the slot arrays carry the dummy
    // reference (never read: nonforcing by construction) and the Addr
    // result. Nonprofiling profile: always the null token.
    out.put("getCurrentCCS#", (cb, a, r) -> {
      cb.invokestatic(CD_ADDR, "nullAddr", MT_NULLADDR);
      cb.astore(r[0]);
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
