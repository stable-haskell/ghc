// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The empty-region compact family (Goal 0028): {@code compactNew#} ({@code Word# -> State#
 * RealWorld -> (# State# RealWorld, Compact# #)}), {@code compactResize#} ({@code Compact# ->
 * Word# -> State# RealWorld -> State# RealWorld}), and {@code compactSize#} ({@code Compact# ->
 * State# RealWorld -> (# State# RealWorld, Word# #)}).
 *
 * <p>Lane mapping: {@code Word#} rides the long lane, the {@code Compact#} carrier rides the
 * object lane (opaque {@code CompactRegion} carrier, never inspected by generated code), and
 * {@code State# RealWorld} is zero-width ({@code VOID}, erased from both slot arrays, so the
 * emitter sees only value lanes). Each emitter is one exact static call into {@link
 * ghcjvm.rts.CompactRegionOps}:
 * <ul>
 *   <li>{@code compactNew#}: {@code lload size; newRegion(J)Object; astore carrier}.</li>
 *   <li>{@code compactResize#}: {@code aload carrier; lload size; resize(Object;J)V} (no value
 *       to deliver; the result tuple is {@code State#} alone).</li>
 *   <li>{@code compactSize#}: {@code aload carrier; size(Object)J; lstore bytes}.</li>
 * </ul>
 *
 * <p>No handlers, no codegen-owned names, no control effects: {@code ReadWriteEffect} ordering
 * is a Spec/admission property, and Spec plus registration in {@code Primops} are
 * coordinator-owned (this class only supplies the emitter lambdas). The check's local Spec
 * mirrors the expected registration shape ({@code Compact#} on the {@code ADDR} object lane per
 * the {@code StablePtrFamily} opaque-carrier precedent) without registering anything.
 *
 * <p>The remaining eight compact primops stay refused and have no rows here: {@code
 * compactContains#}, {@code compactContainsAny#}, {@code compactGetFirstBlock#}, {@code
 * compactGetNextBlock#}, {@code compactAllocateBlock#}, {@code compactFixupPointers#}, {@code
 * compactAdd#}, {@code compactAddWithSharing#}.
 */
public final class CompactRegionFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "compactregion";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.CompactRegionOps");
  private static final MethodTypeDesc MT_NEW =
      MethodTypeDesc.of(CD_Object, CD_long);
  private static final MethodTypeDesc MT_RESIZE =
      MethodTypeDesc.of(CD_void, CD_Object, CD_long);
  private static final MethodTypeDesc MT_SIZE =
      MethodTypeDesc.of(CD_long, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("compactNew#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_OPS, "newRegion", MT_NEW);
      cb.astore(r[0]);
    });
    out.put("compactResize#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_OPS, "resize", MT_RESIZE);
    });
    out.put("compactSize#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_OPS, "size", MT_SIZE);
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
