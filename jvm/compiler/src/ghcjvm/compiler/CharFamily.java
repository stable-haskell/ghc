// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;
import java.util.function.BiConsumer;

/**
 * The {@code char} family (SPEC-GEN S2b, R2): {@code Char#} comparisons
 * (unsigned order per StgToCmm/Prim.hs) plus {@code ord#}. Emitters moved
 * from {@code Primops}; {@code Primops} keeps the {@code Spec} shapes.
 * Claims: {@code primops/families/char.json}.
 */
public final class CharFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "char";
  }

  // B3 allocation hoist: see ArrayFamily.NO_HANDLERS (one static per empty
  // registry; the dispatch fill and S3 gates query these per instantiation).
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /*
   * Note [B3 Indexed Char Rows]
   *
   * <p>The six {@code Char#} relations differ only in the taken branch and
   * the signed/unsigned lane (equality is lane-free, so the signed shape
   * serves; order needs the unsigned lane per StgToCmm/Prim.hs), so one row
   * array drives all six registrations through the shared
   * {@link EmitterSupport#signedCompare}/{@link EmitterSupport#unsignedCompare}
   * shapes. The rows live in a plain array with an indexed loop: no
   * per-row call-site chain and no iterator allocation at class-init.
   * {@code ord#} stays a direct put (identity shape, not a relation).
   */
  private record CharRow(
      String name, boolean unsigned, BiConsumer<CodeBuilder, Label> branch) {}

  /** B3: row array (see Note [B3 Indexed Char Rows]). */
  private static final CharRow[] CHAR_ROWS = {
      new CharRow("eqChar#", false, CodeBuilder::ifeq),
      new CharRow("neChar#", false, CodeBuilder::ifne),
      new CharRow("ltChar#", true, CodeBuilder::iflt),
      new CharRow("leChar#", true, CodeBuilder::ifle),
      new CharRow("gtChar#", true, CodeBuilder::ifgt),
      new CharRow("geChar#", true, CodeBuilder::ifge)};

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>(16);
    out.put("ord#", EmitterSupport.unary(cb -> {}));
    for (int i = 0; i < CHAR_ROWS.length; i++) {
      CharRow row = CHAR_ROWS[i];
      out.put(
          row.name(),
          row.unsigned()
              ? EmitterSupport.unsignedCompare(row.branch())
              : EmitterSupport.signedCompare(row.branch()));
    }
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
