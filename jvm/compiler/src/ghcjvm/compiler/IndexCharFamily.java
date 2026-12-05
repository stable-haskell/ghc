// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_char;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code indexchar} memory family: {@code indexCharOffAddr#} reads one
 * unsigned byte into the {@code Char#} word lane. The index is a byte offset
 * (Char width 1 in GHC's AccessOps); no State# argument or scaling applies.
 * Claims: {@code primops/families/indexchar.json}.
 *
 * <p>The existing {@link ghcjvm.rts.Addr#readCharOff(long)} runtime path owns
 * the target-defined static-literal bounds and virtual NUL terminator rule.
 * Pure and native addresses remain refused there. This family only lowers
 * the supplied reference and word slots; the integration owner registers
 * its Spec shape in Primops.
 *
 * <p>B3 misc slice (See Note [B3 Misc Families Perf] on {@link
 * PrimopFamilySpi}): the descriptors and the row table stay {@code static
 * final}; the registries are static instances (no per-call {@code
 * Map.of}/{@code Set.of}); the row loop binds the method and descriptor
 * to captured finals (no per-emission record dereference); and the arity
 * guard is the shared cold builder so the hot entry stays well under the
 * C2 {@code FreqInlineSize} (325 B) budget.
 */
public final class IndexCharFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ_CHAR = MethodTypeDesc.of(CD_char, CD_long);

  /**
   * B3 spec table: the index-char rows (today one) share the single
   * reference-plus-offset read shape; the JVM char result is already
   * unsigned and widens into the Char# word lane.
   */
  private record CharReadSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<CharReadSpec> CHAR_READ_SPECS = List.of(
      new CharReadSpec("indexCharOffAddr#", "readCharOff", MT_READ_CHAR));

  // B3 misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (CharReadSpec spec : CHAR_READ_SPECS) {
      // B3: bind the row facts to captured finals (no per-emission record
      // dereference); the arity guard is the shared SPI cold builder.
      String op = spec.op();
      String method = spec.method();
      MethodTypeDesc desc = spec.desc();
      out.put(op, PrimopFamilySpi.checked("indexchar", op, 2, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(a[1]);
        cb.invokevirtual(CD_ADDR, method, desc);
        // JVM char is already unsigned; widen into the Char# word lane.
        cb.i2l();
        cb.lstore(r[0]);
      }));
    }
    return Map.copyOf(out);
  }

  @Override
  public String id() {
    return "indexchar";
  }

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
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
