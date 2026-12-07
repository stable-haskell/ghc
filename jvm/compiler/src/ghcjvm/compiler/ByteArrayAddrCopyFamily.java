// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code bytearrayaddrcopy} family (Goal 0024 W5, S3): ByteArray↔Addr
 * copies over the frozen S2/S3 copy-profile binding.
 *
 * <p>THREE rows (pinned {@code primops/vendor/primops.txt.pp}:2164-2198).
 * {@code copyByteArrayToAddr#} ({@code CopyByteArrayToAddrOp}) and {@code
 * copyMutableByteArrayToAddr#} ({@code CopyMutableByteArrayToAddrOp}):
 * {@code ByteArray#/MutableByteArray# s -> Int# -> Addr# -> Int# -> State#
 * s -> State# s}, Spec {@code (5,1,[UNLIFTED,INT,ADDR,INT,VOID],[VOID])};
 * both emitters invoke the shared frozen entry {@code
 * ghcjvm/rts/ByteArrayAddrCopyOps.toAddr} with JVM descriptor {@code
 * (Ljava/lang/Object;JLjava/lang/Object;J)V}. {@code copyAddrToByteArray#}
 * ({@code CopyAddrToByteArrayOp}): {@code Addr# -> MutableByteArray# s ->
 * Int# -> Int# -> State# s -> State# s}, Spec {@code
 * (5,1,[ADDR,UNLIFTED,INT,INT,VOID],[VOID])}; the emitter invokes {@code
 * ghcjvm/rts/ByteArrayAddrCopyOps.fromAddr} with JVM descriptor {@code
 * (Ljava/lang/Object;Ljava/lang/Object;JJ)V}. No poly; no control effect;
 * parks false. Sources snapshot under the Pin monitor; no unlocked
 * destination writes; native destinations; STATIC source incl NUL lawful;
 * PURE refused; closed/bounds refused; zero-len end-exact OK and past-end
 * refused; cross-owner lawful. Reference lanes pass as {@code Object}
 * locals with no {@code checkcast} (the {@code ByteArrayFamily} copy
 * precedent: the callee takes {@code Object}).
 *
 * <p>B3 intword slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 *
 * <p>Claims: {@code primops/families/bytearrayaddrcopy.json}. {@code
 * Primops} keeps the Spec shapes (coordinator wires at READY).
 */
public final class ByteArrayAddrCopyFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "bytearrayaddrcopy";
  }

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayAddrCopyOps");
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_TO_ADDR =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_long, CD_OBJECT, CD_long);
  private static final MethodTypeDesc MT_FROM_ADDR =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_OBJECT, CD_long, CD_long);

  /**
   * B3 cold arity-refusal builder shared by all three copy lanes (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message assembly ({@code
   * .concat} chains, never {@code +}: zero {@code invokedynamic}
   * string-concat in checked helpers) and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bytearrayaddrcopy ".concat(op).concat(" emitter physical slot arity: saw (")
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

  /**
   * Shared frozen {@code toAddr} entry: the immutable- and mutable-carrier
   * rows are byte-identical, so both names serve one checked instance. B3
   * twin sharing; the emitted call shape is unchanged.
   */
  private static final Primops.Emitter TO_ADDR = (cb, a, r) -> {
    cb.aload(a[0]);
    cb.lload(a[1]);
    cb.aload(a[2]);
    cb.lload(a[3]);
    cb.invokestatic(CD_OPS, "toAddr", MT_TO_ADDR);
  };

  /** One checked wrapper shared by both toAddr rows (keeps twin identity). */
  private static final Primops.Emitter TO_ADDR_CHECKED = checked("toAddr", 4, 0, TO_ADDR);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // copyByteArrayToAddr#: ByteArray# -> Int# -> Addr# -> Int# -> State# s -> State# s
    out.put("copyByteArrayToAddr#", TO_ADDR_CHECKED);
    // copyMutableByteArrayToAddr#: same shape, shared toAddr entry.
    out.put("copyMutableByteArrayToAddr#", TO_ADDR_CHECKED);
    // copyAddrToByteArray#: Addr# -> MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
    out.put("copyAddrToByteArray#", checked("copyAddrToByteArray#", 4, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.lload(a[2]);
      cb.lload(a[3]);
      cb.invokestatic(CD_OPS, "fromAddr", MT_FROM_ADDR);
    }));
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
