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
 * The {@code etctrace} family (Goal 0024 Etc trace trio): {@code
 * traceEvent#}, {@code traceBinaryEvent#} and {@code traceMarker#}
 * (table 715-717, vendor {@code primops.txt.pp:4009-4034}).
 *
 * <p>Pinned shapes: {@code Addr# -> State# s -> State# s} for the string
 * pair, {@code Addr# -> Int# -> State# s -> State# s} for the binary
 * member; all three are {@code ReadWriteEffect} and {@code out_of_line}.
 * Each emitter is one out-of-line primcall to the {@link
 * ghcjvm.rts.TraceSink} RTS entry of the same shape ({@code traceEvent(Fiber,
 * Addr)}, {@code traceBinaryEvent(Fiber, Addr, long)}, {@code
 * traceMarker(Fiber, Addr)}), which returns void, so there is no value
 * to deliver. The fiber travels at local 1 by the block-method
 * convention (the {@code raise#} / {@code getMaskingState#} emitter
 * precedent); the {@code State#} positions are zero-width and take no
 * slots. The {@code checkcast} is the verifier-required narrowing from
 * the {@code Object} reference lane to the {@code Addr} carrier (the
 * {@code readWord8OffAddr#} precedent); it passes null through to the
 * RTS entry, which refuses it. Read-write ordering is the ordered
 * application itself (the {@code touch#} precedent); nothing parks,
 * nothing is control-effect, and nothing is codegen-owned. {@code
 * Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/etctrace.json}.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class EtcTraceFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "etctrace";
  }

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_TRACE_SINK = ClassDesc.of("ghcjvm.rts.TraceSink");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_EVENT =
      MethodTypeDesc.of(CD_void, EmitterSupport.CD_FIBER, CD_ADDR);
  private static final MethodTypeDesc MT_BINARY =
      MethodTypeDesc.of(CD_void, EmitterSupport.CD_FIBER, CD_ADDR, CD_long);

  /**
   * B3 cold arity-refusal builder shared by all three trace lanes (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "etctrace " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // traceEvent#: Addr# -> State# s -> State# s — the State# positions
    // are zero-width, so the slot arrays carry only the address
    // reference. One out-of-line primcall; the RTS entry returns void.
    out.put("traceEvent#", checked("traceEvent#", 1, 0, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_TRACE_SINK, "traceEvent", MT_EVENT);
    }));
    // traceBinaryEvent#: Addr# -> Int# -> State# s -> State# s — the
    // address reference plus the word-lane length. One out-of-line
    // primcall; the RTS entry returns void.
    out.put("traceBinaryEvent#", checked("traceBinaryEvent#", 2, 0, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokestatic(CD_TRACE_SINK, "traceBinaryEvent", MT_BINARY);
    }));
    // traceMarker#: Addr# -> State# s -> State# s — same shape as
    // traceEvent#, a different sink kind. One out-of-line primcall.
    out.put("traceMarker#", checked("traceMarker#", 1, 0, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_TRACE_SINK, "traceMarker", MT_EVENT);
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
