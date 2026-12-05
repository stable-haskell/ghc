// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/** Emitters for the 16-bit OffAddr operations and their byte-offset aliases. */
public final class OffAddr16Family implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ = MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE = MethodTypeDesc.of(CD_void, CD_long, CD_long);

  /**
   * B3 cold arity-refusal builder shared by all offaddr16 lanes (see Note
   * [B3 Mem Families Perf] in {@code OffAddrFamily}). The {@code checked}
   * guard keeps only the length tests plus the throw on the hot path; the
   * message concat and the {@code IllegalArgumentException} construction
   * live here so every hot entry stays well under the 325 B C2 inline
   * budget. Previously a short slot array surfaced as the JVM's own
   * bounds refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddr16 " + op + " emitter physical slot arity: saw ("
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

  /** Shared 16-bit element/byte-offset load: one helper plus the lane mask. */
  private static Primops.Emitter read16(String helper, boolean unsigned) {
    return checked("read16:" + helper + (unsigned ? ":u" : ":s"), 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, helper, MT_READ);
      if (unsigned) {
        cb.ldc(0xffffL);
        cb.land();
      }
      cb.lstore(r[0]);
    });
  }

  /** Shared 16-bit element/byte-offset store (narrowed {@code i2s}/{@code i2l}). */
  private static Primops.Emitter write16(String helper) {
    return checked("write16:" + helper, 3, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.l2i();
      cb.i2s();
      cb.i2l();
      cb.invokevirtual(CD_ADDR, helper, MT_WRITE);
    });
  }

  // B3 fused twins (see Note [B3 Mem Families Perf] in {@code
  // OffAddrFamily}): the 12 rows below collapse to 6 shared checked
  // instances. Read/index twins (F-P1 same load) share one instance, as
  // do the two same-helper writes; emission is byte-identical to the
  // pre-slice per-row closures.
  private static final Primops.Emitter READ16_ELEM = read16("readInt16Off", false);
  private static final Primops.Emitter READ16U_ELEM = read16("readInt16Off", true);
  private static final Primops.Emitter WRITE16_ELEM = write16("writeInt16Off");
  private static final Primops.Emitter READ16_AT = read16("readInt16OffAt", false);
  private static final Primops.Emitter READ16U_AT = read16("readInt16OffAt", true);
  private static final Primops.Emitter WRITE16_AT = write16("writeInt16OffAt");

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  @Override
  public String id() {
    return "offaddr16";
  }

  /**
   * B3 hoisted empty registries: the no-handler / no-owned / no-effect
   * answers are single shared instances, so repeated registry queries
   * allocate nothing per call.
   */
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_NAMES = Set.of();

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
    return NO_NAMES;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_NAMES;
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("readInt16OffAddr#", READ16_ELEM);
    out.put("readWord16OffAddr#", READ16U_ELEM);
    out.put("writeInt16OffAddr#", WRITE16_ELEM);
    out.put("writeWord16OffAddr#", WRITE16_ELEM);
    out.put("indexInt16OffAddr#", READ16_ELEM);
    out.put("indexWord16OffAddr#", READ16U_ELEM);

    out.put("readWord8OffAddrAsInt16#", READ16_AT);
    out.put("readWord8OffAddrAsWord16#", READ16U_AT);
    out.put("writeWord8OffAddrAsInt16#", WRITE16_AT);
    out.put("writeWord8OffAddrAsWord16#", WRITE16_AT);
    out.put("indexWord8OffAddrAsInt16#", READ16_AT);
    out.put("indexWord8OffAddrAsWord16#", READ16U_AT);
    return Map.copyOf(out);
  }
}
