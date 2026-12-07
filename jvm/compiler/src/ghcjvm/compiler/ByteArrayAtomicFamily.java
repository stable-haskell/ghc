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
 * Sequentially consistent word/32/64 ByteArray atomics. Each emitter is a
 * single direct {@code invokestatic} into the {@code ByteArrayOps} lane with
 * no boxing and no heap allocation per call.
 * See Note [Atomic seqlock fast lane] in {@code ghcjvm.rts.ByteArray}.
 *
 * <p>B3 intword slice: the load/store descriptors and the cas/fetch method
 * tables below are {@code static final} (zero per-emit descriptor or
 * collection allocation); the registries are static instances; and the
 * physical-slot arity refusal is a shared cold builder so every hot entry
 * stays well under the C2 {@code FreqInlineSize} (325 B) budget.
 */
public final class ByteArrayAtomicFamily implements PrimopFamilySpi {
  private static final ClassDesc OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final MethodTypeDesc OJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long);
  private static final MethodTypeDesc OJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long);
  private static final MethodTypeDesc OJJJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long);
  private static final MethodTypeDesc OJJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long);

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /** B3 atomic row tables: {primop, ByteArrayOps entry} per lane shape. */
  private static final String[][] CAS_ROWS = {
    {"casIntArray#", "casWord"},
    {"casInt32Array#", "casInt32"},
    {"casInt64Array#", "casInt64"},
  };

  /** B3 atomic row tables: {primop, ByteArrayOps entry} fetch lanes. */
  private static final String[][] FETCH_ROWS = {
    {"fetchAddIntArray#", "fetchAddWord"},
    {"fetchSubIntArray#", "fetchSubWord"},
    {"fetchAndIntArray#", "fetchAndWord"},
    {"fetchOrIntArray#", "fetchOrWord"},
    {"fetchXorIntArray#", "fetchXorWord"},
  };

  /**
   * B3 cold arity-refusal builder shared by all atomic lanes (no per-name
   * duplication). The {@code checked} guard keeps only the length tests
   * plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bytearrayatomic ".concat(op).concat(" emitter physical slot arity: saw (")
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

  private static final Map<String, Primops.Emitter> EMITTERS = makeEmitters();

  private static Map<String, Primops.Emitter> makeEmitters() {
    Map<String, Primops.Emitter> e = new LinkedHashMap<>();
    e.put("atomicReadIntArray#", checked("atomicReadIntArray#", 2, 1,
        loadEmitter("atomicReadWord", OJ_J)));
    e.put("atomicWriteIntArray#", checked("atomicWriteIntArray#", 3, 0,
        storeEmitter("atomicWriteWord", OJJ_V)));
    // B3: one shared cas shape over the CAS_ROWS table; exact RTS targets kept.
    for (String[] row : CAS_ROWS) {
      String name = row[0];
      String entry = row[1];
      e.put(name, checked(name, 4, 1, (cb, a, r) -> cas(cb, a, r, entry, OJJJ_J)));
    }
    // B3: one shared fetch shape over the FETCH_ROWS table; exact RTS targets kept.
    for (String[] row : FETCH_ROWS) {
      String name = row[0];
      String entry = row[1];
      e.put(name, checked(name, 3, 1, (cb, a, r) -> fetch(cb, a, r, entry)));
    }
    return Map.copyOf(e);
  }

  private static void cas(java.lang.classfile.CodeBuilder cb, int[] a, int[] r,
      String method, MethodTypeDesc type) {
    cb.aload(a[0]); cb.lload(a[1]); cb.lload(a[2]); cb.lload(a[3]);
    cb.invokestatic(OPS, method, type); cb.lstore(r[0]);
  }

  /**
   * Shared (carrier, index) load lowering. B3 table-driven shape joining
   * the read row to the cas/fetch shapes; exact RTS targets kept.
   */
  private static Primops.Emitter loadEmitter(String method, MethodTypeDesc type) {
    return (cb, a, r) -> {
      cb.aload(a[0]); cb.lload(a[1]);
      cb.invokestatic(OPS, method, type); cb.lstore(r[0]);
    };
  }

  /**
   * Shared (carrier, index, value) store lowering. B3 table-driven shape
   * joining the write row to the cas/fetch shapes; exact RTS targets kept.
   */
  private static Primops.Emitter storeEmitter(String method, MethodTypeDesc type) {
    return (cb, a, r) -> {
      cb.aload(a[0]); cb.lload(a[1]); cb.lload(a[2]);
      cb.invokestatic(OPS, method, type);
    };
  }

  private static void fetch(java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String method) {
    cb.aload(a[0]); cb.lload(a[1]); cb.lload(a[2]);
    cb.invokestatic(OPS, method, OJJ_J); cb.lstore(r[0]);
  }

  @Override public String id() { return "bytearrayatomic"; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Map<String, Handler> handlers() { return NO_HANDLERS; }
  @Override public Set<String> codegenOwned() { return NO_CODEGEN_OWNED; }
  @Override public Set<String> controlEffects() { return NO_CONTROL_EFFECTS; }
}
