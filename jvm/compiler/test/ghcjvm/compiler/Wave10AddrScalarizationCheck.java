// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.StableTable;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 10-4 Stage 2: scalarized transient {@code plusAddr#} chains.
 *
 * <p>Part A (RTS differential): every {@code Addr.*Plus} helper must be
 * exactly {@code plus(delta).op(...)} — same values, same wrapping
 * token arithmetic, same bounds/refusals — across pure, native, static,
 * and managed profiles, including 64-bit wrapping edges, negative
 * offsets, out-of-bounds, closed segments, and chained deltas.
 *
 * <p>Part B (codegen): {@code case plusAddr# base delta of r -> ...}
 * with only fused uses emits no transient ({@code Addr.plus} never
 * appears in the block) and runs identically, including chains;
 * escaping uses materialize the transient normally.
 */
public final class Wave10AddrScalarizationCheck {
  private Wave10AddrScalarizationCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      differentialReadsWrites();
    } catch (Throwable t) {
      check("w10a: rw differential runs", false, String.valueOf(t));
    }
    try {
      differentialCompares();
    } catch (Throwable t) {
      check("w10a: compare differential runs", false, String.valueOf(t));
    }
    try {
      differentialMinus();
    } catch (Throwable t) {
      check("w10a: minus differential runs", false, String.valueOf(t));
    }
    try {
      emissionFusedRead();
    } catch (Throwable t) {
      check("w10a: fused read runs", false, String.valueOf(t));
    }
    try {
      emissionChain();
    } catch (Throwable t) {
      check("w10a: chain runs", false, String.valueOf(t));
    }
    try {
      emissionEscape();
    } catch (Throwable t) {
      check("w10a: escape runs", false, String.valueOf(t));
    }
    try {
      emissionCompareMinus();
    } catch (Throwable t) {
      check("w10a: compare/minus runs", false, String.valueOf(t));
    }
    try {
      outlinedIdentityCall();
    } catch (Throwable t) {
      check("w10a: outlined call runs", false, String.valueOf(t));
    }
    try {
      outlinedMultiAltInline();
    } catch (Throwable t) {
      check("w10a: outlined multi-alt inline runs", false, String.valueOf(t));
    }
    try {
      outlinedMultiAltCall();
    } catch (Throwable t) {
      check("w10a: outlined multi-alt call runs", false, String.valueOf(t));
    }
    try {
      outlinedDataToTag();
    } catch (Throwable t) {
      check("w10a: outlined dataToTag runs", false, String.valueOf(t));
    }
    try {
      plusCarrierOrder();
    } catch (Throwable t) {
      check("w10a: plus carrier order runs", false, String.valueOf(t));
    }
    try {
      strictUnusedClosed();
    } catch (Throwable t) {
      check("w10a: strict unused closed runs", false, String.valueOf(t));
    }
    try {
      strictUnusedOpenZeroTransient();
    } catch (Throwable t) {
      check("w10a: strict unused open runs", false, String.valueOf(t));
    }
    try {
      strictBranchedClosed();
    } catch (Throwable t) {
      check("w10a: strict branched closed runs", false, String.valueOf(t));
    }
    try {
      strictNonAddrCarrier();
    } catch (Throwable t) {
      check("w10a: strict non-addr runs", false, String.valueOf(t));
    }
    try {
      binderShadowBase();
    } catch (Throwable t) {
      check("w10a: shadow base runs", false, String.valueOf(t));
    }
    try {
      binderShadowDelta();
    } catch (Throwable t) {
      check("w10a: shadow delta runs", false, String.valueOf(t));
    }
    try {
      binderShadowOuterLocal();
    } catch (Throwable t) {
      check("w10a: shadow outer runs", false, String.valueOf(t));
    }
    try {
      shadowValueEscape();
    } catch (Throwable t) {
      check("w10a: shadow value escape runs", false, String.valueOf(t));
    }
    try {
      shadowClosureCapture();
    } catch (Throwable t) {
      check("w10a: shadow closure capture runs", false, String.valueOf(t));
    }
    try {
      shadowNestedLet();
    } catch (Throwable t) {
      check("w10a: shadow nested let runs", false, String.valueOf(t));
    }
    try {
      scalarPlusParityExhaustive();
    } catch (Throwable t) {
      check("w10a: parity runs", false, String.valueOf(t));
    }
    try {
      scrutineeScopeLeak();
    } catch (Throwable t) {
      check("w10a: scrutinee scope runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave10-addr-scalarization-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- differential core

  private interface Thunk {
    Object run() throws Throwable;
  }

  private static String outcome(Thunk t) {
    try {
      Object v = t.run();
      if (v instanceof byte[] b) {
        return "ok:" + java.util.Arrays.toString(b);
      }
      return "ok:" + v;
    } catch (Throwable e) {
      // FFM span messages embed the segment address: fused and unfused twin
      // segments live at different addresses, so normalize before comparing.
      String msg = String.valueOf(e.getMessage()).replaceAll("address: 0x[0-9a-f]+", "address: ADDR");
      return e.getClass().getName() + ":" + msg;
    }
  }

  private static void expectSame(String name, Thunk fused, Thunk unfused) {
    String a = outcome(fused);
    String b = outcome(unfused);
    check(name, a.equals(b), "fused=" + a + " unfused=" + b);
  }

  private static final long[] TOKENS = {0L, 5L, -1L, 7L, 63L, Long.MAX_VALUE, Long.MIN_VALUE};
  private static final long[] DELTAS =
      {0L, 1L, -1L, 7L, -7L, 63L, Long.MAX_VALUE, Long.MIN_VALUE, Long.MAX_VALUE - 1};
  private static final long[] OFFS = {0L, 1L, -1L, 8L, -8L, 63L, 64L, 65L,
      Long.MAX_VALUE, Long.MIN_VALUE, Long.MAX_VALUE - 7};

  private static void differentialReadsWrites() throws Exception {
    try (NativeSegment seg = new NativeSegment(64)) {
      // Deterministic setup bytes via the unfused path.
      for (int i = 0; i < 64; i++) {
        seg.addr(i).writeInt8Off(0, (byte) (i * 3 + 1));
      }
      seg.addr(8).writeInt32OffAt(0, 0x11223344L);
      seg.addr(16).writeInt64OffAt(0, 0x0102030405060708L);
      int k = 0;
      for (long tok : new long[] {0L, 7L, 56L}) {
        for (long d : DELTAS) {
          for (long o : OFFS) {
            final Addr base = seg.addr(tok);
            final long dd = d;
            final long oo = o;
            expectSame("w10a: rw8 " + (k++),
                () -> base.readInt8OffPlus(dd, oo), () -> base.plus(dd).readInt8Off(oo));
            expectSame("w10a: rw16at " + k,
                () -> base.readInt16OffAtPlus(dd, oo), () -> base.plus(dd).readInt16OffAt(oo));
            expectSame("w10a: rw32at " + k,
                () -> base.readInt32OffAtPlus(dd, oo), () -> base.plus(dd).readInt32OffAt(oo));
            expectSame("w10a: rw64at " + k,
                () -> base.readInt64OffAtPlus(dd, oo), () -> base.plus(dd).readInt64OffAt(oo));
            expectSame("w10a: rw16 " + k,
                () -> base.readInt16OffPlus(dd, oo), () -> base.plus(dd).readInt16Off(oo));
            expectSame("w10a: rw64 " + k,
                () -> base.readInt64OffPlus(dd, oo), () -> base.plus(dd).readInt64Off(oo));
            expectSame("w10a: rwide " + k,
                () -> base.readWideCharOffPlus(dd, oo), () -> base.plus(dd).readWideCharOff(oo));
          }
        }
      }
      // Writes: fused vs unfused stores into twin segments, then compare bytes.
      try (NativeSegment a = new NativeSegment(64); NativeSegment b = new NativeSegment(64)) {
        Addr ba = a.addr(0);
        Addr bb = b.addr(0);
        int w = 0;
        for (long d : new long[] {0L, 1L, 7L, 63L, -1L, Long.MIN_VALUE}) {
          for (long o : new long[] {0L, 1L, 60L, -8L}) {
            final long dd = d;
            final long oo = o;
            final byte vb = (byte) (w + 11);
            final long vw = w * 0x0101010101010101L + 5;
            expectSame("w10a: w8 " + (w),
                () -> {
                  ba.writeInt8OffPlus(dd, oo, vb);
                  return ba.plus(dd).readInt8Off(oo);
                },
                () -> {
                  bb.plus(dd).writeInt8Off(oo, vb);
                  return bb.plus(dd).readInt8Off(oo);
                });
            expectSame("w10a: w64at " + w,
                () -> {
                  ba.writeInt64OffAtPlus(dd, oo, vw);
                  return ba.plus(dd).readInt64OffAt(oo);
                },
                () -> {
                  bb.plus(dd).writeInt64OffAt(oo, vw);
                  return bb.plus(dd).readInt64OffAt(oo);
                });
            w++;
          }
        }
        byte[] xa = new byte[64];
        byte[] xb = new byte[64];
        for (int i = 0; i < 64; i++) {
          xa[i] = a.addr(i).readInt8Off(0);
          xb[i] = b.addr(i).readInt8Off(0);
        }
        check("w10a: fused writes match unfused bytes", java.util.Arrays.equals(xa, xb),
            "diverge at " + firstMismatch(xa, xb));
      }
      // Pure tokens: reads refuse identically; eq/minus compare by value.
      for (long tok : TOKENS) {
        for (long d : new long[] {0L, 1L, -1L, Long.MAX_VALUE, Long.MIN_VALUE}) {
          final Addr base = Addr.pure(tok);
          final long dd = d;
          expectSame("w10a: pure read refuses " + tok + "+" + d,
              () -> base.readInt8OffPlus(dd, 0L), () -> base.plus(dd).readInt8Off(0L));
          expectSame("w10a: pure eq " + tok + "+" + d,
              () -> base.eqPlus(Addr.pure(tok + dd), dd), () -> base.plus(dd).eq(Addr.pure(tok + dd)));
        }
      }
      // Static bytes: 1-byte reads served identically, writes refused identically.
      byte[] payload = new byte[] {10, 20, 30, 40, 50, 60, 70, 80};
      for (long tok : new long[] {0L, 5L, 7L, 8L}) {
        for (long d : new long[] {0L, 1L, 3L, -5L, Long.MAX_VALUE}) {
          for (long o : new long[] {0L, 1L, -1L, 3L}) {
            final Addr base = Addr.staticBytes(payload);
            final long tt = tok;
            // Rebuild with token offset: staticBytes starts at 0; emulate via plus.
            final Addr at = base.plus(tt);
            final long dd = d;
            final long oo = o;
            expectSame("w10a: static read " + tt + "+" + dd + "+" + oo,
                () -> at.readInt8OffPlus(dd, oo), () -> at.plus(dd).readInt8Off(oo));
          }
        }
      }
      // Managed: eq/minus identity-scoped identically.
      Object anchor1 = new Object();
      Object anchor2 = new Object();
      Addr m1 = Addr.managedAddr(anchor1);
      Addr m1b = Addr.managedAddr(anchor1);
      Addr m2 = Addr.managedAddr(anchor2);
      expectSame("w10a: managed eq same", () -> m1.eqPlus(m1b, 0L), () -> m1.plus(0L).eq(m1b));
      expectSame("w10a: managed eq other", () -> m1.eqPlus(m2, 0L), () -> m1.plus(0L).eq(m2));
      expectSame("w10a: managed minus", () -> m1.minusPlus(m1b, 0L), () -> m1.plus(0L).minus(m1b));
      expectSame("w10a: managed read refuses", () -> m1.readInt8OffPlus(0L, 0L),
          () -> m1.plus(0L).readInt8Off(0L));
    }
    // Closed segment: fused and unfused refuse identically.
    NativeSegment closed = new NativeSegment(16);
    Addr cb = closed.addr(4);
    closed.close();
    expectSame("w10a: closed read refuses", () -> cb.readInt8OffPlus(2L, 0L),
        () -> cb.plus(2L).readInt8Off(0L));
    expectSame("w10a: closed write refuses", () -> {
      cb.writeInt8OffPlus(2L, 0L, (byte) 1);
      return "wrote";
    }, () -> {
      cb.plus(2L).writeInt8Off(0L, (byte) 1);
      return "wrote";
    });
  }

  private static int firstMismatch(byte[] want, byte[] got) {
    int lim = Math.min(want.length, got.length);
    for (int k = 0; k < lim; k++) {
      if (want[k] != got[k]) {
        return k;
      }
    }
    return want.length == got.length ? -1 : lim;
  }

  private static void differentialCompares() throws Exception {
    try (NativeSegment s1 = new NativeSegment(64); NativeSegment s2 = new NativeSegment(64)) {
      for (int i = 0; i < 64; i++) {
        s1.addr(i).writeInt8Off(0, (byte) (i + 1));
        s2.addr(i).writeInt8Off(0, (byte) (i + 1));
      }
      Addr a = s1.addr(8);
      Addr b = s1.addr(16);
      Addr c = s2.addr(8);
      Addr[] lefts = {a, b};
      Addr[] rights = {a, b, c};
      int k = 0;
      for (Addr l : lefts) {
        for (Addr r : rights) {
          for (long d : new long[] {0L, 8L, -8L, 56L, Long.MIN_VALUE}) {
            final Addr ll = l;
            final Addr rr = r;
            final long dd = d;
            expectSame("w10a: eq " + (k), () -> ll.eqPlus(rr, dd), () -> ll.plus(dd).eq(rr));
            expectSame("w10a: lt " + (k), () -> ll.ltPlus(rr, dd), () -> ll.plus(dd).lt(rr));
            expectSame("w10a: le " + k, () -> ll.lePlus(rr, dd), () -> ll.plus(dd).le(rr));
            expectSame("w10a: gt " + k, () -> ll.gtPlus(rr, dd), () -> ll.plus(dd).gt(rr));
            expectSame("w10a: ge " + (k++),
                () -> ll.gePlus(rr, dd), () -> ll.plus(dd).ge(rr));
            expectSame("w10a: ltBy " + k, () -> ll.ltByPlus(rr, dd), () -> ll.lt(rr.plus(dd)));
            expectSame("w10a: geBy " + (k++), () -> ll.geByPlus(rr, dd), () -> ll.ge(rr.plus(dd)));
            expectSame("w10a: eqCar " + k,
                () -> Addr.eqPlusCarrier(ll, dd, rr), () -> Addr.eqCarrier(ll.plus(dd), rr));
            expectSame("w10a: eqCarSwap " + (k++),
                () -> Addr.eqPlusCarrier(rr, dd, ll), () -> Addr.eqCarrier(rr.plus(dd), ll));
          }
        }
      }
      // Pure-token order row.
      Addr p5 = Addr.pure(5L);
      Addr p9 = Addr.pure(9L);
      expectSame("w10a: pure lt", () -> p5.ltPlus(p9, 3L), () -> p5.plus(3L).lt(p9));
      expectSame("w10a: pure ge", () -> p5.gePlus(p9, 3L), () -> p5.plus(3L).ge(p9));
      expectSame("w10a: pure leBy", () -> p5.leByPlus(p9, 1L), () -> p5.le(p9.plus(1L)));
      expectSame("w10a: pure gtBy", () -> p5.gtByPlus(p9, 1L), () -> p5.gt(p9.plus(1L)));
    }
  }

  private static void differentialMinus() throws Exception {
    try (NativeSegment s1 = new NativeSegment(64); NativeSegment s2 = new NativeSegment(64)) {
      Addr a = s1.addr(8);
      Addr b = s1.addr(40);
      Addr c = s2.addr(8);
      int k = 0;
      for (long d : new long[] {0L, 8L, -8L, 32L, Long.MIN_VALUE, Long.MAX_VALUE}) {
        final long dd = d;
        expectSame("w10a: minus " + (k), () -> a.minusPlus(b, dd), () -> a.plus(dd).minus(b));
        expectSame("w10a: minusBy " + (k++), () -> b.minusByPlus(a, dd), () -> b.minus(a.plus(dd)));
        expectSame("w10a: minusCar " + k,
            () -> Addr.minusPlusCarrier(a, dd, b), () -> Addr.minusCarrier(a.plus(dd), b));
        expectSame("w10a: minusByCar " + (k++),
            () -> Addr.minusByPlusCarrier(b, a, dd), () -> Addr.minusCarrier(b, a.plus(dd)));
      }
      // Cross-owner without the FFI flag refuses identically on both paths.
      final Addr cc = c;
      expectSame("w10a: minus cross refuses", () -> a.minusPlus(cc, 0L), () -> a.plus(0L).minus(cc));
      // Pure tokens.
      Addr p1 = Addr.pure(100L);
      Addr p2 = Addr.pure(30L);
      expectSame("w10a: pure minus", () -> p1.minusPlus(p2, 7L), () -> p1.plus(7L).minus(p2));
      expectSame("w10a: pure minusBy", () -> p1.minusByPlus(p2, 7L), () -> p1.minus(p2.plus(7L)));
      // Chained deltas fold with wrapping adds.
      for (long d1 : new long[] {1L, -1L, Long.MAX_VALUE}) {
        for (long d2 : new long[] {1L, -1L, Long.MAX_VALUE}) {
          final long x = d1;
          final long y = d2;
          expectSame("w10a: chain " + x + "+" + y,
              () -> a.plus(x).plus(y).readInt8Off(3L),
              () -> a.readInt8OffPlus(x + y, 3L));
        }
      }
    }
  }

  // ---------------------------------------------------------- codegen harness

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op op(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> ADDR = List.of(Rep.ADDR);
  private static final String MODULE = "W10A";

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  /** Child-first defining loader so verification can resolve the module class itself. */
  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave10AddrScalarizationCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void verifyBytes(Compiled c, String tag) {
    byte[] bytes = c.bytes();
    String self = c.cg().className;
    try {
      // Full module classes are this-typed (instance blocks and fields),
      // which the default verifier cannot resolve without the class
      // definition: define first, then verify against a resolver that
      // loads it (AllocationCounterFamilyCheck precedent). The returned
      // error list is asserted empty, never ignored.
      ProbeLoader loader = new ProbeLoader();
      loader.define(bytes);
      java.util.List<VerifyError> errors = ClassFile.of(
          ClassFile.ClassHierarchyResolverOption.of(
              ClassHierarchyResolver.ofClassLoading(loader)))
          .verify(bytes);
      check(tag + ": ClassFile.verify passes", errors.isEmpty(), "errors=" + errors);
    } catch (Throwable t) {
      check(tag + ": ClassFile.verify passes", false, String.valueOf(t));
    }
    try {
      Loader.check(self, self, bytes);
      check(tag + ": Loader.check passes (no <clinit>)", true, "");
    } catch (Loader.Rejected rej) {
      check(tag + ": Loader.check passes (no <clinit>)", false, String.valueOf(rej));
    }
  }

  private static long countInvokeAddr(ClassModel cm, String method, String addrMethod) {
    // W11-1 split: a direct-capable block's body lives in b<N>$direct
    // while b<N> is a thin register-reading wrapper with no Addr calls,
    // so scanning both spellings keeps every fused-op count exact.
    long n = 0;
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (!name.equals(method) && !name.equals(method + "$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Addr")
            && ii.method().name().stringValue().equals(addrMethod)) {
          n++;
        }
      }
    }
    return n;
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link("W10A", entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Fiber fiber, int status, int yields) {}

  private static RunOutcome runToDone(Info entry, Object[] refs, long[] words, long fuel) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    if (refs != null) {
      System.arraycopy(refs, 0, f.r, 0, refs.length);
    }
    if (words != null) {
      System.arraycopy(words, 0, f.w, 0, words.length);
    }
    f.fuel = fuel;
    f.next = entry;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunOutcome(f, status, yields);
  }

  /**
   * Shared plus-read tail: {@code case OP(base-or-var, k, st) of v -> v}.
   * State-carrying reads take the void token as their third argument.
   */
  private static CaseE readTail(Op op, List<Arg> args, List<Rep> res, Ident v, Rep rep) {
    return new CaseE(new OpE(op, args, res, null), localBinder(v, List.of(rep)),
        new AltType("prim", 0, null, rep),
        List.of(new Alt("default", null, null, List.of(), intify(v, rep))));
  }

  /** Widen a narrow read result to {@code INT} exactly like a frontend would. */
  private static Expr intify(Ident v, Rep rep) {
    if (rep == Rep.INT) {
      return new App(v, List.of());
    }
    Ident w = lid(v.name() + "w");
    String conv = rep == Rep.INT8 ? "int8ToInt#" : "word8ToInt#";
    // NOTE: word8ToInt# does not exist; Word8# widens via word8ToWord#/word2Int#.
    if (rep == Rep.WORD8) {
      Ident ww = lid(v.name() + "ww");
      return new CaseE(
          new OpE(op("word8ToWord#"), List.of(new VarArg(v)), List.of(Rep.WORD), null),
          localBinder(ww, List.of(Rep.WORD)), new AltType("prim", 0, null, Rep.WORD),
          List.of(new Alt("default", null, null, List.of(),
              new CaseE(
                  new OpE(op("word2Int#"), List.of(new VarArg(ww)), List.of(Rep.INT), null),
                  localBinder(w, INT), new AltType("prim", 0, null, Rep.INT),
                  List.of(new Alt("default", null, null, List.of(), new App(w, List.of())))))));
    }
    return new CaseE(
        new OpE(op(conv), List.of(new VarArg(v)), List.of(Rep.INT), null),
        localBinder(w, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(w, List.of()))));
  }

  private static VarArg stateTok(Ident st) {
    return new VarArg(st);
  }

  private static Ident voidToken(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static void emissionFusedRead() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident r = lid("r");
    Ident v = lid("v");
    Ident st = voidToken(MODULE, "st");
    CaseE inner = readTail(op("readInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("0")), stateTok(st)),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), inner)));
    Bind f = new Bind(topBinder(gid(MODULE, "f"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT)), outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(),
        Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: fused read");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "f").key());
    String block = "b" + label;
    check("w10a: fused read allocates no transient",
        countInvokeAddr(cm, block, "plus") == 0,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    check("w10a: fused read calls readInt8OffPlus",
        countInvokeAddr(cm, block, "readInt8OffPlus") == 1,
        "calls=" + countInvokeAddr(cm, block, "readInt8OffPlus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      Info entry = linkEntry(c, "f", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10)}, new long[] {5L}, 1_000_000L);
      check("w10a: fused read runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: fused read answers 42", out.fiber().w[0] == 42L, "w0=" + out.fiber().w[0]);
      // plusAddr# wraps (token + MAX), so the fused deref reads at a wrapped
      // negative offset: identical to unfused, the FFM span check refuses
      // with IndexOutOfBoundsException (no fiber fault status is produced).
      boolean threwOob = false;
      try {
        runToDone(entry, new Object[] {seg.addr(10)},
            new long[] {Long.MAX_VALUE}, 1_000_000L);
      } catch (IndexOutOfBoundsException e) {
        threwOob = true;
      }
      check("w10a: fused read faults out of bounds", threwOob, "no IndexOutOfBounds");
    }
  }

  private static void emissionChain() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident j = lid("j");
    Ident r1 = lid("r1");
    Ident r2 = lid("r2");
    Ident v = lid("v");
    Ident st = voidToken(MODULE, "st");
    CaseE inner = readTail(op("readInt8OffAddr#"),
        List.of(new VarArg(r2), new LitArg(intLit("0")), stateTok(st)),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE mid = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(r1), new VarArg(j)),
            List.of(Rep.ADDR), null),
        localBinder(r2, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), inner)));
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r1, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), mid)));
    // NOTE: formals are (base, i, j): entry arity 3.
    Bind f3 = new Bind(topBinder(gid(MODULE, "g"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT), localBinder(j, INT)), outer,
            INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f3))),
        Map.of(), Map.of(),
        Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: chain");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "g").key());
    String block = "b" + label;
    check("w10a: chain allocates no transient",
        countInvokeAddr(cm, block, "plus") == 0,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    check("w10a: chain folds into one fused read",
        countInvokeAddr(cm, block, "readInt8OffPlus") == 1,
        "calls=" + countInvokeAddr(cm, block, "readInt8OffPlus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(20).writeInt8Off(0, (byte) 7);
      Info entry = linkEntry(c, "g", 3, List.of("addr", "int", "int"), List.of("int"));
      RunOutcome out =
          runToDone(entry, new Object[] {seg.addr(10)}, new long[] {4L, 6L}, 1_000_000L);
      check("w10a: chain runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: chain answers 7", out.fiber().w[0] == 7L, "w0=" + out.fiber().w[0]);
    }
  }

  private static void emissionEscape() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident r = lid("r");
    Ident a = lid("a");
    Ident v = lid("v");
    Ident st = voidToken(MODULE, "st");
    // Reader: g(a) = case readInt8OffAddr# a 0 of v -> v (plain local, no fusion).
    CaseE gBody = readTail(op("readInt8OffAddr#"),
        List.of(new VarArg(a), new LitArg(intLit("0")), stateTok(st)),
        List.of(Rep.INT8), v, Rep.INT8);
    Bind g = new Bind(topBinder(gid(MODULE, "reader"), List.of(Rep.UNLIFTED, Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(a, ADDR)), gBody, INT,
            false));
    // Escaping use: f(base, i) = reader (plusAddr# base i): r escapes into a call.
    CaseE fBody = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(),
            new App(gid(MODULE, "reader"), List.of(new VarArg(r))))));
    Bind f = new Bind(topBinder(gid(MODULE, "esc"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT)), fBody, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(g, f))),
        Map.of(), Map.of(),
        Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: escape");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "esc").key());
    String block = "b" + label;
    check("w10a: escaping use materializes the transient",
        countInvokeAddr(cm, block, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(12).writeInt8Off(0, (byte) 99);
      Info entry = linkEntry(c, "esc", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10)}, new long[] {2L}, 1_000_000L);
      check("w10a: escaping use runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: escaping use answers 99", out.fiber().w[0] == 99L, "w0=" + out.fiber().w[0]);
    }
  }

  private static void emissionCompareMinus() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident other = lid("other");
    Ident r = lid("r");
    Ident v = lid("v");
    // lt: f(base, i, other) = case plusAddr# base i of r -> case ltAddr# r other of v -> v.
    CaseE ltInner = new CaseE(
        new OpE(op("ltAddr#"), List.of(new VarArg(r), new VarArg(other)),
            List.of(Rep.INT), null),
        localBinder(v, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(v, List.of()))));
    CaseE ltOuter = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), ltInner)));
    Bind lt = new Bind(topBinder(gid(MODULE, "ltf"),
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.UNLIFTED)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT),
                localBinder(other, ADDR)),
            ltOuter, INT, false));
    // minus: m(base, i, other) = case plusAddr# base i of r -> case minusAddr# r other of v -> v.
    CaseE minusInner = new CaseE(
        new OpE(op("minusAddr#"), List.of(new VarArg(r), new VarArg(other)),
            List.of(Rep.INT), null),
        localBinder(v, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(v, List.of()))));
    CaseE minusOuter = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), minusInner)));
    Bind minus = new Bind(topBinder(gid(MODULE, "sub"),
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.UNLIFTED)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT),
                localBinder(other, ADDR)),
            minusOuter, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(lt, minus))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: compare/minus");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int ltLabel = c.cg().targetLabels().get(gid(MODULE, "ltf").key());
    String ltBlock = "b" + ltLabel;
    check("w10a: fused lt allocates no transient",
        countInvokeAddr(cm, ltBlock, "plus") == 0,
        "plus calls=" + countInvokeAddr(cm, ltBlock, "plus"));
    check("w10a: fused lt calls ltPlus", countInvokeAddr(cm, ltBlock, "ltPlus") == 1,
        "calls=" + countInvokeAddr(cm, ltBlock, "ltPlus"));
    int subLabel = c.cg().targetLabels().get(gid(MODULE, "sub").key());
    String subBlock = "b" + subLabel;
    check("w10a: fused minus calls minusPlusCarrier",
        countInvokeAddr(cm, subBlock, "minusPlusCarrier") == 1,
        "calls=" + countInvokeAddr(cm, subBlock, "minusPlusCarrier"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Info ltEntry = linkEntry(c, "ltf", 3, List.of("addr", "int", "addr"), List.of("int"));
      RunOutcome ltOut = runToDone(ltEntry,
          new Object[] {seg.addr(10), seg.addr(30)}, new long[] {5L}, 1_000_000L);
      check("w10a: fused lt runs to DONE", ltOut.status() == Abi.DONE,
          "status=" + ltOut.status() + " fault=" + ltOut.fiber().faultMessage());
      check("w10a: fused lt answers 1 (15 < 30)", ltOut.fiber().w[0] == 1L,
          "w0=" + ltOut.fiber().w[0]);
      Info subEntry = linkEntry(c, "sub", 3, List.of("addr", "int", "addr"), List.of("int"));
      RunOutcome subOut = runToDone(subEntry,
          new Object[] {seg.addr(10), seg.addr(30)}, new long[] {5L}, 1_000_000L);
      check("w10a: fused minus runs to DONE", subOut.status() == Abi.DONE,
          "status=" + subOut.status() + " fault=" + subOut.fiber().faultMessage());
      check("w10a: fused minus answers -15", subOut.fiber().w[0] == -15L,
          "w0=" + subOut.fiber().w[0]);
    }
  }

  // ---------------------------------------------------------- P1 outlined continuations

  /**
   * P1: {@code case plusAddr# base i of r -> case reader base of _ ->
   * indexInt8OffAddr# r 0}. The call scrutinee outlines the fused use into
   * a return block, so fusion must decline and the transient must carry
   * {@code r} across: answers 42 like unfused {@code plusAddr#}.
   */
  private static void outlinedIdentityCall() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident r = lid("r");
    Ident ig = lid("ig");
    Ident v = lid("v");
    Ident st = voidToken(MODULE, "st");
    Ident a = lid("a");
    CaseE readerBody = readTail(op("readInt8OffAddr#"),
        List.of(new VarArg(a), new LitArg(intLit("0")), stateTok(st)),
        List.of(Rep.INT8), v, Rep.INT8);
    Bind reader = new Bind(topBinder(gid(MODULE, "reader"), List.of(Rep.UNLIFTED, Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(a, ADDR)), readerBody,
            INT, false));
    CaseE index = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE mid = new CaseE(new App(gid(MODULE, "reader"), List.of(new VarArg(base))),
        localBinder(ig, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), index)));
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), mid)));
    Bind f = new Bind(topBinder(gid(MODULE, "ocall"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT)), outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(reader, f))),
        Map.of(), Map.of(),
        Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: outlined call");
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      Info entry = linkEntry(c, "ocall", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10)}, new long[] {5L},
          1_000_000L);
      check("w10a: outlined call runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: outlined call answers 42", out.fiber().w[0] == 42L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * P1: fused address live across a multi-way case over an inline primop
   * scrutinee. The dispatch stays in-method, so the answer matches unfused
   * semantics either way: 42 from the taken literal arm.
   */
  private static void outlinedMultiAltInline() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident flag = lid("flag");
    Ident r = lid("r");
    Ident t = lid("t");
    Ident v0 = lid("v0");
    Ident v1 = lid("v1");
    CaseE read0 = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v0, Rep.INT8);
    CaseE read1 = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("1"))),
        List.of(Rep.INT8), v1, Rep.INT8);
    CaseE dispatch = new CaseE(
        new OpE(op("==#"), List.of(new VarArg(flag), new LitArg(intLit("0"))), INT, null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), read0),
            new Alt("default", null, null, List.of(), read1)));
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), dispatch)));
    Bind f = new Bind(topBinder(gid(MODULE, "omulti"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT), localBinder(flag, INT)),
            outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: outlined multi-alt inline");
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      Info entry = linkEntry(c, "omulti", 3, List.of("addr", "int", "int"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10)}, new long[] {5L, 0L},
          1_000_000L);
      check("w10a: outlined multi-alt inline runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: outlined multi-alt inline answers 42", out.fiber().w[0] == 42L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * P1: fused address live across a multi-way case over a call scrutinee.
   * The call outlines the alternatives into a return block, so fusion must
   * decline: the taken arm still answers 42 through the transient.
   */
  private static void outlinedMultiAltCall() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident flag = lid("flag");
    Ident r = lid("r");
    Ident t = lid("t");
    Ident v0 = lid("v0");
    Ident v1 = lid("v1");
    Ident x = lid("x");
    Bind idI = new Bind(topBinder(gid(MODULE, "idI"), List.of(Rep.UNLIFTED, Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x, INT)),
            new App(x, List.of()), INT, false));
    CaseE read0 = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v0, Rep.INT8);
    CaseE read1 = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("1"))),
        List.of(Rep.INT8), v1, Rep.INT8);
    CaseE dispatch = new CaseE(new App(gid(MODULE, "idI"), List.of(new VarArg(flag))),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), read0),
            new Alt("default", null, null, List.of(), read1)));
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), dispatch)));
    Bind f = new Bind(topBinder(gid(MODULE, "ocallm"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT), localBinder(flag, INT)),
            outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(idI, f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: outlined multi-alt call");
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      Info entry = linkEntry(c, "ocallm", 3, List.of("addr", "int", "int"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10)}, new long[] {5L, 1L},
          1_000_000L);
      check("w10a: outlined multi-alt call runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: outlined multi-alt call answers 42", out.fiber().w[0] == 42L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * P1: fused address live across a {@code dataToTagSmall#} scrutinee,
   * which resumes the alternatives in its own return block. Fusion must
   * decline so the transient carries {@code r}: answers 42.
   */
  private static void outlinedDataToTag() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident lx = lid("lx");
    Ident r = lid("r");
    Ident t = lid("t");
    Ident v = lid("v");
    CaseE index = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE mid = new CaseE(
        new OpE(op("dataToTagSmall#"), List.of(new VarArg(lx)), List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), index)));
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), mid)));
    Bind f = new Bind(topBinder(gid(MODULE, "otag"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT),
                localBinder(lx, List.of(Rep.LIFTED))),
            outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: outlined dataToTag");
    Con taggee = Con.make(Info.constructor("W10A:Ih", 2, new byte[] {Abi.REP_INT}),
        new long[] {0L}, new Object[0]);
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      Info entry = linkEntry(c, "otag", 3, List.of("addr", "int", "lifted"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10), taggee},
          new long[] {5L}, 1_000_000L);
      check("w10a: outlined dataToTag runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: outlined dataToTag answers 42", out.fiber().w[0] == 42L,
          "w0=" + out.fiber().w[0]);
    }
  }

  // ---------------------------------------------------------- P3 plus-side order

  /**
   * P3: {@code eqPlusCarrier} evaluates the plus half first, exactly like
   * unfused {@code plusAddr#} followed by {@code eqAddr#}: a closed native
   * base refuses before the other carrier is examined, a non-address base
   * refuses on the plus side, and only then does a null other carrier
   * refuse like {@code eqAddr#}. Mixed carriers answer false.
   */
  private static void plusCarrierOrder() throws Exception {
    StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr sp2 = StableTable.RUNTIME.mkPtr(new Object());
    try (NativeSegment seg = new NativeSegment(64)) {
      final Addr open = seg.addr(10);
      expectSame("w10a: eqPlusCarrier open/mixed is false",
          () -> Addr.eqPlusCarrier(open, 3L, sp), () -> Addr.eqCarrier(open.plus(3L), sp));
      expectSame("w10a: eqPlusCarrier null other refuses",
          () -> Addr.eqPlusCarrier(open, 3L, null), () -> Addr.eqCarrier(open.plus(3L), null));
    }
    NativeSegment closedSeg = new NativeSegment(16);
    final Addr closed = closedSeg.addr(4);
    closedSeg.close();
    // Closed base refuses identically to unfused plusAddr#, for both object
    // and null other carriers (the other side is never reached).
    expectSame("w10a: eqPlusCarrier closed refuses",
        () -> Addr.eqPlusCarrier(closed, 1L, sp),
        () -> Addr.eqCarrier(closed.plus(1L), sp));
    expectSame("w10a: eqPlusCarrier closed/null-other refuses",
        () -> Addr.eqPlusCarrier(closed, 1L, null),
        () -> Addr.eqCarrier(closed.plus(1L), null));
    // A StablePtr base is not an address: the plus side refuses (unfused
    // plusAddr# on a StablePtr cannot even materialize a transient).
    String spBase = outcome(() -> Addr.eqPlusCarrier(sp, 1L, sp2));
    check("w10a: eqPlusCarrier stableptr base refuses",
        spBase.equals(
            "java.lang.IllegalStateException:REFUSED: plusAddr# on a non-address carrier"),
        "got " + spBase);
    // Compiled shapes: fused eq/ne over a closed base refuse exactly like
    // unfused plusAddr# + eqAddr#/neAddr#.
    Ident base = lid("base");
    Ident other = lid("other");
    Ident r = lid("r");
    Ident v = lid("v");
    CaseE eqInner = new CaseE(
        new OpE(op("eqAddr#"), List.of(new VarArg(r), new VarArg(other)),
            List.of(Rep.INT), null),
        localBinder(v, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(v, List.of()))));
    CaseE eqOuter = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), eqInner)));
    Bind eqf = new Bind(topBinder(gid(MODULE, "peq"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(other, ADDR)),
            eqOuter, INT, false));
    CaseE neInner = new CaseE(
        new OpE(op("neAddr#"), List.of(new VarArg(other), new VarArg(r)),
            List.of(Rep.INT), null),
        localBinder(v, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(v, List.of()))));
    CaseE neOuter = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), neInner)));
    Bind nef = new Bind(topBinder(gid(MODULE, "pne"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(other, ADDR)),
            neOuter, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(eqf, nef))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: plus carrier order");
    final Info eqEntry = linkEntry(c, "peq", 2, List.of("addr", "addr"), List.of("int"));
    expectSame("w10a: fused eq over closed refuses like unfused plus",
        () -> runToDone(eqEntry, new Object[] {closed, sp}, new long[] {}, 1_000_000L),
        () -> closed.plus(1L));
    final Info neEntry = linkEntry(c, "pne", 2, List.of("addr", "addr"), List.of("int"));
    expectSame("w10a: fused ne over closed refuses like unfused plus",
        () -> runToDone(neEntry, new Object[] {closed, sp}, new long[] {}, 1_000_000L),
        () -> closed.plus(1L));
  }

  // ---------------------------------------------------------- P4 strict validation

  /**
   * P4: {@code case plusAddr# closedBase 1# of r -> 0#} refuses exactly
   * like unfused {@code plusAddr#}, even though {@code r} is never used.
   */
  private static void strictUnusedClosed() throws Exception {
    Ident base = lid("base");
    Ident r = lid("r");
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    Bind f = new Bind(topBinder(gid(MODULE, "sunused"), List.of(Rep.UNLIFTED, Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(base, ADDR)), outer,
            INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: strict unused closed");
    NativeSegment closedSeg = new NativeSegment(16);
    final Addr closed = closedSeg.addr(4);
    closedSeg.close();
    final Info entry = linkEntry(c, "sunused", 1, List.of("addr"), List.of("int"));
    expectSame("w10a: strict unused closed refuses like unfused plus",
        () -> runToDone(entry, new Object[] {closed}, new long[] {}, 1_000_000L).fiber().w[0],
        () -> closed.plus(1L));
  }

  /**
   * P4: with a valid open {@code Addr} the unused-binder case still
   * allocates no transient {@code Addr} (the site validation is a static
   * call) and answers 0.
   */
  private static void strictUnusedOpenZeroTransient() throws Exception {
    Ident base = lid("base");
    Ident r = lid("r");
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    Bind f = new Bind(topBinder(gid(MODULE, "sunused"), List.of(Rep.UNLIFTED, Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(base, ADDR)), outer,
            INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: strict unused open");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "sunused").key());
    String block = "b" + label;
    check("w10a: strict unused allocates no transient",
        countInvokeAddr(cm, block, "plus") == 0,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    check("w10a: strict unused emits case-site validation",
        countInvokeAddr(cm, block, "validatePlusCarrier") == 1,
        "calls=" + countInvokeAddr(cm, block, "validatePlusCarrier"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Info entry = linkEntry(c, "sunused", 1, List.of("addr"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10)}, new long[] {},
          1_000_000L);
      check("w10a: strict unused runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: strict unused answers 0", out.fiber().w[0] == 0L, "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * P4: {@code case plusAddr# closedBase 1# of r -> case flag of { 0# ->
   * 0#; _ -> indexInt8OffAddr# r 0# }} with {@code flag = 0#} refuses: the
   * taken branch never reads {@code r}, but the case site still validates.
   */
  private static void strictBranchedClosed() throws Exception {
    Ident base = lid("base");
    Ident flag = lid("flag");
    Ident r = lid("r");
    Ident t = lid("t");
    Ident v = lid("v");
    CaseE index = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(r), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE dispatch = new CaseE(new App(flag, List.of()),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), index)));
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), dispatch)));
    Bind f = new Bind(topBinder(gid(MODULE, "sbranch"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(flag, INT)), outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: strict branched closed");
    NativeSegment closedSeg = new NativeSegment(16);
    final Addr closed = closedSeg.addr(4);
    closedSeg.close();
    final Info entry = linkEntry(c, "sbranch", 2, List.of("addr", "int"), List.of("int"));
    expectSame("w10a: strict branched closed refuses like unfused plus",
        () -> runToDone(entry, new Object[] {closed}, new long[] {0L}, 1_000_000L).fiber().w[0],
        () -> closed.plus(1L));
  }

  /**
   * P4: {@code case plusAddr# sp 1# of r -> 0#} with a non-{@code Addr}
   * carrier refuses on the plus side even though {@code r} is never used.
   */
  private static void strictNonAddrCarrier() throws Exception {
    Ident base = lid("base");
    Ident r = lid("r");
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    Bind f = new Bind(topBinder(gid(MODULE, "snonaddr"), List.of(Rep.UNLIFTED, Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(base, ADDR)), outer,
            INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: strict non-addr");
    final StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(new Object());
    final Info entry = linkEntry(c, "snonaddr", 1, List.of("addr"), List.of("int"));
    String got = outcome(
        () -> runToDone(entry, new Object[] {sp}, new long[] {}, 1_000_000L).fiber().w[0]);
    check("w10a: strict non-addr carrier refuses on the plus side",
        got.equals("java.lang.IllegalStateException:REFUSED: plusAddr# on a non-address carrier"),
        "got " + got);
  }

  // ---------------------------------------------------------- P1 binder shadowing

  /**
   * P1: {@code case plusAddr# base 1# of base -> indexInt8OffAddr# base 0#}.
   * The binder shadows the base local: fusion must refuse (no looping
   * {@code resolvePlus}), materialize the transient, and answer the byte
   * at base + 1.
   */
  private static void binderShadowBase() throws Exception {
    Ident base = lid("base");
    Ident v = lid("v");
    CaseE index = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(base), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(base, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), index)));
    Bind f = new Bind(topBinder(gid(MODULE, "shadbase"), List.of(Rep.UNLIFTED, Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(base, ADDR)), outer,
            INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: shadow base");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "shadbase").key());
    String block = "b" + label;
    check("w10a: shadow base materializes the transient",
        countInvokeAddr(cm, block, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      Info entry = linkEntry(c, "shadbase", 1, List.of("addr"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(14)}, new long[] {},
          1_000_000L);
      check("w10a: shadow base runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: shadow base answers byte at base+1", out.fiber().w[0] == 42L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * P1: {@code case plusAddr# base delta of delta -> indexInt8OffAddr# delta 0#}.
   * The binder shadows the word-lane delta local: fusion must refuse, the
   * module must verify, and the run must answer the byte at base + delta.
   */
  private static void binderShadowDelta() throws Exception {
    Ident base = lid("base");
    Ident delta = lid("delta");
    Ident v = lid("v");
    CaseE index = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(delta), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(delta)),
            List.of(Rep.ADDR), null),
        localBinder(delta, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), index)));
    Bind f = new Bind(topBinder(gid(MODULE, "shaddelta"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(delta, INT)), outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: shadow delta");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "shaddelta").key());
    String block = "b" + label;
    check("w10a: shadow delta materializes the transient",
        countInvokeAddr(cm, block, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      Info entry = linkEntry(c, "shaddelta", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10)}, new long[] {5L},
          1_000_000L);
      check("w10a: shadow delta runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: shadow delta answers byte at base+delta", out.fiber().w[0] == 42L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * P1: an inner {@code plusAddr#} binder shadows an outer {@code Addr#}
   * local that the outer continuation still reads. Fusion must refuse so
   * the outer slot survives for {@code k}: the run answers the exact sum
   * of the inner byte and the outer byte.
   */
  private static void binderShadowOuterLocal() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident x = lid("x");
    Ident b = lid("b");
    Ident v = lid("v");
    Ident w = lid("w");
    Ident s = lid("s");
    Ident v2 = lid("v2");
    Ident w2 = lid("w2");
    // Inner: case plusAddr# base i of x -> (indexInt8OffAddr# x 0 as INT).
    CaseE innerIdx = readTail(op("indexInt8OffAddr#"),
        List.of(new VarArg(x), new LitArg(intLit("0"))),
        List.of(Rep.INT8), v, Rep.INT8);
    CaseE inner = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), innerIdx)));
    // k: case indexInt8OffAddr# x 0 of v2 -> case +#(b, w2) of s -> s.
    CaseE add = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(b), new VarArg(w2)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    CaseE conv2 = new CaseE(
        new OpE(op("int8ToInt#"), List.of(new VarArg(v2)), List.of(Rep.INT), null),
        localBinder(w2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    CaseE kIdx = new CaseE(
        new OpE(op("indexInt8OffAddr#"),
            List.of(new VarArg(x), new LitArg(intLit("0"))),
            List.of(Rep.INT8), null),
        localBinder(v2, List.of(Rep.INT8)), new AltType("prim", 0, null, Rep.INT8),
        List.of(new Alt("default", null, null, List.of(), conv2)));
    CaseE outer = new CaseE(inner, localBinder(b, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), kIdx)));
    Bind f = new Bind(topBinder(gid(MODULE, "shadouter"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(i, INT), localBinder(x, ADDR)),
            outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: shadow outer");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "shadouter").key());
    String block = "b" + label;
    check("w10a: shadow outer materializes the transient",
        countInvokeAddr(cm, block, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      seg.addr(20).writeInt8Off(0, (byte) 7);
      Info entry = linkEntry(c, "shadouter", 3, List.of("addr", "int", "addr"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10), seg.addr(20)},
          new long[] {5L}, 1_000_000L);
      check("w10a: shadow outer runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: shadow outer preserves x and answers 49", out.fiber().w[0] == 49L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * Read an {@code INT8} at {@code (addr, 0)} widened to {@code INT}, then
   * continue with {@code k}.
   */
  private static CaseE indexRead(Ident addr, Ident raw, Ident wide, Expr k) {
    CaseE conv = new CaseE(
        new OpE(op("int8ToInt#"), List.of(new VarArg(raw)), List.of(Rep.INT), null),
        localBinder(wide, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), k)));
    return new CaseE(
        new OpE(op("indexInt8OffAddr#"), List.of(new VarArg(addr), new LitArg(intLit("0"))),
            List.of(Rep.INT8), null),
        localBinder(raw, List.of(Rep.INT8)), new AltType("prim", 0, null, Rep.INT8),
        List.of(new Alt("default", null, null, List.of(), conv)));
  }

  /**
   * Outer continuation shared by the shadow-escape regressions:
   * {@code add# (indexInt8OffAddr# x 0#) (mul# 100# (indexInt8OffAddr# tmp 0#))}.
   * Reads the outer {@code x} (byte 7) and the inner transient
   * {@code tmp} (byte 42) for {@code 7 + 100 * 42 = 4207}.
   */
  private static Expr shadowSumTail(Ident x, Ident tmp,
      Ident v1, Ident w1, Ident v2, Ident w2, Ident m, Ident s) {
    CaseE add = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(w1), new VarArg(m)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    CaseE mul = new CaseE(
        new OpE(op("*#"), List.of(new VarArg(w2), new LitArg(intLit("100"))), INT, null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    return indexRead(x, v1, w1, indexRead(tmp, v2, w2, mul));
  }

  /**
   * P1: {@code case (case plusAddr# base 5# of x -> x) of tmp -> k} where the
   * inner right-hand side is the bare variable {@code x} (JSTG
   * {@code App(x, [])}) and {@code k} still reads the outer {@code x}.
   * The renamer must rewrite the escaping value to the fresh binder; the
   * run answers {@code 7 + 100 * 42 = 4207}.
   */
  private static void shadowValueEscape() throws Exception {
    Ident base = lid("base");
    Ident x = lid("x");
    Ident tmp = lid("tmp");
    Ident v1 = lid("v1");
    Ident w1 = lid("w1");
    Ident v2 = lid("v2");
    Ident w2 = lid("w2");
    Ident m = lid("m");
    Ident s = lid("s");
    Expr k = shadowSumTail(x, tmp, v1, w1, v2, w2, m, s);
    CaseE inner = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("5"))),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new App(x, List.of()))));
    CaseE outer = new CaseE(inner, localBinder(tmp, ADDR),
        new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), k)));
    Bind f = new Bind(topBinder(gid(MODULE, "shadesc"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(x, ADDR)), outer, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: shadow value escape");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "shadesc").key());
    String block = "b" + label;
    check("w10a: shadow value escape materializes the transient",
        countInvokeAddr(cm, block, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      seg.addr(20).writeInt8Off(0, (byte) 7);
      Info entry = linkEntry(c, "shadesc", 2, List.of("addr", "addr"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10), seg.addr(20)},
          new long[] {}, 1_000_000L);
      check("w10a: shadow value escape runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: shadow value escape answers 7 + 100 * 42", out.fiber().w[0] == 4207L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * P1: {@code case (case plusAddr# base 5# of x -> let f = [x] () ->
   * indexInt8OffAddr# x 0# in f ()) of b -> k} where the thunk captures the
   * transient and {@code k} still reads the outer {@code x}. The thunk
   * boxes its reading (thunks never return an unlifted value); the outer
   * case enters the box and unboxes it. The renamer must rewrite the
   * closure free list and body to the fresh binder; the run answers
   * {@code 7 + 100 * 42 = 4207}.
   */
  private static void shadowClosureCapture() throws Exception {
    Ident base = lid("base");
    Ident x = lid("x");
    Ident f = lid("f");
    Ident tu = lid("tu");
    Ident tv = lid("tv");
    Ident tw = lid("tw");
    Ident v1 = lid("v1");
    Ident w1 = lid("w1");
    Ident w2 = lid("w2");
    Ident m = lid("m");
    Ident s = lid("s");
    // k: case <box> of I# w2 -> add# (indexInt8OffAddr# x 0#) (mul# 100# w2).
    CaseE add = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(w1), new VarArg(m)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    CaseE mul = new CaseE(
        new OpE(op("*#"), List.of(new VarArg(w2), new LitArg(intLit("100"))), INT, null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr k = indexRead(x, v1, w1, mul);
    Expr thunkBody = indexRead(x, tv, tw,
        new ConE(conI(), List.of(new VarArg(tw)), List.of(List.of(Rep.INT))));
    Bind fb = new Bind(localBinder(f, List.of(Rep.LIFTED)),
        new Closure("single-entry", "none", List.of(x), List.of(), thunkBody,
            List.of(Rep.LIFTED), false));
    Expr innerRhs = new LetE(false, false, List.of(fb), new App(f, List.of()));
    CaseE inner = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("5"))),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), innerRhs)));
    CaseE outer = new CaseE(inner, localBinder(tu, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conI(), null, List.of(localBinder(w2, INT)), k)));
    Bind top = new Bind(topBinder(gid(MODULE, "shadcap"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(x, ADDR)), outer, INT, false));
    Constructor box = intBoxCtor();
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(box.id().key(), box), Map.of(), Map.of(),
        new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: shadow closure capture");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label = c.cg().targetLabels().get(gid(MODULE, "shadcap").key());
    String block = "b" + label;
    check("w10a: shadow closure capture materializes the transient",
        countInvokeAddr(cm, block, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, block, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      seg.addr(20).writeInt8Off(0, (byte) 7);
      Info entry = linkEntry(c, "shadcap", 2, List.of("addr", "addr"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10), seg.addr(20)},
          new long[] {}, 1_000_000L);
      check("w10a: shadow closure capture runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: shadow closure capture answers 7 + 100 * 42", out.fiber().w[0] == 4207L,
          "w0=" + out.fiber().w[0]);
    }
  }

  private static Ident conI() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", MODULE);
    m.put("name", "I");
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", MODULE, "d", "I", null, -1);
  }

  private static Constructor intBoxCtor() {
    return new Constructor(conI(), null, 1, 1, List.of(Rep.INT), null);
  }

  /**
   * P1: {@code case (case plusAddr# base 5# of x -> let[R] x = I# 3 in x) of
   * tmp -> k} with the nested group both non-recursive and recursive. The
   * nested binder shadows the transient throughout the group while
   * {@code k} unboxes {@code tmp} and still reads the outer {@code x}
   * (byte 7); both variants answer {@code 7 + 100 * 3 = 307}.
   */
  private static void shadowNestedLet() throws Exception {
    shadowNestedLetRec(false, "shadlet0");
    shadowNestedLetRec(true, "shadlet1");
  }

  private static void shadowNestedLetRec(boolean rec, String entryName) throws Exception {
    Ident base = lid("base");
    Ident x = lid("x");
    Ident tmp = lid("tmp");
    Ident tu = lid("tu");
    Ident v1 = lid("v1");
    Ident w1 = lid("w1");
    Ident w2 = lid("w2");
    Ident m = lid("m");
    Ident s = lid("s");
    String tag = "w10a: shadow nested let rec=" + rec;
    // k: case tmp of I# w2 -> add# (indexInt8OffAddr# x 0#) (mul# 100# w2).
    CaseE add = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(w1), new VarArg(m)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    CaseE mul = new CaseE(
        new OpE(op("*#"), List.of(new VarArg(w2), new LitArg(intLit("100"))), INT, null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    CaseE unbox = new CaseE(new App(tmp, List.of()),
        localBinder(tu, List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
        List.of(new Alt("data", conI(), null, List.of(localBinder(w2, INT)), mul)));
    Expr k = indexRead(x, v1, w1, unbox);
    Bind xb = new Bind(localBinder(x, List.of(Rep.LIFTED)),
        new Closure("single-entry", "none", List.of(), List.of(),
            new ConE(conI(), List.of(new LitArg(intLit("3"))), List.of(List.of(Rep.INT))),
            List.of(Rep.LIFTED), false));
    Expr innerRhs = new LetE(false, rec, List.of(xb), new App(x, List.of()));
    CaseE inner = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("5"))),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), innerRhs)));
    CaseE outer = new CaseE(inner, localBinder(tmp, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), k)));
    Bind top = new Bind(topBinder(gid(MODULE, entryName), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(x, ADDR)), outer, INT, false));
    Constructor box = intBoxCtor();
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(box.id().key(), box), Map.of(), Map.of(),
        new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, tag);
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      seg.addr(20).writeInt8Off(0, (byte) 7);
      Info entry = linkEntry(c, entryName, 2, List.of("addr", "addr"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10), seg.addr(20)},
          new long[] {}, 1_000_000L);
      check(tag + " runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check(tag + " answers 7 + 100 * 3", out.fiber().w[0] == 307L,
          "w0=" + out.fiber().w[0]);
    }
  }

  /**
   * Astra scrutinee-scope: {@code case (case plusAddr# base 5# of x ->
   * case (case plusAddr# base 6# of x -> x) of tmp2 -> x) of tmp -> k}.
   * Freshening the inner scrutinee ({@code base + 6}, byte 43) must not
   * leak its {@code x} mapping into the enclosing {@code tmp2 -> x}
   * alternative (which must keep the {@code base + 5} address, byte 42).
   * With outer {@code x} at byte 7, {@code k = read8 x + 100 * read8 tmp}
   * answers {@code 7 + 100 * 42 = 4207}; extending {@code k} with an extra
   * {@code base + 6} read ({@code tmp2}, byte 43) answers
   * {@code 7 + 100 * 42 + 10000 * 43 = 434207}.
   */
  private static void scrutineeScopeLeak() throws Exception {
    Ident base = lid("base");
    Ident x = lid("x");
    Ident tmp = lid("tmp");
    Ident tmp2 = lid("tmp2");
    Ident v1 = lid("v1");
    Ident w1 = lid("w1");
    Ident v2 = lid("v2");
    Ident w2 = lid("w2");
    Ident m = lid("m");
    Ident s = lid("s");
    Ident v3 = lid("v3");
    Ident w3 = lid("w3");
    Ident n = lid("n");
    Ident f = lid("f");
    // Inner: case plusAddr# base 6# of x -> x (bare-variable return).
    CaseE inner2 = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("6"))),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new App(x, List.of()))));
    // Mid: case <inner2> of tmp2 -> x (x is the base+5 binder below).
    CaseE mid = new CaseE(inner2, localBinder(tmp2, ADDR),
        new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new App(x, List.of()))));
    // Scrutinee: case plusAddr# base 5# of x -> mid.
    CaseE scrut = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("5"))),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), mid)));
    Expr k = shadowSumTail(x, tmp, v1, w1, v2, w2, m, s);
    CaseE outer = new CaseE(scrut, localBinder(tmp, ADDR),
        new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), k)));
    // Extended tail: x + 100 * tmp + 10000 * tmp2, with tmp2 bound by a
    // trailing base+6 case in the continuation (byte 43).
    CaseE addFinal = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(s), new VarArg(n)), INT, null),
        localBinder(f, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(f, List.of()))));
    CaseE mulN = new CaseE(
        new OpE(op("*#"), List.of(new VarArg(w3), new LitArg(intLit("10000"))), INT, null),
        localBinder(n, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), addFinal)));
    Expr afterS = indexRead(tmp2, v3, w3, mulN);
    CaseE addS = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(w1), new VarArg(m)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), afterS)));
    CaseE mulM = new CaseE(
        new OpE(op("*#"), List.of(new VarArg(w2), new LitArg(intLit("100"))), INT, null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), addS)));
    Expr k3 = indexRead(x, v1, w1, indexRead(tmp, v2, w2, mulM));
    CaseE plus6 = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("6"))),
            List.of(Rep.ADDR), null),
        localBinder(tmp2, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), k3)));
    // Rebuild the scrutinee shape for the second entry (JSTG trees are
    // immutable, but keep the two entries structurally independent).
    CaseE inner2b = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("6"))),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new App(x, List.of()))));
    CaseE midb = new CaseE(inner2b, localBinder(tmp2, ADDR),
        new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), new App(x, List.of()))));
    CaseE scrutb = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new LitArg(intLit("5"))),
            List.of(Rep.ADDR), null),
        localBinder(x, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), midb)));
    CaseE outerb = new CaseE(scrutb, localBinder(tmp, ADDR),
        new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), plus6)));
    Bind f1 = new Bind(topBinder(gid(MODULE, "shadscrut"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(x, ADDR)), outer, INT, false));
    Bind f2 = new Bind(topBinder(gid(MODULE, "shadscrut3"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(base, ADDR), localBinder(x, ADDR)), outerb, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f1, f2))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: scrutinee scope");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int label1 = c.cg().targetLabels().get(gid(MODULE, "shadscrut").key());
    String block1 = "b" + label1;
    check("w10a: scrutinee scope materializes the transients",
        countInvokeAddr(cm, block1, "plus") == 2,
        "plus calls=" + countInvokeAddr(cm, block1, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.addr(15).writeInt8Off(0, (byte) 42);
      seg.addr(16).writeInt8Off(0, (byte) 43);
      seg.addr(20).writeInt8Off(0, (byte) 7);
      Info entry = linkEntry(c, "shadscrut", 2, List.of("addr", "addr"), List.of("int"));
      RunOutcome out = runToDone(entry, new Object[] {seg.addr(10), seg.addr(20)},
          new long[] {}, 1_000_000L);
      check("w10a: scrutinee scope runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10a: scrutinee scope answers 7 + 100 * 42", out.fiber().w[0] == 4207L,
          "w0=" + out.fiber().w[0]);
      Info entry3 = linkEntry(c, "shadscrut3", 2, List.of("addr", "addr"), List.of("int"));
      RunOutcome out3 = runToDone(entry3, new Object[] {seg.addr(10), seg.addr(20)},
          new long[] {}, 1_000_000L);
      check("w10a: scrutinee scope 3 runs to DONE", out3.status() == Abi.DONE,
          "status=" + out3.status() + " fault=" + out3.fiber().faultMessage());
      check("w10a: scrutinee scope answers 7 + 100 * 42 + 10000 * 43",
          out3.fiber().w[0] == 434207L, "w0=" + out3.fiber().w[0]);
    }
  }

  // ---------------------------------------------------------- P2 exhaustive parity

  /** Reflective read of {@code Codegen.SCALAR_PLUS_ADDR} (private contract). */
  @SuppressWarnings("unchecked")
  private static Map<String, int[]> scalarPlusAddrKeys() throws Exception {
    Field f = Codegen.class.getDeclaredField("SCALAR_PLUS_ADDR");
    f.setAccessible(true);
    return (Map<String, int[]>) f.get(null);
  }

  private static boolean isWriteSpec(Primops.Spec spec) {
    return spec.arity() == 4 && spec.results() == 1
        && spec.resultReps().get(0) == Rep.VOID;
  }

  private static boolean isTwoAddrSpec(Primops.Spec spec) {
    return spec.arity() == 2 && spec.argReps().size() == 2
        && spec.argReps().get(0) == Rep.ADDR && spec.argReps().get(1) == Rep.ADDR;
  }

  /** Raw (unconverted) tail: {@code case OP(..) of v -> v} with the natural rep. */
  private static CaseE rawTail(Op op, List<Arg> args, Rep resRep, Ident v) {
    return new CaseE(new OpE(op, args, List.of(resRep), null),
        localBinder(v, List.of(resRep)), new AltType("prim", 0, null, resRep),
        List.of(new Alt("default", null, null, List.of(), new App(v, List.of()))));
  }

  /**
   * P2: every key in {@code Codegen.SCALAR_PLUS_ADDR} (including
   * {@code writeWideCharOffAddr#} and the {@code Float#}/{@code Double#}
   * rows) compiles through the fused emitter — zero {@code Addr.plus}
   * calls — passes the bytecode verifiers, and executes bit-identically
   * to unfused lowering of the same op (transient forced with a total
   * {@code remAddr#} use) on a native buffer.
   */
  private static void scalarPlusParityExhaustive() throws Exception {
    Map<String, int[]> plusMap = scalarPlusAddrKeys();
    List<String> names = new ArrayList<>(plusMap.keySet());
    Collections.sort(names);
    check("w10a: parity map is non-empty", !names.isEmpty(), "empty SCALAR_PLUS_ADDR");
    check("w10a: parity covers writeWideCharOffAddr#",
        plusMap.containsKey("writeWideCharOffAddr#"), "key missing from map");
    int covered = 0;
    for (String name : names) {
      Primops.Spec spec = Primops.specOrNull(name);
      if (spec == null) {
        check("w10a: parity " + name + " has a spec", false, "no Primops spec");
        continue;
      }
      int[] positions = plusMap.get(name);
      if (isWriteSpec(spec)) {
        parityWriteOp(name, spec);
        covered++;
      } else if (isTwoAddrSpec(spec)) {
        for (int p : positions) {
          parityCompareOrMinus(name, spec, p);
        }
        covered++;
      } else {
        parityReadOp(name, spec);
        covered++;
      }
    }
    check("w10a: parity covered 100% of keys", covered == names.size(),
        covered + "/" + names.size());
  }

  private static void parityReadOp(String name, Primops.Spec spec) throws Exception {
    boolean stateful = spec.arity() == 3;
    Rep resRep = stateful ? spec.resultReps().get(1) : spec.resultReps().get(0);
    Ident base = lid("base");
    Ident delta = lid("delta");
    Ident off = lid("off");
    Ident r = lid("r");
    Ident v = lid("v");
    Ident t = lid("t");
    Ident st = voidToken(MODULE, "st");
    List<Arg> fusedArgs = stateful
        ? List.of(new VarArg(r), new VarArg(off), stateTok(st))
        : List.of(new VarArg(r), new VarArg(off));
    CaseE fusedBody = rawTail(op(name), fusedArgs, resRep, v);
    CaseE fused = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(delta)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), fusedBody)));
    // Unfused twin: a total remAddr# use of r refuses fusion, so the
    // transient materializes and the op lowers through the generic path.
    CaseE unfusedInner = rawTail(op(name), fusedArgs, resRep, v);
    CaseE force = new CaseE(
        new OpE(op("remAddr#"), List.of(new VarArg(r), new VarArg(off)),
            List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), unfusedInner)));
    CaseE unfused = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(delta)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), force)));
    List<Binder> formals =
        List.of(localBinder(base, ADDR), localBinder(delta, INT), localBinder(off, INT));
    Bind ff = new Bind(topBinder(gid(MODULE, "rf"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(), formals, fused, List.of(resRep), false));
    Bind uf = new Bind(topBinder(gid(MODULE, "ru"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(), formals, unfused, List.of(resRep), false));
    Map<String, External> externals =
        stateful ? Map.of(st.key(), new External(st, 0, "", "", List.of(), false)) : Map.of();
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(ff, uf))),
        Map.of(), Map.of(), externals, new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: parity " + name);
    ClassModel cm = ClassFile.of().parse(c.bytes());
    String fusedBlock = "b" + c.cg().targetLabels().get(gid(MODULE, "rf").key());
    String unfusedBlock = "b" + c.cg().targetLabels().get(gid(MODULE, "ru").key());
    check("w10a: parity " + name + " fuses with no transient",
        countInvokeAddr(cm, fusedBlock, "plus") == 0,
        "plus calls=" + countInvokeAddr(cm, fusedBlock, "plus"));
    check("w10a: parity " + name + " unfused twin materializes",
        countInvokeAddr(cm, unfusedBlock, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, unfusedBlock, "plus"));
    String resDiag = resRep.diagnosticName();
    try (NativeSegment segF = new NativeSegment(64); NativeSegment segU = new NativeSegment(64)) {
      parityFill(segF);
      parityFill(segU);
      Info fe = linkEntry(c, "rf", 3, List.of("addr", "int", "int"), List.of(resDiag));
      RunOutcome fo = runToDone(fe, new Object[] {segF.addr(8)}, new long[] {4L, 2L},
          1_000_000L);
      Info ue = linkEntry(c, "ru", 3, List.of("addr", "int", "int"), List.of(resDiag));
      RunOutcome uo = runToDone(ue, new Object[] {segU.addr(8)}, new long[] {4L, 2L},
          1_000_000L);
      check("w10a: parity " + name + " fused runs to DONE", fo.status() == Abi.DONE,
          "status=" + fo.status() + " fault=" + fo.fiber().faultMessage());
      check("w10a: parity " + name + " unfused runs to DONE", uo.status() == Abi.DONE,
          "status=" + uo.status() + " fault=" + uo.fiber().faultMessage());
      check("w10a: parity " + name + " bit-identical", fo.fiber().w[0] == uo.fiber().w[0],
          "fused=" + fo.fiber().w[0] + " unfused=" + uo.fiber().w[0]);
    }
  }

  private static void parityWriteOp(String name, Primops.Spec spec) throws Exception {
    Rep valRep = spec.argReps().get(2);
    Ident base = lid("base");
    Ident delta = lid("delta");
    Ident off = lid("off");
    Ident val = lid("val");
    Ident r = lid("r");
    Ident s = lid("s");
    Ident t = lid("t");
    Ident st = voidToken(MODULE, "st");
    List<Arg> writeArgs =
        List.of(new VarArg(r), new VarArg(off), new VarArg(val), stateTok(st));
    CaseE fusedWrite = new CaseE(
        new OpE(op(name), writeArgs, List.of(), null),
        new Binder(s, List.of(), false), new AltType("multi", 2, null, null),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    CaseE fused = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(delta)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), fusedWrite)));
    CaseE unfusedWrite = new CaseE(
        new OpE(op(name), writeArgs, List.of(), null),
        new Binder(s, List.of(), false), new AltType("multi", 2, null, null),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    CaseE force = new CaseE(
        new OpE(op("remAddr#"), List.of(new VarArg(r), new VarArg(off)),
            List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), unfusedWrite)));
    CaseE unfused = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(delta)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), force)));
    List<Binder> formals = List.of(localBinder(base, ADDR), localBinder(delta, INT),
        localBinder(off, INT), localBinder(val, List.of(valRep)));
    Bind ff = new Bind(topBinder(gid(MODULE, "rf"),
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(), formals, fused, INT, false));
    Bind uf = new Bind(topBinder(gid(MODULE, "ru"),
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(), formals, unfused, INT, false));
    Map<String, External> externals =
        Map.of(st.key(), new External(st, 0, "", "", List.of(), false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(ff, uf))),
        Map.of(), Map.of(), externals, new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w10a: parity " + name);
    ClassModel cm = ClassFile.of().parse(c.bytes());
    String fusedBlock = "b" + c.cg().targetLabels().get(gid(MODULE, "rf").key());
    String unfusedBlock = "b" + c.cg().targetLabels().get(gid(MODULE, "ru").key());
    check("w10a: parity " + name + " fuses with no transient",
        countInvokeAddr(cm, fusedBlock, "plus") == 0,
        "plus calls=" + countInvokeAddr(cm, fusedBlock, "plus"));
    check("w10a: parity " + name + " unfused twin materializes",
        countInvokeAddr(cm, unfusedBlock, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, unfusedBlock, "plus"));
    long valBits = 0x0102030405060708L;
    List<String> argReps =
        List.of("addr", "int", "int", valRep.diagnosticName());
    try (NativeSegment segF = new NativeSegment(64); NativeSegment segU = new NativeSegment(64)) {
      parityFill(segF);
      parityFill(segU);
      Info fe = linkEntry(c, "rf", 4, argReps, List.of("int"));
      RunOutcome fo = runToDone(fe, new Object[] {segF.addr(8)}, new long[] {4L, 2L, valBits},
          1_000_000L);
      Info ue = linkEntry(c, "ru", 4, argReps, List.of("int"));
      RunOutcome uo = runToDone(ue, new Object[] {segU.addr(8)}, new long[] {4L, 2L, valBits},
          1_000_000L);
      check("w10a: parity " + name + " fused write runs to DONE", fo.status() == Abi.DONE,
          "status=" + fo.status() + " fault=" + fo.fiber().faultMessage());
      check("w10a: parity " + name + " unfused write runs to DONE", uo.status() == Abi.DONE,
          "status=" + uo.status() + " fault=" + uo.fiber().faultMessage());
      check("w10a: parity " + name + " write answers 0",
          fo.fiber().w[0] == 0L && uo.fiber().w[0] == 0L,
          "fused=" + fo.fiber().w[0] + " unfused=" + uo.fiber().w[0]);
      byte[] bf = new byte[64];
      byte[] bu = new byte[64];
      for (int k = 0; k < 64; k++) {
        bf[k] = segF.addr(k).readInt8Off(0);
        bu[k] = segU.addr(k).readInt8Off(0);
      }
      check("w10a: parity " + name + " memory bit-identical",
          java.util.Arrays.equals(bf, bu), "diverge at " + firstMismatch(bf, bu));
    }
  }

  private static void parityCompareOrMinus(String name, Primops.Spec spec, int fusedPos)
      throws Exception {
    Ident base = lid("base");
    Ident delta = lid("delta");
    Ident other = lid("other");
    Ident r = lid("r");
    Ident v = lid("v");
    Ident t = lid("t");
    List<Arg> cmpArgs = fusedPos == 0
        ? List.of(new VarArg(r), new VarArg(other))
        : List.of(new VarArg(other), new VarArg(r));
    CaseE fusedBody = rawTail(op(name), cmpArgs, Rep.INT, v);
    CaseE fused = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(delta)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), fusedBody)));
    CaseE unfusedBody = rawTail(op(name), cmpArgs, Rep.INT, v);
    CaseE force = new CaseE(
        new OpE(op("remAddr#"), List.of(new VarArg(r), new VarArg(delta)),
            List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), unfusedBody)));
    CaseE unfused = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(delta)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), force)));
    List<Binder> formals = List.of(localBinder(base, ADDR), localBinder(delta, INT),
        localBinder(other, ADDR));
    Bind ff = new Bind(topBinder(gid(MODULE, "rf"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(), formals, fused, INT, false));
    Bind uf = new Bind(topBinder(gid(MODULE, "ru"), List.of(Rep.UNLIFTED, Rep.INT, Rep.INT)),
        new Closure("reentrant", "none", List.of(), formals, unfused, INT, false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(ff, uf))),
        Map.of(), Map.of(), Map.of(), new Interface("x".repeat(32), Map.of()));
    String tag = "w10a: parity " + name + "@" + fusedPos;
    Compiled c = compileDoc(doc);
    verifyBytes(c, tag);
    ClassModel cm = ClassFile.of().parse(c.bytes());
    String fusedBlock = "b" + c.cg().targetLabels().get(gid(MODULE, "rf").key());
    String unfusedBlock = "b" + c.cg().targetLabels().get(gid(MODULE, "ru").key());
    check(tag + " fuses with no transient",
        countInvokeAddr(cm, fusedBlock, "plus") == 0,
        "plus calls=" + countInvokeAddr(cm, fusedBlock, "plus"));
    check(tag + " unfused twin materializes",
        countInvokeAddr(cm, unfusedBlock, "plus") == 1,
        "plus calls=" + countInvokeAddr(cm, unfusedBlock, "plus"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Info fe = linkEntry(c, "rf", 3, List.of("addr", "int", "addr"), List.of("int"));
      RunOutcome fo = runToDone(fe, new Object[] {seg.addr(8), seg.addr(40)},
          new long[] {8L}, 1_000_000L);
      Info ue = linkEntry(c, "ru", 3, List.of("addr", "int", "addr"), List.of("int"));
      RunOutcome uo = runToDone(ue, new Object[] {seg.addr(8), seg.addr(40)},
          new long[] {8L}, 1_000_000L);
      check(tag + " fused runs to DONE", fo.status() == Abi.DONE,
          "status=" + fo.status() + " fault=" + fo.fiber().faultMessage());
      check(tag + " unfused runs to DONE", uo.status() == Abi.DONE,
          "status=" + uo.status() + " fault=" + uo.fiber().faultMessage());
      check(tag + " bit-identical", fo.fiber().w[0] == uo.fiber().w[0],
          "fused=" + fo.fiber().w[0] + " unfused=" + uo.fiber().w[0]);
    }
  }

  /** High-bit-set setup bytes so sign/zero-extension mismatches are visible. */
  private static void parityFill(NativeSegment seg) {
    for (int k = 0; k < 64; k++) {
      seg.addr(k).writeInt8Off(0, (byte) (0x80 + k));
    }
  }

}
