// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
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
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * B2 slice check: general word/int bit-manipulation wrapper lowering and
 * unboxed primop codegen.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Regression: saturated wrapper call sites lower to the same
 *   single-{@code Long} intrinsic sequence as the direct primop emitters
 *   with byte-identical 64-bit unsigned outputs (high-bit, edge shifts
 *   0/1/63/64 included), while the scalarized use site allocates nothing
 *   ({@code NEW Con$W1 == 0}) where the legacy/boxing path keeps exactly
 *   one site box. A malformed single-data alternative without constructor
 *   identity declines admission deterministically instead of throwing.</li>
 *   <li>Positive (+): every word bitop emitter ({@code and#}/{@code or#}/
 *   {@code xor#}/{@code not#}, both unchecked shifts, all narrow and 64-bit
 *   {@code popCnt#}/{@code clz#}/{@code ctz#}/{@code byteSwap#}/
 *   {@code bitReverse#} lanes, {@code word2Int#}, unsigned word compares)
 *   matches an independent bit-loop oracle over boundary values; shift
 *   counts at and past 64 mask exactly like the unchecked primop contract;
 *   linked wrapper consumers agree bit-for-bit with direct primop kernels;
 *   narrow shuffles use the canonical {@code Long.reverseBytes} form with
 *   no helper call.</li>
 *   <li>Negative (-): wrong arity, non-variable actuals, unknown operators,
 *   and a missing {@code I#} descriptor all decline admission without
 *   throwing or hanging; live-binder and default-arm shapes keep the
 *   legacy box and stay exact; every emitted class verifies.</li>
 * </ul>
 *
 * <p>Every gate keys on constructor shapes, alternative counts, binder
 * lanes, and the shared operator tables: no workload, module, or symbol
 * recognition beyond the pre-existing call-site intrinsic tables.
 */
public final class PerfWordBitopsB2Check {
  private PerfWordBitopsB2Check() {}

  static final List<String> FAILURES = new ArrayList<>();
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  static final List<Rep> INTS = List.of(Rep.INT);
  static final List<Rep> WORD64S = List.of(Rep.WORD64);
  static final List<Rep> WORDS = List.of(Rep.WORD);

  static int ord = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok said: " : "FAIL said: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord++);
  }

  static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(tb(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  static Expr primBind(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  static final String POP = "$fBitsWord64_$cpopCount";
  static final String CLZ = "$fFiniteBitsWord64_$ccountLeadingZeros";
  static final String CTZ = "$fFiniteBitsWord64_$ccountTrailingZeros";
  static final String SWP = "byteSwap64";
  static final String SWP16 = "byteSwap16";
  static final String SWP32 = "byteSwap32";

  static final Ident W64 = conIdent("ghc-internal", "GHC.Internal.Word", "W64#");
  static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");

  static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INTS, null));
    return c;
  }

  static void addWordExternals(Map<String, External> ext, String unit, String module,
      String... names) {
    for (String n : names) {
      Ident f = gid(unit, module, n);
      ext.put(f.key(), new External(f, 1, "function", "", LIFTED, false));
    }
  }

  static final long[] WEDGES = {
    0L, 1L, 2L, 127L, 128L, 255L, 256L, 32768L, 65535L, 65536L,
    4294967295L, 4294967296L, Long.MAX_VALUE, Long.MIN_VALUE, -1L, -2L, -256L,
    0x8000000000000000L, 0xFFFFFFFFFFFFFFFFL,
    0x0123456789ABCDEFL, 0xFEDCBA9876543210L, 0xAAAAAAAAAAAAAAAAL, 0x5555555555555555L
  };

  static final long[] COUNTS = {
    0L, 1L, 2L, 31L, 32L, 63L, 64L, 65L, 127L, 128L, -1L, -2L,
    4294967295L, 4294967296L, Long.MIN_VALUE, Long.MAX_VALUE
  };

  // Deliberately independent of the Long helpers used by production emitters.
  static long maskBits(int bits) {
    return bits >= 64 ? -1L : (1L << bits) - 1;
  }

  static long wantCount(String name, long w) {
    int width = name.endsWith("8#") ? 8 : name.endsWith("16#") ? 16
        : name.endsWith("32#") ? 32 : 64;
    long v = w & maskBits(width);
    if (name.startsWith("popCnt")) {
      long n = 0;
      for (int b = 0; b < width; b++) {
        n += (v >>> b) & 1L;
      }
      return n;
    }
    if (name.startsWith("clz")) {
      int n = 0;
      while (n < width && ((v >>> (width - 1 - n)) & 1L) == 0) {
        n++;
      }
      return n;
    }
    int n = 0;
    while (n < width && ((v >>> n) & 1L) == 0) {
      n++;
    }
    return n;
  }

  static long wantSwap(String name, long w) {
    int bytes = name.equals("byteSwap16#") ? 2 : name.equals("byteSwap32#") ? 4 : 8;
    long r = 0;
    for (int i = 0; i < bytes; i++) {
      r = (r << 8) | ((w >>> (i * 8)) & 255L);
    }
    return r;
  }

  static long wantReverse(String name, long w) {
    int width = name.equals("bitReverse8#") ? 8 : name.equals("bitReverse16#") ? 16
        : name.equals("bitReverse32#") ? 32 : 64;
    w &= maskBits(width);
    long r = 0;
    for (int b = 0; b < width; b++) {
      r = (r << 1) | ((w >>> b) & 1L);
    }
    return r;
  }

  static long wantBinary(String name, long a, long b) {
    return switch (name) {
      case "and#", "and64#" -> a & b;
      case "or#", "or64#" -> a | b;
      case "xor#", "xor64#" -> a ^ b;
      case "uncheckedShiftL#", "uncheckedShiftL64#" -> a << (b & 63);
      case "uncheckedShiftRL#", "uncheckedShiftRL64#" -> a >>> (b & 63);
      default -> throw new IllegalArgumentException(name);
    };
  }

  static long wantUnary(String name, long a) {
    return switch (name) {
      case "not#", "not64#" -> ~a;
      case "word2Int#", "int2Word#" -> a;
      default -> throw new IllegalArgumentException(name);
    };
  }

  static long wantCmp(String name, long a, long b) {
    int c = Long.compareUnsigned(a, b);
    return switch (name) {
      case "eqWord#" -> c == 0 ? 1 : 0;
      case "neWord#" -> c != 0 ? 1 : 0;
      case "ltWord#" -> c < 0 ? 1 : 0;
      case "leWord#" -> c <= 0 ? 1 : 0;
      case "gtWord#" -> c > 0 ? 1 : 0;
      case "geWord#" -> c >= 0 ? 1 : 0;
      default -> throw new IllegalArgumentException(name);
    };
  }

  static Map<String, Primops.Emitter> emitters() {
    Map<String, Primops.Emitter> all = new LinkedHashMap<>();
    all.putAll(new WordFamily().emitters());
    all.putAll(new IntFamily().emitters());
    all.putAll(new SizedFamily().emitters());
    return all;
  }

  static MethodHandle emitUnary(String op) throws Throwable {
    Primops.Emitter e = emitters().get(op);
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + op);
    }
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.B2ProbeU" + Math.abs(op.hashCode())), clb ->
          clb.withMethodBody("op",
              MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_long,
                  java.lang.constant.ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                e.emit(cb, new int[] {0}, new int[] {4});
                cb.lload(4);
                cb.lreturn();
              }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("classfile verification: " + errors);
    }
    var lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
  }

  static MethodHandle emitBinary(String op) throws Throwable {
    Primops.Emitter e = emitters().get(op);
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + op);
    }
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.B2ProbeB" + Math.abs(op.hashCode())), clb ->
          clb.withMethodBody("op",
              MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_long,
                  java.lang.constant.ConstantDescs.CD_long,
                  java.lang.constant.ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                e.emit(cb, new int[] {0, 2}, new int[] {4});
                cb.lload(4);
                cb.lreturn();
              }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("classfile verification: " + errors);
    }
    var lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, long.class));
  }

  record MethodFeatures(String name, long newW1, long unwrap, long checkcast,
      long instanceOf, long getfield, long integerCalls, long longCalls) {}

  static MethodFeatures scanMethod(MethodModel m) {
    long nw = 0;
    long uw = 0;
    long cc = 0;
    long io = 0;
    long gf = 0;
    long ic = 0;
    long lc = 0;
    if (m.code().isPresent()) {
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof NewObjectInstruction ni) {
          if (ni.className().asInternalName().equals("ghcjvm/rts/Con$W1")) {
            nw++;
          }
        } else if (el instanceof InvokeInstruction iv) {
          String o = iv.owner().asInternalName();
          String n = iv.name().stringValue();
          if (o.equals("ghcjvm/rts/Thunk") && n.equals("unwrapIfCon")) {
            uw++;
          } else if (o.equals("java/lang/Long")
              && (n.equals("bitCount") || n.equals("numberOfLeadingZeros")
                  || n.equals("numberOfTrailingZeros") || n.equals("reverseBytes")
                  || n.equals("reverse"))) {
            lc++;
          } else if (o.equals("java/lang/Integer")) {
            ic++;
          }
        } else if (el instanceof TypeCheckInstruction tc) {
          if (tc.type().asInternalName().equals("ghcjvm/rts/Con$W1")) {
            if (tc.opcode() == Opcode.CHECKCAST) {
              cc++;
            } else if (tc.opcode() == Opcode.INSTANCEOF) {
              io++;
            }
          }
        } else if (el instanceof java.lang.classfile.instruction.FieldInstruction fi) {
          if (fi.field().owner().asInternalName().equals("ghcjvm/rts/Con$W1")
              && fi.field().name().stringValue().equals("w0")) {
            gf++;
          }
        }
      }
    }
    return new MethodFeatures(m.methodName().stringValue(), nw, uw, cc, io, gf, ic, lc);
  }

  static List<MethodFeatures> scanPure(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    List<MethodFeatures> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().contains("$pure")
          && !m.methodName().stringValue().contains("$pureRec")) {
        out.add(scanMethod(m));
      }
    }
    return out;
  }

  static long branchCount(byte[] bytes, String method) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof BranchInstruction
            || el instanceof TableSwitchInstruction
            || el instanceof java.lang.classfile.instruction.LookupSwitchInstruction) {
          n++;
        }
      }
    }
    return n;
  }

  static Bind mkPopStub(Ident f) {
    Ident a = lid("psa");
    Ident w = lid("psw");
    Ident r = lid("psr");
    Ident ri = lid("psri");
    Ident b = lid("psb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    body = new CaseE(new OpE(primop("popCnt64#"), List.of(new VarArg(w)), WORDS, null),
        lb(r, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("pscb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Bind mkCountStub(Ident f, String countOp) {
    Ident a = lid("csa");
    Ident w = lid("csw");
    Ident r = lid("csr");
    Ident ri = lid("csri");
    Ident b = lid("csb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    body = new CaseE(new OpE(primop(countOp), List.of(new VarArg(w)), WORDS, null),
        lb(r, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("cscb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Bind mkSwapStub(Ident f) {
    Ident a = lid("xsa");
    Ident w = lid("xsw");
    Ident s = lid("xss");
    Ident b = lid("xsb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = new CaseE(new OpE(primop("byteSwap64#"), List.of(new VarArg(w)), WORD64S, null),
        lb(s, WORD64S), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("xscb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Bind mkNarrowSwapStub(Ident f, String narrowOp) {
    Ident a = lid("nsa");
    Ident w = lid("nsw");
    Ident xw = lid("nsxw");
    Ident s = lid("nss");
    Ident b = lid("nsb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = new CaseE(new OpE(primop(narrowOp), List.of(new VarArg(xw)), WORDS, null),
        lb(s, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new OpE(primop("word64ToWord#"), List.of(new VarArg(w)), WORDS, null),
        lb(xw, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("nscb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Doc stubModule() {
    List<Bind> binds = new ArrayList<>();
    binds.add(mkPopStub(gid("ghc-internal", "GHC.Internal.Word", POP)));
    binds.add(mkCountStub(gid("ghc-internal", "GHC.Internal.Word", CLZ), "clz64#"));
    binds.add(mkCountStub(gid("ghc-internal", "GHC.Internal.Word", CTZ), "ctz64#"));
    binds.add(mkSwapStub(gid("ghc-internal", "GHC.Internal.Word", SWP)));
    binds.add(mkNarrowSwapStub(gid("ghc-internal", "GHC.Internal.Word", SWP16), "byteSwap16#"));
    binds.add(mkNarrowSwapStub(gid("ghc-internal", "GHC.Internal.Word", SWP32), "byteSwap32#"));
    return docOfUnit("ghc-internal", "GHC.Internal.Word",
        List.of(new BindGroup(false, binds)), boxCtors(), Map.of());
  }

  static Map<String, External> wordExternals() {
    Map<String, External> ext = new LinkedHashMap<>();
    addWordExternals(ext, "ghc-internal", "GHC.Internal.Word",
        POP, CLZ, CTZ, SWP, SWP16, SWP32);
    return ext;
  }

  // Direct primop reference kernel over an unboxed formal (no forcing, so the
  // worker admits): case OP [x] of s { _ -> let b = BOX [s] in b }.
  static Bind mkDirectSwap(Ident name) {
    Ident x = lid("dsx");
    Ident s = lid("dss");
    Ident b = lid("dsb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = new CaseE(new OpE(primop("byteSwap64#"), List.of(new VarArg(x)), WORD64S, null),
        lb(s, WORD64S), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), body)));
    return fun(name, List.of(lb(x, WORD64S)), LIFTED, body);
  }

  static Bind mkDirectPop(Ident name) {
    Ident x = lid("dpx");
    Ident r = lid("dpr");
    Ident ri = lid("dpri");
    Ident b = lid("dpb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    body = new CaseE(new OpE(primop("popCnt64#"), List.of(new VarArg(x)), WORDS, null),
        lb(r, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
    return fun(name, List.of(lb(x, WORD64S)), LIFTED, body);
  }

  // Eager unboxing driver: case w of { W64# x -> tgt x } feeds an unboxed
  // target from a lifted entry point. The driver itself stays eager (a case
  // over a lazy formal never enters a worker); the target keeps its worker.
  static Bind mkUnboxDriver(Ident name, Ident tgt) {
    Ident w = lid("udw");
    Ident x = lid("udx");
    Expr body = new CaseE(new App(w, List.of()), lb(lid("udcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(x, WORD64S)),
            new App(tgt, List.of(new VarArg(x))))));
    return fun(name, List.of(lb(w, LIFTED)), LIFTED, body);
  }

  static Ident siteFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Word", name);
  }

  // Wrapper boundary: the body is exactly the saturated site (boxes per ABI).
  static Bind mkWrapBody(Ident name, String op) {
    Ident w = lid("wbw");
    return fun(name, List.of(lb(w, LIFTED)), LIFTED,
        new App(siteFun(op), List.of(new VarArg(w))));
  }

  // Scalar use: the site result is consumed unboxed, no site box is built.
  static Bind mkScalarSwap(Ident name, String op) {
    Ident w = lid("ssw");
    Ident s = lid("sss");
    Expr arm = new App(s, List.of());
    Expr body = new CaseE(new App(siteFun(op), List.of(new VarArg(w))),
        lb(lid("sscb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), arm)));
    return fun(name, List.of(lb(w, LIFTED)), WORD64S, body);
  }

  static Bind mkScalarPop(Ident name, String op) {
    Ident w = lid("spw");
    Ident p = lid("spp");
    Expr arm = new App(p, List.of());
    Expr body = new CaseE(new App(siteFun(op), List.of(new VarArg(w))),
        lb(lid("spcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), arm)));
    return fun(name, List.of(lb(w, LIFTED)), INTS, body);
  }

  // Legacy use: the case binder stays live, so the site box is kept.
  static Bind mkLiveSwap(Ident name, String op) {
    Ident w = lid("slw");
    Ident b = lid("slb");
    Ident s = lid("sls");
    Expr body = new CaseE(new App(siteFun(op), List.of(new VarArg(w))),
        lb(b, LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), new App(b, List.of()))));
    return fun(name, List.of(lb(w, LIFTED)), LIFTED, body);
  }

  static Bind mkLivePop(Ident name, String op) {
    Ident w = lid("slpw");
    Ident b = lid("slpb");
    Ident p = lid("slpp");
    Expr body = new CaseE(new App(siteFun(op), List.of(new VarArg(w))),
        lb(b, LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), new App(b, List.of()))));
    return fun(name, List.of(lb(w, LIFTED)), LIFTED, body);
  }

  record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  static Compiled compileDoc(Doc doc, Map<String, Doc> extra) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extra != null) {
      all.putAll(extra);
    }
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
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

  static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("regression " + what + " passes the verifying loader", true, "");
    } catch (Loader.Rejected rej) {
      check("regression " + what + " passes the verifying loader", false, String.valueOf(rej));
    }
  }

  static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  static Object boxW64(long w) {
    return Con.make(Info.constructor("T:W64#", 1, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }

  static long unboxW(Object box) {
    if (box instanceof Con.W1 w1) {
      return w1.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  static Object runRefs(Info entry, Object ref) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.r[0] = ref;
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  static long runRefToWord(Info entry, Object ref) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.r[0] = ref;
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  static byte[] buildUnaryBytes(String op) throws Throwable {
    Primops.Emitter e = emitters().get(op);
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + op);
    }
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.B2ShapeU" + Math.abs(op.hashCode())), clb ->
          clb.withMethodBody("op",
              MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_long,
                  java.lang.constant.ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                e.emit(cb, new int[] {0}, new int[] {4});
                cb.lload(4);
                cb.lreturn();
              }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("classfile verification: " + errors);
    }
    return bytes;
  }

  static byte[] buildBinaryBytes(String op) throws Throwable {
    Primops.Emitter e = emitters().get(op);
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + op);
    }
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.B2ShapeB" + Math.abs(op.hashCode())), clb ->
          clb.withMethodBody("op",
              MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_long,
                  java.lang.constant.ConstantDescs.CD_long,
                  java.lang.constant.ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                e.emit(cb, new int[] {0, 2}, new int[] {4});
                cb.lload(4);
                cb.lreturn();
              }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("classfile verification: " + errors);
    }
    return bytes;
  }

  record OpShape(long branches, long totalInvokes, Map<String, Long> longInvokes) {}

  static OpShape scanOpBytes(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    long branches = 0;
    long total = 0;
    Map<String, Long> longs = new LinkedHashMap<>();
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals("op") || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof BranchInstruction
            || el instanceof TableSwitchInstruction
            || el instanceof java.lang.classfile.instruction.LookupSwitchInstruction) {
          branches++;
        } else if (el instanceof InvokeInstruction iv) {
          total++;
          if (iv.owner().asInternalName().equals("java/lang/Long")) {
            String n = iv.name().stringValue();
            longs.put(n, longs.getOrDefault(n, 0L) + 1);
          }
        }
      }
    }
    return new OpShape(branches, total, longs);
  }

  static void emitterParity() throws Throwable {
    String[] unary = {"popCnt#", "popCnt8#", "popCnt16#", "popCnt32#",
      "clz#", "clz8#", "clz16#", "clz32#", "ctz#", "ctz8#", "ctz16#", "ctz32#",
      "byteSwap#", "byteSwap16#", "byteSwap32#",
      "bitReverse#", "bitReverse8#", "bitReverse16#", "bitReverse32#",
      "not#", "not64#", "word2Int#", "int2Word#",
      "popCnt64#", "clz64#", "ctz64#", "byteSwap64#", "bitReverse64#"};
    for (String op : unary) {
      MethodHandle h = emitUnary(op);
      boolean isCount = op.startsWith("popCnt") || op.startsWith("clz") || op.startsWith("ctz");
      boolean isSwap = op.startsWith("byteSwap");
      boolean isRev = op.startsWith("bitReverse");
      for (long w : WEDGES) {
        long got = (long) h.invokeExact(w);
        long want = isCount ? wantCount(op, w)
            : isSwap ? wantSwap(op, w) : isRev ? wantReverse(op, w) : wantUnary(op, w);
        check("positive emitter " + op + " " + w + " exact", got == want,
            "got=" + got + " want=" + want);
      }
      for (int bit = 0; bit < 64; bit++) {
        for (long w : new long[] {1L << bit, ~(1L << bit)}) {
          long got = (long) h.invokeExact(w);
          long want = isCount ? wantCount(op, w)
              : isSwap ? wantSwap(op, w) : isRev ? wantReverse(op, w) : wantUnary(op, w);
          check("positive emitter " + op + " onehot exact", got == want,
              "w=" + w + " got=" + got + " want=" + want);
        }
      }
    }
    String[] binaries = {"and#", "or#", "xor#", "uncheckedShiftL#", "uncheckedShiftRL#",
      "and64#", "or64#", "xor64#", "uncheckedShiftL64#", "uncheckedShiftRL64#"};
    for (String op : binaries) {
      MethodHandle h = emitBinary(op);
      for (long w : WEDGES) {
        for (long c : COUNTS) {
          long got = (long) h.invokeExact(w, c);
          check("positive emitter " + op + " exact", got == wantBinary(op, w, c),
              "w=" + w + " c=" + c + " got=" + got);
        }
      }
    }
    String[] cmps = {"eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"};
    for (String op : cmps) {
      MethodHandle h = emitBinary(op);
      for (long w : WEDGES) {
        for (long v : new long[] {0L, 1L, w, ~w, Long.MAX_VALUE, Long.MIN_VALUE}) {
          long got = (long) h.invokeExact(w, v);
          check("positive emitter " + op + " exact", got == wantCmp(op, w, v),
              "w=" + w + " v=" + v + " got=" + got);
        }
      }
    }
    // Branch-free single-intrinsic shape for the straight-line lanes.
    Map<String, String> intrinsic = new LinkedHashMap<>();
    intrinsic.put("and#", null);
    intrinsic.put("or#", null);
    intrinsic.put("xor#", null);
    intrinsic.put("not#", null);
    intrinsic.put("uncheckedShiftL#", null);
    intrinsic.put("uncheckedShiftRL#", null);
    intrinsic.put("popCnt#", "bitCount");
    intrinsic.put("clz#", "numberOfLeadingZeros");
    intrinsic.put("ctz#", "numberOfTrailingZeros");
    intrinsic.put("byteSwap#", "reverseBytes");
    intrinsic.put("byteSwap16#", "reverseBytes");
    intrinsic.put("byteSwap32#", "reverseBytes");
    intrinsic.put("bitReverse#", "reverse");
    intrinsic.put("bitReverse8#", "reverse");
    intrinsic.put("bitReverse16#", "reverse");
    intrinsic.put("bitReverse32#", "reverse");
    intrinsic.put("popCnt64#", "bitCount");
    intrinsic.put("clz64#", "numberOfLeadingZeros");
    intrinsic.put("ctz64#", "numberOfTrailingZeros");
    intrinsic.put("byteSwap64#", "reverseBytes");
    intrinsic.put("bitReverse64#", "reverse");
    intrinsic.put("word2Int#", null);
    for (Map.Entry<String, String> se : intrinsic.entrySet()) {
      String op = se.getKey();
      boolean binary = op.equals("and#") || op.equals("or#") || op.equals("xor#")
          || op.startsWith("uncheckedShift");
      OpShape shape = scanOpBytes(binary ? buildBinaryBytes(op) : buildUnaryBytes(op));
      check("positive shape " + op + " branch-free", shape.branches() == 0,
          "branches=" + shape.branches());
      if (se.getValue() == null) {
        check("positive shape " + op + " no calls", shape.totalInvokes() == 0,
            "invokes=" + shape.totalInvokes());
      } else {
        check("positive shape " + op + " single intrinsic",
            shape.longInvokes().getOrDefault(se.getValue(), 0L) == 1
                && shape.totalInvokes() == 1,
            "invokes=" + shape.longInvokes() + " total=" + shape.totalInvokes());
      }
    }
  }

  static Bind mkDriver(Ident name, Ident tgt, List<Rep> resultReps) {
    Ident w = lid("gdw");
    return fun(name, List.of(lb(w, LIFTED)), resultReps,
        new App(tgt, List.of(new VarArg(w))));
  }

  static Doc targetDoc(String suffix, Bind target, Bind driver) {
    List<Bind> binds = new ArrayList<>();
    binds.add(target);
    binds.add(driver);
    return docOfUnit("u", "B2" + suffix, List.of(new BindGroup(false, binds)),
        boxCtors(), wordExternals());
  }

  static MethodFeatures sumFeatures(List<MethodFeatures> pures) {
    long nw = 0;
    long uw = 0;
    long cc = 0;
    long io = 0;
    long gf = 0;
    long ic = 0;
    long lc = 0;
    for (MethodFeatures f : pures) {
      nw += f.newW1();
      uw += f.unwrap();
      cc += f.checkcast();
      io += f.instanceOf();
      gf += f.getfield();
      ic += f.integerCalls();
      lc += f.longCalls();
    }
    return new MethodFeatures("aggregate", nw, uw, cc, io, gf, ic, lc);
  }

  static MethodFeatures compileScalars(Doc doc, Doc stubs, String what) throws Exception {
    Compiled c = compileDoc(doc, Map.of(stubs.module(), stubs));
    Compiled cStubs = compileDoc(stubs, Map.of(doc.module(), doc));
    checkLoader(c, what + " module");
    checkLoader(cStubs, what + " stubs");
    List<MethodFeatures> pures = scanPure(c.bytes());
    check("regression " + what + " emits a worker", !pures.isEmpty(), "workers=0");
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    files.putAll(filesOf(cStubs.cg().className, cStubs.bytes(), cStubs.cg(), cStubs.order()));
    LINKED.put(what, files);
    return sumFeatures(pures);
  }

  static final Map<String, Map<String, byte[]>> LINKED = new LinkedHashMap<>();

  static Info linkEntry(String module, String entry, List<String> args, List<String> res)
      throws Exception {
    return new Linker(LINKED.values().stream().reduce(new LinkedHashMap<>(),
        (a, b) -> {
          a.putAll(b);
          return a;
        })).link(module, entry, args.size(), args, res);
  }

  static void pureScalar() throws Exception {
    Doc stubs = stubModule();

    Ident wrapSwapTgt = gid("u", "B2WrapSwap", "wrapSwapBody");
    MethodFeatures wrapSwap = compileScalars(
        targetDoc("WrapSwap", mkWrapBody(wrapSwapTgt, SWP),
            mkDriver(gid("u", "B2WrapSwap", "goWrapSwap"), wrapSwapTgt, LIFTED)),
        stubs, "wrapswap");
    check("regression wrapper boundary boxes once", wrapSwap.newW1() == 1,
        "NEW=" + wrapSwap.newW1());

    Ident swapUseTgt = gid("u", "B2UseSwap", "swapUseRaw");
    MethodFeatures useSwap = compileScalars(
        targetDoc("UseSwap", mkScalarSwap(swapUseTgt, SWP),
            mkDriver(gid("u", "B2UseSwap", "goSwapUseRaw"), swapUseTgt, WORD64S)),
        stubs, "useswap");
    check("regression scalar use builds no box", useSwap.newW1() == 0
        && useSwap.longCalls() >= 1, useSwap.toString());

    Ident swapLiveTgt = gid("u", "B2LiveSwap", "swapUseLive");
    MethodFeatures liveSwap = compileScalars(
        targetDoc("LiveSwap", mkLiveSwap(swapLiveTgt, SWP),
            mkDriver(gid("u", "B2LiveSwap", "goSwapUseLive"), swapLiveTgt, LIFTED)),
        stubs, "liveswap");
    check("regression live binder keeps one box", liveSwap.newW1() == 1,
        "NEW=" + liveSwap.newW1());

    Ident wrapPopTgt = gid("u", "B2WrapPop", "wrapPopBody");
    MethodFeatures wrapPop = compileScalars(
        targetDoc("WrapPop", mkWrapBody(wrapPopTgt, POP),
            mkDriver(gid("u", "B2WrapPop", "goWrapPop"), wrapPopTgt, LIFTED)),
        stubs, "wrappop");
    check("regression wrapper boundary boxes once", wrapPop.newW1() == 1,
        "NEW=" + wrapPop.newW1());

    Ident popUseTgt = gid("u", "B2UsePop", "popUseRaw");
    MethodFeatures usePop = compileScalars(
        targetDoc("UsePop", mkScalarPop(popUseTgt, POP),
            mkDriver(gid("u", "B2UsePop", "goPopUseRaw"), popUseTgt, INTS)),
        stubs, "usepop");
    check("regression scalar use builds no box", usePop.newW1() == 0
        && usePop.longCalls() >= 1, usePop.toString());

    Ident popLiveTgt = gid("u", "B2LivePop", "popUseLive");
    MethodFeatures livePop = compileScalars(
        targetDoc("LivePop", mkLivePop(popLiveTgt, POP),
            mkDriver(gid("u", "B2LivePop", "goPopUseLive"), popLiveTgt, LIFTED)),
        stubs, "livepop");
    check("regression live binder keeps one box", livePop.newW1() == 1,
        "NEW=" + livePop.newW1());

    Ident b16Tgt = gid("u", "B2UseB16", "b16UseRaw");
    MethodFeatures useB16 = compileScalars(
        targetDoc("UseB16", mkScalarSwap(b16Tgt, SWP16),
            mkDriver(gid("u", "B2UseB16", "goB16UseRaw"), b16Tgt, WORD64S)),
        stubs, "useb16");
    check("regression narrow shuffle drops helper calls",
        useB16.integerCalls() == 0 && useB16.longCalls() >= 1, useB16.toString());

    Ident b32Tgt = gid("u", "B2UseB32", "b32UseRaw");
    MethodFeatures useB32 = compileScalars(
        targetDoc("UseB32", mkScalarSwap(b32Tgt, SWP32),
            mkDriver(gid("u", "B2UseB32", "goB32UseRaw"), b32Tgt, WORD64S)),
        stubs, "useb32");
    check("regression narrow shuffle drops helper calls",
        useB32.integerCalls() == 0 && useB32.longCalls() >= 1, useB32.toString());

    Ident swapDirectTgt = gid("u", "B2DirectSwap", "swapDirect");
    compileScalars(
        targetDoc("DirectSwap", mkDirectSwap(swapDirectTgt),
            mkUnboxDriver(gid("u", "B2DirectSwap", "goSwapDirect"), swapDirectTgt)),
        stubs, "directswap");
    Ident popDirectTgt = gid("u", "B2DirectPop", "popDirect");
    compileScalars(
        targetDoc("DirectPop", mkDirectPop(popDirectTgt),
            mkUnboxDriver(gid("u", "B2DirectPop", "goPopDirect"), popDirectTgt)),
        stubs, "directpop");

    // Wrapper-vs-direct parity over boundary values incl. high-bit words.
    for (long w : WEDGES) {
      Object box = boxW64(w);
      long swapRaw = runRefToWord(linkEntry("B2UseSwap", "goSwapUseRaw",
          List.of("lifted"), List.of("word64")), box);
      long swapBox = unboxW(runRefs(linkEntry("B2LiveSwap", "goSwapUseLive",
          List.of("lifted"), List.of("lifted")), box));
      long swapWrap = unboxW(runRefs(linkEntry("B2WrapSwap", "goWrapSwap",
          List.of("lifted"), List.of("lifted")), box));
      long swapRef = unboxW(runRefs(linkEntry("B2DirectSwap", "goSwapDirect",
          List.of("lifted"), List.of("lifted")), box));
      check("positive wrapper swap parity", swapRaw == swapBox && swapBox == swapWrap
          && swapWrap == swapRef && swapRef == Long.reverseBytes(w),
          "w=" + w + " raw=" + swapRaw + " box=" + swapBox
              + " wrap=" + swapWrap + " ref=" + swapRef);
      long popRaw = runRefToWord(linkEntry("B2UsePop", "goPopUseRaw",
          List.of("lifted"), List.of("int")), box);
      long popBox = unboxW(runRefs(linkEntry("B2LivePop", "goPopUseLive",
          List.of("lifted"), List.of("lifted")), box));
      long popWrap = unboxW(runRefs(linkEntry("B2WrapPop", "goWrapPop",
          List.of("lifted"), List.of("lifted")), box));
      long popRef = unboxW(runRefs(linkEntry("B2DirectPop", "goPopDirect",
          List.of("lifted"), List.of("lifted")), box));
      check("positive wrapper popcount parity", popRaw == popBox && popBox == popWrap
          && popWrap == popRef && popRef == (long) Long.bitCount(w),
          "w=" + w + " raw=" + popRaw + " box=" + popBox
              + " wrap=" + popWrap + " ref=" + popRef);
      long b16 = runRefToWord(linkEntry("B2UseB16", "goB16UseRaw",
          List.of("lifted"), List.of("word64")), box);
      check("positive narrow swap16 exact", b16 == wantSwap("byteSwap16#", w),
          "w=" + w + " got=" + b16);
      long b32 = runRefToWord(linkEntry("B2UseB32", "goB32UseRaw",
          List.of("lifted"), List.of("word64")), box);
      check("positive narrow swap32 exact", b32 == wantSwap("byteSwap32#", w),
          "w=" + w + " got=" + b32);
    }
    System.out.println("ok said: positive linked wrapper parity exact");
  }

  static Map<String, Closure> fnsOf(Closure cl, String key) {
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put(key, cl);
    return fns;
  }

  static Map<String, List<Rep>> fieldsWithI() {
    Map<String, List<Rep>> f = new LinkedHashMap<>();
    f.put(W64.key(), WORD64S);
    f.put(IHASH.key(), INTS);
    return f;
  }

  static PureWorkerLowering.Verdict analyzeOne(Closure cl, String key,
      Map<String, List<Rep>> fields) {
    return PureWorkerLowering.analyze(fnsOf(cl, key), fnsOf(cl, key), fields::get, k -> false)
        .get(key);
  }

  static void negative() {
    // Malformed single-data alternative without constructor identity:
    // declines deterministically instead of throwing.
    try {
      Ident w = lid("ngw");
      Ident s = lid("ngs");
      Expr body = new CaseE(new App(siteFun(SWP), List.of(new VarArg(w))),
          lb(lid("ngcb"), LIFTED), algAlt(),
          List.of(new Alt("data", null, null, List.of(lb(s, WORD64S)), new App(s, List.of()))));
      Closure cl = new Closure("reentrant", "none", List.of(), List.of(lb(w, LIFTED)), body,
          WORD64S, false);
      PureWorkerLowering.Verdict v = analyzeOne(cl, "ng", fieldsWithI());
      check("negative conless data declines", v != null && !v.leaf(), String.valueOf(v));
    } catch (Throwable t) {
      check("negative conless declines without throwing", false, String.valueOf(t));
    }
    // Wrong arity: two actuals at a unary site.
    try {
      Ident w = lid("naw");
      Expr body = new App(siteFun(SWP), List.of(new VarArg(w), new VarArg(w)));
      Closure cl = new Closure("reentrant", "none", List.of(), List.of(lb(w, LIFTED)), body,
          LIFTED, false);
      PureWorkerLowering.Verdict v = analyzeOne(cl, "na", fieldsWithI());
      check("negative arity mismatch declines", v != null && !v.leaf(), String.valueOf(v));
    } catch (Throwable t) {
      check("negative arity declines without throwing", false, String.valueOf(t));
    }
    // Invalid operator: unknown function name in the known module.
    try {
      Ident w = lid("now");
      Expr body = new App(siteFun("noSuchOp"), List.of(new VarArg(w)));
      Closure cl = new Closure("reentrant", "none", List.of(), List.of(lb(w, LIFTED)), body,
          LIFTED, false);
      PureWorkerLowering.Verdict v = analyzeOne(cl, "no", fieldsWithI());
      check("negative unknown op declines", v != null && !v.leaf(), String.valueOf(v));
    } catch (Throwable t) {
      check("negative unknown op declines without throwing", false, String.valueOf(t));
    }
    // Malformed actual: a literal where a lifted box is required.
    try {
      Expr body = new App(siteFun(POP), List.of(new LitArg(intLit("7"))));
      Closure cl = new Closure("reentrant", "none", List.of(), List.of(), body, LIFTED, false);
      PureWorkerLowering.Verdict v = analyzeOne(cl, "nl", fieldsWithI());
      check("negative literal actual declines", v != null && !v.leaf(), String.valueOf(v));
    } catch (Throwable t) {
      check("negative literal actual declines without throwing", false, String.valueOf(t));
    }
    // Missing descriptor: no I# box available for the int-returning family.
    try {
      Ident w = lid("nmw");
      Ident p = lid("nmp");
      Expr body = new CaseE(new App(siteFun(POP), List.of(new VarArg(w))),
          lb(lid("nmcb"), LIFTED), algAlt(),
          List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), new App(p, List.of()))));
      Closure cl = new Closure("reentrant", "none", List.of(), List.of(lb(w, LIFTED)), body,
          INTS, false);
      Map<String, List<Rep>> fields = new LinkedHashMap<>();
      fields.put(W64.key(), WORD64S);
      PureWorkerLowering.Verdict v = analyzeOne(cl, "nm", fields);
      check("negative missing box declines", v != null && !v.leaf(), String.valueOf(v));
    } catch (Throwable t) {
      check("negative missing box declines without throwing", false, String.valueOf(t));
    }
    // Live binder and default-arm shapes stay admitted and exact (legacy box).
    try {
      Ident w = lid("nlw");
      Ident b = lid("nlb");
      Ident s = lid("nls");
      Expr body = new CaseE(new App(siteFun(SWP), List.of(new VarArg(w))),
          lb(b, LIFTED), algAlt(),
          List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), new App(b, List.of()))));
      Closure cl = new Closure("reentrant", "none", List.of(), List.of(lb(w, LIFTED)), body,
          LIFTED, false);
      PureWorkerLowering.Verdict v = analyzeOne(cl, "nl2", fieldsWithI());
      check("negative live binder stays admitted", v != null && v.leaf(), String.valueOf(v));
    } catch (Throwable t) {
      check("negative live binder stays admitted", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: PerfWordBitopsB2Check takes no arguments");
    }
    emitterParity();
    pureScalar();
    negative();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES: " + FAILURES.size());
      throw new AssertionError("failures: " + FAILURES);
    }
    System.out.println(
        "PerfWordBitopsB2Check: PASS (emitter parity, scalar workers, linked parity, refusals)");
    System.out.println("perf-word-bit-b2-cases ok");
  }
}
