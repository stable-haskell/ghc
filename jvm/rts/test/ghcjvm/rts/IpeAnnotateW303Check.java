// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave-303 focused checks for the heap-inspection / IPE / stack-annotation
 * carrier lane (upstream {@code heap_all}, {@code T21622},
 * {@code ann_frame001..004}, {@code T26507}):
 *
 * <ul>
 *   <li>(+) {@code unpackClosure#} over every carrier ghc-heap decodes:
 *       pointer-field constructors, PAP and bare-function PAPs, bare
 *       FUNCTION entries, ByteArray (ARR_WORDS), HsArray (MUT_ARR),
 *       MutVar, MVar, Weak (T21622's chain head), dialect BCO and the
 *       mkApUpd0 AP thunk, each with its pinned native tipe, split
 *       words, header size, and pointer array.</li>
 *   <li>(+) {@code whereFrom#} miss-before-validation over the new
 *       carriers (clean 0, buffer untouched), bare-FUN heap-info miss,
 *       and the IPE lookup miss/hit buffer contract.</li>
 *   <li>(+) {@code closureSize#} for BCO and AP carriers.</li>
 *   <li>(-) non-guest captured/field references, null carriers, and a
 *       bare FUNCTION without heap info refuse REFUSED with banks and
 *       stacks preserved.</li>
 *   <li>(regression) {@link AnnotateStackOps#withAnnotation} must not mask
 *       a body failure that already unwound the annotation frame: the
 *       body's own exception propagates and the stack returns to its
 *       entry depth; {@code pop} on a corrupt one-slot stack refuses
 *       without touching it.</li>
 * </ul>
 */
public final class IpeAnnotateW303Check {
  private static int passed;

  private IpeAnnotateW303Check() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("IpeAnnotateW303Check: " + name);
    }
    passed++;
    System.out.println("ok " + name);
  }

  private static Fiber fiber() {
    return new Fiber(100000, 1000, false);
  }

  /** A function code whose entry is never run by these inspection legs. */
  private static final class FunCode extends Code {
    Info self;

    @Override
    public int run(int label, Fiber f) {
      return f.fault("REFUSED: w303 fun code entered by inspection");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int formal) {
    FunCode code = new FunCode();
    Info info = Info.blockWithFormal(code, 0, Abi.FUNCTION, name, 0, formal, formal, 0, 0);
    code.self = info;
    return info;
  }

  private static long u32(Addr a, long off) {
    return a.readInt32OffAt(off) & 0xFFFF_FFFFL;
  }

  /** Attach the exact Linker-style heap record for one constructor. */
  private static void linkExact(Info info) {
    int ptrs = 0;
    for (int i = 0; i < info.fieldCount(); i++) {
      if (info.fieldIsClosure(i)) {
        ptrs++;
      }
    }
    int nonptrs = HeapClosureOps.constructorSizeWords(info) - HeapClosureOps.HEADER_WORDS - ptrs;
    int type = Info.constrNativeType(ptrs, nonptrs);
    StackDecodeItbl.ImagePair image;
    try {
      image = StackDecodeItbl.imageForConstructor(info, ptrs, nonptrs, info.tag - 1, type);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("IpeAnnotateW303Check: image refused: " + e.getMessage());
    }
    info.attachHeapInfo(new Info.HeapInfo(
        image.structAddr, image.keyAddr, type, info.tag - 1, ptrs, nonptrs,
        HeapClosureOps.fieldOffsets(info)));
  }

  private static final class Unpacked {
    Addr struct;
    ByteArray bytes;
    HsArray array;
  }

  private static Unpacked unpack(String name, Object carrier) {
    Fiber f = fiber();
    int st = UnpackClosureOps.unpack(f, carrier);
    check(name + " status", st == Abi.RETURN);
    check(name + " lanes", f.r[0] instanceof Addr && f.r[1] instanceof ByteArray
        && f.r[2] instanceof HsArray);
    Unpacked u = new Unpacked();
    u.struct = (Addr) f.r[0];
    u.bytes = (ByteArray) f.r[1];
    u.array = (HsArray) f.r[2];
    check(name + " stack untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    return u;
  }

  private static void expectRefused(String name, Object carrier, String needle) {
    Fiber f = fiber();
    f.w[0] = 0x5A17L;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    int st = UnpackClosureOps.unpack(f, carrier);
    check(name + " refused", st == Abi.FAULT && f.faultMessage() != null
        && f.faultMessage().contains("REFUSED") && f.faultMessage().contains(needle));
    check(name + " banks preserved", f.w[0] == 0x5A17L && f.r[0] == sentinel);
  }

  private static Con elemCon() {
    Info info = Info.constructor("W303.I", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static Bco dialectBco() {
    ByteArray instrs = new ByteArray(6);
    byte[] program = {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      instrs.writeInt8(i, program[i]);
    }
    HsArray ptrs = new HsArray(1);
    ptrs.write(0, elemCon());
    return new Bco(instrs, new ByteArray(0), ptrs, 0L, new long[] {0L});
  }

  private static void conRefLeg() {
    Info just = Info.constructor("W303.Just", 2, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
    linkExact(just);
    Con elem = elemCon();
    Unpacked u = unpack("con-ref", Con.make(just, new long[0], new Object[] {elem}));
    check("con-ref tipe CONSTR_1_0", u32(u.struct, 8) == 2 && u32(u.struct, 0) == 1
        && u32(u.struct, 4) == 0 && u32(u.struct, 12) == 1);
    check("con-ref image", u.bytes.length() == 16 && u.bytes.readInt64(8) == 0L);
    check("con-ref ptrs", u.array.length() == 1 && u.array.read(0) == elem);
  }

  private static void papLegs() {
    Info fun = funInfo("w303-fun", 2);
    Con elem = elemCon();
    Pap pap = Pap.ofN(Pap.descriptor("w303-pap"), fun, new long[0],
        new Object[] {elem}, new byte[] {Abi.REP_REF}, 1);
    Unpacked u = unpack("pap", pap);
    check("pap tipe PAP", u32(u.struct, 8) == 25);
    check("pap split arity|nargs", u.bytes.length() == 32
        && u.bytes.readInt64(8) == (1L | (1L << 32)) && u.bytes.readInt64(16) == 0L);
    check("pap ptrs fun+args", u.array.length() == 2 && u.array.read(0) == pap.resolvedFun()
        && u.array.read(1) == elem);
    Unpacked bare = unpack("barefun", Pap.ofFunction(fun));
    check("barefun tipe FUN", u32(bare.struct, 8) == 8 && bare.bytes.length() == 8
        && bare.array.length() == 0);
    Unpacked funU = unpack("fun-info", fun);
    check("fun-info tipe FUN", u32(funU.struct, 8) == 8 && funU.bytes.length() == 8
        && funU.array.length() == 0);
    Pap dirty = Pap.ofN(Pap.descriptor("w303-pap-dirty"), fun, new long[0],
        new Object[] {new Object()}, new byte[] {Abi.REP_REF}, 1);
    expectRefused("pap-dirty-ref", dirty, "PAP");
  }

  private static void cellLegs() {
    Con elem = elemCon();
    ByteArray bytes = new ByteArray(16);
    bytes.writeInt64(0, 111L);
    bytes.writeInt64(8, 222L);
    Unpacked arr = unpack("bytearray", bytes);
    check("bytearray tipe ARR_WORDS", u32(arr.struct, 8) == 42);
    check("bytearray image", arr.bytes.length() == 32 && arr.bytes.readInt64(8) == 16L
        && arr.bytes.readInt64(16) == 111L && arr.bytes.readInt64(24) == 222L
        && arr.array.length() == 0);
    HsArray hs = new HsArray(1);
    hs.write(0, elem);
    Unpacked mut = unpack("hsarray", hs);
    check("hsarray tipe MUT_ARR_DIRTY", u32(mut.struct, 8) == 44);
    check("hsarray image", mut.bytes.length() == 32 && mut.bytes.readInt64(8) == 1L
        && mut.bytes.readInt64(16) == 1L && mut.bytes.readInt64(24) == 0L);
    check("hsarray ptrs", mut.array.length() == 1 && mut.array.read(0) == elem);
    Unpacked mv = unpack("mutvar", new MutVar(elem));
    check("mutvar tipe", u32(mv.struct, 8) == 48 && mv.bytes.length() == 16
        && mv.array.length() == 1 && mv.array.read(0) == elem);
    Fiber f = fiber();
    MVar mvar = new MVar();
    check("mvar put", mvar.tryPutSyncFast(f, elem));
    Unpacked mvu = unpack("mvar", mvar);
    check("mvar tipe MVAR_DIRTY", u32(mvu.struct, 8) == 40 && mvu.bytes.length() == 32);
    check("mvar ptrs", mvu.array.length() == 3 && mvu.array.read(2) == elem);
    Unpacked tv = unpack("tvar", new TVar(elem, java.util.List.of()));
    check("tvar tipe", u32(tv.struct, 8) == 41 && tv.array.length() == 2
        && tv.array.read(0) == elem);
  }

  private static void weakLeg() {
    Con key = elemCon();
    Con val = elemCon();
    Pap action = Pap.ofFunction(funInfo("w303-weak-action", 1));
    Fiber wf = fiber();
    int st = Weak.mk(wf, key, val, action);
    check("weak mk", st == Abi.RETURN && wf.r[0] instanceof Weak);
    Weak weak = (Weak) wf.r[0];
    Unpacked u = unpack("weak", weak);
    check("weak tipe WEAK", u32(u.struct, 8) == 49);
    check("weak image", u.bytes.length() == 40);
    check("weak ptrs key/value/action", u.array.length() == 4
        && u.array.read(1) == key && u.array.read(2) == val && u.array.read(3) == action);
  }

  private static void bcoLegs() {
    Bco bco = dialectBco();
    Unpacked u = unpack("bco", bco);
    check("bco tipe BCO", u32(u.struct, 8) == 23);
    check("bco image", u.bytes.length() == 48 && u.bytes.readInt64(8) == 0L
        && u.bytes.readInt64(24) == 0L && u.bytes.readInt64(32) == (1L << 32));
    check("bco ptrs", u.array.length() == 3 && u.array.read(0) == bco.instrs()
        && u.array.read(1) == bco.literals() && u.array.read(2) == bco.ptrs());
    Fiber f = fiber();
    check("ap0 mk", BcoOps.mkApUpd0(f, bco) == Abi.RETURN && f.r[0] instanceof Thunk);
    Unpacked ap = unpack("ap0", f.r[0]);
    check("ap0 tipe AP", u32(ap.struct, 8) == 24 && ap.bytes.length() == 32
        && ap.bytes.readInt64(16) == 0L);
    check("ap0 ptrs", ap.array.length() == 1 && ap.array.read(0) == bco);
    Fiber sf = fiber();
    check("bco closureSize", HeapClosureOps.closureSize(sf, bco) == Abi.RETURN && sf.w[0] == 6);
    Fiber af = fiber();
    check("ap0 closureSize", HeapClosureOps.closureSize(af, f.r[0]) == Abi.RETURN && af.w[0] == 4);
  }

  private static Addr outBuffer(long sentinel) {
    ByteArray img = new ByteArray(72);
    for (int i = 0; i < 9; i++) {
      img.writeInt64(i * 8, sentinel);
    }
    return img.freeze().immutableContents();
  }

  private static boolean bufferIntact(Addr out, long sentinel) {
    for (int i = 0; i < 9; i++) {
      if (out.readInt64OffAt(i * 8L) != sentinel) {
        return false;
      }
    }
    return true;
  }

  private static void whereFromLegs() {
    long sentinel = 0x77AA55L;
    Addr out = outBuffer(sentinel);
    Fiber f = fiber();
    check("wherefrom-weak miss", WhereFromOps.whereFrom(f, makeWeakForWhereFrom(), out)
        == Abi.RETURN && f.w[0] == 0);
    check("wherefrom-weak buffer untouched", bufferIntact(out, sentinel));
    Fiber f2 = fiber();
    check("wherefrom-bytearray miss", WhereFromOps.whereFrom(f2, new ByteArray(0), out)
        == Abi.RETURN && f2.w[0] == 0 && bufferIntact(out, sentinel));
    Fiber f3 = fiber();
    check("wherefrom-barefun-noheap refused", WhereFromOps.whereFrom(f3,
        funInfo("w303-wf-fun", 1), out) == Abi.FAULT && f3.faultMessage() != null
        && f3.faultMessage().contains("REFUSED") && f3.faultMessage().contains("whereFrom#"));
    Fiber f4 = fiber();
    check("wherefrom-null refused", WhereFromOps.whereFrom(f4, null, out) == Abi.FAULT);
    // IPE miss/hit over a registered constructor image (T26507 lane).
    Info probe = Info.constructor("W303.Probe", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
    linkExact(probe);
    Addr key = probe.heapInfo().keyAddr();
    Addr buf = outBuffer(sentinel);
    check("ipe miss untouched", !IpeOps.lookup(key, buf) && bufferIntact(buf, sentinel));
    IpeRegistry.publish(key, "w303_table", "", "w303_label", "unit", "Mod", "F.hs",
        "F.hs:1:1", 42);
    check("ipe hit", IpeOps.lookup(key, buf));
    check("ipe hit desc", buf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == 42);
  }

  private static Weak makeWeakForWhereFrom() {
    Fiber wf = fiber();
    Weak.mk(wf, elemCon(), elemCon(), Pap.ofFunction(funInfo("w303-wf-action", 1)));
    return (Weak) wf.r[0];
  }

  private static void annotateLegs() throws Exception {
    Object ann = new Object();
    Fiber f = fiber();
    int depth0 = f.stackDepthRefs();
    String seen = AnnotateStackOps.withAnnotation(f, ann, () -> {
      check("annotate frame visible", AnnotateStackFrame.isFrame(f.topInfo()));
      return "inside";
    });
    check("annotate bracket value", "inside".equals(seen)
        && f.stackDepthRefs() == depth0);
    // Regression: the body unwound the frame itself, then failed. The
    // body's exception must propagate (not a masking pop refusal).
    Fiber g = fiber();
    int g0 = g.stackDepthRefs();
    boolean propagated = false;
    try {
      AnnotateStackOps.withAnnotation(g, ann, () -> {
        AnnotateStackOps.pop(g);
        throw new IllegalArgumentException("boom-w303");
      });
    } catch (IllegalArgumentException e) {
      propagated = "boom-w303".equals(e.getMessage());
    }
    check("annotate no-mask", propagated && g.stackDepthRefs() == g0);
    // Corrupt one-slot stack: pop refuses without touching the stack.
    Fiber h = fiber();
    if (!h.reserve(0, 1)) {
      throw new AssertionError("IpeAnnotateW303Check: reserve");
    }
    h.pushR(ann);
    boolean refused = false;
    try {
      AnnotateStackOps.pop(h);
    } catch (IllegalStateException e) {
      refused = true;
    }
    check("annotate pop corrupt refused", refused && h.stackDepthRefs() == 1);
    check("annotate pop empty refused", popEmptyRefused());
  }

  private static boolean popEmptyRefused() {
    Fiber f = fiber();
    try {
      AnnotateStackOps.pop(f);
      return false;
    } catch (IllegalStateException e) {
      return f.stackDepthRefs() == 0;
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: IpeAnnotateW303Check");
    }
    conRefLeg();
    papLegs();
    cellLegs();
    weakLeg();
    bcoLegs();
    whereFromLegs();
    try {
      annotateLegs();
    } catch (Exception e) {
      throw new AssertionError("IpeAnnotateW303Check: annotate legs: " + e);
    }
    expectRefused("null-carrier", null, "unpackClosure#");
    Info just = Info.constructor("W303.JustBad", 2, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
    linkExact(just);
    expectRefused("con-nonguest-ref", Con.make(just, new long[0], new Object[] {new Object()}),
        "pointer field");
    System.out.println("IpeAnnotateW303Check: " + passed + " checks passed");
  }
}
