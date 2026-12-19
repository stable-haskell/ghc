// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused {@code unpackClosure#} checks for the PAP descriptor seam:
 * a PAP over a real callable FUNCTION descriptor (non-null Code)
 * unpacks honestly (multi-word capture included, preserving the
 * Wave-303 {@code IpeAnnotateW303Check} legs), while a PAP over a
 * descriptor-only fun ({@code code == null}, the legacy shape pinned
 * by {@code UnpackThunkPapCheck} {@code pap-unpack}) takes the named
 * {@code refusePap} refusal, and invalid or drifted captures refuse
 * whole with banks preserved and no partial publish.
 */
public final class UnpackPapDescriptorCheck {
  private static int passed;

  private UnpackPapDescriptorCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("UnpackPapDescriptorCheck: " + name);
    }
    passed++;
  }

  private static Fiber fiber() {
    return new Fiber(100000, 1000, false);
  }

  /** A function code whose entry is never run by these inspection legs. */
  private static final class FunCode extends Code {
    Info self;

    @Override
    public int run(int label, Fiber f) {
      return f.fault("REFUSED: pap descriptor fun code entered by inspection");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** A real callable FUNCTION descriptor: kind FUNCTION with a Code. */
  private static Info realFun(String name, int formal) {
    FunCode code = new FunCode();
    Info info = Info.blockWithFormal(code, 0, Abi.FUNCTION, name, 0, formal, formal, 0, 0);
    code.self = info;
    return info;
  }

  /** A real callable FUNCTION descriptor with a codegen-recorded origin. */
  private static Info realFunOrigin(String name, int formal, int funOrigin) {
    FunCode code = new FunCode();
    Info info = Info.functionBlock(code, 0, name, 0, formal, formal, 0, 0, funOrigin);
    code.self = info;
    return info;
  }

  private static long sizeOf(String name, Object carrier) {
    Fiber f = fiber();
    int st = HeapClosureOps.closureSize(f, carrier);
    check(name + " size status", st == Abi.RETURN);
    return f.w[0];
  }

  /** A descriptor-only fun: kind FUNCTION but no Code (legacy shape). */
  private static Info descriptorFun(String name, int formal) {
    return Info.blockWithFormal(null, 0, Abi.FUNCTION, name, 0, formal, formal, 0, 0);
  }

  private static long u32(Addr a, long off) {
    return a.readInt32OffAt(off) & 0xFFFF_FFFFL;
  }

  private static Con elemCon() {
    Info info = Info.constructor("PPD.Elem", 1,
        new byte[] {Abi.REP_INT}, new String[] {"int"});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static final class Unpacked {
    Addr struct;
    ByteArray bytes;
    HsArray array;
  }

  private static Unpacked unpackOk(String name, Object carrier) {
    Fiber f = fiber();
    int st = UnpackClosureOps.unpack(f, carrier);
    check(name + " status", st == Abi.RETURN);
    check(name + " lanes", f.r[0] instanceof Addr && f.r[1] instanceof ByteArray
        && f.r[2] instanceof HsArray);
    check(name + " stack untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    Unpacked u = new Unpacked();
    u.struct = (Addr) f.r[0];
    u.bytes = (ByteArray) f.r[1];
    u.array = (HsArray) f.r[2];
    return u;
  }

  private static void expectRefused(String name, Object carrier, String... needles) {
    Fiber f = fiber();
    f.w[0] = 0x5A17L;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    f.r[1] = sentinel;
    int st = UnpackClosureOps.unpack(f, carrier);
    check(name + " refused", st == Abi.FAULT && f.faultMessage() != null
        && f.faultMessage().contains("REFUSED")
        && f.faultMessage().contains("unpackClosure#"));
    for (String needle : needles) {
      check(name + " needle " + needle, f.faultMessage().contains(needle));
    }
    check(name + " banks preserved", f.w[0] == 0x5A17L && f.r[0] == sentinel
        && f.r[1] == sentinel);
    check(name + " stack untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: UnpackPapDescriptorCheck");
    }
    Con elem = elemCon();

    // (+) Positive: multi-word callable PAP over a real descriptor.
    Info fun = realFun("ppd-fun", 4);
    Pap pap = Pap.ofN(Pap.descriptor("ppd-pap"), fun,
        new long[] {11L, 0xEDCBA9876543210FL}, new Object[] {elem},
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_REF}, 1);
    Unpacked u = unpackOk("multiword-pap", pap);
    check("multiword-pap tipe PAP", u32(u.struct, 8) == 25);
    check("multiword-pap image", u.bytes.length() == 48
        && u.bytes.readInt64(8) == (1L | (3L << 32)) && u.bytes.readInt64(16) == 0L
        && u.bytes.readInt64(24) == 11L && u.bytes.readInt64(32) == 0xEDCBA9876543210FL
        && u.bytes.readInt64(40) == 0L);
    check("multiword-pap ptrs fun+ref", u.array.length() == 2
        && u.array.read(0) == pap.resolvedFun() && u.array.read(1) == elem);
    Unpacked again = unpackOk("multiword-pap-again", pap);
    check("multiword-pap canonical struct", again.struct == u.struct);
    check("multiword-pap stable ordinal",
        again.bytes.readInt64(0) == u.bytes.readInt64(0) && u.bytes.readInt64(0) != 0);
    check("multiword-pap fresh bytes", again.bytes != u.bytes);

    // (+) Positive: zero-capture PAP over a real descriptor is a bare FUN.
    Unpacked bare = unpackOk("bare-real", Pap.ofFunction(realFun("ppd-bare", 1)));
    check("bare-real tipe FUN", u32(bare.struct, 8) == 8 && bare.bytes.length() == 8
        && bare.array.length() == 0);
    // (-) Negative control: an UNKNOWN origin invents no slop payload —
    // the legacy generic FUN at (0,0) above is preserved exactly. A
    // codegen-recorded origin is the only way the shape below appears.
    check("unknown-origin pap size 1", sizeOf("unknown-pap", Pap.ofFunction(realFun("ppd-unknown-size", 1))) == 1);

    // Regression (+): the heap_all FUN arm. A dynamic (local) zero-capture
    // function publishes FUN_0_1 (tipe 10) at ptrs=0/nptrs=1 with one
    // zero data word — pre-fix it published bare FUN (8) at (0,0) with no
    // payload word, failing assertClosuresEq exFunClosure.
    Info dynFun = realFunOrigin("ppd-dyn", 1, Info.FUN_ORIGIN_DYNAMIC);
    Unpacked dyn = unpackOk("bare-dynamic", Pap.ofFunction(dynFun));
    check("bare-dynamic FUN_0_1", u32(dyn.struct, 8) == 10 && u32(dyn.struct, 0) == 0
        && u32(dyn.struct, 4) == 1 && dyn.bytes.length() == 16
        && dyn.bytes.readInt64(8) == 0L && dyn.array.length() == 0);
    // Same shape through the bare FUNCTION entry carrier path.
    Unpacked dynInfo = unpackOk("bare-dynamic-info", dynFun);
    check("bare-dynamic-info FUN_0_1", u32(dynInfo.struct, 8) == 10
        && u32(dynInfo.struct, 4) == 1 && dynInfo.bytes.length() == 16
        && dynInfo.bytes.readInt64(8) == 0L && dynInfo.array.length() == 0);
    check("dynamic pap size 2", sizeOf("dynamic-pap", Pap.ofFunction(realFunOrigin("ppd-dyn-size", 1, Info.FUN_ORIGIN_DYNAMIC))) == 2);
    check("dynamic info size 2", sizeOf("dynamic-info", realFunOrigin("ppd-dyn-isize", 1, Info.FUN_ORIGIN_DYNAMIC)) == 2);

    // (+) Positive, static side: a top-level origin publishes FUN_STATIC
    // (14) at (0,0) with no payload, and still measures size 1 (the
    // closure_size_noopt static pin) — dynamic slop never leaks here.
    Info staFun = realFunOrigin("ppd-static", 1, Info.FUN_ORIGIN_STATIC);
    Unpacked sta = unpackOk("bare-static", Pap.ofFunction(staFun));
    check("bare-static FUN_STATIC", u32(sta.struct, 8) == 14 && u32(sta.struct, 0) == 0
        && u32(sta.struct, 4) == 0 && sta.bytes.length() == 8 && sta.array.length() == 0);
    Unpacked staInfo = unpackOk("bare-static-info", staFun);
    check("bare-static-info FUN_STATIC", u32(staInfo.struct, 8) == 14
        && u32(staInfo.struct, 4) == 0 && staInfo.bytes.length() == 8);
    check("static pap size 1", sizeOf("static-pap", Pap.ofFunction(realFunOrigin("ppd-sta-size", 1, Info.FUN_ORIGIN_STATIC))) == 1);
    check("static info size 1", sizeOf("static-info", realFunOrigin("ppd-sta-isize", 1, Info.FUN_ORIGIN_STATIC)) == 1);

    // (+) Packed-decoder leg: flags 2/1/0 decode to DYNAMIC/STATIC/UNKNOWN
    // origins (the exact rows the production emitter now packs), and the
    // dynamic row unpacks to the heap_all shape end to end.
    Info[] packed = new Info[3];
    Info.initPackedInfos(new FunCode(), packed,
        "0,1,0,0,1,0,0,2;1,1,0,0,1,0,0,1;2,1,0,0,1,0,0,0;",
        "ppd-packed-dyn\0ppd-packed-static\0ppd-packed-unknown\0", 0);
    check("packed origins", packed[0].funOrigin == Info.FUN_ORIGIN_DYNAMIC
        && packed[1].funOrigin == Info.FUN_ORIGIN_STATIC
        && packed[2].funOrigin == Info.FUN_ORIGIN_UNKNOWN);
    Unpacked packedDyn = unpackOk("packed-dynamic", Pap.ofFunction(packed[0]));
    check("packed-dynamic FUN_0_1", u32(packedDyn.struct, 8) == 10
        && u32(packedDyn.struct, 4) == 1 && packedDyn.bytes.length() == 16);

    // (-) Negative: an unrecorded origin value refuses at construction.
    try {
      Info.initPackedInfos(new FunCode(), new Info[1], "0,1,0,1,1,0,0,3;", "bad-origin\0", 0);
      throw new AssertionError("UnpackPapDescriptorCheck: bad origin admitted");
    } catch (IllegalArgumentException expected) {
      check("invalid function origin diagnostic", expected.getMessage().contains("unknown funOrigin"));
    }

    // Regression: descriptor-only fun (code null) takes the legacy
    // refusal — with valid captures, empty, and bare alike. This is
    // the failing-first shape of UnpackThunkPapCheck pap-unpack*.
    Info deadFun = descriptorFun("ppd-dead-fun", 2);
    Pap deadPap = Pap.ofN(Pap.descriptor("ppd-dead-pap"), deadFun,
        new long[] {1L}, new Object[] {elem},
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    expectRefused("desc-pap", deadPap, "PAP", "descriptor, not a closure");
    Pap deadEmpty = Pap.ofN(Pap.descriptor("ppd-dead-empty"), deadFun,
        new long[0], new Object[0], new byte[0], 2);
    expectRefused("desc-pap-empty", deadEmpty, "PAP", "descriptor, not a closure");
    expectRefused("desc-barefun", Pap.ofFunction(descriptorFun("ppd-dead-bare", 1)),
        "PAP", "descriptor, not a closure");

    // (-) Negative: invalid capture over a real descriptor refuses
    // whole — no partial publish — and the same fun still unpacks a
    // valid twin afterwards.
    Info fun2 = realFun("ppd-fun2", 4);
    Pap dirty = Pap.ofN(Pap.descriptor("ppd-dirty"), fun2,
        new long[] {7L}, new Object[] {new Object()},
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    expectRefused("dirty-ref", dirty, "PAP", "non-guest captured reference");
    Pap clean = Pap.ofN(Pap.descriptor("ppd-clean"), fun2,
        new long[] {7L}, new Object[] {elem},
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    Unpacked cleanU = unpackOk("clean-twin", clean);
    check("clean-twin image", cleanU.bytes.readInt64(24) == 7L
        && cleanU.array.length() == 2 && cleanU.array.read(1) == elem);

    // (-) Negative: reps/lane drift (two word reps over one word
    // lane) refuses whole rather than publishing a capture prefix.
    Pap drift = Pap.ofN(Pap.descriptor("ppd-drift"), realFun("ppd-drift-fun", 4),
        new long[] {9L}, new Object[] {elem},
        new byte[] {Abi.REP_INT, Abi.REP_INT}, 1);
    expectRefused("drift-shape", drift, "PAP", "drifted capture shape");

    System.out.println("UnpackPapDescriptorCheck: " + passed + " checks passed");
  }
}
