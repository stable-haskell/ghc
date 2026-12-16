// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * W306 slot-10 triad over the FFI pointer/memory lanes (INV-QUAL-007):
 * negative/overflow allocation and fill sizes, native CString NUL
 * termination, dynamic-signature arity/malformation, memchr null-owner,
 * unsafe-fast-path eligibility, and ForeignPtr drain/keep-alive refusals.
 *
 * <p>Regression legs (fail before the fix): a native type string with no
 * in-span NUL was silently read to the segment end by {@code
 * MallocOps.readCStringArg}; {@code FfiNative.parseDynamicSig} accepted a
 * second {@code ->} as part of the result rep; {@code memchrOffset}
 * answered {@code -1} for a null owner when {@code len == 0} instead of
 * the documented loud refusal.
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED}; every success
 * line starts with {@code ok } and any failure exits nonzero.
 */
public final class FfiPtrMemW306Check {
  private FfiPtrMemW306Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void ck(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static boolean refuses(Runnable r) {
    try {
      r.run();
      return false;
    } catch (RuntimeException | Error e) {
      return true;
    }
  }

  private static Addr nativeCString(String s, boolean nul) {
    byte[] b = s.getBytes(StandardCharsets.US_ASCII);
    NativeSegment seg = new NativeSegment(b.length + (nul ? 1 : 0));
    for (int i = 0; i < b.length; i++) {
      seg.setByte(i, b[i]);
    }
    return Addr.nativeAddr(seg, 0);
  }

  private static Object hptr() {
    Code code =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        };
    Info info = Info.blockWithFormal(code, 0, Abi.FUNCTION, "w306-hptr", 0, 1, 1, 0, 0);
    return StableTable.RUNTIME.mkPtr(Pap.ofFunction(info));
  }

  public static void main(String[] args) {
    // --- allocation sizes (already-loud lanes stay loud, old segment kept)
    ck("neg-malloc-refused", refuses(() -> MallocOps.malloc(-1L)), "malloc(-1)");
    ck("neg-calloc-count", refuses(() -> MallocOps.calloc(-1L, 2L)), "calloc(-1,2)");
    ck("neg-calloc-each", refuses(() -> MallocOps.calloc(2L, -1L)), "calloc(2,-1)");
    ck(
        "overflow-calloc",
        refuses(() -> MallocOps.calloc(Long.MAX_VALUE / 2L + 1L, 2L)),
        "calloc overflow");
    Addr keep = MallocOps.malloc(8L);
    ck("neg-realloc-refused", refuses(() -> MallocOps.realloc(keep, -8L)), "realloc(-8)");
    boolean stillOpen;
    try {
      keep.writeInt8Off(0L, (byte) 7);
      stillOpen = keep.readInt8Off(0L) == 7;
    } catch (RuntimeException e) {
      stillOpen = false;
    }
    ck("pos-realloc-keeps-segment", stillOpen, "segment closed by refused realloc");
    ck("pos-calloc-zero-fill", MallocOps.calloc(4L, 2L).readInt8Off(0L) == 0, "calloc bytes");

    // --- fill spans
    ByteArray ba = ByteArrayOps.newByteArray(8);
    ck(
        "neg-fill-off-refused",
        refuses(() -> PrimitiveFillOps.fillWord8(ba, -1L, 1L, 3L)),
        "fillWord8 off=-1 on ByteArray");
    ck(
        "neg-fill-count-refused",
        refuses(() -> PrimitiveFillOps.fillWord8(ba, 0L, -1L, 3L)),
        "fillWord8 count=-1");
    PrimitiveFillOps.fillWord8(ba, 2L, 3L, 9L);
    ck("pos-fill-word8", ba.readInt8(2) == 9 && ba.readInt8(4) == 9, "fill bytes");

    // --- native CString termination (regression + positives)
    Object hp = hptr();
    ck(
        "reg-native-cstring-no-nul-refused",
        refuses(() -> MallocOps.createAdjustor(hp, null, nativeCString("LL", false))),
        "unterminated native type string accepted");
    ck(
        "pos-native-cstring-nul",
        MallocOps.createAdjustor(hp, null, nativeCString("LL", true)) != null,
        "terminated native type string");
    ck(
        "pos-static-cstring-virtual-nul",
        MallocOps.createAdjustor(
                hp,
                null,
                Addr.staticBytes("LL".getBytes(StandardCharsets.US_ASCII)))
            != null,
        "static virtual NUL");
    ck(
        "neg-cstringops-native-no-nul",
        refuses(() -> CStringOps.strlen(nativeCString("abc", false))),
        "CStringOps.strlen unterminated");

    // --- dynamic signature parsing (regression + positives)
    ck(
        "reg-dynamic-double-arrow",
        refuses(() -> FfiNative.parseDynamicSig("addr,int32->int32->int32", 2)),
        "second arrow accepted");
    FfiNative.DynamicSig legacy = FfiNative.parseDynamicSig("addr,int32->int32", 2);
    ck(
        "pos-dynamic-legacy-spelling",
        legacy.rawArgReps().length == 2 && "addr".equals(legacy.rawArgReps()[0]),
        "legacy lane0");
    FfiNative.DynamicSig bare = FfiNative.parseDynamicSig("int32->int32", 2);
    ck(
        "pos-dynamic-bare-spelling",
        bare.rawArgReps().length == 2 && "addr".equals(bare.rawArgReps()[0]),
        "bare normalization");
    ck(
        "neg-dynamic-arity",
        refuses(() -> FfiNative.parseDynamicSig("int32,int32->int32", 2)),
        "arity mismatch spelling accepted");
    ck(
        "neg-dynamic-no-funptr-arg",
        refuses(() -> FfiNative.parseDynamicSig("->int32", 0)),
        "missing FunPtr accepted");

    // --- memchr null owner (regression) and empties
    ck(
        "reg-memchr-null-owner-len0",
        refuses(() -> MallocOps.memchrOffset(null, 0L, 65, 0L)),
        "null owner len0 answered -1");
    ck("pos-memchr-empty", MallocOps.memchrOffset(ba, 0L, 65, 0L) == -1L, "empty span");

    // --- unsafe fast path eligibility (fail closed vs valid primitive)
    ck(
        "pos-unsafe-abs-eligible",
        UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", false, false),
        "abs unsafe row");
    ck(
        "neg-unsafe-safe-ineligible",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false),
        "safe lowered to unsafe");
    ck(
        "neg-unsafe-dynamic-ineligible",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", true, false),
        "dynamic on fast path");
    ck(
        "neg-unsafe-wrong-sig",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int64->int64", "unsafe", false, false),
        "wrong sig row");
    ck(
        "neg-unsafe-unknown-symbol",
        !UnsafeFfiFastPath.isUnsafeFastEligible("puts", "addr->int32", "unsafe", false, false),
        "unknown symbol row");

    // --- ForeignPtr / pointer-store refusals stay fail-closed
    ck(
        "neg-fptr-null-install-fallback",
        ForeignPtrOps.addConcFinalizer(null, null, null, null, null, null, null, null, null,
            null, null, null, null)
            == ForeignPtrOps.FALLBACK,
        "null install not FALLBACK");
    Fiber df = new Fiber(Abi.DEFAULT_FUEL, 1024, false);
    ck(
        "neg-fptr-drain-bad-label",
        ForeignPtrOps.DrainCode.CODE.run(99, df) == Abi.FAULT,
        "bad drain label");
    ck(
        "neg-writeaddr-null-value",
        refuses(() -> ByteArrayPointerOps.writeAddrArray(ba, 0L, null)),
        "null Addr value stored");

    System.out.println("failures=" + FAILURES);
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
