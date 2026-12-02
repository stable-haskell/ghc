// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code rts-thunks-cafs-audit} fail-closed guard pins for
 * {@link ThunkPapLayout} (offset/size bounds), {@link ApStack.FrameSnap}
 * (construction-time null refusal), and {@link CafRegistry} (null-key
 * read refusal).
 *
 * <p>Note [Rts Thunks Cafs Audit Guard Cases]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every leg below exercises a production path with no harness-only seam:
 * the real pure layout facts, real {@link ApStack.FrameSnap} snapshots,
 * and a real (instance-scoped, never the process-wide {@code RUNTIME})
 * {@link CafRegistry}. The suite pins (i) totality of the small-shape
 * layout facts with exact stride geometry, (ii) pre-allocation refusal
 * of shapes that leave the addressable offset range, and (iii)
 * construction/read-time refusal of null carriers and keys, with the
 * registry and the class left usable afterwards (retryability, not
 * poisoning). No benchmark, symbol, or posture name appears anywhere in
 * this file (INV-QUAL-006). The guards change nothing on reachable
 * shapes: CAF cells stay RTS-owned with no {@code <clinit>} reliance
 * (INV-RTS-003) and every read keeps its acquire pairing (INV-RTS-004).
 * See Note [Rts Thunks Cafs Audit Guard Cases].
 * See Note [Fail-Closed Carrier Guards].
 */
public final class RtsThunksCafsAuditCheck {
  private RtsThunksCafsAuditCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------------
  // ThunkPapLayout: small shapes stay total with exact stride geometry.
  // ------------------------------------------------------------------

  private static void offsetsEmptyExact() {
    int[] off = ThunkPapLayout.offsetsFor(0, 0);
    check("offsets.empty-exact", off.length == 0, "length=" + off.length);
  }

  private static void offsetsSmallStrideExact() {
    int[] off = ThunkPapLayout.offsetsFor(2, 1);
    int[] want = new int[] {0, 8, 16};
    boolean shape = off.length == want.length;
    for (int i = 0; shape && i < want.length; i++) {
      shape = off[i] == want[i];
    }
    int[] viaKind = ThunkPapLayout.fieldOffsets(Abi.THUNK, 2, 1);
    boolean kindSame = viaKind.length == want.length;
    for (int i = 0; kindSame && i < want.length; i++) {
      kindSame = viaKind[i] == want[i];
    }
    boolean consistent =
        ThunkPapLayout.dataSizeBytes(2, 1) == 40 && ThunkPapLayout.numericBase(2) == 32;
    check("offsets.small-stride-exact", shape && kindSame && consistent,
        "shape=" + shape + " kindSame=" + kindSame + " consistent=" + consistent);
  }

  // ------------------------------------------------------------------
  // ThunkPapLayout: unaddressable shapes refuse before any allocation.
  // ------------------------------------------------------------------

  private static String refuseMessage(Runnable r) {
    try {
      r.run();
    } catch (IllegalArgumentException expected) {
      return expected.getMessage();
    }
    return null;
  }

  private static void offsetsGiantRefused() {
    String overStride = refuseMessage(() -> ThunkPapLayout.offsetsFor(300_000_000, 0));
    String overStrideRefs = refuseMessage(() -> ThunkPapLayout.offsetsFor(0, 300_000_000));
    String overCount = refuseMessage(
        () -> ThunkPapLayout.offsetsFor(Integer.MAX_VALUE, 1));
    boolean ok = overStride != null && overStride.contains("exceeds addressable")
        && overStrideRefs != null && overStrideRefs.contains("exceeds addressable")
        && overCount != null && overCount.contains("overflows");
    check("offsets.giant-refused", ok,
        "stride=" + overStride + " refs=" + overStrideRefs + " count=" + overCount);
  }

  private static void offsetsNegativeRefused() {
    String negPtrs = refuseMessage(() -> ThunkPapLayout.offsetsFor(-1, 0));
    String negNonptrs = refuseMessage(() -> ThunkPapLayout.offsetsFor(0, -1));
    boolean ok = negPtrs != null && negPtrs.contains("negative")
        && negNonptrs != null && negNonptrs.contains("negative");
    check("offsets.negative-refused", ok,
        "ptrs=" + negPtrs + " nonptrs=" + negNonptrs);
  }

  private static void offsetsKindRefused() {
    String pap = refuseMessage(() -> ThunkPapLayout.fieldOffsets(Abi.PAP, 1, 1));
    String kind = refuseMessage(() -> ThunkPapLayout.nativeTypeFor(Abi.BLACKHOLE, 0, 0));
    boolean ok = pap != null && kind != null;
    check("offsets.kind-refused", ok, "pap=" + pap + " kind=" + kind);
  }

  // ------------------------------------------------------------------
  // ApStack.FrameSnap: valid snapshots round-trip, null Info refuses.
  // ------------------------------------------------------------------

  private static void framesnapValidRoundtrip() {
    Info info = Thunk.enterUpdateeFrame();
    ApStack.FrameSnap snap =
        new ApStack.FrameSnap(info, new long[] {1L, 2L}, new Object[] {"r0"});
    ApStack ap = new ApStack(List.of(snap));
    boolean ok = ap.frameCount() == 1
        && ap.wordsToRestore() == 2
        && ap.refsToRestore() == 2
        && ap.frames().get(0) == snap
        && snap.info == info;
    check("framesnap.valid-roundtrip", ok,
        "frames=" + ap.frameCount() + " words=" + ap.wordsToRestore()
            + " refs=" + ap.refsToRestore());
  }

  private static void framesnapNullInfoRefused() {
    String ctor = null;
    try {
      new ApStack.FrameSnap(null, new long[0], new Object[0]);
    } catch (NullPointerException expected) {
      ctor = expected.getMessage();
    }
    String adopt = null;
    try {
      ApStack.FrameSnap.adopt(null, new long[0], new Object[0]);
    } catch (NullPointerException expected) {
      adopt = expected.getMessage();
    }
    boolean ok = ctor != null && adopt != null;
    check("framesnap.null-info-refused", ok, "ctor=" + ctor + " adopt=" + adopt);
  }

  // ------------------------------------------------------------------
  // CafRegistry: instance round-trip intact, null keys refuse closed.
  // ------------------------------------------------------------------

  private static void cafRoundtripIntact() {
    CafRegistry reg = new CafRegistry();
    Object cell = new Object();
    Object resident = reg.putIfAbsent("mod.Sym", cell);
    boolean ok = resident == cell
        && reg.get("mod.Sym") == cell
        && reg.get("mod.Missing") == null
        && reg.size() == 1;
    reg.resetForTest();
    boolean isolated = reg.size() == 0;
    check("caf.roundtrip-intact", ok && isolated, "ok=" + ok + " isolated=" + isolated);
  }

  private static void cafNullKeyRefused() {
    CafRegistry reg = new CafRegistry();
    String get = null;
    try {
      reg.get(null);
    } catch (IllegalArgumentException expected) {
      get = expected.getMessage();
    }
    String lookup = null;
    try {
      CafRegistry.lookup(null);
    } catch (IllegalArgumentException expected) {
      lookup = expected.getMessage();
    }
    String put = null;
    try {
      reg.putIfAbsent(null, new Object());
    } catch (IllegalArgumentException expected) {
      put = expected.getMessage();
    }
    boolean sizeClean = reg.size() == 0;
    boolean ok = get != null && lookup != null && put != null && sizeClean;
    check("caf.null-key-refused", ok,
        "get=" + get + " lookup=" + lookup + " put=" + put + " sizeClean=" + sizeClean);
  }

  public static void main(String[] args) {
    offsetsEmptyExact();
    offsetsSmallStrideExact();
    offsetsGiantRefused();
    offsetsNegativeRefused();
    offsetsKindRefused();
    framesnapValidRoundtrip();
    framesnapNullInfoRefused();
    cafRoundtripIntact();
    cafNullKeyRefused();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("rts-thunks-cafs-audit-cases " + passed);
  }
}
