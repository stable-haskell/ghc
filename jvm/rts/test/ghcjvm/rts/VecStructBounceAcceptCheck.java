// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

/**
 * Bounce acceptance (Goal 0024 SIMD-S1 STRUCT lane, Lane B): STATIC SOURCE
 * SHAPE ONLY. Asserts the parked {@code VecStructBounce.hs} still carries
 * both halves of its contract in the established shape: the NOINLINE
 * floating-carrier builder, the non-parking twin with the vector used on
 * BOTH sides of the MVar take (textual order: first unpack, then {@code
 * takeMVar#}, then the second unpack), the true parking shape behind {@code
 * forkIO}, and the explicit unexecuted-status markers.
 *
 * <p>This check NEVER executes the bounce: it reads the fixture as text and
 * makes no execution, scheduling, or liveness claim. A SHAPE-OK verdict
 * means the source still matches the contract its header documents; it is
 * not a bounce pass and must never be reported as one. Execution needs the
 * coordinator-owned {@code fork#} lowering plus a scheduler-driving runner,
 * neither of which exists on this tip.
 *
 * <p>Run: {@code timeout 60 java -cp <rts-test>
 * ghcjvm.rts.VecStructBounceAcceptCheck
 * tests/primops/fixtures/vecstruct/VecStructBounce.hs} from the repository
 * root. Any missing marker, missing file, or missing unexecuted-status
 * note fails loudly; nothing is skipped.
 */
public final class VecStructBounceAcceptCheck {
  private VecStructBounceAcceptCheck() {}

  private static int markers;

  private static void marker(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAIL bounce shape: " + name + ": " + detail);
    }
    markers++;
    System.out.println("ok " + name);
  }

  private static void marker(String name, boolean ok) {
    marker(name, ok, "marker absent");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 1) {
      throw new IllegalArgumentException(
          "usage: VecStructBounceAcceptCheck VecStructBounce.hs");
    }
    Path fixture = Path.of(args[0]);
    if (!Files.isRegularFile(fixture)) {
      throw new AssertionError("FAIL bounce shape: fixture is not a file: " + fixture);
    }
    String text = Files.readString(fixture);
    List<String> lines = text.lines().toList();

    marker("spdx", lines.size() > 0
        && lines.get(0).equals("-- SPDX-License-Identifier: Apache-2.0"));
    marker("module-head",
        text.contains("module VecStructBounce (entry, blockingMain) where"));
    marker("builder-noinline", text.contains("{-# NOINLINE mkVec #-}"));
    marker("builder-packs-doublex2", text.contains("packDoubleX2#"));
    marker("entry-noinline", text.contains("{-# NOINLINE entry #-}"));
    marker("entry-newmvar", text.contains("newMVar#"));
    marker("entry-putmvar", text.contains("putMVar#"));
    marker("entry-takemvar", text.contains("takeMVar#"));

    // The vector is used on both sides of the take: the first unpack
    // precedes takeMVar# and a second unpack follows it.
    int firstUnpack = text.indexOf("unpackDoubleX2# v");
    int take = text.indexOf("takeMVar#");
    int lastUnpack = text.lastIndexOf("unpackDoubleX2# v");
    marker("live-across-take-order",
        firstUnpack >= 0 && take >= 0 && lastUnpack > take && firstUnpack < take,
        "firstUnpack=" + firstUnpack + " take=" + take + " lastUnpack=" + lastUnpack);

    marker("parking-forkio", text.contains("forkIO"));
    marker("parking-empty-mvar", text.contains("newEmptyMVar"));
    marker("parking-takemvar", text.contains("takeMVar m"));

    // The fixture must keep saying it is parked: silence here would let a
    // future reader mistake SHAPE-OK for an execution pass.
    marker("parked-marker", text.contains("parked unexecuted"));
    marker("coordinator-owned-marker", text.contains("coordinator-owned")
        && text.contains("Execution is"));

    System.out.println("vecstruct-bounce-accept SHAPE-OK markers=" + markers
        + " (STATIC ONLY -- bounce NOT executed; no execution claim)");
  }
}
