// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * RTS misc-frames audit triad (lane {@code rts-misc-frames-audit}).
 *
 * <p>Pins two lifetime repairs in the owned Stackage FFI shim surface plus
 * the frame-contract anchors of the five audited stack-frame files:
 *
 * <ul>
 *   <li>SQLite statement lifetime: {@code Stmt} operations after {@code
 *       MemDb.close()} silently kept operating on the retired database
 *       (an INSERT even committed). Every statement entry point now fails
 *       closed with {@code ShimException} once its database is closed.
 *       The negative legs below fail on the pre-fix code and pass after.
 *   <li>Compression-stream lifetime: {@code DeflateStream}/{@code
 *       InflateStream} use after {@code close()} escaped the raw JDK
 *       {@code IllegalStateException}, violating the documented
 *       fail-closed-with-{@code ShimException} contract. Both streams now
 *       refuse {@code addInput}/{@code finish} after close; {@code close}
 *       itself stays idempotent.
 *   <li>Frame anchors (audited clean, pinned against regressions): the
 *       annotate/apply/capture/prompt/profile frame geometries, reserve
 *       discipline, pop symmetry, and the prompt label refusal.
 * </ul>
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: use-after-close legs fail on the pre-fix sources;
 *   <li>positive (+): valid lifecycles keep exact behavior (SQLite
 *       insert/select/reset/rebind, deflate/inflate roundtrips, stream
 *       double-close idempotence, double-finish refusal);
 *   <li>negative (-): use-after-close across every statement/stream entry
 *       point refuses deterministically with {@code ShimException}.
 * </ul>
 */
public final class RtsMiscFramesAuditTriadCheck {
  private RtsMiscFramesAuditTriadCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    } else {
      passed++;
    }
  }

  private static void checkShimRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected ShimException, nothing thrown");
    } catch (StackageFfiShims.ShimException e) {
      check(name, true, "");
    } catch (Throwable t) {
      check(name, false, "wrong refusal: " + t);
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void pushStop(Fiber f) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("stop reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
  }

  private static StackageFfiShims.MemDb freshDb() {
    StackageFfiShims.MemDb db = new StackageFfiShims.MemDb();
    db.createTable("t", "a", "b");
    return db;
  }

  // Regression + negative: SQLite statement dies with its database. -------

  private static void sqliteUseAfterClose() {
    StackageFfiShims.MemDb db = freshDb();
    StackageFfiShims.Stmt ins = db.prepare("INSERT INTO t VALUES (?, ?)");
    ins.bindLong(1, 1L);
    ins.bindText(2, "one");
    db.close();
    checkShimRefused("misc-frames-neg-sqlite-step-after-close", ins::step);
    checkShimRefused("misc-frames-neg-sqlite-bind-after-close",
        () -> ins.bindLong(1, 2L));
    checkShimRefused("misc-frames-neg-sqlite-bindtext-after-close",
        () -> ins.bindText(2, "two"));
    checkShimRefused("misc-frames-neg-sqlite-reset-after-close", ins::reset);
    checkShimRefused("misc-frames-neg-sqlite-clear-after-close",
        ins::clearBindings);
    checkShimRefused("misc-frames-neg-sqlite-columncount-after-close",
        ins::columnCount);
    ins.close();

    StackageFfiShims.MemDb db2 = freshDb();
    try (StackageFfiShims.Stmt seed = db2.prepare("INSERT INTO t VALUES (?, ?)")) {
      seed.bindLong(1, 7L);
      seed.bindText(2, "seven");
      check("misc-frames-sqlite-seed-insert", !seed.step(), "step");
    }
    StackageFfiShims.Stmt sel = db2.prepare("SELECT a, b FROM t");
    check("misc-frames-sqlite-seed-select", sel.step(), "no row");
    db2.close();
    checkShimRefused("misc-frames-neg-sqlite-select-after-close", sel::step);
    checkShimRefused("misc-frames-neg-sqlite-column-after-close",
        () -> sel.columnLong(0));
    checkShimRefused("misc-frames-neg-sqlite-reset-select-after-close",
        sel::reset);
    sel.close();
    db2.close();
  }

  private static void sqliteLifecycle() {
    StackageFfiShims.MemDb db = freshDb();
    try {
      try (StackageFfiShims.Stmt ins = db.prepare("INSERT INTO t VALUES (?, ?)")) {
        ins.bindLong(1, 1L);
        ins.bindText(2, "one");
        check("misc-frames-sqlite-insert", !ins.step(), "insert step");
        ins.reset();
        ins.bindLong(1, 2L);
        ins.bindText(2, "two");
        check("misc-frames-sqlite-rebind", !ins.step(), "rebind step");
      }
      try (StackageFfiShims.Stmt sel = db.prepare("SELECT a, b FROM t")) {
        check("misc-frames-sqlite-colcount", sel.columnCount() == 2,
            "cols=" + sel.columnCount());
        int n = 0;
        long sum = 0;
        while (sel.step()) {
          sum += sel.columnLong(0);
          n++;
        }
        check("misc-frames-sqlite-select", n == 2 && sum == 3L,
            "n=" + n + " sum=" + sum);
      }
      checkShimRefused("misc-frames-sqlite-prepare-after-close",
          () -> {
            db.close();
            db.prepare("SELECT a FROM t");
          });
    } finally {
      db.close();
    }
  }

  // Regression + negative: compression streams die loudly on close. ----------

  private static void streamsUseAfterClose() {
    byte[] data = new byte[] {1, 2, 3, 4, 5};
    StackageFfiShims.DeflateStream ds = new StackageFfiShims.DeflateStream(6);
    try {
      ds.addInput(data);
    } finally {
      ds.close();
      ds.close();
    }
    check("misc-frames-deflate-double-close", true, "");
    checkShimRefused("misc-frames-neg-deflate-add-after-close",
        () -> ds.addInput(data));
    checkShimRefused("misc-frames-neg-deflate-finish-after-close", ds::finish);

    StackageFfiShims.InflateStream is = new StackageFfiShims.InflateStream();
    is.close();
    is.close();
    check("misc-frames-inflate-double-close", true, "");
    checkShimRefused("misc-frames-neg-inflate-add-after-close",
        () -> is.addInput(data));
    checkShimRefused("misc-frames-neg-inflate-finish-after-close",
        () -> is.finish(1024));
  }

  private static void streamsLifecycle() {
    byte[] data = new byte[4096];
    for (int i = 0; i < data.length; i++) {
      data[i] = (byte) (i * 31 + 7);
    }
    byte[] packed;
    try (StackageFfiShims.DeflateStream ds = new StackageFfiShims.DeflateStream(6)) {
      ds.addInput(Arrays.copyOfRange(data, 0, 1024));
      ds.addInput(Arrays.copyOfRange(data, 1024, data.length));
      packed = ds.finish();
      checkShimRefused("misc-frames-deflate-double-finish", ds::finish);
    }
    check("misc-frames-deflate-packed", packed.length > 0 && packed.length < data.length,
        "packed=" + packed.length);
    byte[] inflated;
    try (StackageFfiShims.InflateStream is = new StackageFfiShims.InflateStream()) {
      is.addInput(Arrays.copyOfRange(packed, 0, packed.length / 2));
      is.addInput(Arrays.copyOfRange(packed, packed.length / 2, packed.length));
      inflated = is.finish(1 << 20);
      checkShimRefused("misc-frames-inflate-double-finish",
          () -> is.finish(1 << 20));
    }
    check("misc-frames-inflate-roundtrip", Arrays.equals(inflated, data),
        "len=" + inflated.length);
  }

  // Frame anchors: the five audited frame files, pinned. --------------------

  private static void annotateAnchors() {
    Info frame = AnnotateStackFrame.frame();
    check("misc-frames-annotate-kind", frame.kind == Abi.RETURN_POINT,
        "kind=" + frame.kind);
    check("misc-frames-annotate-geom",
        frame.wordArgs == 0 && frame.refArgs == 0
            && frame.wordSlots == 0 && frame.refSlots == 1,
        frame.wordArgs + "W/" + frame.refArgs + "R");
    check("misc-frames-annotate-isframe",
        AnnotateStackFrame.isFrame(frame)
            && !AnnotateStackFrame.isFrame(null)
            && !AnnotateStackFrame.isFrame(MaskFrame.frame()),
        "brand");
    Info site = AnnotateStackFrame.frameFor(2, 2);
    check("misc-frames-annotate-site",
        site.wordArgs == 2 && site.refArgs == 2 && site.code == frame.code,
        site.wordArgs + "W/" + site.refArgs + "R");
    try {
      AnnotateStackFrame.frameFor(-1, 0);
      check("misc-frames-annotate-neg-geom", false, "accepted");
    } catch (IllegalArgumentException e) {
      check("misc-frames-annotate-neg-geom", true, "");
    }
    try {
      AnnotateStackFrame.frameFor(0, Abi.REGISTER_CAPACITY + 1);
      check("misc-frames-annotate-oversize-geom", false, "accepted");
    } catch (IllegalArgumentException e) {
      check("misc-frames-annotate-oversize-geom", true, "");
    }
    Fiber tiny = new Fiber(Abi.DEFAULT_FUEL, 1, false);
    pushStop(tiny);
    check("misc-frames-annotate-push-reserve",
        !AnnotateStackFrame.push(tiny, "ann"), "accepted without room");

    Fiber f = fiber();
    pushStop(f);
    Object payload = new Object();
    check("misc-frames-annotate-push",
        AnnotateStackFrame.push(f, payload), String.valueOf(f.faultMessage()));
    check("misc-frames-annotate-top", f.topInfo() == frame,
        String.valueOf(f.topInfo()));
    check("misc-frames-annotate-run",
        AnnotateStackFrame.frame().code.run(0, f) == Abi.RETURN
            && f.stackDepthRefs() == 1,
        "depth=" + f.stackDepthRefs());
    check("misc-frames-annotate-push-site",
        AnnotateStackFrame.push(f, payload, 1, 1), String.valueOf(f.faultMessage()));
    HsException raised = new HsException(HsException.USER, new Object());
    f.raise(raised);
    check("misc-frames-annotate-unwind",
        AnnotateStackFrame.frame().code.unwind(f) == Abi.RAISE
            && f.raised == raised && f.stackDepthRefs() == 1,
        "depth=" + f.stackDepthRefs());
  }

  private static void applyCaptureAnchors() {
    Info word = ApplyFrame.word();
    Info ref = ApplyFrame.ref();
    Info voidFrame = ApplyFrame.voidFrame();
    check("misc-frames-apply-word-geom",
        word.kind == Abi.RETURN_POINT && word.wordSlots == 1 && word.refSlots == 0,
        "slots");
    check("misc-frames-apply-ref-geom",
        ref.kind == Abi.RETURN_POINT && ref.wordSlots == 0 && ref.refSlots == 1,
        "slots");
    check("misc-frames-apply-void-abi",
        voidFrame.kind == Abi.RETURN_POINT && voidFrame.refArgs == 1
            && voidFrame.wordSlots == 0 && voidFrame.refSlots == 0,
        "marker-only void frame");

    Fiber f = fiber();
    pushStop(f);
    check("misc-frames-capture-push", CaptureFrame.push(f),
        String.valueOf(f.faultMessage()));
    check("misc-frames-capture-top", f.topInfo() == CaptureFrame.frame(),
        String.valueOf(f.topInfo()));
    check("misc-frames-capture-run",
        CaptureFrame.frame().code.run(0, f) == Abi.RETURN
            && f.stackDepthRefs() == 1,
        "depth=" + f.stackDepthRefs());
  }

  private static void promptProfileAnchors() {
    Info frame = PromptFrame.frame();
    check("misc-frames-prompt-geom",
        frame.kind == Abi.RETURN_POINT && frame.wordArgs == 0 && frame.refArgs == 1
            && frame.wordSlots == 0 && frame.refSlots == 1,
        "geometry");
    check("misc-frames-prompt-info", frame.code.info(0) == frame, "info");
    try {
      frame.code.info(1);
      check("misc-frames-prompt-info-label", false, "accepted label 1");
    } catch (IllegalArgumentException e) {
      check("misc-frames-prompt-info-label", true, "");
    }
    Fiber f = fiber();
    pushStop(f);
    PromptTag tag = PromptTag.fresh();
    if (!f.reserve(0, 2)) {
      throw new AssertionError("prompt reserve: " + f.faultMessage());
    }
    f.pushR(tag);
    f.pushInfo(frame);
    check("misc-frames-prompt-run",
        frame.code.run(0, f) == Abi.RETURN && f.stackDepthRefs() == 1,
        "depth=" + f.stackDepthRefs());
    if (!f.reserve(0, 2)) {
      throw new AssertionError("prompt reserve: " + f.faultMessage());
    }
    f.pushR(tag);
    f.pushInfo(frame);
    HsException raised = new HsException(HsException.USER, new Object());
    f.raise(raised);
    check("misc-frames-prompt-unwind",
        frame.code.unwind(f) == Abi.RAISE && f.raised == raised
            && f.stackDepthRefs() == 1,
        "depth=" + f.stackDepthRefs());

    Fiber g = fiber();
    pushStop(g);
    check("misc-frames-profile-push", ProfileFrame.push(g, "lbl"),
        String.valueOf(g.faultMessage()));
    check("misc-frames-profile-top", g.topInfo() == ProfileFrame.frame(),
        String.valueOf(g.topInfo()));
    check("misc-frames-profile-run",
        ProfileFrame.frame().code.run(0, g) == Abi.RETURN
            && g.stackDepthRefs() == 1,
        "depth=" + g.stackDepthRefs());
    check("misc-frames-profile-push-again", ProfileFrame.push(g, "lbl2"),
        String.valueOf(g.faultMessage()));
    HsException raised2 = new HsException(HsException.USER, new Object());
    g.raise(raised2);
    check("misc-frames-profile-unwind",
        ProfileFrame.frame().code.unwind(g) == Abi.RAISE
            && g.raised == raised2 && g.stackDepthRefs() == 1,
        "depth=" + g.stackDepthRefs());
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: RtsMiscFramesAuditTriadCheck");
    }
    sqliteUseAfterClose();
    sqliteLifecycle();
    streamsUseAfterClose();
    streamsLifecycle();
    annotateAnchors();
    applyCaptureAnchors();
    promptProfileAnchors();
    if (FAILURES.isEmpty()) {
      System.out.println("ok rts-misc-frames-audit-triad (" + passed + " checks)");
    } else {
      System.out.println("FAIL rts-misc-frames-audit-triad: " + FAILURES.size() + " failed");
      System.exit(1);
    }
  }
}
