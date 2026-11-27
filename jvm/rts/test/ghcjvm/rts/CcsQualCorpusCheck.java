// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Lane-29 {@code -prof} / {@code -xc} multi-module qual corpus (INV-QUAL-007).
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in
 * {@link CostCentreStack}.
 *
 * <p>Positive (+): a three-module corpus ({@code QLibA} leaf,
 * {@code QLibB} mid, {@code QMain} driver) records exact inherited
 * allocation/time attribution (nested pushes, CAF re-entry at zero
 * alloc, PAP creation-site inheritance, per-path ticks with exact
 * totals); the flat and tree {@code .prof} writers render
 * deterministic byte-identical reports with exact {@code TOTAL} lines
 * and per-path {@code %TIME}/{@code %ALLOC} shares; self/mutual
 * recursion compresses to its cycle core; and {@code -xc} names the
 * exact delivery/abort site across async zero-allocation, capturing,
 * masked-handler, and STM abort/retry unwind boundaries.
 *
 * <p>Negative (-): gate OFF stays inert; null/empty path and writer
 * inputs fail closed; cyclic paths compress (self to one section,
 * mutual to its core plus {@code " (recursive)"}); corrupt
 * {@code SetCcsFrame} residues fault in the return, unwind, and both
 * async legs; truncated frames fault without throwing; deep stacks
 * past {@link CostCentreStack#MAX_PATH_DEPTH} record the compressed
 * key (never a raw multi-thousand-section key); the live maps refuse
 * new keys past budget while existing keys still update; {@code -xc}
 * truncates past {@link ProfReportEmitter#MAX_XC_FRAMES}; and tiny
 * fibers refuse pushes past their stack limit without touching the
 * carrier or the counters.
 *
 * <p>Regression: the exact fixed defect — the async unwind dropped
 * {@code SetCcsFrame} slots without restoring the carrier, leaking
 * the raised region's CCS — plus frozen Slice-1/3/4/5 surfaces (flat
 * totals invariant, GHC writer shape, raise-site snapshot, gates
 * default off) stay green.
 */
public final class CcsQualCorpusCheck {
  private CcsQualCorpusCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + why);
    } else {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private static void check(String why, boolean ok, Throwable t) {
    check(why, ok);
    if (!ok && t != null) {
      System.out.println("  cause: " + t);
    }
  }

  private static void expectThrow(String why, Runnable r) {
    boolean threw = false;
    try {
      r.run();
    } catch (IllegalArgumentException | NullPointerException e) {
      threw = true;
    }
    check(why, threw);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  private static void arm() {
    ProfReportEmitter.apply(
        ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
  }

  private static final CostCentreStack.CostCentre Q_MAIN =
      CostCentreStack.CostCentre.intern("QMain", "main");
  private static final CostCentreStack.CostCentre Q_MID =
      CostCentreStack.CostCentre.intern("QLibB", "mid");
  private static final CostCentreStack.CostCentre Q_LEAF =
      CostCentreStack.CostCentre.intern("QLibA", "leaf");
  private static final CostCentreStack.CostCentre Q_FIB =
      CostCentreStack.CostCentre.intern("QMain", "fib");
  private static final CostCentreStack.CostCentre Q_EVEN =
      CostCentreStack.CostCentre.intern("QLibA", "even");
  private static final CostCentreStack.CostCentre Q_ODD =
      CostCentreStack.CostCentre.intern("QLibB", "odd");
  private static final CostCentreStack.CostCentre Q_CAF =
      CostCentreStack.CostCentre.intern("QLibB", "CAF");

  private static ProfReportEmitter.ProfSample sampleOf(
      List<ProfReportEmitter.ProfSample> ss, String module, String centre) {
    for (ProfReportEmitter.ProfSample s : ss) {
      if (s.module().equals(module) && s.centre().equals(centre)) {
        return s;
      }
    }
    return null;
  }

  private static ProfReportEmitter.PathSample pathOf(
      List<ProfReportEmitter.PathSample> ps, String path) {
    for (ProfReportEmitter.PathSample s : ps) {
      if (s.path().equals(path)) {
        return s;
      }
    }
    return null;
  }

  /** Drain a synchronous unwind frame by frame (mirrors Dispatcher.unwindRaise). */
  private static int drainSync(Fiber f, int st) {
    int guard = 0;
    while (st == Abi.RAISE && f.stackDepthRefs() > 0 && guard++ < 50) {
      st = f.topInfo().code.unwind(f);
    }
    return st;
  }

  /** Body for the capturing-walk suspension: never runs, only names the thunk. */
  private static final class Capturer extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "q-capturer", 0, 0, 0, 0);

    private Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("q-capturer must never run");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // Positive (+): three-module nested attribution with exact totals.
  private static void positiveCorpusTree() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      Fiber f = fiber();
      check("corpus pushes main", CostCentreStack.pushCcs(f, Q_MAIN));
      check("corpus pushes mid", CostCentreStack.pushCcs(f, Q_MID));
      check("corpus pushes leaf", CostCentreStack.pushCcs(f, Q_LEAF));
      check("corpus notes leaf alloc", CostCentreStack.noteAlloc(f, 40));
      String leafPath = "QLibA.leaf:QLibB.mid:QMain.main";
      String midPath = "QLibB.mid:QMain.main";
      String mainPath = "QMain.main";
      var samples = ProfReportEmitter.snapshotSamples();
      var sMain = sampleOf(samples, "QMain", "main");
      var sMid = sampleOf(samples, "QLibB", "mid");
      var sLeaf = sampleOf(samples, "QLibA", "leaf");
      check("main sample exact",
          sMain != null && sMain.ticks() == 1 && sMain.allocBytes() == 16 && sMain.entries() == 1);
      check("mid sample exact",
          sMid != null && sMid.ticks() == 1 && sMid.allocBytes() == 16 && sMid.entries() == 1);
      check("leaf inherits alloc",
          sLeaf != null && sLeaf.ticks() == 1 && sLeaf.allocBytes() == 56 && sLeaf.entries() == 1);
      var paths = ProfReportEmitter.snapshotPaths();
      var pLeaf = pathOf(paths, leafPath);
      var pMid = pathOf(paths, midPath);
      var pMain = pathOf(paths, mainPath);
      check("leaf path exact",
          pLeaf != null && pLeaf.ticks() == 1 && pLeaf.allocBytes() == 56
              && pLeaf.entries() == 1 && pLeaf.depth() == 3);
      check("mid path exact",
          pMid != null && pMid.ticks() == 1 && pMid.allocBytes() == 16 && pMid.depth() == 2);
      check("main path exact",
          pMain != null && pMain.ticks() == 1 && pMain.allocBytes() == 16 && pMain.depth() == 1);
      Path dir = Files.createTempDirectory("ccs-qual-corpus");
      Path flat1 = dir.resolve("flat1.prof");
      Path flat2 = dir.resolve("flat2.prof");
      Path tree1 = dir.resolve("tree1.prof");
      Path tree2 = dir.resolve("tree2.prof");
      check("flat writes", ProfReportEmitter.writeLiveProfReport(flat1, "qmain"));
      check("flat rewrites", ProfReportEmitter.writeLiveProfReport(flat2, "qmain"));
      check("tree writes", ProfReportEmitter.writeLiveProfTreeReport(tree1, "qmain"));
      check("tree rewrites", ProfReportEmitter.writeLiveProfTreeReport(tree2, "qmain"));
      String flat = Files.readString(flat1, StandardCharsets.UTF_8);
      String tree = Files.readString(tree1, StandardCharsets.UTF_8);
      check("flat deterministic",
          flat.equals(Files.readString(flat2, StandardCharsets.UTF_8)));
      check("tree deterministic",
          tree.equals(Files.readString(tree2, StandardCharsets.UTF_8)));
      check("flat totals exact",
          flat.contains("TOTAL\t-\t100.0\t100.0\t3\t88\t3"));
      check("tree totals exact",
          tree.contains("TOTAL\t-\t100.0\t100.0\t3\t88\t3"));
      check("flat top-first order",
          flat.indexOf("leaf\tQLibA\t") < flat.indexOf("mid\tQLibB\t")
              && flat.indexOf("mid\tQLibB\t") < flat.indexOf("main\tQMain\t"));
      int leafRow = tree.indexOf(leafPath);
      int midRow = tree.indexOf(midPath);
      int mainRow = tree.indexOf(mainPath);
      check("tree rows present", leafRow >= 0 && midRow >= 0 && mainRow >= 0);
      check("tree top-first order", leafRow < midRow && midRow < mainRow);
      check("tree indents depth",
          tree.contains("    " + leafPath) && tree.contains("  " + midPath));
      check("tree shares exact", tree.contains("33.3") && tree.contains("63.6"));
      check("reports carry no timestamps",
          !flat.matches("(?s).*\\d{4}-\\d{2}-\\d{2}.*")
              && !tree.matches("(?s).*\\d{4}-\\d{2}-\\d{2}.*"));
      System.out.println("QUAL-CORPUS flat-total 3 88 3");
      System.out.println("QUAL-CORPUS tree-total 3 88 3");
      System.out.println("QUAL-CORPUS tree-paths 3");
    } catch (Throwable t) {
      check("corpus tree", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): CAF re-entry records ticks with zero alloc; PAP inherits.
  private static void positiveCafAndPap() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      Fiber f = fiber();
      CostCentreStack saved = CostCentreStack.EMPTY.push(Q_CAF);
      check("caf enter one", CostCentreStack.enterCaf(f, saved));
      check("caf enter two", CostCentreStack.enterCaf(f, saved));
      var s = sampleOf(ProfReportEmitter.snapshotSamples(), "QLibB", "CAF");
      check("caf ticks count re-entries",
          s != null && s.ticks() == 2 && s.entries() == 2);
      check("caf alloc stays zero", s != null && s.allocBytes() == 0);
      var p = pathOf(ProfReportEmitter.snapshotPaths(), "QLibB.CAF");
      check("caf path ticks without alloc",
          p != null && p.ticks() == 2 && p.allocBytes() == 0 && p.entries() == 2);
      Fiber g = fiber();
      check("pap setup pushes caller", CostCentreStack.pushCcs(g, Q_MAIN));
      CostCentreStack papSaved = CostCentreStack.EMPTY.push(Q_LEAF);
      check("pap enters", CostCentreStack.enterPap(g, papSaved));
      check("pap inherits caller below",
          "QLibA.leaf:QMain.main".equals(CostCentreStack.currentOf(g).ccsPath()));
      check("pap setup notes alloc", CostCentreStack.noteAlloc(g, 32));
      var leaf = sampleOf(ProfReportEmitter.snapshotSamples(), "QLibA", "leaf");
      check("pap head exact",
          leaf != null && leaf.ticks() == 1 && leaf.allocBytes() == 48 && leaf.entries() == 1);
      var pp = pathOf(ProfReportEmitter.snapshotPaths(), "QLibA.leaf:QMain.main");
      check("pap path exact",
          pp != null && pp.ticks() == 1 && pp.allocBytes() == 48
              && pp.entries() == 1 && pp.depth() == 2);
      System.out.println("QUAL-CORPUS caf-ticks 2 caf-alloc 0");
      System.out.println("QUAL-CORPUS pap-path QLibA.leaf:QMain.main 1 48 1");
    } catch (Throwable t) {
      check("caf and pap", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): self/mutual recursion compresses to the cycle core.
  private static void positiveRecursion() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      Fiber f = fiber();
      for (int i = 0; i < 4; i++) {
        if (!CostCentreStack.pushCcs(f, Q_FIB)) {
          check("recursion pushes nest", false);
          return;
        }
      }
      var s = sampleOf(ProfReportEmitter.snapshotSamples(), "QMain", "fib");
      check("self-recursive ticks exact",
          s != null && s.ticks() == 4 && s.allocBytes() == 64 && s.entries() == 4);
      var paths = ProfReportEmitter.snapshotPaths();
      check("self-recursive prefixes exact",
          pathOf(paths, "QMain.fib") != null
              && pathOf(paths, "QMain.fib:QMain.fib") != null
              && pathOf(paths, "QMain.fib:QMain.fib:QMain.fib") != null);
      check("self cycle compresses",
          "QMain.fib".equals(CostCentreStack.compressCcsPath("QMain.fib:QMain.fib:QMain.fib")));
      check("mutual cycle compresses",
          "QLibB.odd:QLibA.even (recursive)".equals(
              CostCentreStack.compressCcsPath("QLibB.odd:QLibA.even:QLibB.odd:QLibA.even")));
      check("compression idempotent",
          CostCentreStack.compressCcsPath("QLibB.odd:QLibA.even (recursive)")
              .equals("QLibB.odd:QLibA.even (recursive)"));
      check("empty compresses to itself",
          "<no-ccs>".equals(CostCentreStack.compressCcsPath("<no-ccs>")));
      check("compressed depths exact",
          CostCentreStack.compressedDepth("QMain.fib") == 1
              && CostCentreStack.compressedDepth("QLibB.odd:QLibA.even (recursive)") == 2
              && CostCentreStack.compressedDepth("<no-ccs>") == 1);
      // Deep mutual recursion records the compressed key, never the raw one.
      RtsSwitchPoints.resetForTests();
      arm();
      CostCentreStack deep = CostCentreStack.EMPTY;
      for (int i = 0; i < 300; i++) {
        deep = deep.push(Q_EVEN).push(Q_ODD);
      }
      check("deep stack built", deep.depth() == 600);
      ProfReportEmitter.notePathEntry(deep, 0);
      var deepPaths = ProfReportEmitter.snapshotPaths();
      String core = "QLibB.odd:QLibA.even (recursive)";
      var agg = pathOf(deepPaths, core);
      check("deep stack records compressed key",
          agg != null && agg.ticks() == 1 && agg.entries() == 1);
      boolean rawLeaked = false;
      for (ProfReportEmitter.PathSample ps : deepPaths) {
        int sections = 1;
        for (int i = 0; i < ps.path().length(); i++) {
          if (ps.path().charAt(i) == ':') {
            sections++;
          }
        }
        if (sections > CostCentreStack.MAX_PATH_DEPTH) {
          rawLeaked = true;
        }
      }
      check("no raw deep key recorded", !rawLeaked);
      // Self-recursion aggregates: the depth-1 prefix merges into the
      // compressed row (documented boundary, not double counting).
      RtsSwitchPoints.resetForTests();
      arm();
      CostCentreStack one = CostCentreStack.EMPTY.push(Q_FIB);
      CostCentreStack many = one;
      for (int i = 0; i < 600; i++) {
        many = many.push(Q_FIB);
      }
      ProfReportEmitter.notePathEntry(one, 0);
      ProfReportEmitter.notePathEntry(many, 0);
      var merged = ProfReportEmitter.snapshotCompressedPaths();
      check("self recursion aggregates to one row",
          merged.size() == 1 && merged.get(0).ticks() == 2
              && "QMain.fib".equals(merged.get(0).path()));
      System.out.println("QUAL-CORPUS cycle-core " + core);
      System.out.println("QUAL-CORPUS self-ticks 4 self-alloc 64");
    } catch (Throwable t) {
      check("recursion", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): real throwTo delivery unwinds with the CCS exact.
  private static void positiveAsyncThrowTo() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("QAsync", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("QAsync", "down");
      AsyncHarness h = new AsyncHarness();
      Fiber f = fiber();
      check("async setup pushes caller", CostCentreStack.pushCcs(f, main));
      f.mask = Abi.UNMASKED;
      check("async setup pushes mask", MaskFrame.push(f, Abi.UNMASKED));
      check("async setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "async-boom");
      h.throwTo(f, ex, "qual-corpus");
      int delivered = h.tryDeliver(f, "qual-corpus-site");
      check("throwTo delivers at safe point", delivered == Abi.RAISE);
      check("delivery installs the request", f.raised == ex && f.deliveringAsync);
      check("delivery stamps the target site",
          ex.raiseCcs() != null && "QAsync.down:QAsync.main".equals(ex.raiseCcs().ccsPath()));
      int st = AsyncUnwind.run(f);
      check("async unwind runs to bottom", st == Abi.FAULT);
      check("async unwind restores empty CCS",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("async unwind restores mask", f.mask == Abi.UNMASKED);
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("xc names the delivery site after full unwind",
          body.isPresent() && body.get().contains("QAsync.down:QAsync.main"));
      System.out.println("QUAL-CORPUS async-xc QAsync.down:QAsync.main");
    } catch (Throwable t) {
      check("async throwTo", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): the capturing walk restores the CCS and publishes the suspension.
  private static void positiveAsyncCapture() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("QCap", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("QCap", "down");
      Fiber f = fiber();
      check("capture setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("capture catch pushes",
          CatchFrame.push(f, ProfileFrame.frame(), Abi.UNMASKED));
      check("capture setup pushes callee", CostCentreStack.pushCcs(f, down));
      Capturer body = new Capturer();
      Thunk t = new Thunk(Info.thunk(body, 0, "q-capture"));
      if (!f.reserve(0, 2)) {
        check("capture reserve", false);
        return;
      }
      f.pushR(t);
      f.pushInfo(ThunkUpdate.frame());
      HsException ex = new HsException(HsException.USER, "capture-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      int st = AsyncUnwind.run(f);
      check("capturing walk installs handler", st == Abi.CONTINUE);
      check("capturing walk restores handler-time CCS",
          "QCap.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("capturing walk publishes suspension",
          t.stateAcquire() == Thunk.INDIRECTION && t.payload() instanceof ApStack);
      check("capturing walk keeps delivery site",
          ex.raiseCcs() != null
              && "QCap.down:QCap.main".equals(ex.raiseCcs().ccsPath()));
      System.out.println("QUAL-CORPUS capture-xc QCap.down:QCap.main");
    } catch (Throwable t) {
      check("async capture", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): masked delivery to a handler keeps the handler-time CCS.
  private static void positiveMaskedToHandler() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("QMask", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("QMask", "down");
      Fiber f = fiber();
      check("masked setup pushes caller", CostCentreStack.pushCcs(f, main));
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      check("masked catch pushes",
          CatchFrame.push(f, ProfileFrame.frame(), Abi.MASKED_INTERRUPTIBLE));
      check("masked setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "masked-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      int st = AsyncUnwind.run(f);
      check("masked async installs handler", st == Abi.CONTINUE);
      check("masked async keeps caller CCS",
          "QMask.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("masked async keeps mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
      check("masked async clears raise", f.raised == null);
      System.out.println("QUAL-CORPUS masked-ccs QMask.main");
    } catch (Throwable t) {
      check("masked to handler", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): async delivery across an STM boundary restores CCS and txn.
  private static void positiveAsyncThroughStm() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("QStmA", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("QStmA", "down");
      Fiber f = fiber();
      check("stm-a setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("stm-a atomically pushes", AtomicallyFrame.push(f, new Object()));
      check("stm-a setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "stm-async-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      int st = AsyncUnwind.run(f);
      check("stm async unwind runs to bottom", st == Abi.FAULT);
      check("stm async unwind restores empty CCS",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("stm async unwind restores parent txn", f.currentTxn == null);
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("stm async xc names the delivery site",
          body.isPresent() && body.get().contains("QStmA.down:QStmA.main"));
      System.out.println("QUAL-CORPUS stm-async-xc QStmA.down:QStmA.main");
    } catch (Throwable t) {
      check("async through stm", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): a USER abort through atomically unwinds with CCS and txn restored.
  private static void positiveStmUserAbort() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("QStm", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("QStm", "down");
      Fiber f = fiber();
      check("stm setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("atomically pushes", AtomicallyFrame.push(f, new Object()));
      check("stm setup pushes callee", CostCentreStack.pushCcs(f, down));
      int st = RaiseOps.raise(f, "stm-boom");
      check("stm abort raises", st == Abi.RAISE);
      st = drainSync(f, st);
      check("stm abort drains", st == Abi.RAISE && f.stackDepthRefs() == 0);
      check("stm abort restores empty CCS",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("stm abort restores parent txn", f.currentTxn == null);
      check("stm abort keeps payload",
          f.raised != null && HsException.USER.equals(f.raised.tag()));
      var body = ProfReportEmitter.xcTrace(
          f, f.raised instanceof HsException h ? h : null);
      check("stm abort xc names the raise site",
          body.isPresent() && body.get().contains("QStm.down:QStm.main"));
      System.out.println("QUAL-CORPUS stm-xc QStm.down:QStm.main");
    } catch (Throwable t) {
      check("stm user abort", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): an STM retry abort unwinds with CCS restored and -xc naming the site.
  private static void positiveStmRetryAbort() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("QRetry", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("QRetry", "down");
      Fiber f = fiber();
      check("retry setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("retry atomically pushes", AtomicallyFrame.push(f, new Object()));
      check("retry catchStm pushes",
          CatchStmFrame.push(f, new Object(), new Object()));
      check("retry setup pushes callee", CostCentreStack.pushCcs(f, down));
      int st = f.raise(new HsException(HsException.STM_RETRY, null));
      check("retry raises", st == Abi.RAISE);
      st = drainSync(f, st);
      check("retry abort drains", st == Abi.RAISE && f.stackDepthRefs() == 0);
      check("retry abort restores empty CCS",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("retry abort restores parent txn", f.currentTxn == null);
      check("retry abort raises blockedIndefinitely",
          f.raised != null && HsException.USER.equals(f.raised.tag()));
      var body = ProfReportEmitter.xcTrace(
          f, f.raised instanceof HsException h ? h : null);
      check("xc names the abort-time site",
          body.isPresent() && body.get().contains("QRetry.main"));
      System.out.println("QUAL-CORPUS retry-xc QRetry.main");
    } catch (Throwable t) {
      check("stm retry abort", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): gate OFF keeps every corpus seam inert.
  private static void negativeGateOff() {
    RtsSwitchPoints.resetForTests();
    try {
      check("profiling off by default", !RtsSwitchPoints.isProfilingEnabled());
      check("xc off by default", !RtsSwitchPoints.isXcEnabled());
      Fiber f = fiber();
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      check("push inert when off", !CostCentreStack.pushCcs(f, Q_MAIN));
      check("enterThunk inert when off",
          !CostCentreStack.enterThunk(f, CostCentreStack.EMPTY.push(Q_MID)));
      check("enterCaf inert when off",
          !CostCentreStack.enterCaf(f, CostCentreStack.EMPTY.push(Q_CAF)));
      check("enterPap inert when off",
          !CostCentreStack.enterPap(f, CostCentreStack.EMPTY.push(Q_LEAF)));
      check("noteAlloc silent when off", !CostCentreStack.noteAlloc(f, 64));
      ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY.push(Q_MAIN), 16);
      check("samples empty when off", ProfReportEmitter.snapshotSamples().isEmpty());
      check("paths empty when off", ProfReportEmitter.snapshotPaths().isEmpty());
      check("compressed paths empty when off",
          ProfReportEmitter.snapshotCompressedPaths().isEmpty());
      check("xc empty when off",
          ProfReportEmitter.xcTrace(f, new HsException(HsException.USER, "x")).isEmpty());
      check("off touches no refs", f.stackDepthRefs() == refsBefore);
      check("off touches no words", f.stackDepthWords() == wordsBefore);
      check("off keeps carrier empty", f.currentCcs == CostCentreStack.EMPTY);
      Path dir = Files.createTempDirectory("ccs-qual-off");
      Path live = dir.resolve("off.prof");
      Path tree = dir.resolve("off-tree.prof");
      boolean liveOff;
      boolean treeOff;
      try {
        liveOff = !ProfReportEmitter.writeLiveProfReport(live, "q");
      } catch (Throwable t) {
        liveOff = false;
      }
      try {
        treeOff = !ProfReportEmitter.writeLiveProfTreeReport(tree, "q");
      } catch (Throwable t) {
        treeOff = false;
      }
      check("live writer off writes nothing", liveOff);
      check("tree writer off writes nothing", treeOff);
      check("off wrote no files", !Files.exists(live) && !Files.exists(tree));
    } catch (Throwable t) {
      check("gate off", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): cyclic/corrupt path inputs fail closed loudly or silently.
  private static void negativeCyclicInputs() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      expectThrow("null path compression refused",
          () -> CostCentreStack.compressCcsPath(null));
      expectThrow("empty path compression refused",
          () -> CostCentreStack.compressCcsPath(""));
      expectThrow("null compressed depth refused",
          () -> CostCentreStack.compressedDepth(null));
      expectThrow("empty compressed depth refused",
          () -> CostCentreStack.compressedDepth(""));
      expectThrow("empty core depth refused",
          () -> CostCentreStack.compressedDepth(" (recursive)"));
      expectThrow("path sample null refused",
          () -> new ProfReportEmitter.PathSample(null, 1, 0, 0, 0));
      expectThrow("path sample negative ticks refused",
          () -> new ProfReportEmitter.PathSample("QMain.main", 1, -1, 0, 0));
      expectThrow("prof sample negative alloc refused",
          () -> new ProfReportEmitter.ProfSample("QMain", "main", 0, -1, 0));
      expectThrow("tree writer null path refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfTreeReport(null, "q");
            } catch (IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("tree writer empty prog refused",
          () -> {
            try {
              Path dir = Files.createTempDirectory("ccs-qual-neg");
              ProfReportEmitter.writeLiveProfTreeReport(dir.resolve("x.prof"), "");
            } catch (IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      // Null/empty path traffic records nothing, silently.
      ProfReportEmitter.notePathEntry(null, 16);
      ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY, 16);
      ProfReportEmitter.notePathAlloc(null, 16);
      ProfReportEmitter.notePathAlloc(CostCentreStack.EMPTY, 16);
      ProfReportEmitter.notePathAlloc(CostCentreStack.EMPTY.push(Q_MAIN), -1);
      ProfReportEmitter.notePathAlloc(CostCentreStack.EMPTY.push(Q_MAIN), 0);
      check("corrupt path traffic records nothing",
          ProfReportEmitter.snapshotPaths().isEmpty());
      // Mutual rotations stay distinct rows (no false aggregation).
      RtsSwitchPoints.resetForTests();
      arm();
      ProfReportEmitter.notePathEntry(
          CostCentreStack.EMPTY.push(Q_EVEN).push(Q_ODD).push(Q_EVEN).push(Q_ODD), 0);
      ProfReportEmitter.notePathEntry(
          CostCentreStack.EMPTY.push(Q_ODD).push(Q_EVEN).push(Q_ODD).push(Q_EVEN), 0);
      var merged = ProfReportEmitter.snapshotCompressedPaths();
      check("mutual rotations stay distinct",
          merged.size() == 2
              && merged.stream().allMatch(s -> s.path().endsWith(" (recursive)"))
              && merged.stream().mapToLong(ProfReportEmitter.PathSample::ticks).sum() == 2);
      System.out.println("QUAL-CORPUS rotations-distinct 2");
    } catch (Throwable t) {
      check("cyclic inputs", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): corrupt and truncated SetCcsFrame faults the fiber (INV-QUAL-003).
  private static void negativeCorruptFrames() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      Fiber f = fiber();
      if (!f.reserve(0, 2)) {
        check("corrupt reserve", false);
        return;
      }
      f.pushR("not-a-ccs");
      f.pushInfo(CostCentreStack.SetCcsFrame.frame());
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("corrupt return faults", st == Abi.FAULT);
      check("corrupt return names the frame",
          f.faultMessage() != null && f.faultMessage().contains("SETCCS"));
      Fiber g = fiber();
      if (!g.reserve(0, 2)) {
        check("corrupt unwind reserve", false);
        return;
      }
      g.pushR("not-a-ccs");
      g.pushInfo(CostCentreStack.SetCcsFrame.frame());
      g.raised = new HsException(HsException.USER, "unwind-boom");
      int su = CostCentreStack.SetCcsFrame.frame().code.unwind(g);
      check("corrupt unwind faults", su == Abi.FAULT);
      check("corrupt unwind names the frame",
          g.faultMessage() != null && g.faultMessage().contains("SETCCS"));
      Fiber h = fiber();
      if (!h.reserve(0, 1)) {
        check("truncated reserve", false);
        return;
      }
      h.pushInfo(CostCentreStack.SetCcsFrame.frame());
      int sr = CostCentreStack.SetCcsFrame.frame().code.run(0, h);
      check("truncated return faults", sr == Abi.FAULT);
      check("truncated return is fail-closed",
          h.faultMessage() != null && h.faultMessage().contains("truncated"));
      Fiber i = fiber();
      if (!i.reserve(0, 1)) {
        check("truncated unwind reserve", false);
        return;
      }
      i.pushInfo(CostCentreStack.SetCcsFrame.frame());
      i.raised = new HsException(HsException.USER, "truncated-boom");
      int si;
      try {
        si = CostCentreStack.SetCcsFrame.frame().code.unwind(i);
      } catch (RuntimeException e) {
        check("truncated unwind never throws", false, e);
        return;
      }
      check("truncated unwind faults", si == Abi.FAULT);
      // Corrupt frame under a real async walk faults (zero-allocation leg).
      Fiber j = fiber();
      if (!j.reserve(0, 2)) {
        check("async corrupt reserve", false);
        return;
      }
      j.pushR("not-a-ccs");
      j.pushInfo(CostCentreStack.SetCcsFrame.frame());
      j.deliveringAsync = true;
      j.raised = new HsException(HsException.USER, "async-corrupt");
      int sj = AsyncUnwind.run(j);
      check("async corrupt faults", sj == Abi.FAULT);
      check("async corrupt names the frame",
          j.faultMessage() != null && j.faultMessage().contains("SETCCS"));
      // Corrupt frame under the capturing walk faults too (update above).
      Fiber k = fiber();
      if (!k.reserve(0, 4)) {
        check("capture corrupt reserve", false);
        return;
      }
      k.pushR("not-a-ccs");
      k.pushInfo(CostCentreStack.SetCcsFrame.frame());
      Capturer body = new Capturer();
      Thunk t = new Thunk(Info.thunk(body, 0, "q-corrupt-capture"));
      k.pushR(t);
      k.pushInfo(ThunkUpdate.frame());
      k.deliveringAsync = true;
      k.raised = new HsException(HsException.USER, "capture-corrupt");
      int sk = AsyncUnwind.run(k);
      check("capture corrupt faults", sk == Abi.FAULT);
      check("capture corrupt names the frame",
          k.faultMessage() != null && k.faultMessage().contains("SETCCS"));
      // Truncated frame under a real async walk faults, never throws.
      Fiber l = fiber();
      if (!l.reserve(0, 1)) {
        check("async truncated reserve", false);
        return;
      }
      l.pushInfo(CostCentreStack.SetCcsFrame.frame());
      l.deliveringAsync = true;
      l.raised = new HsException(HsException.USER, "async-truncated");
      int sl;
      try {
        sl = AsyncUnwind.run(l);
      } catch (RuntimeException e) {
        check("async truncated never throws", false, e);
        return;
      }
      check("async truncated faults", sl == Abi.FAULT);
      check("async truncated names truncation",
          l.faultMessage() != null && l.faultMessage().contains("truncated"));
      System.out.println("QUAL-CORPUS corrupt-legs 6");
    } catch (Throwable t) {
      check("corrupt frames", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): stack-depth and memory budgets fail closed without losing data.
  private static void negativeOverflowBudgets() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      // A tiny fiber refuses pushes past its limit; the carrier and the
      // counters keep exactly the successful prefix.
      CostCentreStack.CostCentre tiny =
          CostCentreStack.CostCentre.intern("QOvf", "tiny");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 8, true);
      int pushed = 0;
      while (pushed < 12 && CostCentreStack.pushCcs(f, tiny)) {
        pushed++;
      }
      check("tiny fiber refuses past its limit", pushed >= 1 && pushed < 12);
      check("refused push keeps carrier depth",
          CostCentreStack.currentOf(f).depth() == pushed);
      var s = sampleOf(ProfReportEmitter.snapshotSamples(), "QOvf", "tiny");
      check("refused push records no tick",
          s != null && s.ticks() == pushed && s.entries() == pushed);
      check("refused push records no path",
          ProfReportEmitter.snapshotPaths().size() == pushed);
      System.out.println("QUAL-CORPUS tiny-limit-pushes " + pushed);
    } catch (Throwable t) {
      check("tiny fiber overflow", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    arm();
    try {
      // The -xc frame budget truncates deterministically with an exact tail.
      CostCentreStack.CostCentre xc =
          CostCentreStack.CostCentre.intern("QOvf", "xc");
      Fiber f = fiber();
      List<String> frames = new ArrayList<>();
      for (int i = 0; i < ProfReportEmitter.MAX_XC_FRAMES + 22; i++) {
        frames.add("<frame-" + i + ">");
      }
      HsException ex = new HsException(HsException.USER, "deep-boom");
      ex.stampRaiseSite(CostCentreStack.EMPTY.push(xc), frames);
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("xc renders past budget", body.isPresent());
      String text = body.get();
      check("xc truncates with exact tail",
          text.contains("... (22 more Haskell frames)"));
      int rendered = 0;
      for (String line : text.split("\n")) {
        if (line.contains("<frame-")) {
          rendered++;
        }
      }
      check("xc renders exactly the budget",
          rendered == ProfReportEmitter.MAX_XC_FRAMES);
      System.out.println("QUAL-CORPUS xc-budget " + ProfReportEmitter.MAX_XC_FRAMES
          + " xc-tail 22");
    } catch (Throwable t) {
      check("xc budget", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    arm();
    try {
      // The live maps refuse new keys past budget; hot keys still update.
      CostCentreStack.CostCentre hot =
          CostCentreStack.CostCentre.intern("QOvf", "hot");
      ProfReportEmitter.noteEntry(hot, 16);
      for (int i = 0; i < ProfReportEmitter.MAX_LIVE_CENTRES + 64; i++) {
        ProfReportEmitter.noteEntry(
            CostCentreStack.CostCentre.intern("QOvfC", "c" + i), 16);
      }
      var samples = ProfReportEmitter.snapshotSamples();
      check("centre map stays budgeted",
          samples.size() == ProfReportEmitter.MAX_LIVE_CENTRES);
      ProfReportEmitter.noteEntry(hot, 16);
      var reheated = sampleOf(ProfReportEmitter.snapshotSamples(), "QOvf", "hot");
      check("hot centre still updates",
          reheated != null && reheated.ticks() == 2 && reheated.allocBytes() == 32);
      System.out.println(
          "QUAL-CORPUS centre-budget " + ProfReportEmitter.MAX_LIVE_CENTRES);
    } catch (Throwable t) {
      check("centre budget", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    arm();
    try {
      CostCentreStack.CostCentre hot =
          CostCentreStack.CostCentre.intern("QOvfP", "hot");
      ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY.push(hot), 16);
      for (int i = 0; i < ProfReportEmitter.MAX_LIVE_PATHS + 64; i++) {
        ProfReportEmitter.notePathEntry(
            CostCentreStack.EMPTY.push(
                CostCentreStack.CostCentre.intern("QOvfP", "p" + i)),
            16);
      }
      var paths = ProfReportEmitter.snapshotPaths();
      check("path map stays budgeted",
          paths.size() == ProfReportEmitter.MAX_LIVE_PATHS);
      ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY.push(hot), 16);
      var reheated = pathOf(ProfReportEmitter.snapshotPaths(), "QOvfP.hot");
      check("hot path still updates",
          reheated != null && reheated.ticks() == 2 && reheated.allocBytes() == 32);
      System.out.println(
          "QUAL-CORPUS path-budget " + ProfReportEmitter.MAX_LIVE_PATHS);
    } catch (Throwable t) {
      check("path budget", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: the exact fixed defect — async unwind leaked the raised CCS.
  private static void regressionAsyncCcsLeak() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("QLeak", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("QLeak", "down");
      Fiber f = fiber();
      check("leak setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("leak setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "leak-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      // Pre-fix this walk popped both SetCcsFrame slots without restoring,
      // so the carrier kept "QLeak.down:QLeak.main" past the bottom.
      int st = AsyncUnwind.run(f);
      check("leak unwind runs to bottom", st == Abi.FAULT);
      check("leak fixed: carrier is empty, not stale",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("leak fixed: xc names the true site, not the empty stack",
          body.isPresent() && body.get().contains("QLeak.down:QLeak.main"));
    } catch (Throwable t) {
      check("async ccs leak", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: frozen Slice-1/3/4/5 surfaces neighboring this delta stay green.
  private static void regressionNeighbors() {
    RtsSwitchPoints.resetForTests();
    arm();
    try {
      CostCentreStack.CostCentre a =
          CostCentreStack.CostCentre.intern("QNb", "down");
      CostCentreStack.CostCentre b =
          CostCentreStack.CostCentre.intern("QNb", "main");
      Fiber f = fiber();
      check("neighbor pushes",
          CostCentreStack.pushCcs(f, a) && CostCentreStack.pushCcs(f, b));
      Path dir = Files.createTempDirectory("ccs-qual-neigh");
      Path out = dir.resolve("neigh.prof");
      check("neighbor live writes", ProfReportEmitter.writeLiveProfReport(out, "neigh"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("neighbor totals invariant",
          text.contains("TOTAL\t-\t100.0\t100.0\t2\t32\t2"));
      check("neighbor rows name centres",
          text.contains("down\tQNb\t") && text.contains("main\tQNb\t"));
      Path ghc = dir.resolve("ghc.prof");
      check("neighbor ghc writes",
          ProfReportEmitter.writeGhcProfReport(
              ghc, "neigh", "+RTS -p", "Tue Jan  1 00:00 2030",
              List.of(
                  new ProfReportEmitter.ProfSample("QNb", "down", 2, 32, 2),
                  new ProfReportEmitter.ProfSample("QNb", "main", 1, 16, 1))));
      String ghcText = Files.readString(ghc, StandardCharsets.UTF_8);
      check("neighbor ghc shape",
          ghcText.contains("COST CENTRE") && ghcText.contains("QNb")
              && ghcText.contains("total time") && ghcText.contains("total alloc"));
      Object boom = new Object();
      check("neighbor raises", RaiseOps.raise(f, boom) == Abi.RAISE);
      check("neighbor stamps site",
          f.raised != null && f.raised.raiseCcs() != null
              && "QNb.main:QNb.down".equals(f.raised.raiseCcs().ccsPath()));
      CostCentreStack.stampRaiseSite(fiber(), HsException.STM_RETRY_SHARED);
      check("shared retry never stamped",
          HsException.STM_RETRY_SHARED.raiseCcs() == null);
    } catch (Throwable t) {
      check("neighbor totals", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    RtsSwitchPoints.resetForTests();
    check("gates reset off",
        !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    check("carrier defaults empty", fiber().currentCcs == CostCentreStack.EMPTY);
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    try {
      positiveCorpusTree();
      positiveCafAndPap();
      positiveRecursion();
      positiveAsyncThrowTo();
      positiveAsyncCapture();
      positiveMaskedToHandler();
      positiveAsyncThroughStm();
      positiveStmUserAbort();
      positiveStmRetryAbort();
      negativeGateOff();
      negativeCyclicInputs();
      negativeCorruptFrames();
      negativeOverflowBudgets();
      regressionAsyncCcsLeak();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    System.out.println("ccs-qual-corpus " + checks + " checks failures " + failures);
    System.out.println("QUAL-CORPUS checks " + checks + " failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
