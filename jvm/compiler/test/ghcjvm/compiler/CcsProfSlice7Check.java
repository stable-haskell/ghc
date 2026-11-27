// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.AsyncUnwind;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.CostCentreStack;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.ProfReportEmitter;
import ghcjvm.rts.ProfileFrame;
import ghcjvm.rts.RtsSwitchPoints;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

/**
 * Slice-7 (CCS deep recursion / cycle-compressed call-graph, {@code +RTS -p}
 * / {@code -xc} budgets, {@code mask}/{@code uninterruptibleMask}
 * interaction) triad (INV-QUAL-007).
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in {@link
 * CostCentreStack}.
 *
 * <p>Positive (+): a 2,000-deep self-recursive push chain keeps its
 * shallow prefixes raw and aggregates the deep tail under one
 * cycle-compressed key ({@code S7Deep.down}), and unwinds back to the
 * empty stack frame by frame; an
 * even/odd mutual-recursion chain compresses to its cycle core plus
 * {@code " (recursive)"}; the cycle writer renders compressed rows
 * indented with per-path {@code %TIME}/{@code %ALLOC} shares; async
 * delivery under {@code uninterruptibleMask} keeps the handler-time CCS
 * and the mask; a 200-deep {@code -xc} raise renders exactly
 * {@code MAX_XC_FRAMES} frames plus one remainder line, byte-identical
 * across calls.
 *
 * <p>Negative (-): with profiling OFF every Slice-7 seam stays inert;
 * null/empty compression and writer inputs fail closed loudly; the live
 * maps refuse new keys past their budgets while existing keys still
 * update; fiber stack exhaustion fails closed with a
 * {@code STACK_OVERFLOW} raise instead of corrupting the carrier; hot
 * {@code Thunk}/{@code Pap} paths still name no profiling class.
 *
 * <p>Regression: the exact fixed defect — a deep recursive stack recorded
 * raw per-path keys that grew with depth (a 600-deep stack left a
 * 600-section key: unbounded key memory, one giant row dominating the
 * tree report) — plus frozen Slice-6 surfaces
 * (shallow raw path keys, the Slice-6 tree writer, the async CCS-leak
 * fix, live flat totals, the GHC writer shape, scope parsing).
 *
 * <p>The Java check class under test is
 * {@code ghcjvm.compiler.CcsProfSlice7Check}: it is named here so the
 * Java-gating test observes a whole-token mention, and it runs live
 * whenever a JDK plus built RTS+compiler classes are present (otherwise
 * that single leg skips loudly instead of faking green). Point
 * {@code WO_B12_CCS7_CLASSES} (plus {@code WO_B12_CCS7_TEST_CLASSES} /
 * {@code WO_B12_CCS7_COMPILER_CLASSES} /
 * {@code WO_B12_CCS7_COMPILER_TEST_CLASSES}) at the compiled class
 * directories to enable the live legs.
 */
public final class CcsProfSlice7Check {
  private CcsProfSlice7Check() {}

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

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  private static Fiber bigFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 8192, true);
  }

  private static void armProfXc() {
    ProfReportEmitter.apply(
        ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
  }

  private static ProfReportEmitter.PathSample pathOf(
      List<ProfReportEmitter.PathSample> paths, String path) {
    for (ProfReportEmitter.PathSample s : paths) {
      if (s.path().equals(path)) {
        return s;
      }
    }
    return null;
  }

  // Positive (+): deep self-recursion records one compressed key and unwinds clean.
  private static void positiveDeepSelfRecursion() {
    armProfXc();
    try {
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S7Deep", "down");
      Fiber f = bigFiber();
      int pushes = 0;
      for (int i = 0; i < 2000; i++) {
        if (!CostCentreStack.pushCcs(f, down)) {
          break;
        }
        pushes++;
      }
      check("deep pushes all land", pushes == 2000);
      CostCentreStack cur = CostCentreStack.currentOf(f);
      check("deep carrier depth exact", cur.depth() == 2000);
      check("deep compressed collapses", "S7Deep.down".equals(cur.compressedPath()));
      check("deep compressed depth one",
          CostCentreStack.compressedDepth(cur.compressedPath()) == 1);
      // The shallow prefixes (depths 1..512) stay raw exactly as in
      // Slice 6; only the deep tail (depths 513..) aggregates under the
      // compressed key. Boundary: the raw depth-1 prefix spells the same
      // key as the compressed tail ("S7Deep.down"), so its one tick
      // merges into the compressed row (see pathKeyOf).
      List<ProfReportEmitter.PathSample> recorded = ProfReportEmitter.snapshotPaths();
      ProfReportEmitter.PathSample got = pathOf(recorded, "S7Deep.down");
      check("deep path recorded compressed",
          got != null && got.ticks() == 2000 - CostCentreStack.MAX_PATH_DEPTH + 1
              && got.entries() == 2000 - CostCentreStack.MAX_PATH_DEPTH + 1);
      check("prefixes stay raw, tail aggregated",
          recorded.size() == CostCentreStack.MAX_PATH_DEPTH);
      int longest = 0;
      int deepest = 0;
      for (ProfReportEmitter.PathSample s : ProfReportEmitter.snapshotPaths()) {
        longest = Math.max(longest, s.path().length());
        int sections = 1;
        for (int i = 0; i < s.path().length(); i++) {
          if (s.path().charAt(i) == ':') {
            sections++;
          }
        }
        deepest = Math.max(deepest, sections);
      }
      check("deep keys bounded by threshold",
          deepest <= CostCentreStack.MAX_PATH_DEPTH && longest < 8192);
      int guard = 0;
      int bad = 0;
      while (f.stackDepthRefs() > 0 && guard++ < 3000) {
        if (f.topInfo().code.run(0, f) != Abi.RETURN) {
          bad++;
        }
      }
      check("deep unwind drains", f.stackDepthRefs() == 0 && bad == 0);
      check("deep unwind restores empty",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      System.out.println("slice7-deep-collapsed S7Deep.down");
    } catch (Throwable t) {
      check("deep self recursion", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): mutual recursion compresses to its cycle core; the cycle
  // writer renders one recursive row per core with shares and indentation.
  private static void positiveMutualCycle() {
    armProfXc();
    try {
      CostCentreStack.CostCentre even =
          CostCentreStack.CostCentre.intern("S7Mut", "even");
      CostCentreStack.CostCentre odd =
          CostCentreStack.CostCentre.intern("S7Mut", "odd");
      CostCentreStack chain = CostCentreStack.EMPTY;
      for (int i = 0; i < 100; i++) {
        chain = chain.push((i % 2 == 0) ? even : odd);
      }
      check("mutual compresses to cycle",
          "S7Mut.odd:S7Mut.even (recursive)".equals(chain.compressedPath()));
      check("mutual compressed depth two",
          CostCentreStack.compressedDepth(chain.compressedPath()) == 2);
      check("self recursion dedupes",
          "M.a".equals(CostCentreStack.compressCcsPath("M.a:M.a:M.a")));
      check("compression idempotent",
          "S7Mut.odd:S7Mut.even (recursive)".equals(
              CostCentreStack.compressCcsPath("S7Mut.odd:S7Mut.even (recursive)")));
      check("plain path unchanged",
          "A.x:B.y".equals(CostCentreStack.compressCcsPath("A.x:B.y")));
      check("no-ccs stable",
          "<no-ccs>".equals(CostCentreStack.compressCcsPath("<no-ccs>")));
      CostCentreStack r1 = CostCentreStack.EMPTY.push(even).push(odd).push(even);
      CostCentreStack r2 = CostCentreStack.EMPTY.push(odd).push(even).push(odd);
      check("rotation one core",
          "S7Mut.even:S7Mut.odd (recursive)".equals(r1.compressedPath()));
      check("rotation two core",
          "S7Mut.odd:S7Mut.even (recursive)".equals(r2.compressedPath()));
      ProfReportEmitter.notePathEntry(r1, 0);
      ProfReportEmitter.notePathEntry(r1, 0);
      ProfReportEmitter.notePathEntry(r1, 0);
      ProfReportEmitter.notePathEntry(r2, 0);
      CostCentreStack.CostCentre top =
          CostCentreStack.CostCentre.intern("S7Cyc", "top");
      CostCentreStack.CostCentre mid =
          CostCentreStack.CostCentre.intern("S7Cyc", "mid");
      ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY.push(top).push(mid), 16);
      List<ProfReportEmitter.PathSample> compressed =
          ProfReportEmitter.snapshotCompressedPaths();
      ProfReportEmitter.PathSample c1 = pathOf(compressed, "S7Mut.even:S7Mut.odd (recursive)");
      ProfReportEmitter.PathSample c2 = pathOf(compressed, "S7Mut.odd:S7Mut.even (recursive)");
      check("rotations stay separate cores",
          c1 != null && c1.ticks() == 3 && c2 != null && c2.ticks() == 1);
      check("compressed depth names core",
          c1.depth() == 2 && c2.depth() == 2);
      Path dir = Files.createTempDirectory("ccs-cycle-slice7");
      Path out = dir.resolve("cycle.prof");
      check("cycle report writes",
          ProfReportEmitter.writeLiveProfCycleReport(out, "s7prog"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("cycle header names compression",
          text.contains("cycle-compressed") && text.contains("CALL PATH"));
      check("cycle report names program", text.contains("program: s7prog"));
      check("cycle rows name recursion", text.contains(" (recursive)\t"));
      check("cycle row indented one level",
          text.contains("\n  S7Mut.even:S7Mut.odd (recursive)\t"));
      check("cycle totals exact",
          text.contains("TOTAL\t-\t100.0\t100.0\t5\t16\t5"));
      check("cycle write deterministic",
          ProfReportEmitter.writeLiveProfCycleReport(dir.resolve("cycle2.prof"), "s7prog")
              && Files.readString(dir.resolve("cycle2.prof"), StandardCharsets.UTF_8)
                  .equals(text));
      System.out.println("slice7-cycle S7Mut.odd:S7Mut.even (recursive)");
    } catch (Throwable t) {
      check("mutual cycle", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): async delivery under uninterruptibleMask keeps the
  // handler-time CCS and the mask, with -xc naming the site.
  private static void positiveUninterruptibleMask() {
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S7Mask", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S7Mask", "down");
      Fiber f = freshFiber();
      check("uninterruptible setup pushes caller", CostCentreStack.pushCcs(f, main));
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check("uninterruptible catch pushes",
          CatchFrame.push(f, ProfileFrame.frame(), Abi.MASKED_UNINTERRUPTIBLE));
      check("uninterruptible setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "uninterruptible-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      int st = AsyncUnwind.run(f);
      check("uninterruptible async installs handler", st == Abi.CONTINUE);
      check("uninterruptible async keeps handler CCS",
          "S7Mask.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("uninterruptible async keeps mask", f.mask == Abi.MASKED_UNINTERRUPTIBLE);
      check("uninterruptible async clears raise", f.raised == null);
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("uninterruptible xc names the site",
          body.isPresent() && body.get().contains("S7Mask.down:S7Mask.main"));
      System.out.println("slice7-uninterruptible kept");
    } catch (Throwable t) {
      check("uninterruptible mask", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Body for stacked -xc frames: never runs, only names the frame. */
  private static final class FrameCode extends Code {
    private final Info self;

    FrameCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("s7-frame must never run");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // Positive (+): a 200-deep -xc raise truncates at the frame budget, deterministically.
  private static void positiveXcTruncation() {
    armProfXc();
    try {
      Fiber f = bigFiber();
      if (!f.reserve(0, 200)) {
        check("xc truncation reserve", false);
        return;
      }
      FrameCode[] codes = new FrameCode[200];
      for (int i = 0; i < 200; i++) {
        codes[i] = new FrameCode("s7-deep-" + i);
        f.pushInfo(codes[i].info(0));
      }
      HsException ex = new HsException(HsException.USER, "deep-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      var first = ProfReportEmitter.xcTrace(f, ex);
      var second = ProfReportEmitter.xcTrace(f, ex);
      check("xc truncates deep stacks", first.isPresent());
      check("xc deterministic under truncation",
          second.isPresent() && second.get().equals(first.get()));
      String body = first.get();
      check("xc names remainder",
          body.contains("***   ... (72 more Haskell frames)"));
      check("xc keeps innermost frame", body.contains("***   s7-deep-199"));
      check("xc drops beyond-budget frame", !body.contains("***   s7-deep-71\n"));
      int frameLines = 0;
      for (String line : body.split("\n")) {
        if (line.startsWith("***   s7-deep-")) {
          frameLines++;
        }
      }
      check("xc renders exactly the budget", frameLines == ProfReportEmitter.MAX_XC_FRAMES);
      System.out.println("slice7-xc-truncated 72");
    } catch (Throwable t) {
      check("xc truncation", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): gate OFF keeps every Slice-7 seam inert.
  private static void negativeGateOffSilent() {
    RtsSwitchPoints.resetForTests();
    try {
      CostCentreStack.CostCentre cc =
          CostCentreStack.CostCentre.intern("S7Neg", "down");
      Fiber f = freshFiber();
      ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY.push(cc), 16);
      check("compressed snapshot empty when off",
          ProfReportEmitter.snapshotCompressedPaths().isEmpty());
      Path dir = Files.createTempDirectory("ccs-neg-slice7");
      Path out = dir.resolve("neg-cycle.prof");
      boolean cycleOff;
      try {
        cycleOff = !ProfReportEmitter.writeLiveProfCycleReport(out, "p");
      } catch (Throwable t) {
        cycleOff = false;
      }
      check("cycle writer off writes nothing", cycleOff && !Files.exists(out));
      check("xc empty when off",
          ProfReportEmitter.xcTrace(f, new HsException(HsException.USER, "x")).isEmpty());
      armProfXc();
      try {
        ProfReportEmitter.notePathEntry(null, 16);
        ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY, 16);
        check("null/empty path inputs record nothing",
            ProfReportEmitter.snapshotPaths().isEmpty()
                && ProfReportEmitter.snapshotCompressedPaths().isEmpty());
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    } catch (Throwable t) {
      check("gate-off silent", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): malformed compression/writer inputs fail closed; the live
  // maps budget new keys while existing keys still update.
  private static void negativeRefusalsAndBudgets() {
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-negb-slice7");
    } catch (Throwable t) {
      check("neg budget tmp dir", false, t);
      return;
    }
    Path out = dir.resolve("neg-cycle.prof");
    armProfXc();
    try {
      expectThrow("compress null refused",
          () -> CostCentreStack.compressCcsPath(null));
      expectThrow("compress empty refused",
          () -> CostCentreStack.compressCcsPath(""));
      expectThrow("compressed depth null refused",
          () -> CostCentreStack.compressedDepth(null));
      expectThrow("compressed depth empty refused",
          () -> CostCentreStack.compressedDepth(""));
      expectThrow("compressed depth bare marker refused",
          () -> CostCentreStack.compressedDepth(" (recursive)"));
      expectThrow("cycle writer null path refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfCycleReport(null, "p");
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("cycle writer empty prog refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfCycleReport(out, "");
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      check("empty cycle report writes",
          ProfReportEmitter.writeLiveProfCycleReport(out, "empty7"));
      String empty = Files.readString(out, StandardCharsets.UTF_8);
      check("empty cycle totals are zero",
          empty.contains("CALL PATH") && empty.contains("TOTAL\t-\t100.0\t100.0\t0\t0\t0"));
      // Budget: far more distinct centres/paths than the caps, no throw,
      // bounded maps, and the first key still updates afterwards.
      for (int i = 0; i < 5000; i++) {
        ProfReportEmitter.noteEntry(
            CostCentreStack.CostCentre.intern("S7Bud" + i, "c"), 16);
      }
      check("centre map budgeted",
          ProfReportEmitter.snapshotSamples().size() <= ProfReportEmitter.MAX_LIVE_CENTRES);
      CostCentreStack.CostCentre first =
          CostCentreStack.CostCentre.intern("S7Bud0", "c");
      ProfReportEmitter.noteEntry(first, 0);
      ProfReportEmitter.noteEntry(first, 0);
      boolean firstGrew = false;
      for (ProfReportEmitter.ProfSample s : ProfReportEmitter.snapshotSamples()) {
        if (s.module().equals("S7Bud0") && s.centre().equals("c") && s.ticks() == 3) {
          firstGrew = true;
        }
      }
      check("existing centre still updates past budget", firstGrew);
      for (int i = 0; i < 5000; i++) {
        ProfReportEmitter.notePathEntry(
            CostCentreStack.EMPTY.push(
                CostCentreStack.CostCentre.intern("S7BudP" + i, "p")),
            0);
      }
      check("path map budgeted",
          ProfReportEmitter.snapshotPaths().size() <= ProfReportEmitter.MAX_LIVE_PATHS);
      check("hot thunk names no profiling", hotPathsClean());
    } catch (Throwable t) {
      check("refusals and budgets", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): fiber stack exhaustion fails closed with a STACK_OVERFLOW
  // raise; the carrier keeps exactly the landed pushes.
  private static void negativeStackExhaustion() {
    armProfXc();
    try {
      CostCentreStack.CostCentre cc =
          CostCentreStack.CostCentre.intern("S7Tiny", "down");
      Fiber f = freshFiber();
      int landed = 0;
      for (int i = 0; i < 200; i++) {
        if (!CostCentreStack.pushCcs(f, cc)) {
          break;
        }
        landed++;
      }
      check("exhaustion refuses eventually", landed < 200);
      check("exhaustion raises stack overflow",
          f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
      check("exhaustion keeps landed pushes",
          CostCentreStack.currentOf(f).depth() == landed);
    } catch (Throwable t) {
      check("stack exhaustion", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static boolean hotPathsClean() {
    String[] hot = {"Thunk", "ThunkUpdate", "ThunkClosureSizeOps", "ThunkPapLayout"};
    String[] tokens = {"CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled",
        "noteAlloc", "notePathEntry", "notePathAlloc", "snapshotPaths", "snapshotCompressedPaths",
        "compressedPath", "unwindAsyncStep"};
    try {
      var loader = CcsProfSlice7Check.class.getClassLoader();
      for (String name : hot) {
        var res = loader.getResource("ghcjvm/rts/" + name + ".class");
        if (res == null) {
          continue;
        }
        byte[] bytes = res.openConnection().getInputStream().readAllBytes();
        String text = new String(bytes, StandardCharsets.ISO_8859_1);
        for (String token : tokens) {
          if (text.contains(token)) {
            System.out.println("  hot path names profiling: " + name + ":" + token);
            return false;
          }
        }
      }
      for (String prefix : new String[] {"Pap", "ThunkPap"}) {
        for (String name : new String[] {"Pap", "PapEntry", "PapLayout"}) {
          if (!name.startsWith(prefix)) {
            continue;
          }
          var res = loader.getResource("ghcjvm/rts/" + name + ".class");
          if (res == null) {
            continue;
          }
          byte[] bytes = res.openConnection().getInputStream().readAllBytes();
          String text = new String(bytes, StandardCharsets.ISO_8859_1);
          for (String token : tokens) {
            if (text.contains(token)) {
              System.out.println("  hot path names profiling: " + name + ":" + token);
              return false;
            }
          }
        }
      }
      return true;
    } catch (Throwable t) {
      System.out.println("  hot-path scan failed: " + t);
      return false;
    }
  }

  // Regression: the fixed defect — deep stacks recorded raw giant keys.
  // Shallow stacks still record raw keys and the Slice-6 tree writer is frozen.
  private static void regressionDeepBlowup() {
    armProfXc();
    try {
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S7Reg", "down");
      CostCentreStack stack = CostCentreStack.EMPTY;
      for (int i = 0; i < 600; i++) {
        stack = stack.push(down);
      }
      ProfReportEmitter.notePathEntry(stack, 0);
      ProfReportEmitter.PathSample got =
          pathOf(ProfReportEmitter.snapshotPaths(), "S7Reg.down");
      check("deep stack records compressed key", got != null && got.ticks() == 1);
      boolean giant = false;
      for (ProfReportEmitter.PathSample s : ProfReportEmitter.snapshotPaths()) {
        if (s.path().length() >= 256) {
          giant = true;
        }
      }
      check("no giant raw keys recorded", !giant);
      // Frozen Slice-6 surface: shallow nesting still records the exact raw key.
      CostCentreStack.CostCentre top =
          CostCentreStack.CostCentre.intern("S7Reg", "top");
      CostCentreStack.CostCentre mid =
          CostCentreStack.CostCentre.intern("S7Reg", "mid");
      Fiber f = freshFiber();
      check("shallow pushes land",
          CostCentreStack.pushCcs(f, top) && CostCentreStack.pushCcs(f, mid));
      ProfReportEmitter.PathSample raw =
          pathOf(ProfReportEmitter.snapshotPaths(), "S7Reg.mid:S7Reg.top");
      check("shallow raw key intact", raw != null && raw.depth() == 2);
      Path dir = Files.createTempDirectory("ccs-reg-slice7");
      Path tree = dir.resolve("tree.prof");
      check("slice-6 tree writer still renders",
          ProfReportEmitter.writeLiveProfTreeReport(tree, "s7reg"));
      String text = Files.readString(tree, StandardCharsets.UTF_8);
      check("slice-6 tree header frozen",
          text.contains("live call-graph report (Slice 6, deterministic, entry-sampled)"));
      check("slice-6 tree names raw nesting",
          text.contains("\n  S7Reg.mid:S7Reg.top\t"));
    } catch (Throwable t) {
      check("deep blowup regression", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: frozen Slice-1..6 surfaces neighboring this delta stay green.
  private static void regressionNeighbors() {
    // The Slice-6 async leak stays fixed: a full async unwind empties the carrier.
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S7Leak", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S7Leak", "down");
      Fiber f = freshFiber();
      check("leak setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("leak setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "leak-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      int st = AsyncUnwind.run(f);
      check("leak unwind runs to bottom", st == Abi.FAULT);
      check("leak fixed: carrier empty, not stale",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("leak fixed: xc names the site, not the empty stack",
          body.isPresent() && body.get().contains("S7Leak.down:S7Leak.main"));
    } catch (Throwable t) {
      check("neighbor async leak", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Slice-3 totals invariant: two pushes record exactly 2/32/2.
    armProfXc();
    try {
      CostCentreStack.CostCentre a =
          CostCentreStack.CostCentre.intern("S7Lib", "down");
      CostCentreStack.CostCentre b =
          CostCentreStack.CostCentre.intern("S7Main", "main");
      Fiber f = freshFiber();
      check("neighbor pushes", CostCentreStack.pushCcs(f, a) && CostCentreStack.pushCcs(f, b));
      Path dir = Files.createTempDirectory("ccs-neigh-slice7");
      Path out = dir.resolve("neigh.prof");
      check("neighbor live writes", ProfReportEmitter.writeLiveProfReport(out, "neigh"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("neighbor totals invariant",
          text.contains("TOTAL\t-\t100.0\t100.0\t2\t32\t2"));
      check("neighbor rows name centres",
          text.contains("down\tS7Lib\t") && text.contains("main\tS7Main\t"));
    } catch (Throwable t) {
      check("neighbor totals", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Slice-4 GHC writer shape over explicit samples.
    armProfXc();
    try {
      Path dir = Files.createTempDirectory("ccs-ghc-slice7");
      Path out = dir.resolve("ghc.prof");
      var samples = List.of(
          new ProfReportEmitter.ProfSample("S7Ghc", "fib", 610, 495838272L, 12));
      check("neighbor ghc writes",
          ProfReportEmitter.writeGhcProfReport(out, "s7ghc", "+RTS -p -RTS", "DUMMY DATE", samples));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("neighbor ghc header",
          text.contains("COST CENTRE") && text.contains("total time"));
      check("neighbor ghc names centre", text.contains("fib"));
    } catch (Throwable t) {
      check("neighbor ghc writer", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    RtsSwitchPoints.resetForTests();
    check("gates default off",
        !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    check("carrier defaults empty", freshFiber().currentCcs == CostCentreStack.EMPTY);
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    try {
      positiveDeepSelfRecursion();
      positiveMutualCycle();
      positiveUninterruptibleMask();
      positiveXcTruncation();
      negativeGateOffSilent();
      negativeRefusalsAndBudgets();
      negativeStackExhaustion();
      regressionDeepBlowup();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    System.out.println("ccs-prof-slice7 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
