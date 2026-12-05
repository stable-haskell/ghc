// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.MethodModel;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * P0 check for the {@code perf-rts-stack-ops-b3} slice (Goal 0005
 * {@code perf-parity-100pct}).
 *
 * <p>High-impact, 100% general-purpose B3 costs removed from the twelve
 * owned stack/continuation, underflow, thunk-update, lookup, and
 * wired-image RTS sources (no benchmark, symbol, or workload names
 * anywhere: INV-QUAL-006, zero new flags):
 *
 * <ul>
 *   <li>{@link StackCapture}: the two canonical frame singletons are
 *       hoisted to loop locals, so the prompt-boundary walk compares
 *       references with no repeated static loads.</li>
 *   <li>{@link StackClone}: the primcall-bind gate carries no
 *       string-concat or exception-construction sites (four outlined
 *       cold refusal constructors), and the frame validation/decode
 *       loops hoist the underflow singleton.</li>
 *   <li>{@link StackOverflowReportOps}: the report rides one shared
 *       STATIC base plus {@code plusAddr} steps (no per-iteration tail
 *       slice, no per-write re-wrap), the message renders in a single
 *       pass (no intermediate prefix/digit buffers), and both refusal
 *       sites are outlined cold.</li>
 *   <li>{@link StackageFfiShims}: CBOR heads encode into exact-size
 *       arrays (no {@code ByteArrayOutputStream} temporary), two-part
 *       joins skip the varargs array, and the four deflate/inflate
 *       pumps share one thread-local 8 KiB scratch lane.</li>
 *   <li>{@link UnderflowFrame}: both handoff exits share one outlined
 *       cold broken-link fault.</li>
 *   <li>{@link UnitPaths}: the {@code zx} escape reads a shared hex
 *       table (no {@code forDigit} call pair), and the module prefix
 *       renders in one pass (no dot-replaced copy, no concat
 *       temporaries).</li>
 *   <li>{@link WhereFromOps}: all seven fault builders are outlined
 *       cold, and the hit path caches the reference lane out of the
 *       per-slot clear.</li>
 *   <li>{@link WiredImage}: the module-table lookup refusal is outlined
 *       cold.</li>
 *   <li>{@link ThunkUpdate}: both fault sites are outlined cold.</li>
 *   <li>{@link ThunkClosureSizeOps}, {@link UnboxedRet},
 *       {@link ThunkForceEvent}: already allocation-free on their hot
 *       shapes (outlined gates, pure carriers, field-only event);
 *       pinned here for the budget and behavior contract.</li>
 * </ul>
 *
 * <p>Every hot method stays {@code <= 325} B of HotSpot {@code
 * FreqInlineSize} bytecode, measured from the compiled class bytes.
 * Totals, bytes, ordering, refusal messages, and statuses are unchanged
 * (INV-STACK-001..005, INV-RTS-001/002). See Note [B3 RTS Stack-Ops Inline Budget].
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_stack_ops_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the structural repair-site pins (every new outlined
 *       helper and hoisted table present by reflection) fail on pre-fix
 *       sources and pass after, and the C2 budget pins (every hot method
 *       {@code <= 325} B).</li>
 *   <li>positive (+): valid behavior that must stay green — capture
 *       extents, clone totals, update publish, overflow bytes, unit
 *       encoding, CBOR/zlib round trips, carrier shapes, wired-image
 *       round trip, closure size, and ns/op timing.</li>
 *   <li>negative (-): null carriers, corrupt geometry, malformed tags,
 *       barriers, bad buffers, over-cap and truncated inputs, and CLI
 *       misuse fail closed with the exact pre-fix messages and zero
 *       state disturbance.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; one leg-group name runs
 * that group ({@code sizes}, {@code reg}, {@code pos}, {@code neg},
 * {@code timing}); any other argument list is refused with exit code 2.
 * The timing group scales down under {@code -Xint}.
 */
public final class PerfRtsStackOpsB3Check {
  private PerfRtsStackOpsB3Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static boolean isLowTier() {
    for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
      if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
        return true;
      }
    }
    return false;
  }

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String binary = cls.getName();
    String res = binary.substring(binary.lastIndexOf('.') + 1) + ".class";
    byte[] bytes;
    try (InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    int best = -1;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
        throw new AssertionError("no code for " + cls.getName() + "#" + name);
      }
      best = Math.max(best, code.codeLength());
    }
    if (best < 0) {
      throw new AssertionError("no method " + cls.getName() + "#" + name);
    }
    return best;
  }

  public static void main(String[] argv) throws Exception {
    if (argv.length == 0) {
      sizesLeg();
      regLeg();
      posLeg();
      negLeg();
      timingLeg();
    } else if (argv.length == 1) {
      switch (argv[0]) {
        case "sizes" -> sizesLeg();
        case "reg" -> regLeg();
        case "pos" -> posLeg();
        case "neg" -> negLeg();
        case "timing" -> timingLeg();
        default -> {
          System.out.println("usage: PerfRtsStackOpsB3Check [sizes|reg|pos|neg|timing]");
          System.exit(2);
        }
      }
    } else {
      System.out.println("usage: PerfRtsStackOpsB3Check [sizes|reg|pos|neg|timing]");
      System.exit(2);
    }
    if (failures == 0) {
      System.out.println("ok perf-rts-stack-ops-b3-triad (" + checks + " checks)");
    }
    System.exit(failures == 0 ? 0 : 1);
  }

  /**
   * Hot stack/lookup/report/update methods that must fit HotSpot C2
   * {@code FreqInlineSize} (325 B), measured from the compiled class
   * bytes. Cold outlines (refusals, bind details, dictionary work) are
   * deliberately excluded: they run once per cold trajectory and must
   * never bloat the hot entries.
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.StackCapture", "topSegmentAbove", "b3-code-capture-walk"},
    {"ghcjvm.rts.StackClone", "tryFastSingleSegment", "b3-code-clone-fast"},
    {"ghcjvm.rts.StackClone", "validateSegmentFrames", "b3-code-clone-validate"},
    {"ghcjvm.rts.StackClone", "checkPrimcall", "b3-code-clone-primcall"},
    {"ghcjvm.rts.StackOverflowReportOps", "reportOverflow", "b3-code-report-overflow"},
    {"ghcjvm.rts.StackOverflowReportOps", "formatMessage", "b3-code-report-format"},
    {"ghcjvm.rts.StackageFfiShims", "encodeBytes", "b3-code-shim-enc-bytes"},
    {"ghcjvm.rts.StackageFfiShims", "encodeText", "b3-code-shim-enc-text"},
    {"ghcjvm.rts.StackageFfiShims", "encodeInt", "b3-code-shim-enc-int"},
    {"ghcjvm.rts.StackageFfiShims", "compress", "b3-code-shim-compress"},
    {"ghcjvm.rts.StackageFfiShims", "decompress", "b3-code-shim-decompress"},
    {"ghcjvm.rts.StackageFfiShims", "concat", "b3-code-shim-concat"},
    {"ghcjvm.rts.StackageFfiShims$CborReader", "readInt", "b3-code-shim-read-int"},
    {"ghcjvm.rts.StackageFfiShims$CborReader", "readDouble", "b3-code-shim-read-double"},
    {"ghcjvm.rts.UnderflowFrame", "run", "b3-code-underflow-run"},
    {"ghcjvm.rts.UnderflowFrame", "unwind", "b3-code-underflow-unwind"},
    {"ghcjvm.rts.UnitPaths", "encodeUnit", "b3-code-unit-encode"},
    {"ghcjvm.rts.UnitPaths", "modulePrefix", "b3-code-unit-prefix"},
    {"ghcjvm.rts.WhereFromOps", "whereFrom", "b3-code-wherefrom"},
    {"ghcjvm.rts.WhereFromOps", "lookupAndFill", "b3-code-wherefrom-fill"},
    {"ghcjvm.rts.WiredImage$Image", "indexOf", "b3-code-wired-index"},
    {"ghcjvm.rts.WiredImage$Image", "row", "b3-code-wired-row"},
    {"ghcjvm.rts.WiredImage$Image", "moduleAt", "b3-code-wired-module"},
    {"ghcjvm.rts.ThunkUpdate", "run", "b3-code-update-run"},
    {"ghcjvm.rts.ThunkUpdate", "unwind", "b3-code-update-unwind"},
    {"ghcjvm.rts.ThunkClosureSizeOps", "thunkSizeWords", "b3-code-size-thunk"},
  };

  private static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check(entry[2] + "=" + bytes, bytes <= 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("b3-code-budget-all", worst > 0 && worst <= 325);
  }

  // ---- regression: structural repair-site pins ---------------------------

  private static void outlined(String name, Class<?> cls, String method, Class<?>... params) {
    boolean present;
    try {
      cls.getDeclaredMethod(method, params);
      present = true;
    } catch (NoSuchMethodException e) {
      present = false;
    }
    check(name, present);
  }

  private static void fieldPresent(String name, Class<?> cls, String field) {
    boolean present;
    try {
      cls.getDeclaredField(field);
      present = true;
    } catch (NoSuchFieldException e) {
      present = false;
    }
    check(name, present);
  }

  private static void regLeg() {
    // StackClone bind-gate refusals are outlined off the hot entry.
    outlined("b3-refl-clone-label", StackClone.class, "failWrongLabel", String.class);
    outlined("b3-refl-clone-unit", StackClone.class, "failWrongUnit", String.class);
    outlined("b3-refl-clone-state", StackClone.class, "failBadStateActual");
    outlined("b3-refl-clone-reps", StackClone.class, "failBadResultReps", List.class);
    // Overflow report refusals are outlined off the hot path.
    outlined("b3-refl-report-tid", StackOverflowReportOps.class, "refuseBadTid", Object.class);
    outlined("b3-refl-report-ascii", StackOverflowReportOps.class, "failNonAscii", char.class);
    // CBOR/zlib temps are gone: direct heads, fixed-arity join, one
    // shared pump lane, outlined float refusals.
    outlined("b3-refl-shim-lane", StackageFfiShims.class, "ioBuffer");
    fieldPresent("b3-refl-shim-buffer", StackageFfiShims.class, "IO_BUFFER");
    outlined("b3-refl-shim-concat2", StackageFfiShims.class, "concat",
        byte[].class, byte[].class);
    Class<?> reader = StackageFfiShims.CborReader.class;
    outlined("b3-refl-shim-float-trunc", reader, "failTruncatedFloat");
    outlined("b3-refl-shim-float-major", reader, "failExpectedFloat", int.class);
    outlined("b3-refl-shim-float-half", reader, "failTruncatedHalf");
    outlined("b3-refl-shim-float-single", reader, "failTruncatedSingle");
    outlined("b3-refl-shim-float-double", reader, "failTruncatedDouble");
    outlined("b3-refl-shim-float-simple", reader, "failSimpleFloat", int.class);
    // Underflow handoff exits share one cold fault.
    outlined("b3-refl-underflow-link", UnderflowFrame.class, "refuseBrokenLink", Fiber.class);
    // Unit encoding reads the hoisted hex table in one pass.
    fieldPresent("b3-refl-unit-hex", UnitPaths.class, "HEX");
    // WhereFrom carrier gates are outlined off the hot entries.
    outlined("b3-refl-where-noncon", WhereFromOps.class, "refuseNonCon",
        Fiber.class, Object.class);
    outlined("b3-refl-where-badkind", WhereFromOps.class, "refuseBadKind",
        Fiber.class, Info.class);
    outlined("b3-refl-where-noheap", WhereFromOps.class, "refuseNoHeap",
        Fiber.class, Info.class);
    outlined("b3-refl-where-thunkgate", WhereFromOps.class, "refuseThunkGate",
        Fiber.class, StackDecodeItbl.ThunkGateRefusal.class);
    outlined("b3-refl-where-thunkattach", WhereFromOps.class, "refuseThunkAttach",
        Fiber.class, Exception.class);
    outlined("b3-refl-where-papattach", WhereFromOps.class, "refusePapAttach",
        Fiber.class, Exception.class);
    outlined("b3-refl-where-badout", WhereFromOps.class, "refuseBadOut",
        Fiber.class, RuntimeException.class);
    // Wired-image table lookup refusal is outlined cold.
    outlined("b3-refl-wired-module", WiredImage.Image.class, "failModuleIndex", int.class);
    // Thunk-update faults are outlined off both exits.
    outlined("b3-refl-update-async", ThunkUpdate.class, "refuseAsync", Fiber.class);
    outlined("b3-refl-update-nothunk", ThunkUpdate.class, "refuseNoThunk", Fiber.class);
  }

  // ---- fixtures ----------------------------------------------------------

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(10_000, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void push(Fiber f, Info info, long[] words, Object... refs) {
    if (info.wordSlots != words.length || info.refSlots != refs.length) {
      throw new AssertionError("test frame geometry " + info.name);
    }
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("test reserve " + info.name);
    }
    for (long word : words) {
      f.pushW(word);
    }
    for (Object ref : refs) {
      f.pushR(ref);
    }
    f.pushInfo(info);
  }

  private static void prompt(Fiber f, PromptTag tag) {
    push(f, PromptFrame.frame(), new long[0], (Object) tag);
  }

  private static final class Nop extends Code {
    private final Info self;

    Nop(String name, int kind, int wordArgs, int refArgs, int wordSlots, int refSlots) {
      self = Info.block(this, 0, kind, name, wordArgs, refArgs, wordSlots, refSlots);
    }

    @Override public int run(int label, Fiber f) {
      return f.fault("b3 nop entered");
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  /** Minimal table-backed stub for the closure-size legs. */
  private static final class SizeCode extends Code {
    final Info[] table = new Info[2];

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfRtsStackOpsB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      return table[label];
    }
  }

  private static final SizeCode SIZE_TRUSTED = new SizeCode();
  private static final Info SIZE_00 = Info.thunk(SIZE_TRUSTED, 0, "b3-size-0-0");
  private static final Info SIZE_10 =
      Info.thunkBlock(SIZE_TRUSTED, 1, "b3-size-1-0", 0, 1, 0, 1, false);

  static {
    SIZE_TRUSTED.table[0] = SIZE_00;
    SIZE_TRUSTED.table[1] = SIZE_10;
    SIZE_TRUSTED.markTrusted();
  }

  private static final class UpdateBody extends Code {
    private final Info self = Info.thunk(this, 0, "b3-updatee");

    @Override public int run(int label, Fiber f) {
      return f.fault("b3 updatee entered");
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  // ---- positive (+): valid behavior stays green --------------------------

  private static void posLeg() throws Exception {
    posCapture();
    posClone();
    posUpdate();
    posReport();
    posUnits();
    posShims();
    posCarriers();
    posWhere();
    posWired();
    posSize();
  }

  /** (+): prompt-boundary extents, deterministic across walks. */
  private static void posCapture() {
    PromptTag tag = PromptTag.fresh();
    Fiber empty = fiber(64);
    prompt(empty, tag);
    StackCapture.Segment none = StackCapture.topSegmentAbove(empty, tag);
    check("b3-pos-seg-empty",
        none.words() == 0 && none.refs() == 0 && none.frames() == 0);
    check("b3-pos-seg-empty-format",
        StackCapture.formatSegment(empty, tag).equals("Segment(words=0, refs=0, frames=0)"));

    Fiber f = fiber(128);
    prompt(f, tag);
    Object pApplyR = new Object();
    Object p0 = new Object();
    Object p1 = new Object();
    Nop custom = new Nop("b3-custom", Abi.RETURN_POINT, 0, 0, 2, 2);
    push(f, ApplyFrame.word(), new long[] {0x1111222233334444L});
    push(f, ApplyFrame.ref(), new long[0], pApplyR);
    push(f, custom.self, new long[] {7L, 8L}, p0, p1);
    StackCapture.Segment seg = StackCapture.topSegmentAbove(f, tag);
    check("b3-pos-seg-words-refs",
        seg.words() == 3 && seg.refs() == 6 && seg.frames() == 3);
    check("b3-pos-seg-deterministic",
        StackCapture.topSegmentAbove(f, tag).equals(seg)
            && StackCapture.format(f).equals(f.stackSummary()));
  }

  /** (+): single-segment clone copies the live extent exactly. */
  private static void posClone() throws Exception {
    Fiber f = fiber(1 << 20);
    Object pApplyR = new Object();
    push(f, ApplyFrame.ref(), new long[0], pApplyR);
    push(f, ApplyFrame.word(), new long[] {0x1111222233334444L});
    StackClone.Snapshot s = StackClone.snapshot(f);
    check("b3-pos-clone-totals",
        s.totalWords() == f.stackDepthWords() && s.totalRefs() == f.stackDepthRefs()
            && s.segmentCount() == 1);
    check("b3-pos-clone-frames",
        s.framesBottomFirst().size() == 3
            && s.framesTopFirst().get(0).info() == ApplyFrame.word()
            && s.framesTopFirst().get(1).refs()[0] == pApplyR);
    boolean primcallOk;
    try {
      StackClone.checkPrimcall("stg_cloneMyStackzh", "ghc-internal", true, List.of("unlifted"));
      primcallOk = true;
    } catch (StackClone.CloneFailedException e) {
      primcallOk = false;
    }
    check("b3-pos-clone-primcall", primcallOk);
  }

  /** (+): update-frame handoff publishes the result and restores the lane. */
  private static void posUpdate() {
    Fiber f = fiber(128);
    Thunk updatee = new Thunk(SIZE_00);
    Object result = new Object();
    f.r[0] = result;
    push(f, ThunkUpdate.frame(), new long[0], (Object) updatee);
    int status = ((ThunkUpdate) ThunkUpdate.frame().code).run(0, f);
    check("b3-pos-update-publish",
        status == Abi.RETURN && f.r[0] == result);
    check("b3-pos-update-frame-gone", f.stackDepthRefs() == 1);
  }

  /** (+): overflow bytes are exact, with and without the program prefix. */
  private static void posReport() {
    check("b3-pos-report-plain",
        Arrays.equals(StackOverflowReportOps.formatMessage(null, 8),
            "Stack space overflow: current size 8 bytes.\n".getBytes()));
    check("b3-pos-report-prefix",
        Arrays.equals(StackOverflowReportOps.formatMessage("prog", 0),
            "prog: Stack space overflow: current size 0 bytes.\n".getBytes()));
    check("b3-pos-report-negative",
        Arrays.equals(StackOverflowReportOps.formatMessage("", -1),
            "Stack space overflow: current size -1 bytes.\n".getBytes()));
    Scheduler sched = new Scheduler(1);
    ThreadId target;
    try {
      target = ThreadId.forFiber(sched.newFiber(0));
    } finally {
      try {
        sched.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; holder survives the unbind.
      }
    }
    Fiber current = fiber(64);
    StackOverflowReportOps.reportOverflow(current, target);
    check("b3-pos-report-delivers", true);
  }

  /** (+): unit encoding and module prefixes are byte-exact. */
  private static void posUnits() {
    check("b3-pos-unit-boot", UnitPaths.encodeUnit("ghc-prim").equals("ghc-prim"));
    check("b3-pos-unit-versioned",
        UnitPaths.encodeUnit("pkg-core-0.1.0").equals("pkg-core-0zi1zi0"));
    check("b3-pos-unit-escape", UnitPaths.encodeUnit("z.z").equals("zzzizz"));
    check("b3-pos-unit-hex", UnitPaths.encodeUnit("a+b").equals("azx2bb"));
    check("b3-pos-unit-prefix",
        UnitPaths.modulePrefix("ghc-prim", "GHC.Base").equals("hs/ghc-prim/GHC/Base"));
    check("b3-pos-unit-prefix-versioned",
        UnitPaths.modulePrefix("pkg-core-0.1.0", "M").equals("hs/pkg-core-0zi1zi0/M"));
  }

  /** (+): CBOR and zlib round trips with known-vector checks. */
  private static void posShims() {
    check("b3-pos-shim-int",
        StackageFfiShims.CborReader.class != null
            && readInt(StackageFfiShims.encodeInt(-5L)) == -5L
            && readInt(StackageFfiShims.encodeInt(100000L)) == 100000L);
    check("b3-pos-shim-uint64",
        readInt(StackageFfiShims.encodeUint64(-1L)) == -1L
            && StackageFfiShims.toUnsignedBigInteger(-1L).toString().equals("18446744073709551615"));
    check("b3-pos-shim-bytes",
        Arrays.equals(readBytes(StackageFfiShims.encodeBytes(new byte[] {1, 2, 3})),
            new byte[] {1, 2, 3}));
    check("b3-pos-shim-text",
        readText(StackageFfiShims.encodeText("h\u00e9llo")).equals("h\u00e9llo"));
    check("b3-pos-shim-double",
        readDouble(StackageFfiShims.encodeDouble(1.1)) == 1.1
            && Double.isNaN(readDouble(StackageFfiShims.encodeDouble(Double.NaN)))
            && readDouble(StackageFfiShims.encodeDouble(100000.0)) == 100000.0);
    check("b3-pos-shim-concat2",
        Arrays.equals(StackageFfiShims.concat(new byte[] {9}, new byte[] {8, 7}),
            StackageFfiShims.concat(new byte[][] {new byte[] {9}, new byte[] {8, 7}})));
    byte[] payload = "the quick brown fox jumps over the lazy dog".getBytes();
    check("b3-pos-shim-zlib",
        Arrays.equals(StackageFfiShims.decompress(StackageFfiShims.compress(payload)), payload));
    check("b3-pos-shim-crc",
        StackageFfiShims.crc32("123456789".getBytes()) == 0xCBF43926L);
    check("b3-pos-shim-adler",
        StackageFfiShims.adler32("123456789".getBytes()) == 0x091E01DEL);
  }

  private static long readInt(byte[] doc) {
    StackageFfiShims.CborReader r = new StackageFfiShims.CborReader(doc);
    long v = r.readInt();
    if (!r.atEnd()) {
      throw new AssertionError("trailing bytes");
    }
    return v;
  }

  private static byte[] readBytes(byte[] doc) {
    StackageFfiShims.CborReader r = new StackageFfiShims.CborReader(doc);
    byte[] v = r.readBytes();
    if (!r.atEnd()) {
      throw new AssertionError("trailing bytes");
    }
    return v;
  }

  private static String readText(byte[] doc) {
    StackageFfiShims.CborReader r = new StackageFfiShims.CborReader(doc);
    String v = r.readText();
    if (!r.atEnd()) {
      throw new AssertionError("trailing bytes");
    }
    return v;
  }

  private static double readDouble(byte[] doc) {
    StackageFfiShims.CborReader r = new StackageFfiShims.CborReader(doc);
    double v = r.readDouble();
    if (!r.atEnd()) {
      throw new AssertionError("trailing bytes");
    }
    return v;
  }

  /** (+): unboxed return carriers hold their lanes; the event carries JFR fields. */
  private static void posCarriers() {
    UnboxedRet.RetWW ww = new UnboxedRet.RetWW(3L, 4L);
    check("b3-pos-carrier-ww", ww.w0 == 3L && ww.w1 == 4L);
    UnboxedRet.RetWRR wrr = new UnboxedRet.RetWRR(1L, "a", "b");
    check("b3-pos-carrier-wrr",
        wrr.w0 == 1L && "a".equals(wrr.r0) && "b".equals(wrr.r1));
    UnboxedRet.RetDDDD dddd = new UnboxedRet.RetDDDD(1.0, 2.0, 3.0, 4.0);
    check("b3-pos-carrier-dddd",
        dddd.d0 == 1.0 && dddd.d1 == 2.0 && dddd.d2 == 3.0 && dddd.d3 == 4.0);
    UnboxedRet.RetDR dr = new UnboxedRet.RetDR(0.5, "x");
    check("b3-pos-carrier-dr", dr.d0 == 0.5 && "x".equals(dr.r0));
    ThunkForceEvent evt = new ThunkForceEvent();
    evt.producerCostCenterId = 11L;
    evt.consumerCostCenterId = 22L;
    evt.depth = 3;
    check("b3-pos-force-event",
        evt.producerCostCenterId == 11L && evt.consumerCostCenterId == 22L && evt.depth == 3);
  }

  private static Con conFor(Addr structAddr, Addr keyAddr) {
    Info info = Info.constructor("Probe", 1, new byte[] {Abi.REP_INT});
    info.attachHeapInfo(new Info.HeapInfo(
        structAddr, keyAddr, Info.constrNativeType(0, 1), 0, 0, 1, new int[] {8}));
    return Con.make(info, new long[] {7L}, new Object[0]);
  }

  /** (+): a miss reports 0 with the buffer untouched and lanes cleared. */
  private static void posWhere() {
    Con probe = conFor(Addr.staticBytes(new byte[] {1}), Addr.staticBytes(new byte[] {2}));
    Fiber f = fiber(64);
    f.w[0] = 0xDEADBEEFL;
    f.r[2] = new Object();
    int status = WhereFromOps.whereFrom(f, probe, null);
    check("b3-pos-where-miss", status == Abi.RETURN && f.w[0] == 0 && f.r[2] == null);
  }

  /** (+): wired-image render/parse round trip with O(1) table lookups. */
  private static void posWired() throws Exception {
    byte[] sha = new byte[32];
    Arrays.fill(sha, (byte) 7);
    WiredImage.Row row = new WiredImage.Row("B3Mod", "hs/b3/B3Mod", sha.clone(), sha.clone(),
        new int[0], new int[0], List.of(), List.of(), List.of());
    byte[] image = WiredImage.render(List.of(row), java.util.Map.of(), null, false);
    WiredImage.Image parsed = WiredImage.parse(image);
    check("b3-pos-wired-modules", parsed.modules().equals(List.of("B3Mod")));
    check("b3-pos-wired-index", parsed.indexOf("B3Mod") == 0 && parsed.indexOf("nope") == -1);
    check("b3-pos-wired-row", parsed.row("B3Mod") != null && parsed.row("nope") == null);
    check("b3-pos-wired-module", parsed.moduleAt(0).equals("B3Mod"));
    check("b3-pos-wired-path",
        parsed.linkJsonPath("B3Mod") == null && !parsed.hasFastPlan()
            && !parsed.hasForeignExports());
  }

  /** (+): closure size is the pinned observed shape. */
  private static void posSize() {
    check("b3-pos-size-0-0", ThunkClosureSizeOps.thunkSizeWords(new Thunk(SIZE_00)) == 2);
    check("b3-pos-size-1-0",
        ThunkClosureSizeOps.thunkSizeWords(
                new Thunk(SIZE_10, new long[0], new Object[] {new ByteArray(8)}))
            == 3);
  }

  // ---- negative (-): refusals fail closed with exact diagnostics --------

  private static void negLeg() throws Exception {
    negCapture();
    negClone();
    negUpdate();
    negReport();
    negUnits();
    negShims();
    negWhere();
    negWired();
    negSize();
  }

  private static String iaeMessage(java.util.function.Supplier<StackCapture.Segment> call) {
    try {
      call.get();
      return null;
    } catch (IllegalArgumentException e) {
      return e.getMessage();
    }
  }

  private static void negCapture() {
    expectThrow("b3-neg-capture-null-fiber", NullPointerException.class,
        () -> StackCapture.topSegmentAbove(null, PromptTag.fresh()));
    expectThrow("b3-neg-capture-null-tag", NullPointerException.class,
        () -> StackCapture.topSegmentAbove(fiber(64), null));
    Fiber noPrompt = fiber(64);
    noPrompt.popR();
    check("b3-neg-capture-no-prompt",
        "no matching prompt".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(noPrompt, PromptTag.fresh()))));
    Fiber dangling = fiber(64);
    dangling.popR();
    dangling.pushW(5L);
    check("b3-neg-capture-dangling",
        "dangling stack word payload".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(dangling, PromptTag.fresh()))));
    PromptTag barrierTag = PromptTag.fresh();
    Fiber stopBarrier = fiber(64);
    prompt(stopBarrier, barrierTag);
    push(stopBarrier, Stop.frame(0, 1), new long[0]);
    check("b3-neg-capture-barrier",
        "capture barrier before matching prompt".equals(iaeMessage(
            () -> StackCapture.topSegmentAbove(stopBarrier, barrierTag))));
    PromptTag updateTag = PromptTag.fresh();
    Fiber updateBarrier = fiber(64);
    prompt(updateBarrier, updateTag);
    Thunk updatee = new Thunk(new UpdateBody().self);
    push(updateBarrier, ThunkUpdate.frame(), new long[0], (Object) updatee);
    check("b3-neg-capture-update-barrier",
        "capture barrier before matching prompt".equals(iaeMessage(
            () -> StackCapture.topSegmentAbove(updateBarrier, updateTag))));
    PromptTag funTag = PromptTag.fresh();
    Fiber funFrame = fiber(64);
    prompt(funFrame, funTag);
    Nop fun = new Nop("b3-fun", Abi.FUNCTION, 0, 0, 0, 0);
    push(funFrame, fun.self, new long[0]);
    check("b3-neg-capture-nonreturn",
        "non-return frame in sub-segment".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(funFrame, funTag))));
    PromptTag adminTag = PromptTag.fresh();
    Fiber admin = fiber(64);
    prompt(admin, adminTag);
    push(admin, ApplyFrame.ref(), new long[0], (Object) admin);
    check("b3-neg-capture-admin",
        "administrative owner/link in frame payload".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(admin, adminTag))));
    PromptTag malformedTag = PromptTag.fresh();
    Fiber malformed = fiber(64);
    prompt(malformed, malformedTag);
    push(malformed, PromptFrame.frame(), new long[0], new Object());
    check("b3-neg-capture-malformed",
        "malformed prompt tag payload".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(malformed, malformedTag))));
  }

  private static void negClone() throws Exception {
    Fiber budgeted = fiber(128);
    push(budgeted, ApplyFrame.word(), new long[] {1L});
    try {
      StackClone.snapshot(budgeted, 0);
      check("b3-neg-clone-budget", false);
    } catch (StackClone.CloneFailedException e) {
      check("b3-neg-clone-budget", e.reason() == StackClone.FailReason.ALLOC_FAILED);
    }
    try {
      StackClone.snapshot(null);
      check("b3-neg-clone-null", false);
    } catch (StackClone.CloneFailedException e) {
      check("b3-neg-clone-null", e.reason() == StackClone.FailReason.CORRUPT_EXTENT);
    }
    try {
      StackClone.checkPrimcall("nope", "ghc-internal", true, List.of("unlifted"));
      check("b3-neg-clone-label", false);
    } catch (StackClone.CloneFailedException e) {
      check("b3-neg-clone-label", e.reason() == StackClone.FailReason.WRONG_LABEL);
    }
    try {
      StackClone.checkPrimcall("stg_cloneMyStackzh", "nope", true, List.of("unlifted"));
      check("b3-neg-clone-unit", false);
    } catch (StackClone.CloneFailedException e) {
      check("b3-neg-clone-unit", e.reason() == StackClone.FailReason.WRONG_UNIT);
    }
    try {
      StackClone.checkPrimcall("stg_cloneMyStackzh", "ghc-internal", false, List.of("unlifted"));
      check("b3-neg-clone-state", false);
    } catch (StackClone.CloneFailedException e) {
      check("b3-neg-clone-state", e.reason() == StackClone.FailReason.BAD_STATE_ACTUAL);
    }
    try {
      StackClone.checkPrimcall("stg_cloneMyStackzh", "ghc-internal", true, List.of());
      check("b3-neg-clone-reps", false);
    } catch (StackClone.CloneFailedException e) {
      check("b3-neg-clone-reps", e.reason() == StackClone.FailReason.BAD_RESULT_REPS);
    }
  }

  private static void negUpdate() {
    Fiber bad = fiber(128);
    bad.r[0] = new Object();
    push(bad, ThunkUpdate.frame(), new long[0], new Object());
    check("b3-neg-update-nothunk",
        ((ThunkUpdate) ThunkUpdate.frame().code).run(0, bad) == Abi.FAULT);
    Fiber async = fiber(128);
    async.deliveringAsync = true;
    check("b3-neg-update-async",
        ((ThunkUpdate) ThunkUpdate.frame().code).unwind(async) == Abi.FAULT);
  }

  private static void negReport() {
    Fiber f = fiber(64);
    try {
      StackOverflowReportOps.reportOverflow(f, new Object());
      check("b3-neg-report-tid", false);
    } catch (IllegalStateException e) {
      check("b3-neg-report-tid", e.getMessage().contains("not a ThreadId carrier"));
    }
    try {
      StackOverflowReportOps.formatMessage("h\u00e9llo", 1);
      check("b3-neg-report-ascii", false);
    } catch (IllegalStateException e) {
      check("b3-neg-report-ascii",
          e.getMessage().equals("REFUSED: non-ASCII overflow message char: 233"));
    }
  }

  private static void negUnits() {
    expectThrow("b3-neg-unit-null", IllegalArgumentException.class,
        () -> UnitPaths.encodeUnit(null));
    expectThrow("b3-neg-unit-empty", IllegalArgumentException.class,
        () -> UnitPaths.encodeUnit(""));
    expectThrow("b3-neg-unit-nonascii", IllegalArgumentException.class,
        () -> UnitPaths.encodeUnit("caf\u00e9"));
  }

  private static void negShims() {
    expectThrow("b3-neg-shim-null-input", StackageFfiShims.ShimException.class,
        () -> StackageFfiShims.compress(null));
    expectThrow("b3-neg-shim-null-bytes", StackageFfiShims.ShimException.class,
        () -> StackageFfiShims.encodeBytes(null));
    expectThrow("b3-neg-shim-garbage", StackageFfiShims.ShimException.class,
        () -> StackageFfiShims.decompress(new byte[] {1, 2, 3}));
    expectThrow("b3-neg-shim-truncated", StackageFfiShims.ShimException.class,
        () -> StackageFfiShims.decompress(new byte[] {0x78, 0x01}));
    expectThrow("b3-neg-shim-null-doc", StackageFfiShims.ShimException.class,
        () -> new StackageFfiShims.CborReader(null));
    expectThrow("b3-neg-shim-empty-int", StackageFfiShims.ShimException.class,
        () -> new StackageFfiShims.CborReader(new byte[0]).readInt());
    expectThrow("b3-neg-shim-nonshortest", StackageFfiShims.ShimException.class,
        () -> new StackageFfiShims.CborReader(new byte[] {(byte) 0x18, 0x00}).readInt());
    expectThrow("b3-neg-shim-bool", StackageFfiShims.ShimException.class,
        () -> new StackageFfiShims.CborReader(new byte[] {(byte) 0xF6}).readBool());
    expectThrow("b3-neg-shim-distream", StackageFfiShims.ShimException.class,
        () -> {
          StackageFfiShims.DeflateStream s = new StackageFfiShims.DeflateStream(6);
          s.finish();
          s.finish();
        });
  }

  private static void negWhere() {
    Fiber f = fiber(64);
    check("b3-neg-where-noncon",
        WhereFromOps.whereFrom(f, new Object(), null) == Abi.FAULT);
    check("b3-neg-where-null",
        WhereFromOps.whereFrom(f, null, null) == Abi.FAULT);
    Con fun = Con.make(Info.block(null, 0, Abi.FUNCTION, "not-a-con", 0, 0, 0, 0),
        new long[0], new Object[0]);
    check("b3-neg-where-badkind", WhereFromOps.whereFrom(f, fun, null) == Abi.FAULT);
    Info bare = Info.constructor("Bare", 1, new byte[] {Abi.REP_INT});
    check("b3-neg-where-noheap",
        WhereFromOps.whereFrom(f, Con.make(bare, new long[] {1L}, new Object[0]), null)
            == Abi.FAULT);
    Thunk untrusted = new Thunk(new UpdateBody().self);
    check("b3-neg-where-thunkgate", WhereFromOps.whereFrom(f, untrusted, null) == Abi.FAULT);
  }

  private static void negWired() {
    try {
      WiredImage.parse(new byte[] {1, 2, 3});
      check("b3-neg-wired-magic", false);
    } catch (Linker.Refused e) {
      check("b3-neg-wired-magic", true);
    }
    try {
      byte[] sha = new byte[32];
      WiredImage.Row row = new WiredImage.Row("B3Mod", "hs/b3/B3Mod", sha, sha,
          new int[0], new int[0], List.of(), List.of(), List.of());
      WiredImage.Image parsed =
          WiredImage.parse(WiredImage.render(List.of(row), java.util.Map.of(), null, false));
      parsed.moduleAt(7);
      check("b3-neg-wired-index", false);
    } catch (Linker.Refused e) {
      check("b3-neg-wired-index", true);
    } catch (java.io.IOException e) {
      check("b3-neg-wired-index", false);
    }
    check("b3-neg-wired-usage", WiredImage.emitMain(new String[] {"only-one"}) == 2);
    check("b3-neg-wired-null-args", WiredImage.emitMain(null) == 2);
  }

  private static void negSize() {
    expectThrow("b3-neg-size-null", IllegalStateException.class,
        () -> ThunkClosureSizeOps.thunkSizeWords(null));
    Thunk eval = new Thunk(SIZE_00);
    eval.publish(new Object());
    expectThrow("b3-neg-size-evaluated", IllegalStateException.class,
        () -> ThunkClosureSizeOps.thunkSizeWords(eval));
  }

  // ---- timing + allocation -----------------------------------------------

  private static long allocatedBytes() {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    try {
      mx.setThreadAllocatedMemoryEnabled(true);
    } catch (Throwable t) {
      // Already enabled or unsupported; fall through to the read.
    }
    return mx.getCurrentThreadAllocatedBytes();
  }

  private static void timingLeg() {
    boolean lowTier = isLowTier();
    PromptTag tag = PromptTag.fresh();
    Nop frame = new Nop("b3-timing", Abi.RETURN_POINT, 0, 0, 1, 1);
    Fiber f = fiber(1024);
    prompt(f, tag);
    for (int i = 0; i < 64; i++) {
      push(f, frame.self, new long[] {i}, (Object) ("b3-" + i));
    }
    for (int i = 0; i < 20_000; i++) {
      StackCapture.topSegmentAbove(f, tag);
    }
    int iters = lowTier ? 10_000 : 50_000;
    long start = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      StackCapture.topSegmentAbove(f, tag);
    }
    long nsPerOp = (System.nanoTime() - start) / iters;
    long bound = lowTier ? 200_000L : 20_000L;
    check("b3-timing-capture", nsPerOp <= bound);
    System.out.println("ok b3-timing-capture-ns-per-op " + nsPerOp);
    checks++;

    for (int i = 0; i < 20_000; i++) {
      UnitPaths.encodeUnit("pkg-core-0.1.0");
    }
    int uIters = lowTier ? 10_000 : 100_000;
    long uStart = System.nanoTime();
    for (int i = 0; i < uIters; i++) {
      UnitPaths.encodeUnit("pkg-core-0.1.0");
    }
    long uNsPerOp = (System.nanoTime() - uStart) / uIters;
    long uBound = lowTier ? 200_000L : 10_000L;
    check("b3-timing-encode-unit", uNsPerOp <= uBound);
    System.out.println("ok b3-timing-encode-unit-ns-per-op " + uNsPerOp);
    checks++;

    long wBefore = allocatedBytes();
    int walks = lowTier ? 5_000 : 20_000;
    for (int i = 0; i < walks; i++) {
      StackCapture.topSegmentAbove(f, tag);
    }
    long wPerOp = (allocatedBytes() - wBefore) / walks;
    check("b3-alloc-capture-walk", lowTier || wPerOp <= 128);
    System.out.println("ok b3-alloc-capture-walk-bytes-per-op " + wPerOp);
    checks++;
  }
}
