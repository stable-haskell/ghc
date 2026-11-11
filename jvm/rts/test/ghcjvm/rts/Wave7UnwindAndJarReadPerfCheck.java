// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.lang.ref.WeakReference;
import java.lang.reflect.Field;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.zip.CRC32;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;
import javax.tools.JavaCompiler;

/**
 * WT-7-5: tight synchronous {@code RAISE} unwind plus fast single-pass
 * {@code Main.readJar}.
 *
 * <p>Covers deep (64-frame) and across-segment (spill/{@code UnderflowFrame}
 * restore) synchronous unwinds into both {@link CatchFrame#frame()} and
 * {@link CatchFrame#compiledFrame()}, the {@code ThunkUpdate} re-raise rule,
 * {@code MaskFrame} restoration, the live {@code allowUserFfi} short-circuit
 * matrix, uncaught raises, {@code STM_RETRY} bypassing {@code catch#} into
 * {@code CatchRetryFrame}, and byte-exact plus refusal behavior of
 * {@code Main.readJar}.
 *
 * <p>RTS-only: compiles against {@code jvm/rts/src} plus {@code bcprov}
 * alone (no compiler-tree references).
 *
 * <p>Run: {@code java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.Wave7UnwindAndJarReadPerfCheck}.
 */
public final class Wave7UnwindAndJarReadPerfCheck {
  private Wave7UnwindAndJarReadPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ---------------------------------------------------------- block fixtures

  /** Returns {@code result} in {@code r[0]} with no stack effect. */
  private static final class ValueBlock extends Code {
    final Object result;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "w7-value", 0, 0, 0, 0);

    ValueBlock(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Raises {@code ex} with no stack effect. */
  private static final class RaiseBlock extends Code {
    final HsException ex;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "w7-raise", 0, 0, 0, 0);

    RaiseBlock(HsException ex) {
      this.ex = ex;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** STM left-branch action: marks retry and raises {@code STM_RETRY}. */
  private static final class RetryBlock extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "w7-retry", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Stm.retry(f);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * STM nullary action shape: a formal-1 function consuming the void/state
   * argument, as codegen emits (same descriptor shape as the orElse
   * boundary tests). Entered via {@code Stm.enterNullaryAction}, which
   * saturates the void argument with no residual apply frame.
   */
  private static final class RightBlock extends Code {
    final Object result;
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w7-right", 0, 0, 1, 0, 0);

    RightBlock(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Never runs; marks a stack slot whose unwind must pop it, not run it. */
  private static final class NopFrame extends Code {
    final Info frame;

    NopFrame(String name, int wordSlots, int refSlots) {
      this.frame = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("nop frame ran");
    }

    @Override
    public Info info(int label) {
      return frame;
    }
  }

  /**
   * Direct-catch handler: records entry state, ends the run with DONE. Takes
   * the payload in {@code r[0]} (1 ref formal), like every direct handler.
   */
  private static final class RecordingHandler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w7-handler", 0, 1, 0, 0);
    Object got;
    int entryMask = -1;
    boolean sawMaskFrame;
    boolean slotsNull = true;
    int depthWords = -1;
    int depthRefs = -1;
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      got = f.r[0];
      entryMask = f.mask;
      sawMaskFrame = f.topInfo() == MaskFrame.frame();
      depthWords = f.stackDepthWords();
      depthRefs = f.stackDepthRefs();
      slotsNull = slotsNullAbove(f);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Compiled-catch trampoline stand-in: 0W2R, reads the closure from
   * {@code r[1]} and the exception from {@code r[0]}, records entry state,
   * and returns {@code outcome}.
   */
  private static final class Trampoline extends Code {
    final Object expected;
    final Object payload;
    final Object outcome;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "w7-trampoline", 0, 2, 0, 0);
    int entryMask = -1;
    boolean sawMaskFrame;
    boolean slotsNull = true;
    int calls;

    Trampoline(Object expected, Object payload, Object outcome) {
      this.expected = expected;
      this.payload = payload;
      this.outcome = outcome;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      entryMask = f.mask;
      sawMaskFrame = f.topInfo() == MaskFrame.frame();
      slotsNull = slotsNullAbove(f);
      if (f.r[1] != expected || f.r[0] != payload) {
        return f.fault("trampoline handoff mismatch r0=" + f.r[0] + " r1=" + f.r[1]);
      }
      f.r[1] = null; // take the handoff register, as production must.
      f.r[0] = outcome;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Raise-only pop for the compiled layout: unwinds past it, never runs. */
  private static final class PopRaiseOnly extends Code {
    static final PopRaiseOnly CODE = new PopRaiseOnly();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<w7-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("raise-only pop ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Thunk body: counts evaluations, then raises a fresh-payload exception. */
  private static final class CountingRaiser extends Code {
    private final Info self = Info.thunk(this, 0, "w7-counting-raiser");
    int count;
    Object firstPayload;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      Object payload = new Object();
      if (firstPayload == null) {
        firstPayload = payload;
      }
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w7-enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------------- stack probes

  /**
   * Direct null-GC-root probe: every reference slot at or above the stack
   * pointer must be null (popped frames clear their slots, INV-HEAP-002).
   */
  private static boolean slotsNullAbove(Fiber f) {
    try {
      Field rsF = Fiber.class.getDeclaredField("rs");
      rsF.setAccessible(true);
      Field rspF = Fiber.class.getDeclaredField("rsp");
      rspF.setAccessible(true);
      Object[] rs = (Object[]) rsF.get(f);
      int rsp = (int) rspF.get(f);
      for (int i = rsp; i < rs.length; i++) {
        if (rs[i] != null) {
          return false;
        }
      }
      return true;
    } catch (ReflectiveOperationException e) {
      return false;
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 100_000, true);
  }

  private static void pushNops(Fiber f, NopFrame nop, int n, String tag) {
    for (int i = 0; i < n; i++) {
      // Payload ref plus the frame Info itself.
      if (!f.reserve(0, 2)) {
        throw new AssertionError(tag + " reserve failed: " + f.faultMessage());
      }
      f.pushR(new Object());
      f.pushInfo(nop.frame);
    }
  }

  // ------------------------------------------------------- + deep unwinds

  /**
   * Deep synchronous unwind into a direct catch frame: dozens of
   * default-unwind frames plus mask/profile/capture/annotate frames whose
   * exact restore semantics must survive the tight loop.
   */
  private static void deepUnwindDirect(int nops, String tag) {
    Object payload = new Object();
    RecordingHandler handler = new RecordingHandler();
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    if (!CatchFrame.push(f, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
      check(tag + " catch push", false, orFault(f));
      return;
    }
    pushNops(f, new NopFrame("<w7-nop>", 0, 1), nops, tag);
    // A mask restore below the raise point: the unwind must restore UNMASKED
    // here, so the handler installs under the raise-context (UNMASKED) mask.
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      check(tag + " mask push", false, orFault(f));
      return;
    }
    if (!ProfileFrame.push(f, "w7-profile")) {
      check(tag + " profile push", false, orFault(f));
      return;
    }
    if (!CaptureFrame.push(f)) {
      check(tag + " capture push", false, orFault(f));
      return;
    }
    if (!AnnotateStackFrame.push(f, "w7-annotation")) {
      check(tag + " annotate push", false, orFault(f));
      return;
    }
    pushNops(f, new NopFrame("<w7-nop-top>", 0, 1), 3, tag);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
    int status = Dispatcher.run(f);
    check(tag + " completes", status == Abi.DONE, "status=" + status + " " + orFault(f));
    check(tag + " delivers the payload", handler.got == payload, "got=" + handler.got);
    check(tag + " handler installed under mapped mask",
        handler.entryMask == Abi.MASKED_INTERRUPTIBLE, "mask=" + handler.entryMask);
    check(tag + " install pushed the mask restore", handler.sawMaskFrame, "no MaskFrame atop");
    check(tag + " popped slots are null GC roots", handler.slotsNull, "leaked ref slot");
  }

  /** Same deep shape into a compiled catch frame via a 0W2R trampoline. */
  private static void deepUnwindCompiled(int nops, String tag) {
    Object payload = new Object();
    Object closure = new Object();
    Object outcome = new Object();
    Trampoline trampoline = new Trampoline(closure, payload, outcome);
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, Abi.MASKED_UNINTERRUPTIBLE)) {
      check(tag + " catch push", false, orFault(f));
      return;
    }
    if (!f.reserve(0, 1)) {
      check(tag + " pop reserve failed", false, orFault(f));
      return;
    }
    f.pushInfo(PopRaiseOnly.FRAME);
    pushNops(f, new NopFrame("<w7-nop>", 0, 1), nops, tag);
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      check(tag + " mask push", false, orFault(f));
      return;
    }
    if (!ProfileFrame.push(f, "w7-profile")) {
      check(tag + " profile push", false, orFault(f));
      return;
    }
    pushNops(f, new NopFrame("<w7-nop-top>", 0, 1), 3, tag);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
    int status = Dispatcher.run(f);
    check(tag + " completes", status == Abi.DONE, "status=" + status + " " + orFault(f));
    check(tag + " trampoline ran once with payload+closure",
        trampoline.calls == 1 && f.r[0] == outcome, "calls=" + trampoline.calls);
    check(tag + " handler installed under mapped mask",
        trampoline.entryMask == Abi.MASKED_INTERRUPTIBLE, "mask=" + trampoline.entryMask);
    check(tag + " popped slots are null GC roots", trampoline.slotsNull, "leaked ref slot");
    // The mid-stack mask frame restored UNMASKED before the catch, so the
    // raise-context mask at install time (and the restore) is UNMASKED.
    check(tag + " restore returns to raise-context mask", f.mask == Abi.UNMASKED,
        "mask=" + f.mask);
  }

  private static String orFault(Fiber f) {
    return f.faultMessage() == null ? "" : f.faultMessage();
  }

  // ------------------------------------------------------- + thunk + masking

  /**
   * A {@code ThunkUpdate} frame mid-path through the tight loop must publish
   * the re-raise (never revert): the body runs once and a second force
   * re-raises the same exception.
   */
  private static void thunkUpdatePublishesRaise() {
    String tag = "thunk-update";
    CountingRaiser body = new CountingRaiser();
    Thunk t = new Thunk(body.entry());
    Fiber f1 = fiber();
    f1.pushInfo(Stop.frame(0, 0));
    RecordingHandler h1 = new RecordingHandler();
    if (!CatchFrame.push(f1, h1.self, Abi.UNMASKED)) {
      check(tag + " first catch push", false, orFault(f1));
      return;
    }
    pushNops(f1, new NopFrame("<w7-nop>", 0, 1), 64, tag);
    f1.next = new EnterThunk(t).entry();
    int st1 = Dispatcher.run(f1);
    check(tag + " first force raises to handler",
        st1 == Abi.DONE && h1.got == body.firstPayload && body.count == 1,
        "st=" + st1 + " count=" + body.count + " " + orFault(f1));
    check(tag + " thunk holds the re-raise, not a revert",
        t.stateAcquire() == Thunk.INDIRECTION, "state=" + t.stateAcquire());

    Fiber f2 = fiber();
    f2.pushInfo(Stop.frame(0, 0));
    RecordingHandler h2 = new RecordingHandler();
    if (!CatchFrame.push(f2, h2.self, Abi.UNMASKED)) {
      check(tag + " second catch push", false, orFault(f2));
      return;
    }
    f2.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(f2);
    check(tag + " second force re-raises without re-running",
        st2 == Abi.DONE && body.count == 1 && h2.got == body.firstPayload,
        "st=" + st2 + " count=" + body.count + " " + orFault(f2));
  }

  /**
   * The mask restores around the handler install must be exact, and the
   * {@code allowUserFfi} short-circuit must preserve behavior while toggling
   * live via {@code System.setProperty} in one JVM.
   */
  private static void allowUserFfiMatrix() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      matrixRow("unmasked/none", Abi.UNMASKED, true, Abi.MASKED_INTERRUPTIBLE);
      System.setProperty("ghcjvm.allowUserFfi", "false");
      matrixRow("unmasked/false-prop", Abi.UNMASKED, true, Abi.MASKED_INTERRUPTIBLE);
      matrixRowMaskedNone();
      System.setProperty("ghcjvm.allowUserFfi", "true");
      // Entering from UNMASKED always pushes the restore, with or without the
      // property: the FFI skip only covers masked entries (native rule).
      matrixRow("unmasked/true", Abi.UNMASKED, true, Abi.MASKED_INTERRUPTIBLE);
      matrixRow("masked/true", Abi.MASKED_INTERRUPTIBLE, false, Abi.MASKED_INTERRUPTIBLE);
      matrixRowMaskedBelow(true);
      System.clearProperty("ghcjvm.allowUserFfi");
      matrixRowMaskedBelow(false);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  private static void matrixRow(String tag, int context, boolean expectPush, int expectEntry) {
    Object payload = new Object();
    RecordingHandler handler = new RecordingHandler();
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    if (!CatchFrame.push(f, handler.self, context)) {
      check("ffi " + tag + " push", false, orFault(f));
      return;
    }
    f.mask = context;
    f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
    int status = Dispatcher.run(f);
    check("ffi " + tag + " completes", status == Abi.DONE, "status=" + status);
    check("ffi " + tag + " delivers", handler.calls == 1 && handler.got == payload,
        "calls=" + handler.calls);
    check("ffi " + tag + " entry mask", handler.entryMask == expectEntry,
        "mask=" + handler.entryMask);
    check("ffi " + tag + (expectPush ? " pushes restore" : " skips restore"),
        handler.sawMaskFrame == expectPush, "sawMaskFrame=" + handler.sawMaskFrame);
  }

  private static void matrixRowMaskedNone() {
    matrixRow("masked/none", Abi.MASKED_INTERRUPTIBLE, true, Abi.MASKED_INTERRUPTIBLE);
  }

  /**
   * Mask frame directly below the catch: visible to the install via
   * {@code topIsMaskFrame} after the catch frame itself is popped. At the
   * handler the stack holds Stop (0W1R) plus the below-mask frame (1W1R), so
   * the push adds exactly 1W+1R over the skip: (2W,3R) vs (1W,2R).
   */
  private static void matrixRowMaskedBelow(boolean ffi) {
    String tag = "below-mask/ffi=" + ffi;
    Object payload = new Object();
    RecordingHandler handler = new RecordingHandler();
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      check("ffi " + tag + " mask push", false, orFault(f));
      return;
    }
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("ffi " + tag + " catch push", false, orFault(f));
      return;
    }
    f.mask = Abi.UNMASKED;
    f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
    int status = Dispatcher.run(f);
    check("ffi " + tag + " completes",
        status == Abi.DONE && handler.calls == 1 && handler.got == payload,
        "status=" + status + " calls=" + handler.calls);
    check("ffi " + tag + " entry mask", handler.entryMask == Abi.MASKED_INTERRUPTIBLE,
        "mask=" + handler.entryMask);
    check("ffi " + tag + " mask frame atop", handler.sawMaskFrame, "no MaskFrame atop");
    int expectW = ffi ? 1 : 2;
    int expectR = ffi ? 2 : 3;
    check("ffi " + tag + (ffi ? " skips restore" : " pushes restore"),
        handler.depthWords == expectW && handler.depthRefs == expectR,
        "w=" + handler.depthWords + " r=" + handler.depthRefs);
  }

  // ------------------------------------------------------- - refusal and STM

  /** Uncaught raises reach {@code Stop} with status and payload, no crash. */
  private static void uncaughtRaise() {
    // Truly empty stack.
    Object payload = new Object();
    Fiber f = fiber();
    f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
    int status = Dispatcher.run(f);
    check("uncaught empty-stack status", status == Abi.FAULT, "status=" + status);
    check("uncaught empty-stack payload",
        f.raised != null && HsException.USER.equals(f.raised.tag()) && f.raised.payload() == payload,
        "raised=" + f.raised);
    check("uncaught empty-stack names the tag",
        f.faultMessage() != null && f.faultMessage().contains("uncaught"),
        "fault=" + f.faultMessage());

    // Stop frame only.
    Object payload2 = new Object();
    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 0));
    g.next = new RaiseBlock(new HsException(HsException.USER, payload2)).entry;
    int st2 = Dispatcher.run(g);
    check("uncaught stop-only status", st2 == Abi.FAULT, "status=" + st2);
    check("uncaught stop-only payload",
        g.raised != null && HsException.USER.equals(g.raised.tag()) && g.raised.payload() == payload2,
        "raised=" + g.raised);
    check("uncaught stop-only drains the stack",
        g.stackDepthWords() == 0 && g.stackDepthRefs() == 0,
        "w=" + g.stackDepthWords() + " r=" + g.stackDepthRefs());
  }

  /**
   * {@code STM_RETRY} propagates past {@code catch#} (mask word restored, no
   * handler) and continues into {@code CatchRetryFrame}, which switches to
   * the right branch.
   */
  private static void stmRetryPastCatch() {
    String tag = "stm-retry";
    Object rightValue = new Object();
    RecordingHandler handler = new RecordingHandler();
    RightBlock right = new RightBlock(rightValue);
    RetryBlock left = new RetryBlock();
    // STM orElse shapes run unchecked, like the orElse boundary tests: the
    // value in r0 crosses refArgs-0 frames (CatchRetry/Atomically) whose
    // declared geometry carries no result registers.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100_000, false);
    f.pushInfo(Stop.frame(0, 1));
    if (!AtomicallyFrame.push(f, right.entry)) {
      check(tag + " atomically push", false, orFault(f));
      return;
    }
    if (!CatchRetryFrame.push(f, left.entry, right.entry)) {
      check(tag + " catchRetry push", false, orFault(f));
      return;
    }
    if (!CatchFrame.push(f, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
      check(tag + " catch push", false, orFault(f));
      return;
    }
    if (!f.reserve(0, 1)) {
      check(tag + " pop reserve failed", false, orFault(f));
      return;
    }
    f.pushInfo(PopRaiseOnly.FRAME);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.next = left.entry;
    int status = Dispatcher.run(f);
    check(tag + " completes on the right branch", status == Abi.DONE,
        "status=" + status + " " + orFault(f));
    check(tag + " delivers the right value", f.r[0] == rightValue, "r0=" + f.r[0]);
    check(tag + " catch# handler bypassed", handler.calls == 0, "calls=" + handler.calls);
    check(tag + " saved mask word restored", f.mask == Abi.MASKED_UNINTERRUPTIBLE,
        "mask=" + f.mask);
  }

  // ------------------------------------------------------- + unwind cache

  /**
   * Override classification: default-unwinding {@code Code} subclasses
   * classify {@code true} (inline pop), custom-unwinding ones {@code false}
   * (virtual override invoked). Goes through the same {@code ClassValue} the
   * dispatcher consults, so a wrong entry breaks the unwind, not just this
   * probe.
   */
  private static void unwindOverrideClassification() {
    String tag = "unwind-classify";
    check(tag + " NopFrame is default", Dispatcher.usesDefaultUnwind(NopFrame.class));
    check(tag + " ValueBlock is default", Dispatcher.usesDefaultUnwind(ValueBlock.class));
    check(tag + " PopRaiseOnly is default", Dispatcher.usesDefaultUnwind(PopRaiseOnly.class));
    check(tag + " CatchFrame is custom",
        !Dispatcher.usesDefaultUnwind(CatchFrame.frame().code.getClass()));
    check(tag + " CatchFrame compiled is custom",
        !Dispatcher.usesDefaultUnwind(CatchFrame.compiledFrame().code.getClass()));
    check(tag + " ThunkUpdate is custom",
        !Dispatcher.usesDefaultUnwind(ThunkUpdate.frame().code.getClass()));
  }

  /**
   * Positive loader-GC regression: a custom {@code Code} subclass loaded in a
   * dedicated ephemeral loader is unwound through {@link Dispatcher}, then
   * every strong reference (fiber, info, code, class, loader) is dropped and
   * bounded GC cycles must collect the loader. A strong-keyed cache would pin
   * it (and its map entry) for the life of the JVM.
   */
  private static void ephemeralLoaderCollectible() throws Exception {
    String tag = "unwind-loader-gc";
    Path work = Files.createTempDirectory("w7-ephemeral-");
    try {
      WeakReference<ClassLoader> weak = loadUnwindAndDrop(work, tag);
      if (weak == null) {
        return; // loadUnwindAndDrop already recorded the failure.
      }
      boolean collected = false;
      for (int i = 0; i < 200 && !collected; i++) {
        // Allocation pressure plus an explicit full GC per cycle; bounded.
        byte[] pressure = new byte[512 * 1024];
        Arrays.fill(pressure, (byte) i);
        System.gc();
        collected = weak.get() == null;
      }
      check(tag + " loader collected", collected && weak.get() == null,
          "ephemeral loader still reachable: cache pins guest ClassLoaders");
    } finally {
      deleteTree(work);
    }
  }

  /**
   * Compiles a custom-unwinding {@code Code} subclass into {@code work}, loads
   * it in a dedicated child loader, classifies it (must be custom), unwinds
   * one of its frames through {@link Dispatcher} into a catch frame, then
   * drops every strong reference and returns only a weak handle on the
   * loader. All strong references are locals, so they die on return and the
   * caller holds no strong path to the loader.
   */
  private static WeakReference<ClassLoader> loadUnwindAndDrop(Path work, String tag)
      throws Exception {
    String className = "EphemeralUnwindCode";
    String source =
        "public final class EphemeralUnwindCode extends ghcjvm.rts.Code {\n"
            + "  final ghcjvm.rts.Info frame = ghcjvm.rts.Info.block(\n"
            + "      this, 0, ghcjvm.rts.Abi.RETURN_POINT, \"<w7-ephemeral>\", 0, 0, 0, 0);\n"
            + "  public ghcjvm.rts.Info frame() {\n"
            + "    return frame;\n"
            + "  }\n"
            + "  @Override\n"
            + "  public int run(int label, ghcjvm.rts.Fiber f) {\n"
            + "    return f.fault(\"ephemeral frame ran\");\n"
            + "  }\n"
            + "  @Override\n"
            + "  public ghcjvm.rts.Info info(int label) {\n"
            + "    return frame;\n"
            + "  }\n"
            + "  @Override\n"
            + "  public int unwind(ghcjvm.rts.Fiber f) {\n"
            + "    return super.unwind(f);\n"
            + "  }\n"
            + "}\n";
    Path src = work.resolve(className + ".java");
    Files.write(src, source.getBytes(StandardCharsets.UTF_8));
    Path out = work.resolve("classes");
    Files.createDirectories(out);
    String classpath = System.getProperty("java.class.path");
    String[] argv = {"-cp", classpath, "-d", out.toString(), src.toString()};
    JavaCompiler javac = javax.tools.ToolProvider.getSystemJavaCompiler();
    if (javac != null) {
      ByteArrayOutputStream log = new ByteArrayOutputStream();
      int rc = javac.run(null, null, log, argv);
      if (rc != 0) {
        check(tag + " ephemeral compiles", false, log.toString(StandardCharsets.UTF_8));
        return null;
      }
    } else {
      String javacBin = Path.of(System.getProperty("java.home"), "bin", "javac").toString();
      Path javacLog = work.resolve("javac.log");
      Process proc =
          new ProcessBuilder(new String[] {javacBin, "-cp", classpath, "-d",
                  out.toString(), src.toString()})
              .redirectErrorStream(true)
              .redirectOutput(javacLog.toFile())
              .start();
      boolean finished =
          proc.waitFor(5, java.util.concurrent.TimeUnit.MINUTES);
      if (!finished) {
        proc.destroyForcibly();
        check(tag + " ephemeral compiles", false, "javac child timed out");
        return null;
      }
      String log = Files.readString(javacLog, StandardCharsets.UTF_8);
      if (proc.exitValue() != 0) {
        check(tag + " ephemeral compiles", false, log);
        return null;
      }
    }
    URLClassLoader loader =
        new URLClassLoader(
            new URL[] {out.toUri().toURL()},
            Wave7UnwindAndJarReadPerfCheck.class.getClassLoader());
    try {
      Class<?> ephemeral = Class.forName(className, true, loader);
      // Custom unwind (overrides unwind) must classify false.
      check(tag + " ephemeral override is custom", !Dispatcher.usesDefaultUnwind(ephemeral));
      Object code = ephemeral.getDeclaredConstructor().newInstance();
      Info frame = (Info) ephemeral.getMethod("frame").invoke(code);
      Object payload = new Object();
      RecordingHandler handler = new RecordingHandler();
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check(tag + " catch push", false, orFault(f));
        return null;
      }
      if (!f.reserve(0, 1)) {
        check(tag + " frame reserve", false, orFault(f));
        return null;
      }
      f.pushInfo(frame);
      f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
      int status = Dispatcher.run(f);
      check(tag + " unwinds into catch", status == Abi.DONE && handler.got == payload,
          "status=" + status + " " + orFault(f));
      check(tag + " popped slots are null GC roots", handler.slotsNull, "leaked ref slot");
      return new WeakReference<>(loader);
    } finally {
      loader.close();
    }
  }

  // ------------------------------------------------------- + readJar exact

  private record JarEntryData(String name, byte[] payload) {}

  private static void readJarExact() throws IOException {
    String tag = "readjar-exact";
    Path work = Files.createTempDirectory("w7-readjar-");
    Throwable failure = null;
    try {
      Random rng = new Random(1234);
      byte[] hsClass = new byte[10_000];
      byte[] rtsClass = new byte[5_000];
      byte[] bcprov = new byte[8_000];
      byte[] nativeLib = new byte[20_000];
      rng.nextBytes(hsClass);
      rng.nextBytes(rtsClass);
      rng.nextBytes(bcprov);
      rng.nextBytes(nativeLib);
      JarEntryData[] entries = {
        new JarEntryData("hs/main/Main.class", hsClass),
        new JarEntryData("hs/main/Main.link.json",
            "{\"format\":\"opaque\"}".getBytes(StandardCharsets.UTF_8)),
        new JarEntryData("META-INF/ghcjvm/entry.json",
            "{\"entry\":1}".getBytes(StandardCharsets.UTF_8)),
        new JarEntryData("META-INF/MANIFEST.MF",
            "Manifest-Version: 1.0\n".getBytes(StandardCharsets.UTF_8)),
        new JarEntryData("ghcjvm/rts/Code.class", rtsClass),
        new JarEntryData("org/bouncycastle/crypto/params/X.class", bcprov),
        new JarEntryData("NATIVE/x86_64/libfoo.so", nativeLib),
        new JarEntryData("empty.bin", new byte[0]),
      };
      Path jar = work.resolve("program.jar");
      try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(jar))) {
        // Directories must be ignored, like JarDuplicateCheck expects.
        zip.putNextEntry(new ZipEntry("META-INF/"));
        zip.closeEntry();
        for (JarEntryData e : entries) {
          zip.putNextEntry(new ZipEntry(e.name()));
          zip.write(e.payload());
          zip.closeEntry();
        }
      }
      Map<String, byte[]> files = Main.readJar(jar.toString());
      check(tag + " file count", files.size() == entries.length,
          "size=" + files.size());
      for (JarEntryData e : entries) {
        check(tag + " preserves " + e.name(),
            Arrays.equals(files.get(e.name()), e.payload()), "mismatch");
      }
    } finally {
      try {
        deleteTree(work);
      } catch (IOException cleanup) {
        if (failure == null) {
          throw cleanup;
        }
        failure.addSuppressed(cleanup);
      }
    }
  }

  // ------------------------------------------------------- - readJar refusal

  private static void readJarRefusals() throws IOException {
    String tag = "readjar-refusal";
    Path work = Files.createTempDirectory("w7-readjar-refuse-");
    try {
      try {
        Main.readJar(work.resolve("missing.jar").toString());
        check(tag + " missing", false, "accepted a missing jar");
      } catch (IOException expected) {
        check(tag + " missing", true);
      }
      Path garbage = work.resolve("garbage.jar");
      Files.write(garbage, new byte[] {0x50, 0x4b, 0x03, 0x04, 0x11, 0x22, 0x33});
      try {
        Main.readJar(garbage.toString());
        check(tag + " garbage", false, "accepted garbage bytes");
      } catch (IOException expected) {
        check(tag + " garbage", true);
      }
      Path full = work.resolve("full.jar");
      try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(full))) {
        zip.putNextEntry(new ZipEntry("hs/main/Main.class"));
        zip.write(new byte[] {1, 2, 3, 4});
        zip.closeEntry();
      }
      byte[] bytes = Files.readAllBytes(full);
      Path truncated = work.resolve("truncated.jar");
      Files.write(truncated, Arrays.copyOf(bytes, bytes.length - 20));
      try {
        Main.readJar(truncated.toString());
        check(tag + " truncated", false, "accepted a truncated jar");
      } catch (IOException expected) {
        check(tag + " truncated", true);
      }
      // Duplicate entry, STORED so names can repeat (JarOutputStream forbids).
      Path dup = work.resolve("duplicate.jar");
      writeStored(dup, new JarEntryData("hs/main/Dup.class", new byte[] {9}),
          new JarEntryData("hs/main/Dup.class", new byte[] {9}));
      try {
        Main.readJar(dup.toString());
        check(tag + " duplicate", false, "accepted a duplicate entry");
      } catch (IOException refused) {
        check(tag + " duplicate",
            "program jar has duplicate entry hs/main/Dup.class".equals(refused.getMessage()),
            "message=" + refused.getMessage());
      }
      // Declared size far above the data: refused before any big allocation.
      Path huge = work.resolve("huge.jar");
      writeStoredLyingSize(huge, "hs/main/Huge.class", new byte[] {7}, 1L << 30);
      try {
        Main.readJar(huge.toString());
        check(tag + " oversized", false, "accepted a lying entry size");
      } catch (IOException expected) {
        check(tag + " oversized", true);
      }
    } finally {
      deleteTree(work);
    }
  }

  /**
   * Minimal STORED ZIP writer (local + central record per entry, duplicates
   * allowed): only for tiny ASCII-named fixtures, not product archive code.
   */
  private static void writeStored(Path jar, JarEntryData... records) throws IOException {
    writeStoredSized(jar, -1L, records);
  }

  private static void writeStoredLyingSize(Path jar, String name, byte[] payload, long lie)
      throws IOException {
    writeStoredSized(jar, lie, new JarEntryData(name, payload));
  }

  private static void writeStoredSized(Path jar, long centralSize, JarEntryData... records)
      throws IOException {
    ByteArrayOutputStream zip = new ByteArrayOutputStream();
    int[] offsets = new int[records.length];
    long[] crcs = new long[records.length];
    byte[][] names = new byte[records.length][];
    for (int i = 0; i < records.length; i++) {
      names[i] = records[i].name().getBytes(StandardCharsets.UTF_8);
      CRC32 crc = new CRC32();
      crc.update(records[i].payload());
      crcs[i] = crc.getValue();
      offsets[i] = zip.size();
      u32(zip, 0x04034b50L);
      u16(zip, 20); u16(zip, 0); u16(zip, 0);
      u16(zip, 0); u16(zip, 0x21);
      u32(zip, crcs[i]);
      u32(zip, records[i].payload().length); u32(zip, records[i].payload().length);
      u16(zip, names[i].length); u16(zip, 0);
      zip.writeBytes(names[i]);
      zip.writeBytes(records[i].payload());
    }
    int centralStart = zip.size();
    for (int i = 0; i < records.length; i++) {
      long size = centralSize >= 0 ? centralSize : records[i].payload().length;
      u32(zip, 0x02014b50L);
      u16(zip, 20); u16(zip, 20);
      u16(zip, 0); u16(zip, 0);
      u16(zip, 0); u16(zip, 0x21);
      u32(zip, crcs[i]);
      u32(zip, size); u32(zip, size);
      u16(zip, names[i].length); u16(zip, 0); u16(zip, 0);
      u16(zip, 0); u16(zip, 0); u32(zip, 0);
      u32(zip, offsets[i]);
      zip.writeBytes(names[i]);
    }
    int centralSizeBytes = zip.size() - centralStart;
    u32(zip, 0x06054b50L);
    u16(zip, 0); u16(zip, 0);
    u16(zip, records.length); u16(zip, records.length);
    u32(zip, centralSizeBytes); u32(zip, centralStart); u16(zip, 0);
    Files.write(jar, zip.toByteArray());
  }

  private static void u16(ByteArrayOutputStream out, int value) {
    out.write(value & 0xff);
    out.write((value >>> 8) & 0xff);
  }

  private static void u32(ByteArrayOutputStream out, long value) {
    for (int shift = 0; shift < 32; shift += 8) {
      out.write((int) (value >>> shift) & 0xff);
    }
  }

  private static void deleteTree(Path work) throws IOException {
    try (var walk = Files.walk(work)) {
      for (Path path : walk.sorted(Comparator.reverseOrder()).toList()) {
        Files.delete(path);
      }
    }
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    deepUnwindDirect(64, "deep-direct-64");
    deepUnwindCompiled(64, "deep-compiled-64");
    // Across-segment: more live refs than one INITIAL_STACK bank, so the
    // unwind must restore the saved segment via UnderflowFrame mid-loop.
    deepUnwindDirect(1250, "segment-direct");
    deepUnwindCompiled(1250, "segment-compiled");
    thunkUpdatePublishesRaise();
    allowUserFfiMatrix();
    uncaughtRaise();
    stmRetryPastCatch();
    unwindOverrideClassification();
    ephemeralLoaderCollectible();
    readJarExact();
    readJarRefusals();
    System.out.println("wave7unwindandjarreadperf-checks " + checks);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
