// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.adjustor;
import static ghcjvm.rts.AdjWake129Support.freeQuietly;
import static ghcjvm.rts.AdjWake129Support.parkable;
import static ghcjvm.rts.AdjWake129Support.pump;
import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.summary;

import ghcjvm.rts.AdjWake129Codes.RaiseFail;
import ghcjvm.rts.AdjWake129Support.Case;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.Map;

/**
 * Scheduled Haskell rendering triad (annot280): an uncaught user
 * exception wrapped in {@code SomeException} is rendered by the linked
 * {@code displayExceptionWithInfo} (here a fake arity-1 renderer
 * {@link Code}), entered as a saturated Pap under the terminal
 * handler, and its forced {@code String} is published verbatim once
 * under the existing report prefix at exit 1. Pre-fix the outer
 * {@code SomeException} was unwrapped away and only the inner type
 * line/message rendered, dropping any Haskell exception context.
 *
 * <p>Regression: rendered text (not the bare inner message) appears
 * exactly once and the renderer saw the outer {@code SomeException}
 * itself. Positive: a lazy rendered spine is forced cell-by-cell;
 * {@code ExitCode} keeps precedence and the renderer is never
 * entered. Negative: missing linker, missing renderer, a raising
 * renderer, and a cyclic rendered string all fail closed to the
 * pre-existing report at exit 1, bounded (renderer entered at most
 * once), never hanging or looping.
 */
public final class AdjRender280Test {
  private static final Info SOME_INFO =
      Info.constructor(
          "GHC.Internal.Exception.Type.SomeException",
          2,
          new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"r", "r"});
  private static final Info ERRORCALL_INFO =
      Info.constructor(
          "GHC.Internal.Exception.ErrorCall", 1, new byte[] {Abi.REP_REF}, new String[] {"r"});
  private static final Info CONS_INFO =
      Info.constructor(
          "GHC.Internal.Types.:", 1, new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"r", "r"});
  private static final Info NIL_INFO =
      Info.constructor("GHC.Internal.Types.[]", 2, new byte[0]);
  private static final Info CHAR_INFO =
      Info.constructor(
          "GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});

  private AdjRender280Test() {}

  /** Fake {@code displayExceptionWithInfo}: arity 1, lifted to lifted. */
  static final class FakeRenderer extends Code {
    private final Info self =
        Info.block(this, 0, Abi.FUNCTION, "adjrender280-renderer", 0, 1, 0, 0);
    volatile Object result;
    volatile Object raisePayload;
    volatile int calls;
    volatile Object seenArg;
    volatile Object slotProbe;
    volatile boolean sawOuterSlot;
    volatile boolean sawProbeSlot;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      seenArg = f.r[0];
      sawOuterSlot = inRefSlots(f, seenArg);
      sawProbeSlot = slotProbe != null && inRefSlots(f, slotProbe);
      if (raisePayload != null) {
        f.raised = new HsException(HsException.USER, raisePayload);
        return Abi.RAISE;
      }
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Identity scan of the live ref-stack slots below the top frame. */
  private static boolean inRefSlots(Fiber f, Object target) {
    if (target == null || f == null || f.rs == null) {
      return false;
    }
    for (int i = 0; i < f.rsp && i < f.rs.length; i++) {
      if (f.rs[i] == target) {
        return true;
      }
    }
    return false;
  }

  /**
   * ENTER-window probe: records whether {@code target} is present as
   * a direct ref-stack slot (the rooted-frame invariant — a Java
   * field alone does not count), then returns {@code holder[0]} or
   * raises {@code raisePayload} when set.
   */
  static final class ProbeThunk extends Code {
    private final Info self;
    private final Object[] holder;
    volatile Object target;
    volatile Object unrelated;
    volatile Object raisePayload;
    volatile boolean sawTarget;
    volatile boolean sawUnrelated;

    ProbeThunk(String name, Object[] holder) {
      this.holder = holder;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      sawTarget = inRefSlots(f, target);
      sawUnrelated = inRefSlots(f, unrelated);
      if (raisePayload != null) {
        f.raised = new HsException(HsException.USER, raisePayload);
        return Abi.RAISE;
      }
      f.r[0] = holder[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body returning one fixed WHNF value. */
  static final class ValueThunk extends Code {
    private final Info self;
    private final Object[] holder;

    ValueThunk(String name, Object[] holder) {
      this.holder = holder;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = holder[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  public static void main(String[] args) {
    String[] names = {
      "regression.rendered-verbatim-once",
      "positive.lazy-rendered-string-forced",
      "positive.exitcode-precedence-renderer-not-entered",
      "negative.missing-linker-fallback",
      "negative.missing-renderer-fallback",
      "negative.renderer-raises-bounded-fallback",
      "regression.ioerror-during-report",
      "negative.cyclic-rendered-string-bounded",
      "regression.rooted-slots-at-renderer-enter",
      "positive.pendingfailure-rooted-without-outer",
      "negative.raise-supersedes-retained-outer",
    };
    Case[] bodies = {
      AdjRender280Test::renderedVerbatimOnce,
      AdjRender280Test::lazyRenderedString,
      AdjRender280Test::exitCodePrecedence,
      AdjRender280Test::missingLinkerFallback,
      AdjRender280Test::missingRendererFallback,
      AdjRender280Test::rendererRaisesBounded,
      AdjRender280Test::ioErrorDuringReport,
      AdjRender280Test::cyclicRenderedStringBounded,
      AdjRender280Test::rootedSlotsAtRendererEnter,
      AdjRender280Test::pendingFailureRootedWithoutOuter,
      AdjRender280Test::raiseSupersedesRetainedOuter,
    };
    int passed = 0;
    int failed = 0;
    for (int i = 0; i < names.length; i++) {
      if (runOne(names[i], bodies[i])) {
        passed++;
      } else {
        failed++;
      }
    }
    summary("adjrender280", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static Con some(Object payload) {
    return new Con.R2(SOME_INFO, new Object(), payload);
  }

  private static Con errorCall(String bareMessage) {
    return new Con.R1(ERRORCALL_INFO, hsString(bareMessage));
  }

  private static Object hsString(String s) {
    Object tail = new Con.C0(NIL_INFO);
    for (int i = s.length() - 1; i >= 0; i--) {
      tail = new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, s.charAt(i)), tail);
    }
    return tail;
  }

  private static Object cons(char c, Object tail) {
    return new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, c), tail);
  }

  private static Linker emptyLinker() {
    try {
      return new Linker(Map.of());
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
  }

  /**
   * Point a fresh empty {@link Linker} at the fake renderer through
   * the true integrated field: {@code exceptionRendererInfo}, the
   * exact {@code Info} field {@code Linker.exceptionRenderer()}
   * returns first when non-null. No search over candidate seams.
   */
  private static void installRenderer(Linker linker, Info fake) {
    try {
      Field fld = Linker.class.getDeclaredField("exceptionRendererInfo");
      fld.setAccessible(true);
      fld.set(linker, fake);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("no exceptionRendererInfo field on Linker", e);
    }
    req(linker.exceptionRenderer() == fake, "exceptionRendererInfo not honoured");
  }

  private enum LinkMode {
    NO_LINKER,
    EMPTY_LINKER,
    FAKE_LINKER
  }

  /** Raise {@code payload} through a real adjustor; return captured stderr. */
  private static String raised(Object payload, LinkMode mode, FakeRenderer fake, int expectExit)
      throws Exception {
    Scheduler sch = new Scheduler(1);
    sch.programName = "ghc-jvm";
    try {
      if (mode != LinkMode.NO_LINKER) {
        Linker linker = emptyLinker();
        if (mode == LinkMode.FAKE_LINKER) {
          installRenderer(linker, fake.info(0));
        }
        sch.attachProgram(linker);
      }
      RaiseFail code = new RaiseFail();
      code.payload = payload;
      Addr stub = adjustor(code);
      PrintStream oldErr = System.err;
      ByteArrayOutputStream captured = new ByteArrayOutputStream();
      try {
        Fiber f = parkable(sch);
        req(
            MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK,
            "not blocked");
        System.setErr(new PrintStream(captured, true, StandardCharsets.UTF_8));
        try {
          pump(sch, 10000L, () -> sch.exitRequest != null);
        } finally {
          System.setErr(oldErr);
        }
        req(sch.exitRequest != null, "never published exit request");
        req(
            sch.exitRequest.value() == expectExit
                && sch.exitRequest.kind() == RuntimeExitControl.Kind.EXIT,
            "exit=" + sch.exitRequest);
        return captured.toString(StandardCharsets.UTF_8);
      } finally {
        sch.exitRequest = null;
        freeQuietly(stub);
      }
    } finally {
      sch.shutdown();
    }
  }

  private static int occurrences(String haystack, String needle) {
    int count = 0;
    for (int i = haystack.indexOf(needle); i >= 0; i = haystack.indexOf(needle, i + 1)) {
      count++;
    }
    return count;
  }

  private static void renderedVerbatimOnce() throws Exception {
    req(
        TopHandler.reportRendered(null, "a\nb").equals("ghc-jvm: Uncaught exception a\nb\n"),
        "reportRendered default prog");
    req(
        TopHandler.reportRendered("prog", "").equals("prog: Uncaught exception \n"),
        "reportRendered empty text");
    FakeRenderer renderer = new FakeRenderer();
    renderer.result = hsString("rendered-type:\n\nrendered-msg\nctx-line");
    Con outer = some(errorCall("bare-msg"));
    String err = raised(outer, LinkMode.FAKE_LINKER, renderer, 1);
    req(renderer.calls == 1, "renderer calls=" + renderer.calls);
    req(renderer.seenArg == outer, "renderer did not receive the outer SomeException");
    req(occurrences(err, "Uncaught exception ") == 1, "prefix count in: " + err);
    req(
        err.contains(": Uncaught exception rendered-type:\n\nrendered-msg\nctx-line\n"),
        "rendered text not verbatim: " + err);
    req(!err.contains("bare-msg"), "Java fallback leaked bare message: " + err);
  }

  private static void lazyRenderedString() throws Exception {
    FakeRenderer renderer = new FakeRenderer();
    Object[] tailHolder = {cons('B', new Con.C0(NIL_INFO))};
    Thunk tail = new Thunk(new ValueThunk("adjrender280-tail", tailHolder).info(0));
    renderer.result = cons('A', tail);
    String err = raised(some(errorCall("bare2")), LinkMode.FAKE_LINKER, renderer, 1);
    req(renderer.calls == 1, "renderer calls=" + renderer.calls);
    req(occurrences(err, "Uncaught exception ") == 1, "prefix count in: " + err);
    req(err.contains(": Uncaught exception AB\n"), "lazy rendered text wrong: " + err);
  }

  private static void exitCodePrecedence() throws Exception {
    FakeRenderer renderer = new FakeRenderer();
    renderer.result = hsString("SHOULD-NOT-RENDER");
    Object failure =
        new Con.R1(
            AdjWake129Codes.FAIL_INFO, new Con.W1(AdjWake129Codes.WORD_INFO, 9L));
    String err = raised(some(failure), LinkMode.FAKE_LINKER, renderer, 9);
    req(renderer.calls == 0, "renderer entered for ExitFailure, calls=" + renderer.calls);
    req(!err.contains("SHOULD-NOT-RENDER"), "renderer text leaked: " + err);
    req(!err.contains("Uncaught exception"), "exit code must stay silent: " + err);
  }

  private static void missingLinkerFallback() throws Exception {
    String err = raised(some(errorCall("bare-msg4")), LinkMode.NO_LINKER, null, 1);
    req(occurrences(err, "Uncaught exception ") == 1, "prefix count in: " + err);
    req(err.contains("GHC.Internal.Exception.ErrorCall"), "type line lost: " + err);
    req(err.contains("bare-msg4"), "bare message lost: " + err);
  }

  private static void missingRendererFallback() throws Exception {
    String err = raised(some(errorCall("bare-msg5")), LinkMode.EMPTY_LINKER, null, 1);
    req(occurrences(err, "Uncaught exception ") == 1, "prefix count in: " + err);
    req(err.contains("GHC.Internal.Exception.ErrorCall"), "type line lost: " + err);
    req(err.contains("bare-msg5"), "bare message lost: " + err);
  }

  private static void rendererRaisesBounded() throws Exception {
    FakeRenderer renderer = new FakeRenderer();
    renderer.raisePayload = some(errorCall("renderer-boom"));
    String err =
        raised(some(errorCall("bare6")), LinkMode.FAKE_LINKER, renderer, 1);
    req(renderer.calls == 1, "renderer re-entered after raising, calls=" + renderer.calls);
    req(occurrences(err, "Uncaught exception ") == 1, "prefix count in: " + err);
    req(err.contains("renderer-boom"), "raising payload not published: " + err);
  }

  private static Con ioError(String name) {
    byte[] refs = new byte[6];
    java.util.Arrays.fill(refs, Abi.REP_REF);
    Info info = Info.constructor(name, 1, refs, new String[] {"r", "r", "r", "r", "r", "r"});
    return new Con.R6(info, "handle", "type", "location", "message", "errno", "file");
  }

  private static void ioErrorDuringReport() throws Exception {
    String name = "GHC.Internal.IO.Exception.IOError";
    FakeRenderer renderer = new FakeRenderer();
    renderer.raisePayload = some(ioError(name));
    String err = raised(some(errorCall("first")), LinkMode.FAKE_LINKER, renderer, 1);
    req(err.equals("ghc-jvm: encountered an exception while trying to report an exception.\n"
        + "One possible reason for this is that we failed while trying to encode an error "
        + "message. Check that your locale is configured properly.\n"), "secondary IOException: " + err);
    req(renderer.calls == 1, "secondary IOException re-entered the renderer");

    FakeRenderer direct = new FakeRenderer();
    direct.result = hsString("ordinary IOException");
    err = raised(some(ioError(name)), LinkMode.FAKE_LINKER, direct, 1);
    req(err.equals("ghc-jvm: Uncaught exception ordinary IOException\n"), "primary: " + err);

    FakeRenderer other = new FakeRenderer();
    other.raisePayload = some(ioError("Other." + name));
    err = raised(some(errorCall("first")), LinkMode.FAKE_LINKER, other, 1);
    req(err.startsWith("ghc-jvm: Uncaught exception "), "unrelated IOError: " + err);
  }

  private static void cyclicRenderedStringBounded() throws Exception {
    FakeRenderer renderer = new FakeRenderer();
    Object[] holder = new Object[1];
    Thunk again = new Thunk(new ValueThunk("adjrender280-cycle", holder).info(0));
    Object cyclic = cons('x', again);
    holder[0] = cyclic;
    renderer.result = cyclic;
    String err =
        raised(some(errorCall("bare7")), LinkMode.FAKE_LINKER, renderer, 1);
    req(renderer.calls == 1, "renderer calls=" + renderer.calls);
    req(occurrences(err, "Uncaught exception ") == 1, "prefix count in: " + err);
    req(err.contains("bare7"), "cyclic render did not fail closed: " + err);
    req(err.length() < 10000, "cyclic render unbounded, stderr=" + err.length());
  }

  /**
   * Regression: at the saturated renderer ENTER both the original
   * outer {@code SomeException} and the settled fallback payload
   * are direct ref-stack slots below {@code messageReturn}.
   * Pre-fix only {@code pendingMessageCon} (= outer) was slotted;
   * the fallback rode solely in a Java field across the window.
   */
  private static void rootedSlotsAtRendererEnter() throws Exception {
    FakeRenderer renderer = new FakeRenderer();
    renderer.result = hsString("rendered-rooted");
    Con inner = errorCall("bare-rooted");
    Con outer = some(inner);
    renderer.slotProbe = inner;
    String err = raised(outer, LinkMode.FAKE_LINKER, renderer, 1);
    req(renderer.calls == 1, "renderer calls=" + renderer.calls);
    req(renderer.sawOuterSlot, "outer SomeException not in a ref slot at renderer ENTER");
    req(renderer.sawProbeSlot, "settled fallback not in a ref slot at renderer ENTER");
    req(err.contains(": Uncaught exception rendered-rooted\n"), "render lost: " + err);
  }

  /**
   * Positive: a bare {@code ExitFailure} (no outer {@code
   * SomeException}) with a lazy field is rooted in a ref slot
   * during the field ENTER; the forced code publishes silently.
   * Pre-fix the plain zero-slot self frame carried it only in a
   * Java field. An unrelated sentinel must never appear slotted.
   */
  private static void pendingFailureRootedWithoutOuter() throws Exception {
    FakeRenderer renderer = new FakeRenderer();
    renderer.result = hsString("SHOULD-NOT-RENDER");
    ProbeThunk probe =
        new ProbeThunk(
            "adjrender280-failure-field",
            new Object[] {new Con.W1(AdjWake129Codes.WORD_INFO, 7L)});
    Thunk field = new Thunk(probe.info(0));
    Con failure = new Con.R1(AdjWake129Codes.FAIL_INFO, field);
    probe.target = failure;
    probe.unrelated = new Object();
    String err = raised(failure, LinkMode.FAKE_LINKER, renderer, 7);
    req(probe.sawTarget, "ExitFailure con not in a ref slot during lazy field ENTER");
    req(!probe.sawUnrelated, "unrelated sentinel spuriously slotted");
    req(renderer.calls == 0, "renderer entered for ExitFailure, calls=" + renderer.calls);
    req(!err.contains("Uncaught exception"), "exit code must stay silent: " + err);
  }

  /**
   * Negative: a raise out of a post-capture settling ENTER
   * supersedes the retained outer — the fresh {@code ExitFailure}
   * payload publishes silently at 9 and the stale outer is never
   * rendered. All mirrors are cleared on supersession.
   */
  private static void raiseSupersedesRetainedOuter() throws Exception {
    FakeRenderer renderer = new FakeRenderer();
    renderer.result = hsString("STALE-SHOULD-NOT-RENDER");
    ProbeThunk probe = new ProbeThunk("adjrender280-supersede", new Object[] {null});
    probe.raisePayload =
        some(new Con.R1(AdjWake129Codes.FAIL_INFO, new Con.W1(AdjWake129Codes.WORD_INFO, 9L)));
    Thunk inner = new Thunk(probe.info(0));
    Con payload = new Con.R2(SOME_INFO, new Object(), inner);
    probe.target = payload;
    String err = raised(payload, LinkMode.FAKE_LINKER, renderer, 9);
    req(probe.sawTarget, "outer not in a ref slot during post-capture ENTER");
    req(renderer.calls == 0, "stale outer rendered after supersession, calls=" + renderer.calls);
    req(!err.contains("Uncaught exception"), "superseding ExitFailure must stay silent: " + err);
    req(!err.contains("STALE"), "stale render leaked: " + err);
  }
}
