// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.Arrays;

/** Exact result lanes across real segment spills, including async reentry. */
public final class UnderflowResultCheck {
  private UnderflowResultCheck() {}
  private static int checks;
  private static int failures;

  public static void main(String[] args) throws ReflectiveOperationException {
    resultShapes();
    staleRegistersAndSlots();
    spillBoundary();
    lookupStructure();
    asyncReceiver(false);
    asyncReceiver(true);
    if (failures != 0) { throw new AssertionError(failures + " failed checks of " + checks); }
    System.out.println("UnderflowResultCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) { failures++; System.err.println("FAIL " + name); }
    else { System.out.println("PASS " + name); }
  }

  private static void reserve(Fiber f, int words, int refs) {
    if (!f.reserve(words, refs)) { throw new AssertionError("setup reserve " + f.faultMessage()); }
  }

  private static Fiber fiber(int refs) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 16384, true);
    f.pushInfo(Stop.frame(0, refs));
    return f;
  }

  /** Force a real reserve spill and remove only the newly pushed test frame. */
  private static void cross(Fiber f) {
    reserve(f, 0, 1);
    f.pushInfo(Pass.FRAME);
    f.popR();
    if (f.topInfo() != UnderflowFrame.frame()) { throw new AssertionError("no real spill"); }
    f.next = f.topInfo();
  }

  private static void fillTo(Fiber f, int refs) {
    while (f.stackDepthRefs() < refs) {
      reserve(f, 0, 1);
      f.pushInfo(Pass.FRAME);
    }
  }

  private static void resultShapes() {
    for (int refs : new int[] {0, 1, 3}) {
      for (int words : new int[] {0, 2}) {
        for (boolean spill : new boolean[] {false, true}) {
          Object[] expectedRefs = new Object[refs];
          for (int i = 0; i < refs; i++) { expectedRefs[i] = new Object(); }
          long[] expectedWords = Arrays.copyOf(new long[] {0x0123456789abcdefL, -37L}, words);
          Receiver receiver = new Receiver(expectedWords, expectedRefs);
          Fiber f = fiber(refs);
          if (spill) { fillTo(f, Abi.INITIAL_STACK - 1); }
          reserve(f, 0, 1);
          f.pushInfo(receiver.self);
          if (spill) { cross(f); }
          else { f.next = receiver.self; }
          System.arraycopy(expectedWords, 0, f.w, 0, words);
          System.arraycopy(expectedRefs, 0, f.r, 0, refs);
          int status = Dispatcher.run(f);
          String name = "results w=" + words + " r=" + refs + " spill=" + spill;
          check(name + " completes status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE);
          check(name + " delivered exactly once", receiver.calls == 1);
          check(name + " exact lane identity/bits", receiver.matched);
        }
      }
    }

    Object result = new Object();
    Receiver receiver = new Receiver(new long[0], new Object[] {result});
    Fiber multi = fiber(1);
    fillTo(multi, Abi.INITIAL_STACK - 1);
    reserve(multi, 0, 1); multi.pushInfo(receiver.self); cross(multi);
    fillTo(multi, 2 * Abi.INITIAL_STACK);
    cross(multi);
    multi.r[0] = result;
    int status = Dispatcher.run(multi);
    check("multiple underflow links deliver exact reference status=" + status,
        status == Abi.DONE && receiver.calls == 1 && receiver.matched);
  }

  private static Fiber boundary(int refs) {
    Fiber f = fiber(refs);
    fillTo(f, Abi.INITIAL_STACK - 1);
    reserve(f, 0, 1); f.pushInfo(Stop.frame(0, refs));
    cross(f);
    return f;
  }

  private static void staleRegistersAndSlots() throws ReflectiveOperationException {
    Fiber zero = boundary(0);
    zero.r[0] = new Object();
    check("zero-ref receiver rejects stale r0", zero.liveExtentViolation(zero.next) != null);
    Fiber one = boundary(1);
    one.r[0] = new Object(); one.r[1] = new Object();
    check("one-ref receiver rejects stale r1", one.liveExtentViolation(one.next) != null);
    one.r[1] = null;
    check("one-ref receiver permits exactly r0", one.liveExtentViolation(one.next) == null);

    Fiber current = boundary(1);
    Object[] currentRefs = (Object[]) get(current, "rs");
    currentRefs[2] = new Object();
    setInt(current, "rhw", 3);
    check("current stale stack slot still rejected", current.liveExtentViolation(current.next) != null);
    currentRefs[2] = null;
    check("cleared current slot passes", current.liveExtentViolation(current.next) == null);
    check("passing current scan lowers existing high water", (int) get(current, "rhw") == 2);

    Fiber saved = boundary(1);
    Fiber.SavedSegment prior = (Fiber.SavedSegment) ((Object[]) get(saved, "rs"))[0];
    // The full saved segment has no spare cell. Plant a stale slot by lowering
    // its saved logical pointer while retaining the real allocated storage.
    Fiber.SavedSegment planted = new Fiber.SavedSegment(prior.ws, prior.rs,
        prior.wsp, prior.rsp - 1, prior.rhw);
    ((Object[]) get(saved, "rs"))[0] = planted;
    saved.r[0] = new Object();
    int status = Dispatcher.run(saved);
    check("saved stale slot rejected after restoration status=" + status + " fault=" + saved.faultMessage(),
        status == Abi.FAULT && saved.faultMessage().contains("reference stack slot"));
  }

  private static void spillBoundary() {
    for (int before : new int[] {Abi.INITIAL_STACK - 1, Abi.INITIAL_STACK, Abi.INITIAL_STACK + 1}) {
      Fiber f = fiber(0);
      fillTo(f, before);
      check("real reserve boundary depth=" + before, f.stackDepthRefs() >= before);
      check("boundary " + before + " has expected underflow",
          f.stackSummary().contains("<underflow>") == (before > Abi.INITIAL_STACK));
    }
  }

  private static void lookupStructure() throws ReflectiveOperationException {
    Method lookup;
    try { lookup = Fiber.class.getDeclaredMethod("effectiveReceiverInfo", Info.class); }
    catch (NoSuchMethodException e) {
      check("private effective receiver lookup exists", false); return;
    }
    lookup.setAccessible(true);
    Fiber f = boundary(1);
    Object[] current = (Object[]) get(f, "rs");
    Fiber.SavedSegment saved = (Fiber.SavedSegment) current[0];
    Info target = (Info) saved.rs[saved.rsp - 1];
    Object[] currentCopy = current.clone(); Object[] savedCopy = saved.rs.clone();
    Object wordStorage = get(f, "ws");
    Object[] refsCopy = f.r.clone(); long[] wordsCopy = f.w.clone();
    int depthR = f.stackDepthRefs(); int depthW = f.stackDepthWords();
    int rsp = (int) get(f, "rsp"); int wsp = (int) get(f, "wsp"); int rhw = (int) get(f, "rhw");
    check("ordinary Info lookup preserves identity", lookup.invoke(f, target) == target);
    check("canonical underflow resolves exact saved Info", lookup.invoke(f, UnderflowFrame.frame()) == target);
    Info lookalike = Info.block(UnderflowFrame.frame().code, 0, Abi.RETURN_POINT, "lookalike", 0, 0, 0, 1);
    check("noncanonical descriptor identity unchanged", lookup.invoke(f, lookalike) == lookalike);
    check("lookup does not mutate runtime storage or pointers", Arrays.equals(currentCopy, current)
        && Arrays.equals(savedCopy, saved.rs) && Arrays.equals(refsCopy, f.r) && Arrays.equals(wordsCopy, f.w)
        && get(f, "rs") == current && get(f, "ws") == wordStorage
        && depthR == f.stackDepthRefs() && depthW == f.stackDepthWords()
        && rsp == (int) get(f, "rsp") && wsp == (int) get(f, "wsp") && rhw == (int) get(f, "rhw"));
    check("underflow descriptor remains canonical", f.next == UnderflowFrame.frame() && f.topInfo() == UnderflowFrame.frame());
    Object old = current[0]; current[0] = new Object();
    check("malformed link refused", refuses(lookup, f)); current[0] = old;
    current[0] = new Fiber.SavedSegment(new long[0],
        new Object[] {saved, UnderflowFrame.frame()}, 0, 2, 2);
    check("valid empty segment chain reaches original receiver", lookup.invoke(f, UnderflowFrame.frame()) == target);
    current[0] = old;
    current[0] = new Fiber.SavedSegment(saved.ws, saved.rs, saved.wsp, saved.rs.length + 1, saved.rhw);
    check("out-of-bounds saved pointer refused", refuses(lookup, f)); current[0] = old;
    Object oldTop = saved.rs[saved.rsp - 1]; saved.rs[saved.rsp - 1] = new Object();
    check("malformed saved top refused", refuses(lookup, f)); saved.rs[saved.rsp - 1] = oldTop;
    Object[] cycleRefs = new Object[2];
    Fiber.SavedSegment cycle = new Fiber.SavedSegment(new long[0], cycleRefs, 0, 2, 2);
    cycleRefs[0] = cycle; cycleRefs[1] = UnderflowFrame.frame(); current[0] = cycle;
    check("cyclic link chain refused", refuses(lookup, f)); current[0] = old;
  }

  private static boolean refuses(Method lookup, Fiber f) throws ReflectiveOperationException {
    try { lookup.invoke(f, UnderflowFrame.frame()); return false; }
    catch (InvocationTargetException e) { return e.getCause() instanceof IllegalStateException; }
  }

  private static void asyncReceiver(boolean updateIsReceiver) throws ReflectiveOperationException {
    Object result = new Object(); Object exception = new Object();
    Receiver receiver = new Receiver(new long[0], new Object[] {result});
    Body body = new Body(updateIsReceiver, receiver, result, exception);
    Thunk updatee = new Thunk(Info.thunk(body, 0, "async-spill-updatee"));
    Fiber f = fiber(1); Handler handler = new Handler(exception);
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) { throw new AssertionError("catch reserve"); }
    f.asyncHarness = new AsyncHarness();
    f.next = new Force(updatee).self;
    Info expectedNext = updateIsReceiver ? ThunkUpdate.frame() : receiver.self;
    String name = updateIsReceiver ? "async UPDATE receiver" : "async ordinary receiver";
    int status = Dispatcher.run(f);
    check(name + " snapshot records effective receiver", body.savedNext == expectedNext);
    check(name + " unwinds to handler", status == Abi.DONE && handler.calls == 1);
    check(name + " publishes ApStack after one body entry", updatee.payload() instanceof ApStack && body.calls == 1);
    if (!(updatee.payload() instanceof ApStack)) { return; }
    Fiber restored = fiber(1);
    int restoredStatus = Abi.FAULT;
    String failure = null;
    try {
      restored.next = new Force(updatee).self;
      restoredStatus = Dispatcher.run(restored);
    } catch (RuntimeException e) { failure = e.toString(); }
    check(name + " reentry completes status=" + restoredStatus + " fault=" + restored.faultMessage() + " exception=" + failure,
        restoredStatus == Abi.DONE && failure == null && restored.r[0] == result);
    check(name + " no body replay", body.calls == 1);
    if (!updateIsReceiver) { check(name + " continuation runs exactly once", receiver.calls == 1 && receiver.matched); }
    check(name + " publishes completed updatee result", updatee.payload() == result);
    Fiber shared = fiber(1); shared.next = new Force(updatee).self;
    check(name + " second force shares identity without replay", Dispatcher.run(shared) == Abi.DONE
        && shared.r[0] == result && updatee.payload() == result && body.calls == 1);
  }

  private static Object get(Fiber f, String name) throws ReflectiveOperationException {
    Field field = Fiber.class.getDeclaredField(name); field.setAccessible(true); return field.get(f);
  }
  private static void setInt(Fiber f, String name, int value) throws ReflectiveOperationException {
    Field field = Fiber.class.getDeclaredField(name); field.setAccessible(true); field.setInt(f, value);
  }

  private static final class Receiver extends Code {
    final long[] words; final Object[] refs; int calls; boolean matched;
    final Info self;
    Receiver(long[] words, Object[] refs) {
      this.words = words; this.refs = refs;
      self = Info.block(this, 0, Abi.RETURN_POINT, "result-receiver", words.length, refs.length, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      calls++; matched = Arrays.equals(words, Arrays.copyOf(f.w, words.length))
          && Arrays.equals(refs, Arrays.copyOf(f.r, refs.length));
      f.popR(); return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class Pass extends Code {
    private static final Pass CODE = new Pass();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "test-pass", 0, 3, 0, 0);
    @Override public int run(int label, Fiber f) { f.popR(); return Abi.RETURN; }
    @Override public Info info(int label) { return FRAME; }
  }
  private static final class Body extends Code {
    final boolean updateIsReceiver;
    final Receiver receiver;
    final Object result;
    final Object exception;
    int calls;
    Object savedNext;
    Body(boolean updateIsReceiver, Receiver receiver, Object result, Object exception) {
      this.updateIsReceiver = updateIsReceiver; this.receiver = receiver;
      this.result = result; this.exception = exception;
    }
    @Override public int run(int label, Fiber f) {
      calls++;
      if (updateIsReceiver) {
        reserve(f, 0, Abi.INITIAL_STACK - 2);
      } else {
        fillTo(f, Abi.INITIAL_STACK - 1); reserve(f, 0, 1); f.pushInfo(receiver.self);
        cross(f);
      }
      check("async body reaches real underflow boundary", f.topInfo() == UnderflowFrame.frame());
      f.r[0] = result; f.next = UnderflowFrame.frame();
      savedNext = f.resumeSnap().refs[Abi.REGISTER_CAPACITY];
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, exception), "underflow-result");
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return null; }
  }
  private static final class Force extends Code {
    final Thunk thunk;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "force-updatee", 0, 0, 0, 0);
    Force(Thunk thunk) { this.thunk = thunk; }
    @Override public int run(int label, Fiber f) { f.r[0] = thunk; return Abi.ENTER; }
    @Override public Info info(int label) { return self; }
  }
  private static final class Handler extends Code {
    final Object exception; int calls;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "async-handler", 0, 1, 0, 0);
    Handler(Object exception) { this.exception = exception; }
    @Override public int run(int label, Fiber f) {
      calls++; check("async handler receives original payload", f.r[0] == exception); return Abi.DONE;
    }
    @Override public Info info(int label) { return self; }
  }
}
