// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.Pipe;
import java.nio.channels.SelectionKey;
import java.nio.channels.Selector;
import java.nio.channels.spi.SelectorProvider;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;

/**
 * Focused proof for the production event-manager slice (Goal 0024 post-R4):
 * {@link StartupEvents#attach} wires real timers + NIO into the existing
 * {@link Scheduler#pollIngress} path, wakes parked fibers through the owned
 * {@link Scheduler#stepCapability} loop, settles under {@link
 * Scheduler#shutdown}, and leaves frozen root dispatch undisturbed.
 */
public final class StartupEventsCheck {
  private StartupEventsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Mirror emission: the resume point precedes any parking wait call. */
  private static Fiber parkable(Fiber f) {
    f.next = ContinueResume.frame();
    return f;
  }

  public static void main(String[] args) throws Exception {
    attachWiresServices();
    timerWakeThroughStep();
    nioWakeThroughStep();
    shutdownSettles();
    dispatchUndisturbed();
    constructorRollback();
    refusedParkWithoutResumePoint();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void attachWiresServices() throws Exception {
    Scheduler s = new Scheduler(1);
    StartupEvents.Handle h = StartupEvents.attach(s);
    check("events: attach returns a handle", h != null, "null handle");
    check("events: real timer service attached",
        h != null && h.timers() != null, "timers null");
    check("events: nio device attached", h != null && h.nio() != null, "nio null");
    int threw = 0;
    try {
      StartupEvents.attach(null);
    } catch (NullPointerException e) {
      threw++;
    }
    check("events: attach(null) refused", threw == 1, "threw=" + threw);
    s.shutdown();
  }

  private static void timerWakeThroughStep() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      StartupEvents.Handle h = StartupEvents.attach(s);
      Fiber f = parkable(s.newFiber(0));
      h.timers().arm(f, 15);
      check("events: timer parks the fiber off the run queue",
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      // Production ingress: stepCapability polls fireDue, drains the wake on
      // the owning carrier, and redispatches. Generous 5s cap for loaded hosts.
      long deadline = System.nanoTime() + 5_000_000_000L;
      while (f.state != FiberState.DONE && System.nanoTime() < deadline) {
        s.stepCapability(0);
        Thread.sleep(5);
      }
      check("events: real timer fires through step ingress",
          s.trace.contains("timer-fire"), "trace=" + s.trace);
      check("events: timer wake unparks and runs the fiber to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state + " blockedOn=" + f.blockedOn);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void nioWakeThroughStep() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      StartupEvents.Handle h = StartupEvents.attach(s);
      Fiber f = parkable(s.newFiber(0));
      h.nio().waitReadable(f);
      check("events: nio parks the fiber off the run queue",
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      h.nio().signal();
      // One owned step: pollIngress observes readiness, the drain applies the
      // wake, and the same step redispatches the fiber to DONE.
      s.stepCapability(0);
      check("events: nio readiness fires through step ingress",
          s.trace.contains("nio-ready"), "trace=" + s.trace);
      check("events: nio wake unparks and runs the fiber to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state + " blockedOn=" + f.blockedOn);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void shutdownSettles() throws Exception {
    Scheduler s = new Scheduler(1);
    StartupEvents.Handle h = StartupEvents.attach(s);
    Fiber f = parkable(s.newFiber(0));
    h.timers().arm(f, 3_600_000L);
    s.shutdown();
    check("events: shutdown settles the parked fiber",
        f.state == FiberState.DONE, "state=" + f.state);
    check("events: shutdown closes nio and records shutdown",
        s.trace.contains("nio-close") && s.trace.contains("shutdown"),
        "trace=" + s.trace);
  }

  /** Host entry: YIELD once, then DONE (mirrors StartupCheck.statusSeries). */
  static final class YieldOnce extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return calls == 1 ? Abi.YIELD : Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
    }
  }

  private static void dispatchUndisturbed() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      StartupEvents.attach(s);
      Info entry = Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
      Fiber root = s.newRoot(0, 100, 100, false, entry, false);
      boolean step1 = s.stepCapability(0);
      boolean step2 = s.stepCapability(0);
      boolean idleEnd = !s.stepCapability(0);
      boolean done = s.rootDispatchStatus(root) == Abi.DONE;
      check("events: attached scheduler still dispatches YIELD then DONE",
          step1 && step2 && idleEnd && done,
          "step1=" + step1 + " step2=" + step2 + " idle=" + idleEnd + " done=" + done);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
    check("events: cap0 carrier released after owned loop",
        s.caps.get(0).carrier == null, "carrier=" + s.caps.get(0).carrier);
  }

  /**
   * Construction-ownership probes (NioWait review): a failed constructor
   * returns no object, so every acquired channel must close failure-only
   * before publication, the primary failure (checked or unchecked) must
   * propagate by identity, and rollback-close failures must append as
   * suppressed without replacing the primary or skipping later closes.
   * Deterministic scripted channels through the {@code ChannelOpener} seam:
   * no FD budgeting, no provider override, no fork.
   */
  private static void constructorRollback() {
    List<String> events = new ArrayList<>();
    // S1: pipe acquisition fails (checked) after the selector is held.
    ScriptedSelector sel1 = new ScriptedSelector(events);
    IOException pipeBoom = new IOException("injected pipe failure");
    Throwable caught1 = constructFailure(() -> sel1, () -> {
      throw pipeBoom;
    });
    check("events: pipe failure preserves the primary", caught1 == pipeBoom, String.valueOf(caught1));
    check("events: pipe failure closes the held selector",
        events.equals(List.of("sel.close")), events.toString());
    // S1b: acquisition Error likewise.
    events.clear();
    ScriptedSelector sel1b = new ScriptedSelector(events);
    Error pipeError = new Error("injected pipe error");
    Throwable caught1b = constructFailure(() -> sel1b, () -> {
      throw pipeError;
    });
    check("events: pipe Error preserves the primary", caught1b == pipeError, String.valueOf(caught1b));
    check("events: pipe Error closes the held selector",
        events.equals(List.of("sel.close")), events.toString());
    // S2: configure failure closes sink, source, then selector, in order.
    events.clear();
    ScriptedSource src2 = new ScriptedSource(events, "source");
    ScriptedSink sink2 = new ScriptedSink(events, "sink");
    IOException confBoom = new IOException("injected configure failure");
    src2.configureFailure = confBoom;
    Throwable caught2 = constructFailure(() -> new ScriptedSelector(events),
        () -> new ScriptedPipe(src2, sink2));
    check("events: configure failure preserves the primary",
        caught2 == confBoom, String.valueOf(caught2));
    check("events: configure failure closes sink, source, selector in order",
        events.equals(List.of("source.configure", "sink.close", "source.close", "sel.close")),
        events.toString());
    // S3: rollback-close failures (unchecked) never replace the primary
    // and never skip later closes; all append as suppressed in order.
    events.clear();
    ScriptedSource src3 = new ScriptedSource(events, "source");
    ScriptedSink sink3 = new ScriptedSink(events, "sink");
    IOException confPrimary = new IOException("injected configure primary");
    RuntimeException sinkBoom = new RuntimeException("injected sink close failure");
    Error sourceBoom = new Error("injected source close failure");
    src3.configureFailure = confPrimary;
    sink3.closeFailure = sinkBoom;
    src3.closeFailure = sourceBoom;
    Throwable caught3 = constructFailure(() -> new ScriptedSelector(events),
        () -> new ScriptedPipe(src3, sink3));
    check("events: cleanup failures preserve the primary",
        caught3 == confPrimary, String.valueOf(caught3));
    check("events: cleanup failures append as suppressed in order",
        suppressedIs(caught3, sinkBoom, sourceBoom), suppressedToString(caught3));
    check("events: cleanup failures still close every channel",
        events.equals(List.of("source.configure", "sink.close", "source.close", "sel.close")),
        events.toString());
    // S4: a throwing selector close appends as suppressed, not primary.
    events.clear();
    ScriptedSelector sel4 = new ScriptedSelector(events);
    sel4.closeFailure = new IOException("injected selector close failure");
    IOException pipePrimary = new IOException("injected pipe primary");
    Throwable caught4 = constructFailure(() -> sel4, () -> {
      throw pipePrimary;
    });
    check("events: selector cleanup failure preserves the primary",
        caught4 == pipePrimary, String.valueOf(caught4));
    check("events: selector cleanup failure appends as suppressed",
        suppressedIs(caught4, sel4.closeFailure), suppressedToString(caught4));
    // S5: a rollback close rethrowing the primary instance itself must not
    // self-suppress (IllegalArgumentException) or skip later closes.
    events.clear();
    ScriptedSource src5 = new ScriptedSource(events, "source");
    ScriptedSink sink5 = new ScriptedSink(events, "sink");
    IOException selfPrimary = new IOException("injected self primary");
    src5.configureFailure = selfPrimary;
    sink5.closeFailure = selfPrimary;
    Throwable caught5 = constructFailure(() -> new ScriptedSelector(events),
        () -> new ScriptedPipe(src5, sink5));
    check("events: self-throwing cleanup preserves the primary",
        caught5 == selfPrimary, String.valueOf(caught5));
    check("events: self-throwing cleanup still closes every channel",
        events.equals(List.of("source.configure", "sink.close", "source.close", "sel.close")),
        events.toString());
    check("events: self-throwing cleanup adds no self-suppressed",
        caught5 != null && caught5.getSuppressed().length == 0, suppressedToString(caught5));
  }

  /**
   * INV-QUAL-007 triad for the RC-2 resume-point gate (regression: bare
   * {@code newFiber} parks threw {@code IllegalStateException} before the
   * parkable fix; positive: parkable fibers arm; negative: bare fibers
   * refuse with queues unchanged).
   */
  private static void refusedParkWithoutResumePoint() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      StartupEvents.Handle h = StartupEvents.attach(s);
      Fiber bare = s.newFiber(0);
      boolean refused = false;
      try {
        h.timers().arm(bare, 15);
      } catch (IllegalStateException expected) {
        refused = expected.getMessage() != null
            && expected.getMessage().contains("ResumePoint");
      }
      check("events-triad: regression bare park refused", refused, "armed without ResumePoint");
      check("events-triad: - bare fiber stays RUNNING",
          bare.state == FiberState.RUNNING, "state=" + bare.state);
      Fiber ok = parkable(s.newFiber(0));
      h.timers().arm(ok, 3_600_000L);
      check("events-triad: + parkable fiber parks BLOCKED",
          ok.state == FiberState.BLOCKED, "state=" + ok.state);
    } finally {
      s.shutdown();
    }
  }

  private static Throwable constructFailure(
      NioWait.ChannelOpener<Selector> selOpen, NioWait.ChannelOpener<Pipe> pipeOpen) {
    try {
      new NioWait(new ArrayList<>(), selOpen, pipeOpen);
      return null;
    } catch (Throwable t) {
      return t;
    }
  }

  private static boolean suppressedIs(Throwable caught, Throwable... want) {
    if (caught == null || caught.getSuppressed().length != want.length) {
      return false;
    }
    for (int i = 0; i < want.length; i++) {
      if (caught.getSuppressed()[i] != want[i]) {
        return false;
      }
    }
    return true;
  }

  private static String suppressedToString(Throwable caught) {
    if (caught == null) {
      return "no failure (constructed)";
    }
    return caught + " suppressed=" + java.util.Arrays.toString(caught.getSuppressed());
  }

  /** Throws the scripted failure, checked or unchecked, preserving identity. */
  static void throwScripted(Throwable t) throws IOException {
    if (t == null) {
      return;
    }
    if (t instanceof IOException e) {
      throw e;
    }
    if (t instanceof RuntimeException e) {
      throw e;
    }
    if (t instanceof Error e) {
      throw e;
    }
    throw new AssertionError(t);
  }

  /** Scripted Selector: records close attempts, optionally throws from close. */
  static final class ScriptedSelector extends Selector {
    final List<String> events;
    Throwable closeFailure;
    boolean closed;

    ScriptedSelector(List<String> events) {
      this.events = events;
    }

    @Override
    public boolean isOpen() {
      return !closed;
    }

    @Override
    public SelectorProvider provider() {
      return SelectorProvider.provider();
    }

    @Override
    public Set<SelectionKey> keys() {
      return Set.of();
    }

    @Override
    public Set<SelectionKey> selectedKeys() {
      return Set.of();
    }

    @Override
    public int selectNow() {
      return 0;
    }

    @Override
    public int select(long timeout) {
      return 0;
    }

    @Override
    public int select() {
      return 0;
    }

    @Override
    public Selector wakeup() {
      return this;
    }

    @Override
    public void close() throws IOException {
      events.add("sel.close");
      closed = true;
      throwScripted(closeFailure);
    }
  }

  /** Scripted Pipe: serves the scripted source/sink pair. */
  static final class ScriptedPipe extends Pipe {
    private final SourceChannel source;
    private final SinkChannel sink;

    ScriptedPipe(SourceChannel source, SinkChannel sink) {
      this.source = source;
      this.sink = sink;
    }

    @Override
    public SourceChannel source() {
      return source;
    }

    @Override
    public SinkChannel sink() {
      return sink;
    }
  }

  /** Scripted source channel: records configure/close, optionally throws either. */
  static final class ScriptedSource extends Pipe.SourceChannel {
    final List<String> events;
    final String tag;
    Throwable configureFailure;
    Throwable closeFailure;

    ScriptedSource(List<String> events, String tag) {
      super(SelectorProvider.provider());
      this.events = events;
      this.tag = tag;
    }

    @Override
    public int read(ByteBuffer dst) {
      return -1;
    }

    @Override
    public long read(ByteBuffer[] dsts) {
      return -1;
    }

    @Override
    public long read(ByteBuffer[] dsts, int offset, int length) {
      return -1;
    }

    @Override
    protected void implConfigureBlocking(boolean block) throws IOException {
      events.add(tag + ".configure");
      throwScripted(configureFailure);
    }

    @Override
    protected void implCloseSelectableChannel() throws IOException {
      events.add(tag + ".close");
      throwScripted(closeFailure);
    }
  }

  /** Scripted sink channel: records configure/close, optionally throws either. */
  static final class ScriptedSink extends Pipe.SinkChannel {
    final List<String> events;
    final String tag;
    Throwable configureFailure;
    Throwable closeFailure;

    ScriptedSink(List<String> events, String tag) {
      super(SelectorProvider.provider());
      this.events = events;
      this.tag = tag;
    }

    @Override
    public int write(ByteBuffer src) {
      return 0;
    }

    @Override
    public long write(ByteBuffer[] srcs) {
      return 0;
    }

    @Override
    public long write(ByteBuffer[] srcs, int offset, int length) {
      return 0;
    }

    @Override
    protected void implConfigureBlocking(boolean block) throws IOException {
      events.add(tag + ".configure");
      throwScripted(configureFailure);
    }

    @Override
    protected void implCloseSelectableChannel() throws IOException {
      events.add(tag + ".close");
      throwScripted(closeFailure);
    }
  }
}
