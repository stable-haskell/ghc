// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.LibdwDisabled;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Weak;
import ghcjvm.rts.WeakResume;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Weak-family emit/run probe (Goal 0024): compiles JSTG docs through the
 * live admission/Codegen/Linker path, runs the linked entries below and at
 * the registry trigger, and asserts exact dispatch behavior. Driven by
 * {@code tests/primops/test_weak_emitrun.py}, one JVM per mode (fresh weak
 * registry each launch).
 *
 * <p>Modes ({@code argv = docsDir mode}):
 * <ul>
 *   <li>{@code func}: the ten SG3-7 coverage docs plus boxed-lane variants:
 *       tail deliveries, non-tail return frames, plus two RTS-refusal
 *       propagations (non-Weak deRef, non-heap mkNo key).
 *   <li>{@code resume-mk-t}, {@code resume-mk-nt}, {@code resume-mkno-t},
 *       {@code resume-mkno-nt}: 256 creations return, the 257th bounces with
 *       {@link Abi#YIELD}; the published wrapper resumes through
 *       {@link WeakResume#CREATE} to {@code DONE} with no replay (257
 *       distinct live wrappers).
 *   <li>{@code resume-addc-t}, {@code resume-addc-nt}: registry pre-filled
 *       to 257 (attach creates nothing), one emitted attach bounces and
 *       resumes through {@link WeakResume#ATTACH} to {@code DONE} with the
 *       flag intact. Pass service stays explicitly outstanding in every
 *       resume test: nothing here claims the pending pass ran.
 *   <li>{@code refuse}: malformed-rep docs link-refuse with the BoxedRep
 *       narrowing message.
 * </ul>
 *
 * <p>Output is {@code ok <tag>} lines plus a final
 * {@code weak-emitrun-cases N} line; any {@code FAIL} line exits nonzero.
 */
public final class WeakEmitRun {
  private WeakEmitRun() {}

  private static int failures;

  private static void ok(String tag) {
    System.out.println("ok " + tag);
  }

  private static void fail(String tag, String why) {
    failures++;
    System.out.println("FAIL " + tag + ": " + why);
  }

  /** Never-entered finalizer body (reported, never applied, by construction). */
  private static final class NeverEnter extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("WeakEmitRun action entered");
    }

    @Override
    public Info info(int label) {
      return ACT_FUN;
    }
  }

  private static final NeverEnter NEVER = new NeverEnter();
  private static final Info ACT_FUN = Info.blockWithFormal(
      NEVER, 0, Abi.FUNCTION, "weak-act", 0, 0, 1, 0, 0);
  private static final Info BOX_INFO = Info.constructor("WeakEmitRun.Box", 1, new byte[0]);

  private static Con box() {
    return Con.make(BOX_INFO, new long[0], new Object[0]);
  }

  private static Pap action() {
    return Pap.ofFunction(ACT_FUN);
  }

  /** Compile one doc and link its {@code entry}; throws on any refusal. */
  private static Info compileLink(Path docsDir, String module, int arity,
      List<String> argReps, List<String> resReps) throws Exception {
    Map<String, byte[]> entries = Main.compile(List.of(docsDir.resolve(module + ".jstg.json")));
    Path jar = Files.createTempFile("weak-emitrun-", ".jar");
    try {
      Main.writeJar(jar, entries);
      Map<String, byte[]> jarFiles = new HashMap<>();
      try (JarFile jf = new JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (!e.isDirectory()) {
            jarFiles.put(e.getName(), jf.getInputStream(e).readAllBytes());
          }
        }
      }
      return new Linker(jarFiles).link(module, "entry", arity, argReps, resReps);
    } finally {
      Files.deleteIfExists(jar);
    }
  }

  /** Fresh fiber parked on a result-shaped Stop frame, ready for presets. */
  private static Fiber freshRun(Info entry, int stopW, int stopR) {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.reserve(0, 1);
    f.pushInfo(Stop.frame(stopW, stopR));
    f.next = entry;
    return f;
  }

  /** Scratch fiber for probe-side RTS setup calls (never runs dispatch). */
  private static Fiber scratch() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  // ------------------------------------------------------------------ func

  private static void func(Path docsDir) throws Exception {
    Fiber setup = scratch();
    Con key = box();
    Con val = box();
    Pap act = action();
    // Preset weaks (registry +3, far below the trigger).
    if (Weak.mkNoFinalizer(setup, box(), val) != Abi.RETURN) {
      fail("func-setup", "mkNoFinalizer setup did not return");
      return;
    }
    Object wLive = setup.r[0];
    if (Weak.mk(setup, box(), box(), act) != Abi.RETURN) {
      fail("func-setup", "mk setup did not return");
      return;
    }
    Object wAct = setup.r[0];
    if (Weak.mkNoFinalizer(setup, box(), box()) != Abi.RETURN) {
      fail("func-setup", "addC setup did not return");
      return;
    }
    Object wAdd = setup.r[0];

    // mkWeak# tail: wrapper delivered.
    Info mkT = compileLink(docsDir, "S2bWeakMkT", 3,
        List.of("lifted", "lifted", "lifted"), List.of("unlifted"));
    Fiber f = freshRun(mkT, 0, 1);
    f.r[0] = key;
    f.r[1] = val;
    f.r[2] = act;
    int st = Dispatcher.run(f);
    if (st != Abi.DONE || !(f.r[0] instanceof Weak)) {
      fail("func-mk-t", "status " + st + " r0=" + f.r[0]);
    } else {
      ok("func-mk-t");
    }

    // mkWeak# non-tail: return frame runs the continuation.
    Info mkN = compileLink(docsDir, "S2bWeakMkNT", 4,
        List.of("int", "lifted", "lifted", "lifted"), List.of("int"));
    f = freshRun(mkN, 1, 0);
    f.w[0] = 5;
    f.r[0] = box();
    f.r[1] = box();
    f.r[2] = action();
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 105) {
      fail("func-mk-nt", "status " + st + " w0=" + (st == Abi.DONE ? f.w[0] : -1));
    } else {
      ok("func-mk-nt");
    }

    // mkWeakNoFinalizer# tail and non-tail.
    Info mkNoT = compileLink(docsDir, "S2bWeakMkNoT", 2,
        List.of("lifted", "lifted"), List.of("unlifted"));
    f = freshRun(mkNoT, 0, 1);
    f.r[0] = box();
    f.r[1] = box();
    st = Dispatcher.run(f);
    if (st != Abi.DONE || !(f.r[0] instanceof Weak)) {
      fail("func-mkno-t", "status " + st + " r0=" + f.r[0]);
    } else {
      ok("func-mkno-t");
    }
    Info mkNoN = compileLink(docsDir, "S2bWeakMkNoNT", 3,
        List.of("int", "lifted", "lifted"), List.of("int"));
    f = freshRun(mkNoN, 1, 0);
    f.w[0] = 5;
    f.r[0] = box();
    f.r[1] = box();
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 105) {
      fail("func-mkno-nt", "status " + st);
    } else {
      ok("func-mkno-nt");
    }

    // addCFinalizerToWeak# tail and non-tail (flag 1 on success).
    Info addT = compileLink(docsDir, "S2bWeakAddCT", 5,
        List.of("addr", "addr", "int", "addr", "unlifted"), List.of("int"));
    f = freshRun(addT, 1, 0);
    f.w[0] = 0;
    f.r[0] = LibdwDisabled.poolReleaseAddress();
    f.r[1] = Addr.nullAddr();
    f.r[2] = Addr.nullAddr();
    f.r[3] = wAdd;
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 1) {
      fail("func-addc-t", "status " + st + " fault=" + f.faultMessage());
    } else {
      ok("func-addc-t");
    }
    Info addN = compileLink(docsDir, "S2bWeakAddCNT", 6,
        List.of("int", "addr", "addr", "int", "addr", "unlifted"), List.of("int"));
    f = freshRun(addN, 1, 0);
    f.w[0] = 5;
    f.w[1] = 0;
    f.r[0] = LibdwDisabled.poolReleaseAddress();
    f.r[1] = Addr.nullAddr();
    f.r[2] = Addr.nullAddr();
    f.r[3] = wAdd;
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 105) {
      fail("func-addc-nt", "status " + st + " fault=" + f.faultMessage());
    } else {
      ok("func-addc-nt");
    }

    // deRefWeak# tail (flag + identical value) and non-tail (flag + 100).
    Info deT = compileLink(docsDir, "S2bWeakDeRefT", 1,
        List.of("unlifted"), List.of("int", "lifted"));
    f = freshRun(deT, 1, 1);
    f.r[0] = wLive;
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 1 || f.r[0] != val) {
      fail("func-deref-t", "status " + st);
    } else {
      ok("func-deref-t");
    }
    Info deN = compileLink(docsDir, "S2bWeakDeRefNT", 1,
        List.of("unlifted"), List.of("int"));
    f = freshRun(deN, 1, 0);
    f.r[0] = wLive;
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 101) {
      fail("func-deref-nt", "status " + st + " fault=" + f.faultMessage());
    } else {
      ok("func-deref-nt");
    }

    // finalizeWeak# tail (flag + reported action, never run) and non-tail.
    Info finT = compileLink(docsDir, "S2bWeakFinT", 1,
        List.of("unlifted"), List.of("int", "lifted"));
    f = freshRun(finT, 1, 1);
    f.r[0] = wAct;
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 1 || f.r[0] != act) {
      fail("func-fin-t", "status " + st + " fault=" + f.faultMessage());
    } else {
      ok("func-fin-t");
    }
    // Fresh action weak for the non-tail leg (the tail leg consumed wAct).
    if (Weak.mk(setup, box(), box(), act) != Abi.RETURN) {
      fail("func-setup", "fin-nt setup did not return");
      return;
    }
    Object wAct2 = setup.r[0];
    Info finN = compileLink(docsDir, "S2bWeakFinNT", 1,
        List.of("unlifted"), List.of("int"));
    f = freshRun(finN, 1, 0);
    f.r[0] = wAct2;
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 101) {
      fail("func-fin-nt", "status " + st + " fault=" + f.faultMessage());
    } else {
      ok("func-fin-nt");
    }

    // Unlifted-lane controls (actual unlifted binder reps lower and run).
    Info mkU = compileLink(docsDir, "S2bWeakMkUnliftedT", 3,
        List.of("unlifted", "unlifted", "lifted"), List.of("unlifted"));
    f = freshRun(mkU, 0, 1);
    f.r[0] = box();
    f.r[1] = box();
    f.r[2] = action();
    st = Dispatcher.run(f);
    if (st != Abi.DONE || !(f.r[0] instanceof Weak)) {
      fail("func-mk-unlifted-t", "status " + st);
    } else {
      ok("func-mk-unlifted-t");
    }
    Info deU = compileLink(docsDir, "S2bWeakDeRefUnliftedT", 1,
        List.of("unlifted"), List.of("int", "unlifted"));
    f = freshRun(deU, 1, 1);
    f.r[0] = wLive;
    st = Dispatcher.run(f);
    if (st != Abi.DONE || f.w[0] != 1 || f.r[0] != val) {
      fail("func-deref-unlifted-t", "status " + st);
    } else {
      ok("func-deref-unlifted-t");
    }

    // RTS-refusal propagation through handlers (fail-closed, loud).
    f = freshRun(deT, 1, 1);
    f.r[0] = box(); // not a Weak
    st = Dispatcher.run(f);
    if (st != Abi.FAULT || f.faultMessage() == null
        || !f.faultMessage().contains("REFUSED")) {
      fail("func-deref-fault", "status " + st);
    } else {
      ok("func-deref-fault");
    }
    f = freshRun(mkNoT, 0, 1);
    f.r[0] = "k"; // not a heap object
    f.r[1] = box();
    st = Dispatcher.run(f);
    if (st != Abi.FAULT || f.faultMessage() == null
        || !f.faultMessage().contains("REFUSED")) {
      fail("func-mkno-fault", "status " + st);
    } else {
      ok("func-mkno-fault");
    }
    System.out.println("weak-emitrun-cases 14");
  }

  // ---------------------------------------------------------------- resume

  /** Drive one creation doc through the trigger boundary and resume. */
  private static void resumeCreate(Path docsDir, String tag, String module, int arity,
      List<String> argReps, boolean tail) throws Exception {
    List<String> resReps = tail ? List.of("unlifted") : List.of("int");
    Info entry = compileLink(docsDir, module, arity, argReps, resReps);
    List<Object> wrappers = new ArrayList<>();
    Fiber bounced = null;
    for (int i = 0; i < 257; i++) {
      Fiber f = tail ? freshRun(entry, 0, 1) : freshRun(entry, 1, 0);
      if (!tail) {
        f.w[0] = 5;
      }
      f.r[0] = box();
      f.r[1] = box();
      if (arity - (tail ? 0 : 1) == 3) {
        f.r[2] = action();
      }
      int st = Dispatcher.run(f);
      if (i < 256) {
        if (st != Abi.DONE) {
          fail(tag + "-prefix", "run " + i + " status " + st);
          return;
        }
        wrappers.add(tail ? f.r[0] : null);
      } else {
        if (st != Abi.YIELD) {
          fail(tag + "-bounce", "run 256 status " + st + " (expected YIELD)");
          return;
        }
        if (!(f.r[0] instanceof Weak)) {
          fail(tag + "-bounce", "r0 not published before bounce");
          return;
        }
        if (f.next != WeakResume.CREATE) {
          fail(tag + "-bounce", "f.next is not the creation resume");
          return;
        }
        wrappers.add(f.r[0]);
        bounced = f;
        ok(tag + "-bounce");
      }
    }
    // Resume the bounced fiber: RETURN into the return frame or caller.
    int st = Dispatcher.run(bounced);
    if (st != Abi.DONE) {
      fail(tag + "-resume", "status " + st + " fault=" + bounced.faultMessage());
      return;
    }
    if (tail) {
      if (bounced.r[0] != wrappers.get(256)) {
        fail(tag + "-resume", "wrapper not preserved across resume");
        return;
      }
    } else if (bounced.w[0] != 105) {
      fail(tag + "-resume", "continuation did not run, w0=" + bounced.w[0]);
      return;
    }
    ok(tag + "-resume");
    // No replay, no loss: every observed wrapper is live afterwards. Tail
    // legs observe all 257 (distinctness proven); non-tail legs observe only
    // the bounced wrapper (results flow into the return frame instead).
    List<Object> observed = new ArrayList<>();
    for (Object w : wrappers) {
      if (w != null) {
        observed.add(w);
      }
    }
    if (tail) {
      IdentityHashMap<Object, Boolean> seen = new IdentityHashMap<>();
      for (Object w : observed) {
        seen.put(w, Boolean.TRUE);
      }
      if (seen.size() != 257) {
        fail(tag + "-distinct", "distinct " + seen.size());
        return;
      }
    } else if (observed.size() != 1) {
      fail(tag + "-distinct", "observed " + observed.size());
      return;
    }
    Fiber setup = scratch();
    for (Object w : observed) {
      if (Weak.deRef(setup, w) != Abi.RETURN || setup.w[0] != 1) {
        fail(tag + "-distinct", "wrapper lost");
        return;
      }
    }
    ok(tag + "-distinct");
    System.out.println("weak-emitrun-cases 3");
  }

  /** Drive one attach doc through the trigger boundary and resume. */
  private static void resumeAttach(Path docsDir, String tag, String module, int arity,
      List<String> argReps, boolean tail) throws Exception {
    List<String> resReps = List.of("int");
    Info entry = compileLink(docsDir, module, arity, argReps, resReps);
    // Attach creates nothing: pre-fill the registry with 256 dummies, then
    // one more setup create must be the first to bounce (only the first
    // crossing yields; later creates return with the pass pending). Every
    // wrapper still publishes (completed-operation).
    Fiber setup = scratch();
    for (int i = 0; i < 256; i++) {
      if (Weak.mkNoFinalizer(setup, box(), box()) != Abi.RETURN) {
        fail(tag + "-prefill", "prefill run " + i + " did not return");
        return;
      }
    }
    if (Weak.mkNoFinalizer(setup, box(), box()) != Abi.YIELD) {
      fail(tag + "-prefill", "257th setup create did not bounce");
      return;
    }
    Object target = setup.r[0];
    Fiber f = tail ? freshRun(entry, 1, 0) : freshRun(entry, 1, 0);
    if (tail) {
      f.w[0] = 0;
      f.r[0] = LibdwDisabled.poolReleaseAddress();
      f.r[1] = Addr.nullAddr();
      f.r[2] = Addr.nullAddr();
      f.r[3] = target;
    } else {
      f.w[0] = 5;
      f.w[1] = 0;
      f.r[0] = LibdwDisabled.poolReleaseAddress();
      f.r[1] = Addr.nullAddr();
      f.r[2] = Addr.nullAddr();
      f.r[3] = target;
    }
    int st = Dispatcher.run(f);
    if (st != Abi.YIELD) {
      fail(tag + "-bounce", "status " + st + " (expected YIELD)");
      return;
    }
    if (f.w[0] != 1 || f.r[0] != null) {
      fail(tag + "-bounce", "flag not published / r0 not cleared");
      return;
    }
    if (f.next != WeakResume.ATTACH) {
      fail(tag + "-bounce", "f.next is not the attach resume");
      return;
    }
    ok(tag + "-bounce");
    st = Dispatcher.run(f);
    if (st != Abi.DONE) {
      fail(tag + "-resume", "status " + st + " fault=" + f.faultMessage());
      return;
    }
    if (tail) {
      if (f.w[0] != 1) {
        fail(tag + "-resume", "flag not preserved, w0=" + f.w[0]);
        return;
      }
    } else if (f.w[0] != 105) {
      fail(tag + "-resume", "continuation did not run, w0=" + f.w[0]);
      return;
    }
    ok(tag + "-resume");
    System.out.println("weak-emitrun-cases 2");
  }

  // ---------------------------------------------------------------- refuse

  private static void refuseCase(Path docsDir, String module, int arity,
      List<String> argReps, List<String> resReps) {
    String tag = "refuse-" + module;
    try {
      compileLink(docsDir, module, arity, argReps, resReps);
    } catch (Linker.Refused e) {
      if (e.getMessage() != null && e.getMessage().contains("boxed")) {
        ok(tag);
      } else {
        fail(tag, "refusal without BoxedRep reason: " + e.getMessage());
      }
      return;
    } catch (Exception e) {
      fail(tag, "wrong exception " + e);
      return;
    }
    fail(tag, "linked despite malformed reps");
  }

  private static void refuse(Path docsDir) throws Exception {
    refuseCase(docsDir, "S2bWeakBadMkIntKey", 3,
        List.of("int", "lifted", "lifted"), List.of("unlifted"));
    refuseCase(docsDir, "S2bWeakBadMkAddrValue", 3,
        List.of("lifted", "addr", "lifted"), List.of("unlifted"));
    refuseCase(docsDir, "S2bWeakBadMkNoFloatKey", 2,
        List.of("float", "lifted"), List.of("unlifted"));
    refuseCase(docsDir, "S2bWeakBadMkNoAddrKey", 2,
        List.of("addr", "lifted"), List.of("unlifted"));
    refuseCase(docsDir, "S2bWeakBadDeRefIntResult", 1,
        List.of("unlifted"), List.of("int", "int"));
    refuseCase(docsDir, "S2bWeakBadDeRefAddrResult", 1,
        List.of("unlifted"), List.of("int", "addr"));
    System.out.println("weak-emitrun-cases 6");
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] argv) throws Exception {
    if (argv.length != 2) {
      System.out.println("FAIL usage: WeakEmitRun <docsDir> <mode>");
      System.exit(1);
    }
    Path docsDir = Path.of(argv[0]);
    switch (argv[1]) {
      case "func" -> func(docsDir);
      case "resume-mk-t" -> resumeCreate(docsDir, "resume-mk-t", "S2bWeakMkT", 3,
          List.of("lifted", "lifted", "lifted"), true);
      case "resume-mk-nt" -> resumeCreate(docsDir, "resume-mk-nt", "S2bWeakMkNT", 4,
          List.of("int", "lifted", "lifted", "lifted"), false);
      case "resume-mkno-t" -> resumeCreate(docsDir, "resume-mkno-t", "S2bWeakMkNoT", 2,
          List.of("lifted", "lifted"), true);
      case "resume-mkno-nt" -> resumeCreate(docsDir, "resume-mkno-nt", "S2bWeakMkNoNT", 3,
          List.of("int", "lifted", "lifted"), false);
      case "resume-addc-t" -> resumeAttach(docsDir, "resume-addc-t", "S2bWeakAddCT", 5,
          List.of("addr", "addr", "int", "addr", "unlifted"), true);
      case "resume-addc-nt" -> resumeAttach(docsDir, "resume-addc-nt", "S2bWeakAddCNT", 6,
          List.of("int", "addr", "addr", "int", "addr", "unlifted"), false);
      case "refuse" -> refuse(docsDir);
      default -> {
        System.out.println("FAIL unknown mode " + argv[1]);
        System.exit(1);
      }
    }
    if (failures != 0) {
      System.exit(1);
    }
  }
}
