// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.StackDecodeFacade;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Emitted decode-qualification (Hello StackDecode seam): real Codegen output
 * for the facade reads runs in-process against a real snapshot. Every leg is
 * an emitted-vs-facade differential — the frozen facade (proven by the four
 * RTS checks) is the oracle, so these checks pin the EMISSION: descriptor
 * binding, bank order/values, and the never-emit fault path. Probe loops
 * below search small fixed offset ranges for a valid site; the snapshot
 * construction is fixed, so the search is deterministic, never timing.
 */
public final class StackDecodeExecCheck {
  private StackDecodeExecCheck() {}
  private static int checks;
  private static int failures;

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("decode-exec-");
    execFields(work);
    execWord(work);
    execClosure(work);
    execSmall(work);
    execAdvance(work);
    execNever(work);
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("StackDecodeExecCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static Map<String, Object> id(String module, String name) {
    return module == null ? Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0)
        : Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }
  private static Map<String, Object> var(String name) { return Map.of("var", id(null, name)); }
  private static Map<String, Object> binder(String name, List<String> reps) { return Map.of("id", id(null, name), "reps", reps); }
  private static Map<String, Object> primcall(String label, List<?> args, List<String> results) {
    return Map.of("e", "op", "op",
        Map.of("k", "primcall", "label", label, "unit", "ghc-internal"),
        "args", args, "result_reps", results);
  }
  private static Map<String, Object> entry(String module, List<?> formals, Object body, List<String> results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant",
        "ccs", "dont-care", "free", List.of(), "args", formals, "body", body, "type_reps", results));
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", id(module, "entry"), "reps", List.of("lifted"), "exported", true), "rhs", rhs)));
  }
  private static Map<String, Object> document(String module, Object binding) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "decode-exec-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of("prim-call")),
        Map.entry("bindings", List.of(binding)), Map.entry("constructors", List.of()),
        Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }
  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  /** Fixed construction: Stop + a 58-slot bitmap frame + apply word/ref frames. */
  private static StackClone.Snapshot fixedSnapshot() throws Exception {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    long[] words = new long[58];
    for (int i = 0; i < words.length; i++) {
      words[i] = 1000L + i;
    }
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "exec58", 0, 0, 58, 0), words, new Object[0]);
    push(fiber, ApplyFrame.word(), new long[] {0xFEDC_BA98_7654_3210L}, new Object[0]);
    push(fiber, ApplyFrame.ref(), new long[0], new Object[] {"exec-payload"});
    return StackClone.snapshot(fiber);
  }

  private static void push(Fiber fiber, Info info, long[] words, Object[] refs) {
    if (!fiber.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("reserve " + info.name);
    }
    for (long word : words) {
      fiber.pushW(word);
    }
    for (Object ref : refs) {
      fiber.pushR(ref);
    }
    fiber.pushInfo(info);
  }

  private static final class NeverCode extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "never", 0, 0, 0, 0);
    @Override public int run(int label, Fiber f) { return f.fault("entered during decode-exec check"); }
    @Override public Info info(int label) { return self; }
  }
  private static final NeverCode NEVER = new NeverCode();
  private static Code code() { return NEVER; }

  private static Fiber runEntry(Info entry, Object snap, long off, int arity) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = snap;
    if (arity > 1) {
      f.w[0] = off;
    }
    f.next = entry;
    return f;
  }

  private static void execFields(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeExecFields",
        entry("DecodeExecFields", List.of(binder("snap", List.of("unlifted"))),
            primcall("getStackFieldszh", List.of(var("snap")), List.of("word32")), List.of("word32")));
    Info entryPoint = new Linker(compile(work, "DecodeExecFields", doc))
        .link("DecodeExecFields", "entry", 1, List.of("unlifted"), List.of("word32"));
    StackClone.Snapshot snap = fixedSnapshot();
    long expected = StackDecodeFacade.getStackFields(snap);
    Fiber f = runEntry(entryPoint, snap, 0, 1);
    int status = Dispatcher.run(f);
    check("exec fields completes", status == Abi.DONE && f.faultMessage() == null);
    check("exec fields value", f.w[0] == expected);
  }

  private static void execWord(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeExecWord",
        entry("DecodeExecWord",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("getWordzh", List.of(var("snap"), var("off")), List.of("word")), List.of("word")));
    Info entryPoint = new Linker(compile(work, "DecodeExecWord", doc))
        .link("DecodeExecWord", "entry", 2, List.of("unlifted", "word"), List.of("word"));
    StackClone.Snapshot snap = fixedSnapshot();
    long off = -1;
    long expected = 0;
    for (long o = 0; o < 256; o++) {
      try {
        expected = StackDecodeFacade.getWord(snap, o);
        off = o;
        break;
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only some offsets name primitive words.
      }
    }
    check("exec word probe finds a site", off >= 0);
    Fiber f = runEntry(entryPoint, snap, off, 2);
    int status = Dispatcher.run(f);
    check("exec word completes", status == Abi.DONE && f.faultMessage() == null);
    check("exec word value", f.w[0] == expected);
  }

  private static void execClosure(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeExecClosure",
        entry("DecodeExecClosure",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("getStackClosurezh", List.of(var("snap"), var("off")), List.of("lifted")),
            List.of("lifted")));
    Info entryPoint = new Linker(compile(work, "DecodeExecClosure", doc))
        .link("DecodeExecClosure", "entry", 2, List.of("unlifted", "word"), List.of("lifted"));
    StackClone.Snapshot snap = fixedSnapshot();
    long off = -1;
    Object expected = null;
    for (long o = 0; o < 256; o++) {
      try {
        Object got = StackDecodeFacade.getStackClosure(snap, o);
        if ("exec-payload".equals(got)) {
          expected = got;
          off = o;
          break;
        }
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only some offsets name references.
      }
    }
    check("exec closure probe finds the payload", off >= 0);
    Fiber f = runEntry(entryPoint, snap, off, 2);
    int status = Dispatcher.run(f);
    check("exec closure completes", status == Abi.DONE && f.faultMessage() == null);
    check("exec closure identity", f.r[0] == expected);
  }

  private static void execSmall(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeExecSmall",
        entry("DecodeExecSmall",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("getSmallBitmapzh", List.of(var("snap"), var("off")), List.of("word", "word")),
            List.of("word", "word")));
    Info entryPoint = new Linker(compile(work, "DecodeExecSmall", doc))
        .link("DecodeExecSmall", "entry", 2, List.of("unlifted", "word"), List.of("word", "word"));
    StackClone.Snapshot snap = fixedSnapshot();
    long off = -1;
    long w0 = 0;
    long w1 = 0;
    for (long o = 0; o < 256; o++) {
      try {
        Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 32, true);
        StackDecodeFacade.getSmallBitmap(probe, snap, o);
        w0 = probe.w[0];
        w1 = probe.w[1];
        off = o;
        break;
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only bitmap-frame offsets fill.
      }
    }
    check("exec small probe finds a site", off >= 0);
    Fiber f = runEntry(entryPoint, snap, off, 2);
    int status = Dispatcher.run(f);
    check("exec small completes", status == Abi.DONE && f.faultMessage() == null);
    check("exec small bank order", f.w[0] == w0 && f.w[1] == w1);
  }

  private static void execAdvance(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeExecAdvance",
        entry("DecodeExecAdvance",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("advanceStackFrameLocationzh", List.of(var("snap"), var("off")),
                List.of("unlifted", "word", "int")),
            List.of("unlifted", "word", "int")));
    Info entryPoint = new Linker(compile(work, "DecodeExecAdvance", doc)).link("DecodeExecAdvance",
        "entry", 2, List.of("unlifted", "word"), List.of("unlifted", "word", "int"));
    StackClone.Snapshot snap = fixedSnapshot();
    long off = -1;
    Object r0 = null;
    boolean r0Set = false;
    long w0 = 0;
    long w1 = 0;
    for (long o = 0; o < 256; o++) {
      try {
        Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 32, true);
        StackDecodeFacade.advanceStackFrameLocation(probe, snap, o);
        r0 = probe.r[0];
        r0Set = true;
        w0 = probe.w[0];
        w1 = probe.w[1];
        off = o;
        break;
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only frame-boundary offsets advance.
      }
    }
    check("exec advance probe finds a site", off >= 0 && r0Set);
    Fiber f = runEntry(entryPoint, snap, off, 2);
    int status = Dispatcher.run(f);
    check("exec advance completes", status == Abi.DONE && f.faultMessage() == null);
    boolean tokenOk = r0 == null ? f.r[0] == null
        : r0 == snap ? f.r[0] == snap
        : f.r[0] != null && f.r[0].getClass() == r0.getClass();
    check("exec advance token", tokenOk);
    check("exec advance bank order", f.w[0] == w0 && f.w[1] == w1);
  }

  private static void execNever(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeExecNever",
        entry("DecodeExecNever",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("getRetFunSmallBitmapzh", List.of(var("snap"), var("off")),
                List.of("word", "word")),
            List.of("word", "word")));
    Info entryPoint = new Linker(compile(work, "DecodeExecNever", doc))
        .link("DecodeExecNever", "entry", 2, List.of("unlifted", "word"), List.of("word", "word"));
    StackClone.Snapshot snap = fixedSnapshot();
    Fiber f = runEntry(entryPoint, snap, 0, 2);
    int status = Dispatcher.run(f);
    check("exec never faults", status == Abi.FAULT);
    check("exec never message", f.faultMessage() != null
        && f.faultMessage().contains("stack-decode never-emit: getRetFunSmallBitmapzh"));
    // The faulting block names no facade entry: descriptor hygiene at runtime.
    check("exec never names no bitmap entry",
        f.faultMessage() != null && !f.faultMessage().contains("getSmallBitmap("));
  }
}
