// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.StackDecodeCursor;
import ghcjvm.rts.StackDecodeFacade;
import ghcjvm.rts.StackDecodeItbl;
import ghcjvm.rts.Stop;
import ghcjvm.rts.ThunkUpdate;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * Emitted decode-remainder qualification (Hello StackDecode seam, second
 * slice): real Codegen output for the four live entries the first exec
 * check does not dispatch ({@code getStackInfoTableAddr},
 * {@code getInfoTableAddrs}, {@code getLargeBitmap},
 * {@code getUnderflowFrameNextChunk}) runs in-process against a real
 * two-chunk snapshot, plus the three remaining never-emit fault pins
 * ({@code getBCOLargeBitmapzh}, {@code getRetFunLargeBitmapzh},
 * {@code isArgGenBigRetFunTypezh}). Every live leg is an
 * emitted-vs-facade differential — the frozen facade (proven by the RTS
 * checks) is the oracle, so these checks pin the EMISSION: descriptor
 * binding, bank order/values, image-byte identity, and the never-emit
 * fault path with no aliasing to the same-shape real entries. Probe
 * loops below search small fixed offset ranges for a valid site; the
 * snapshot construction is fixed, so the search is deterministic, never
 * timing.
 */
public final class StackDecodeExecRemainderCheck {
  private StackDecodeExecRemainderCheck() {}
  private static int checks;
  private static int failures;

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("decode-remainder-");
    execItblAddr(work);
    execItbls(work);
    execLarge(work);
    execUnderflow(work);
    execNever(work, "DecodeRemNeverBco", "getBCOLargeBitmapzh", List.of("addr", "word"));
    execNever(work, "DecodeRemNeverRetFun", "getRetFunLargeBitmapzh", List.of("addr", "word"));
    execNever(work, "DecodeRemNeverIsArgGen", "isArgGenBigRetFunTypezh", List.of("int"));
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("StackDecodeExecRemainderCheck: " + checks + " checks passed");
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
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "decode-remainder-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "dddddddddddddddddddddddddddddddd", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of("prim-call")),
        Map.entry("bindings", List.of(binding)), Map.entry("constructors", List.of()),
        Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }
  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }
  private static String classText(Map<String, byte[]> files) {
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        return new String(e.getValue(), StandardCharsets.ISO_8859_1);
      }
    }
    return "";
  }

  /**
   * Fixed two-chunk construction (the proven facade-check recipe): Stop +
   * 58/59-word bitmap frames + apply word/ref/void frames + mask + catch
   * + update + two 600-reference spill frames that force exactly one
   * spill. Top chunk top-first: spill-top (size 601), underflow (size
   * 2); the lower chunk holds the small/large bitmap frames.
   */
  private static StackClone.Snapshot fixedSnapshot() throws Exception {
    Object payloadRef = new Object();
    Object updatee = new Object();
    Info handler = Info.block(code(), 0, Abi.FUNCTION, "<handler>", 0, 1, 0, 0);
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic58", 0, 0, 58, 0),
        longs(58), new Object[0]);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic59", 0, 0, 59, 0),
        longs(59), new Object[0]);
    push(fiber, ApplyFrame.word(), new long[] {0xFEDC_BA98_7654_3210L}, new Object[0]);
    push(fiber, ApplyFrame.ref(), new long[0], new Object[] {payloadRef});
    push(fiber, ApplyFrame.voidFrame(), new long[0], new Object[0]);
    if (!MaskFrame.push(fiber, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("mask push");
    }
    if (!CatchFrame.push(fiber, handler, Abi.UNMASKED)) {
      throw new AssertionError("catch push");
    }
    push(fiber, ThunkUpdate.frame(), new long[0], new Object[] {updatee});
    Object[] many = new Object[600];
    Arrays.fill(many, payloadRef);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-base", 0, 0, 0, many.length),
        new long[0], many);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-top", 0, 0, 0, many.length),
        new long[0], many);
    StackClone.Snapshot snapshot = StackClone.snapshot(fiber);
    if (snapshot.segmentCount() != 2) {
      throw new AssertionError("spill shape: " + snapshot.segmentCount());
    }
    return snapshot;
  }

  /** Fixed single-chunk construction with one 58-slot small-lane frame. */
  private static StackClone.Snapshot smallSnapshot() throws Exception {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "small58", 0, 0, 58, 0),
        longs(58), new Object[0]);
    return StackClone.snapshot(fiber);
  }

  private static long[] longs(int n) {
    long[] words = new long[n];
    for (int i = 0; i < words.length; i++) {
      words[i] = 1000L + i;
    }
    return words;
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
    @Override public int run(int label, Fiber f) { return f.fault("entered during remainder check"); }
    @Override public Info info(int label) { return self; }
  }
  private static final NeverCode NEVER = new NeverCode();
  private static Code code() { return NEVER; }

  private static Fiber runEntry(Info entry, Object snap, long off, int arity, int refResults) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, refResults));
    f.r[0] = snap;
    if (arity > 1) {
      f.w[0] = off;
    }
    f.next = entry;
    return f;
  }

  private static void execItblAddr(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeRemItblAddr",
        entry("DecodeRemItblAddr", List.of(binder("snap", List.of("unlifted"))),
            primcall("getStackInfoTableAddrzh", List.of(var("snap")), List.of("addr")),
            List.of("addr")));
    Map<String, byte[]> files = compile(work, "DecodeRemItblAddr", doc);
    String text = classText(files);
    check("remainder itbladdr descriptor", text.contains("getStackInfoTableAddr")
        && text.contains("(Ljava/lang/Object;)Lghcjvm/rts/Addr;"));
    Info entryPoint = new Linker(files)
        .link("DecodeRemItblAddr", "entry", 1, List.of("unlifted"), List.of("addr"));
    StackClone.Snapshot snap = fixedSnapshot();
    Addr expected = StackDecodeFacade.getStackInfoTableAddr(snap);
    Fiber f = runEntry(entryPoint, snap, 0, 1, 1);
    int status = Dispatcher.run(f);
    check("remainder itbladdr completes", status == Abi.DONE && f.faultMessage() == null);
    check("remainder itbladdr identity", f.r[0] == expected);
    check("remainder itbladdr tag STACK",
        f.r[0] instanceof Addr got && got.profile() == Addr.Profile.NATIVE
            && got.readInt32OffAt(8) == StackDecodeItbl.TAG_STACK);
  }

  private static void execItbls(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeRemItbls",
        entry("DecodeRemItbls",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("getInfoTableAddrszh", List.of(var("snap"), var("off")),
                List.of("addr", "addr")),
            List.of("addr", "addr")));
    Map<String, byte[]> files = compile(work, "DecodeRemItbls", doc);
    String text = classText(files);
    check("remainder itbls descriptor", text.contains("getInfoTableAddrs")
        && text.contains("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)V"));
    Info entryPoint = new Linker(files).link("DecodeRemItbls", "entry", 2,
        List.of("unlifted", "word"), List.of("addr", "addr"));
    StackClone.Snapshot snap = fixedSnapshot();
    long off = -1;
    Object s0 = null;
    Object s1 = null;
    for (long o = 0; o < 1024; o++) {
      try {
        Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 32, true);
        StackDecodeFacade.getInfoTableAddrs(probe, snap, o);
        s0 = probe.r[0];
        s1 = probe.r[1];
        off = o;
        break;
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only frame-boundary offsets resolve.
      }
    }
    check("remainder itbls probe finds a site", off >= 0);
    Fiber f = runEntry(entryPoint, snap, off, 2, 2);
    int status = Dispatcher.run(f);
    check("remainder itbls completes", status == Abi.DONE && f.faultMessage() == null);
    check("remainder itbls bank order", f.r[0] == s0 && f.r[1] == s1);
    check("remainder itbls key rule",
        f.r[0] instanceof Addr struct && f.r[1] instanceof Addr key
            && struct.profile() == Addr.Profile.NATIVE && key.owner == struct.owner
            && key.token == struct.token + StackDecodeItbl.KEY_OFFSET_BYTES);
    check("remainder itbls registry hit",
        f.r[1] instanceof Addr key && StackDecodeItbl.lookupImageByKey(key) != null);
    StackDecodeItbl.ResolvedFrame resolved =
        StackDecodeItbl.resolveFrame(snap.segment(snap.segmentCount() - 1), off);
    int tag = StackDecodeItbl.nativeTypeFor(resolved.info, resolved.words, resolved.refs);
    check("remainder itbls tag bytes",
        f.r[0] instanceof Addr struct && struct.readInt32OffAt(8) == tag);
  }

  private static void execLarge(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeRemLarge",
        entry("DecodeRemLarge",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("getLargeBitmapzh", List.of(var("snap"), var("off")),
                List.of("addr", "word")),
            List.of("addr", "word")));
    Map<String, byte[]> files = compile(work, "DecodeRemLarge", doc);
    String text = classText(files);
    check("remainder large descriptor", text.contains("getLargeBitmap")
        && text.contains("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)V"));
    Info entryPoint = new Linker(files).link("DecodeRemLarge", "entry", 2,
        List.of("unlifted", "word"), List.of("addr", "word"));
    StackClone.Snapshot snap = fixedSnapshot();
    long off = -1;
    long size = 0;
    Addr image = null;
    for (long o = 0; o < 1024; o++) {
      try {
        Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 32, true);
        StackDecodeFacade.getLargeBitmap(probe, snap, o);
        size = probe.w[0];
        image = (Addr) probe.r[0];
        off = o;
        break;
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only above-58 bitmap frames serve this lane.
      }
    }
    check("remainder large probe finds a site", off >= 0 && image != null);
    Fiber f = runEntry(entryPoint, snap, off, 2, 1);
    int status = Dispatcher.run(f);
    check("remainder large completes", status == Abi.DONE && f.faultMessage() == null);
    check("remainder large size", f.w[0] == size && size > StackDecodeItbl.SMALL_BITMAP_MAX);
    check("remainder large image lane",
        f.r[0] instanceof Addr got && got.profile() == Addr.Profile.NATIVE);
    // Large images are never canonicalized, so the differential compares
    // span bytes, not identities: floor(n/64)+1 words per the frozen span.
    boolean spanOk = f.r[0] instanceof Addr && image != null;
    if (spanOk) {
      Addr got = (Addr) f.r[0];
      int spanWords = (int) (size / 64 + 1);
      for (int k = 0; k < spanWords; k++) {
        spanOk &= got.readInt64OffAt((long) k * 8) == image.readInt64OffAt((long) k * 8);
      }
    }
    check("remainder large span bytes", spanOk);
    // Wrong-lane pin: the same emitted block faults clean at a 58-slot
    // small-lane frame instead of fabricating a large image.
    StackClone.Snapshot small = smallSnapshot();
    long smallOff = -1;
    for (long o = 0; o < 256; o++) {
      try {
        Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 32, true);
        StackDecodeFacade.getSmallBitmap(probe, small, o);
        smallOff = o;
        break;
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only the bitmap-frame offset fills.
      }
    }
    check("remainder large small-site probe", smallOff >= 0);
    Fiber g = runEntry(entryPoint, small, smallOff, 2, 1);
    int faultStatus = Dispatcher.run(g);
    check("remainder large wrong lane faults", faultStatus == Abi.FAULT);
    check("remainder large wrong lane message", g.faultMessage() != null
        && g.faultMessage().contains("small lane"));
  }

  private static void execUnderflow(Path work) throws Exception {
    Map<String, Object> doc = document("DecodeRemUnderflow",
        entry("DecodeRemUnderflow",
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall("getUnderflowFrameNextChunkzh", List.of(var("snap"), var("off")),
                List.of("unlifted")),
            List.of("unlifted")));
    Map<String, byte[]> files = compile(work, "DecodeRemUnderflow", doc);
    String text = classText(files);
    check("remainder underflow descriptor", text.contains("getUnderflowFrameNextChunk")
        && text.contains("(Ljava/lang/Object;J)Ljava/lang/Object;"));
    Info entryPoint = new Linker(files).link("DecodeRemUnderflow", "entry", 2,
        List.of("unlifted", "word"), List.of("unlifted"));
    StackClone.Snapshot snap = fixedSnapshot();
    long off = -1;
    StackDecodeCursor expected = null;
    for (long o = 0; o < 1024; o++) {
      try {
        Object got = StackDecodeFacade.getUnderflowFrameNextChunk(snap, o);
        if (got instanceof StackDecodeCursor cursor) {
          expected = cursor;
          off = o;
          break;
        }
      } catch (StackClone.CloneFailedException miss) {
        // Keep probing: only the underflow-frame offset links.
      }
    }
    check("remainder underflow probe finds the link", off >= 0 && expected != null);
    Fiber f = runEntry(entryPoint, snap, off, 2, 1);
    int status = Dispatcher.run(f);
    check("remainder underflow completes", status == Abi.DONE && f.faultMessage() == null);
    int wantIndex = expected == null ? -1 : expected.segmentIndex();
    check("remainder underflow token", f.r[0] instanceof StackDecodeCursor got
        && got.snapshot() == snap && got.segmentIndex() == wantIndex);
  }

  private static void execNever(
      Path work, String module, String label, List<String> results) throws Exception {
    Map<String, Object> doc = document(module,
        entry(module,
            List.of(binder("snap", List.of("unlifted")), binder("off", List.of("word"))),
            primcall(label, List.of(var("snap"), var("off")), results), results));
    Map<String, byte[]> files = compile(work, module, doc);
    String text = classText(files);
    String tag = "remainder never " + label;
    check(tag + " message bytes", text.contains("stack-decode never-emit: " + label));
    // No aliasing: a never-emit block emits no bitmap descriptor and no
    // facade reference at all — the fault path is self-contained.
    check(tag + " emits no small bitmap", !text.contains("getSmallBitmap("));
    check(tag + " emits no large bitmap", !text.contains("getLargeBitmap("));
    check(tag + " names no facade", !text.contains("StackDecodeFacade"));
    Info entryPoint = new Linker(files)
        .link(module, "entry", 2, List.of("unlifted", "word"), results);
    StackClone.Snapshot snap = fixedSnapshot();
    Fiber f = runEntry(entryPoint, snap, 0, 2, 1);
    int status = Dispatcher.run(f);
    check(tag + " faults", status == Abi.FAULT);
    check(tag + " message", f.faultMessage() != null
        && f.faultMessage().contains("stack-decode never-emit: " + label));
  }
}
