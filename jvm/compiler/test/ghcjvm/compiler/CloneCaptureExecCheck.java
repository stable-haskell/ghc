// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Emitted capture-boundary qualification (StackClone implementation review
 * 3f6c5aa5 §Probe coverage): the ABI fixture links but never dispatches, and
 * the runtime spill probe is handwritten Java. These checks execute real
 * Codegen output across the spill/capture/resume boundary: a non-tail
 * primcall whose continuation keeps distinct live REF and WORD values and
 * returns the snapshot through the MkSolo# 1-tuple for frame/payload
 * inspection, plus a paired tail capture proving no spurious continuation.
 * A local State# token live
 * across the boundary stays a compile refusal (pre-existing spill-helper
 * limitation, pinned here — not a Hello failure).
 */
public final class CloneCaptureExecCheck {
  private CloneCaptureExecCheck() {}
  private static int checks;
  private static int failures;

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("clone-capture-exec-");
    execNonTail(work);
    execTail(work);
    localVoidRefusal(work);
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("CloneCaptureExecCheck: " + checks + " checks passed");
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
  private static Map<String, Object> number(String n) { return Map.of("lit", Map.of("l", "number", "type", "int", "value", n)); }
  private static Map<String, Object> binder(String name, List<String> reps) { return Map.of("id", id(null, name), "reps", reps); }
  private static Map<String, Object> app(Map<String, Object> fun, List<?> args) { return Map.of("e", "app", "fun", fun, "args", args); }
  private static Map<String, Object> primop(String name, List<?> args, List<String> results) {
    return Map.of("e", "op", "op", Map.of("k", "primop", "name", name), "args", args, "result_reps", results);
  }
  private static Map<String, Object> primcall(List<?> args, List<String> results) {
    return Map.of("e", "op", "op",
        Map.of("k", "primcall", "label", "stg_cloneMyStackzh", "unit", "ghc-internal"),
        "args", args, "result_reps", results);
  }
  private static Map<String, Object> kase(Object scrut, Map<String, Object> binder, Map<String, Object> altType, List<?> alts) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder, "alt_type", altType, "alts", alts);
  }
  private static Map<String, Object> defAlt(Object rhs) {
    return Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", rhs);
  }
  private static Map<String, Object> binding(String module, String name, List<?> formals, Object body, Object results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals, "body", body));
    if (results != null) { rhs.put("type_reps", results); }
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", id(module, name), "reps", List.of("lifted"), "exported", true), "rhs", rhs)));
  }
  private static Map<String, Object> soloDecl() {
    return Map.of("id", Map.of("entity", "constructor", "module", "GHC.Internal.Types", "name", "MkSolo#", "ns", "d", "unit", "ghc-internal"),
        "rep_arity", 1, "tag", 1,
        "tycon", Map.of("entity", "tycon", "module", "GHC.Internal.Types", "name", "Solo#", "ns", "t", "unit", "ghc-internal"),
        "unboxed", "tuple");
  }
  private static Map<String, Object> soloWrap(String name) {
    return Map.of("e", "con",
        "con", Map.of("entity", "constructor", "module", "GHC.Internal.Types", "name", "MkSolo#", "ns", "d", "unit", "ghc-internal"),
        "args", List.of(var(name)), "arg_reps", List.of());
  }
  private static Map<String, Object> document(String module, List<Object> bindings, List<Object> constructors) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"), Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "clone-exec-check")), Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "imports", List.of())), Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings), Map.entry("constructors", constructors), Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }
  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  /** Int-returning applied closure: records its payload, returns 10. */
  private static final class IntFun extends Code {
    private final Object payload; private final List<String> order; int calls; Object received;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "intfun", 0, 1, 1, 0, 0);
    IntFun(Object payload, List<String> order) { this.payload = payload; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++;
      received = f.r[0];
      order.add("intfun");
      f.w[0] = 10;
      f.r[0] = null;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }

  /** Entered only when a spilled lane restores corruptly. */
  private static final class Bomb extends Code {
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "bomb", 0, 1, 1, 0, 0);
    @Override public int run(int label, Fiber f) { calls++; return f.fault("spilled lane corrupt"); }
    @Override public Info info(int label) { return self; }
  }

  private static void execNonTail(Path work) throws Exception {
    // entry(markerF, payload, w, bomb, state):
    //   case primcall(state) of s ->
    //     case markerF(payload) of m ->
    //       case +#(m, w) of t ->
    //         case ==#(t, 42) of { 1 -> MkSolo# s; _ -> bomb(payload) }
    // The value gate observes both spilled lanes (m=10, w=32 -> t=42);
    // the snapshot returns through the MkSolo# 1-tuple (flattened, never
    // entered) for frame/payload inspection. A bare nullary app would
    // ENTER the opaque snapshot instead of returning it.
    Object gate = kase(primop("==#", List.of(var("t"), number("42")), List.of("int")),
        binder("u", List.of("int")), Map.of("t", "prim", "rep", "int"), List.of(
            Map.of("con", Map.of("c", "lit", "lit", Map.of("l", "number", "type", "int", "value", "1")),
                "binders", List.of(), "rhs", soloWrap("s")),
            defAlt(app(id(null, "bomb"), List.of(var("payload"))))));
    Object sum = kase(primop("+#", List.of(var("m"), var("w")), List.of("int")),
        binder("t", List.of("int")), Map.of("t", "prim", "rep", "int"), List.of(defAlt(gate)));
    Object call = kase(app(id(null, "markerF"), List.of(var("payload"))),
        binder("m", List.of("int")), Map.of("t", "prim", "rep", "int"), List.of(defAlt(sum)));
    // Multi (the real unboxed-tuple shape): poly would ENTER the opaque
    // snapshot as a closure. The void binder consumes no lane; s binds r[0].
    Object body = kase(primcall(List.of(var("state")), List.of("unlifted")),
        binder("zb", List.of("unlifted")), Map.of("t", "multi", "arity", 1), List.of(Map.of(
            "con", Map.of("c", "data", "con", Map.of("entity", "constructor", "module", "GHC.Internal.Types",
                "name", "MkSolo#", "ns", "d", "unit", "ghc-internal")),
            "binders", List.of(binder("s1", List.of()), binder("s", List.of("unlifted"))),
            "rhs", call)));
    Map<String, Object> doc = document("ExecNonTail", List.of(binding("ExecNonTail", "entry",
        List.of(binder("markerF", List.of("lifted")), binder("payload", List.of("lifted")),
            binder("w", List.of("int")), binder("bomb", List.of("lifted")), binder("state", List.of())),
        body, List.of("lifted"))), List.of(soloDecl()));
    Info entry = new Linker(compile(work, "ExecNonTail", doc)).link("ExecNonTail", "entry", 5,
        List.of("lifted", "lifted", "int", "lifted"), List.of("lifted"));
    Object payload = new Object();
    List<String> order = new ArrayList<>();
    IntFun intFun = new IntFun(payload, order);
    Bomb bomb = new Bomb();
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = intFun.self;
    f.r[1] = payload;
    f.r[2] = bomb.self;
    f.w[0] = 32;
    f.next = entry;
    int status = Dispatcher.run(f);
    check("exec non-tail completes status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.faultMessage() == null);
    Object box = f.r[0];
    check("exec non-tail delivers snapshot", box instanceof StackClone.Snapshot);
    check("exec non-tail applied closure ran once with payload",
        intFun.calls == 1 && intFun.received == payload && order.equals(List.of("intfun")));
    check("exec non-tail bomb never entered", bomb.calls == 0);
    check("exec non-tail empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
    if (box instanceof StackClone.Snapshot snap) {
      List<StackClone.Frame> frames = snap.framesBottomFirst();
      boolean sawWord = false;
      boolean sawPayload = false;
      for (StackClone.Frame fr : frames) {
        for (long w : fr.words()) {
          sawWord |= w == 32;
        }
        for (Object r : fr.refs()) {
          sawPayload |= r == payload;
        }
      }
      check("exec non-tail snapshot holds continuation frames", frames.size() >= 2);
      check("exec non-tail snapshot carries spilled WORD", sawWord);
      check("exec non-tail snapshot carries spilled REF identity", sawPayload);
      check("exec non-tail snapshot totals", snap.totalWords() >= 1 && snap.totalRefs() >= 2);
    }
  }

  private static void execTail(Path work) throws Exception {
    // entry(state) = primcall(state): tail capture adds no pending
    // continuation of its own; the snapshot is stop-only.
    Object body = primcall(List.of(var("state")), List.of("unlifted"));
    Map<String, Object> doc = document("ExecTail", List.of(binding("ExecTail", "entry",
        List.of(binder("state", List.of())), body, List.of("unlifted"))), List.of());
    Info entry = new Linker(compile(work, "ExecTail", doc)).link("ExecTail", "entry", 1,
        List.of(), List.of("unlifted"));
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = Dispatcher.run(f);
    check("exec tail completes status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.faultMessage() == null);
    check("exec tail delivers snapshot", f.r[0] instanceof StackClone.Snapshot);
    if (f.r[0] instanceof StackClone.Snapshot snap) {
      List<StackClone.Frame> frames = snap.framesBottomFirst();
      check("exec tail snapshot is stop-only", frames.size() == 1
          && frames.get(0).words().length == 0 && frames.get(0).refs().length == 0);
    }
    check("exec tail empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void localVoidRefusal(Path work) throws Exception {
    // A local State# token live across the boundary (used both as the
    // primcall actual and inside the continuation) stays a compile
    // refusal: the shared spill helper allocates no value local for
    // zero-width binders. Pre-existing limitation, pinned — Hello uses
    // global void# and never observes this shape.
    Object body = kase(primcall(List.of(var("state")), List.of("unlifted")),
        binder("s", List.of("unlifted")), Map.of("t", "poly"),
        List.of(defAlt(app(id(null, "f"), List.of(var("payload"), var("state"))))));
    Map<String, Object> doc = document("LocalVoid", List.of(binding("LocalVoid", "entry",
        List.of(binder("f", List.of("lifted")), binder("payload", List.of("lifted")),
            binder("w", List.of("int")), binder("state", List.of())),
        body, List.of("lifted"))), List.of());
    Map<String, byte[]> files = compile(work, "LocalVoid", doc);
    String manifest = new String(files.get("hs/main/LocalVoid.link.json"), StandardCharsets.UTF_8);
    check("exec local void refusal recorded",
        manifest.contains("local state#0 is not in scope in this block"));
    try {
      new Linker(files).link("LocalVoid", "entry", 4,
          List.of("lifted", "lifted", "int"), List.of("lifted"));
      check("exec local void continuation refuses the link", false);
    } catch (Linker.Refused r) {
      check("exec local void continuation refuses the link", true);
    }
  }
}
