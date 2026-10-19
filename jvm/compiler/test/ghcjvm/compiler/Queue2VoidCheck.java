// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Queue2VoidApply;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Queue2-VOID focused check (Goal 0024, Lane A + S2 wiring).
 *
 * <p>Part 1 is the S2 admission truth: the exact single-VOID unknown-apply
 * shape (a local function value applied to one zero-width actual, the
 * {@code $fMonadIO1} / {@code $wrunFinalizerBatch} shape) lowers through
 * {@code Codegen.genericApply} into {@link Queue2VoidApply}; each verdict
 * asserts its own manifest row (Q2-R1). Single-void entries admit, link,
 * and execute end to end (tail local-void, tail global-void, and non-tail
 * global-void legs). Exact two-void entries admit, link, and execute end
 * to end through the shared VV shape (Goal 0024 revision 2026-10-19; the
 * dedicated {@code Queue2VvCheck} owns the VV boundary legs); three-void
 * entries keep the verbatim
 * {@code unknown apply passes only zero-width arguments} refusal (Q2-R2
 * contract). Part 2 exercises the RTS helper directly through the
 * dispatcher under the exact-one-VOID contract: single-void success over
 * PAP, bare function, thunk, and formal-0 targets, plus invalid-count,
 * fault, and no-partial-stack boundaries.
 */
public final class Queue2VoidCheck {
  private Queue2VoidCheck() {}

  private static int checks;

  static final String REFUSAL = "unknown apply passes only zero-width arguments";

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("queue2-void-");
    admissionInline(work);
    admissionFixture();
    helperSingle();
    helperMulti();
    helperThunk();
    helperFormal0();
    helperFaults();
    helperOverflow();
    System.out.println("Queue2VoidCheck: " + checks + " checks passed");
  }

  // ------------------------------------------------------- S2 admission truth

  private static void admissionInline(Path work) throws Exception {
    Map<String, byte[]> local = Main.compile(List.of(writeDoc(work, inlineDoc("Q2Inline", 1))));
    assertAdmitted(local, "Q2Inline", "entry", "inline local single-void unknown apply");
    Info link = new Linker(local).link("Q2Inline", "entry", 2, List.of("lifted"), List.of("lifted"));
    check("inline local single-void unknown apply links", link != null, "");
    Map<String, byte[]> two = Main.compile(List.of(writeDoc(work, inlineDoc("Q2Inline2", 2))));
    assertAdmitted(two, "Q2Inline2", "entry", "inline local two-void unknown apply");
    Info twoLink = new Linker(two).link("Q2Inline2", "entry", 3, List.of("lifted"), List.of("lifted"));
    check("inline local two-void unknown apply links", twoLink != null, "");
    Map<String, byte[]> three = Main.compile(List.of(writeDoc(work, inlineDoc("Q2Inline3", 3))));
    assertRefused(three, "Q2Inline3", "entry", "inline local three-void unknown apply");
  }

  private static void admissionFixture() throws Exception {
    Path src = Path.of("tests/primops/fixtures/queue2/QVoidSoleApp.jstg.json");
    if (!Files.isRegularFile(src)) {
      Path alt = Path.of("../tests/primops/fixtures/queue2/QVoidSoleApp.jstg.json");
      if (Files.isRegularFile(alt)) {
        src = alt;
      } else {
        check("queue2 fixture present", false, src.toAbsolutePath().toString());
        return;
      }
    }
    Path work = Files.createTempDirectory("queue2-void-fixture-");
    Path copy = work.resolve(src.getFileName());
    Files.copy(src, copy);
    Map<String, byte[]> files = Main.compile(List.of(copy));
    // Tail, local void actual, bare-function target through the compiled path.
    assertAdmitted(files, "QVoidSole", "entryLocal", "fixture local single-void unknown apply");
    Info localLink = new Linker(files).link("QVoidSole", "entryLocal", 2, List.of("lifted"), List.of("lifted"));
    check("fixture local single-void unknown apply links", localLink != null, "");
    List<String> orderLocal = new ArrayList<>();
    V1 vLocal = new V1(orderLocal);
    Fiber fLocal = runLiftedEntry(localLink, vLocal.self, "fixture local single-void runs");
    check("fixture local single-void returns the void result",
        fLocal.r[0] == V1.SENTINEL, String.valueOf(fLocal.r[0]));
    check("fixture local single-void runs the target once",
        vLocal.calls == 1 && orderLocal.equals(List.of("v1")), "calls=" + vLocal.calls);
    // Tail, global void# actual, PAP target through the compiled path.
    assertAdmitted(files, "QVoidSole", "entryGlobal", "fixture global single-void unknown apply (thE shape)");
    Info globalLink = new Linker(files).link("QVoidSole", "entryGlobal", 1, List.of("lifted"), List.of("lifted"));
    check("fixture global single-void unknown apply links", globalLink != null, "");
    List<String> orderGlobal = new ArrayList<>();
    V1 vGlobal = new V1(orderGlobal);
    Fiber fGlobal = runLiftedEntry(globalLink, Pap.ofFunction(vGlobal.self), "fixture global single-void runs");
    check("fixture global single-void returns the void result",
        fGlobal.r[0] == V1.SENTINEL, String.valueOf(fGlobal.r[0]));
    check("fixture global single-void runs the target once",
        vGlobal.calls == 1 && orderGlobal.equals(List.of("v1")), "calls=" + vGlobal.calls);
    // Non-tail: return frame below the helper, literal continuation after.
    assertAdmitted(files, "QVoidSole", "entryNonTail", "fixture non-tail single-void unknown apply");
    Info ntLink = new Linker(files).link("QVoidSole", "entryNonTail", 1, List.of("lifted"), List.of("int"));
    check("fixture non-tail single-void unknown apply links", ntLink != null, "");
    List<String> orderNt = new ArrayList<>();
    VCon vNt = new VCon(orderNt);
    Fiber fNt = runLiftedEntry(ntLink, vNt.self, "fixture non-tail single-void runs");
    check("fixture non-tail single-void resumes to 7", fNt.w[0] == 7, "w0=" + fNt.w[0]);
    check("fixture non-tail single-void runs the target once",
        vNt.calls == 1 && orderNt.equals(List.of("vcon")), "calls=" + vNt.calls);
    // Exact two voids admit, link, and run through the shared VV shape
    // (Goal 0024 revision 2026-10-19); three voids keep the refusal below.
    assertAdmitted(files, "QVoidSole", "entryTwo", "fixture local two-void unknown apply");
    Info twoLink = new Linker(files).link("QVoidSole", "entryTwo", 3, List.of("lifted"), List.of("lifted"));
    check("fixture local two-void unknown apply links", twoLink != null, "");
    List<String> orderTwo = new ArrayList<>();
    V2 vTwo = new V2(orderTwo);
    Fiber fTwo = runLiftedEntry(twoLink, vTwo.self, "fixture local two-void runs");
    check("fixture local two-void returns the void result",
        fTwo.r[0] == V2.SENTINEL, String.valueOf(fTwo.r[0]));
    check("fixture local two-void runs the target once",
        vTwo.calls == 1 && orderTwo.equals(List.of("v2")), "calls=" + vTwo.calls);
  }

  private static void assertAdmitted(
      Map<String, Object> row, String what, String binding) {
    check(what + " admits " + binding,
        "function".equals(row.get("kind")), Json.render(row));
  }

  private static void assertAdmitted(
      Map<String, byte[]> files, String expectedModule, String binding, String what) throws Exception {
    Map<String, Object> row = selectUnique(files, expectedModule, binding, what);
    assertAdmitted(row, what, binding);
  }

  private static Fiber runLiftedEntry(Info entry, Object fn, String what) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      check(what + " reserve", false, f.faultMessage());
      return f;
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = fn;
    f.next = entry;
    int status = Dispatcher.run(f);
    check(what + " DONE", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    return f;
  }

  private static void assertRefused(
      Map<String, byte[]> files, String expectedModule, String binding, String what) throws Exception {
    Map<String, Object> row = selectUnique(files, expectedModule, binding, what);
    check(what + " refuses " + binding,
        "refused".equals(row.get("kind")), Json.render(row));
    Object refusal = row.get("refusal");
    check(what + " refusal is verbatim",
        refusal instanceof String s && s.contains(REFUSAL), String.valueOf(refusal));
  }

  private static Map<String, Object> selectUnique(
      Map<String, byte[]> files, String expectedModule, String binding, String what) throws Exception {
    List<Map<String, Object>> matches = new ArrayList<>();
    List<String> rows = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      Map<String, Object> manifest = Json.obj(Json.parse(e.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        Map<String, Object> id = Json.obj(item.get("id"), "id");
        rows.add(Json.render(item));
        if ("binding".equals(id.get("entity"))
            && "main".equals(id.get("unit"))
            && expectedModule.equals(id.get("module"))
            && "v".equals(id.get("ns"))
            && binding.equals(id.get("name"))) {
          matches.add(item);
        }
      }
    }
    check(what + " selects unique " + expectedModule + "." + binding,
        matches.size() == 1, "matches=" + matches.size() + " rows=" + rows);
    return matches.get(0);
  }

  private static Path writeDoc(Path work, Map<String, Object> doc) throws Exception {
    @SuppressWarnings("unchecked")
    Map<String, Object> module = (Map<String, Object>) doc.get("module");
    Path path = work.resolve(module.get("name") + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return path;
  }

  private static Map<String, Object> inlineDoc(String module, int voids) {
    List<Object> formals = new ArrayList<>();
    formals.add(Map.of("id", Map.of("entity", "binding", "ns", "v", "name", "th", "ord", 0),
        "reps", List.of("lifted")));
    List<Object> actuals = new ArrayList<>();
    for (int i = 0; i < voids; i++) {
      String s = "s" + i;
      formals.add(Map.of("id", Map.of("entity", "binding", "ns", "v", "name", s, "ord", 0),
          "reps", List.of()));
      actuals.add(Map.of("var", Map.of("entity", "binding", "ns", "v", "name", s, "ord", 0)));
    }
    Map<String, Object> body = Map.of("e", "app",
        "fun", Map.of("entity", "binding", "ns", "v", "name", "th", "ord", 0),
        "args", actuals);
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure",
        "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals, "body", body));
    rhs.put("type_reps", List.of("lifted"));
    List<Object> bindings = List.of(Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder", Map.of("id",
            Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", "entry"),
            "reps", List.of("lifted"), "exported", true),
            "rhs", rhs))));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "queue2-void-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of()),
        Map.entry("bindings", bindings), Map.entry("constructors", List.of()),
        Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }

  // ------------------------------------------------------------- helper RTS

  private static Fiber q2start(Object target, int voids, int limit) {
    Fiber f = new Fiber(1000, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    Q2Call call = new Q2Call(target, voids);
    f.next = call.self;
    return f;
  }

  private static void helperSingle() {
    List<String> order = new ArrayList<>();
    V1 v1 = new V1(order);
    Fiber f = q2start(v1.self, 1, 32);
    int status = Dispatcher.run(f);
    check("q2 single bare formal-1 saturates status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == V1.SENTINEL);
    check("q2 single bare formal-1 runs once", v1.calls == 1 && order.equals(List.of("v1")));
    check("q2 single bare formal-1 empties stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);

    List<String> order2 = new ArrayList<>();
    V1 v1b = new V1(order2);
    Pap pap = Pap.ofFunction(v1b.self);
    Fiber f2 = q2start(pap, 1, 32);
    int s2 = Dispatcher.run(f2);
    check("q2 single PAP formal-1 saturates status=" + s2 + " fault=" + f2.faultMessage(),
        s2 == Abi.DONE && f2.r[0] == V1.SENTINEL);
    check("q2 single PAP formal-1 runs once", v1b.calls == 1 && order2.equals(List.of("v1")));
    check("q2 single PAP formal-1 empties stack",
        f2.stackDepthRefs() == 0 && f2.stackDepthWords() == 0);

    List<String> order3 = new ArrayList<>();
    Vr vr = new Vr(order3);
    Fiber f3 = q2start(vr.self, 1, 32);
    int s3 = Dispatcher.run(f3);
    check("q2 single formal-2 leaves residual PAP status=" + s3 + " fault=" + f3.faultMessage(),
        s3 == Abi.DONE && f3.r[0] instanceof Pap p && p.arityLeft == 1);
    check("q2 single formal-2 runs nothing", vr.calls == 0 && order3.isEmpty());
    check("q2 single formal-2 empties stack",
        f3.stackDepthRefs() == 0 && f3.stackDepthWords() == 0);
  }

  private static void helperMulti() {
    List<String> order = new ArrayList<>();
    V2 v2 = new V2(order);
    Fiber f = q2start(v2.self, 2, 32);
    int status = Dispatcher.run(f);
    check("q2 two-void formal-2 rejects invalid count status=" + status + " fault=" + f.faultMessage(),
        status == Abi.FAULT && f.raised == null
            && f.faultMessage() != null && f.faultMessage().contains("exactly 1"));
    check("q2 two-void formal-2 runs nothing", v2.calls == 0 && order.isEmpty());
    check("q2 two-void formal-2 pushes nothing",
        f.stackDepthRefs() == 1 && f.stackDepthWords() == 0);

    List<String> order2 = new ArrayList<>();
    V2 v2b = new V2(order2);
    Fiber f2 = q2start(Pap.ofFunction(v2b.self), 2, 32);
    int s2 = Dispatcher.run(f2);
    check("q2 two-void PAP formal-2 rejects invalid count status=" + s2 + " fault=" + f2.faultMessage(),
        s2 == Abi.FAULT && f2.raised == null
            && f2.faultMessage() != null && f2.faultMessage().contains("exactly 1"));
    check("q2 two-void PAP formal-2 runs nothing", v2b.calls == 0 && order2.isEmpty());
    check("q2 two-void PAP formal-2 pushes nothing",
        f2.stackDepthRefs() == 1 && f2.stackDepthWords() == 0);

    List<String> order3 = new ArrayList<>();
    V2 v2c = new V2(order3);
    Fiber f3 = q2start(v2c.self, 1, 32);
    int s3 = Dispatcher.run(f3);
    check("q2 one-of-two leaves residual PAP status=" + s3 + " fault=" + f3.faultMessage(),
        s3 == Abi.DONE && f3.r[0] instanceof Pap p && p.arityLeft == 1);
    check("q2 one-of-two runs nothing", v2c.calls == 0 && order3.isEmpty());
  }

  private static void helperThunk() {
    List<String> order = new ArrayList<>();
    V1 v1 = new V1(order);
    ForceOnce force = new ForceOnce(v1.self, order);
    Fiber f = q2start(new Thunk(force.self), 1, 32);
    int status = Dispatcher.run(f);
    check("q2 thunk single-void forces then saturates status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == V1.SENTINEL);
    check("q2 thunk single-void forces once then runs",
        force.calls == 1 && v1.calls == 1 && order.equals(List.of("force", "v1")));
    check("q2 thunk single-void empties stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);

    List<String> order2 = new ArrayList<>();
    V2 v2 = new V2(order2);
    ForceOnce force2 = new ForceOnce(v2.self, order2);
    Fiber f2 = q2start(new Thunk(force2.self), 2, 32);
    int s2 = Dispatcher.run(f2);
    check("q2 thunk two-void rejects invalid count status=" + s2 + " fault=" + f2.faultMessage(),
        s2 == Abi.FAULT && f2.raised == null
            && f2.faultMessage() != null && f2.faultMessage().contains("exactly 1"));
    check("q2 thunk two-void runs nothing",
        force2.calls == 0 && v2.calls == 0 && order2.isEmpty());
    check("q2 thunk two-void pushes nothing",
        f2.stackDepthRefs() == 1 && f2.stackDepthWords() == 0);
  }

  private static void helperFormal0() {
    List<String> order = new ArrayList<>();
    V1 v1 = new V1(order);
    F0 f0 = new F0(v1.self);
    Fiber f = q2start(f0.self, 1, 32);
    int status = Dispatcher.run(f);
    check("q2 formal-0 single-void enters then applies status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == V1.SENTINEL);
    check("q2 formal-0 single-void runs inner once",
        f0.calls == 1 && v1.calls == 1 && order.equals(List.of("v1")));
    check("q2 formal-0 single-void empties stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);

    List<String> order2 = new ArrayList<>();
    V2 v2 = new V2(order2);
    F0 f02 = new F0(v2.self);
    Fiber f2 = q2start(f02.self, 2, 32);
    int s2 = Dispatcher.run(f2);
    check("q2 formal-0 two-void rejects invalid count status=" + s2 + " fault=" + f2.faultMessage(),
        s2 == Abi.FAULT && f2.raised == null
            && f2.faultMessage() != null && f2.faultMessage().contains("exactly 1"));
    check("q2 formal-0 two-void runs nothing", f02.calls == 0 && v2.calls == 0);
    check("q2 formal-0 two-void pushes nothing",
        f2.stackDepthRefs() == 1 && f2.stackDepthWords() == 0);
  }

  private static void helperFaults() {
    Fiber f = q2start(con42(), 1, 32);
    int status = Dispatcher.run(f);
    check("q2 DATA target faults", status == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("apply of void# to a non-function value"));
    check("q2 DATA target pushes nothing",
        f.stackDepthRefs() == 1 && f.stackDepthWords() == 0);

    Fiber f2 = q2start(con42(), 2, 32);
    int s2 = Dispatcher.run(f2);
    check("q2 DATA target two-void faults before pushing", s2 == Abi.FAULT
        && f2.faultMessage() != null && f2.faultMessage().contains("apply of void# to a non-function value"));
    check("q2 DATA target two-void leaves depth unchanged",
        f2.stackDepthRefs() == 1 && f2.stackDepthWords() == 0);

    List<String> order = new ArrayList<>();
    V1 v1 = new V1(order);
    Fiber f3 = q2start(v1.self, 0, 32);
    int s3 = Dispatcher.run(f3);
    check("q2 zero voids faults", s3 == Abi.FAULT
        && f3.faultMessage() != null && f3.faultMessage().contains("requires >= 1"));
    check("q2 zero voids runs nothing", v1.calls == 0 && order.isEmpty());
    check("q2 zero voids pushes nothing",
        f3.stackDepthRefs() == 1 && f3.stackDepthWords() == 0);

    Fiber f4 = q2start(null, 1, 32);
    int s4 = Dispatcher.run(f4);
    check("q2 null target faults", s4 == Abi.FAULT
        && f4.faultMessage() != null && f4.faultMessage().contains("non-function value: null"));
    check("q2 null target pushes nothing",
        f4.stackDepthRefs() == 1 && f4.stackDepthWords() == 0);
  }

  private static void helperOverflow() {
    List<String> order = new ArrayList<>();
    V2 v2 = new V2(order);
    Fiber tiny = q2start(v2.self, 2, 1);
    int s = Dispatcher.run(tiny);
    check("q2 two-void limit 1 rejects invalid count, not overflow status=" + s
        + " fault=" + tiny.faultMessage(),
        s == Abi.FAULT && tiny.raised == null
            && tiny.faultMessage() != null && tiny.faultMessage().contains("exactly 1"));
    check("q2 two-void limit 1 runs nothing", v2.calls == 0 && order.isEmpty());
    check("q2 two-void limit 1 pushes nothing",
        tiny.stackDepthRefs() == 1 && tiny.stackDepthWords() == 0);

    List<String> order2 = new ArrayList<>();
    V1 v1 = new V1(order2);
    ForceOnce force = new ForceOnce(v1.self, order2);
    Fiber fmax = q2start(new Thunk(force.self), Integer.MAX_VALUE, 32);
    int smax = Dispatcher.run(fmax);
    check("q2 MAX_VALUE thunk rejects invalid count status=" + smax + " fault=" + fmax.faultMessage(),
        smax == Abi.FAULT && fmax.raised == null
            && fmax.faultMessage() != null && fmax.faultMessage().contains("exactly 1"));
    check("q2 MAX_VALUE thunk runs nothing",
        force.calls == 0 && v1.calls == 0 && order2.isEmpty());
    check("q2 MAX_VALUE thunk pushes nothing",
        fmax.stackDepthRefs() == 1 && fmax.stackDepthWords() == 0);

    List<String> order3 = new ArrayList<>();
    V1 v1b = new V1(order3);
    Fiber fmax2 = q2start(v1b.self, Integer.MAX_VALUE, 32);
    int s3 = Dispatcher.run(fmax2);
    check("q2 MAX_VALUE bare rejects invalid count status=" + s3 + " fault=" + fmax2.faultMessage(),
        s3 == Abi.FAULT && fmax2.raised == null
            && fmax2.faultMessage() != null && fmax2.faultMessage().contains("exactly 1"));
    check("q2 MAX_VALUE bare runs nothing", v1b.calls == 0 && order3.isEmpty());
    check("q2 MAX_VALUE bare pushes nothing",
        fmax2.stackDepthRefs() == 1 && fmax2.stackDepthWords() == 0);

    List<String> order4 = new ArrayList<>();
    V1 v1c = new V1(order4);
    F0 f0 = new F0(v1c.self);
    Fiber fmax3 = q2start(f0.self, Integer.MAX_VALUE, 32);
    int s4 = Dispatcher.run(fmax3);
    check("q2 MAX_VALUE formal-0 rejects invalid count status=" + s4 + " fault=" + fmax3.faultMessage(),
        s4 == Abi.FAULT && fmax3.raised == null
            && fmax3.faultMessage() != null && fmax3.faultMessage().contains("exactly 1"));
    check("q2 MAX_VALUE formal-0 runs nothing", f0.calls == 0 && v1c.calls == 0 && order4.isEmpty());
    check("q2 MAX_VALUE formal-0 pushes nothing",
        fmax3.stackDepthRefs() == 1 && fmax3.stackDepthWords() == 0);
  }

  private static Con con42() {
    return Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {42}, new Object[0]);
  }

  private static final class Q2Call extends Code {
    private final Object target;
    private final int voids;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "q2call", 0, 0, 0, 0);

    Q2Call(Object target, int voids) {
      this.target = target;
      this.voids = voids;
    }

    @Override
    public int run(int label, Fiber f) {
      return Queue2VoidApply.applyVoids(f, target, voids);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class V1 extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "q2v1", 0, 0, 1, 0, 0);

    V1(List<String> order) {
      this.order = order;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      order.add("v1");
      f.r[0] = SENTINEL;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class V2 extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "q2v2", 0, 0, 2, 0, 0);

    V2(List<String> order) {
      this.order = order;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      order.add("v2");
      f.r[0] = SENTINEL;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class VCon extends Code {
    private final List<String> order;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "q2vcon", 0, 0, 1, 0, 0);

    VCon(List<String> order) {
      this.order = order;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      order.add("vcon");
      f.r[0] = con42();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Vr extends Code {
    private final List<String> order;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "q2vr", 0, 1, 2, 0, 0);

    Vr(List<String> order) {
      this.order = order;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      order.add("vr");
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class F0 extends Code {
    private final Info inner;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "q2f0", 0, 0, 0, 0, 0);

    F0(Info inner) {
      this.inner = inner;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = inner;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ForceOnce extends Code {
    private final Info target;
    private final List<String> order;
    int calls;
    private final Info self = Info.thunk(this, 0, "q2force");

    ForceOnce(Info target, List<String> order) {
      this.target = target;
      this.order = order;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      order.add("force");
      f.r[0] = target;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }

  private static void check(String name, boolean condition, String detail) {
    if (!condition) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
