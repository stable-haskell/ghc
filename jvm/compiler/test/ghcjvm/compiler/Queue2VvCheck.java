// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * UNKNOWN EXACT VV focused check (Goal 0024 revision 2026-10-19; ADR 0018
 * section 1): a function-valued reference UNKNOWN target applied to exactly
 * two zero-width actuals lowers V1 now through
 * {@code Queue2VoidApply.applyVoids(f, target, 1)} and V2 later through one
 * pushed marker-only {@code ApplyFrame.voidFrame}. Three-or-more all-void,
 * mixed, and non-reference shapes keep the owned refusal
 * ({@code Queue2VoidCheck} owns the three-void row; this file owns the
 * exact-two admission and every VV execution leg below).
 *
 * <p>Legs run through the compiled path only (no direct helper calls, no
 * Java loop, no two immediate apply calls): tail local, non-tail local
 * (case scrutinee, resumes to 7), two-global-voids (the CAF-mirror emission
 * shape with global actuals), top-level function-valued THUNK admission
 * (compile only; the runtime CAF value belongs to the {@code multi} case of
 * {@code tests/e2e/test_void_apply.py}), residual (formal-3 leaves
 * PAP arityLeft 1, nothing runs), overapplication (formal-1 saturates V1
 * now, the pushed V2 step faults non-function), retained PAP target,
 * thunk enter, async unwind through the VV region (uncaught identity, empty
 * stack), stack-limit reserve failure (STACK_OVERFLOW, nothing runs), and
 * the word-typed local target compile refusal. Block-park/wake across the
 * VV frame needs a scheduler harness and is owed there, not invented here.
 */
public final class Queue2VvCheck {
  private Queue2VvCheck() {}

  private static int checks;

  static final String REFUSAL = "unknown apply passes only zero-width arguments";

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("queue2-vv-");
    admissionLocal(work);
    admissionCaf(work);
    execTailGlobal(work);
    execTail(work);
    execNonTail(work);
    execResidual(work);
    execOverapp(work);
    execPap(work);
    execThunk(work);
    execAsync(work);
    execStackLimit(work);
    invalidWordTarget(work);
    System.out.println("Queue2VvCheck: " + checks + " checks passed");
  }

  // ------------------------------------------------------- VV admission truth

  private static void admissionLocal(Path work) throws Exception {
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVInline", 2, false))));
    assertAdmitted(files, "VVInline", "entry", "inline local two-void unknown apply");
    Info link = new Linker(files).link("VVInline", "entry", 3, List.of("lifted"), List.of("lifted"));
    check("inline local two-void unknown apply links", link != null, "");
  }

  private static void admissionCaf(Path work) throws Exception {
    // Top-level single-entry thunk applied to two global voids: admits and
    // lowers through the CAF mirror (unknownApplyVV over the CAF static).
    // Compile only: the runtime CAF value is the e2e multi case's getV2.
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, cafDoc("VVCaf"))));
    assertAdmitted(files, "VVCaf", "entry", "caf two-void unknown apply");
  }

  private static void execTailGlobal(Path work) throws Exception {
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, globalDoc("VVGlobal"))));
    assertAdmitted(files, "VVGlobal", "entry", "global two-void unknown apply");
    Info link = new Linker(files).link("VVGlobal", "entry", 1, List.of("lifted"), List.of("lifted"));
    check("global two-void unknown apply links", link != null, "");
    List<String> order = new ArrayList<>();
    V2f v = new V2f(order);
    Fiber f = vvStart(link, 32);
    f.r[0] = v.self;
    int status = Dispatcher.run(f);
    check("global two-void returns the void result status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == V2f.SENTINEL);
    check("global two-void runs the target once", v.calls == 1 && order.equals(List.of("v2")));
    check("global two-void empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void execTail(Path work) throws Exception {
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVTail", 2, false))));
    Info link = new Linker(files).link("VVTail", "entry", 3, List.of("lifted"), List.of("lifted"));
    List<String> order = new ArrayList<>();
    V2f v = new V2f(order);
    Fiber f = vvStart(link, 32);
    f.r[0] = v.self;
    int status = Dispatcher.run(f);
    check("vv tail returns the void result status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == V2f.SENTINEL);
    check("vv tail runs the target once", v.calls == 1 && order.equals(List.of("v2")));
    check("vv tail empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void execNonTail(Path work) throws Exception {
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVCase", 2, true))));
    Info link = new Linker(files).link("VVCase", "entry", 3, List.of("lifted"), List.of("int"));
    List<String> order = new ArrayList<>();
    V2f v = new V2f(order);
    Fiber f = vvStart(link, 32);
    f.r[0] = v.self;
    int status = Dispatcher.run(f);
    check("vv non-tail resumes to 7 status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.w[0] == 7);
    check("vv non-tail runs the target once", v.calls == 1 && order.equals(List.of("v2")));
    check("vv non-tail empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void execResidual(Path work) throws Exception {
    // Formal-3 target: V1 now leaves arityLeft 2, the pushed V2 step leaves
    // arityLeft 1; nothing runs.
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVRes", 2, false))));
    Info link = new Linker(files).link("VVRes", "entry", 3, List.of("lifted"), List.of("lifted"));
    List<String> order = new ArrayList<>();
    V3f v = new V3f(order);
    Fiber f = vvStart(link, 32);
    f.r[0] = v.self;
    int status = Dispatcher.run(f);
    check("vv formal-3 leaves residual PAP status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] instanceof Pap p && p.arityLeft == 1);
    check("vv formal-3 runs nothing", v.calls == 0 && order.isEmpty());
    check("vv formal-3 empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void execOverapp(Path work) throws Exception {
    // Formal-1 target: V1 now saturates and runs, then the pushed V2 step
    // applies the void result (a non-function value) and faults.
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVOver", 2, false))));
    Info link = new Linker(files).link("VVOver", "entry", 3, List.of("lifted"), List.of("lifted"));
    List<String> order = new ArrayList<>();
    V1f v = new V1f(order);
    Fiber f = vvStart(link, 32);
    f.r[0] = v.self;
    int status = Dispatcher.run(f);
    check("vv formal-1 overapplication faults non-function status=" + status
        + " fault=" + f.faultMessage(),
        status == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("non-function value"));
    check("vv formal-1 ran once before the fault", v.calls == 1 && order.equals(List.of("v1")));
    check("vv formal-1 fault leaves only the stop frame",
        f.stackDepthRefs() == 1 && f.stackDepthWords() == 0);
  }

  private static void execPap(Path work) throws Exception {
    // Retained reference target: a PAP of a formal-2 saturates through the
    // pushed V2 step and runs once.
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVPap", 2, false))));
    Info link = new Linker(files).link("VVPap", "entry", 3, List.of("lifted"), List.of("lifted"));
    List<String> order = new ArrayList<>();
    V2f v = new V2f(order);
    Fiber f = vvStart(link, 32);
    f.r[0] = Pap.ofFunction(v.self);
    int status = Dispatcher.run(f);
    check("vv PAP target returns the void result status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == V2f.SENTINEL);
    check("vv PAP target runs once", v.calls == 1 && order.equals(List.of("v2")));
    check("vv PAP target empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void execThunk(Path work) throws Exception {
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVThunk", 2, false))));
    Info link = new Linker(files).link("VVThunk", "entry", 3, List.of("lifted"), List.of("lifted"));
    List<String> order = new ArrayList<>();
    V2f v = new V2f(order);
    ForceOnce2 force = new ForceOnce2(v.self, order);
    Fiber f = vvStart(link, 32);
    f.r[0] = new Thunk(force.self);
    int status = Dispatcher.run(f);
    check("vv thunk forces then saturates status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == V2f.SENTINEL);
    check("vv thunk forces once then runs",
        force.calls == 1 && v.calls == 1 && order.equals(List.of("force", "v2")));
    check("vv thunk empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void execAsync(Path work) throws Exception {
    // The raising formal-2 runs once through the pushed V2 step, then the
    // raise unwinds through the saved continuation to uncaught: the
    // exception identity survives and the stack empties.
    Map<String, byte[]> files = Main.compile(List.of(writeDoc(work, localDoc("VVRaise", 2, true))));
    Info link = new Linker(files).link("VVRaise", "entry", 3, List.of("lifted"), List.of("int"));
    HsException kill = new HsException(HsException.USER, "vv-raise");
    List<String> order = new ArrayList<>();
    RaisingV2 v = new RaisingV2(order, kill);
    Fiber f = vvStart(link, 32);
    f.r[0] = v.self;
    int status = Dispatcher.run(f);
    check("vv raise unwinds to uncaught status=" + status + " fault=" + f.faultMessage(),
        status == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains("uncaught"));
    check("vv raise keeps the exception identity", f.raised == kill);
    check("vv raise ran the target once", v.calls == 1 && order.equals(List.of("raise")));
    check("vv raise empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void execStackLimit(Path work) throws Exception {
    // The VV reserve(0,1) fails under a one-slot limit exactly like the
    // single-void reserve: STACK_OVERFLOW, nothing runs, stack unwinds.
    Map<String, byte[]> tailFiles = Main.compile(List.of(writeDoc(work, localDoc("VVLimT", 2, false))));
    Info tailLink = new Linker(tailFiles).link("VVLimT", "entry", 3, List.of("lifted"), List.of("lifted"));
    List<String> orderT = new ArrayList<>();
    V2f vt = new V2f(orderT);
    Fiber ft = vvStart(tailLink, 1);
    ft.r[0] = vt.self;
    int st = Dispatcher.run(ft);
    check("vv tail limit 1 raises stack overflow status=" + st + " fault=" + ft.faultMessage(),
        st == Abi.FAULT && ft.raised != null
            && HsException.STACK_OVERFLOW.equals(ft.raised.tag()));
    check("vv tail limit 1 runs nothing", vt.calls == 0 && orderT.isEmpty());
    check("vv tail limit 1 unwinds the stack",
        ft.stackDepthRefs() == 0 && ft.stackDepthWords() == 0);

    Map<String, byte[]> caseFiles = Main.compile(List.of(writeDoc(work, localDoc("VVLimC", 2, true))));
    Info caseLink = new Linker(caseFiles).link("VVLimC", "entry", 3, List.of("lifted"), List.of("int"));
    List<String> orderC = new ArrayList<>();
    V2f vc = new V2f(orderC);
    Fiber fc = vvStart(caseLink, 1);
    fc.r[0] = vc.self;
    int sc = Dispatcher.run(fc);
    check("vv non-tail limit 1 raises stack overflow status=" + sc + " fault=" + fc.faultMessage(),
        sc == Abi.FAULT && fc.raised != null
            && HsException.STACK_OVERFLOW.equals(fc.raised.tag()));
    check("vv non-tail limit 1 runs nothing", vc.calls == 0 && orderC.isEmpty());
    check("vv non-tail limit 1 unwinds the stack",
        fc.stackDepthRefs() == 0 && fc.stackDepthWords() == 0);
  }

  private static void invalidWordTarget(Path work) throws Exception {
    // A word-typed local is not a function-valued reference: the compile
    // fails closed with the owned refusal.
    try {
      Main.compile(List.of(writeDoc(work, wordDoc("VVWord"))));
      check("word-typed local target with VV refused", false, "compiled");
    } catch (Codegen.Failure failed) {
      check("word-typed local target with VV refused",
          failed.getMessage() != null && failed.getMessage().contains(REFUSAL),
          String.valueOf(failed.getMessage()));
    }
  }

  // ------------------------------------------------------------- documents

  private static Fiber vvStart(Info entry, int limit) {
    Fiber f = new Fiber(1000, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    return f;
  }

  private static void assertAdmitted(
      Map<String, byte[]> files, String expectedModule, String binding, String what) throws Exception {
    Map<String, Object> row = selectUnique(files, expectedModule, binding, what);
    check(what + " admits " + binding,
        "function".equals(row.get("kind")), Json.render(row));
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

  private static Map<String, Object> localId(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> globalId(String module, String name) {
    return Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }

  private static Map<String, Object> globalVoid(String module, String name) {
    return Map.of("var", globalId(module, name));
  }

  /** Tail (or non-tail case, resumes to 7) entry applying local th to two local voids. */
  private static Map<String, Object> localDoc(String module, int voids, boolean nonTail) {
    List<Object> formals = new ArrayList<>();
    formals.add(Map.of("id", localId("th"), "reps", List.of("lifted")));
    List<Object> actuals = new ArrayList<>();
    for (int i = 0; i < voids; i++) {
      String s = "s" + (i + 1);
      formals.add(Map.of("id", localId(s), "reps", List.of()));
      actuals.add(Map.of("var", localId(s)));
    }
    Map<String, Object> app = Map.of("e", "app", "fun", localId("th"), "args", actuals);
    Object body = app;
    Object results = List.of("lifted");
    if (nonTail) {
      body = Map.of("e", "case", "scrut", app,
          "binder", Map.of("id", localId("w"), "reps", List.of("lifted")),
          "alt_type", Map.of("t", "poly"),
          "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
              "rhs", Map.of("e", "lit", "lit", Map.of("l", "number", "type", "int", "value", "7")))));
      results = List.of("int");
    }
    return docWith(module, formals, body, results, List.of(), List.of(), List.of());
  }

  /** Entry applying local th to two global voids (the CAF-mirror emission shape). */
  private static Map<String, Object> globalDoc(String module) {
    List<Object> formals = List.of(Map.of("id", localId("th"), "reps", List.of("lifted")));
    Map<String, Object> app = Map.of("e", "app", "fun", localId("th"), "args",
        List.of(globalVoid("QVoidPrim", "void#"), globalVoid("QVoidPrim", "void#")));
    return docWith(module, formals, app, List.of("lifted"), List.of(voidExternal()), List.of(), List.of());
  }

  /**
   * Top-level single-entry thunk applied to two global voids: the CAF-mirror
   * admission shape. The thunk body is a known call (verified THUNK-body
   * shape); only admission/lowering is asserted here.
   */
  private static Map<String, Object> cafDoc(String module) {
    Map<String, Object> conFalse = Map.of("entity", "constructor", "module", "GHC.Internal.Types",
        "name", "False", "ns", "d", "unit", "ghc-internal");
    Map<String, Object> tyBool = Map.of("entity", "tycon", "module", "GHC.Internal.Types",
        "name", "Bool", "ns", "t", "unit", "ghc-internal");
    List<Object> constructors = List.of(Map.of("field_reps", List.of(), "id", conFalse,
        "rep_arity", 0, "tag", 1, "tycon", tyBool));
    List<Object> tycons = List.of(Map.of(
        "constructors", List.of(Map.of("id", conFalse, "tag", 1)), "id", tyBool));
    Map<String, Object> myfun = bindTop(module, "myfun", List.of("lifted"),
        Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(),
            "args", List.of(Map.of("id", localId("s"), "reps", List.of())),
            "body", Map.of("e", "con", "con", conFalse, "arg_reps", List.of(), "args", List.of()),
            "type_reps", List.of("lifted")));
    Map<String, Object> mycaf = bindTop(module, "mycaf", List.of("lifted"),
        Map.of("kind", "closure", "update", "single-entry", "ccs", "dont-care", "free", List.of(),
            "args", List.of(),
            "body", Map.of("e", "app", "fun", globalId(module, "myfun"), "args",
                List.of(globalVoid("QVoidPrim", "void#"))),
            "type_reps", List.of("lifted")));
    List<Object> formals = List.of(
        Map.of("id", localId("s1"), "reps", List.of()),
        Map.of("id", localId("s2"), "reps", List.of()));
    Map<String, Object> entry = bindTop(module, "entry", List.of("lifted"),
        Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(),
            "args", formals,
            "body", Map.of("e", "app", "fun", globalId(module, "mycaf"), "args",
                List.of(globalVoid("QVoidPrim", "void#"), globalVoid("QVoidPrim", "void#"))),
            "type_reps", List.of("lifted")));
    Map<String, Object> doc = docWithBindings(module,
        List.of(myfun, mycaf, entry), List.of(voidExternal()), constructors, tycons);
    return doc;
  }

  /** Entry applying a word-typed local to two local voids: must fail closed. */
  private static Map<String, Object> wordDoc(String module) {
    List<Object> formals = new ArrayList<>();
    formals.add(Map.of("id", localId("th"), "reps", List.of("word")));
    List<Object> actuals = new ArrayList<>();
    for (int i = 1; i <= 2; i++) {
      String s = "s" + i;
      formals.add(Map.of("id", localId(s), "reps", List.of()));
      actuals.add(Map.of("var", localId(s)));
    }
    Map<String, Object> app = Map.of("e", "app", "fun", localId("th"), "args", actuals);
    return docWith(module, formals, app, List.of("lifted"), List.of(), List.of(), List.of());
  }

  private static Map<String, Object> voidExternal() {
    return Map.of("arity", 0, "details", "other",
        "id", globalId("QVoidPrim", "void#"), "lf", "absent", "reps", List.of());
  }

  private static Map<String, Object> bindTop(
      String module, String name, Object binderReps, Map<String, Object> rhs) {
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder", Map.of("id", globalId(module, name),
            "reps", binderReps, "exported", !"myfun".equals(name) && !"mycaf".equals(name)),
            "rhs", rhs)));
  }

  private static Map<String, Object> docWith(String module, List<Object> formals, Object body,
      Object results, List<Object> externals, List<Object> constructors, List<Object> tycons) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure",
        "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals, "body", body));
    rhs.put("type_reps", results);
    return docWithBindings(module,
        List.of(Map.of("kind", "bind", "rec", false, "binds",
            List.of(Map.of("binder", Map.of("id", globalId(module, "entry"),
                "reps", List.of("lifted"), "exported", true),
                "rhs", rhs)))),
        externals, constructors, tycons);
  }

  private static Map<String, Object> docWithBindings(String module, List<Object> bindings,
      List<Object> externals, List<Object> constructors, List<Object> tycons) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "queue2-vv-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", constructors), Map.entry("tycons", tycons),
        Map.entry("externals", externals));
  }

  // ------------------------------------------------------------- test values

  private static final class V2f extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "vvv2", 0, 0, 2, 0, 0);

    V2f(List<String> order) {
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

  private static final class V3f extends Code {
    private final List<String> order;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "vvv3", 0, 0, 3, 0, 0);

    V3f(List<String> order) {
      this.order = order;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      order.add("v3");
      f.r[0] = new Object();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class V1f extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "vvv1", 0, 0, 1, 0, 0);

    V1f(List<String> order) {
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

  private static final class RaisingV2 extends Code {
    private final List<String> order;
    private final HsException kill;
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "vvraise", 0, 0, 2, 0, 0);

    RaisingV2(List<String> order, HsException kill) {
      this.order = order;
      this.kill = kill;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      order.add("raise");
      return f.raise(kill);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ForceOnce2 extends Code {
    private final Info target;
    private final List<String> order;
    int calls;
    private final Info self = Info.thunk(this, 0, "vvforce");

    ForceOnce2(Info target, List<String> order) {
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
