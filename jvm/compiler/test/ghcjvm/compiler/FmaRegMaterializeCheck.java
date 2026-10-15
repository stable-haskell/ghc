// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * FMA pressure regression for the {@code Codegen.materialize} RETURN fallback
 * (Goal 0028, same FP lineage as the fma601 ds#63 refusal).
 *
 * <p>Contract under test: {@code materialize} measures result lanes and free
 * lanes BEFORE allocating a block. Results alone must fit the 64/bank ABI
 * (hard refusal otherwise, unchanged). A result set that fits but whose
 * COMBINED result+capture width exceeds 64/bank rides the existing explicit
 * {@code RETURN_POINT} prologue ({@code pushReturnFrameIfNeeded} captures the
 * free variables once; branches deliver ONLY the result via {@code RETURN})
 * instead of a {@code JOIN} block. A combined width of 64 or less keeps the
 * current JOIN path.
 *
 * <p>Shapes (synthetic, minimal Admission surface: nested prim/alg/poly
 * cases over variables, literal and constructor leaves):
 *
 * <ul>
 *   <li>W-TAIL / W-NONTAIL: 1 word result + 64 true-free word lanes (the
 *       exact ds#63 geometry: incoming 1W0R, payload 64W0R). Refused before
 *       the fix with the current capacity bytes; admitted after.
 *   <li>R-TAIL / R-NONTAIL: 1 ref result + 64 true-free ref lanes. Same
 *       red-then-green expectation on the REF bank.
 *   <li>W-FAST64 / R-FAST64: 1 result + 63 free = 64 combined. Admitted via
 *       JOIN before and after (structural markers pin the fast path).
 *   <li>RESULTS65: 65 results, 0 free. Refused before and after with the
 *       unchanged capacity bytes (preserved refusal).
 *   <li>SMALL-STACK: the admitted overcombined program faults cleanly with
 *       {@code stack limit exceeded} on a 16-slot fiber (bounded capture),
 *       while the 64-total JOIN program still completes on the same fiber.
 * </ul>
 *
 * <p>Every admitted program also executes: each outer branch returns a boxed
 * N-tuple of ALL free lanes (forward on one branch, reversed on the other),
 * so a dropped or reordered capture fails the lane comparison. Every run
 * asserts an empty explicit stack afterwards (balanced push/pop, no leak).
 */
public final class FmaRegMaterializeCheck {
  private FmaRegMaterializeCheck() {}

  private static int checks;
  private static int failures;

  /** The current capacity refusal bytes (pre-fix behavior, pinned verbatim). */
  private static final String NEEDLE =
      "needs more than 64 registers per lane for its arguments and free variables";

  /** Emitted only by the materialize JOIN path (block name in class bytes). */
  private static final String JOIN_MARK = "<continuation of ";

  /** Emitted only by the explicit return-block prologue (block name). */
  private static final String RETURN_MARK = "<return to ";

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + name + (detail == null ? "" : ": " + detail));
      return;
    }
    System.out.println("ok " + name);
  }

  // ------------------------------------------------------------- JSON synth

  private static Map<String, Object> lid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> gid(String module, String name) {
    return Map.of(
        "entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }

  private static Map<String, Object> cid(String module, String name) {
    return Map.of(
        "entity", "constructor", "unit", "main", "module", module, "ns", "d", "name", name);
  }

  private static Map<String, Object> tid(String module, String name) {
    return Map.of(
        "entity", "tycon", "unit", "main", "module", module, "ns", "t", "name", name);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", lid(name));
  }

  /** A variable in expression (scrutinee) position: a nullary local app. */
  private static Map<String, Object> use(String name) {
    return Map.of("e", "app", "fun", lid(name), "args", List.of());
  }

  private static Map<String, Object> number(long n) {
    return Map.of("lit", Map.of("l", "number", "type", "int", "value", Long.toString(n)));
  }

  private static Map<String, Object> litE(long n) {
    return Map.of("e", "lit", "lit", Map.of("l", "number", "type", "int", "value", Long.toString(n)));
  }

  private static Map<String, Object> binder(String name, List<String> reps) {
    return Map.of("id", lid(name), "reps", reps);
  }

  private static Map<String, Object> kase(
      Object scrut, Map<String, Object> binder, Map<String, Object> altType, List<?> alts) {
    return Map.of(
        "e", "case", "scrut", scrut, "binder", binder, "alt_type", altType, "alts", alts);
  }

  private static Map<String, Object> defAlt(Object rhs) {
    return Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", rhs);
  }

  private static Map<String, Object> litAlt(long v, Object rhs) {
    return Map.of(
        "con",
        Map.of("c", "lit", "lit", Map.of("l", "number", "type", "int", "value", Long.toString(v))),
        "binders",
        List.of(),
        "rhs",
        rhs);
  }

  private static Map<String, Object> dataAlt(Map<String, Object> con, List<?> binders, Object rhs) {
    return Map.of("con", Map.of("c", "data", "con", con), "binders", binders, "rhs", rhs);
  }

  private static Map<String, Object> conE(Map<String, Object> con, List<?> args) {
    return Map.of("e", "con", "con", con, "args", args, "arg_reps", List.of());
  }

  private static Map<String, Object> binding(
      String module, String name, List<?> formals, Object body, List<String> typeReps) {
    Map<String, Object> rhs = new LinkedHashMap<>(
        Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(),
            "args", formals, "body", body));
    rhs.put("type_reps", typeReps);
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder",
            Map.of("id", gid(module, name), "reps", List.of("lifted"), "exported", true), "rhs",
            rhs)));
  }

  private static Map<String, Object> ctor(
      String module, String name, String tycon, int tag, int repArity, List<String> fieldReps,
      String unboxed) {
    Map<String, Object> out = new LinkedHashMap<>();
    out.put("id", cid(module, name));
    out.put("tycon", tid(module, tycon));
    out.put("tag", tag);
    out.put("rep_arity", repArity);
    if (fieldReps != null) {
      out.put("field_reps", fieldReps);
    }
    if (unboxed != null) {
      out.put("unboxed", unboxed);
    }
    return out;
  }

  private static Map<String, Object> document(
      String module, List<Object> bindings, List<Object> constructors) {
    return Map.ofEntries(
        Map.entry("format", "jstg"),
        Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "fmareg-check")),
        Map.entry("profile",
            Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
                "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry(
            "interface", Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())),
        Map.entry("opt", "-O1"),
        Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()),
        Map.entry("bindings", bindings),
        Map.entry("constructors", constructors),
        Map.entry("tycons", List.of()),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc)
      throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static String manifestOf(Map<String, byte[]> entries, String module) {
    byte[] raw = entries.get("hs/main/" + module + ".link.json");
    return raw == null ? "<no manifest>" : new String(raw, StandardCharsets.UTF_8);
  }

  private static boolean classBytesContain(Map<String, byte[]> entries, String needle) {
    byte[] mark = needle.getBytes(StandardCharsets.US_ASCII);
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (!e.getKey().endsWith(".class")) {
        continue;
      }
      if (indexOf(e.getValue(), mark) >= 0) {
        return true;
      }
    }
    return false;
  }

  private static int indexOf(byte[] hay, byte[] mark) {
    outer:
    for (int i = 0; i + mark.length <= hay.length; i++) {
      for (int j = 0; j < mark.length; j++) {
        if (hay[i + j] != mark[j]) {
          continue outer;
        }
      }
      return i;
    }
    return -1;
  }

  private static List<String> intReps(int n) {
    List<String> reps = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      reps.add("int");
    }
    return List.copyOf(reps);
  }

  private static List<String> liftedReps(int n) {
    List<String> reps = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      reps.add("lifted");
    }
    return List.copyOf(reps);
  }

  // ------------------------------------------------------- fixture documents

  private static List<Object> wordFormals(int n) {
    List<Object> formals = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      formals.add(binder("f" + i, List.of("int")));
    }
    return List.copyOf(formals);
  }

  private static List<Object> refFormals(int n) {
    List<Object> formals = new ArrayList<>(n + 1);
    formals.add(binder("sel", List.of("int")));
    for (int i = 0; i < n; i++) {
      formals.add(binder("g" + i, List.of("lifted")));
    }
    return List.copyOf(formals);
  }

  private static List<Object> varRefs(String prefix, int n, boolean forward) {
    List<Object> refs = new ArrayList<>(n);
    for (int k = 0; k < n; k++) {
      refs.add(var(prefix + (forward ? k : n - 1 - k)));
    }
    return List.copyOf(refs);
  }

  /**
   * WORD nested body: {@code case (case f0 of {0 -> 7; _ -> 8}) of o
   * {7 -> TupW(f...); _ -> TupW(rev)}}. The outer binder is 1 word; the
   * branches use all {@code n} free word lanes.
   */
  private static Object wordNestedBody(String module, int n) {
    Object inner = kase(use("f0"), binder("ds", List.of("int")), Map.of("t", "prim", "rep", "int"),
        List.of(litAlt(0, litE(7)), defAlt(litE(8))));
    Map<String, Object> tup = cid(module, "TupW");
    return kase(inner, binder("o", List.of("int")), Map.of("t", "prim", "rep", "int"),
        List.of(litAlt(7, conE(tup, varRefs("f", n, true))),
            defAlt(conE(tup, varRefs("f", n, false)))));
  }

  /**
   * REF nested body: {@code case (case sel of {0 -> ConA; _ -> ConB}) of o
   * {ConA -> TupR(g...); _ -> TupR(rev)}}. The outer binder is 1 ref; the
   * branches use all {@code n} free ref lanes.
   */
  private static Object refNestedBody(String module, int n) {
    Object inner = kase(use("sel"), binder("ds", List.of("int")),
        Map.of("t", "prim", "rep", "int"),
        List.of(litAlt(0, conE(cid(module, "ConA"), List.of())),
            defAlt(conE(cid(module, "ConB"), List.of()))));
    Map<String, Object> tup = cid(module, "TupR");
    return kase(inner, binder("o", List.of("lifted")),
        Map.of("t", "alg", "tycon", tid(module, "DrvT")),
        List.of(dataAlt(cid(module, "ConA"), List.of(), conE(tup, varRefs("g", n, true))),
            defAlt(conE(tup, varRefs("g", n, false)))));
  }

  /** Nontail wrap: scrutinize the nested body under a further case. */
  private static Object polyWrap(String module, Object nested) {
    return kase(nested, binder("w", List.of("lifted")), Map.of("t", "poly"),
        List.of(defAlt(conE(cid(module, "SoloR"), List.of(var("w"))))));
  }

  private static Map<String, Object> wordDoc(String module, int n, boolean nontail) {
    Object body = wordNestedBody(module, n);
    List<Object> ctors = new ArrayList<>();
    ctors.add(ctor(module, "TupW", "TupWT", 1, n, intReps(n), null));
    if (nontail) {
      body = polyWrap(module, body);
      ctors.add(ctor(module, "SoloR", "SoloRT", 1, 1, List.of("lifted"), null));
    }
    return document(module,
        List.of(binding(module, "entry", wordFormals(n), body, List.of("lifted"))),
        List.copyOf(ctors));
  }

  private static Map<String, Object> refDoc(String module, int n, boolean nontail) {
    Object body = refNestedBody(module, n);
    List<Object> ctors = new ArrayList<>();
    ctors.add(ctor(module, "ConA", "DrvT", 1, 0, List.of(), null));
    ctors.add(ctor(module, "ConB", "DrvT", 2, 0, List.of(), null));
    ctors.add(ctor(module, "TupR", "TupRT", 1, n, liftedReps(n), null));
    if (nontail) {
      body = polyWrap(module, body);
      ctors.add(ctor(module, "SoloR", "SoloRT", 1, 1, List.of("lifted"), null));
    }
    return document(module,
        List.of(binding(module, "entry", refFormals(n), body, List.of("lifted"))),
        List.copyOf(ctors));
  }

  /**
   * RESULTS65: 65 results, 0 free. The outer multi case binds 65 word lanes;
   * the inner branches deliver an unboxed 65-tuple of literals. Never
   * executed (refused in {@code materialize} before any branch compiles);
   * the literal leaves exist only so Admission walks a well-formed doc.
   */
  private static Map<String, Object> results65Doc(String module) {
    List<Object> fwd = new ArrayList<>(65);
    List<Object> rev = new ArrayList<>(65);
    for (int i = 0; i < 65; i++) {
      fwd.add(number(i));
      rev.add(number(64 - i));
    }
    Map<String, Object> tup = cid(module, "TupU65");
    Object inner = kase(use("sel"), binder("ds", List.of("int")),
        Map.of("t", "prim", "rep", "int"),
        List.of(litAlt(0, conE(tup, List.copyOf(fwd))), defAlt(conE(tup, List.copyOf(rev)))));
    List<Object> binders = new ArrayList<>(65);
    for (int i = 0; i < 65; i++) {
      binders.add(binder("b" + i, List.of("int")));
    }
    Object outer = kase(inner, binder("zb", List.of("int")), Map.of("t", "multi", "arity", 65),
        List.of(dataAlt(tup, List.copyOf(binders), litE(0))));
    return document(module,
        List.of(binding(module, "entry", List.of(binder("sel", List.of("int"))), outer,
            List.of("int"))),
        List.of(ctor(module, "TupU65", "TupUT", 1, 65, null, "tuple")));
  }

  // ------------------------------------------------------------ link + exec

  private record Linked(String module, Map<String, byte[]> entries, Info entry) {}

  /**
   * Link expecting success. On refusal, prints the EXACT refusal bytes,
   * pins the current capacity needle, and records the red gate as failed.
   */
  private static Linked linkOrRed(
      Path work, String suite, String module, Map<String, Object> doc, int arity,
      List<String> argReps, List<String> resultReps) {
    Map<String, byte[]> entries;
    try {
      entries = compile(work, module, doc);
    } catch (Exception e) {
      check(suite + " compiles", false, e.toString());
      return null;
    }
    try {
      Info entry = new Linker(entries).link(module, "entry", arity, argReps, resultReps);
      check(suite + " admits", true, null);
      return new Linked(module, entries, entry);
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      String msg = String.valueOf(e.getMessage());
      System.out.println("--- " + suite + " refusal bytes (manifest) ---");
      System.out.println(manifestOf(entries, module));
      System.out.println("--- " + suite + " refusal bytes (link) ---");
      System.out.println(msg);
      System.out.println("--- end refusal bytes ---");
      check(suite + " refusal is the capacity needle", msg.contains(NEEDLE), msg);
      check(suite + " admits", false, "RED: " + msg);
      return null;
    }
  }

  private static void markersReturn(String suite, Map<String, byte[]> entries) {
    boolean join = classBytesContain(entries, JOIN_MARK);
    boolean ret = classBytesContain(entries, RETURN_MARK);
    check(suite + " takes the RETURN fallback", ret && !join,
        "join=" + join + " return=" + ret);
  }

  /**
   * Nontail structural pin: the overcombined continuation (inner binder
   * {@code ds}) rides RETURN, never JOIN; the nested 1-lane continuation
   * (outer binder {@code o}, re-materialized inside the return block) keeps
   * its small JOIN.
   */
  private static void markersReturnNonTail(String suite, Map<String, byte[]> entries) {
    boolean ret = classBytesContain(entries, RETURN_MARK);
    boolean dsJoin = classBytesContain(entries, JOIN_MARK + "ds");
    boolean oJoin = classBytesContain(entries, JOIN_MARK + "o");
    check(suite + " takes the RETURN fallback (nested JOIN kept)", ret && !dsJoin && oJoin,
        "return=" + ret + " dsJoin=" + dsJoin + " oJoin=" + oJoin);
  }

  private static void markersJoin(String suite, Map<String, byte[]> entries) {
    boolean join = classBytesContain(entries, JOIN_MARK);
    boolean ret = classBytesContain(entries, RETURN_MARK);
    check(suite + " stays on the JOIN fast path", join && !ret,
        "join=" + join + " return=" + ret);
  }

  private static Fiber freshFiber(int stackLimit) {
    Fiber f = new Fiber(1000, stackLimit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Unwrap the SoloR box of the nontail wrap, or return the value itself. */
  private static Object unwrap(Object v, boolean nontail) {
    if (!nontail) {
      return v;
    }
    if (!(v instanceof Con.R1 box) || box.tag() != 1) {
      return v;
    }
    return box.r0;
  }

  private static void runWord(
      String suite, Info entry, int n, boolean nontail, long f0val, boolean forward) {
    Fiber f = freshFiber(1 << 20);
    for (int i = 0; i < n; i++) {
      f.w[i] = i == 0 ? f0val : i;
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    String tag = suite + " f0=" + f0val;
    if (status != Abi.DONE || f.faultMessage() != null) {
      check(tag + " completes", false,
          "status=" + status + " fault=" + f.faultMessage() + " " + f.summary());
      return;
    }
    check(tag + " completes", true, null);
    Object v = unwrap(f.r[0], nontail);
    if (!(v instanceof Con.ConN tup) || tup.tag() != 1) {
      check(tag + " delivers TupW", false, String.valueOf(f.r[0]));
      return;
    }
    check(tag + " delivers TupW", true, null);
    boolean lanes = true;
    String bad = null;
    for (int i = 0; i < n; i++) {
      int src = forward ? i : n - 1 - i;
      long want = src == 0 ? f0val : src;
      if (tup.w(i) != want) {
        lanes = false;
        bad = "lane " + i + ": got " + tup.w(i) + " want " + want;
        break;
      }
    }
    check(tag + " lanes " + (forward ? "forward" : "reversed"), lanes, bad);
    check(tag + " empties the explicit stack",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
        "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
  }

  private static void runRef(
      String suite, Info entry, List<Object> payloads, boolean nontail, long sel,
      boolean forward) {
    int n = payloads.size();
    Fiber f = freshFiber(1 << 20);
    f.w[0] = sel;
    for (int i = 0; i < n; i++) {
      f.r[i] = payloads.get(i);
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    String tag = suite + " sel=" + sel;
    if (status != Abi.DONE || f.faultMessage() != null) {
      check(tag + " completes", false,
          "status=" + status + " fault=" + f.faultMessage() + " " + f.summary());
      return;
    }
    check(tag + " completes", true, null);
    Object v = unwrap(f.r[0], nontail);
    if (!(v instanceof Con.ConN tup) || tup.tag() != 1) {
      check(tag + " delivers TupR", false, String.valueOf(f.r[0]));
      return;
    }
    check(tag + " delivers TupR", true, null);
    boolean lanes = true;
    String bad = null;
    for (int i = 0; i < n; i++) {
      Object want = payloads.get(forward ? i : n - 1 - i);
      if (tup.r(i) != want) {
        lanes = false;
        bad = "lane " + i + ": identity mismatch";
        break;
      }
    }
    check(tag + " lanes " + (forward ? "forward" : "reversed"), lanes, bad);
    check(tag + " empties the explicit stack",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
        "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
  }

  private static List<Object> payloads(int n) {
    List<Object> out = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      out.add(Long.valueOf(1000 + i));
    }
    return List.copyOf(out);
  }

  // ---------------------------------------------------------------- suites

  private static Linked wordTail(Path work) {
    Linked linked = linkOrRed(work, "w-tail", "FmaRegWordTail", wordDoc("FmaRegWordTail", 64, false),
        64, intReps(64), List.of("lifted"));
    if (linked == null) {
      return null;
    }
    markersReturn("w-tail", linked.entries());
    runWord("w-tail", linked.entry(), 64, false, 0, true);
    runWord("w-tail", linked.entry(), 64, false, 5, false);
    return linked;
  }

  private static void wordNonTail(Path work) {
    Linked linked = linkOrRed(work, "w-nontail", "FmaRegWordNonTail",
        wordDoc("FmaRegWordNonTail", 64, true), 64, intReps(64), List.of("lifted"));
    if (linked == null) {
      return;
    }
    markersReturnNonTail("w-nontail", linked.entries());
    runWord("w-nontail", linked.entry(), 64, true, 0, true);
    runWord("w-nontail", linked.entry(), 64, true, 5, false);
  }

  private static void refTail(Path work) {
    List<String> args = new ArrayList<>(65);
    args.add("int");
    args.addAll(liftedReps(64));
    Linked linked = linkOrRed(work, "r-tail", "FmaRegRefTail", refDoc("FmaRegRefTail", 64, false),
        65, List.copyOf(args), List.of("lifted"));
    if (linked == null) {
      return;
    }
    markersReturn("r-tail", linked.entries());
    List<Object> pay = payloads(64);
    runRef("r-tail", linked.entry(), pay, false, 0, true);
    runRef("r-tail", linked.entry(), pay, false, 1, false);
  }

  private static void refNonTail(Path work) {
    List<String> args = new ArrayList<>(65);
    args.add("int");
    args.addAll(liftedReps(64));
    Linked linked = linkOrRed(work, "r-nontail", "FmaRegRefNonTail",
        refDoc("FmaRegRefNonTail", 64, true), 65, List.copyOf(args), List.of("lifted"));
    if (linked == null) {
      return;
    }
    markersReturnNonTail("r-nontail", linked.entries());
    List<Object> pay = payloads(64);
    runRef("r-nontail", linked.entry(), pay, true, 0, true);
    runRef("r-nontail", linked.entry(), pay, true, 1, false);
  }

  private static Linked wordFast(Path work) {
    Linked linked = linkOrRed(work, "w-fast64", "FmaRegWordFast64",
        wordDoc("FmaRegWordFast64", 63, false), 63, intReps(63), List.of("lifted"));
    if (linked == null) {
      return null;
    }
    markersJoin("w-fast64", linked.entries());
    runWord("w-fast64", linked.entry(), 63, false, 0, true);
    runWord("w-fast64", linked.entry(), 63, false, 9, false);
    return linked;
  }

  private static void refFast(Path work) {
    List<String> args = new ArrayList<>(64);
    args.add("int");
    args.addAll(liftedReps(63));
    Linked linked = linkOrRed(work, "r-fast64", "FmaRegRefFast64",
        refDoc("FmaRegRefFast64", 63, false), 64, List.copyOf(args), List.of("lifted"));
    if (linked == null) {
      return;
    }
    markersJoin("r-fast64", linked.entries());
    List<Object> pay = payloads(63);
    runRef("r-fast64", linked.entry(), pay, false, 0, true);
    runRef("r-fast64", linked.entry(), pay, false, 1, false);
  }

  private static void results65(Path work) {
    Map<String, byte[]> entries;
    try {
      entries = compile(work, "FmaRegResults65", results65Doc("FmaRegResults65"));
    } catch (Exception e) {
      check("results65 compiles", false, e.toString());
      return;
    }
    String manifest = manifestOf(entries, "FmaRegResults65");
    try {
      new Linker(entries).link("FmaRegResults65", "entry", 1, List.of("int"), List.of("int"));
      check("results65 still refused", false, "linked, want refusal; manifest=" + manifest);
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      String msg = String.valueOf(e.getMessage());
      System.out.println("--- results65 refusal bytes (link) ---");
      System.out.println(msg);
      System.out.println("--- end refusal bytes ---");
      check("results65 still refused", msg.contains(NEEDLE), msg);
      check("results65 manifest records the needle", manifest.contains(NEEDLE), manifest);
    }
  }

  /**
   * Bounded capture: the 64-total JOIN program completes on a 16-slot fiber
   * (it pushes nothing), while the overcombined RETURN program faults cleanly
   * with {@code stack limit exceeded} (no hang, no JVM stack overflow, no
   * unbounded growth). Runs only once the overcombined program links.
   */
  private static void smallStack(Linked over, Linked fast) {
    if (over == null || fast == null) {
      System.out.println("SKIP small-stack (needs admission; post-fix only)");
      return;
    }
    try {
      Fiber f = new Fiber(1000, 16, true);
      f.pushInfo(Stop.frame(0, 1));
      for (int i = 0; i < 63; i++) {
        f.w[i] = i;
      }
      f.next = fast.entry();
      int status = Dispatcher.run(f);
      check("small-stack join-64 completes", status == Abi.DONE && f.faultMessage() == null,
          "status=" + status + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("small-stack join-64 completes", false, t.toString());
    }
    try {
      Fiber f = new Fiber(1000, 16, true);
      f.pushInfo(Stop.frame(0, 1));
      for (int i = 0; i < 64; i++) {
        f.w[i] = i;
      }
      f.next = over.entry();
      int status = Dispatcher.run(f);
      String fault = String.valueOf(f.faultMessage());
      check("small-stack overcombined faults bounded", status != Abi.DONE
          && fault.contains("stack limit exceeded"), "status=" + status + " fault=" + fault);
    } catch (Throwable t) {
      check("small-stack overcombined faults bounded", false, "escaped " + t);
    }
  }

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("fmareg-materialize-");
    try {
      Linked over = wordTail(work);
      wordNonTail(work);
      refTail(work);
      refNonTail(work);
      Linked fast = wordFast(work);
      refFast(work);
      results65(work);
      smallStack(over, fast);
    } finally {
      try (var stream = Files.list(work)) {
        for (Path p : stream.toList()) {
          Files.deleteIfExists(p);
        }
      }
      Files.deleteIfExists(work);
    }
    System.out.println("FmaRegMaterializeCheck: " + checks + " checks, " + failures + " failed");
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
  }
}
