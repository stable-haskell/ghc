// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * {@code getCurrentCCS#} in the supported nonprofiling profile (Hello ka9
 * blocker): {@code a -> State# s -> (# State# s, Addr# #)} always returns
 * the null token and never forces the dummy. Pins the Spec shape, admits
 * the exact Backtrace call-site shape (global {@code ()} dummy, global
 * {@code void#}, multi 1-tuple case), executes emitted code to {@code
 * Addr.nullAddr()} with a would-fault dummy, and preserves malformed
 * refusals. No profiling stack is fabricated and none is claimed.
 */
public final class CcsCheck {
  private CcsCheck() {}
  private static int checks;
  private static int failures;

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("ccs-check-");
    specPin();
    mirrorAdmits(work);
    localExec(work);
    unliftedExec(work);
    refusals(work);
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("CcsCheck: " + checks + " checks passed");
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
  private static Map<String, Object> global(String unit, String module, String name) {
    return Map.of("entity", "binding", "unit", unit, "module", module, "ns", "v", "name", name);
  }
  private static Map<String, Object> var(String name) { return Map.of("var", id(null, name)); }
  private static Map<String, Object> gvar(Map<String, Object> gid) { return Map.of("var", gid); }
  private static Map<String, Object> binder(String name, List<String> reps) { return Map.of("id", id(null, name), "reps", reps); }
  private static Map<String, Object> ccsOp(List<?> args, List<String> results) {
    return Map.of("e", "op", "op", Map.of("k", "primop", "name", "getCurrentCCS#"),
        "args", args, "result_reps", results);
  }
  private static Map<String, Object> soloDecl() {
    return Map.of("id", Map.of("entity", "constructor", "module", "GHC.Internal.Types", "name", "MkSolo#", "ns", "d", "unit", "ghc-internal"),
        "rep_arity", 1, "tag", 1,
        "tycon", Map.of("entity", "tycon", "module", "GHC.Internal.Types", "name", "Solo#", "ns", "t", "unit", "ghc-internal"),
        "unboxed", "tuple");
  }
  private static Map<String, Object> multiCase(Object scrut, String addrBinder, Object rhs) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder("zb", List.of("addr")),
        "alt_type", Map.of("t", "multi", "arity", 1), "alts", List.of(Map.of(
            "con", Map.of("c", "data", "con", Map.of("entity", "constructor", "module", "GHC.Internal.Types",
                "name", "MkSolo#", "ns", "d", "unit", "ghc-internal")),
            "binders", List.of(binder(addrBinder, List.of("addr"))),
            "rhs", rhs)));
  }
  private static Map<String, Object> soloWrap(String name) {
    return Map.of("e", "con",
        "con", Map.of("entity", "constructor", "module", "GHC.Internal.Types", "name", "MkSolo#", "ns", "d", "unit", "ghc-internal"),
        "args", List.of(var(name)), "arg_reps", List.of());
  }
  private static Map<String, Object> voidExtern() {
    return Map.of("arity", 0, "details", "other",
        "id", Map.of("entity", "binding", "module", "GHC.Internal.Prim", "name", "void#", "ns", "v", "unit", "ghc-internal"),
        "lf", "absent", "reps", List.of());
  }
  private static Map<String, Object> binding(String module, String name, List<?> formals, Object body, Object results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals, "body", body));
    if (results != null) { rhs.put("type_reps", results); }
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", id(module, name), "reps", List.of("lifted"), "exported", true), "rhs", rhs)));
  }
  private static Map<String, Object> document(String module, List<Object> bindings, List<Object> externals) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"), Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "ccs-check")), Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())), Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings), Map.entry("constructors", List.of(soloDecl())), Map.entry("tycons", List.of()), Map.entry("externals", externals));
  }
  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static void specPin() {
    check("ccs supported", Primops.supported("getCurrentCCS#"));
    Primops.Spec spec = Primops.spec("getCurrentCCS#");
    check("ccs spec shape", spec.arity() == 2 && spec.results() == 2
        && spec.argReps().equals(List.of(Rep.LIFTED, Rep.VOID))
        && spec.resultReps().equals(List.of(Rep.VOID, Rep.ADDR)));
    // Bare `a` is kind Type (lifted-only) per pinned primops.txt.pp, not
    // `a_levpoly` (touch# is the levpoly mirror; CCS is not). The emitter
    // never reads the dummy slot, but admission stays exact LIFTED.
    check("ccs dummy is lifted-only", !Primops.argRepPoly("getCurrentCCS#", 0) && !Primops.argRepPoly("getCurrentCCS#", 1));
  }

  /** Null-token by value semantics (Addr uses identity equals; eqAddr# is {@link Addr#eq}). */
  private static boolean isNull(Object o) {
    return o instanceof Addr a && Addr.nullAddr().eq(a);
  }

  /** Entered only if the emitter forces the dummy. */
  private static final class Forced extends Code {
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "forced", 0, 1, 1, 0, 0);
    @Override public int run(int label, Fiber f) { calls++; return f.fault("ccs dummy forced"); }
    @Override public Info info(int label) { return self; }
  }

  private static void mirrorAdmits(Path work) throws Exception {
    // Backtrace call-site shape: poly dummy, global void#, result_reps
    // ["addr"], multi 1-tuple case. The dummy is local here (standalone
    // docs cannot name lifted globals as values); ka9 proves the global
    // () variant inside the real program.
    Map<String, Object> voidg = global("ghc-internal", "GHC.Internal.Prim", "void#");
    Object body = multiCase(ccsOp(List.of(var("dummy"), gvar(voidg)), List.of("addr")), "addr", soloWrap("addr"));
    Map<String, Object> doc = document("CcsMirror", List.of(binding("CcsMirror", "entry",
        List.of(binder("dummy", List.of("lifted")), binder("state", List.of())), body, List.of("addr"))), List.of(voidExtern()));
    Map<String, byte[]> files = compile(work, "CcsMirror", doc);
    String manifest = new String(files.get("hs/main/CcsMirror.link.json"), StandardCharsets.UTF_8);
    check("ccs mirror admits to function", manifest.contains("\"kind\":\"function\""));
    Info entry = new Linker(files).link("CcsMirror", "entry", 2, List.of("lifted"), List.of("addr"));
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = new Object();
    f.next = entry;
    int status = Dispatcher.run(f);
    check("ccs mirror runs status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.faultMessage() == null);
    check("ccs mirror returns null token", isNull(f.r[0]));
    check("ccs mirror empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void localExec(Path work) throws Exception {
    Object body = multiCase(ccsOp(List.of(var("dummy"), var("state")), List.of("addr")), "a", soloWrap("a"));
    Map<String, Object> doc = document("CcsLocal", List.of(binding("CcsLocal", "entry",
        List.of(binder("dummy", List.of("lifted")), binder("state", List.of())), body, List.of("addr"))), List.of());
    Info entry = new Linker(compile(work, "CcsLocal", doc)).link("CcsLocal", "entry", 2,
        List.of("lifted"), List.of("addr"));
    Forced forced = new Forced();
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = forced.self;
    f.next = entry;
    int status = Dispatcher.run(f);
    check("ccs local runs status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.faultMessage() == null);
    check("ccs local returns null token", isNull(f.r[0]));
    check("ccs local never forces dummy", forced.calls == 0);
    check("ccs local empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  // Negative: an unlifted dummy is outside the pinned `a :: Type` shape,
  // so admission refuses it (exact LIFTED, got UNLIFTED) and the link
  // fails closed. Real Backtrace sites use the lifted `()` dummy (ka9).
  private static void unliftedExec(Path work) throws Exception {
    Object body = multiCase(ccsOp(List.of(var("dummy"), var("state")), List.of("addr")), "a", soloWrap("a"));
    Map<String, Object> doc = document("CcsUnlifted", List.of(binding("CcsUnlifted", "entry",
        List.of(binder("dummy", List.of("unlifted")), binder("state", List.of())), body, List.of("addr"))), List.of());
    Map<String, byte[]> files = compile(work, "CcsUnlifted", doc);
    String manifest = new String(files.get("hs/main/CcsUnlifted.link.json"), StandardCharsets.UTF_8);
    check("ccs unlifted dummy refused", manifest.contains("argument 0 expects LIFTED"));
    try {
      new Linker(files).link("CcsUnlifted", "entry", 2, List.of("unlifted"), List.of("addr"));
      check("ccs unlifted dummy refuses link", false);
    } catch (Linker.Refused r) {
      check("ccs unlifted dummy refuses link", true);
    }
  }

  private static void refusals(Path work) throws Exception {
    Map<String, Object> voidg = global("ghc-internal", "GHC.Internal.Prim", "void#");
    refuse(work, "CcsArity1", List.of(gvar(voidg)), List.of("addr"),
        "with 1 arguments, arity 2", "arity 1");
    refuse(work, "CcsArity3", List.of(var("dummy"), gvar(voidg), var("dummy")), List.of("addr"),
        "with 3 arguments, arity 2", "arity 3");
    refuse(work, "CcsResults0", List.of(var("dummy"), gvar(voidg)), List.of(),
        "with 0 results, expected 1 non-void", "result count");
    refuse(work, "CcsResultLifted", List.of(var("dummy"), gvar(voidg)), List.of("lifted"),
        "result 1 expects ADDR", "result rep");
    // Zero-width dummy at the poly position: admitted lanes are non-void only.
    Object body = multiCase(ccsOp(List.of(var("tok"), var("state")), List.of("addr")), "a", soloWrap("a"));
    Map<String, Object> doc = document("CcsVoidDummy", List.of(binding("CcsVoidDummy", "entry",
        List.of(binder("tok", List.of()), binder("state", List.of())), body, List.of("addr"))), List.of(voidExtern()));
    refuseDoc(work, "CcsVoidDummy", doc, 2, List.of(), "argument 0 is zero-width", "void dummy");
  }

  private static void refuse(Path work, String module, List<?> args, List<String> results, String needle, String label) throws Exception {
    Object body = multiCase(ccsOp(args, results), "a", soloWrap("a"));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("dummy", List.of("lifted")), binder("state", List.of())), body, List.of("addr"))), List.of(voidExtern()));
    refuseDoc(work, module, doc, 2, List.of("lifted"), needle, label);
  }

  private static void refuseDoc(Path work, String module, Map<String, Object> doc, int arity, List<String> args,
      String needle, String label) throws Exception {
    Map<String, byte[]> files = compile(work, module, doc);
    String manifest = new String(files.get("hs/main/" + module + ".link.json"), StandardCharsets.UTF_8);
    check("ccs refusal recorded " + label, manifest.contains(needle));
    try {
      new Linker(files).link(module, "entry", arity, args, List.of("addr"));
      check("ccs refusal refuses link " + label, false);
    } catch (Linker.Refused r) {
      check("ccs refusal refuses link " + label, true);
    }
  }
}
