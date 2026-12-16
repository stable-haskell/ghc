// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
/** annot280 triad: scoped exception-renderer root in Linker (ffi008/annot278).
 * Regression: corrupt present displayExceptionWithInfo was ignored by link().
 * Positive (+): valid 1 lifted -> lifted rooted at link (absent-class plan
 * stage), resolves same-session FUNCTION Info formalArity 1, no cross-linker leak.
 * Negative (-): wrong reps refuse naming renderer; bad live arity fails closed;
 * absent (pruned) renderer links to plan stage, accessor null. */
public final class LinkRenderer280Test {
  private LinkRenderer280Test() {}
  private static int passed, failed;
  private interface Case { void run() throws Throwable; }
  private static final String RMOD = "GHC.Internal.Exception.Type";
  private static final String RNAME = "displayExceptionWithInfo";
  private static String id(String unit, String mod, String name) {
    return "{\"entity\":\"binding\",\"module\":\"" + mod + "\",\"name\":\"" + name
        + "\",\"ns\":\"v\",\"unit\":\"" + unit + "\"}";
  }
  private static String fn(String uid, int arity, String args, String result, int label) {
    return "{\"arg_reps\":" + args + ",\"arity\":" + arity + ",\"id\":" + uid
        + ",\"kind\":\"function\",\"label\":" + label + ",\"refs\":[],\"result_reps\":"
        + result + "}";
  }
  private static String manifest(String unit, String mod, String cls, String binding) {
    return "{\"bindings\":[" + binding + "],\"class\":\"" + cls + "\","
        + "\"constructors\":[],\"format\":\"ghc-jvm-link\",\"imports\":[],\"module\":\""
        + mod + "\",\"rts_abi\":\"" + Abi.RTS_ABI
        + "\",\"static_defs\":[],\"statics\":[],\"unit\":\"" + unit + "\",\"version\":3}";
  }
  private static Map<String, byte[]> files(String rendererBinding) {
    Map<String, byte[]> f = new HashMap<>();
    f.put("hs/main/Main.link.json", manifest("main", "Main", "hs/main/Main",
        fn(id("main", "Main", "main"), 1, "[]", "[\"lifted\"]", 0))
        .getBytes(StandardCharsets.UTF_8));
    if (rendererBinding != null) {
      f.put("hs/ghc-internal/GHC/Internal/Exception/Type.link.json",
          manifest("ghc-internal", RMOD, "hs/ghc-internal/GHC/Internal/Exception/Type",
              rendererBinding).getBytes(StandardCharsets.UTF_8));
    }
    return f;
  }
  private static String validRenderer() { return fn(id("ghc-internal", RMOD, RNAME), 1, "[\"lifted\"]", "[\"lifted\"]", 7); }
  private static final class StubCode extends Code {
    final Info info;
    StubCode(int wordArgs, int refArgs, int formalArity) {
      this.info = Info.blockWithFormal(this, 7, Abi.FUNCTION, RNAME, wordArgs, refArgs, formalArity, 0, 0);
    }
    @Override public int run(int label, Fiber f) { return Abi.DONE; }
    @Override public Info info(int label) { return label == 7 ? info : null; }
  }
  private static Object call(Linker lk, String name, Class<?>[] sig, Object... args) throws Throwable {
    Method m = Linker.class.getDeclaredMethod(name, sig);
    m.setAccessible(true);
    try {
      return m.invoke(lk, args);
    } catch (InvocationTargetException e) {
      throw e.getCause();
    }
  }
  @SuppressWarnings("unchecked")
  private static Map<String, Object> instances(Linker lk) throws Throwable {
    Field f = Linker.class.getDeclaredField("instances");
    f.setAccessible(true);
    return (Map<String, Object>) f.get(lk);
  }
  private static void regressionCorruptPresentRefusedAtLink() throws Throwable {
    Linker lk = new Linker(files(fn(id("ghc-internal", RMOD, RNAME), 1,
        "[\"int\"]", "[\"lifted\"]", 7)));
    String msg = null;
    try {
      lk.link("Main", "main", 1, List.of(), List.of("lifted"));
    } catch (Linker.Refused r) {
      msg = r.getMessage();
    }
    req(msg != null && msg.contains(RNAME) && msg.contains("must take 1 argument(s) of [lifted]"),
        "corrupt present renderer not refused at link: " + msg);
    Linker badResult = new Linker(files(fn(id("ghc-internal", RMOD, RNAME), 1,
        "[\"lifted\"]", "[\"int\"]", 7)));
    String msg2 = null;
    try {
      badResult.link("Main", "main", 1, List.of(), List.of("lifted"));
    } catch (Linker.Refused r) {
      msg2 = r.getMessage();
    }
    req(msg2 != null && msg2.contains(RNAME) && msg2.contains("must return [lifted]"),
        "corrupt result reps not refused at link: " + msg2);
  }
  private static void positiveValidRootedAndResolvesScoped() throws Throwable {
    Linker lk = new Linker(files(validRenderer()));
    String msg = null;
    try {
      lk.link("Main", "main", 1, List.of(), List.of("lifted"));
    } catch (Loader.Rejected r) {
      msg = r.getMessage();
    }
    req(msg != null && msg.contains("no class hs/main/Main"),
        "valid renderer link did not reach plan stage: " + msg);
    req(lk.exceptionRenderer() == null, "uninstantiated renderer must be null");
    Linker lk2 = new Linker(files(validRenderer()));
    List<String> starts = new ArrayList<>(List.of("Main"));
    Object binding = call(lk2, "reachExceptionRenderer",
        new Class<?>[] {List.class, List.class}, starts, null);
    req(binding != null && starts.contains(RMOD + "\u0000ghc-internal"), "renderer not rooted: " + starts);
    StubCode stub = new StubCode(0, 1, 1);
    instances(lk2).put(RMOD + "\u0000ghc-internal", stub);
    call(lk2, "resolveExceptionRenderer", new Class<?>[0]);
    Info got = lk2.exceptionRenderer();
    req(got == stub.info && got.kind == Abi.FUNCTION && got.formalArity == 1 && got.wordArgs == 0 && got.refArgs == 1, "scoped renderer Info mismatch: " + got);
    Linker other = new Linker(files(null));
    req(other.exceptionRenderer() == null, "renderer leaked across linkers (global)");
  }
  private static void negativeAbsentAndBadLiveInfo() throws Throwable {
    Linker absent = new Linker(files(null));
    String msg = null;
    try {
      absent.link("Main", "main", 1, List.of(), List.of("lifted"));
    } catch (Loader.Rejected r) {
      msg = r.getMessage();
    }
    req(msg != null && msg.contains("no class hs/main/Main"),
        "absent renderer blocked the link past plan stage: " + msg);
    req(absent.exceptionRenderer() == null, "absent renderer must be null");
    Linker bad = new Linker(files(validRenderer()));
    List<String> starts = new ArrayList<>(List.of("Main"));
    call(bad, "reachExceptionRenderer", new Class<?>[] {List.class, List.class}, starts, null);
    instances(bad).put(RMOD + "\u0000ghc-internal", new StubCode(0, 1, 0));
    req(bad.exceptionRenderer() == null, "wrong formal arity must fail closed to null");
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  public static void main(String[] args) {
    run("regression.corrupt-present-renderer-refused-at-link", LinkRenderer280Test::regressionCorruptPresentRefusedAtLink);
    run("positive.valid-renderer-rooted-scoped-info", LinkRenderer280Test::positiveValidRootedAndResolvesScoped);
    run("negative.absent-null-and-bad-live-info-fails-closed", LinkRenderer280Test::negativeAbsentAndBadLiveInfo);
    System.out.println("linkrenderer280 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
}
