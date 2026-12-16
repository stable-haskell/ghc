// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.reflect.*; import java.nio.charset.StandardCharsets;
import java.util.*;
/** annot282 fast-plan FFI-off triad.
 * Regression: Linker.populateFastPlan dropped ALL recorded extras when
 * ghcjvm.allowUserFfi was off, so a validated replay lost the
 * displayExceptionWithInfo renderer extra (and ordinary exception CAFs),
 * exceptionRenderer() returned null, and re-emit omitted it again.
 * Positive (+): a real render->parse->populateFastPlan transfer with
 * user FFI off keeps the renderer + ordinary CAF, excludes only
 * $fstableZC* foreign extras, resolves the same-session renderer Info
 * (word=0, ref=1, formal=1), and re-emits a fast plan from that same
 * linker still carrying the renderer; nothing publishes into MallocOps
 * foreign exports and a fresh linker sees no renderer (no static share).
 * Negative (-): live renderer Infos missing the ref lane or carrying a
 * word lane refuse in resolveRendererInfo naming the required lanes. */
public final class FastPlanFfiOff280Test {
  private FastPlanFfiOff280Test() {}
  private static int passed, failed;
  private interface Case { void run() throws Throwable; }
  private static final String RMOD = "GHC.Internal.Exception.Type";
  private static final String RNAME = "displayExceptionWithInfo";
  private static final String CAF = "underflowException";
  private static final String FFI_FN = "$fstableZCforeignFn";
  private static final String FFI_CAF = "$fstableZCforeignCaf";
  private static WiredImage.Row row(String mod, String cls) {
    return new WiredImage.Row(mod, cls, new byte[32], new byte[32], new int[0], new int[0], List.of(), List.of(), List.of());
  }
  private static WiredImage.FastModule fastModule(String prefix) {
    return new WiredImage.FastModule(prefix, List.of(), List.of(), List.of(), List.of(), List.of(), List.of(), List.of());
  }
  private static byte[] sourceBytes() throws Throwable {
    // Fast-plan indices refer to the sorted module table, including
    // when the wire rows themselves appear in a different order.
    int rendererModule = 0;
    int mainModule = 1;
    String main = "hs/main/Main";
    String type = "hs/ghc-internal/GHC/Internal/Exception/Type";
    List<WiredImage.FastExtra> extras = List.of(
        new WiredImage.FastExtra(mainModule, "ffi-fn-key", 9, "function", FFI_FN),
        new WiredImage.FastExtra(rendererModule, "renderer-key", 7, "function", RNAME),
        new WiredImage.FastExtra(rendererModule, "underflow-key", 3, "caf", CAF),
        new WiredImage.FastExtra(mainModule, "ffi-caf-key", 10, "caf", FFI_CAF));
    WiredImage.FastPlan plan = new WiredImage.FastPlan(
        "Main", "root-key", false, 1, List.of(), List.of("lifted"), mainModule, 0,
        "entry-key", -1, -1, new int[][] {{rendererModule}, {mainModule}},
        List.of(fastModule(type), fastModule(main)), List.of(), List.of(), List.of(), extras, List.of());
    return WiredImage.render(List.of(row("Main", main), row(RMOD, type)),
        Map.of("Main", main + ".link.json", RMOD, type + ".link.json"), plan, false);
  }
  private static final class StubCode extends Code {
    final Info info;
    StubCode(int w, int r, int f) { this.info = Info.blockWithFormal(this, 7, Abi.FUNCTION, RNAME, w, r, f, 0, 0); }
    @Override public int run(int label, Fiber fb) { return Abi.DONE; }
    @Override public Info info(int label) { return label == 7 ? info : null; }
  }
  private static Object call(Linker lk, String name, Class<?>[] sig, Object... args) throws Throwable {
    Method m = Linker.class.getDeclaredMethod(name, sig); m.setAccessible(true);
    try { return m.invoke(lk, args); } catch (InvocationTargetException e) { throw e.getCause(); }
  }
  private static Field field(Class<?> c, String n) throws Throwable { Field f = c.getDeclaredField(n); f.setAccessible(true); return f; }
  private static void setField(Linker lk, String n, Object v) throws Throwable { field(Linker.class, n).set(lk, v); }
  @SuppressWarnings("unchecked")
  private static Map<String, Object> mapField(Linker lk, String n) throws Throwable { return (Map<String, Object>) field(Linker.class, n).get(lk); }
  private static List<String> extraNames(List<?> extras) throws Throwable {
    List<String> names = new ArrayList<>(extras.size());
    for (Object e : extras) { names.add((String) field(e.getClass(), "name").get(e)); }
    return names;
  }
  /** Replay the source image on a fresh linker (user FFI off) and populate its fast plan. */
  private static Linker replay(byte[] bytes, List<?>[] out) throws Throwable {
    System.clearProperty("ghcjvm.allowUserFfi"); MallocOps.clearForeignExports();
    Linker lk = new Linker(Map.of(WiredImage.ENTRY, bytes));
    out[0] = (List<?>) call(lk, "populateFastPlan", new Class<?>[] {WiredImage.FastPlan.class}, WiredImage.parse(bytes).fastPlan());
    return lk;
  }
  private static StubCode activateAndResolve(Linker lk, List<?> extras) throws Throwable {
    setField(lk, "fastExtras", new ArrayList<>(extras)); setField(lk, "fastPlanActive", Boolean.TRUE);
    StubCode stub = new StubCode(0, 1, 1);
    mapField(lk, "instances").put(RMOD + "\u0000ghc-internal", stub);
    call(lk, "resolveExceptionRenderer", new Class<?>[0]);
    return stub;
  }
  private static void regressionFfiOffReplayKeepsRendererAndCafs() throws Throwable {
    List<?>[] holder = new List<?>[1];
    Linker lk = replay(sourceBytes(), holder);
    req(extraNames(holder[0]).equals(List.of(RNAME, CAF)), "FFI-off replay extras must keep renderer+CAF and drop only foreign: " + extraNames(holder[0]));
    StubCode stub = activateAndResolve(lk, holder[0]);
    Info got = lk.exceptionRenderer();
    req(got == stub.info && got.wordArgs == 0 && got.refArgs == 1 && got.formalArity == 1, "replayed renderer did not resolve same-session: " + got);
  }
  private static void positiveReemitSameProgramNoFfiLeak() throws Throwable {
    List<?>[] holder = new List<?>[1];
    Linker lk = replay(sourceBytes(), holder);
    StubCode stub = activateAndResolve(lk, holder[0]);
    req(lk.exceptionRenderer() == stub.info, "renderer unresolved before re-emit");
    Map<String, Object> emptyManifest = Map.of("constructors", List.of(), "statics", List.of());
    mapField(lk, "manifests").put("Main\u0000main", emptyManifest); mapField(lk, "manifests").put(RMOD + "\u0000ghc-internal", emptyManifest);
    mapField(lk, "classBytesByInternal").put("hs/main/Main", new byte[] {1}); mapField(lk, "classBytesByInternal").put("hs/ghc-internal/GHC/Internal/Exception/Type", new byte[] {2});
    mapField(lk, "linkJsonByModule").put("Main\u0000main", "{}".getBytes(StandardCharsets.UTF_8)); mapField(lk, "linkJsonByModule").put(RMOD + "\u0000ghc-internal", "{}".getBytes(StandardCharsets.UTF_8));
    mapField(lk, "manifestEntryByModule").put("Main\u0000main", "hs/main/Main.link.json"); mapField(lk, "manifestEntryByModule").put(RMOD + "\u0000ghc-internal", "hs/ghc-internal/GHC/Internal/Exception/Type.link.json");
    setField(lk, "fastRootDeclaringModule", "Main"); setField(lk, "fastRootIdKey", "root-key"); setField(lk, "fastEntryModule", "Main\u0000main"); setField(lk, "fastEntryKey", "entry-key"); setField(lk, "fastEntryLabel", Integer.valueOf(0)); setField(lk, "fastEntryArity", Integer.valueOf(1));
    setField(lk, "fastEntryResultReps", List.of("lifted"));
    setField(lk, "fastSecondLabel", Integer.valueOf(-1));
    WiredImage.Image img = WiredImage.parse(lk.emitWiredImage());
    req(img.hasFastPlan(), "re-emitted image lost its fast plan");
    List<String> names = new ArrayList<>();
    for (WiredImage.FastExtra e : img.fastPlan().extras) { names.add(e.name); }
    req(names.equals(List.of(RNAME, CAF)), "re-emitted extras wrong: " + names);
    req(img.modules().get(img.fastPlan().extras.get(0).module).equals(RMOD), "re-emitted renderer owner module wrong");
    Map<?, ?> foreign = (Map<?, ?>) field(MallocOps.class, "FOREIGN_EXPORTS").get(null);
    req(!foreign.containsKey(FFI_FN) && !foreign.containsKey(FFI_CAF), "foreign export leaked into MallocOps with user FFI off: " + foreign.keySet());
    Linker fresh = new Linker(Map.of(WiredImage.ENTRY, lk.emitWiredImage()));
    req(fresh.exceptionRenderer() == null, "renderer shared statically across linkers");
  }
  private static void negativeRendererLaneAdversarialsRefused() throws Throwable {
    Linker lk = replay(sourceBytes(), new List<?>[1]);
    for (StubCode bad : List.of(new StubCode(0, 0, 1), new StubCode(1, 1, 1))) {
      String msg = null;
      try { call(lk, "resolveRendererInfo", new Class<?>[] {Code.class, Integer.TYPE}, bad, Integer.valueOf(7)); }
      catch (Linker.Refused r) { msg = r.getMessage(); }
      req(msg != null && msg.contains(RNAME) && msg.contains("requires word=0,ref=1"), "bad-lane renderer Info not refused: " + msg);
    }
    req(lk.exceptionRenderer() == null, "bad-lane renderer must fail closed to null");
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  public static void main(String[] args) {
    run("regression.ffi-off-replay-keeps-renderer-and-exception-cafs", FastPlanFfiOff280Test::regressionFfiOffReplayKeepsRendererAndCafs);
    run("positive.reemit-same-program-keeps-renderer-no-ffi-leak", FastPlanFfiOff280Test::positiveReemitSameProgramNoFfiLeak);
    run("negative.renderer-lane-adversarials-refused", FastPlanFfiOff280Test::negativeRendererLaneAdversarialsRefused);
    System.out.println("fastplan280 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
}
