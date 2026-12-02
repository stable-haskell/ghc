// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.lang.reflect.RecordComponent;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Fail-closed audit for the Linker import-fill paths and the Dispatcher
 * resume-descriptor predicate (lane rts-dispatcher-linker-audit).
 *
 * <p>Defect: {@link Linker#defineModule} and the validating walk of
 * {@link Linker#fillOneModule} compared {@code sccOf.get(dep)} (an
 * {@link Integer}) directly against the {@code int} SCC id, so an import
 * naming no planned module faulted with an unchecked
 * {@link NullPointerException} on unboxing instead of the declared typed
 * refusal — contradicting the documented NullPointerException-free refusal
 * contract. The fast-plan walk already refused that shape explicitly; this
 * check pins the validating walk (and the define path) to the same
 * fail-closed contract. A second, adjacent fail-open on the same path —
 * a same-SCC owner with no defined instance faulting on
 * {@code fastOwnerCode(dep).info(...)} — is pinned likewise.
 *
 * <p>State is planted through the real {@link Linker} maps (no fixture
 * manifests can express a dangling planned edge: planning visits every
 * named successor and refuses missing modules first), and the private
 * methods are invoked reflectively. A {@link NullPointerException}
 * escaping either method is recorded as a fail-open failure, never as a
 * refusal.
 *
 * <p>Source expectations are contract-derived, not native-observed outcomes.
 */
public final class LinkerUnplannedImportRefusalCheck {
  private LinkerUnplannedImportRefusalCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    } else {
      passed++;
    }
  }

  /** A minimal instance for same-SCC fill legs. */
  private static final class StubCode extends Code {
    private final Info marker;

    StubCode() {
      this.marker = Info.block(this, 7, Abi.FUNCTION, "stub-dep", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return marker;
    }
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> linkerMap(Linker linker, String field) throws Exception {
    Field f = Linker.class.getDeclaredField(field);
    f.setAccessible(true);
    return (Map<String, Object>) f.get(linker);
  }

  /** Build a {@code Linker$Plan} reflectively from record component names. */
  private static Object newPlan(String className, String[] importModules, int[] importLabels)
      throws Exception {
    Class<?> planClass = Class.forName("ghcjvm.rts.Linker$Plan");
    RecordComponent[] components = planClass.getRecordComponents();
    Map<String, Class<?>> types = new HashMap<>();
    for (RecordComponent rc : components) {
      types.put(rc.getName(), rc.getType());
    }
    Constructor<?>[] ctors = planClass.getDeclaredConstructors();
    if (ctors.length != 1 || ctors[0].getParameterCount() != components.length) {
      throw new IllegalStateException("unexpected Linker$Plan shape");
    }
    Map<String, Object> args = new HashMap<>();
    args.put("className", className);
    args.put("modulePrefix", "hs/main/M");
    args.put("importModules", importModules);
    args.put("importLabels", importLabels);
    args.put("statics", new Object[0]);
    args.put("constructors", new Info[0]);
    args.put("cafFills", List.of());
    args.put("ownCafs", List.of());
    args.put("closureFunctions", List.of());
    args.put("closureCafs", List.of());
    args.put("staticOwners", List.of());
    Object[] positional = new Object[components.length];
    for (int i = 0; i < components.length; i++) {
      String name = components[i].getName();
      if (!args.containsKey(name)) {
        throw new IllegalStateException("Linker$Plan has an unknown component: " + name);
      }
      positional[i] = args.get(name);
    }
    ctors[0].setAccessible(true);
    return ctors[0].newInstance(positional);
  }

  private static Linker danglingLinker(String module, String dep) throws Exception {
    Linker linker = new Linker(Map.of());
    Map<String, Object> plans = linkerMap(linker, "plans");
    Map<String, Object> sccOf = linkerMap(linker, "sccOf");
    Object plan = newPlan("hs/main/" + module, new String[] {dep}, new int[] {0});
    plans.put(module, plan);
    sccOf.put(module, 0);
    return linker;
  }

  private static Throwable fillOne(Linker linker, String module, Object plan, int self, Info[] imports) {
    try {
      Method m = Linker.class.getDeclaredMethod(
          "fillOneModule", String.class, Class.forName("ghcjvm.rts.Linker$Plan"), int.class, Info[].class);
      m.setAccessible(true);
      m.invoke(linker, module, plan, self, imports);
      return null;
    } catch (InvocationTargetException e) {
      return e.getCause();
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  private static Throwable defineOne(Linker linker, String module) {
    try {
      Method m = Linker.class.getDeclaredMethod("defineModule", String.class);
      m.setAccessible(true);
      m.invoke(linker, module);
      return null;
    } catch (InvocationTargetException e) {
      return e.getCause();
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  private static void failOpen(String leg, Throwable t) {
    check(leg, false,
        "fail-open " + t.getClass().getName() + ": " + String.valueOf(t.getMessage()));
  }

  // Positive (+) legs: valid shapes complete exactly.

  private static void fillEmptyImportsNoop() throws Exception {
    Linker linker = new Linker(Map.of());
    Map<String, Object> plans = linkerMap(linker, "plans");
    Object plan = newPlan("hs/main/M", new String[0], new int[0]);
    plans.put("M", plan);
    Info[] imports = new Info[0];
    Throwable t = fillOne(linker, "M", plan, 0, imports);
    check("fill-empty-imports-noop", t == null,
        t == null ? "" : t.getClass().getName() + ": " + t.getMessage());
  }

  private static void fillNullDepSkipped() throws Exception {
    Linker linker = new Linker(Map.of());
    Map<String, Object> plans = linkerMap(linker, "plans");
    Map<String, Object> sccOf = linkerMap(linker, "sccOf");
    Object plan = newPlan("hs/main/M", new String[] {null}, new int[] {0});
    plans.put("M", plan);
    sccOf.put("M", 0);
    Info[] imports = new Info[1];
    Throwable t = fillOne(linker, "M", plan, 0, imports);
    check("fill-null-dep-skipped", t == null && imports[0] == null,
        t == null ? "unreachable import slot was filled" : t.getClass().getName());
  }

  private static void fillIntraSccResolves() throws Exception {
    Linker linker = new Linker(Map.of());
    Map<String, Object> plans = linkerMap(linker, "plans");
    Map<String, Object> sccOf = linkerMap(linker, "sccOf");
    Map<String, Object> instances = linkerMap(linker, "instances");
    Object plan = newPlan("hs/main/M", new String[] {"D"}, new int[] {7});
    plans.put("M", plan);
    sccOf.put("M", 0);
    sccOf.put("D", 0);
    StubCode dep = new StubCode();
    instances.put("D", dep);
    Info[] imports = new Info[1];
    Throwable t = fillOne(linker, "M", plan, 0, imports);
    check("fill-intrascc-resolves", t == null && imports[0] == dep.info(7),
        t == null ? "intra-SCC import did not resolve to the owner info" : t.getClass().getName());
  }

  private static void resumeReturnPointTrue() {
    StubCode code = new StubCode();
    Info ret = Info.block(code, 0, Abi.RETURN_POINT, "resume", 0, 0, 0, 0);
    check("resume-return-point-true", Dispatcher.hasResumeNext(ret), "RETURN_POINT not resume currency");
  }

  // Negative (-) legs: out-of-contract shapes refuse fail-closed, never NPE.

  private static void fillUnplannedDepRefused() throws Exception {
    Linker linker = danglingLinker("M", "Ghost.Dep");
    Object plan = linkerMap(linker, "plans").get("M");
    Throwable t = fillOne(linker, "M", plan, 0, new Info[1]);
    if (t instanceof NullPointerException) {
      failOpen("fill-unplanned-dep-refused", t);
      return;
    }
    boolean ok = t instanceof Linker.Refused
        && String.valueOf(t.getMessage()).contains("not a planned module");
    if (ok) {
      refused++;
      System.out.println("ok fill-unplanned-dep-refused refused=" + t.getMessage());
      passed++;
      return;
    }
    check("fill-unplanned-dep-refused", false,
        t == null ? "no refusal" : t.getClass().getName() + ": " + t.getMessage());
  }

  private static void fillIntraSccUndefinedRefused() throws Exception {
    Linker linker = new Linker(Map.of());
    Map<String, Object> plans = linkerMap(linker, "plans");
    Map<String, Object> sccOf = linkerMap(linker, "sccOf");
    Object plan = newPlan("hs/main/M", new String[] {"D"}, new int[] {7});
    plans.put("M", plan);
    sccOf.put("M", 0);
    sccOf.put("D", 0);
    Throwable t = fillOne(linker, "M", plan, 0, new Info[1]);
    if (t instanceof NullPointerException) {
      failOpen("fill-intrascc-undefined-refused", t);
      return;
    }
    boolean ok = t instanceof Linker.Refused
        && String.valueOf(t.getMessage()).contains("not defined before fill");
    if (ok) {
      refused++;
      System.out.println("ok fill-intrascc-undefined-refused refused=" + t.getMessage());
      passed++;
      return;
    }
    check("fill-intrascc-undefined-refused", false,
        t == null ? "no refusal" : t.getClass().getName() + ": " + t.getMessage());
  }

  private static void defineUnplannedDepRejected() throws Exception {
    Linker linker = danglingLinker("M", "Ghost.Dep");
    Throwable t = defineOne(linker, "M");
    if (t instanceof NullPointerException) {
      failOpen("define-unplanned-dep-rejected", t);
      return;
    }
    boolean ok = t instanceof Loader.Rejected
        && String.valueOf(t.getMessage()).contains("not a planned module");
    if (ok) {
      refused++;
      System.out.println("ok define-unplanned-dep-rejected rejected=" + t.getMessage());
      passed++;
      return;
    }
    check("define-unplanned-dep-rejected", false,
        t == null ? "no refusal" : t.getClass().getName() + ": " + t.getMessage());
  }

  private static void resumeFunctionFalse() {
    StubCode code = new StubCode();
    Info fn = Info.block(code, 0, Abi.FUNCTION, "fn", 0, 0, 0, 0);
    boolean ok = !Dispatcher.hasResumeNext(fn);
    if (ok) {
      refused++;
    }
    check("resume-function-false", ok, "FUNCTION accepted as resume currency");
  }

  private static void resumeNullFalse() {
    boolean ok = !Dispatcher.hasResumeNext(null);
    if (ok) {
      refused++;
    }
    check("resume-null-false", ok, "null accepted as resume currency");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: LinkerUnplannedImportRefusalCheck");
    }
    fillEmptyImportsNoop();
    fillNullDepSkipped();
    fillIntraSccResolves();
    resumeReturnPointTrue();
    fillUnplannedDepRefused();
    fillIntraSccUndefinedRefused();
    defineUnplannedDepRejected();
    resumeFunctionFalse();
    resumeNullFalse();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    String mode = FAST ? "fast" : "default";
    System.out.println("rts-dispatcher-linker-audit ok mode=" + mode
        + " passed=" + passed + " refused=" + refused);
  }
}
