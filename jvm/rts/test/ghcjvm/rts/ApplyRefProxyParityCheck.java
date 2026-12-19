// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * F1 (applyRef proxy-parity): a {@code bootstrapRef} site must behave
 * exactly like static {@link Apply#apply1R} for Paps built over a real
 * lazy-import proxy {@link Info}, before and after the proxy's owner
 * module materializes.
 *
 * <p>The Ref PIC guard ({@code testRef}/{@code testShape}) keys only on
 * the raw {@code p.fun} plus lane counts, while {@code apply1R} first
 * proves {@code papShapeOk} against {@code resolvedFun()} (the
 * proxy-upgraded effective entry). Equivalence therefore rests on the
 * proxy and the real entry carrying the identical recorded shape, and
 * on every saturated target re-resolving the entry it enters. The
 * discriminating case is a Pap retained from before materialization
 * (its {@code fun} still names the proxy) applied after the owner wave
 * has patched the import arrays to the real entry.
 *
 * <p>Legs: a real fast link installs one lazy proxy for {@code Dep}'s
 * two-reference-function entry; a retained {@code R1} Pap over the
 * proxy is built pre-materialization and warms a Ref site (caching the
 * proxy-keyed shape); the owner then materializes through
 * {@code materializeWave}. Post-materialization, the retained Pap,
 * fresh stale-proxy Paps, and fresh real-entry Paps are each applied
 * through the hot site and through {@code apply1R} on twin instances,
 * comparing status, {@code f.next}, register lanes, fuel delta, stack
 * depth, and fault text, with distinct capture sentinels proving each
 * callee image reads its own Pap's capture (no stale capture). An
 * undersaturated arity-2 Pap round-trips through both paths. Negative
 * legs (mismatched word lane, remaining-lanes shape violation) fault
 * with the exact malformed-PAP text, zero fuel debit, untouched
 * registers and stack, both before the site is hot and repeatedly
 * after, and the hot site still serves a good Pap afterwards.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.ApplyRefProxyParityCheck}. Exits nonzero on any failure.
 * No compilation is required beyond the RTS and this test tree.
 */
public final class ApplyRefProxyParityCheck {
  private ApplyRefProxyParityCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + ": " + detail);
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Throwable {
    PapSpecializer.resetForTests();
    try {
      run();
    } finally {
      Linker.bootParentForTests = null;
      CafRegistry.RUNTIME.resetForTest();
      LinkerCondyBootstrap.resetForTest();
      ImportBootstrap.resetForTests();
      CafBootstrap.resetForTest();
    }
    System.out.println(
        "ApplyRefProxyParityCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- fibers

  /** Poison sentinel refs shared by a compared fiber pair. */
  private static final Object[] POISON = {new Object(), new Object(), new Object()};

  private static Fiber poisonedFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    f.w[0] = 99L;
    f.w[1] = 98L;
    f.r[0] = POISON[0];
    f.r[1] = POISON[1];
    f.r[2] = POISON[2];
    return f;
  }

  private static boolean statusOk(int st) {
    return st == Abi.CONTINUE || st == Abi.YIELD;
  }

  private static MethodHandle refInvoker() throws Throwable {
    MethodType type =
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);
    CallSite site =
        ApplyBootstrap.bootstrapRef(MethodHandles.lookup(), "applyRef", type);
    return site.dynamicInvoker();
  }

  private static CallSite refSite(String name) throws Throwable {
    MethodType type =
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);
    return ApplyBootstrap.bootstrapRef(MethodHandles.lookup(), name, type);
  }

  /**
   * Saturated differential: apply twin Paps (same capture sentinel)
   * through the PIC site and through {@code Apply.apply1R} on
   * identically poisoned fibers; require identical status, next entry,
   * register image, fuel delta, and stack depth, plus the exact
   * expected saturated lanes.
   */
  private static void saturatedPair(
      String tag, MethodHandle inv, Pap picPap, Pap ctlPap, Object arg, Object capture,
      Info expectNext)
      throws Throwable {
    Fiber f1 = poisonedFiber();
    long fuel1 = f1.fuel;
    int st1 = (int) inv.invokeExact(f1, (Object) picPap, arg);
    Fiber f2 = poisonedFiber();
    long fuel2 = f2.fuel;
    int st2 = Apply.apply1R(f2, ctlPap, arg);
    long delta1 = fuel1 - f1.fuel;
    long delta2 = fuel2 - f2.fuel;
    check(
        tag + ".parity",
        st1 == st2
            && statusOk(st1)
            && f1.next == f2.next
            && f1.next == expectNext
            && f1.r[0] == f2.r[0]
            && f1.r[1] == f2.r[1]
            && f1.r[2] == f2.r[2]
            && f1.w[0] == f2.w[0]
            && f1.w[1] == f2.w[1]
            && f1.r[0] == capture
            && f1.r[1] == arg
            && delta1 == delta2
            && delta1 >= 0
            && delta1 <= 1
            && f1.faultMessage() == null
            && f2.faultMessage() == null
            && f1.stackDepthRefs() == 0
            && f2.stackDepthRefs() == 0,
        "st=" + st1 + "/" + st2 + " next=" + f1.next + "/" + f2.next
            + " r0=" + f1.r[0] + "/" + f2.r[0] + " r1=" + f1.r[1] + "/" + f2.r[1]
            + " delta=" + delta1 + "/" + delta2);
  }

  /** Exact production malformed-PAP fault text for one effective entry. */
  private static String malformedText(Info eff, int cw, int cr, int arityLeft) {
    return "apply to malformed PAP: function "
        .concat(eff.name)
        .concat(" declares ")
        .concat(String.valueOf(eff.wordArgs))
        .concat(" word + ")
        .concat(String.valueOf(eff.refArgs))
        .concat(" ref lanes, PAP captured ")
        .concat(String.valueOf(cw))
        .concat(" word + ")
        .concat(String.valueOf(cr))
        .concat(" ref with arityLeft ")
        .concat(String.valueOf(arityLeft));
  }

  /**
   * One malformed apply must fault closed identically on an already-used
   * fiber: FAULT status, exact fault text, no entered entry, poisoned
   * registers untouched, zero fuel debit, zero stack depth.
   */
  private static void malformedOnce(String tag, int st, Fiber f, String expectText) {
    check(
        tag,
        st == Abi.FAULT
            && expectText.equals(f.faultMessage())
            && f.next == null
            && f.w[0] == 99L
            && f.w[1] == 98L
            && f.r[0] == POISON[0]
            && f.r[1] == POISON[1]
            && f.r[2] == POISON[2]
            && f.fuel == Abi.DEFAULT_FUEL
            && f.stackDepthRefs() == 0,
        "st=" + st + " fault=" + f.faultMessage() + " next=" + f.next
            + " w0=" + f.w[0] + " r0=" + f.r[0] + " fuel=" + f.fuel);
  }

  // ---------------------------------------------------------------- legs

  private static void run() throws Throwable {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    Info[] legacyRoots = validatingLink(files, legacyBox);
    check(
        "link.validating",
        legacyRoots[0] != null && legacyRoots[0].kind == Abi.FUNCTION
            && legacyRoots[0].formalArity == 1,
        "roots=" + java.util.Arrays.toString(legacyRoots));
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker[] fastBox = new Linker[1];
    fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];

    check("link.fast-engaged", fast.fastPathEngagedForTest(), "fell back to validating link");
    check(
        "link.defers-dep",
        fast.definedShards().equals(Set.of("Main"))
            && fast.deferredShards().contains("Dep")
            && fast.debugLazyProxyCount() == 1,
        "defined=" + fast.definedShards() + " deferred=" + fast.deferredShards()
            + " proxies=" + fast.debugLazyProxyCount());

    Info proxy = fast.debugImportInfo("Main", 0);
    WiredImage.Row mainRow = WiredImage.parse(image).row("Main");
    WiredImage.ImportShape recorded =
        mainRow == null || mainRow.importShapes == null ? null : mainRow.importShapes.get(0);
    check(
        "proxy.exact-shape",
        proxy != null
            && proxy.kind == Abi.FUNCTION
            && recorded != null
            && proxy.formalArity == 2
            && proxy.wordArgs == 0
            && proxy.refArgs == 2
            && proxy.name.equals(recorded.name)
            && proxy.kind == recorded.kind
            && proxy.wordArgs == recorded.wordArgs
            && proxy.refArgs == recorded.refArgs
            && proxy.formalArity == recorded.formalArity
            && proxy.wordSlots == recorded.wordSlots
            && proxy.refSlots == recorded.refSlots,
        "proxy=" + proxy);
    check(
        "proxy.unresolved",
        Linker.resolvedImportTarget(proxy) == proxy,
        "resolved=" + Linker.resolvedImportTarget(proxy));

    Object capRetained = new Object();
    Object capTwin = new Object();
    Pap retained = new Pap.R1(proxy, capRetained, 1);
    Pap retainedTwin = new Pap.R1(proxy, capTwin, 1);
    check("retained.pre-materialization", retained.fun == proxy, "fun=" + retained.fun);

    // Negative, before any hot target: both malformed shapes fault on
    // the very first call through a fresh Ref site and through the
    // apply1R control, with the effective entry still the proxy.
    {
      MethodHandle inv = refInvoker();
      String shapeText = malformedText(proxy, 0, 0, 1);
      Fiber f1 = poisonedFiber();
      int s1 = (int) inv.invokeExact(f1, (Object) new Pap.C0(proxy, 1), capRetained);
      malformedOnce("neg-shape-before-hot.pic", s1, f1, shapeText);
      Fiber f2 = poisonedFiber();
      int s2 = Apply.apply1R(f2, new Pap.C0(proxy, 1), capRetained);
      malformedOnce("neg-shape-before-hot.ctl", s2, f2, shapeText);

      String laneText = malformedText(proxy, 1, 0, 1);
      Fiber f3 = poisonedFiber();
      int s3 = (int) inv.invokeExact(f3, (Object) new Pap.W1(proxy, 7L, 1), capRetained);
      malformedOnce("neg-lane-before-hot.pic", s3, f3, laneText);
      Fiber f4 = poisonedFiber();
      int s4 = Apply.apply1R(f4, new Pap.W1(proxy, 7L, 1), capRetained);
      malformedOnce("neg-lane-before-hot.ctl", s4, f4, laneText);
    }

    // Warm the production Ref site pre-materialization: the fallback
    // saturates against the proxy shape and caches the proxy-keyed
    // (fun=proxy, 0W, 1R, arityLeft=1) entry. This is the hot target
    // the retained Pap will hit after the owner materializes.
    CallSite site = refSite("applyRef");
    MethodHandle inv = site.dynamicInvoker();
    Object capWarm = new Object();
    Object argWarm = new Object();
    {
      Fiber f = poisonedFiber();
      int st = (int) inv.invokeExact(f, (Object) new Pap.R1(proxy, capWarm, 1), argWarm);
      check(
          "warm.proxy-saturates",
          statusOk(st) && f.next == proxy && f.r[0] == capWarm && f.r[1] == argWarm
              && f.faultMessage() == null,
          "st=" + st + " next=" + f.next + " r0=" + f.r[0] + " r1=" + f.r[1]);
      check(
          "warm.site-hot",
          !ApplyBootstrap.isMegamorphicForTests(site),
          "site flipped megamorphic on warm");
    }

    // Owner materialization: Dep defines, the import slot patches to
    // the real entry, and the proxy records it — but the retained Pap
    // still names the proxy until its own next apply resolves it.
    int waved = fast.materializeWave("Dep");
    Info real = fast.debugImportInfo("Main", 0);
    check(
        "owner.materialized",
        waved == 1
            && fast.definedShards().equals(Set.of("Main", "Dep"))
            && fast.debugLazyProxyCount() == 0
            && real != null
            && real != proxy
            && Linker.resolvedImportTarget(proxy) == real,
        "waved=" + waved + " defined=" + fast.definedShards()
            + " proxies=" + fast.debugLazyProxyCount() + " real=" + real);
    check(
        "owner.shape-identical",
        real.kind == proxy.kind
            && real.name.equals(proxy.name)
            && real.wordArgs == proxy.wordArgs
            && real.refArgs == proxy.refArgs
            && real.formalArity == proxy.formalArity
            && real.wordSlots == proxy.wordSlots
            && real.refSlots == proxy.refSlots,
        "proxy=" + proxy + " real=" + real);
    check(
        "retained.still-proxy-after-wave",
        retained.fun == proxy && retainedTwin.fun == proxy,
        "retained.fun=" + retained.fun);

    // Regression core: the retained pre-materialization Pap through
    // the hot proxy-keyed site vs its apply1R twin. Both must enter
    // the real entry with the retained capture, and the site path must
    // upgrade the retained Pap in place.
    {
      Object arg = new Object();
      Fiber f1 = poisonedFiber();
      long fuel1 = f1.fuel;
      int st1 = (int) inv.invokeExact(f1, (Object) retained, arg);
      Fiber f2 = poisonedFiber();
      long fuel2 = f2.fuel;
      int st2 = Apply.apply1R(f2, retainedTwin, arg);
      check(
          "retained.stale-capture",
          statusOk(st1)
              && st1 == st2
              && f1.next == real
              && f2.next == real
              && f1.r[0] == capRetained
              && f2.r[0] == capTwin
              && f1.r[0] != capTwin
              && f2.r[0] != capRetained
              && f1.r[1] == arg
              && f2.r[1] == arg
              && fuel1 - f1.fuel == fuel2 - f2.fuel
              && retained.fun == real
              && retainedTwin.fun == real
              && f1.faultMessage() == null
              && f2.faultMessage() == null
              && f1.stackDepthRefs() == 0
              && f2.stackDepthRefs() == 0,
          "st=" + st1 + "/" + st2 + " r0=" + f1.r[0] + "/" + f2.r[0]
              + " fun=" + retained.fun + "/" + retainedTwin.fun);
    }

    // Retained Pap again, now upgraded to the real entry: the site
    // guard misses the proxy-keyed entry and delegates; outcomes must
    // still match a fresh real-entry control exactly.
    {
      Object arg = new Object();
      Pap ctlPap = new Pap.R1(real, capRetained, 1);
      saturatedPair("retained-upgraded", inv, retained, ctlPap, arg, capRetained, real);
    }

    // Fresh real-entry Pap vs control twin: capture is the fresh
    // instance's own sentinel, never a retained one.
    {
      Object cap = new Object();
      Object arg = new Object();
      saturatedPair(
          "fresh-real",
          inv,
          new Pap.R1(real, cap, 1),
          new Pap.R1(real, cap, 1),
          arg,
          cap,
          real);
    }

    // Fresh stale-proxy Pap (built over the proxy after the wave):
    // guard hits the proxy-keyed hot entry; the fast target must
    // re-resolve to the real entry and read this Pap's capture.
    {
      Object cap = new Object();
      Object arg = new Object();
      saturatedPair(
          "fresh-proxy",
          inv,
          new Pap.R1(proxy, cap, 1),
          new Pap.R1(proxy, cap, 1),
          arg,
          cap,
          real);
    }
    check(
        "site.still-hot",
        !ApplyBootstrap.isMegamorphicForTests(site),
        "site flipped megamorphic");

    // Negative, after the hot target: mismatched-lane and bad-shape
    // Paps fault on the first and every later call through the hot
    // site (effective entry now the real one), exactly as through
    // apply1R, and never enter. The site is not poisoned: a good Pap
    // saturates immediately afterwards.
    {
      String laneText = malformedText(real, 1, 0, 1);
      for (int i = 0; i < 3; i++) {
        Fiber f = poisonedFiber();
        int st = (int) inv.invokeExact(f, (Object) new Pap.W1(proxy, 7L, 1), capRetained);
        malformedOnce("neg-lane-after-hot.pic" + i, st, f, laneText);
      }
      Fiber fc = poisonedFiber();
      int sc = Apply.apply1R(fc, new Pap.W1(proxy, 7L, 1), capRetained);
      malformedOnce("neg-lane-after-hot.ctl", sc, fc, laneText);

      String shapeText = malformedText(real, 0, 0, 1);
      Fiber f1 = poisonedFiber();
      int s1 = (int) inv.invokeExact(f1, (Object) new Pap.C0(real, 1), capRetained);
      malformedOnce("neg-shape-after-hot.pic", s1, f1, shapeText);
      Fiber f2 = poisonedFiber();
      int s2 = Apply.apply1R(f2, new Pap.C0(real, 1), capRetained);
      malformedOnce("neg-shape-after-hot.ctl", s2, f2, shapeText);

      Object capGood = new Object();
      Object argGood = new Object();
      Fiber fg = poisonedFiber();
      int sg = (int) inv.invokeExact(fg, (Object) new Pap.R1(real, capGood, 1), argGood);
      check(
          "neg-after-hot.site-unpoisoned",
          statusOk(sg) && fg.next == real && fg.r[0] == capGood && fg.r[1] == argGood
              && fg.faultMessage() == null
              && !ApplyBootstrap.isMegamorphicForTests(site),
          "st=" + sg + " next=" + fg.next + " fault=" + fg.faultMessage());
    }

    // Arity arm: an arity-2 Pap over the real entry undersaturates to
    // a one-capture Pap through both paths (RETURN, result over the
    // real entry holding the first argument), then saturates.
    {
      CallSite site2 = refSite("applyRefUnder");
      MethodHandle inv2 = site2.dynamicInvoker();
      Object arg1 = new Object();
      Object arg2 = new Object();
      Fiber f1 = poisonedFiber();
      int s1 = (int) inv2.invokeExact(f1, (Object) new Pap.C0(real, 2), arg1);
      Fiber f2 = poisonedFiber();
      int s2 = Apply.apply1R(f2, new Pap.C0(real, 2), arg1);
      Pap under1 = f1.r[0] instanceof Pap p1 ? p1 : null;
      Pap under2 = f2.r[0] instanceof Pap p2 ? p2 : null;
      check(
          "arity.undersaturated",
          s1 == Abi.RETURN
              && s1 == s2
              && under1 != null
              && under2 != null
              && under1.fun == real
              && under2.fun == real
              && under1.arityLeft == 1
              && under2.arityLeft == 1
              && Apply.refCountOf(under1) == 1
              && Apply.refCountOf(under2) == 1
              && under1.refAt(0) == arg1
              && under2.refAt(0) == arg1
              && f1.faultMessage() == null
              && f2.faultMessage() == null,
          "s=" + s1 + "/" + s2 + " under=" + under1 + "/" + under2);
      saturatedPair("arity.then-saturates", inv2, under1, under2, arg2, arg1, real);
    }
  }

  // ------------------------------------------------------- fixture link
  // Minimal Main -> Dep program plus the packaged auxiliary, mirroring
  // Wave33DColdLazyLinkCheck; Dep's entry is the saturated Ref shape
  // (0 word + 2 ref lanes, formal arity 2) the differential applies.

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v",
        "unit", "main");
  }

  private static Map<String, Object> cafBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "caf",
        "label", label);
  }

  private static byte[] manifest(String module, String klass,
      List<Map<String, Object>> bindings, List<Map<String, Object>> imports) {
    return manifestFull(module, klass, bindings, imports, List.of(), List.of(), List.of());
  }

  private static byte[] manifestFull(String module, String klass,
      List<Map<String, Object>> bindings, List<Map<String, Object>> imports,
      List<Map<String, Object>> statics, List<Map<String, Object>> constructors,
      List<Map<String, Object>> staticDefs) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", module), Map.entry("class", klass),
        Map.entry("bindings", bindings), Map.entry("imports", imports),
        Map.entry("statics", statics), Map.entry("constructors", constructors),
        Map.entry("static_defs", staticDefs)))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> staticSlot(Map<String, Object> id, String kind) {
    return Map.of("id", id, "kind", kind);
  }

  private static Map<String, Object> packagedRootId() {
    return Map.of("entity", "binding", "module", ":Main", "name", "main",
        "ns", "v", "unit", "main");
  }

  /** Minimal linkable module class: no clinit, no foreign refs, DONE run. */
  private static byte[] moduleClass(String internal, int wordArgs, int refArgs, int formal) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.ldc(wordArgs);
            cb.ldc(refArgs);
            cb.ldc(formal);
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  /**
   * Linkable module class with per-label descriptors. Labels absent from
   * {@code kinds} answer a default arity-1 {@code FUNCTION}. When {@code
   * ownCafKey} is non-null, the constructor writes the canonical own-CAF
   * resident into {@code statics[ownCafSlot]}, exactly like the compiler
   * emits.
   */
  private static byte[] moduleClassEx(String internal, Map<Integer, Integer> kinds,
      Map<Integer, String> names, String ownCafKey, int ownCafSlot) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc thunk = ClassDesc.of("ghcjvm.rts.Thunk");
    ClassDesc registry = ClassDesc.of("ghcjvm.rts.CafRegistry");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo =
        MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      if (ownCafKey != null) {
        clb.withField("statics", ConstantDescs.CD_Object.arrayType(),
            ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      }
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        if (ownCafKey != null) {
          cb.aload(0);
          cb.aload(2);
          cb.putfield(self, "statics", ConstantDescs.CD_Object.arrayType());
          cb.aload(2);
          cb.ldc(ownCafSlot);
          cb.getstatic(registry, "RUNTIME", registry);
          cb.ldc(ownCafKey);
          cb.new_(thunk);
          cb.dup();
          cb.aload(0);
          cb.ldc(0);
          cb.ldc("caf");
          cb.invokestatic(info, "thunk", thunkInfo);
          cb.invokespecial(thunk, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void, info));
          cb.invokevirtual(registry, "putIfAbsent",
              MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_String,
                  ConstantDescs.CD_Object));
          cb.aastore();
        }
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            List<Integer> labels = new ArrayList<>(kinds.keySet());
            labels.sort(null);
            List<java.lang.classfile.Label> nexts = new ArrayList<>();
            for (int i = 0; i < labels.size(); i++) {
              nexts.add(cb.newLabel());
            }
            java.lang.classfile.Label dflt = cb.newLabel();
            for (int i = 0; i < labels.size(); i++) {
              cb.iload(1);
              cb.ldc(labels.get(i));
              cb.if_icmpne(nexts.get(i));
              if (kinds.get(labels.get(i)) == Abi.THUNK) {
                cb.aload(0);
                cb.iload(1);
                cb.ldc(names.getOrDefault(labels.get(i), "caf"));
                cb.invokestatic(info, "thunk", thunkInfo);
              } else {
                cb.aload(0);
                cb.iload(1);
                cb.ldc(Abi.FUNCTION);
                cb.ldc(names.getOrDefault(labels.get(i), internal.replace('/', '.')));
                cb.iconst_0();
                cb.iconst_0();
                cb.iconst_1();
                cb.iconst_0();
                cb.iconst_0();
                cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                    MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
                        ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int,
                        ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
                        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int));
              }
              cb.areturn();
              cb.labelBinding(nexts.get(i));
            }
            cb.labelBinding(dflt);
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  private static final String AUX_MODULE = "GHC.Internal.Exception.Type";
  private static final String AUX_KLASS = "hs/main/GHC/Internal/Exception/Type";
  private static final String AUX_CAF = "underflowException";
  private static final String ORPHAN_MODULE = "Orphan";
  private static final String ORPHAN_DICT = "$orphDict";
  private static final String ORPHAN_CON = "OrphCon";

  private static Map<String, Object> auxId() {
    return bindingId(AUX_MODULE, AUX_CAF);
  }

  private static Map<String, Object> orphanId() {
    return bindingId(ORPHAN_MODULE, ORPHAN_DICT);
  }

  private static Map<String, Object> orphanConId() {
    return Map.of("entity", "constructor", "module", ORPHAN_MODULE, "name", ORPHAN_CON,
        "ns", "d", "unit", "main");
  }

  /**
   * Two-module program (Main imports Dep) plus one packaged auxiliary
   * module carrying the {@code underflowException} CAF root and one
   * unplanned orphan singleton. Dep's entry is the saturated Ref shape
   * (0 word + 2 ref lanes, formal arity 2, both arguments lifted).
   */
  private static Map<String, byte[]> programFiles() {
    Map<String, byte[]> files = new HashMap<>();
    files.put("hs/main/Dep.class", moduleClass("hs/main/Dep", 0, 2, 2));
    Map<String, Object> depFn = Map.of("id", bindingId("Dep", "dep"), "refs", List.of(),
        "kind", "function", "label", 0, "arity", 2,
        "arg_reps", List.of("lifted", "lifted"), "result_reps", List.of("lifted"));
    files.put("hs/main/Dep.link.json",
        manifest("Dep", "hs/main/Dep", List.of(depFn), List.of()));
    Map<String, Object> depRef = Map.of("id", bindingId("Dep", "dep"), "arity", 2,
        "arg_reps", List.of("lifted", "lifted"), "result_reps", List.of("lifted"));
    Map<String, Object> rootFn =
        Map.of("id", bindingId(":Main", "main"),
            "refs", List.of(bindingId("Dep", "dep"), orphanId()),
            "kind", "function", "label", 0, "arity", 1, "arg_reps", List.of(),
            "result_reps", List.of("lifted"));
    files.put("hs/main/Main.class", moduleClass("hs/main/Main", 0, 0, 1));
    files.put("hs/main/Main.link.json",
        manifestFull("Main", "hs/main/Main", List.of(rootFn), List.of(depRef),
            List.of(staticSlot(orphanId(), "static")), List.of(), List.of()));
    files.put("hs/main/Orphan.class", moduleClass("hs/main/Orphan", 0, 0, 1));
    files.put("hs/main/Orphan.link.json",
        manifestFull(ORPHAN_MODULE, "hs/main/Orphan",
            List.of(Map.of("id", orphanId(), "refs", List.of(orphanConId()), "kind", "static")),
            List.of(), List.of(),
            List.of(Map.of("id", orphanConId(), "tag", 1, "field_reps", List.of())),
            List.of(Map.of("id", orphanId(), "con", orphanConId(), "args", List.of()))));
    String auxKey = AUX_MODULE + "." + Json.render(auxId());
    files.put(AUX_KLASS + ".class",
        moduleClassEx(AUX_KLASS, Map.of(0, Abi.THUNK),
            Map.of(0, AUX_MODULE + "." + AUX_CAF), auxKey, 0));
    files.put(AUX_KLASS + ".link.json",
        manifestFull(AUX_MODULE, AUX_KLASS, List.of(cafBinding(AUX_MODULE, AUX_CAF, 0)),
            List.of(), List.of(staticSlot(auxId(), "caf")), List.of(), List.of()));
    return files;
  }

  /** Validating link over eager bytes (registry isolated). */
  private static Info[] validatingLink(Map<String, byte[]> files, Linker[] out) throws Exception {
    Linker linker = new Linker(files);
    CafRegistry.RUNTIME.resetForTest();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    try {
      Info[] roots = linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      out[0] = linker;
      return roots;
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  /** Fast relink of a wired image (registry and condy tables isolated). */
  private static Info[] fastLink(Map<String, byte[]> wiredFiles, Linker[] out) throws Exception {
    Linker linker = new Linker(wiredFiles);
    CafRegistry.RUNTIME.resetForTest();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    try {
      Info[] roots = linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      out[0] = linker;
      return roots;
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
  }
}
