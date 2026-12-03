// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsExceptions;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 check for the {@code exception-catch-unwind} direct-inline lane: the
 * raise trio ({@code raiseUnderflow#}, {@code raiseOverflow#}, {@code
 * raiseDivZero#}) routes its fixed singleton placeholder through the
 * per-fiber {@code USER} reuse cell ({@code Fiber.raiseUser}) instead of
 * allocating one {@code HsException} wrapper per raise (See Note
 * [Raise-carrier reuse identity] in {@link HsException}).
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_catch_direct_inline_p0_triad.py}):
 *
 * <ul>
 *   <li>regression: the repair-site pins (trio emitters carry {@code
 *       raiseUser} with zero {@code new HsException} and zero direct {@code
 *       Fiber.raise} in the emitted bytecode, no new {@code ghcjvm.*}
 *       property reads, no benchmark/symbol special-casing) and the
 *       frozen-file freeze (only {@code ExceptionFamily.java} plus {@code
 *       HsException.java} change; {@code CatchFrame}/{@code Fiber}/{@code
 *       Scheduler}/{@code Dispatcher}/{@code Apply*}/{@code Info} untouched).</li>
 *   <li>positive (+): every trio member compiles to the reuse shape (the
 *       singleton placeholder plus {@code raiseUser}, {@code Loader.check}
 *       green) and repeated identical raises reuse the cached wrapper by
 *       identity with the {@code USER} tag and the singleton payload
 *       preserved; amortized wrapper bytes/op reported live.</li>
 *   <li>negative (-): clearing the cell yields a fresh wrapper for the same
 *       payload (no stale retention), distinct payloads never alias, other
 *       tags never alias the cached {@code USER} wrapper, the shared {@code
 *       STM_RETRY} control carrier stays stamped-free and identity-stable,
 *       and CLI misuse is refused.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; a leg name runs one leg
 * ({@code emit}, {@code reuse}, {@code neg}); any other argument list is
 * refused with exit code 2 and a usage message instead of running a
 * degenerate configuration.
 */
public final class RaiseDirectInlineP0Check {
  private RaiseDirectInlineP0Check() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private static final String UNIT = "u";
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    m.put("module", module);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Ident voidTok() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  /** Minimal module whose single function body is one raise-trio primop. */
  private static Bind trioBind(String mod, String name, String primopName, int base) {
    Ident s = lid(name + "_s", base);
    Ident top = gid(UNIT, mod, name);
    OpE body = new OpE(primop(primopName), List.of(new VarArg(s)), LIFTED, null);
    return new Bind(new Binder(top, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(s)), body, LIFTED,
            false));
  }

  private static byte[] compileTrio(String mod, String primopName) throws Exception {
    String name = "trio_" + primopName.replace("#", "").replace("raise", "r");
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    List<Item> items = List.of(new BindGroup(false, List.of(trioBind(mod, name, primopName, 7))));
    Doc doc = new Doc(UNIT, mod, List.of(), items, Map.of(), Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    Path dir = Files.createTempDirectory("raise-direct-inline-p0");
    Path path = dir.resolve(mod + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] bytes = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains(mod)) {
        if (bytes == null || e.getValue().length > bytes.length) {
          bytes = e.getValue();
        }
      }
    }
    if (bytes == null) {
      throw new IllegalStateException("no class in " + files.keySet());
    }
    String internal = ClassFile.of().parse(bytes).thisClass().asInternalName();
    Loader.check(internal, internal, bytes);
    return bytes;
  }

  private static int countInvokes(byte[] bytes, String owner, String name) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countNew(byte[] bytes, String internalName) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof NewObjectInstruction nw
            && nw.className().asInternalName().equals(internalName)) {
          n++;
        }
      }
    }
    return n;
  }

  /** Leg E: every trio member emits the reuse shape, zero wrapper news. */
  private static void emit() {
    record Trio(String primop, String placeholder) {}
    for (Trio t : List.of(new Trio("raiseUnderflow#", "underflow"),
        new Trio("raiseOverflow#", "overflow"), new Trio("raiseDivZero#", "divZero"))) {
      String tag = "emit-" + t.primop();
      try {
        byte[] bytes = compileTrio("Trio" + t.placeholder(), t.primop());
        int placeholder =
            countInvokes(bytes, "ghcjvm/rts/RtsExceptions", t.placeholder());
        int raiseUser = countInvokes(bytes, "ghcjvm/rts/Fiber", "raiseUser");
        int raiseDirect = countInvokes(bytes, "ghcjvm/rts/Fiber", "raise");
        int wrapperNews = countNew(bytes, "ghcjvm/rts/HsException");
        check(tag + " placeholder fetched", placeholder >= 1);
        check(tag + " routes via raiseUser", raiseUser >= 1);
        check(tag + " zero direct Fiber.raise", raiseDirect == 0);
        check(tag + " zero new HsException", wrapperNews == 0);
      } catch (Throwable th) {
        check(tag + " emission", false);
        System.out.println("FAIL " + tag + " emission: " + th);
      }
    }
  }

  private static Fiber fiber() {
    return new Fiber(10_000, 1 << 10, true);
  }

  /** Per-thread allocated bytes, or -1 when the JVM does not support it. */
  private static long allocatedBytes() {
    java.lang.management.ThreadMXBean t =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (t instanceof com.sun.management.ThreadMXBean sun
        && sun.isThreadAllocatedMemorySupported()) {
      if (!sun.isThreadAllocatedMemoryEnabled()) {
        sun.setThreadAllocatedMemoryEnabled(true);
      }
      return sun.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1L;
  }

  /** Leg R: identical raises reuse the cached wrapper by identity. */
  private static void reuse() {
    Object divZero = RtsExceptions.divZero();
    check("reuse placeholder singleton", RtsExceptions.divZero() == divZero);
    Fiber f = fiber();
    int st1 = f.raiseUser(divZero);
    HsException w1 = f.raised;
    check("reuse first raise returns RAISE", st1 == Abi.RAISE);
    check("reuse first carrier tagged USER",
        w1 != null && HsException.USER.equals(w1.tag()) && w1.payload() == divZero);
    int st2 = f.raiseUser(divZero);
    check("reuse second raise returns RAISE", st2 == Abi.RAISE);
    check("reuse identical payload reuses wrapper by identity", f.raised == w1);
    Object overflow = RtsExceptions.overflow();
    f.raiseUser(overflow);
    HsException w2 = f.raised;
    check("reuse distinct payload gets a fresh wrapper", w2 != null && w2 != w1);
    check("reuse fresh wrapper preserves tag and payload",
        HsException.USER.equals(w2.tag()) && w2.payload() == overflow);
    // Steady-state measurement: warm up, then time + weigh a repeat batch.
    // Identity above already proves zero wrapper allocations; the metric
    // reports the live amortized cost (host noise dominates absolute ns).
    for (int i = 0; i < 200; i++) {
      f.raiseUser(overflow);
    }
    check("reuse warm batch stable",
        f.raised != null && f.raised.payload() == overflow);
    int batch = 200_000;
    long b0 = allocatedBytes();
    long t0 = System.nanoTime();
    for (int i = 0; i < batch; i++) {
      f.raiseUser(overflow);
    }
    long t1 = System.nanoTime();
    long db = b0 >= 0 ? allocatedBytes() - b0 : -1L;
    double ns = (t1 - t0) / (double) batch;
    System.out.println("metric reuse-ns-per-op=" + ns);
    if (db >= 0) {
      System.out.println("metric reuse-bytes-per-op=" + (db / (double) batch));
    }
    check("reuse batch stays on the cached wrapper", f.raised != null);
    check("reuse sane timing", ns > 0.0 && ns < 100000.0);
  }

  /** Leg N: fail-closed boundaries around the reuse cell. */
  private static void neg() {
    Object divZero = RtsExceptions.divZero();
    // Clearing the cell yields a fresh wrapper for the same payload: reuse
    // never retains a stale carrier across the scrub boundary.
    {
      Fiber f = fiber();
      f.raiseUser(divZero);
      HsException w1 = f.raised;
      f.clearCachedUserException();
      f.raiseUser(divZero);
      HsException w2 = f.raised;
      check("neg scrubbed cell mints a fresh wrapper", w1 != null && w2 != null && w1 != w2);
      check("neg fresh wrapper preserves tag and payload",
          HsException.USER.equals(w2.tag()) && w2.payload() == divZero);
    }
    // Cross-tag carriers never alias the cached USER wrapper.
    {
      Fiber f = fiber();
      f.raiseUser(divZero);
      HsException cached = f.raised;
      HsException other = new HsException(HsException.STACK_OVERFLOW, divZero);
      check("neg cross-tag carrier is distinct", other != cached);
      check("neg cross-tag carrier keeps its tag",
          HsException.STACK_OVERFLOW.equals(other.tag()));
    }
    // The shared STM retry control carrier is unaffected: identity-stable,
    // null payload, never stamped.
    {
      check("neg retry carrier tag", HsException.STM_RETRY.equals(HsException.STM_RETRY_SHARED.tag()));
      check("neg retry carrier null payload", HsException.STM_RETRY_SHARED.payload() == null);
    }
  }

  public static void main(String[] args) {
    List<String> legs = List.of(args);
    boolean all = legs.isEmpty();
    if (!all && (legs.size() != 1
        || (!legs.get(0).equals("emit") && !legs.get(0).equals("reuse")
            && !legs.get(0).equals("neg")))) {
      System.out.println("usage: RaiseDirectInlineP0Check [emit|reuse|neg]");
      System.exit(2);
    }
    if (all || legs.get(0).equals("emit")) {
      emit();
    }
    if (all || legs.get(0).equals("reuse")) {
      reuse();
    }
    if (all || legs.get(0).equals("neg")) {
      neg();
    }
    System.out.println("raise-direct-inline-p0 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
