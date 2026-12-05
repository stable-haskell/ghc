// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS heap/GC fast-path
 * (closure/thunk-adjacent heap + IORef/registered-root) C2 inline-budget
 * optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code HsArray}, {@code Pap},
 * {@code Con}, {@code HeapClosureOps}, {@code StableTable}): cold
 * refusal/diagnostic string concatenations move out of the hot entries into
 * small cold builders ({@code boundsFailure}/{@code capacityFailure}/
 * {@code shrinkFailure}/{@code cloneSliceFailure}, {@code derivedInfoSlow}/
 * {@code papWordFailure}/{@code papRefFailure}, {@code conWordFailure}/
 * {@code conRefFailure}/{@code anonTagFailure}/{@code tmcForeignFailure},
 * {@code refIndexFailure}/{@code wordIndexFailure}/
 * {@code captureBankFailure}/{@code capturePrefixFailure}/
 * {@code unknownLaneFailure}, {@code staleFailure}/
 * {@code stableNameTypeFailure}), and the {@code HsArray}
 * compare-and-exchange takes the raw-identity fast path (a raw
 * {@code cur == exp} hit skips the holder resolve, mirroring
 * {@code MutVar}). Every refusal class and message is byte-identical;
 * VarHandle/JMM ordering, freeze publication, and INV-STACK-001..005 /
 * INV-HEAP-002 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (touched hot
 *   entries fit {@code FreqInlineSize}, cold helpers present, hot entries
 *   carry zero {@code invokedynamic} string concats);</li>
 *   <li>positive (+): array read/write/freeze/clone/copy round-trips,
 *   holder-transparent CAS sharing, PAP descriptor caching and flat-lane
 *   round-trips, constructor unpack and closure-size measurement, and
 *   stable-pointer/stable-name registration round-trips;</li>
 *   <li>negative (-): bounds, capacity, shape, tag, accumulator, capture,
 *   and stale-handle refusals fail closed with the exact pre-B3 refusal
 *   classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic arrays, constructors,
 * fibers, and tables only, no workload identity, one standard
 * {@code java.vm.info} read for the interpreter label (zero flag-sprawl
 * surface). Harness protocol: {@code ok b3-<name>} per leg; any failure
 * prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsHeapGcB3Check}, plus the
 * {@code -Xint}, compact-headers, and user-FFI variants.
 */
public final class PerfRtsHeapGcB3Check {
  private PerfRtsHeapGcB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  /** Single standard-VM read used only to label interpreter runs. */
  private static final String VM_INFO =
      System.getProperty("java.vm.info", "");

  @SuppressWarnings("unused")
  private static boolean interpretedMode() {
    return VM_INFO.contains("interpreted");
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // --- Regression: real-.class C2 budget oracle. ---

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        var code = mm.code();
        if (code.isEmpty()) {
          continue;
        }
        final int[] shape = {0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                shape[1]++;
              }
            }
          }
        }
        String key = mm.methodName().stringValue() + mm.methodType().stringValue();
        out.put(key, shape);
      }
    }
    return out;
  }

  private static void budget(Map<String, int[]> shapes, String name, String tag, int bound) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      check("budget-present-" + tag, true);
      check("budget-" + tag, e.getValue()[0] <= bound,
          e.getKey() + "=" + e.getValue()[0] + "B (bound " + bound + "B)");
    }
    if (!found) {
      check("budget-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> arr = codeShapes(HsArray.class);
    Map<String, int[]> pap = codeShapes(Pap.class);
    Map<String, int[]> heap = codeShapes(HeapClosureOps.class);
    Map<String, int[]> stable = codeShapes(StableTable.class);
    Map<String, int[]> con = codeShapes(Con.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(arr, "read", "hsarray-read", 325);
    budget(arr, "write", "hsarray-write", 325);
    budget(arr, "compareAndExchange", "hsarray-cas", 325);
    budget(pap, "derivedInfo", "pap-derivedinfo", 325);
    budget(pap, "resolvedFun", "pap-resolvedfun", 325);
    budget(heap, "refField", "heap-reffield", 325);
    budget(heap, "wordField", "heap-wordfield", 325);
    budget(heap, "closureSize", "heap-closuresize", 325);
    budget(stable, "deRef", "stable-deref", 325);
    budget(stable, "free", "stable-free", 325);
    budget(stable, "stableNameToInt", "stable-nametoint", 325);
    budget(con, "of0", "con-of0", 325);
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, int[]> arr = codeShapes(HsArray.class);
    Map<String, int[]> pap = codeShapes(Pap.class);
    Map<String, int[]> heap = codeShapes(HeapClosureOps.class);
    Map<String, int[]> stable = codeShapes(StableTable.class);
    Map<String, int[]> con = codeShapes(Con.class);
    Map<String, Map<String, int[]>> owners = Map.of(
        "HsArray", arr, "Pap", pap, "HeapClosureOps", heap,
        "StableTable", stable, "Con", con);
    String[] hot = {"read", "write", "compareAndExchange", "derivedInfo",
        "resolvedFun", "refField", "wordField", "closureSize", "deRef",
        "free", "stableNameToInt", "of0"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + " indy=" + e.getValue()[1]);
          }
        }
      }
    }
    check("hot-zero-indy", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"HsArray#boundsFailure", "HsArray#capacityFailure",
        "HsArray#shrinkFailure", "HsArray#cloneSliceFailure",
        "Pap#derivedInfoSlow", "Pap#papWordFailure", "Pap#papRefFailure",
        "Con#conWordFailure", "Con#conRefFailure",
        "Con#anonTagFailure", "Con#tmcForeignFailure",
        "HeapClosureOps#refIndexFailure", "HeapClosureOps#wordIndexFailure",
        "HeapClosureOps#captureBankFailure", "HeapClosureOps#capturePrefixFailure",
        "HeapClosureOps#unknownLaneFailure",
        "StableTable#staleFailure", "StableTable#stableNameTypeFailure"};
    List<String> missing = new ArrayList<>();
    for (String helper : helpers) {
      String cls = helper.substring(0, helper.indexOf('#'));
      String method = helper.substring(helper.indexOf('#') + 1);
      boolean found = false;
      try {
        Class<?> c = Class.forName("ghcjvm.rts." + cls);
        for (java.lang.reflect.Method m : c.getDeclaredMethods()) {
          if (m.getName().equals(method)) {
            found = true;
            break;
          }
        }
      } catch (ClassNotFoundException e) {
        found = false;
      }
      if (!found) {
        missing.add(helper);
      }
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  // --- Positive (+): array read/write/freeze/clone/copy round-trips. ---

  private static void hsArrayRows() {
    HsArray a = HsArray.newFilled(4, null);
    a.write(0, "zero");
    a.write(3, "three");
    check("hsarray-read-write",
        "zero".equals(a.read(0)) && "three".equals(a.read(3)) && a.read(1) == null,
        "lane mismatch");
    check("hsarray-length", a.length() == 4 && a.capacity() == 4, "shape");
    // Mutable path keeps VarHandle ordering; frozen path is a plain load.
    check("hsarray-mutable-unfrozen", !a.isFrozen(), "flag");
    HsArray frozen = a.unsafeFreeze();
    check("hsarray-freeze-alias", frozen == a && a.isFrozen(), "alias");
    check("hsarray-frozen-read", "zero".equals(frozen.read(0)), "frozen lane");
    a.unsafeThaw();
    check("hsarray-thaw", !a.isFrozen(), "flag");
    HsArray copy = a.freezeCopy();
    check("hsarray-freezecopy",
        copy.isFrozen() && "three".equals(copy.read(3)) && copy.length() == 4,
        "copy");
    HsArray slice = a.freezeSlice(1, 2);
    check("hsarray-freezeslice",
        slice.isFrozen() && slice.length() == 2 && slice.read(1) == null,
        "slice");
    HsArray clone = a.cloneSlice(0, 2);
    check("hsarray-cloneslice",
        !clone.isFrozen() && clone.length() == 2 && "zero".equals(clone.read(0)),
        "clone");
    HsArray dst = HsArray.newFilled(4, null);
    a.copyTo(dst, 0, 0, 4);
    check("hsarray-copyto",
        "zero".equals(dst.read(0)) && "three".equals(dst.read(3)), "copyTo");
    // Zero-length copy is side-effect-free even on empty arrays.
    HsArray empty = new HsArray(0);
    empty.copyTo(new HsArray(0), 0, 0, 0);
    check("hsarray-copyto-empty", true);
    a.shrink(2);
    check("hsarray-shrink", a.length() == 2 && "zero".equals(a.read(0)), "shrink");
    Object[] wrapped = {"w0", "w1"};
    HsArray w = HsArray.wrapFrozen(wrapped);
    check("hsarray-wrapfrozen",
        w.isFrozen() && w.length() == 2 && "w1".equals(w.read(1)), "wrap");
  }

  private static void hsArrayCasRows() {
    HsArray a = HsArray.newFilled(1, "old");
    // Raw-identity hit: the stored reference swaps with zero resolve cost.
    Object prev = a.compareAndExchange(0, "old", "new");
    check("hsarray-cas-hit",
        "old".equals(prev) && "new".equals(a.read(0)), "swap " + prev);
    // Mismatch returns the witness without writing.
    Object witness = a.compareAndExchange(0, "other", "lost");
    check("hsarray-cas-miss",
        "new".equals(witness) && "new".equals(a.read(0)), "witness " + witness);
    // Contended retry still converges on the winner.
    Object prev2 = a.compareAndExchange(0, "new", "new2");
    check("hsarray-cas-retry",
        "new".equals(prev2) && "new2".equals(a.read(0)), "retry " + prev2);
  }

  // --- Positive (+): PAP descriptor caching and flat-lane round-trips. ---

  private static Info funInfo(String name) {
    return Info.block(new Code() {
      @Override
      public int run(int label, Fiber f) {
        return f.fault("b3 fun entered");
      }

      @Override
      public Info info(int label) {
        return Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
      }
    }, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
  }

  private static void papRows() {
    Info fun = funInfo("b3-pap-fun");
    Pap.W1 w1 = new Pap.W1(fun, 0x1234L, 1);
    // The cached hit returns the identical descriptor with one load.
    check("pap-derivedinfo-cached", w1.info() == w1.info(), "identity");
    check("pap-w1-word", w1.wordAt(0) == 0x1234L && w1.wordCount() == 1, "lane");
    check("pap-w1-refcount", w1.refCount() == 0, "refs");
    long[] words = new long[1];
    w1.copyWordsInto(words, 0);
    check("pap-w1-copy", words[0] == 0x1234L, "copy");
    Pap.R1 r1 = new Pap.R1(fun, "cap", 1);
    check("pap-r1-ref", "cap".equals(r1.refAt(0)) && r1.refCount() == 1, "lane");
    Object[] refs = new Object[1];
    r1.copyRefsInto(refs, 0);
    check("pap-r1-copy", "cap".equals(refs[0]), "copy");
    // resolvedFun on a real entry is the identity fast path.
    check("pap-resolvedfun", w1.resolvedFun() == fun, "resolve");
    Pap.C0 c0 = new Pap.C0(fun, 1);
    check("pap-c0-shape",
        c0.wordCount() == 0 && c0.refCount() == 0 && c0.info() == w1.info(),
        "flat descriptor");
  }

  // --- Positive (+): constructor unpack and closure-size measurement. ---

  private static void conRows() {
    // of0 caches the small-tag nullaries by identity.
    check("con-of0-cached", Con.of0(3) == Con.of0(3), "cache");
    Con w1 = Con.ofWord1(1, 0x77L);
    check("con-word1-roundtrip", w1.word(0) == 0x77L && w1.wordCount() == 1, "lane");
    Con r2 = Con.ofRef2(2, "a", "b");
    check("con-r2-roundtrip",
        "a".equals(r2.ref(0)) && "b".equals(r2.ref(1)) && r2.refCount() == 2,
        "refs");
    check("con-tag", Con.ofWord1(9, 0L).tag() == 9, "tag");
  }

  private static void heapClosureRows() {
    Con w1 = Con.ofWord1(1, 0x5aL);
    check("heap-wordfield", HeapClosureOps.wordField(w1, 0) == 0x5aL, "word");
    Con r2 = Con.ofRef2(2, "x", "y");
    check("heap-reffield",
        "x".equals(HeapClosureOps.refField(r2, 0))
            && "y".equals(HeapClosureOps.refField(r2, 1)),
        "refs");
    long[] words = HeapClosureOps.captureWords(new long[] {1L, 2L, 3L}, 2);
    check("heap-capture-words",
        words.length == 2 && words[0] == 1L && words[1] == 2L, "words");
    Object[] refsCap = HeapClosureOps.captureRefs(new Object[] {"p", "q"}, 1);
    check("heap-capture-refs",
        refsCap.length == 1 && "p".equals(refsCap[0]), "refs");
    // Explicit ordinary nullary with empty manifest tags measures 2 words,
    // clears the stale reference lane, and leaves the stack untouched.
    Info nothing = Info.constructor("B3.Nothing", 1, new byte[0], new String[0]);
    Con nil = Con.make(nothing, new long[0], new Object[0]);
    Fiber f = bareFiber();
    f.w[0] = 0x123456789abcdef0L;
    f.r[0] = nil;
    int status = HeapClosureOps.closureSize(f, nil);
    check("heap-closuresize",
        status == Abi.RETURN && f.w[0] == 2L, "status=" + status + " w0=" + f.w[0]);
    check("heap-closuresize-clears",
        f.r[0] == null && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
        "lanes");
  }

  // --- Positive (+): stable-pointer/stable-name registration round-trips. ---

  private static void stableRows() {
    StableTable t = new StableTable();
    Object referent = new Object();
    StableTable.StablePtr sp = t.mkPtr(referent);
    check("stable-mk-deref", t.deRef(sp.id) == referent, "deref");
    check("stable-contains", t.contains(sp), "contains");
    check("stable-findptr", t.findPtr(sp.id) == sp, "find");
    check("stable-getbyid", t.getById(sp.id) == sp, "get");
    t.free(sp.id);
    check("stable-free", t.findPtr(sp.id) == null && !t.contains(sp), "free");
    Object key = new Object();
    Object name = StableTable.makeStableName(key);
    check("stable-name-roundtrip",
        name instanceof StableTable.StableName
            && StableTable.makeStableName(key).equals(name)
            && StableTable.stableNameToInt(name) >= 1L,
        "name");
  }

  // --- Negative (-): byte-identical refusal classes and messages. ---

  private static void refusesExact(
      String name, Class<? extends Throwable> type, String exact, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure) && exact.equals(failure.getMessage()),
          "threw [" + failure + "] want [" + exact + "]");
      return;
    }
    check(name, false, "admitted");
  }

  private static void negativeRows() {
    HsArray a = HsArray.newFilled(2, null);
    refusesExact("neg-hsarray-bounds-read", IndexOutOfBoundsException.class,
        "5 of 2", () -> a.read(5));
    refusesExact("neg-hsarray-bounds-write", IndexOutOfBoundsException.class,
        "-1 of 2", () -> a.write(-1, "x"));
    refusesExact("neg-hsarray-capacity", IllegalArgumentException.class,
        "capacity -3", () -> new HsArray(-3));
    refusesExact("neg-hsarray-shrink", IndexOutOfBoundsException.class,
        "shrink 9 of 2", () -> a.shrink(9));
    refusesExact("neg-hsarray-cloneslice", IndexOutOfBoundsException.class,
        "cloneSlice 1,2", () -> a.cloneSlice(1, 2));
    refusesExact("neg-hsarray-bounds-cas", IndexOutOfBoundsException.class,
        "7 of 2", () -> a.compareAndExchange(7, null, null));

    Info fun = funInfo("b3-pap-neg");
    Pap.W1 w1 = new Pap.W1(fun, 1L, 1);
    refusesExact("neg-pap-wordat", IndexOutOfBoundsException.class,
        "W1 carries no word field 5", () -> w1.wordAt(5));
    refusesExact("neg-pap-refat", IndexOutOfBoundsException.class,
        "W1 carries no reference field 0", () -> w1.refAt(0));

    Con cw = Con.ofWord1(1, 1L);
    refusesExact("neg-con-wordat", IndexOutOfBoundsException.class,
        "W1 carries no word field 1", () -> cw.word(1));
    refusesExact("neg-con-refat", IndexOutOfBoundsException.class,
        "W1 carries no reference field 0", () -> cw.ref(0));
    refusesExact("neg-con-anontag", IllegalArgumentException.class,
        "anonymous constructor tag must be >= 0, got -1", () -> Con.of0(-1));
    refusesExact("neg-con-tmcforeign", IllegalArgumentException.class,
        "tmcSlabPrepend: foreign accumulator java.lang.Object",
        () -> Con.tmcSlabPrepend(fun, "elem", new Object()));

    refusesExact("neg-heap-ref-noncon", IllegalStateException.class,
        "REFUSED: refField on a non-constructor value"
            + " (partial: ordinary boxed DataCons only)",
        () -> HeapClosureOps.refField(new Object(), 0));
    refusesExact("neg-heap-ref-index", IllegalStateException.class,
        "REFUSED: refField index 0 outside constructor shape W1",
        () -> HeapClosureOps.refField(cw, 0));
    refusesExact("neg-heap-word-noncon", IllegalStateException.class,
        "REFUSED: wordField on a non-constructor value"
            + " (partial: ordinary boxed DataCons only)",
        () -> HeapClosureOps.wordField(new Object(), 0));
    refusesExact("neg-heap-capture-bank", NullPointerException.class,
        "HeapClosureOps.capture word bank",
        () -> HeapClosureOps.captureWords(null, 0));
    refusesExact("neg-heap-capture-prefix", IllegalArgumentException.class,
        "REFUSED: captured word prefix outside register bank (count=9, length=2)",
        () -> HeapClosureOps.captureWords(new long[] {1L, 2L}, 9));
    // closureSize# on a non-constructor non-THUNK value faults (never
    // enters) with the REFUSED diagnostic and preserves w[0].
    Fiber f = bareFiber();
    f.w[0] = 0x123456789abcdef0L;
    int status = HeapClosureOps.closureSize(f, new Object());
    check("neg-heap-closuresize-refuses",
        status == Abi.FAULT
            && f.faultMessage() != null
            && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("closureSize#")
            && f.w[0] == 0x123456789abcdef0L,
        "status=" + status + " fault=" + f.faultMessage());

    StableTable t = new StableTable();
    refusesExact("neg-stable-stale-deref", IllegalStateException.class,
        "stale StablePtr 42", () -> t.deRef(42L));
    refusesExact("neg-stable-stale-free", IllegalStateException.class,
        "stale StablePtr 43", () -> t.free(43L));
    refusesExact("neg-stable-nametype", IllegalStateException.class,
        "REFUSED: stableNameToInt# on non-StableName java.lang.Object",
        () -> StableTable.stableNameToInt(new Object()));
    refusesExact("neg-stable-mkname-null", IllegalStateException.class,
        "REFUSED: makeStableName# on null referent",
        () -> StableTable.makeStableName(null));
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroIndy();
    coldHelpersPresent();
    hsArrayRows();
    hsArrayCasRows();
    papRows();
    conRows();
    heapClosureRows();
    stableRows();
    negativeRows();
    if (FAILURES.isEmpty()) {
      System.out.println("b3-heapgc checks " + passed + " passed"
          + " (vm.info=" + VM_INFO + ")");
    } else {
      System.out.println("b3-heapgc FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
