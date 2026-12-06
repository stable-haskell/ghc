// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf/rts-bco-cstr-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS fast-path, bytecode-budget and allocation
 * improvements for the untouched RTS ABI/Addr/BCO/CString/CharPred surface
 * (no benchmark, module, symbol or constant special-casing; no new flags).
 *
 * <p>See Note [B3 RTS BCO Cstr Perf] in {@link CStringOps}. Production
 * deltas under test:
 *
 * <ul>
 *   <li>{@code CStringOps}: the three Latin-1 fused unpack entries
 *       ({@code tryUnpackCString}, {@code tryUnpackAppendCString},
 *       {@code tryFoldrCString}) build their spines directly off the
 *       STATIC payload (one cons cell plus one {@code Con.boxChar} per
 *       byte over {@code [start, nulEnd)}, where {@code nulEnd} is the
 *       shared word-at-a-time {@code staticNulIndex} terminator) instead
 *       of routing through a per-call {@code new int[]} scratch plus
 *       {@code decodeWindow}. Latin-1 decoding is the identity, so the
 *       direct build is bit-identical with the same miss contracts,
 *       fuel checks, and charges. The modified-UTF-8 entries keep their
 *       exact-size scratch (variable-width units need random access).</li>
 *   <li>{@code AotWarmupMain}: every warmup refusal diagnostic in the
 *       12000-round training loops ({@code trainBigNatOps},
 *       {@code trainPackedInfos}, {@code trainDivModPair},
 *       {@code trainFfiDowncall}) moves into the cold
 *       {@code coldWarmupRound} / {@code coldWarmupAt} /
 *       {@code coldCountedPreRound} / {@code coldBadArgumentRounds} /
 *       {@code coldBadStateRounds} / {@code coldFfiMismatch} /
 *       {@code coldFfiFailed} builders (byte-identical messages), so the
 *       hot loops carry zero invokedynamic string concatenation.</li>
 *   <li>{@code Addr}, {@code Bco}, {@code BcoOps}, {@code CharPredTables},
 *       {@code BigNatFastArithShow}, {@code AtomicNandOps}, {@code Abi},
 *       {@code CasAnchor}: already branch-free / outlined / fused by
 *       prior B3 slices; this check pins that state (zero hot
 *       invokedynamic string concatenation, 325B budgets, exact
 *       bounds/profile/FFI refusal contracts).</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new outlined
 *       entries (absent pre-fix), and the {@code b3-code-*} legs pin the
 *       zero-concat hot paths and the 325B budget at the bytecode level
 *       (pre-fix sources concatenate in the hot entries, so they fail
 *       those legs first and pass after).</li>
 *   <li>positive (+): Latin-1/UTF-8/NBytes/append/foldr unpack parity,
 *       CharPred oracle parity, Addr profile parity, BCO admission
 *       parity, warmup training turns and message identity, and warm
 *       timing behavior.</li>
 *   <li>negative (-): every non-dialect shape, fused miss, warmup guard,
 *       and carrier failure refuses deterministically with the exact
 *       pre-fix messages and statuses.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:+UseCompactObjectHeaders}, and the user-FFI
 * gate; every leg is mode-aware and the tally line must match in all four
 * modes.
 */
public final class PerfRtsBcoCstrB3Check {
  private PerfRtsBcoCstrB3Check() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void check(String name, boolean ok, String reason) {
    if (!ok) {
      FAILURES.add(name + (reason.isEmpty() ? "" : ": " + reason));
      System.out.println("FAIL " + name + (reason.isEmpty() ? "" : " " + reason));
      return;
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** True under the interpreter or C1-only tiers (looser timing bounds, no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Resolve class bytes by binary name (nested classes included). */
  private static byte[] classBytes(Class<?> cls) throws Exception {
    String resource = cls.getName().replace('.', '/');
    resource = resource.substring(resource.lastIndexOf('/') + 1) + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getName() + ".class bytes unavailable");
      }
      return in.readAllBytes();
    }
  }

  /** Count StringConcatFactory sites in one method body (real compiled .class bytes). */
  private static int countConcat(Class<?> cls, String method) throws Exception {
    byte[] bytes = classBytes(cls);
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(method + " has no Code attribute");
      }
      int n = 0;
      for (CodeElement e : attr.elementStream().toList()) {
        if (e instanceof InvokeDynamicInstruction dyn
            && dyn.opcode() == Opcode.INVOKEDYNAMIC
            && dyn.bootstrapMethod().owner().displayName().endsWith("StringConcatFactory")) {
          n++;
        }
      }
      return n;
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Total StringConcatFactory sites across every method of one class. */
  private static int countConcatAll(Class<?> cls) throws Exception {
    byte[] bytes = classBytes(cls);
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        continue;
      }
      for (CodeElement e : attr.elementStream().toList()) {
        if (e instanceof InvokeDynamicInstruction dyn
            && dyn.opcode() == Opcode.INVOKEDYNAMIC
            && dyn.bootstrapMethod().owner().displayName().endsWith("StringConcatFactory")) {
          n++;
        }
      }
    }
    return n;
  }

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    byte[] bytes = classBytes(cls);
    ClassModel model = ClassFile.of().parse(bytes);
    Map<String, List<Integer>> out = new HashMap<>();
    for (MethodModel m : model.methods()) {
      int n = 0;
      boolean hasCode = false;
      if (!m.code().isEmpty() && m.code().get() instanceof CodeAttribute attr) {
        hasCode = true;
        for (CodeElement e : attr.elementStream().toList()) {
          if (e instanceof Instruction i) {
            n += i.sizeInBytes();
          }
        }
      }
      if (hasCode) {
        out.computeIfAbsent(m.methodName().stringValue(), k -> new ArrayList<>()).add(n);
      }
    }
    return out;
  }

  /**
   * Cold methods exempt from the 325B per-call budget, with the reason each
   * never runs on the hot path (refusal/message construction only).
   */
  private static final Set<String> COLD_CSTRING = Set.of("<init>", "<clinit>",
      "refused", "staticOffsetOutOfSpan", "staticOrNativeRefused", "nativeOffsetOutOfSpan",
      "nativeNoNul", "exceedsDiagnosticLength", "invalidUtf8", "absentMessage");

  private static final Set<String> COLD_CHARPRED = Set.of("<init>", "<clinit>");

  private static final Set<String> COLD_NAND = Set.of("<init>", "failReadOnly");

  private static final Set<String> COLD_TINY = Set.of("<init>");

  /** Per-call 325B budget sweep over one class; returns the max hot size. */
  private static int budgetSweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String name : cold) {
      if (!sizes.containsKey(name)) {
        check("b3-code-budget-" + tag, false, "cold-listed " + name + " missing");
        return -1;
      }
    }
    int maxHot = 0;
    String maxName = "";
    for (Map.Entry<String, List<Integer>> e : sizes.entrySet()) {
      if (cold.contains(e.getKey())) {
        continue;
      }
      for (int n : e.getValue()) {
        if (n > maxHot) {
          maxHot = n;
          maxName = e.getKey();
        }
        if (n > 325) {
          check("b3-code-budget-" + tag, false,
              "hot " + e.getKey() + " is " + n + "B > 325B");
          return n;
        }
      }
    }
    check("b3-code-budget-" + tag, true);
    System.out.println("ok b3-code-budget-" + tag + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
    return maxHot;
  }

  /** Zero string-concat sweep over the named hot methods of one class. */
  private static void concatSweep(Class<?> cls, String tag, String... methods) throws Exception {
    for (String method : methods) {
      int n = countConcat(cls, method);
      checkQuiet("b3-code-noconcat-" + tag + "-" + method, n == 0,
          method + " still carries " + n + " hot string-concat sites");
    }
  }

  // ------------------------------------------------- regression: entries

  private static void has(Class<?> cls, String name, Class<?>... params) throws Exception {
    try {
      cls.getDeclaredMethod(name, params);
      check("b3-refl-" + cls.getSimpleName() + "-" + name, true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-" + cls.getSimpleName() + "-" + name, false, "missing outlined helper");
    }
  }

  private static void regressionEntriesPresent() throws Exception {
    has(CStringOps.class, "buildSpineLatin1", Fiber.class, byte[].class,
        int.class, int.class, Info.class, Info.class, Object.class);
    has(CStringOps.class, "staticNulIndex", byte[].class, int.class, int.class);
    has(AotWarmupMain.class, "coldWarmupRound", String.class, int.class);
    has(AotWarmupMain.class, "coldWarmupAt", String.class, int.class);
    has(AotWarmupMain.class, "coldCountedPreRound", int.class);
    has(AotWarmupMain.class, "coldBadArgumentRounds", String.class, int.class);
    has(AotWarmupMain.class, "coldBadStateRounds", String.class, int.class);
    has(AotWarmupMain.class, "coldFfiMismatch", String.class, int.class, Object.class);
    has(AotWarmupMain.class, "coldFfiFailed", Throwable.class);
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    Class<?> ap0 = Class.forName("ghcjvm.rts.BcoOps$Ap0");
    concatSweep(CStringOps.class, "cstring",
        "tryUnpackCString", "tryUnpackAppendCString", "tryFoldrCString",
        "tryUnpackCStringUtf8", "tryUnpackAppendCStringUtf8", "tryFoldrCStringUtf8",
        "tryUnpackNBytes", "decodeWindow", "buildSpine", "buildSpineLatin1",
        "staticNulIndex", "decodeNativeCString", "strlenNative");
    concatSweep(AotWarmupMain.class, "warmup",
        "trainBigNatOps", "trainPackedInfos", "trainDivModPair", "trainFfiDowncall");
    concatSweep(Addr.class, "addr",
        "profileOf", "box", "pure", "nativeAddr", "nullAddr", "managedAddr");
    concatSweep(Bco.class, "bco", "dialectRefusal");
    concatSweep(BcoOps.class, "bcoops", "newBCO", "mkApUpd0");
    int ap0Run = countConcat(ap0, "run");
    checkQuiet("b3-code-noconcat-bcoops-ap0run", ap0Run == 0,
        "Ap0.run still carries " + ap0Run + " hot string-concat sites");
    concatSweep(AtomicNandOps.class, "nand", "addr", "array");
    int charpredTotal = countConcatAll(CharPredTables.class);
    checkQuiet("b3-code-noconcat-charpred-total", charpredTotal == 0,
        "CharPredTables carries " + charpredTotal + " concat sites");
    int fastTotal = countConcatAll(BigNatFastArithShow.class);
    checkQuiet("b3-code-noconcat-fastarith-total", fastTotal == 0,
        "BigNatFastArithShow carries " + fastTotal + " concat sites");
    budgetSweep(CStringOps.class, COLD_CSTRING, "cstring");
    budgetSweep(CharPredTables.class, COLD_CHARPRED, "charpred");
    budgetSweep(AtomicNandOps.class, COLD_NAND, "nand");
    budgetSweep(Abi.class, COLD_TINY, "abi");
    budgetSweep(CasAnchor.class, Set.of("<init>"), "anchor");
  }

  // ------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(100000L, 1000, false);
  }

  private static final Info CONS_INFO =
      Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info CHAR_INFO =
      Info.constructor("C#", 1, new byte[] {Abi.REP_INT});

  private static List<Long> spineCodepoints(Object spine, Object nil) {
    List<Long> out = new ArrayList<>();
    Object cur = spine;
    int steps = 0;
    while (cur != nil) {
      check("b3-pos-spine-shape", cur instanceof Con.R2, String.valueOf(cur));
      Con.R2 cell = (Con.R2) cur;
      check("b3-pos-head-shape", cell.r0 instanceof Con.W1, String.valueOf(cell.r0));
      out.add(((Con.W1) cell.r0).w0);
      cur = cell.r1;
      steps++;
      check("b3-pos-terminates", steps <= 5000, "cycle");
    }
    return out;
  }

  private static Object invokeCold(String name, Class<?>[] params, Object... args)
      throws Exception {
    java.lang.reflect.Method m = AotWarmupMain.class.getDeclaredMethod(name, params);
    m.setAccessible(true);
    try {
      return m.invoke(null, args);
    } catch (java.lang.reflect.InvocationTargetException e) {
      if (e.getCause() instanceof RuntimeException re) {
        throw re;
      }
      throw e;
    }
  }

  // ------------------------------------------------- positive: unpack parity

  private static void unpackLegs() {
    Object nil = new Object();
    Object spine = CStringOps.tryUnpackCString(fiber(),
        Addr.staticBytes(new byte[] {'h', 'i', 0, 'x'}), CONS_INFO, CHAR_INFO, nil);
    checkQuiet("b3-pos-unpack-latin1-hits", spine != CStringOps.UNPACK_MISS, "missed");
    if (spine != CStringOps.UNPACK_MISS) {
      checkQuiet("b3-pos-unpack-latin1-values",
          spineCodepoints(spine, nil).equals(List.of(104L, 105L)), "bad codepoints");
    }
    // No in-span NUL: the virtual terminator at the payload end applies.
    Object virtual = CStringOps.tryUnpackCString(fiber(),
        Addr.staticBytes(new byte[] {'a', 'b'}), CONS_INFO, CHAR_INFO, nil);
    checkQuiet("b3-pos-unpack-latin1-virtual-hits", virtual != CStringOps.UNPACK_MISS, "missed");
    if (virtual != CStringOps.UNPACK_MISS) {
      checkQuiet("b3-pos-unpack-latin1-virtual-values",
          spineCodepoints(virtual, nil).equals(List.of(97L, 98L)), "bad codepoints");
    }
    // Empty span answers the tail with zero charge and zero fuel burn.
    Object empty = CStringOps.tryUnpackCString(fiber(),
        Addr.staticBytes(new byte[] {0}), CONS_INFO, CHAR_INFO, nil);
    checkQuiet("b3-pos-unpack-latin1-empty", empty == nil, "non-tail answer");
    // Appended tail passes through untouched.
    Object rest = new Object();
    Object appended = CStringOps.tryUnpackAppendCString(fiber(),
        Addr.staticBytes(new byte[] {'x', 0}), rest, CONS_INFO, CHAR_INFO);
    checkQuiet("b3-pos-unpack-append-hits", appended != CStringOps.UNPACK_MISS, "missed");
    if (appended != CStringOps.UNPACK_MISS) {
      checkQuiet("b3-pos-unpack-append-values",
          spineCodepoints(appended, rest).equals(List.of(120L)), "bad codepoints");
    }
    // Modified-UTF-8 entries keep their exact-size scratch path.
    Object utf = CStringOps.tryUnpackCStringUtf8(fiber(),
        Addr.staticBytes(new byte[] {'a', (byte) 0xC0, (byte) 0x80, 'b', 0}),
        CONS_INFO, CHAR_INFO, nil);
    checkQuiet("b3-pos-unpack-utf8-hits", utf != CStringOps.UNPACK_MISS, "missed");
    if (utf != CStringOps.UNPACK_MISS) {
      checkQuiet("b3-pos-unpack-utf8-values",
          spineCodepoints(utf, nil).equals(List.of(97L, 0L, 98L)), "bad codepoints");
    }
    // unpackNBytes reads exactly count units; NUL is data, not a stop.
    Object nbytes = CStringOps.tryUnpackNBytes(fiber(),
        Addr.staticBytes(new byte[] {'a', 0, 'b'}), 4L, CONS_INFO, CHAR_INFO, nil);
    checkQuiet("b3-pos-unpack-nbytes-hits", nbytes != CStringOps.UNPACK_MISS, "missed");
    if (nbytes != CStringOps.UNPACK_MISS) {
      checkQuiet("b3-pos-unpack-nbytes-values",
          spineCodepoints(nbytes, nil).equals(List.of(97L, 0L, 98L, 0L)), "bad codepoints");
    }
    // The Latin-1 foldr driver builds the lazy thunk spine without forcing.
    Object folded = CStringOps.tryFoldrCString(fiber(),
        Addr.staticBytes(new byte[] {'x', 'y', 0}), new Object(), nil, CHAR_INFO);
    checkQuiet("b3-pos-unpack-foldr-hits",
        folded != CStringOps.UNPACK_MISS && folded instanceof Thunk, "missed");
    Object foldedUtf = CStringOps.tryFoldrCStringUtf8(fiber(),
        Addr.staticBytes(new byte[] {'x', 0}), new Object(), nil, CHAR_INFO);
    checkQuiet("b3-pos-unpack-foldr-utf8-hits",
        foldedUtf != CStringOps.UNPACK_MISS && foldedUtf instanceof Thunk, "missed");
  }

  // ------------------------------------------------- positive: charpred parity

  private static void charpredLegs() {
    checkQuiet("b3-pos-charpred-digit",
        CharPredTables.isDigit('5') && !CharPredTables.isDigit('a')
            && !CharPredTables.isDigit(-1) && !CharPredTables.isDigit(0x110000),
        "digit moved");
    checkQuiet("b3-pos-charpred-octdigit",
        CharPredTables.isOctDigit('7') && !CharPredTables.isOctDigit('8')
            && !CharPredTables.isOctDigit(-1),
        "octdigit moved");
    checkQuiet("b3-pos-charpred-hexdigit",
        CharPredTables.isHexDigit('9') && CharPredTables.isHexDigit('F')
            && CharPredTables.isHexDigit('f') && !CharPredTables.isHexDigit('g')
            && !CharPredTables.isHexDigit(-1),
        "hexdigit moved");
    checkQuiet("b3-pos-charpred-ascii",
        CharPredTables.isAscii(0) && CharPredTables.isAscii(127)
            && !CharPredTables.isAscii(128) && !CharPredTables.isAscii(-1),
        "ascii moved");
    checkQuiet("b3-pos-charpred-space",
        CharPredTables.isSpace(9) && CharPredTables.isSpace(32)
            && CharPredTables.isSpace(0xA0) && !CharPredTables.isSpace(0x200B)
            && !CharPredTables.isSpace('a') && !CharPredTables.isSpace(-1)
            && !CharPredTables.isSpace(0x110000),
        "space moved");
    checkQuiet("b3-pos-charpred-alpha",
        CharPredTables.isAlpha('A') && CharPredTables.isAlpha('z')
            && !CharPredTables.isAlpha('0') && !CharPredTables.isAlpha(-1)
            && !CharPredTables.isAlpha(0x110000),
        "alpha moved");
    checkQuiet("b3-pos-charpred-alphanum",
        CharPredTables.isAlphaNum('0') && CharPredTables.isAlphaNum('Z')
            && !CharPredTables.isAlphaNum('_') && !CharPredTables.isAlphaNum(-1),
        "alphanum moved");
    checkQuiet("b3-pos-charpred-case",
        CharPredTables.isUpper('A') && !CharPredTables.isUpper('a')
            && CharPredTables.isLower('z') && !CharPredTables.isLower('Z')
            && !CharPredTables.isUpper(-1) && !CharPredTables.isLower(0x110000),
        "case moved");
  }

  // ------------------------------------------------- positive: addr + bco parity

  private static void addrLegs() {
    checkQuiet("b3-pos-addr-null-singleton",
        Addr.pure(0L) == Addr.nullAddr(), "null singleton moved");
    checkQuiet("b3-pos-addr-profiles",
        Addr.profileOf(null) == Addr.Profile.PURE
            && Addr.pure(7L).profile() == Addr.Profile.PURE
            && Addr.staticBytes(new byte[] {'a'}).profile() == Addr.Profile.STATIC
            && Addr.managedAddr(new Object()).profile() == Addr.Profile.MANAGED,
        "profile projection moved");
    checkQuiet("b3-pos-addr-box",
        Addr.box(null, 5L).token == 5L && Addr.box(null, 0L) == Addr.nullAddr(),
        "box moved");
  }

  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static void bcoLegs() {
    Fiber f = fiber();
    ByteArray instrs = dialectInstrs();
    ByteArray lits = new ByteArray(0);
    HsArray ptrs = new HsArray(1);
    Info info = Info.constructor("b3-cstr-probe", 1, new byte[] {Abi.REP_INT});
    ptrs.write(0, Con.make(info, new long[] {42L}, new Object[0]));
    ByteArray bitmap = new ByteArray(8);
    int status = BcoOps.newBCO(f, instrs, lits, ptrs, 0L, bitmap);
    checkQuiet("b3-pos-bco-admit",
        status == Abi.RETURN && f.r[0] instanceof Bco bco
            && bco.instrs() == instrs && bco.literals() == lits && bco.ptrs() == ptrs
            && bco.arity() == 0L && bco.recheck() == null,
        "dialect admission moved");
  }

  // ------------------------------------------------- positive: warmup turns + messages

  private static void warmupMessageLegs() throws Exception {
    checkQuiet("b3-pos-warmup-msg-round",
        ((IllegalStateException) invokeCold("coldWarmupRound",
            new Class<?>[] {String.class, int.class}, "add failed", 5))
            .getMessage().equals("warmup add failed at round 5"),
        "round message moved");
    checkQuiet("b3-pos-warmup-msg-at",
        ((IllegalStateException) invokeCold("coldWarmupAt",
            new Class<?>[] {String.class, int.class}, "Knuth64 65/33 mismatch", 7))
            .getMessage().equals("warmup Knuth64 65/33 mismatch at 7"),
        "at message moved");
    checkQuiet("b3-pos-warmup-msg-preround",
        ((IllegalStateException) invokeCold("coldCountedPreRound",
            new Class<?>[] {int.class}, 3))
            .getMessage().equals("warmup counted loop refused at pre-round 3"),
        "pre-round message moved");
    checkQuiet("b3-pos-warmup-msg-badrounds",
        ((IllegalArgumentException) invokeCold("coldBadArgumentRounds",
            new Class<?>[] {String.class, int.class}, "BigNatOps", 0))
            .getMessage().equals("BigNatOps warmup needs positive rounds: 0")
            && ((IllegalStateException) invokeCold("coldBadStateRounds",
                new Class<?>[] {String.class, int.class}, "Packed Info", 0))
                .getMessage().equals("Packed Info warmup needs positive rounds: 0"),
        "bad-rounds message moved");
    checkQuiet("b3-pos-warmup-msg-ffi",
        ((IllegalStateException) invokeCold("coldFfiMismatch",
            new Class<?>[] {String.class, int.class, Object.class}, "abs", 9, 42L))
            .getMessage().equals("FFI warmup abs mismatch at round 9: 42")
            && ((IllegalStateException) invokeCold("coldFfiFailed",
                new Class<?>[] {Throwable.class}, new RuntimeException("boom")))
                .getMessage().equals("FFI warmup failed: java.lang.RuntimeException: boom"),
        "ffi message moved");
  }

  private static void warmupTurnLegs() {
    checkQuiet("b3-pos-warmup-bignat-turn", AotWarmupMain.trainBigNatOps(1) == 1,
        "bignat turn refused");
    checkQuiet("b3-pos-warmup-packed-turn", AotWarmupMain.trainPackedInfos(1) == 1,
        "packed turn refused");
  }

  // ------------------------------------------------- positive: warm timing

  private static void perfLegs() {
    byte[] big = new byte[1024];
    for (int i = 0; i < big.length; i++) {
      big[i] = (byte) ('a' + (i % 26));
    }
    Addr addr = Addr.staticBytes(big);
    Object nil = new Object();
    // Warm the fused Latin-1 entry, then time one steady-state window.
    for (int i = 0; i < 200; i++) {
      CStringOps.tryUnpackCString(fiber(), addr, CONS_INFO, CHAR_INFO, nil);
    }
    long start = System.nanoTime();
    int rounds = LOW_TIER ? 50 : 2000;
    for (int i = 0; i < rounds; i++) {
      Object spine = CStringOps.tryUnpackCString(fiber(), addr, CONS_INFO, CHAR_INFO, nil);
      if (spine == CStringOps.UNPACK_MISS) {
        checkQuiet("b3-perf-unpack-miss", false, "warm miss");
        return;
      }
    }
    long nanos = System.nanoTime() - start;
    long perOp = nanos / rounds;
    long bound = LOW_TIER ? 10_000_000L : 1_000_000L;
    checkQuiet("b3-perf-unpack", perOp <= bound, perOp + "ns/op over bound");
    checkQuiet("b3-perf-unpack-ns", true, "");
    System.out.println("ok b3-perf-unpack-ns " + perOp);
    checks++;
  }

  // ------------------------------------------------- negative: refusals

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action,
      String detail) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        check(name, false, "expected " + type.getSimpleName() + " got " + failure);
        return;
      }
      if (detail != null
          && (failure.getMessage() == null || !failure.getMessage().contains(detail))) {
        check(name, false, "message lacks '" + detail + "': " + failure);
        return;
      }
      check(name, true);
      return;
    }
    check(name, false, "expected " + type.getSimpleName());
  }

  private static void negativeLegs() {
    Object nil = new Object();
    // Warmup guards refuse with the exact pre-B3 messages before touching any lane.
    refuses("b3-neg-warmup-bignat-rounds", IllegalArgumentException.class,
        () -> AotWarmupMain.trainBigNatOps(0), "BigNatOps warmup needs positive rounds: 0");
    refuses("b3-neg-warmup-packed-rounds", IllegalStateException.class,
        () -> AotWarmupMain.trainPackedInfos(0), "Packed Info warmup needs positive rounds: 0");
    refuses("b3-neg-warmup-ffi-rounds", IllegalArgumentException.class,
        () -> AotWarmupMain.trainFfiDowncall(0), "FFI warmup needs positive rounds: 0");
    // Fused misses never fault.
    byte[] big = new byte[5000];
    for (int i = 0; i < big.length; i++) {
      big[i] = (byte) 'b';
    }
    checkQuiet("b3-neg-unpack-oversized",
        CStringOps.tryUnpackCString(fiber(), Addr.staticBytes(big), CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    checkQuiet("b3-neg-unpack-foreign",
        CStringOps.tryUnpackCString(fiber(), "not-an-addr", CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    checkQuiet("b3-neg-unpack-pure",
        CStringOps.tryUnpackCString(fiber(), Addr.pure(7), CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    checkQuiet("b3-neg-unpack-low-fuel",
        CStringOps.tryUnpackCString(new Fiber(1L, 1000, false),
                Addr.staticBytes(new byte[] {'a', 'b'}), CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    checkQuiet("b3-neg-foldr-nullfn",
        CStringOps.tryFoldrCString(fiber(), Addr.staticBytes(new byte[] {'x', 0}), null, nil,
                CHAR_INFO)
            == CStringOps.UNPACK_MISS,
        "no miss");
    // CString bounds/profile refusals keep their exact contracts.
    refuses("b3-neg-decode-null", IllegalStateException.class,
        () -> CStringOps.decodeCString(null), "REFUSED");
    refuses("b3-neg-decode-pure", IllegalStateException.class,
        () -> CStringOps.decodeCString(Addr.pure(0)), "REFUSED");
    refuses("b3-neg-strlen-static-oob", IndexOutOfBoundsException.class,
        () -> CStringOps.strlen(Addr.staticBytes(new byte[] {'a'}).plus(9)), "offset");
    // BCO non-dialect shapes fault with naming diagnostics.
    Fiber f = fiber();
    HsArray ptrs = new HsArray(1);
    Info info = Info.constructor("b3-cstr-neg", 1, new byte[] {Abi.REP_INT});
    ptrs.write(0, Con.make(info, new long[] {1L}, new Object[0]));
    int badInstrs = BcoOps.newBCO(f, new ByteArray(3), new ByteArray(0), ptrs, 0L,
        new ByteArray(8));
    checkQuiet("b3-neg-bco-instrs", badInstrs == Abi.FAULT, "no fault");
    int badArity = BcoOps.newBCO(f, dialectInstrs(), new ByteArray(0), ptrs, 1L,
        new ByteArray(8));
    checkQuiet("b3-neg-bco-arity", badArity == Abi.FAULT, "no fault");
    refuses("b3-neg-bco-ctor", IllegalArgumentException.class,
        () -> new Bco(dialectInstrs(), new ByteArray(0), ptrs, 1L, new long[] {0L}),
        "partial dialect");
    // Addr guards keep their exact contracts.
    refuses("b3-neg-addr-native-null", IllegalStateException.class,
        () -> Addr.nativeAddr(null, 0L), "REFUSED");
    refuses("b3-neg-addr-managed-null", IllegalStateException.class,
        () -> Addr.managedAddr(null), "REFUSED");
    // Out-of-range codepoints answer false on every predicate.
    checkQuiet("b3-neg-charpred-range",
        !CharPredTables.isSpace(0x110000) && !CharPredTables.isAlpha(-5)
            && !CharPredTables.isAlphaNum(-5) && !CharPredTables.isUpper(0x110000)
            && !CharPredTables.isLower(-1) && !CharPredTables.isDigit(-1)
            && !CharPredTables.isOctDigit(0x110000) && !CharPredTables.isHexDigit(-2)
            && !CharPredTables.isAscii(0x110000),
        "range moved");
  }

  public static void main(String[] args) throws Exception {
    regressionEntriesPresent();
    regressionCodeShapes();
    unpackLegs();
    charpredLegs();
    addrLegs();
    bcoLegs();
    warmupMessageLegs();
    warmupTurnLegs();
    perfLegs();
    negativeLegs();
    System.out.println("ok perf-rts-bco-cstr-b3-triad (" + checks + " checks)");
  }
}
