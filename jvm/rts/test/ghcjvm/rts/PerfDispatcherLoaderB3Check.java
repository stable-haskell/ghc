// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.DataOutputStream;
import java.lang.classfile.Attributes;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeModel;
import java.lang.invoke.MethodHandles;
import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code perf-dispatcher-loader-b3} triad: hot dispatch/lookup paths
 * stay within the C2 {@code FreqInlineSize} budget while cold link/load
 * verification sheds redundant intermediate allocations, with 100%
 * fail-closed refusals.
 *
 * <p>Hot-path outlining (zero behavior change, every refusal bit-identical):
 *
 * <ul>
 *   <li>{@link LinkerCondyBootstrap#bootstrap} keeps only the two
 *       link-published probes plus the type/null gates; the demand-hook
 *       retry and both refusal renderings move to the outlined
 *       miss/refusal helpers (See Note [Condy Cold-Refusal Outlining]).</li>
 *   <li>{@link Dispatcher#drainAtSafePoint} keeps the live-capability arm
 *       inline; the scheduler-less/dead-capability sync moves to the
 *       outlined helper (See Note [Drain Cold-Arm Extraction]).</li>
 *   <li>{@code Dispatcher.pollAsyncLocked} keeps the locked scan loop; the
 *       allocation-limit breach (request allocation plus enqueue) moves to
 *       the outlined helper (See Note [Poll Cold-Arm Extraction]).</li>
 * </ul>
 *
 * <p>Cold-start allocation cuts (verdict-identical):
 *
 * <ul>
 *   <li>{@link Loader#check} allocates no per-class dynamic-entry
 *       collectors for classes without them and fetches the
 *       {@code BootstrapMethods} entry list once per class
 *       (See Note [Check Cold-List Laziness]).</li>
 *   <li>Descriptor strips compute the core with index reads and at most
 *       one {@code substring} (See Note [Descriptor Strip Without
 *       Intermediates]).</li>
 *   <li>Wide-{@code Con} companion validation keeps one field-name set
 *       with an inline {@code <init>} build and streams method bodies
 *       (See Note [Wide-Con Fields Without Intermediates]).</li>
 *   <li>{@code Linker.key} reuses one content-keyed view for the cache
 *       probe and the {@code putIfAbsent} (See Note [Key Single-View
 *       Cache]).</li>
 * </ul>
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: the hot Code lengths are measured from the real
 *       {@code .class} bytes and asserted {@code <= 325} (the
 *       {@code -XX:FreqInlineSize=325} budget); the pre-fix tree exceeds
 *       it on {@code bootstrap} and lacks every outlined helper, so both
 *       the budget legs and the helper-presence legs fail there and pass
 *       here;</li>
 *   <li>positive (+): condy hits return the published identity through
 *       both tables, the demand hook retries once, standalone drains and
 *       polls stay exact, the allocation-limit breach resets and queues,
 *       a DONE block still dispatches to DONE, the strip table matches
 *       the legacy spelling contract, and a planted wide-{@code Con}
 *       companion passes;</li>
 *   <li>negative (-): wrong allowed types, wrong entry types, unknown
 *       symbols, and repeat CAF-miss refusals stay fail-closed with no
 *       sticky caching; null-{@code next} still faults; planted
 *       companions with a bad field type, a missing accessor, or a
 *       foreign field touch refuse with the exact historical messages.</li>
 * </ul>
 */
public final class PerfDispatcherLoaderB3Check {
  private PerfDispatcherLoaderB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  /** C2 inline budget under audit ({@code -XX:FreqInlineSize=325}). */
  private static final int INLINE_BUDGET = 325;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    } else {
      passed++;
    }
  }

  private static byte[] classBytes(Class<?> c) {
    String path = c.getName().replace('.', '/') + ".class";
    try (var in = c.getClassLoader().getResourceAsStream(path)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + c.getName());
      }
      return in.readAllBytes();
    } catch (Exception e) {
      throw new AssertionError(e);
    }
  }

  /** Bytecode length ({@code code_length}) of one method, or -1 when absent. */
  private static int codeSizeOf(Class<?> c, String name, String desc) {
    ClassModel model = ClassFile.of().parse(classBytes(c));
    int best = -1;
    for (var m : model.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (!m.methodType().stringValue().equals(desc)) {
        continue;
      }
      var code = m.findAttribute(Attributes.code());
      if (code.isEmpty()) {
        return -1;
      }
      best = code.get().codeLength();
    }
    return best;
  }

  private static void budget(String name, Class<?> c, String method, String desc) {
    int size = codeSizeOf(c, method, desc);
    check("b3-budget-" + name + "=" + size,
        size >= 0 && size <= INLINE_BUDGET,
        c.getSimpleName() + "." + method + desc + " measures " + size + "B, budget "
            + INLINE_BUDGET + "B");
  }

  private static void present(String name, Class<?> c, String method, String desc) {
    int size = codeSizeOf(c, method, desc);
    check("b3-helper-" + name, size >= 0,
        c.getSimpleName() + "." + method + desc + " absent from .class bytes");
  }

  private static Object condy(Class<?> type, String symbol) {
    return LinkerCondyBootstrap.bootstrap(
        MethodHandles.lookup(), symbol, type, "b3-unit", "b3-module", symbol);
  }

  private static void budgets() {
    // Hot dispatch/lookup paths measured from the real .class bytes.
    budget("condy-bootstrap", LinkerCondyBootstrap.class, "bootstrap",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;"
            + "Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;");
    budget("drain-safe-point", Dispatcher.class, "drainAtSafePoint",
        "(Lghcjvm/rts/Fiber;)V");
    budget("drain-standalone", Dispatcher.class, "drainStandalone",
        "(Lghcjvm/rts/Fiber;)V");
    budget("raise-alloc-limit", Dispatcher.class, "raiseAllocLimit",
        "(Lghcjvm/rts/Fiber;)V");
    budget("inbox-pending", Dispatcher.class, "inboxPending",
        "(Lghcjvm/rts/Fiber;)Z");
    budget("has-resume-next", Dispatcher.class, "hasResumeNext",
        "(Lghcjvm/rts/Info;)Z");
    budget("is-default-unwind", Dispatcher.class, "isDefaultUnwind",
        "(Lghcjvm/rts/Code;)Z");
    budget("poll-async", Dispatcher.class, "pollAsync",
        "(Lghcjvm/rts/Fiber;Ljava/lang/String;)I");
    budget("run-chained", Dispatcher.class, "runChained",
        "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Capability;)I");
    budget("unwind-thunk-updates", Dispatcher.class, "unwindThunkUpdates",
        "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/Info;");
    budget("strip-core", Loader.class, "coreTypeName",
        "(Ljava/lang/String;)Ljava/lang/String;");
    budget("descriptor-cached", Loader.class, "descriptorCached",
        "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;Ljava/util/Set;)V");
    budget("allowed", Loader.class, "allowed",
        "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)V");
    budget("host-allowed", Loader.class, "hostAllowed",
        "(Ljava/lang/String;Ljava/lang/String;)V");
    // Outlined cold legs stay small too (report-only sizes ride along).
    present("condy-miss", LinkerCondyBootstrap.class, "missSlowPath",
        "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;Ljava/lang/Class;)"
            + "Ljava/lang/Object;");
    present("condy-refuse-allowed", LinkerCondyBootstrap.class, "refuseAllowedType",
        "(Ljava/lang/Class;)Ljava/lang/BootstrapMethodError;");
    present("condy-refuse-type", LinkerCondyBootstrap.class, "refuseWrongType",
        "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;Ljava/lang/Class;)"
            + "Ljava/lang/BootstrapMethodError;");
    present("condy-refuse-missing", LinkerCondyBootstrap.class, "refuseMissing",
        "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)"
            + "Ljava/lang/BootstrapMethodError;");
  }

  private static void condyLegs() {
    LinkerCondyBootstrap.resetForTest();
    LinkerCondyBootstrap.clearDemandMaterializer();
    try {
      // First-table hit returns the published identity without a second probe.
      Object val = new Object();
      LinkerCondyBootstrap.publish("b3-val", val);
      Info info = Info.blockWithFormal(
          new DoneCode("b3-info"), 0, Abi.FUNCTION, "b3-info", 0, 0, 1, 0, 0);
      LinkerCondyBootstrap.publishInfo("b3-desc", info);
      check("b3-condy-value-hit", condy(Object.class, "b3-val") == val, "identity lost");
      check("b3-condy-info-hit", condy(Info.class, "b3-desc") == info, "identity lost");
      // A first-table hit satisfying the requested type wins (VALUES before INFOS).
      check("b3-condy-object-accepts-info",
          condy(Object.class, "b3-desc") == info, "probe order changed");
      // Wrong entry type refuses fail-closed (present but mistyped: no hook).
      int[] hookCalls = {0};
      LinkerCondyBootstrap.setDemandMaterializer(mod -> {
        hookCalls[0]++;
        return true;
      });
      try {
        condy(Info.class, "b3-val");
        check("b3-condy-wrong-type-refuses", false, "mistyped entry resolved");
      } catch (java.lang.BootstrapMethodError e) {
        check("b3-condy-wrong-type-refuses",
            e.getMessage() != null && e.getMessage().contains("is not a "),
            "wrong refusal: " + e.getMessage());
      }
      check("b3-condy-wrong-type-no-hook", hookCalls[0] == 0, "hook ran on mistype");
      // Unknown symbol: the hook runs once, then the miss refuses (no sticky cache).
      try {
        condy(Object.class, "b3-missing");
        check("b3-condy-missing-refuses", false, "unknown symbol resolved");
      } catch (java.lang.BootstrapMethodError e) {
        check("b3-condy-missing-refuses",
            e.getMessage() != null && e.getMessage().contains("no settled immutable"),
            "wrong refusal: " + e.getMessage());
      }
      check("b3-condy-missing-ran-hook-once", hookCalls[0] == 1, "hook calls="
          + hookCalls[0]);
      try {
        condy(Object.class, "b3-missing");
        check("b3-condy-missing-refuses-twice", false, "second miss resolved");
      } catch (java.lang.BootstrapMethodError e) {
        check("b3-condy-missing-refuses-twice",
            e.getMessage() != null && e.getMessage().contains("no settled immutable"),
            "refusal not stable: " + e.getMessage());
      }
      check("b3-condy-second-miss-reran-hook", hookCalls[0] == 2, "hook calls="
          + hookCalls[0]);
      // A refusal never sticks: publishing afterwards resolves.
      LinkerCondyBootstrap.publish("b3-missing", "late");
      check("b3-condy-late-publish-resolves",
          "late".equals(condy(Object.class, "b3-missing")), "sticky refusal");
      // Wrong allowed type refuses before any table probe.
      try {
        condy(Integer.class, "b3-val");
        check("b3-condy-bad-allowed-type-refuses", false, "bad type resolved");
      } catch (java.lang.BootstrapMethodError e) {
        check("b3-condy-bad-allowed-type-refuses",
            e.getMessage() != null && e.getMessage().contains("must be one of"),
            "wrong refusal: " + e.getMessage());
      }
    } finally {
      LinkerCondyBootstrap.clearDemandMaterializer();
      LinkerCondyBootstrap.resetForTest();
    }
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void dispatchLegs() {
    // Standalone drain keeps the poll word synced and never throws.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      Dispatcher.drainAtSafePoint(f);
      check("b3-drain-standalone-syncs", f.pollFlags == 0, "pollFlags=" + f.pollFlags);
    }
    // A clean standalone fiber has no async leg pending.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      check("b3-poll-clean-minus-one",
          Dispatcher.pollAsync(f, "b3-probe") == -1, "unexpected delivery");
    }
    // The outlined allocation-limit breach resets the counter and raises
    // the limit request synchronously, exactly like the replaced inline arm.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      f.allocLimitEnabled = true;
      f.allocCounter.set(-1L);
      // Mirror the production arming discipline: MallocOps'
      // rts_enableThreadAllocationLimit re-syncs the poll word after
      // setting the flag. Under FAST_RUNTIME (allowUserFfi/fastRuntime)
      // pollAsync trusts a zero word as clean and skips the locked limit
      // check, so without this re-sync the breach below is never observed.
      f.refreshPollFlags();
      check("b3-limit-poll-raises",
          Dispatcher.pollAsync(f, "b3-limit") == Abi.RAISE, "no raise on breach");
      check("b3-limit-counter-reset",
          f.allocCounter.get() == 300L * 1024L, "counter=" + f.allocCounter.get());
      check("b3-limit-raised", f.deliveringAsync && f.raised != null,
          "no committed raise");
    }
    // A DONE block still dispatches to DONE through the (outlined) loop.
    {
      DoneCode code = new DoneCode("b3-done");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      f.next = code.self;
      check("b3-dispatch-done", Dispatcher.run(f) == Abi.DONE, "dispatch broke");
    }
    // Null-next still faults (checking and non-checking alike).
    {
      Fiber c = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
      check("b3-null-next-checking-faults",
          Dispatcher.run(c) == Abi.FAULT, "checking null-next did not fault");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      check("b3-null-next-faults",
          Dispatcher.run(f) == Abi.FAULT, "null-next did not fault");
    }
  }

  private static void stripLegs() {
    // The index form matches the legacy strip spelling-by-spelling
    // (bare, bracket-wrapped, L...;-wrapped, degenerate, and foreign).
    String[][] pairs = {
      {"I", "I"},
      {"[I", "I"},
      {"[[I", "I"},
      {"", ""},
      {"[", ""},
      {"L;", ""},
      {"[L;", ""},
      {"Ljava/lang/Object;", "java/lang/Object"},
      {"[Ljava/lang/Object;", "java/lang/Object"},
      {"[[Ljava/lang/Object;", "java/lang/Object"},
      {"Lghcjvm/rts/Code;", "ghcjvm/rts/Code"},
      {"ghcjvm/rts/Code", "ghcjvm/rts/Code"},
      {"hs/b3/M", "hs/b3/M"},
      {"[Lhs/b3/M;", "hs/b3/M"},
      {"[Lx", "Lx"},
    };
    for (String[] p : pairs) {
      String got = Loader.coreTypeName(p[0]);
      check("b3-strip-" + p[0].replace('/', '.').replace('[', 'A').replace(';', 'S'),
          p[1].equals(got), "coreTypeName(" + p[0] + ")=" + got);
    }
  }

  /**
   * Minimal companion-class assembler: raw bytes only (the emitted classes
   * are never defined, only {@link Loader#check} reads them). Method
   * bodies are straight-line, so no stack-map frames are needed.
   */
  private static final class Companion {
    private final ByteArrayOutputStream pool = new ByteArrayOutputStream();
    private final DataOutputStream cp = new DataOutputStream(pool);
    private int count = 0;

    private int utf(String s) {
      try {
        cp.writeByte(1);
        cp.writeUTF(s);
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
      return ++count;
    }

    private int cls(String internal) {
      int name = utf(internal);
      try {
        cp.writeByte(7);
        cp.writeShort(name);
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
      return ++count;
    }

    private int nat(int name, int desc) {
      try {
        cp.writeByte(12);
        cp.writeShort(name);
        cp.writeShort(desc);
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
      return ++count;
    }

    private int ref(int tag, int owner, int nameAndType) {
      try {
        cp.writeByte(tag);
        cp.writeShort(owner);
        cp.writeShort(nameAndType);
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
      return ++count;
    }

    private static byte[] codeAttr(int codeName, int stack, int locals, byte[] code) {
      try {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        DataOutputStream dos = new DataOutputStream(out);
        dos.writeShort(codeName);
        dos.writeInt(12 + code.length);
        dos.writeShort(stack);
        dos.writeShort(locals);
        dos.writeInt(code.length);
        dos.write(code);
        dos.writeShort(0);
        dos.writeShort(0);
        dos.flush();
        return out.toByteArray();
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
    }

    private static byte[] method(int flags, int name, int desc, byte[] codeAttr) {
      try {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        DataOutputStream dos = new DataOutputStream(out);
        dos.writeShort(flags);
        dos.writeShort(name);
        dos.writeShort(desc);
        if (codeAttr == null) {
          dos.writeShort(0);
        } else {
          dos.writeShort(1);
          dos.write(codeAttr);
        }
        dos.flush();
        return out.toByteArray();
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
    }

    private static byte[] field(int name, int desc) {
      try {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        DataOutputStream dos = new DataOutputStream(out);
        dos.writeShort(0x0012);
        dos.writeShort(name);
        dos.writeShort(desc);
        dos.writeShort(0);
        dos.flush();
        return out.toByteArray();
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
    }

    /** Companion bytes: fields plus straight-line bodies for every accessor. */
    byte[] build(String internal, String wordFieldType, boolean withRef, boolean foreignWord) {
      // The expected <init> takes every field in order: (Info, w0, r0).
      boolean wide = "J".equals(wordFieldType);
      int thisCls = cls(internal);
      int superCls = cls("ghcjvm/rts/Con");
      int wName = utf("w0");
      int wDesc = utf(wordFieldType);
      int rName = utf("r0");
      int rDesc = utf("Ljava/lang/Object;");
      int initName = utf("<init>");
      int initDesc = utf("(Lghcjvm/rts/Info;" + wordFieldType + "Ljava/lang/Object;)V");
      int superDesc = utf("(Lghcjvm/rts/Info;)V");
      int superInit = ref(10, superCls, nat(initName, superDesc));
      int wordCountName = utf("wordCount");
      int intDesc = utf("()I");
      int refCountName = utf("refCount");
      int wordName = utf("word");
      int wordDesc = utf("(I)J");
      int refName = utf("ref");
      int refDesc = utf("(I)Ljava/lang/Object;");
      int codeName = utf("Code");
      // Word slot load plus ref slot load for the <init> field writes:
      // locals are (this, info, word[, word-hi], ref).
      byte wordLoad = wide ? (byte) 0x20 : (byte) 0x1c;
      byte[] refLoad = wide ? new byte[] {(byte) 0x19, (byte) 0x04}
          : new byte[] {(byte) 0x2d};
      int wField;
      int rField;
      List<byte[]> methods = new ArrayList<>();
      if (foreignWord) {
        int conW = ref(9, superCls, nat(wName, wDesc));
        wField = ref(9, thisCls, nat(wName, wDesc));
        rField = ref(9, thisCls, nat(rName, rDesc));
        // max_locals covers the declared arguments even though this body
        // never touches them (the verifier requires arguments to fit).
        methods.add(method(0x0001, initName, initDesc,
            codeAttr(codeName, 2, 5, new byte[] {
              (byte) 0x2a, (byte) 0x2b, (byte) 0xb7, (byte) (superInit >> 8),
              (byte) superInit, (byte) 0xb1})));
        methods.add(method(0x0001, wordCountName, intDesc,
            codeAttr(codeName, 1, 1, new byte[] {(byte) 0x04, (byte) 0xac})));
        methods.add(method(0x0001, refCountName, intDesc,
            codeAttr(codeName, 1, 1, new byte[] {(byte) 0x04, (byte) 0xac})));
        methods.add(method(0x0001, wordName, wordDesc,
            codeAttr(codeName, 2, 2, new byte[] {
              (byte) 0x2a, (byte) 0xb4, (byte) (conW >> 8), (byte) conW,
              (byte) 0xad})));
        methods.add(method(0x0001, refName, refDesc,
            codeAttr(codeName, 1, 2, new byte[] {
              (byte) 0x2a, (byte) 0xb4, (byte) (rField >> 8), (byte) rField,
              (byte) 0xb0})));
      } else {
        wField = ref(9, thisCls, nat(wName, wDesc));
        rField = ref(9, thisCls, nat(rName, rDesc));
        byte[] initCode = new byte[15 + refLoad.length];
        initCode[0] = (byte) 0x2a;
        initCode[1] = (byte) 0x2b;
        initCode[2] = (byte) 0xb7;
        initCode[3] = (byte) (superInit >> 8);
        initCode[4] = (byte) superInit;
        initCode[5] = (byte) 0x2a;
        initCode[6] = wordLoad;
        initCode[7] = (byte) 0xb5;
        initCode[8] = (byte) (wField >> 8);
        initCode[9] = (byte) wField;
        initCode[10] = (byte) 0x2a;
        System.arraycopy(refLoad, 0, initCode, 11, refLoad.length);
        initCode[11 + refLoad.length] = (byte) 0xb5;
        initCode[12 + refLoad.length] = (byte) (rField >> 8);
        initCode[13 + refLoad.length] = (byte) rField;
        initCode[14 + refLoad.length] = (byte) 0xb1;
        methods.add(method(0x0001, initName, initDesc,
            codeAttr(codeName, 3, wide ? 5 : 4, initCode)));
        methods.add(method(0x0001, wordCountName, intDesc,
            codeAttr(codeName, 1, 1, new byte[] {(byte) 0x04, (byte) 0xac})));
        methods.add(method(0x0001, refCountName, intDesc,
            codeAttr(codeName, 1, 1, new byte[] {(byte) 0x04, (byte) 0xac})));
        // A narrow field needs an int-to-long widening so the body still
        // verifies (plain conversion instructions stay within the body rule).
        byte[] wordCode = wide
            ? new byte[] {
              (byte) 0x2a, (byte) 0xb4, (byte) (wField >> 8), (byte) wField,
              (byte) 0xad}
            : new byte[] {
              (byte) 0x2a, (byte) 0xb4, (byte) (wField >> 8), (byte) wField,
              (byte) 0x85, (byte) 0xad};
        methods.add(method(0x0001, wordName, wordDesc,
            codeAttr(codeName, 2, 2, wordCode)));
        if (withRef) {
          methods.add(method(0x0001, refName, refDesc,
              codeAttr(codeName, 1, 2, new byte[] {
                (byte) 0x2a, (byte) 0xb4, (byte) (rField >> 8), (byte) rField,
                (byte) 0xb0})));
        }
      }
      try {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        DataOutputStream dos = new DataOutputStream(out);
        dos.writeInt(0xCAFEBABE);
        dos.writeShort(0);
        dos.writeShort(65);
        dos.writeShort(count + 1);
        dos.write(pool.toByteArray());
        dos.writeShort(0x0030);
        dos.writeShort(thisCls);
        dos.writeShort(superCls);
        dos.writeShort(0);
        dos.writeShort(2);
        dos.write(field(wName, wDesc));
        dos.write(field(rName, rDesc));
        dos.writeShort(methods.size());
        for (byte[] m : methods) {
          dos.write(m);
        }
        dos.writeShort(0);
        dos.flush();
        return out.toByteArray();
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
    }
  }

  private static String refusedOf(byte[] bytes, String internal, String prefix) {
    try {
      Loader.check(internal, prefix, bytes);
    } catch (Loader.Rejected r) {
      return r.getMessage();
    }
    return null;
  }

  private static void wideConLegs() {
    // A well-formed companion passes with the set/stream validation.
    // (One assembler per plant: pool indices restart at 1 every build.)
    byte[] good = new Companion().build("hs/b3/C", "J", true, false);
    check("b3-companion-passes", refusedOf(good, "hs/b3/C", "hs/b3/C") == null,
        refusedOf(good, "hs/b3/C", "hs/b3/C"));
    // A disallowed field type refuses with the exact historical message.
    byte[] badField = new Companion().build("hs/b3/C", "I", true, false);
    check("b3-companion-bad-field-refuses",
        "hs/b3/C: wide Con field w0 has disallowed type I"
            .equals(refusedOf(badField, "hs/b3/C", "hs/b3/C")),
        refusedOf(badField, "hs/b3/C", "hs/b3/C"));
    // A missing accessor refuses with the exact historical message.
    byte[] noRef = new Companion().build("hs/b3/C", "J", false, false);
    check("b3-companion-missing-accessor-refuses",
        "hs/b3/C: wide Con companion misses <init> or an accessor"
            .equals(refusedOf(noRef, "hs/b3/C", "hs/b3/C")),
        refusedOf(noRef, "hs/b3/C", "hs/b3/C"));
    // A foreign field touch refuses with the exact historical message.
    byte[] foreign = new Companion().build("hs/b3/C", "J", true, true);
    check("b3-companion-foreign-touch-refuses",
        "hs/b3/C: word touches a foreign field"
            .equals(refusedOf(foreign, "hs/b3/C", "hs/b3/C")),
        refusedOf(foreign, "hs/b3/C", "hs/b3/C"));
  }

  public static void main(String[] args) {
    try {
      budgets();
    } catch (Throwable t) {
      check("b3-budgets-ran", false, t.toString());
    }
    try {
      condyLegs();
    } catch (Throwable t) {
      check("b3-condy-ran", false, t.toString());
    }
    try {
      dispatchLegs();
    } catch (Throwable t) {
      check("b3-dispatch-ran", false, t.toString());
    }
    try {
      stripLegs();
    } catch (Throwable t) {
      check("b3-strip-ran", false, t.toString());
    }
    try {
      wideConLegs();
    } catch (Throwable t) {
      check("b3-companion-ran", false, t.toString());
    }
    if (FAILURES.isEmpty()) {
      System.out.println("ok perf-dispatcher-loader-b3-triad (" + passed + " checks)");
    } else {
      System.out.println("FAIL perf-dispatcher-loader-b3-triad: " + FAILURES.size()
          + " failed");
      System.exit(1);
    }
  }
}
