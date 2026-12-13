// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * H2a: NUL-terminated static literals, {@code plusAddr#}/{@code eqAddr#}/
 * {@code indexCharOffAddr#} on a STATIC {@link Addr}, and the strict link of
 * {@code GHC.CString.unpackCString#}, with a native differential.
 *
 * <p>Ground truth is the pinned GHC 9.14: {@code plusAddr# :: Addr# -> Int# ->
 * Addr#} and {@code eqAddr# :: Addr# -> Addr# -> Int#} (primops.txt.pp
 * {@code AddrAddOp}/{@code AddrEqOp}), {@code indexCharOffAddr#} from
 * {@code addr_access_ops}, and the unpack loop in
 * {@code libraries/ghc-internal/src/GHC/Internal/CString.hs}:
 * {@code indexCharOffAddr# addr 0#} per character, {@code plusAddr# 1#} to
 * step, stop at {@code '\0'#}. The pinned oracle exposes the module name
 * {@code GHC.CString} from unit {@code ghc-prim} (a re-export of
 * {@code ghc-internal:GHC.Internal.CString}); the link test uses that unit.
 *
 * <p>Stored literal bytes stay the payload exactly (H0/H1 pin the manifest
 * bytes, {@link Addr#staticPayload} and the {@code FdWrite} count boundary).
 * The terminator is a read rule: the read at one past the end yields
 * {@code '\0'}. Reads past the terminator are refused; GHC would read
 * adjacent object bytes there, which this runtime cannot observe honestly.
 *
 * <p>The linked {@code GHC.CString} module is a test double: the Addr
 * re-cuts allowlisted {@code ghcjvm.rts.Addr} (proved by {@code
 * h2a-link-addr-reference-accepted}), so generated code can call the RTS
 * plus/eq ops through the primop Spec rows and materialize the {@code
 * nullAddr#} literal via {@code Addr.nullAddr()}. A module class naming
 * the still-disallowed {@code ghcjvm.rts.NativeSegment} stays rejected
 * (proved by {@code h2a-link-nativesegment-reference-rejected}). The
 * double keeps the real shape (arity 1, {@code [addr] -> [lifted]}) and
 * threads the literal; this check then runs the exact GHC unpack loop
 * against the linked literal and compares with the committed native
 * outputs at -O0 and -O1.
 */
public final class H2aCStringCheck {
  private H2aCStringCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      addrOps();
    } catch (Throwable t) {
      check("h2a-addr-ops-ran", false, t.toString());
    }
    try {
      terminator();
    } catch (Throwable t) {
      check("h2a-terminator-ran", false, t.toString());
    }
    try {
      readonlyNative();
    } catch (Throwable t) {
      check("h2a-readonly-native-ran", false, t.toString());
    }
    try {
      staticOffset();
    } catch (Throwable t) {
      check("h2a-static-offset-ran", false, t.toString());
    }
    List<Addr> linked = List.of();
    try {
      linked = strictLink();
    } catch (Throwable t) {
      check("h2a-link-ran", false, t.toString());
    }
    try {
      differential(linked);
    } catch (Throwable t) {
      check("h2a-differential-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void expectRefused(Runnable r, String name) {
    try {
      r.run();
      check(name, false, "accepted");
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().contains("REFUSED"), String.valueOf(e.getMessage()));
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  // ============================================================== literals

  private static final byte[] L_HELLO = "Hello, CString!".getBytes(StandardCharsets.UTF_8);
  private static final byte[] L_EMPTY = new byte[0];
  private static final byte[] L_EMBED = new byte[] {'a', 'b', 0, 'c', 'd'};
  private static final byte[] L_HIGH = new byte[] {(byte) 0xFF, (byte) 0x80};
  private static final byte[] L_TYCON = "GHC.CString".getBytes(StandardCharsets.UTF_8);

  private static final String[] LABELS = {"hello", "empty", "embed"};

  private static byte[][] literals() {
    return new byte[][] {L_HELLO, L_EMPTY, L_EMBED};
  }

  // ============================================================== Addr ops

  private static void addrOps() {
    Addr hello = Addr.staticBytes(L_HELLO);
    check("h2a-plus-zero-identity", hello.plus(0).eq(hello), "plus 0 must be the same address");
    check("h2a-plus-one-differs", !hello.plus(1).eq(hello), "plus 1 must move the address");
    check("h2a-plus-read-offset", hello.plus(1).readCharOff(0) == 'e', "owner+offset read");
    check("h2a-read-negative-offset-after-plus", hello.plus(2).readCharOff(-1) == 'e', "negative offset past the base");
    check("h2a-eq-self", hello.eq(hello), "reflexive");
    // Same bytes, distinct static objects: distinct addresses, like GHC's
    // data section. Equality is owner identity plus offset, not a memcmp.
    check("h2a-eq-distinct-owners-differ", !hello.eq(Addr.staticBytes(L_HELLO)), "distinct owners must differ");
    check("h2a-eq-distinct-bytes-differ", !hello.eq(Addr.staticBytes(L_EMBED)), "distinct bytes must differ");
    Addr pure = Addr.pure(7);
    // HELLO-NULLADDR-M2 (operator ruling, no ADR): different backings are
    // unequal — cross-profile eq answers false, both orders.
    check("h2a-eq-static-pure-false", !hello.eq(pure), "static vs pure must differ");
    check("h2a-eq-pure-static-false", !pure.eq(hello), "pure vs static must differ");
    expectRefused(() -> hello.eq(null), "h2a-eq-null-refused");
    expectRefused(() -> pure.readCharOff(0), "h2a-read-pure-refused");
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr n = seg.addr(0);
      check("h2a-eq-static-native-false", !hello.eq(n), "static vs native must differ");
      check("h2a-eq-native-static-false", !n.eq(hello), "native vs static must differ");
      expectRefused(() -> n.readCharOff(0), "h2a-read-native-refused");
    }
    // Untouched operations still refuse a static address.
    expectRefused(() -> hello.minus(hello), "h2a-minus-static-refused");
    expectRefused(() -> hello.rem(4), "h2a-rem-static-refused");
    expectRefused(() -> hello.lt(hello), "h2a-lt-static-refused");
    expectRefused(() -> hello.toInt(), "h2a-addr2int-static-refused");
    expectRefused(() -> hello.asNativeOffset(), "h2a-as-native-static-refused");
    // No regression on the profiles that already worked.
    check("h2a-plus-pure-kept", Addr.pure(3).plus(2).asPureToken() == 5, "pure plus");
    try (NativeSegment seg = new NativeSegment(16)) {
      check("h2a-plus-native-kept", seg.addr(4).plus(3).asNativeOffset() == 7, "native plus");
    }
  }

  // ============================================================= terminator

  private static void terminator() {
    Addr hello = Addr.staticBytes(L_HELLO);
    check("h2a-terminator-at-len", hello.readCharOff(L_HELLO.length) == '\0', "read at len");
    check("h2a-terminator-via-plus", hello.plus(L_HELLO.length).readCharOff(0) == '\0', "plus len then read at 0");
    boolean payload = true;
    for (int i = 0; i < L_HELLO.length; i++) {
      payload &= hello.readCharOff(i) == (char) (L_HELLO[i] & 0xff);
    }
    check("h2a-payload-bytes-unchanged", payload, "bytes before the NUL");
    check("h2a-static-payload-exact", Arrays.equals(hello.staticPayload(), L_HELLO), "stored bytes stay the payload");
    Addr empty = Addr.staticBytes(L_EMPTY);
    check("h2a-terminator-empty", empty.readCharOff(0) == '\0', "empty literal terminates at 0");
    Addr embed = Addr.staticBytes(L_EMBED);
    check("h2a-embedded-nul-byte", embed.readCharOff(2) == '\0' && embed.readCharOff(3) == 'c', "embedded NUL reads back");
    check("h2a-terminator-embedded-end", embed.readCharOff(L_EMBED.length) == '\0', "terminator past an embedded NUL");
    // Bytes above 0x7F are zero-extended, never sign-extended. Pinned GHC
    // 9.14: unpackCString# "\255\128"# -> [255,128] at -O0 and -O1
    // (re-captured for this fix; see fixtures/h2a-cstring/CAPTURE.txt).
    Addr high = Addr.staticBytes(L_HIGH);
    check("h2a-highbyte-read-zero-extended",
        high.readCharOff(0) == (char) 0xFF && high.readCharOff(1) == (char) 0x80,
        "readCharOff(0)=" + (int) high.readCharOff(0) + " readCharOff(1)=" + (int) high.readCharOff(1));
    check("h2a-highbyte-unpack", unpack(high).equals(List.of(255, 128)), "unpack=" + showInts(unpack(high)));
    expectRefused(() -> hello.readCharOff(L_HELLO.length + 1), "h2a-read-past-end-refused");
    expectRefused(() -> hello.readCharOff(-1), "h2a-read-negative-refused");
    expectRefused(() -> hello.plus(1).readCharOff(L_HELLO.length), "h2a-read-past-end-via-plus-refused");
    expectRefused(() -> empty.readCharOff(1), "h2a-read-empty-past-end-refused");
  }

  // ============================================ read-only NATIVE (IPE-META-001)

  /** Immutable-native reads share the static NUL rule; mutable/closed/OOB refuse. */
  private static void readonlyNative() {
    byte[] nulHello = Arrays.copyOf(L_HELLO, L_HELLO.length + 1);
    Addr ro = NativeSegment.readOnlyCString(nulHello).addr(0);
    long size = nulHello.length;
    boolean payload = true;
    for (int i = 0; i < size; i++) {
      payload &= ro.readCharOff(i) == (char) (nulHello[i] & 0xff);
    }
    check("h2a-ro-payload-bytes", payload, "stored bytes incl. NUL read back");
    check("h2a-ro-terminator-at-size", ro.readCharOff(size) == '\0', "rule NUL one past the span");
    check("h2a-ro-via-plus", ro.plus(1).readCharOff(0) == (char) (nulHello[1] & 0xff), "plus then read");
    check("h2a-ro-negative-after-plus", ro.plus(2).readCharOff(-1) == (char) (nulHello[1] & 0xff), "negative past base");
    Addr roEmpty = NativeSegment.readOnlyCString(new byte[] {0}).addr(0);
    check("h2a-ro-terminator-empty", roEmpty.readCharOff(0) == '\0' && roEmpty.readCharOff(1) == '\0',
        "single NUL + rule NUL");
    Addr roHigh = NativeSegment.readOnlyCString(new byte[] {(byte) 0xFF, (byte) 0x80, 0}).addr(0);
    check("h2a-ro-highbyte-zero-extended",
        roHigh.readCharOff(0) == (char) 0xFF && roHigh.readCharOff(1) == (char) 0x80,
        "no sign extension");
    expectRefused(() -> ro.readCharOff(size + 1), "h2a-ro-past-end-refused");
    expectRefused(() -> ro.readCharOff(-1), "h2a-ro-negative-refused");
    expectRefused(() -> ro.plus(1).readCharOff(size), "h2a-ro-past-end-via-plus-refused");
    expectRefused(() -> ro.readCharOff(Long.MAX_VALUE), "h2a-ro-huge-offset-refused");
    expectRefused(() -> ro.plus(size - 1).readCharOff(Long.MAX_VALUE), "h2a-ro-overflow-refused");
    NativeSegment mutable = new NativeSegment(16);
    Addr m = mutable.addr(0);
    expectRefused(() -> m.readCharOff(0), "h2a-ro-mutable-refused");
    mutable.close();
    expectRefused(() -> m.readCharOff(0), "h2a-ro-closed-refused");
  }

  // ================================================= static offset (H2-1)

  private static final byte[] L_OFFSET = "hello".getBytes(StandardCharsets.UTF_8);

  /**
   * A static address is its owner plus the token offset: every byte consumer
   * observes the suffix {@code [token, len)}, as native {@code write(2)}
   * from {@code plusAddr# lit n#} writes the suffix. H2F-1: a write may
   * include the NUL terminator (count == suffix length + 1 emits {@code
   * 0x00} as the last byte); one past the terminator refuses. The
   * positive writes run in a child {@link FdWriteProbe} so the captured
   * bytes cannot pollute this check's stdout line count; the refusal paths
   * throw before any byte is written, so they run in-process.
   */
  private static void staticOffset() {
    Addr hello = Addr.staticBytes(L_OFFSET);
    check("h2a-static-payload-suffix",
        Arrays.equals(hello.plus(3).staticPayload(), new byte[] {'l', 'o'}),
        HexFormat.of().formatHex(hello.plus(3).staticPayload()));
    check("h2a-static-payload-at-end-empty", hello.plus(L_OFFSET.length).staticPayload().length == 0,
        HexFormat.of().formatHex(hello.plus(L_OFFSET.length).staticPayload()));
    expectRefused(() -> hello.plus(-1).staticPayload(), "h2a-static-payload-negative-refused");
    expectRefused(
        () -> hello.plus(L_OFFSET.length + 1).staticPayload(), "h2a-static-payload-past-end-refused");
    fdWriteSuffix();
    fdWriteTerminator();
    expectRefused(() -> FdWrite.write(1, hello.plus(3), 4), "h2a-fdwrite-one-past-terminator-refused");
    expectRefused(() -> FdWrite.write(1, hello.plus(-1), 1), "h2a-fdwrite-negative-token-refused");
    try {
      long n = FdWrite.write(1, hello.plus(L_OFFSET.length), 0);
      check("h2a-fdwrite-empty-suffix-zero-count", n == 0, "n=" + n);
    } catch (Throwable t) {
      check("h2a-fdwrite-empty-suffix-zero-count", false, t.toString());
    }
    fdWriteTokenAtEndTerminator();
    expectRefused(
        () -> FdWrite.write(1, hello.plus(L_OFFSET.length), 2),
        "h2a-fdwrite-token-at-end-one-past-terminator-refused");
  }

  /** Writes 2 bytes from {@code plusAddr# "hello"# 3#} in a child; expects exactly {@code "lo"}. */
  private static void fdWriteSuffix() {
    String name = "h2a-fdwrite-suffix-write";
    try {
      String javaBin = System.getProperty("java.home") + "/bin/java";
      String cp = System.getProperty("java.class.path");
      String hex = HexFormat.of().formatHex(L_OFFSET);
      Process p =
          new ProcessBuilder(javaBin, "-cp", cp, "ghcjvm.rts.FdWriteProbe", hex, "3", "2").start();
      boolean exited = p.waitFor(60, TimeUnit.SECONDS);
      if (!exited) {
        p.destroyForcibly();
        check(name, false, "probe timed out after 60s");
        return;
      }
      byte[] out = p.getInputStream().readAllBytes();
      byte[] err = p.getErrorStream().readAllBytes();
      check(name, p.exitValue() == 0 && Arrays.equals(out, new byte[] {'l', 'o'}),
          "rc=" + p.exitValue() + " out=" + Arrays.toString(out) + " err="
              + new String(err, StandardCharsets.UTF_8));
    } catch (Throwable t) {
      check(name, false, t.toString());
    }
  }

  /** Writes 3 bytes from {@code plusAddr# "hello"# 3#} in a child; expects exactly {@code "lo\0"}. */
  private static void fdWriteTerminator() {
    String name = "h2a-fdwrite-terminator-write";
    try {
      String javaBin = System.getProperty("java.home") + "/bin/java";
      String cp = System.getProperty("java.class.path");
      String hex = HexFormat.of().formatHex(L_OFFSET);
      Process p =
          new ProcessBuilder(javaBin, "-cp", cp, "ghcjvm.rts.FdWriteProbe", hex, "3", "3").start();
      boolean exited = p.waitFor(60, TimeUnit.SECONDS);
      if (!exited) {
        p.destroyForcibly();
        check(name, false, "probe timed out after 60s");
        return;
      }
      byte[] out = p.getInputStream().readAllBytes();
      byte[] err = p.getErrorStream().readAllBytes();
      check(name, p.exitValue() == 0 && Arrays.equals(out, new byte[] {'l', 'o', 0}),
          "rc=" + p.exitValue() + " out=" + Arrays.toString(out) + " err="
              + new String(err, StandardCharsets.UTF_8));
    } catch (Throwable t) {
      check(name, false, t.toString());
    }
  }

  /** Writes 1 byte from {@code plusAddr# "hello"# 5#} in a child; expects exactly {@code "\0"}. */
  private static void fdWriteTokenAtEndTerminator() {
    String name = "h2a-fdwrite-token-at-end-terminator-write";
    try {
      String javaBin = System.getProperty("java.home") + "/bin/java";
      String cp = System.getProperty("java.class.path");
      String hex = HexFormat.of().formatHex(L_OFFSET);
      String token = String.valueOf(L_OFFSET.length);
      Process p =
          new ProcessBuilder(javaBin, "-cp", cp, "ghcjvm.rts.FdWriteProbe", hex, token, "1").start();
      boolean exited = p.waitFor(60, TimeUnit.SECONDS);
      if (!exited) {
        p.destroyForcibly();
        check(name, false, "probe timed out after 60s");
        return;
      }
      byte[] out = p.getInputStream().readAllBytes();
      byte[] err = p.getErrorStream().readAllBytes();
      check(name, p.exitValue() == 0 && Arrays.equals(out, new byte[] {0}),
          "rc=" + p.exitValue() + " out=" + Arrays.toString(out) + " err="
              + new String(err, StandardCharsets.UTF_8));
    } catch (Throwable t) {
      check(name, false, t.toString());
    }
  }

  // =========================================================== strict link

  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  private static final ClassDesc CD_OBJECT_ARR = ConstantDescs.CD_Object.arrayType();
  private static final MethodTypeDesc MT_INIT =
      MethodTypeDesc.of(ConstantDescs.CD_void, CD_INFO_ARR, CD_OBJECT_ARR, CD_INFO_ARR);
  private static final MethodTypeDesc MT_RUN =
      MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, CD_FIBER);
  private static final MethodTypeDesc MT_INFO = MethodTypeDesc.of(CD_INFO, ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_BLOCK = MethodTypeDesc.of(CD_INFO, CD_CODE, ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_int);

  /** The Main module: {@code r[0] = statics[0]; next = imports[0]} then CONTINUE. */
  private static byte[] mainClass() {
    ClassDesc self = ClassDesc.ofInternalName("hs/main/Main");
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(CD_CODE);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withField("imports", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      clb.withField("statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      clb.withMethodBody("<init>", MT_INIT, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(CD_CODE, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.aload(0);
        cb.aload(1);
        cb.putfield(self, "imports", CD_INFO_ARR);
        cb.aload(0);
        cb.aload(2);
        cb.putfield(self, "statics", CD_OBJECT_ARR);
        cb.return_();
      });
      clb.withMethodBody("run", MT_RUN, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(2);
        cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
        cb.iconst_0();
        cb.aload(0);
        cb.getfield(self, "statics", CD_OBJECT_ARR);
        cb.iconst_0();
        cb.aaload();
        cb.aastore();
        cb.aload(2);
        cb.aload(0);
        cb.getfield(self, "imports", CD_INFO_ARR);
        cb.iconst_0();
        cb.aaload();
        cb.checkcast(CD_INFO);
        cb.putfield(CD_FIBER, "next", CD_INFO);
        cb.iconst_0();
        cb.ireturn();
      });
      clb.withMethodBody("info", MT_INFO, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.iconst_0();
        cb.iconst_1();
        cb.ldc("Main.main");
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(CD_INFO, "block", MT_BLOCK);
        cb.areturn();
      });
    });
  }

  /**
   * The GHC.CString module: the entry block just returns (the argument is
   * already the result register). With a non-null {@code refClass} the block
   * first casts the argument to that runtime class (binary name, e.g.
   * {@code ghcjvm.rts.Addr}), which strict linking accepts only when the
   * loader allowlists it.
   */
  private static byte[] cstringClass(String refClass) {
    ClassDesc self = ClassDesc.ofInternalName("hs/ghc-prim/GHC/CString");
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(CD_CODE);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withField("imports", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      clb.withField("statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      clb.withMethodBody("<init>", MT_INIT, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(CD_CODE, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.aload(0);
        cb.aload(1);
        cb.putfield(self, "imports", CD_INFO_ARR);
        cb.aload(0);
        cb.aload(2);
        cb.putfield(self, "statics", CD_OBJECT_ARR);
        cb.return_();
      });
      clb.withMethodBody("run", MT_RUN, ClassFile.ACC_PUBLIC, cb -> {
        if (refClass != null) {
          cb.aload(2);
          cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
          cb.iconst_0();
          cb.aaload();
          cb.checkcast(ClassDesc.of(refClass));
          cb.pop();
        }
        cb.ldc(2);
        cb.ireturn();
      });
      clb.withMethodBody("info", MT_INFO, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.iconst_0();
        cb.iconst_1();
        cb.ldc("GHC.CString.unpackCString#");
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(CD_INFO, "block", MT_BLOCK);
        cb.areturn();
      });
    });
  }

  private static Map<String, Object> id(String unit, String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  private static byte[] manifest(String unit, String module, String cls, List<Object> bindings, List<Object> imports,
      List<Object> statics) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", unit), Map.entry("module", module), Map.entry("class", cls),
        Map.entry("bindings", bindings), Map.entry("imports", imports), Map.entry("statics", statics),
        Map.entry("constructors", List.of()), Map.entry("static_defs", List.of()))).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> addrBinding(Map<String, Object> bindingId, byte[] bytes) {
    return Map.of("id", bindingId, "refs", List.of(), "kind", "addr", "bytes", HexFormat.of().formatHex(bytes));
  }

  private static Map<String, byte[]> jarFor(byte[] lit, int importArity, String refClass) {
    Map<String, Object> unpackId = id("ghc-prim", "GHC.CString", "unpackCString#");
    Map<String, Object> tyconId = id("ghc-prim", "GHC.CString", "$trCString");
    Map<String, Object> mainId = id("main", "Main", "main");
    Map<String, Object> litId = id("main", "Main", "$lit" + HexFormat.of().formatHex(lit));
    Map<String, Object> unpack = Map.of("id", unpackId, "refs", List.of(tyconId), "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of("addr"), "result_reps", List.of("lifted"));
    Map<String, Object> main =
        Map.of("id", mainId, "refs", List.of(unpackId, litId), "kind", "function", "label", 0, "arity", 0,
            "arg_reps", List.of(), "result_reps", List.of("lifted"));
    Map<String, Object> imp = Map.of("id", unpackId, "arity", importArity, "arg_reps",
        importArity == 1 ? List.of("addr") : List.of("addr", "addr"), "result_reps", List.of("lifted"));
    Map<String, byte[]> jar = new java.util.HashMap<>();
    jar.put("hs/ghc-prim/GHC/CString.class", cstringClass(refClass));
    jar.put("hs/ghc-prim/GHC/CString.link.json",
        manifest("ghc-prim", "GHC.CString", "hs/ghc-prim/GHC/CString", List.of(unpack, addrBinding(tyconId, L_TYCON)),
            List.of(), List.of(Map.of("id", tyconId, "kind", "addr"))));
    jar.put("hs/main/Main.class", mainClass());
    jar.put("hs/main/Main.link.json", manifest("main", "Main", "hs/main/Main", List.of(main, addrBinding(litId, lit)),
        List.of(imp), List.of(Map.of("id", litId, "kind", "addr"))));
    return jar;
  }

  private static Object[] codeStatics(Info info) throws Exception {
    Field st = info.code.getClass().getDeclaredField("statics");
    st.setAccessible(true);
    return (Object[]) st.get(info.code);
  }

  /**
   * Strict-links Main against the GHC.CString double for each literal, runs
   * the entry, and returns the three linked literal addresses. Also proves
   * the link refuses a tampered library import, accepts a module class that
   * names the allowlisted {@code ghcjvm.rts.Addr}, and refuses one that
   * names the still-disallowed {@code ghcjvm.rts.NativeSegment}.
   */
  private static List<Addr> strictLink() throws Exception {
    List<Addr> linked = new ArrayList<>();
    byte[][] lits = literals();
    for (int i = 0; i < lits.length; i++) {
      byte[] lit = lits[i];
      String label = LABELS[i];
      Info entry = new Linker(jarFor(lit, 1, null)).link("Main", "main", 0, List.of(), List.of("lifted"));
      check("h2a-link-entry-" + label, entry != null, "no entry");
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      check("h2a-link-reserve-" + label, f.reserve(0, 1), f.faultMessage());
      f.pushInfo(Stop.frame(0, 1));
      f.next = entry;
      int status = Dispatcher.run(f);
      check("h2a-link-done-" + label, status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
      boolean isLit = f.r[0] instanceof Addr a && a.profile() == Addr.Profile.STATIC
          && Arrays.equals(a.staticPayload(), lit);
      check("h2a-link-result-is-literal-" + label, isLit, "r0=" + f.r[0]);
      if (f.r[0] instanceof Addr a) {
        linked.add(a);
      }
      // The library module's own static materialized in its own statics.
      Object[] imports = importsOf(entry);
      Info unpack = null;
      boolean tycon = false;
      if (imports.length == 1 && imports[0] instanceof Info u) {
        unpack = u;
        Object[] cstatics = codeStatics(u);
        tycon = cstatics.length == 1 && cstatics[0] instanceof Addr t && Arrays.equals(t.staticPayload(), L_TYCON);
      }
      check("h2a-link-library-static-" + label, unpack != null && tycon, "tycon static");
    }
    try {
      new Linker(jarFor(L_HELLO, 2, null)).link("Main", "main", 0, List.of(), List.of("lifted"));
      check("h2a-link-arity-mismatch-refused", false, "linked");
    } catch (Linker.Refused e) {
      check("h2a-link-arity-mismatch-refused",
          e.getMessage() != null && e.getMessage().contains("arity") && e.getMessage().contains("unpackCString#"),
          String.valueOf(e.getMessage()));
    }
    try {
      Info addrEntry =
          new Linker(jarFor(L_HELLO, 1, "ghcjvm.rts.Addr")).link("Main", "main", 0, List.of(), List.of("lifted"));
      check("h2a-link-addr-reference-accepted", addrEntry != null, "no entry");
    } catch (Exception e) {
      check("h2a-link-addr-reference-accepted", false, String.valueOf(e.getMessage()));
    }
    try {
      new Linker(jarFor(L_HELLO, 1, "ghcjvm.rts.NativeSegment")).link("Main", "main", 0, List.of(), List.of("lifted"));
      check("h2a-link-nativesegment-reference-rejected", false, "linked");
    } catch (Loader.Rejected e) {
      check("h2a-link-nativesegment-reference-rejected",
          e.getMessage() != null && e.getMessage().contains("ghcjvm/rts/NativeSegment"),
          String.valueOf(e.getMessage()));
    }
    return linked;
  }

  private static Object[] importsOf(Info info) throws Exception {
    Field im = info.code.getClass().getDeclaredField("imports");
    im.setAccessible(true);
    return (Object[]) im.get(info.code);
  }

  // ============================================================ differential

  /**
   * The pinned GHC's loop, in Java: read {@code indexCharOffAddr# addr 0#},
   * stop at {@code '\0'#}, step with {@code plusAddr# 1#}. Fuel bounds a
   * literal that never terminates instead of hanging the check.
   */
  private static List<Integer> unpack(Addr base) {
    List<Integer> out = new ArrayList<>();
    Addr cur = base;
    for (int fuel = 1 << 16; fuel > 0; fuel--) {
      char ch = cur.readCharOff(0);
      if (ch == '\0') {
        return out;
      }
      out.add((int) ch);
      cur = cur.plus(1);
    }
    throw new IllegalStateException("REFUSED: unpackCString# found no NUL terminator within fuel");
  }

  /** Haskell {@code show} for {@code [Int]}: no space after the commas. */
  private static String showInts(List<Integer> xs) {
    StringBuilder b = new StringBuilder("[");
    for (int i = 0; i < xs.size(); i++) {
      if (i > 0) {
        b.append(',');
      }
      b.append(xs.get(i));
    }
    return b.append(']').toString();
  }

  private static final String FIXTURES = "jvm/rts/test/ghcjvm/rts/fixtures/h2a-cstring/";

  private static List<String> nativeLines(String name) throws Exception {
    Path p = Path.of(FIXTURES + name);
    if (!Files.isRegularFile(p)) {
      throw new IllegalStateException("REFUSED: missing native fixture " + p);
    }
    return Files.readAllLines(p, StandardCharsets.UTF_8).stream().filter(s -> !s.isEmpty()).toList();
  }

  private static void differential(List<Addr> linked) throws Exception {
    List<String> o0 = nativeLines("native-O0.out");
    List<String> o1 = nativeLines("native-O1.out");
    check("h2a-differential-fixtures-agree", o0.equals(o1) && o0.size() == 3, "O0=" + o0 + " O1=" + o1);
    check("h2a-differential-three-linked", linked.size() == 3, "linked=" + linked.size());
    for (int i = 0; i < linked.size() && i < 3; i++) {
      String label = LABELS[i];
      List<Integer> bytes;
      try {
        bytes = unpack(linked.get(i));
      } catch (Throwable t) {
        check("h2a-differential-unpack-" + label, false, t.toString());
        continue;
      }
      String line = showInts(bytes);
      if (o0.size() == 3) {
        check("h2a-differential-O0-" + label, line.equals(o0.get(i)), "jvm=" + line + " native=" + o0.get(i));
      }
      if (o1.size() == 3) {
        check("h2a-differential-O1-" + label, line.equals(o1.get(i)), "jvm=" + line + " native=" + o1.get(i));
      }
    }
  }
}
