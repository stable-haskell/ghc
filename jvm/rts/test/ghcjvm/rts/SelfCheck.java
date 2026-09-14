// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * In-process checks of the runtime kernel, run from a plain main (ADR 0011).
 *
 * <p>Each check pairs a planted violation that must be detected with a control
 * that must pass, so a check that detects nothing cannot pass. Prints one line
 * per check and exits 1 if any fails. Driven by tests/e2e/test_runtime.py.
 */
public final class SelfCheck {
  private SelfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** A Code whose only block returns DONE. */
  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }

  public static void main(String[] args) throws Exception {
    liveExtent();
    stackLimit();
    loaderConfinement();
    canonicalJson();
    shapes();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void liveExtent() {
    Done code = new Done();
    Info entry = code.info(0);

    Fiber planted = new Fiber(1, 16, true);
    planted.r[3] = "stale";
    planted.next = entry;
    int s1 = Dispatcher.run(planted);
    check("live extent: a stale reference register is detected",
        s1 == Abi.FAULT && planted.faultMessage() != null && planted.faultMessage().contains("live extent"),
        "status " + s1 + ", message " + planted.faultMessage());

    Fiber clean = new Fiber(1, 16, true);
    clean.next = entry;
    int s2 = Dispatcher.run(clean);
    check("live extent: a clean fiber runs", s2 == Abi.DONE, "status " + s2 + ", message " + clean.faultMessage());

    Fiber popped = new Fiber(1, 16, true);
    popped.reserve(0, 2);
    popped.pushR("value");
    popped.pushInfo(entry);
    popped.popR();
    popped.popR();
    check("live extent: popping clears the reference slots", popped.liveExtentViolation(entry) == null,
        popped.liveExtentViolation(entry));

    Fiber unpopped = new Fiber(1, 16, true);
    unpopped.reserve(0, 1);
    unpopped.pushR("value");
    // Move the stack pointer back without clearing, as a defective pop would.
    check("live extent: a planted stale stack slot is detected", violationAfterUnclearedPop(unpopped, entry),
        "not detected");
  }

  private static boolean violationAfterUnclearedPop(Fiber f, Info entry) {
    // Reserve and push, then take the value with takeR from a register copy
    // instead of popR: simulate by pushing then reading the raw slot.
    try {
      java.lang.reflect.Field rsp = Fiber.class.getDeclaredField("rsp");
      rsp.setAccessible(true);
      rsp.setInt(f, rsp.getInt(f) - 1);
      return f.liveExtentViolation(entry) != null;
    } catch (ReflectiveOperationException e) {
      return false;
    }
  }

  private static void stackLimit() {
    Fiber f = new Fiber(1, 4, false);
    check("stack limit: reserving past the limit fails", !f.reserve(0, 5) && f.faultMessage().startsWith("stack limit exceeded"),
        String.valueOf(f.faultMessage()));
    Fiber g = new Fiber(1, 4, false);
    check("stack limit: reserving up to the limit succeeds", g.reserve(4, 4), String.valueOf(g.faultMessage()));
  }

  private static byte[] planted(String name, boolean clinit, ClassDesc referenced) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            if (referenced != null) {
              cb.ldc(referenced);
              cb.pop();
            }
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        cb.aconst_null();
        cb.areturn();
      });
      if (clinit) {
        clb.withMethodBody("<clinit>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_STATIC, cb -> cb.return_());
      }
    });
  }

  private static String rejection(String name, byte[] bytes) {
    try {
      Loader.check(name, name, bytes);
      return null;
    } catch (Loader.Rejected e) {
      return e.getMessage();
    }
  }

  private static void loaderConfinement() {
    String name = "hs/main/Planted";
    String outside = rejection(name, planted(name, false, ClassDesc.of("java.io.File")));
    check("loader: a reference outside the allowlist is rejected", outside != null && outside.contains("java/io/File"),
        String.valueOf(outside));
    String clinit = rejection(name, planted(name, true, null));
    check("loader: a <clinit> is rejected", clinit != null && clinit.contains("<clinit>"), String.valueOf(clinit));
    String allowed = rejection(name, planted(name, false, ClassDesc.of("java.lang.Long")));
    check("loader: a class within the allowlist passes", allowed == null, String.valueOf(allowed));
  }

  private static boolean refused(String text) {
    try {
      Json.parse(text.getBytes(StandardCharsets.UTF_8));
      return false;
    } catch (Json.Refused e) {
      return true;
    }
  }

  private static void canonicalJson() {
    check("json: canonical input parses", !refused("{\"a\":[1,true,\"x\\u001f\"],\"b\":{}}"), "refused");
    check("json: whitespace is refused", refused("{\"a\": 1}"), "accepted");
    check("json: unsorted keys are refused", refused("{\"b\":1,\"a\":2}"), "accepted");
    check("json: duplicate keys are refused", refused("{\"a\":1,\"a\":2}"), "accepted");
    check("json: a short escape is refused", refused("\"\\n\""), "accepted");
    check("json: an escaped printable character is refused", refused("\"\\u0041\""), "accepted");
    check("json: a leading zero is refused", refused("01"), "accepted");
    check("json: null is refused", refused("null"), "accepted");
    check("json: a trailing newline is refused", refused("1\n"), "accepted");
    check("json: rendering round-trips", Json.render(java.util.Map.of("b", 1, "a", "\u0001")).equals("{\"a\":\"\\u0001\",\"b\":1}"),
        Json.render(java.util.Map.of("b", 1, "a", "\u0001")));
  }

  private static void shapes() {
    Info info = Info.constructor("K", 1, new byte[0]);
    check("con: shapes follow the field counts",
        Con.make(info, new long[0], new Object[0]) instanceof Con.C0
            && Con.make(info, new long[] {1}, new Object[0]) instanceof Con.W1
            && Con.make(info, new long[] {1}, new Object[] {"r"}) instanceof Con.W1R1
            && Con.make(info, new long[] {1, 2, 3}, new Object[0]) instanceof Con.ConN,
        "wrong shape");
  }
}
