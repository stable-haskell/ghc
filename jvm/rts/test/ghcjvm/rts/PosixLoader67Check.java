// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;

public final class PosixLoader67Check {
  private PosixLoader67Check() {}

  private static final String MODULE = "hs/test/Posix";
  private static final ClassDesc CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final String A = "Lghcjvm/rts/Addr;";
  private static final String F = "Lghcjvm/rts/Fiber;";
  private static final String O = "Ljava/lang/Object;";
  private static int passed;

  // Even unused references must be confined by the constant-pool scan.
  private static void check(String owner, String name, String desc, String refusal)
      throws Loader.Rejected {
    check0(owner, name, desc, refusal);
  }

  private static void check0(String owner, String name, String desc, String refusal)
      throws Loader.Rejected {
    ClassDesc target = ClassDesc.of("ghcjvm.rts." + owner);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("hs.test.Posix"), cb -> {
      cb.withSuperclass(CODE);
      var cp = cb.constantPool();
      if (desc.equals("I")) {
        cp.fieldRefEntry(target, name, ClassDesc.ofDescriptor(desc));
      } else if (name.equals("interfaceRef")) {
        cp.interfaceMethodRefEntry(target, "chdir", MethodTypeDesc.ofDescriptor(desc));
      } else {
        cp.methodRefEntry(target, name, MethodTypeDesc.ofDescriptor(desc));
      }
    });
    try {
      Loader.check(MODULE, MODULE, bytes);
      if (refusal != null) throw new AssertionError("accepted " + owner + "." + name + desc);
      passed++;
    } catch (Loader.Rejected error) {
      if (refusal == null || !error.getMessage().contains(refusal)) throw error;
      passed++;
    }
  }

  // Profile mutation must not widen the POSIX guest-call allowlist: the
  // verifier opt-out and the host-FFI opt-in (scoped to the RTS namespace
  // itself) are both flipped on, and mutated ABI shapes must still refuse.
  private static void checkProfiled(String owner, String name, String desc, String refusal)
      throws Loader.Rejected {
    String[] props = {"ghcjvm.allowUserFfi", "ghcjvm.ffi.allowJavaFfi", "ghcjvm.ffi.javaAllowlist"};
    String[] saved = new String[props.length];
    for (int i = 0; i < props.length; i++) saved[i] = System.getProperty(props[i]);
    try {
      System.setProperty(props[0], "true");
      System.setProperty(props[1], "true");
      System.setProperty(props[2], "ghcjvm/rts/*");
      check0(owner, name, desc, refusal);
    } finally {
      for (int i = 0; i < props.length; i++) {
        if (saved[i] == null) System.clearProperty(props[i]);
        else System.setProperty(props[i], saved[i]);
      }
    }
  }

  public static void main(String[] args) throws Loader.Rejected {
    String denied = "denied runtime method";
    // Exact positive production members: Exec family.
    check("PosixExecOps", "execv", "(" + A + A + ")I", null);
    check("PosixExecOps", "execvp", "(" + A + A + ")I", null);
    check("PosixExecOps", "execve", "(" + A + A + A + ")I", null);
    check("PosixExecOps", "execvpe", "(" + A + A + A + ")I", null);
    // Exact positive production members: Dl family.
    check("PosixDlOps", "dlopenSafe", "(" + F + A + "J)I", null);
    check("PosixDlOps", "dlcloseSafe", "(" + F + A + ")I", null);
    check("PosixDlOps", "dlerror", "(" + F + ")" + A, null);
    check("PosixDlOps", "dlsym", "(" + F + A + A + ")" + A, null);
    check("PosixDlOps", "rtldNext", "()" + A, null);
    check("PosixDlOps", "rtldDefault", "()" + A, null);
    // Exact positive production members: Signal and SignalSend families.
    check("PosixSignalOps", "readNoCldstop", "()J", null);
    check("PosixSignalOps", "writeNoCldstop", "(J)V", null);
    check("PosixSignalSendOps", "killpg", "(JJ)I", null);
    check("PosixSignalSendOps", "raise", "(J)I", null);
    // Exact positive production member: Bound ABI.
    check("BoundEntryOps", "enter", "(" + F + O + ")I", null);
    // Representative positives from reviewed older families.
    check("PosixSpawnOps", "runInteractiveProcess",
        "(" + A + A + A + "JJJ" + A + A + A + A + A + "J" + A + ")I", null);
    check("ProcessWaitOps", "waitpid", "(" + F + "J" + A + "J)I", null);
    check("PosixTickerOps", "stopTimer", "()V", null);
    // Method-name mutations on the new owners.
    check("PosixExecOps", "execvpeSafe", "(" + A + A + A + ")I", denied);
    check("PosixDlOps", "dlopen", "(" + A + "J)I", denied);
    check("PosixDlOps", "dlclose", "(" + A + ")I", denied);
    check("PosixSignalOps", "raiseMasked", "(I)I", denied);
    check("PosixSignalOps", "install", "(II)I", denied);
    check("PosixSignalOps", "close", "()V", denied);
    check("PosixSignalSendOps", "kill", "(II)I", denied);
    // Descriptor mutations: arity, refusal of the Fiber lane, lane type, return.
    check("PosixExecOps", "execve", "(" + A + A + ")I", denied);
    check("PosixExecOps", "execvp", "(" + A + A + A + ")I", denied);
    check("PosixExecOps", "execv", "(J" + A + ")I", denied);
    check("PosixExecOps", "execv", "(" + A + A + ")J", denied);
    check("PosixDlOps", "dlopenSafe", "(" + A + "J)I", denied);
    check("PosixDlOps", "dlsym", "(" + A + A + ")" + A, denied);
    check("PosixDlOps", "dlerror", "()" + A, denied);
    check("PosixDlOps", "rtldNext", "(" + F + ")" + A, denied);
    check("PosixSignalOps", "readNoCldstop", "()I", denied);
    check("PosixSignalOps", "writeNoCldstop", "(I)V", denied);
    check("PosixSignalSendOps", "killpg", "(II)I", denied);
    check("PosixSignalSendOps", "raise", "(I)I", denied);
    check("BoundEntryOps", "enter", "(" + F + ")I", denied);
    check("BoundEntryOps", "enter", "(" + F + A + ")I", denied);
    check("BoundEntryOps", "enter", "(" + O + F + ")I", denied);
    check("BoundEntryOps", "enter", "(" + F + O + ")J", denied);
    // Reviewed older owners: public members intentionally outside the grant
    // (lifecycle/test helpers and the SafeIo lane) stay refused on these owners.
    check("PosixTerminalControlOps", "tcdrain", "(I)I", denied);
    check("PosixCredentialOps", "allBound", "()Z", denied);
    // Non-method references to the new owners, and an unreviewed owner.
    check("PosixExecOps", "secret", "I", "permits only method references");
    check("PosixDlOps", "interfaceRef", "(" + A + ")I", "permits only method references");
    check("BoundEntryOps", "carrier", "I", "permits only method references");
    check("EvilPosixExecOps", "execv", "(" + A + A + ")I", "outside its module");
    // Profile mutations refuse the same mutated shapes.
    checkProfiled("PosixExecOps", "execve", "(" + A + A + ")I", denied);
    checkProfiled("PosixDlOps", "dlopenSafe", "(" + A + "J)I", denied);
    checkProfiled("PosixSignalOps", "install", "(II)I", denied);
    checkProfiled("BoundEntryOps", "enter", "(" + F + A + ")I", denied);
    System.out.println("PosixLoader67Check: " + passed + " passed");
  }
}
