// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** A VM native access grant alone must not switch a pure run into the native profile. */
public final class PosixNativeProfile65Check {
  private PosixNativeProfile65Check() {}

  private static void refuse(Runnable op) {
    DeviceErrno.set(12345);
    try {
      op.run();
      throw new AssertionError("native operation available in pure profile");
    } catch (IllegalStateException e) {
      if (!e.getMessage().contains("native profile")) throw e;
      if (DeviceErrno.get() != 12345) throw new AssertionError("refusal touched errno");
    }
  }

  public static void main(String[] args) {
    if (PosixFdOps.isNativeProfile()) throw new AssertionError("requires fresh VM");
    refuse(() -> PosixCwdOps.fchdir(-1));
    refuse(() -> PosixPendingOps.getlogin());
    if (PosixFdOps.isNativeProfile()) throw new AssertionError("guest selected profile");
    PosixFdOps.selectNativeProfile();
    if (PosixCwdOps.fchdir(-1) != -1 || DeviceErrno.get() != DeviceErrno.EBADF) {
      throw new AssertionError("expected native EBADF");
    }
    try (NativeSegment mask = new NativeSegment(PosixPendingOps.sigsetBytes())) {
      if (PosixPendingOps.sigpending(mask.addr(0)) != 0) throw new AssertionError("sigpending");
    }
    System.out.println("PosixNativeProfile65Check: ok");
  }
}
