// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.nio.file.Path;

/**
 * Deliberately UNSUPPORTED paths, run only in a child JVM.
 *
 * Nothing here is a graded assertion. These probes exist to show that the
 * supported discipline in {@link Upcalls} and the arena rules in FFI-008 are
 * load bearing: with them removed the same operations are undefined behaviour.
 * They run out of process precisely because their outcome may be a fatal VM
 * error, which must not be able to reach the graded harness.
 */
public final class Uaf {
    public static void main(String[] args) throws Throwable {
        Native.init(Path.of(args[0]));
        String mode = args[1];
        switch (mode) {
            case "stale-stub" -> staleStub();
            case "reinterpret" -> reinterpretAfterClose();
            case "wrong-layout" -> wrongAbiClass();
            default -> System.out.println("UAF unknown-mode");
        }
        System.out.flush();
    }

    /** FFI-009 defect: hand native code the owner-scoped stub itself. */
    private static void staleStub() throws Throwable {
        Arena owner = Arena.ofConfined();
        MemorySegment stub = Upcalls.stub(owner, x -> x * 7);
        Native.store_cb.invokeExact(stub);
        int live = (int) Native.call_stored.invokeExact(6);
        System.out.println("UAF stale-stub before-close=" + live);
        System.out.flush();
        owner.close();
        System.out.println("UAF stale-stub arena-closed=true stub-scope-alive=" + stub.scope().isAlive());
        System.out.flush();
        int after = (int) Native.call_stored.invokeExact(6);
        System.out.println("UAF stale-stub after-close-returned=" + after);
    }

    /**
     * FFI-001 defect: link a struct with the wrong size, so the AAPCS64
     * argument class changes from indirect to register pair. FFM has no way to
     * check a layout against the C declaration, so this is plain undefined
     * behaviour, exactly as it would be in C.
     */
    private static void wrongAbiClass() throws Throwable {
        try (Arena a = Arena.ofConfined()) {
            MemorySegment bad = a.allocate(Native.S_BAD_ABI);
            bad.fill((byte) 0);
            bad.set(Native.F64, 0, 2.5);
            System.out.println("UAF wrong-layout linked=true size=" + Native.S_BAD_ABI.byteSize()
                    + " correct-size=" + Native.S.byteSize());
            System.out.flush();
            double r = (double) Native.sum_s_bad_abi.invoke(bad);
            System.out.println("UAF wrong-layout returned=" + r);
        }
    }

    /** FFI-008 defect: rebuild a segment over freed memory by address. */
    private static void reinterpretAfterClose() throws Throwable {
        Arena owner = Arena.ofConfined();
        MemorySegment seg = owner.allocate(4096);
        seg.set(Native.I32, 0, 0x5A5A5A5A);
        long addr = seg.address();
        owner.close();
        System.out.println("UAF reinterpret arena-closed=true");
        System.out.flush();
        MemorySegment revived = MemorySegment.ofAddress(addr).reinterpret(4096);
        int v = revived.get(Native.I32, 0);
        System.out.println("UAF reinterpret read-after-free=0x" + Integer.toHexString(v));
        revived.set(Native.I32, 0, 0x11111111);
        System.out.println("UAF reinterpret write-after-free=ok");
    }
}
