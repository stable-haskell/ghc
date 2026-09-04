// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.StructLayout;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.file.Path;

/**
 * FFM bindings for the controlled spike library.
 *
 * Everything here is the ordinary, documented FFM surface: {@link Linker},
 * {@link SymbolLookup#libraryLookup}, {@link MemoryLayout} and {@link Arena}.
 * No restricted memory-reinterpretation call appears on any graded path.
 */
final class Native {
    static final Linker LINKER = Linker.nativeLinker();
    static final Arena LIB = Arena.ofShared();
    static SymbolLookup LOOKUP;

    static final ValueLayout.OfInt I32 = ValueLayout.JAVA_INT;
    static final ValueLayout.OfLong I64 = ValueLayout.JAVA_LONG;
    static final ValueLayout.OfDouble F64 = ValueLayout.JAVA_DOUBLE;
    static final ValueLayout.OfFloat F32 = ValueLayout.JAVA_FLOAT;
    static final ValueLayout.OfByte I8 = ValueLayout.JAVA_BYTE;
    static final ValueLayout.OfShort I16 = ValueLayout.JAVA_SHORT;
    static final java.lang.foreign.AddressLayout PTR = ValueLayout.ADDRESS;

    /** struct { int32 a; double b; int16 c; } with explicit C padding. */
    static final StructLayout S = MemoryLayout.structLayout(
            I32.withName("a"),
            MemoryLayout.paddingLayout(4),
            F64.withName("b"),
            I16.withName("c"),
            MemoryLayout.paddingLayout(6)).withName("SpikeS");

    /**
     * FFI-001 in-process negative control: same size and same AAPCS64 argument
     * class as {@link #S}, wrong field offsets. Safe to call: only the value
     * disagrees.
     */
    static final StructLayout S_BAD = MemoryLayout.structLayout(
            I16.withName("c"),
            MemoryLayout.paddingLayout(6),
            F64.withName("b"),
            I32.withName("a"),
            MemoryLayout.paddingLayout(4)).withName("SpikeS_wrong_offsets");

    /**
     * FFI-001 out-of-process negative control: 16 bytes instead of 24, which
     * changes the AAPCS64 argument class from indirect to two registers. Calling
     * with this is undefined behaviour and is never linked in the graded run.
     */
    static final StructLayout S_BAD_ABI = MemoryLayout.structLayout(
            F64.withName("b"),
            I32.withName("a"),
            I16.withName("c"),
            MemoryLayout.paddingLayout(2)).withName("SpikeS_wrong_abi_class");

    static final StructLayout PAIR = MemoryLayout.structLayout(
            I64.withName("hi"), I64.withName("lo")).withName("SpikePair");

    static final StructLayout QUAD = MemoryLayout.structLayout(
            MemoryLayout.sequenceLayout(4, F64).withName("v")).withName("SpikeQuad");

    static final StructLayout BIG = MemoryLayout.structLayout(
            I64.withName("a"), I64.withName("b"), I64.withName("c")).withName("SpikeBig");

    static MethodHandle add_i32, mix_i64, mix_fp, hash_bytes, nine;
    static MethodHandle make_s, sum_s, sum_s_bad, sum_s_bad_abi, pair, pair_sum, quad, quad_sum, big, big_sum;
    static MethodHandle layout, set_errno, touch, touch_calls;
    static MethodHandle apply, apply_sum, call_on_thread;
    static MethodHandle block_until, poll_cancel, sleep_us, sleep_us_critical;
    static MethodHandle store_cb, call_stored, store_tcb, call_stored_t;
    static MethodHandle thread_id, tls_set, tls_get;

    static final StructLayout ERRNO_STATE = Linker.Option.captureStateLayout();
    static final java.lang.invoke.VarHandle ERRNO =
            ERRNO_STATE.varHandle(MemoryLayout.PathElement.groupElement("errno"));

    static void init(Path lib) {
        LOOKUP = SymbolLookup.libraryLookup(lib, LIB);
        add_i32 = dc("spike_add_i32", FunctionDescriptor.of(I32, I32, I32));
        mix_i64 = dc("spike_mix_i64", FunctionDescriptor.of(I64, I8, I16, I32, I64));
        mix_fp = dc("spike_mix_fp", FunctionDescriptor.of(F64, F32, F64));
        hash_bytes = dc("spike_hash_bytes", FunctionDescriptor.of(I64, PTR, I32));
        nine = dc("spike_nine", FunctionDescriptor.of(I64, I64, I64, I64, I64, I64, I64, I64, I64, I64));
        make_s = dc("spike_make_s", FunctionDescriptor.of(S, I32, F64, I16));
        sum_s = dc("spike_sum_s", FunctionDescriptor.of(F64, S));
        sum_s_bad = dc("spike_sum_s", FunctionDescriptor.of(F64, S_BAD));
        sum_s_bad_abi = dc("spike_sum_s", FunctionDescriptor.of(F64, S_BAD_ABI));
        pair = dc("spike_pair", FunctionDescriptor.of(PAIR, I64));
        pair_sum = dc("spike_pair_sum", FunctionDescriptor.of(I64, PAIR));
        quad = dc("spike_quad", FunctionDescriptor.of(QUAD, F64));
        quad_sum = dc("spike_quad_sum", FunctionDescriptor.of(F64, QUAD));
        big = dc("spike_big", FunctionDescriptor.of(BIG, I64));
        big_sum = dc("spike_big_sum", FunctionDescriptor.of(I64, BIG));
        layout = dc("spike_layout", FunctionDescriptor.ofVoid(PTR));
        set_errno = dc("spike_set_errno", FunctionDescriptor.of(I32, I32),
                Linker.Option.captureCallState("errno"));
        touch = dc("spike_touch", FunctionDescriptor.of(I32, PTR, I32));
        touch_calls = dc("spike_touch_calls", FunctionDescriptor.of(I64));
        apply = dc("spike_apply", FunctionDescriptor.of(I32, PTR, I32));
        apply_sum = dc("spike_apply_sum", FunctionDescriptor.of(I32, PTR, I32));
        call_on_thread = dc("spike_call_on_thread", FunctionDescriptor.of(I32, PTR, I32));
        block_until = dc("spike_block_until", FunctionDescriptor.of(I32, PTR, I32, I64));
        poll_cancel = dc("spike_poll_cancel", FunctionDescriptor.of(I32, PTR, I64));
        sleep_us = dc("spike_sleep_us", FunctionDescriptor.of(I32, I64));
        // Linker.Option.critical models GHC's "unsafe" call: no thread-state
        // transition, so the calling thread stays inside the JVM's view of
        // running Java code for the whole call.
        sleep_us_critical = dc("spike_sleep_us", FunctionDescriptor.of(I32, I64),
                Linker.Option.critical(false));
        store_cb = dc("spike_store_cb", FunctionDescriptor.ofVoid(PTR));
        call_stored = dc("spike_call_stored", FunctionDescriptor.of(I32, I32));
        store_tcb = dc("spike_store_tcb", FunctionDescriptor.ofVoid(PTR, I64));
        call_stored_t = dc("spike_call_stored_t", FunctionDescriptor.of(I32, I32));
        thread_id = dc("spike_thread_id", FunctionDescriptor.of(I64));
        tls_set = dc("spike_tls_set", FunctionDescriptor.of(I32, I32));
        tls_get = dc("spike_tls_get", FunctionDescriptor.of(I32));
    }

    private static MethodHandle dc(String name, FunctionDescriptor fd, Linker.Option... opts) {
        MemorySegment sym = LOOKUP.find(name)
                .orElseThrow(() -> new IllegalStateException("missing symbol " + name));
        return LINKER.downcallHandle(sym, fd, opts);
    }

    /** Upcall descriptor for {@code int32_t (*)(int32_t)}. */
    static final FunctionDescriptor CB = FunctionDescriptor.of(I32, I32);
    /** Upcall descriptor for {@code int32_t (*)(int64_t, int32_t)}. */
    static final FunctionDescriptor TCB = FunctionDescriptor.of(I32, I64, I32);
}
