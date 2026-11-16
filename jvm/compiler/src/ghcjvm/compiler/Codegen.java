// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_String;
import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_char;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_short;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.ir.IrBodyEmitter;
import ghcjvm.compiler.ir.IrV0;
import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanFrame111;
import ghcjvm.compiler.plan.PlanRefused;
import ghcjvm.compiler.plan.PlanReplay;
import ghcjvm.rts.Abi;
import ghcjvm.rts.CafBootstrap;
import ghcjvm.rts.Con;
import ghcjvm.rts.Json;
import ghcjvm.rts.LinkerCondyBootstrap;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.constant.ClassDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HexFormat;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Lowers one module to a class and a link manifest (ADR 0012).
 *
 * <p>Every top-level function becomes an entry block. Every non-tail call
 * pushes an explicit frame and returns to the dispatcher; the rest of the
 * computation runs in a return block. Join points, and continuations shared
 * by several alternatives, become join blocks. A self tail call inside a
 * function's entry block is a {@code goto} to its loop head, with a fuel
 * check. No block calls another block's method.
 *
 * <p>Continuations are data: {@link Tail} returns to the caller, {@link Scrut}
 * delivers values to a case and dispatches on its alternatives, and
 * {@link ToBlock} delivers values to a join block. That makes the live
 * variables of a continuation computable, which is what a frame saves.
 *
 * <p>W0.8: Values ({@code primop}, deliver, load/store, lanes) and Frames
 * (call/return/APPLY) are single-owner ABI cores co-located here until the
 * mechanical split's byte-identical gate; see
 * {@code docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md}.
 */
final class Codegen {
  static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  static final ClassDesc CD_CON = ClassDesc.of("ghcjvm.rts.Con");
  static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  static final ClassDesc CD_PAP = ClassDesc.of("ghcjvm.rts.Pap");
  /** Backing-field owner for the array-backed sealed Pap shape (unsafeSharingEnv groups). */
  static final ClassDesc CD_PAP_N = ClassDesc.of("ghcjvm.rts.Pap$N");
  static final ClassDesc CD_APPLY = ClassDesc.of("ghcjvm.rts.Apply");
  static final ClassDesc CD_APPLY_FRAME = ClassDesc.of("ghcjvm.rts.ApplyFrame");
  static final ClassDesc CD_CATCH_FRAME = ClassDesc.of("ghcjvm.rts.CatchFrame");
  static final ClassDesc CD_CONTINUE_RESUME = ClassDesc.of("ghcjvm.rts.ContinueResume");
  static final ClassDesc CD_MVAR = ClassDesc.of("ghcjvm.rts.MVar");
  static final MethodTypeDesc MT_CONTINUE_FRAME = MethodTypeDesc.of(CD_INFO);
  static final MethodTypeDesc MT_MVAR_FIBER_I = MethodTypeDesc.of(CD_int, CD_FIBER);
  static final ClassDesc CD_CHARGE = ClassDesc.of("ghcjvm.rts.AllocationCharge");
  static final ClassDesc CD_HEAP_CLOSURE_OPS = ClassDesc.of("ghcjvm.rts.HeapClosureOps");
  static final MethodTypeDesc MT_CONSTRUCTOR_SIZE_WORDS = MethodTypeDesc.of(CD_int, CD_INFO);
  static final MethodTypeDesc MT_CHARGE_AFTER_SUCCESS = MethodTypeDesc.of(CD_void, CD_FIBER, CD_long);
  // W27: MallocOps.registerStaticPtr(long, long, Con) — emitted only for a
  // multi-word StaticPtr-constructor allocation site (see isStaticPtrConSite).
  static final MethodTypeDesc MT_REGISTER_STATIC_PTR =
      MethodTypeDesc.of(CD_void, CD_long, CD_long, CD_CON);
  static final ClassDesc CD_MASK_FRAME = ClassDesc.of("ghcjvm.rts.MaskFrame");
  static final ClassDesc CD_ATOMICALLY_FRAME = ClassDesc.of("ghcjvm.rts.AtomicallyFrame");
  static final ClassDesc CD_CATCH_RETRY_FRAME = ClassDesc.of("ghcjvm.rts.CatchRetryFrame");
  static final ClassDesc CD_STM = ClassDesc.of("ghcjvm.rts.Stm");
  static final ClassDesc CD_FD_WRITE = ClassDesc.of("ghcjvm.rts.FdWrite");
  static final MethodTypeDesc MT_FD_WRITE =
      MethodTypeDesc.of(CD_long, CD_long, CD_Object, CD_long);
  static final ClassDesc CD_MONOTONIC_CLOCK = ClassDesc.of("ghcjvm.rts.MonotonicClock");
  static final MethodTypeDesc MT_MONOTONIC_CLOCK_NOW_NANOS = MethodTypeDesc.of(CD_long);
  static final ClassDesc CD_WEAK = ClassDesc.of("ghcjvm.rts.Weak");
  static final MethodTypeDesc MT_WEAK_PERFORMGC = MethodTypeDesc.of(CD_int, CD_FIBER);
  static final ClassDesc CD_S0_MANAGED_SNAPSHOT_OPS = ClassDesc.of("ghcjvm.rts.S0ManagedSnapshotOps");
  static final MethodTypeDesc MT_S0_REALM = MethodTypeDesc.of(CD_long);
  static final MethodTypeDesc MT_S0_CAPTURE =
      MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long);
  static final MethodTypeDesc MT_S0_WRITEBACK =
      MethodTypeDesc.of(CD_int, CD_long, CD_long, CD_Object, CD_long, CD_long);
  static final MethodTypeDesc MT_S0_RELEASE = MethodTypeDesc.of(CD_int, CD_long, CD_long);
  static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  static final ClassDesc CD_BA_VIEW = ClassDesc.of("ghcjvm.rts.ByteArray$CountedLoopView");
  static final ClassDesc CD_BA_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  static final MethodTypeDesc MT_COUNTED_LOOP_VIEW =
      MethodTypeDesc.of(CD_BA_VIEW, CD_BA);
  static final MethodTypeDesc MT_INDEX_WORD8_HOISTED =
      MethodTypeDesc.of(CD_long, CD_Object, CD_BA_VIEW, CD_long);
  static final MethodTypeDesc MT_WRITE_WORD8_HOISTED =
      MethodTypeDesc.of(CD_void, CD_Object, CD_BA_VIEW, CD_long, CD_long);
  static final ClassDesc CD_SCHEDULER = ClassDesc.of("ghcjvm.rts.Scheduler");
  static final MethodTypeDesc MT_SCHEDULER_ENABLED_CAPABILITIES =
      MethodTypeDesc.of(CD_ADDR, CD_FIBER);
  static final ClassDesc CD_MD5 = ClassDesc.of("ghcjvm.rts.FingerprintMd5");
  static final MethodTypeDesc MT_MD5_INIT = MethodTypeDesc.of(CD_void, CD_ADDR);
  static final MethodTypeDesc MT_MD5_UPDATE = MethodTypeDesc.of(CD_void, CD_ADDR, CD_ADDR, CD_int);
  static final MethodTypeDesc MT_MD5_FINISH = MethodTypeDesc.of(CD_void, CD_ADDR, CD_ADDR);
  /**
   * W16-5a: compiler-side {@code $pureRec} kill switch. Read here, in the
   * compiler process, because generated code may not reference {@code
   * java/lang/System} (the Loader allowlist rejects it); generated code
   * references only allowlisted {@code java.lang} shapes and {@code
   * ghcjvm.rts.*}, never compiler classes, so shipped modules run without
   * the compiler on the classpath.
   */
  static boolean noPureRecSpeculation() {
    return Boolean.parseBoolean(
        System.getProperty(PureWorkerLowering.NO_PURE_WORKER_PROPERTY, "false"));
  }

  /**
   * W23: compiler-side {@code $unboxed} / carrier-{@code $pureRec} kill
   * switch. When {@code -Dghcjvm.noUnboxedWorker=true}, multi case
   * callsites compile straight to the eager explicit-stack path (same
   * discipline as {@link #noPureRecSpeculation}), so A/B measurement
   * compiles the module twice.
   */
  static final String NO_UNBOXED_WORKER_PROPERTY = "ghcjvm.noUnboxedWorker";

  static boolean noUnboxedSpeculation() {
    return Boolean.parseBoolean(System.getProperty(NO_UNBOXED_WORKER_PROPERTY, "false"));
  }

  /**
   * Wave 19 Track 4: cold-tail outlining kill switch (test-only measurement
   * knob; production default {@code true}). Read at emit time so the unit
   * check can compile the same fixture with and without outlining and report
   * the before/after {@code code_length} delta. Generated code never names
   * this property (same discipline as {@link #noPureRecSpeculation}).
   */
  static final String OUTLINE_COLD_TAILS_PROPERTY = "ghcjvm.codegen.outlineColdTails";

  static boolean outlineColdTails() {
    return Boolean.parseBoolean(System.getProperty(OUTLINE_COLD_TAILS_PROPERTY, "true"));
  }

  /**
   * Wave 26B mega-switch method splitting kill switch (test-only
   * measurement knob; production default {@code true}). Read at compile
   * time so the same fixture compiles with and without cold-arm outlining
   * and the check can report the before/after {@code code_length} delta.
   * Generated code never names this property (same discipline as
   * {@link #noPureRecSpeculation}).
   */
  static final String OUTLINE_COLD_ARMS_PROPERTY = "ghcjvm.codegen.outlineColdArms";

  static boolean outlineColdArms() {
    return Boolean.parseBoolean(System.getProperty(OUTLINE_COLD_ARMS_PROPERTY, "true"));
  }

  /** Whether this method's cold tails delegate to {@link HotMethodOutliner}. */
  private static boolean useOutliner(Method m) {
    return m.directLane && outlineColdTails();
  }
  static final ClassDesc CD_LIBDW = ClassDesc.of("ghcjvm.rts.LibdwDisabled");
  static final MethodTypeDesc MT_LIBDW_TAKE = MethodTypeDesc.of(CD_ADDR);
  static final MethodTypeDesc MT_LIBDW_CLEAR = MethodTypeDesc.of(CD_void);
  static final MethodTypeDesc MT_LIBDW_BACKTRACE = MethodTypeDesc.of(CD_ADDR, CD_Object);
  static final MethodTypeDesc MT_LIBDW_LOOKUP =
      MethodTypeDesc.of(CD_int, CD_Object, CD_Object, CD_Object);
  static final MethodTypeDesc MT_LIBDW_ADDR = MethodTypeDesc.of(CD_ADDR);
  static final ClassDesc CD_STABLEPTROPS = ClassDesc.of("ghcjvm.rts.StablePtrOps");
  static final MethodTypeDesc MT_STABLEPTROPS_FREE = MethodTypeDesc.of(CD_void, CD_Object);
  static final ClassDesc CD_EVENTMANAGERSTORE = ClassDesc.of("ghcjvm.rts.EventManagerStore");
  static final MethodTypeDesc MT_EVENTMANAGERSTORE_GETORSET =
      MethodTypeDesc.of(CD_Object, CD_Object);
  static final ClassDesc CD_IOMANAGERTHREADSTORE = ClassDesc.of("ghcjvm.rts.IOManagerThreadStore");
  static final MethodTypeDesc MT_IOMANAGERTHREADSTORE_GETORSET =
      MethodTypeDesc.of(CD_Object, CD_Object);
  static final ClassDesc CD_SAVEDTERMIOSSTORE = ClassDesc.of("ghcjvm.rts.SavedTermiosStore");
  static final MethodTypeDesc MT_SAVEDTERMIOSSTORE_GET =
      MethodTypeDesc.of(CD_ADDR, CD_long);
  static final MethodTypeDesc MT_SAVEDTERMIOSSTORE_SET =
      MethodTypeDesc.of(CD_void, CD_long, CD_ADDR);
  static final ClassDesc CD_MALLOCOPS = ClassDesc.of("ghcjvm.rts.MallocOps");
  static final MethodTypeDesc MT_MALLOCOPS_MALLOC =
      MethodTypeDesc.of(CD_ADDR, CD_long);
  static final MethodTypeDesc MT_MALLOCOPS_FREE =
      MethodTypeDesc.of(CD_void, CD_ADDR);
  static final MethodTypeDesc MT_MALLOCOPS_RESOLVE_LABEL =
      MethodTypeDesc.of(CD_ADDR, CD_String);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_FOREIGN =
      MethodTypeDesc.of(CD_Object, CD_String, CD_String, CD_Object.arrayType());
  static final MethodTypeDesc MT_MALLOCOPS_CHECK_POST_CALL =
      MethodTypeDesc.of(CD_int, CD_FIBER);
  static final MethodTypeDesc MT_MALLOCOPS_RESOLVE_PLAN =
      MethodTypeDesc.of(CD_Object, CD_String, CD_String);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN =
      MethodTypeDesc.of(CD_Object, CD_Object, CD_String, CD_String, CD_Object.arrayType());
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN_1L =
      MethodTypeDesc.of(CD_long, CD_Object, CD_String, CD_String, CD_long);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN_2L =
      MethodTypeDesc.of(CD_long, CD_Object, CD_String, CD_String, CD_long, CD_long);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN_0L =
      MethodTypeDesc.of(CD_long, CD_Object, CD_String, CD_String);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN_3L =
      MethodTypeDesc.of(CD_long, CD_Object, CD_String, CD_String, CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN_4L = MethodTypeDesc.of(CD_long, CD_Object,
      CD_String, CD_String, CD_long, CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN_5L = MethodTypeDesc.of(CD_long, CD_Object,
      CD_String, CD_String, CD_long, CD_long, CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_MALLOCOPS_INVOKE_PLAN_6L = MethodTypeDesc.of(CD_long, CD_Object,
      CD_String, CD_String, CD_long, CD_long, CD_long, CD_long, CD_long, CD_long);
  static final ClassDesc CD_MEMMOVEOPS = ClassDesc.of("ghcjvm.rts.MemMoveOps");
  static final MethodTypeDesc MT_MEMMOVEOPS_MOVE =
      MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_ADDR, CD_long);
  static final ClassDesc CD_CSTRINGOPS = ClassDesc.of("ghcjvm.rts.CStringOps");
  static final MethodTypeDesc MT_CSTRINGOPS_STRLEN =
      MethodTypeDesc.of(CD_long, CD_ADDR);
  static final MethodTypeDesc MT_CSTRINGOPS_PANIC = MethodTypeDesc.of(CD_int, CD_FIBER, CD_ADDR);
  static final MethodTypeDesc MT_PRIMFLOAT_RINT_DOUBLE =
      MethodTypeDesc.of(
          java.lang.constant.ConstantDescs.CD_double, java.lang.constant.ConstantDescs.CD_double);
  static final MethodTypeDesc MT_PRIMFLOAT_RINT_FLOAT =
      MethodTypeDesc.of(
          java.lang.constant.ConstantDescs.CD_float, java.lang.constant.ConstantDescs.CD_float);
  static final ClassDesc CD_FLOATCLASSIFYOPS = ClassDesc.of("ghcjvm.rts.FloatClassifyOps");
  static final ClassDesc CD_DOUBLECLASSIFYOPS = ClassDesc.of("ghcjvm.rts.DoubleClassifyOps");
  static final MethodTypeDesc MT_CLASSIFY_RAWBITS = MethodTypeDesc.of(CD_long, CD_long);
  static final MethodTypeDesc MT_POSIXTERMOPS_FSTAT =
      MethodTypeDesc.of(CD_int, CD_long, CD_ADDR);
  static final MethodTypeDesc MT_POSIXTERMOPS_STATMODE =
      MethodTypeDesc.of(CD_int, CD_ADDR);
  static final ClassDesc CD_POSIXSTATFIELDSOPS = ClassDesc.of("ghcjvm.rts.PosixStatFieldsOps");
  static final MethodTypeDesc MT_POSIXSTATFIELDSOPS_FIELD =
      MethodTypeDesc.of(CD_long, CD_ADDR);
  static final MethodTypeDesc MT_POSIXSTATFIELDSOPS_MODETEST =
      MethodTypeDesc.of(CD_int, CD_long);
  static final ClassDesc CD_POSIXTERMOPS = ClassDesc.of("ghcjvm.rts.PosixTermOps");
  static final MethodTypeDesc MT_POSIXTERMOPS_LFLAG = MethodTypeDesc.of(CD_long, CD_ADDR);
  static final MethodTypeDesc MT_POSIXTERMOPS_POKE = MethodTypeDesc.of(CD_void, CD_ADDR, CD_long);
  static final MethodTypeDesc MT_POSIXTERMOPS_CCADDR = MethodTypeDesc.of(CD_ADDR, CD_ADDR);
  static final MethodTypeDesc MT_POSIXTERMOPS_CONST = MethodTypeDesc.of(CD_int);
  static final MethodTypeDesc MT_POSIXTERMOPS_TCGETATTR =
      MethodTypeDesc.of(CD_int, CD_long, CD_ADDR);
  static final MethodTypeDesc MT_POSIXTERMOPS_SIGEMPTYSET =
      MethodTypeDesc.of(CD_int, CD_ADDR);
  static final MethodTypeDesc MT_POSIXTERMOPS_SIGADDSET =
      MethodTypeDesc.of(CD_int, CD_ADDR, CD_long);
  static final MethodTypeDesc MT_POSIXTERMOPS_SIGPROCMASK =
      MethodTypeDesc.of(CD_int, CD_long, CD_ADDR, CD_ADDR);
  static final MethodTypeDesc MT_POSIXTERMOPS_TCSETATTR =
      MethodTypeDesc.of(CD_int, CD_long, CD_long, CD_ADDR);
  static final MethodTypeDesc MT_POSIXTERMOPS_SIZEOF = MethodTypeDesc.of(CD_long);
  static final ClassDesc CD_TOPHANDLEROPS = ClassDesc.of("ghcjvm.rts.TopHandlerOps");
  static final MethodTypeDesc MT_TOPHANDLEROPS_INSTALL =
      MethodTypeDesc.of(CD_Object, CD_Object);
  static final ClassDesc CD_IPE = ClassDesc.of("ghcjvm.rts.IpeOps");
  static final MethodTypeDesc MT_IPE_LOOKUP = MethodTypeDesc.of(CD_boolean, CD_ADDR, CD_ADDR);
  static final ClassDesc CD_ICONVOWNER = ClassDesc.of("ghcjvm.rts.LocaleIconvOwner");
  static final MethodTypeDesc MT_ICONVOWNER_LOCALE = MethodTypeDesc.of(CD_ADDR);
  static final ClassDesc CD_ICONVOPS = ClassDesc.of("ghcjvm.rts.IconvOps");
  static final MethodTypeDesc MT_ICONVOPS_OPEN = MethodTypeDesc.of(CD_long, CD_ADDR, CD_ADDR);
  static final MethodTypeDesc MT_ICONVOPS_CLOSE = MethodTypeDesc.of(CD_int, CD_long);
  static final MethodTypeDesc MT_ICONVOPS_CONVERT =
      MethodTypeDesc.of(CD_long, CD_long, CD_ADDR, CD_ADDR, CD_ADDR, CD_ADDR);
  static final ClassDesc CD_DEVICE_ERRNO = ClassDesc.of("ghcjvm.rts.DeviceErrno");
  static final ClassDesc CD_THREADLABELOPS = ClassDesc.of("ghcjvm.rts.ThreadLabelOps");
  static final MethodTypeDesc MT_THREADLABELOPS_BOUND = MethodTypeDesc.of(CD_long);
  static final ClassDesc CD_POSIXFDOPS = ClassDesc.of("ghcjvm.rts.PosixFdOps");
  static final MethodTypeDesc MT_POSIXFDOPS_READ =
      MethodTypeDesc.of(CD_long, CD_long, CD_ADDR, CD_long);
  static final MethodTypeDesc MT_POSIXFDOPS_WRITE =
      MethodTypeDesc.of(CD_long, CD_long, CD_ADDR, CD_long);
  static final MethodTypeDesc MT_POSIXFDOPS_DUP =
      MethodTypeDesc.of(CD_int, CD_long);
  static final ClassDesc CD_SIGNALINSTALLOPS = ClassDesc.of("ghcjvm.rts.SignalInstallOps");
  static final MethodTypeDesc MT_SIGNALINSTALLOPS_INSTALL_NULL_MASK =
      MethodTypeDesc.of(CD_long, CD_long, CD_long, CD_Object);
  static final ClassDesc CD_STACKOVERFLOWREPORTOPS =
      ClassDesc.of("ghcjvm.rts.StackOverflowReportOps");
  static final MethodTypeDesc MT_STACKOVERFLOWREPORTOPS_REPORT =
      MethodTypeDesc.of(CD_void, CD_FIBER, CD_Object);
  static final ClassDesc CD_ERRORBELCHOPS = ClassDesc.of("ghcjvm.rts.ErrorBelchOps");
  static final MethodTypeDesc MT_ERRORBELCHOPS_BELCH2 =
      MethodTypeDesc.of(CD_void, CD_FIBER, CD_Object, CD_Object);
  static final ClassDesc CD_PROGRAMARGV = ClassDesc.of("ghcjvm.rts.ProgramArgv");
  static final MethodTypeDesc MT_PROGRAMARGV_FILL =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_Object, CD_PROGRAMARGV);
  static final ClassDesc CD_HEAPOVERFLOWREPORTOPS =
      ClassDesc.of("ghcjvm.rts.HeapOverflowReportOps");
  static final MethodTypeDesc MT_HEAPOVERFLOWREPORTOPS_REPORT =
      MethodTypeDesc.of(CD_void, CD_FIBER);
  static final ClassDesc CD_RUNTIMEEXITOPS = ClassDesc.of("ghcjvm.rts.RuntimeExitOps");
  static final MethodTypeDesc MT_RUNTIMEEXITOPS_EXIT =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_long, CD_long);
  static final MethodTypeDesc MT_RUNTIMEEXITOPS_SIGNAL =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_long, CD_long);
  static final ClassDesc CD_PRIMFLOATENCODEOPS = ClassDesc.of("ghcjvm.rts.PrimFloatEncodeOps");
  static final MethodTypeDesc MT_PRIMFLOAT_TO_DOUBLE =
      MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_double, CD_long, CD_long);
  static final MethodTypeDesc MT_PRIMFLOAT_TO_FLOAT =
      MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_float, CD_long, CD_long);
  static final ClassDesc CD_ALLOCATIONCOUNTEROPS =
      ClassDesc.of("ghcjvm.rts.AllocationCounterOps");
  static final MethodTypeDesc MT_ALLOC_READ_CURRENT =
      MethodTypeDesc.of(CD_long, CD_FIBER);
  static final MethodTypeDesc MT_ALLOC_READ_OTHER =
      MethodTypeDesc.of(CD_long, CD_FIBER, CD_Object);
  static final ClassDesc CD_POSIXFDTABLE = ClassDesc.of("ghcjvm.rts.PosixFdTable");
  static final MethodTypeDesc MT_POSIXFDTABLE_UNLOCK =
      MethodTypeDesc.of(CD_int, CD_long);
  static final MethodTypeDesc MT_POSIXFDOPS_CLOSE =
      MethodTypeDesc.of(CD_int, CD_long);
  static final ClassDesc CD_LIBCSTDIO = ClassDesc.of("ghcjvm.rts.LibcStdioOps");
  static final MethodTypeDesc MT_LIBCSTDIO_PUTCHAR =
      MethodTypeDesc.of(CD_int, CD_long);
  static final ClassDesc CD_DEVICETTY = ClassDesc.of("ghcjvm.rts.DeviceTty");
  static final MethodTypeDesc MT_DEVICETTY_ISATTY =
      MethodTypeDesc.of(CD_long, CD_long);
  static final MethodTypeDesc MT_POSIXFDOPS_LSEEK =
      MethodTypeDesc.of(CD_long, CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_POSIXFDOPS_SEEKCONST =
      MethodTypeDesc.of(CD_int);
  static final MethodTypeDesc MT_POSIXFDOPS_FTRUNCATE =
      MethodTypeDesc.of(CD_int, CD_long, CD_long);
  static final MethodTypeDesc MT_POSIXFDOPS_DUP2 =
      MethodTypeDesc.of(CD_int, CD_long, CD_long);
  static final ClassDesc CD_SAFEIOOPS = ClassDesc.of("ghcjvm.rts.SafeIoOps");
  static final MethodTypeDesc MT_SAFEIOOPS_READSAFE =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_long, CD_ADDR, CD_long);
  static final MethodTypeDesc MT_SAFEIOOPS_WRITESAFE =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_long, CD_ADDR, CD_long);
  static final ClassDesc CD_FDWAITOPS = ClassDesc.of("ghcjvm.rts.FdWaitOps");
  static final MethodTypeDesc MT_FDWAITOPS_POLLREADY =
      MethodTypeDesc.of(CD_int, CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_FDWAITOPS_FDREADYSAFE =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_CLEAR_BANK = MethodTypeDesc.ofDescriptor("()V");
  static final MethodTypeDesc MT_DEVICE_ERRNO_GET = MethodTypeDesc.of(CD_int);
  static final ClassDesc CD_STRERROROPS = ClassDesc.of("ghcjvm.rts.StrerrorOps");
  static final MethodTypeDesc MT_STRERROROPS_REQUEST =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_int, CD_ADDR, CD_long);
  static final MethodTypeDesc MT_ADDR_NULLADDR = MethodTypeDesc.of(CD_ADDR);
  static final ClassDesc CD_CAF_REGISTRY = ClassDesc.of("ghcjvm.rts.CafRegistry");
  static final ClassDesc CD_STACKCLONE = ClassDesc.of("ghcjvm.rts.StackClone");
  static final ClassDesc CD_SNAPSHOT = ClassDesc.of("ghcjvm.rts.StackClone$Snapshot");
  static final ClassDesc CD_CLONE_FAILED = ClassDesc.of("ghcjvm.rts.StackClone$CloneFailedException");
  static final MethodTypeDesc MT_STACKCLONE_SNAPSHOT = MethodTypeDesc.of(CD_SNAPSHOT, CD_FIBER);
  static final ClassDesc CD_STACKDECODE = ClassDesc.of("ghcjvm.rts.StackDecodeFacade");
  static final MethodTypeDesc MT_DECODE_FIELDS = MethodTypeDesc.of(CD_long, CD_Object);
  static final MethodTypeDesc MT_DECODE_CLOSURE = MethodTypeDesc.of(CD_Object, CD_Object, CD_long);
  static final MethodTypeDesc MT_DECODE_WORD = MethodTypeDesc.of(CD_long, CD_Object, CD_long);
  static final MethodTypeDesc MT_DECODE_UNDERFLOW = MethodTypeDesc.of(CD_Object, CD_Object, CD_long);
  static final MethodTypeDesc MT_DECODE_ADVANCE =
      MethodTypeDesc.of(CD_void, CD_FIBER, CD_Object, CD_long);
  static final MethodTypeDesc MT_DECODE_SMALL =
      MethodTypeDesc.of(CD_void, CD_FIBER, CD_Object, CD_long);
  static final MethodTypeDesc MT_DECODE_ITBL =
      MethodTypeDesc.of(CD_void, CD_FIBER, CD_Object, CD_long);
  static final MethodTypeDesc MT_DECODE_ITBL_ADDR = MethodTypeDesc.of(CD_ADDR, CD_Object);
  static final MethodTypeDesc MT_DECODE_LARGE =
      MethodTypeDesc.of(CD_void, CD_FIBER, CD_Object, CD_long);
  static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  static final ClassDesc CD_OBJECT_ARR = CD_Object.arrayType();
  static final MethodTypeDesc MT_BLOCK = MethodTypeDesc.of(CD_int, CD_FIBER);
  static final MethodTypeDesc MT_INIT_INFOS = MethodTypeDesc.of(CD_void, CD_INFO_ARR);
  static final MethodTypeDesc MT_FILL_CAF = MethodTypeDesc.of(CD_void, CD_OBJECT_ARR);
  /**
   * Wave 10-4 PAP hoisting: per-module deduplicated PAP descriptors and
   * {@code argReps} templates live in these instance fields, initialized
   * once in {@code <init>} (never a {@code <clinit>}: Loader forbids it).
   * Block bodies load them from {@code this} instead of calling {@code
   * Pap.descriptor(String)} and filling a fresh {@code byte[]} per call.
   */
  static final ClassDesc CD_BYTE_ARR =
      java.lang.constant.ConstantDescs.CD_byte.arrayType();
  static final ClassDesc CD_BYTE_ARR_ARR = CD_BYTE_ARR.arrayType();
  static final MethodTypeDesc MT_INIT_PAP_DESCS = MethodTypeDesc.of(CD_void, CD_INFO_ARR);
  static final MethodTypeDesc MT_INIT_PAP_REPS = MethodTypeDesc.of(CD_void, CD_BYTE_ARR_ARR);
  /**
   * Wave 10-4 PAP sharding: every {@code initPapDescs$k}/{@code initPapReps$k}
   * helper is bounded by the cumulative worst-case byte budget below (well
   * under {@link ClassLimits#SHARD_CODE_MAX}), with the legacy 256-entry cap
   * retained as a secondary bound so small-entry sharding is unchanged.
   */
  static final int PAP_SHARD_BYTES = 32768;
  /** Entries per PAP init helper: secondary cap behind {@link #PAP_SHARD_BYTES}. */
  static final int PAP_SHARD_ENTRIES = 256;
  static final MethodTypeDesc MT_RUN_RANGE = MethodTypeDesc.of(CD_int, CD_int, CD_FIBER);
  static final MethodTypeDesc MT_INFO_BLOCK =
      MethodTypeDesc.of(CD_INFO, CD_CODE, CD_int, CD_int, CD_String, CD_int, CD_int, CD_int, CD_int);
  static final MethodTypeDesc MT_INFO_BLOCK_WITH_FORMAL =
      MethodTypeDesc.of(
          CD_INFO, CD_CODE, CD_int, CD_int, CD_String, CD_int, CD_int, CD_int, CD_int, CD_int);
  static final MethodTypeDesc MT_THUNK_INFO = MethodTypeDesc.of(CD_void, CD_INFO);
  static final MethodTypeDesc MT_INFO_THUNK_BLOCK =
      MethodTypeDesc.of(CD_INFO, CD_CODE, CD_int, CD_String, CD_int, CD_int, CD_int, CD_int,
          CD_boolean);
  static final MethodTypeDesc MT_THUNK_CAF = MethodTypeDesc.of(CD_THUNK, CD_INFO);
  static final MethodTypeDesc MT_THUNK_ENV =
      MethodTypeDesc.of(CD_void, CD_long.arrayType(), CD_OBJECT_ARR);
  static final MethodTypeDesc MT_THUNK_OF0 = MethodTypeDesc.of(CD_THUNK, CD_INFO);
  static final MethodTypeDesc MT_THUNK_OF_REF1 =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_Object);
  static final MethodTypeDesc MT_THUNK_OF_REF2 =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_Object, CD_Object);
  static final MethodTypeDesc MT_THUNK_OF_WORD1 =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_long);
  static final MethodTypeDesc MT_THUNK_OF_WORD1_REF1 =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_long, CD_Object);
  static final MethodTypeDesc MT_THUNK_SET_REF1 = MethodTypeDesc.of(CD_void, CD_Object);
  /**
   * Wave 22A (ISO-03): non-updating single-entry factories. The generated
   * bytecode names only {@code ghcjvm.rts.Thunk} (already allowlisted);
   * {@code Thunk$SingleEntry} is an internal detail of the factory return.
   */
  static final MethodTypeDesc MT_THUNK_SINGLEENTRY_OF0 = MethodTypeDesc.of(CD_THUNK, CD_INFO);
  static final MethodTypeDesc MT_THUNK_SINGLEENTRY_OF_REF1 =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_Object);
  static final MethodTypeDesc MT_THUNK_SINGLEENTRY_OF_REF2 =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_Object, CD_Object);
  /**
   * Wave 22C (ISO-03a): general single-entry factory {@code
   * Thunk.singleEntry(Info, long[], Object[])} for word-capturing and
   * wider-than-2-ref shapes. Names only {@code ghcjvm.rts.Thunk}.
   */
  static final MethodTypeDesc MT_THUNK_SINGLEENTRY =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_long.arrayType(), CD_Object.arrayType());
  /**
   * Wave 22A (ISO-03): selector-thunk factory {@code Thunk.selector(Info,
   * Object, int)}. Likewise names only {@code ghcjvm.rts.Thunk}.
   */
  static final MethodTypeDesc MT_THUNK_SELECTOR =
      MethodTypeDesc.of(CD_THUNK, CD_INFO, CD_Object, CD_int);
  static final MethodTypeDesc MT_THUNK_SET_REF2 =
      MethodTypeDesc.of(CD_void, CD_Object, CD_Object);
  static final MethodTypeDesc MT_THUNK_SET_WORD1 = MethodTypeDesc.of(CD_void, CD_long);
  static final MethodTypeDesc MT_THUNK_SET_WORD1_REF1 =
      MethodTypeDesc.of(CD_void, CD_long, CD_Object);
  /**
   * W8-3 Cause B: acquire-read pair for the evaluated-thunk fast path.
   * {@link Thunk#stateAcquire} and {@link Thunk#payload} are the public
   * JMM acquire reads (INV-RTS-004) mirroring {@code Thunk.enter}: a
   * settled {@link Thunk#INDIRECTION} over a {@link Con} dispatches inline.
   * W19-3 adds the single-acquire form below; new emission prefers it.
   */
  static final MethodTypeDesc MT_THUNK_STATE_ACQUIRE = MethodTypeDesc.of(CD_int);
  static final MethodTypeDesc MT_THUNK_PAYLOAD = MethodTypeDesc.of(CD_Object);
  /**
   * W19-3 single-acquire WHNF peek: one {@code STATE_OR_PAYLOAD.getAcquire}
   * read replaces the {@code stateAcquire}/{@code payload} pair (ADR 0013
   * multiplexes state and payload into one reference, so one acquire can
   * never tear). Null means unevaluated, black-holed, or a null-payload
   * indirection — all slow-path cases, exactly as before.
   */
  static final MethodTypeDesc MT_THUNK_UNWRAP = MethodTypeDesc.of(CD_Object);
  /** Recursive group: Pap over shared env arrays (elements filled after ctor). */
  static final MethodTypeDesc MT_PAP_UNSAFE_SHARING_ENV =
      MethodTypeDesc.of(
          CD_PAP,
          CD_INFO,
          CD_INFO,
          CD_long.arrayType(),
          CD_OBJECT_ARR,
          java.lang.constant.ConstantDescs.CD_byte.arrayType(),
          CD_int);
  static final MethodTypeDesc MT_PAP_SEAL = MethodTypeDesc.of(CD_void);
  static final MethodTypeDesc MT_PAP_OF_FUNCTION = MethodTypeDesc.of(CD_PAP, CD_INFO);
  static final MethodTypeDesc MT_PAP_DESCRIPTOR = MethodTypeDesc.of(CD_INFO, CD_String);
  /**
   * Wave 10-4 plus-delta scalarization: fused {@code Addr} calls taking the
   * plus base plus an extra {@code long} delta instead of a transient.
   */
  static final MethodTypeDesc MT_ADDR_READ8_PLUS =
      MethodTypeDesc.of(CD_byte, CD_long, CD_long);
  static final MethodTypeDesc MT_ADDR_WRITE8_PLUS =
      MethodTypeDesc.of(CD_void, CD_long, CD_long, CD_byte);
  static final MethodTypeDesc MT_ADDR_READ_PLUS =
      MethodTypeDesc.of(CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_ADDR_WRITE_PLUS =
      MethodTypeDesc.of(CD_void, CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_ADDR_CMP_PLUS =
      MethodTypeDesc.of(CD_boolean, CD_ADDR, CD_long);
  static final MethodTypeDesc MT_ADDR_EQ_PLUS_CARRIER =
      MethodTypeDesc.of(CD_boolean, CD_Object, CD_long, CD_Object);
  static final MethodTypeDesc MT_ADDR_MINUS_PLUS_CARRIER =
      MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_Object);
  static final MethodTypeDesc MT_ADDR_MINUS_BY_PLUS_CARRIER =
      MethodTypeDesc.of(CD_long, CD_Object, CD_Object, CD_long);
  /**
   * Wave 10-4 P4: zero-allocation strict validation of
   * {@code case plusAddr#(base, delta)} at the case site
   * ({@code Addr.validatePlusCarrier}).
   */
  static final MethodTypeDesc MT_ADDR_VALIDATE_PLUS_CARRIER =
      MethodTypeDesc.of(CD_void, CD_Object, CD_long);
  /**
   * W20-5 lane fusion: static 2-lane {@code Addr} calls taking the tracked
   * {@code (owner, offset)} lanes directly, with the plus delta folded into
   * the offset by wrapping JVM arithmetic (bit-identical to the unfused
   * {@code plusAddr#} composition, whose offset arithmetic wraps and whose
   * overflow is refused exactly once at use). Reuses
   * {@link AddrAbiLowering}'s shapes where they match; the validate/span
   * helpers are new.
   */
  static final MethodTypeDesc MT_ADDR_VALIDATE_PLUS_LANE =
      MethodTypeDesc.of(CD_void, CD_Object);
  static final MethodTypeDesc MT_ADDR_VALIDATE_SPAN =
      MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_boolean);
  static final MethodTypeDesc MT_LANE_CMP2 =
      MethodTypeDesc.of(CD_boolean, CD_Object, CD_long, CD_Object, CD_long);
  static final MethodTypeDesc MT_LANE_FAST_READ8 =
      MethodTypeDesc.of(CD_byte, CD_Object, CD_long);
  static final MethodTypeDesc MT_LANE_FAST_WRITE8 =
      MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_byte);
  static final MethodTypeDesc MT_LANE_FAST_READ3264 =
      MethodTypeDesc.of(CD_long, CD_Object, CD_long);
  static final MethodTypeDesc MT_LANE_FAST_WRITE3264 =
      MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long);
  static final MethodTypeDesc MT_APPLY_WORD =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_long);
  static final MethodTypeDesc MT_APPLY_REF =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_Object);
  static final MethodTypeDesc MT_APPLY_RR =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_Object, CD_Object);
  static final MethodTypeDesc MT_APPLY_RW =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_Object, CD_long);
  static final MethodTypeDesc MT_APPLY_WR =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_long, CD_Object);
  static final MethodTypeDesc MT_APPLY_WW =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_long, CD_long);
  static final MethodTypeDesc MT_APPLY_VOID = MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object);
  /**
   * ADR 0012 §1a: unknown generic application leaves Codegen as {@code invokedynamic}
   * bootstrapped by {@link ghcjvm.rts.ApplyBootstrap} (same stack signatures as the
   * matching {@code Apply.apply*} entrypoints). {@code CD_APPLY} stays for the RTS
   * fallback handle and for {@code native-hs/plan-*} callers; generated code no longer
   * names it directly.
   */
  static final ClassDesc CD_APPLY_BOOTSTRAP = ClassDesc.of("ghcjvm.rts.ApplyBootstrap");
  static final ClassDesc CD_BSM_LOOKUP = ClassDesc.of("java.lang.invoke.MethodHandles$Lookup");
  static final ClassDesc CD_BSM_TYPE = ClassDesc.of("java.lang.invoke.MethodType");
  static final ClassDesc CD_BSM_CALLSITE = ClassDesc.of("java.lang.invoke.CallSite");
  static final MethodTypeDesc MT_BSM =
      MethodTypeDesc.of(CD_BSM_CALLSITE, CD_BSM_LOOKUP, CD_String, CD_BSM_TYPE);
  static final java.lang.constant.DirectMethodHandleDesc BSM_VOID =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_APPLY_BOOTSTRAP, "bootstrapVoid", MT_BSM);
  static final java.lang.constant.DirectMethodHandleDesc BSM_REF =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_APPLY_BOOTSTRAP, "bootstrapRef", MT_BSM);
  static final java.lang.constant.DirectMethodHandleDesc BSM_WORD =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_APPLY_BOOTSTRAP, "bootstrapWord", MT_BSM);
  static final java.lang.constant.DirectMethodHandleDesc BSM_RR =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_APPLY_BOOTSTRAP, "bootstrapRR", MT_BSM);
  static final java.lang.constant.DirectMethodHandleDesc BSM_RW =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_APPLY_BOOTSTRAP, "bootstrapRW", MT_BSM);
  static final java.lang.constant.DirectMethodHandleDesc BSM_WR =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_APPLY_BOOTSTRAP, "bootstrapWR", MT_BSM);
  static final java.lang.constant.DirectMethodHandleDesc BSM_WW =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_APPLY_BOOTSTRAP, "bootstrapWW", MT_BSM);

  /** Emit one unknown-application {@code invokedynamic} (ADR 0012 §1a). */
  static void indyApply(
      CodeBuilder cb,
      String name,
      MethodTypeDesc type,
      java.lang.constant.DirectMethodHandleDesc bsm) {
    cb.invokedynamic(java.lang.constant.DynamicCallSiteDesc.of(bsm, name, type));
  }

  /** Map a pair-apply entrypoint name to its bootstrap. */
  static java.lang.constant.DirectMethodHandleDesc bsmForApply2(String apply2) {
    return switch (apply2) {
      case "applyRR" -> BSM_RR;
      case "applyRW" -> BSM_RW;
      case "applyWR" -> BSM_WR;
      case "applyWW" -> BSM_WW;
      default -> throw new IllegalArgumentException("unknown pair apply " + apply2);
    };
  }

  /**
   * W20-2 (ADR 0012 §1b): per-arity FFI downcall bootstraps on {@code
   * ghcjvm.rts.FfiDowncallBootstrap} ({@code bootstrapPlan0..6}, descriptor
   * {@code (Lookup, String, MethodType, String) CallSite} where the trailing
   * {@code String} is the FFI signature). The {@code invokedynamic} name
   * carries the C symbol; the single bootstrap argument carries the
   * signature — exactly the shape {@link ghcjvm.rts.Loader} allowlists (one
   * {@code CONSTANT_String} argument, zero guest {@code MethodHandle}s).
   */
  static final ClassDesc CD_FFI_BOOTSTRAP = ClassDesc.of("ghcjvm.rts.FfiDowncallBootstrap");
  static final MethodTypeDesc MT_FFI_BSM = MethodTypeDesc.ofDescriptor(
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;");

  /** The allowlisted bootstrap for one unboxed FFI arity (0..6). */
  static java.lang.constant.DirectMethodHandleDesc bsmForFfiArity(int arity) {
    return java.lang.constant.MethodHandleDesc.ofMethod(
        java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
        CD_FFI_BOOTSTRAP, "bootstrapPlan" + arity, MT_FFI_BSM);
  }

  /**
   * W20-2: whether this user-foreign call takes the {@code invokedynamic
   * FfiDowncallBootstrap} fast path: {@code ccall unsafe} non-interruptible
   * static C symbols with {@code 0..6} scalar {@code long}-lane arguments
   * and a {@code void}/{@code long} result. Pointer ({@code addr}/{@code
   * unlifted}) and floating ({@code float}/{@code double}) lanes, safe /
   * interruptible targets, dynamic targets, and variadic CAPI-printf shapes
   * stay on the plan-call path with identical semantics.
   */
  static boolean isIndyWordRep(String repName) {
    return switch (repName) {
      case "int8", "word8", "int16", "word16", "int32", "word32", "int64", "word64",
          "int", "word", "long", "ulong", "size", "ssize" ->
        true;
      default -> false;
    };
  }

  /**
   * Wave 22B: compile-time cross-module linking (ADR 0012 §1a, ADR 0013 L4/L5,
   * INV-RTS-003). The on-disk {@code .class} bytes stay 100% immutable (no
   * load-time rewrite, {@code -XX:AOTCache}-clean):
   *
   * <ul>
   *   <li>Exact-arity cross-module {@code $direct} calls already link via
   *       per-callsite {@code invokedynamic ImportBootstrap} (ADR 0012 §1c),
   *       whose {@code ConstantCallSite} binds directly to the target
   *       module's static {@code b&lt;N&gt;$direct} worker with zero
   *       {@code this.infos[]} loads. When the target's class and worker are
   *       statically bound, {@link #directStaticImport} emits a direct
   *       {@code invokestatic} the {@link ghcjvm.rts.Loader} allowlists.</li>
   *   <li>Settled immutable descriptors (constructor {@code Info} tables,
   *       nullary {@code Con} singletons, manifest non-CAF statics) load via
   *       {@code CONSTANT_Dynamic LinkerCondyBootstrap} behind
   *       {@code -Dghcjvm.codegen.linkerCondy=true}, so C2/Graal fold them to
   *       constants.</li>
   *   <li>Mutable CAFs load via {@code invokedynamic CafBootstrap} behind
   *       {@code -Dghcjvm.codegen.cafBootstrap=true}, whose
   *       {@code MutableCallSite} runs the standard {@link Thunk}
   *       claim/black-hole/update machine until WHNF settles, then seals.
   *       CAFs never resolve via condy (JVMS §5.4.3.6 sticky-exception
   *       rule).</li>
   * </ul>
   */
  static final ClassDesc CD_CAF_BOOTSTRAP = ClassDesc.of("ghcjvm.rts.CafBootstrap");
  static final ClassDesc CD_LINKER_CONDY_BOOTSTRAP = ClassDesc.of("ghcjvm.rts.LinkerCondyBootstrap");
  static final ClassDesc CD_CLASS = ClassDesc.of("java.lang.Class");
  static final MethodTypeDesc MT_CAF_BSM =
      MethodTypeDesc.of(CD_BSM_CALLSITE, CD_BSM_LOOKUP, CD_String, CD_BSM_TYPE,
          CD_String, CD_String, CD_String);
  static final MethodTypeDesc MT_CONDY_BSM =
      MethodTypeDesc.of(CD_Object, CD_BSM_LOOKUP, CD_String, CD_CLASS,
          CD_String, CD_String, CD_String);
  static final MethodTypeDesc MT_CAF_SITE = MethodTypeDesc.of(CD_Object);
  static final java.lang.constant.DirectMethodHandleDesc BSM_CAF =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_CAF_BOOTSTRAP, "bootstrap", MT_CAF_BSM);
  static final java.lang.constant.DirectMethodHandleDesc BSM_LINKER_CONDY =
      java.lang.constant.MethodHandleDesc.ofMethod(
          java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
          CD_LINKER_CONDY_BOOTSTRAP, "bootstrap", MT_CONDY_BSM);

  /** Emit one CAF {@code invokedynamic} (Wave 22B, flag-gated). */
  static void indyCaf(CodeBuilder cb, String unit, String module, String symbol) {
    cb.invokedynamic(java.lang.constant.DynamicCallSiteDesc.of(BSM_CAF, "caf",
        MT_CAF_SITE, unit, module, symbol));
  }

  /** Load one {@code cons[]} constructor descriptor, or its condy. */
  private void loadConsInfo(String unit, String module, String conKey, int ci, CodeBuilder cb) {
    if (LinkerCondyBootstrap.isEnabled()) {
      cb.ldc(java.lang.constant.DynamicConstantDesc.ofNamed(
          BSM_LINKER_CONDY, "info", CD_INFO, unit, module, conKey));
    } else {
      cb.aload(0);
      cb.getfield(thisClass, "cons", CD_INFO_ARR);
      cb.ldc(ci);
      cb.aaload();
    }
  }

  /**
   * Wave 22B: direct statically-bound cross-module worker call. Emits
   * {@code invokestatic TargetClass.b&lt;N&gt;$sdirect} when the
   * target module's class and worker are known at compile time (separate
   * modular compilation is preserved: the caller still compiles against its
   * own manifest, and {@link ghcjvm.rts.Loader} allowlists only
   * {@code b&lt;N&gt;$worker} shapes with a Fiber-led descriptor). Import
   * coordinates ride the manifest; the class/method pair is the link-time
   * static target. The static target is always the callee module's own
   * class: the {@code $sdirect} forwarder lives directly inside
   * {@code <Mod>.class} (no companion class), loads the module singleton
   * via {@code LinkerCondyBootstrap}, and tail-delegates to the instance
   * {@code b&lt;N&gt;$direct} worker.
   */
  static void directStaticImport(
      CodeBuilder cb, ClassDesc targetClass, String worker, MethodTypeDesc type) {
    if (targetClass == null || worker == null || type == null) {
      throw new IllegalArgumentException("directStaticImport requires target class, worker, type");
    }
    if (!worker.matches("b\\d+\\$(direct|sdirect|pure|pureRec|unboxed|jvmDirect)")) {
      throw new IllegalArgumentException("directStaticImport worker must be b<N>$worker, got " + worker);
    }
    cb.invokestatic(targetClass, worker, type);
  }

  /**
   * Wave 22B: the statically-known worker name for a cross-module call, or
   * null when the target is a plain Haskell name. Joint with {@link
   * ImportDirectLowering#importSite}: a plain name keeps the per-callsite
   * {@code invokedynamic ImportBootstrap} {@code ConstantCallSite} (bound
   * directly to the callee's {@code b<N>$direct} with zero {@code
   * this.infos[]} loads); a name that already is a {@code b<N>$worker} (export
   * metadata carrying the label, or a hand-built worker reference) takes the
   * {@link #directStaticImport} {@code invokestatic} above. Same allowlist
   * shape ({@code Loader.checkDirectWorkers}), same lane type.
   */
  static String directStaticWorkerName(Ident f) {
    if (f == null || f.isLocal() || f.name() == null) {
      return null;
    }
    if (f.unit() == null || f.module() == null) {
      return null;
    }
    if (f.name().matches("b\\d+\\$(direct|sdirect|pure|pureRec|unboxed|jvmDirect)")) {
      return f.name();
    }
    return null;
  }

  /**
   * Wave 22B: compile-time cross-JAR static worker index. {@link Main}
   * populates it from {@code --cp} entries (plus the default
   * {@code .build/boot-archive/boot-links-stored.jar} when present) before
   * compiling: every indexed {@code .link.json} {@code workers} section maps
   * {@code unit + module + symbol} to the owning class and its public
   * static {@code $sdirect} forwarder. A cross-module call whose callee
   * resolves here with an exactly matching lane descriptor emits a direct
   * {@code invokestatic TargetClass.b<N>$sdirect} (zero {@code this.infos[]}
   * loads, {@code -XX:AOTCache}-clean; {@link ghcjvm.rts.Loader} allowlists
   * the shape); anything unresolved keeps the {@code ImportBootstrap}
   * {@code ConstantCallSite} path.
   */
  static final class CrossJarWorkers {
    /**
     * One indexed static worker target: the callee module's own class plus
     * its public static {@code $sdirect} forwarder name and descriptor. The
     * forwarder lives directly inside {@code <Mod>.class} (no companion
     * class), so the owning class pairs 1-to-1 with its {@code .link.json};
     * an instance worker name must never be called statically.
     */
    record Entry(String cls, int arity, String direct, String directDesc) {}

    private record CacheKey(String canonicalPath, long lastModified, long size) {}

    /**
     * Per-classpath-entry parse cache keyed by {@code (canonicalPath,
     * lastModified, size)}, so daemon/batch runs parse each entry once
     * (a hit is one map lookup, well under 5 ms).
     */
    private static final ConcurrentHashMap<CacheKey, Map<String, Entry>> CACHE =
        new ConcurrentHashMap<>();

    /** The merged index for the current compilation (empty when no --cp). */
    private static volatile Map<String, Entry> active = Map.of();

    static void setActive(Map<String, Entry> index) {
      active = index == null || index.isEmpty() ? Map.of() : Map.copyOf(index);
    }

    /** Merge the cached per-entry indexes of every --cp path, in order. */
    static Map<String, Entry> indexOf(List<Path> cpEntries) {
      Map<String, Entry> merged = new LinkedHashMap<>();
      if (cpEntries == null) {
        return merged;
      }
      for (Path p : cpEntries) {
        if (p == null) {
          continue;
        }
        for (Map.Entry<String, Entry> e : forPath(p).entrySet()) {
          merged.putIfAbsent(e.getKey(), e.getValue());
        }
      }
      return merged;
    }

    /**
     * Resolve one cross-module callee by coordinates, or null when no
     * indexed static worker exists (the caller keeps ImportBootstrap).
     */
    static Entry resolve(String unit, String module, String name) {
      if (unit == null || module == null || name == null) {
        return null;
      }
      return active.get(unit + "\0" + module + "\0" + name);
    }

    private static Map<String, Entry> forPath(Path p) {
      String canonical;
      long lastModified;
      long size;
      try {
        Path real = p.toRealPath();
        canonical = real.toString();
        lastModified = Files.getLastModifiedTime(real).toMillis();
        size = Files.isDirectory(real) ? 0L : Files.size(real);
      } catch (java.io.IOException e) {
        canonical = p.toAbsolutePath().normalize().toString();
        lastModified = -1L;
        size = -1L;
      }
      CacheKey key = new CacheKey(canonical, lastModified, size);
      Map<String, Entry> hit = CACHE.get(key);
      if (hit != null) {
        return hit;
      }
      Map<String, Entry> parsed = parsePath(p);
      Map<String, Entry> prior = CACHE.putIfAbsent(key, parsed);
      return prior != null ? prior : parsed;
    }

    private static Map<String, Entry> parsePath(Path p) {
      Map<String, Entry> out = new LinkedHashMap<>();
      try {
        Path real = p.toRealPath();
        if (Files.isDirectory(real)) {
          List<Path> files = new ArrayList<>();
          try (var stream = Files.walk(real)) {
            stream.forEach(files::add);
          }
          files.sort(java.util.Comparator.comparing(Path::toString));
          for (Path f : files) {
            if (f.getFileName().toString().endsWith(".link.json")) {
              try {
                parseManifest(Files.readAllBytes(f), out);
              } catch (java.io.IOException | RuntimeException ignored) {
                // Auxiliary index data: one bad file never breaks the compile.
              }
            }
          }
        } else {
          String leaf = real.getFileName().toString();
          if (leaf.endsWith(".jar") || leaf.endsWith(".zip")) {
            try (java.util.zip.ZipFile zip = new java.util.zip.ZipFile(real.toFile())) {
              List<? extends java.util.zip.ZipEntry> entries = zip.stream()
                  .filter(e -> !e.isDirectory() && e.getName().endsWith(".link.json"))
                  .sorted(java.util.Comparator.comparing(java.util.zip.ZipEntry::getName))
                  .toList();
              for (java.util.zip.ZipEntry e : entries) {
                try (var in = zip.getInputStream(e)) {
                  parseManifest(in.readAllBytes(), out);
                } catch (java.io.IOException | RuntimeException ignored) {
                  // Auxiliary index data: one bad entry never breaks the compile.
                }
              }
            }
          } else if (leaf.endsWith(".link.json")) {
            parseManifest(Files.readAllBytes(real), out);
          }
        }
      } catch (java.io.IOException | RuntimeException ignored) {
        // Best-effort auxiliary index: a missing/unreadable --cp entry
        // simply yields no static targets (ImportBootstrap fallback).
      }
      return Map.copyOf(out);
    }

    private static void parseManifest(byte[] bytes, Map<String, Entry> out) {
      Object parsed;
      try {
        parsed = Json.parse(bytes);
      } catch (Json.Refused | RuntimeException e) {
        return;
      }
      if (!(parsed instanceof Map<?, ?> m)) {
        return;
      }
      Object unit = m.get("unit");
      Object module = m.get("module");
      Object workers = m.get("workers");
      if (!(unit instanceof String us) || !(module instanceof String ms)
          || !(workers instanceof Map<?, ?> wm)) {
        return;
      }
      for (Map.Entry<?, ?> e : wm.entrySet()) {
        if (!(e.getKey() instanceof String sym) || !(e.getValue() instanceof Map<?, ?> w)) {
          continue;
        }
        if (!(w.get("class") instanceof String cs) || !(w.get("arity") instanceof Number an)) {
          continue;
        }
        Object direct = w.get("direct");
        Object directDesc = w.get("directDesc");
        if (!(direct instanceof String ds) || !(directDesc instanceof String dd)) {
          continue;
        }
        // Only the in-class static forwarder is a valid invokestatic
        // target: manifests without the $sdirect section (older emitters,
        // staticDirect-off compiles) keep the ImportBootstrap fallback.
        if (!ds.matches("b\\d+\\$sdirect") || !cs.startsWith("hs/")) {
          continue;
        }
        out.putIfAbsent(us + "\0" + ms + "\0" + sym,
            new Entry(cs, an.intValue(), ds, dd));
      }
    }
  }

  /**
   * Wave 22B item (4): inline tiny settled {@code ghc-internal}/{@code base}
   * {@code Int} wrappers. Reads {@code -Dghcjvm.codegen.inlineBaseIntWrappers}
   * (default {@code true}); {@code false} keeps the normal imported call.
   */
  static boolean inlineBaseIntWrappersEnabled() {
    return Boolean.parseBoolean(System.getProperty("ghcjvm.codegen.inlineBaseIntWrappers", "true"));
  }

  /**
   * Wave 22B Gate-2: the single module-singleton condy behind {@code b<N>$sdirect}
   * forwarders stays default-on. Reads {@code -Dghcjvm.codegen.staticDirect}
   * (default {@code true}); {@code false} drops the forwarders. Bulk
   * {@code cons[]} / {@code infos[]} / {@code statics[]} condy stays behind
   * {@link ghcjvm.rts.LinkerCondyBootstrap#isEnabled} (opt-in).
   */
  static boolean staticDirectEnabled() {
    return !"false".equals(System.getProperty("ghcjvm.codegen.staticDirect", "true"));
  }

  static final ClassDesc CD_QUEUE2_VOID_APPLY = ClassDesc.of("ghcjvm.rts.Queue2VoidApply");
  static final MethodTypeDesc MT_QUEUE2_VOID_APPLY =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_Object, CD_int);
  static final MethodTypeDesc MT_APPLY_FRAME_VOID = MethodTypeDesc.of(CD_INFO);
  static final MethodTypeDesc MT_CAF_PUT =
      MethodTypeDesc.of(CD_Object, CD_String, CD_Object);

  /**
   * A compile-time failure. With an owner, the top-level binding whose code
   * cannot be emitted: the compiler refuses that binding and emits the module
   * again (Goal 0022 finding F4). Without one, the module cannot be emitted.
   */
  static final class Failure extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;
    private final transient Ident owner;

    Failure(String message) {
      this(message, null);
    }

    Failure(String message, Ident owner) {
      super(message);
      this.owner = owner;
    }

    Ident owner() {
      return owner;
    }
  }

  private final Admission admission;
  /**
   * W17-HF2: reassigned once at the top of {@link #compile} to the
   * region-escape-rewritten document. Every pre-pass and every emitter then
   * sees the exact JSTG that will be emitted.
   */
  private Doc doc;
  private final Map<String, Verdict> verdicts;
  private final WorkerBridge.Sub workerSub;
  private final PlanBridge.Selected planSel;
  private final PlanCollectionBridge.Selected collectionSel;
  private final FrameBridge.Selected frameSel;
  private final Map<PlanBridge.Selected, Ident> usedCollection = new LinkedHashMap<>();
  private final Set<PlanBridge.Selected> replayedCollection = new LinkedHashSet<>();
  /** The substitution actually emitted (at most one per module). */
  private WorkerBridge.Sub usedSub;
  private PlanBridge.Selected usedPlan;
  private Ident usedWorker;
  /** The v1.11 frame pair actually emitted (at most one per module). */
  private PlanFrame111.FramePair usedFrame;
  private Ident usedFrameCaller;
  private String usedFrameJson;
  private int usedFrameEntryLabel = -1;
  private int usedFrameResumeLabel = -1;
  private Plan.ResolvedTarget usedFrameCallee;
  private boolean replayedFrameEntry;
  private boolean replayedFrameResume;
  final String className;
  private final ClassDesc thisClass;
  /** D-085: post-rewrite SrcLoc file-literal key set, retained from construction. */
  private final Set<String> srcLocFiles;
  /** D-087: partitioned CAF shards, computed once after block emission finishes. */
  private List<List<Map.Entry<String, Integer>>> cachedCafShards;

  // Tables the class and the manifest share, in index order.
  private final List<BlockSpec> blocks = new ArrayList<>();
  private final Map<String, Integer> entryLabel = new HashMap<>();
  /**
   * W14-3: same-module top-level {@code FUNCTION} closures by identity key,
   * collected in the entry-label pass for the shadow/{@code $pure} purity
   * fixpoint ({@link PureWorkerLowering#analyze}).
   */
  private final Map<String, Closure> topFns = new LinkedHashMap<>();
  /**
   * W14-3: every admitted top-level {@code Closure} RHS by identity key,
   * FUNCTION and THUNK/CAF alike. The {@code $pure} call-target census scans
   * this map (callers), restricted to {@link #topFns} keys (callees), so a
   * leaf referenced only from a CAF still counts as called.
   */
  private final Map<String, Closure> allRhs = new LinkedHashMap<>();
  /**
   * W14-3: purity verdicts by identity key. Empty until the entry-label pass
   * completes; consulted by the call-site chooser and {@code $pure} emission.
   */
  private Map<String, PureWorkerLowering.Verdict> pureVerdicts = Map.of();

  /**
   * Wave 22C (ISO-02a): same-module FUNCTION keys whose {@code $direct}
   * body contains no further tail calls (no tail-position {@code App}
   * anywhere in the body, including nested thunk/closure bodies, which
   * the emitter also compiles with a tail continuation). A bounded tail
   * link to one of these callees skips the {@code tryEnterBoundedTail}
   * grant entirely: the callee can nest at most one Java frame (its own
   * body never chains another tail link, and its non-tail nesting is
   * independently bounded by {@code tryEnterDirect} depth), so the
   * excursion bound holds without spending budget. Computed once per
   * compilation after the entry-label pass; substituted and
   * {@code $pureRec} bodies (emitted as workers, not the scanned JSTG)
   * are excluded fail-closed.
   */
  private Set<String> leafTailCallees = Set.of();
  /**
   * W14-3: same-module call targets (identity keys). {@code $pure} workers
   * are only emitted for called leaves, so uncalled entries stay
   * byte-identical.
   */
  private Set<String> pureCalled = Set.of();
  /**
   * W23: exported top-level binder keys. Exported functions are callable
   * cross-module (via {@code ImportBootstrap}), so on {@link
   * ImportDirectLowering#isImportBootstrapDoc} documents they count as
   * called for the {@code $unboxed} emission gate even with no same-module
   * caller. Hand-built documents (null version) keep the legacy
   * called-only gate (INV-TEST-001/003).
   */
  private Set<String> exportedTop = Set.of();
  /**
   * W16-5a: substitution-blocked closure keys (identity keys). A worker,
   * plan, frame, or collection sidecar owns these bodies, so no {@code
   * $pureRec} worker is emitted for or into them (mirrors the {@code
   * $direct} gate's order-independent first-pass check).
   */
  private Set<String> pureBlocked = Set.of();

  /**
   * W23: whether a multi-result worker is emitted for this binder: called
   * in-module, or exported on a {@link
   * ImportDirectLowering#isImportBootstrapDoc} document (cross-module
   * {@code ImportBootstrap} callers link its {@code $unboxed} sibling).
   */
  private boolean unboxedEmitted(String key) {
    if (pureCalled.contains(key)) {
      return true;
    }
    return exportedTop.contains(key) && ImportDirectLowering.isImportBootstrapDoc(doc);
  }

  /**
   * W15-2: per-site optimistic-evaluation outcomes for this emission
   * (site key to decision reason), for tests and reports. Only non-recursive
   * {@code let} thunks are classified; recursive groups record a single
   * lazy marker per bind.
   */
  private final Map<String, String> optimisticSites = new LinkedHashMap<>();

  /** Per-site optimistic-evaluation outcomes (site key to decision reason). */
  Map<String, String> optimisticSiteOutcomes() {
    return Map.copyOf(optimisticSites);
  }

  /**
   * Admitted worker-key to entry-block label map of this emission,
   * for the compiler-owned plan-target record. The map reflects the
   * final successful attempt only: each retry round constructs a new
   * {@code Codegen}, so refused rounds never leak through this view.
   */
  Map<String, Integer> targetLabels() {
    return Map.copyOf(entryLabel);
  }
  /** Top-level CAF/thunk binding key → entry block label. */
  private final Map<String, Integer> cafLabels = new LinkedHashMap<>();
  /**
   * Pre-resolved FFI downcall plans for this emission: {@code "symbol\0sig"} to
   * field index. Null until {@link #compile} fills it (via a collection probe
   * when the module mentions foreign calls, else empty).
   */
  private Map<String, Integer> ffiPlans;
  /**
   * Non-null only on a plan-collection probe: every eligible static FFI key met
   * during emission, in order. The probe emits the legacy path throughout.
   */
  private List<String> collectedPlanKeys;
  final LinkedHashMap<String, Import> imports = new LinkedHashMap<>();
  final LinkedHashMap<String, Integer> statics = new LinkedHashMap<>();
  final Map<String, String> staticKinds = new HashMap<>();
  /** Expression-level string literals: identity key to the document bytes. */
  final LinkedHashMap<String, byte[]> exprLiterals = new LinkedHashMap<>();
  final LinkedHashMap<String, Integer> cons = new LinkedHashMap<>();
  /**
   * Iso-05 part 2: wide shapes needing a module-private companion, keyed by
   * companion internal name to {@code [words, refs]}. Populated during
   * emission when {@code -Dghcjvm.codegen.wideConSubclasses=true}; companion
   * bytes are built at the end of {@link #compile} and exposed via {@link
   * #extraClasses}.
   */
  final LinkedHashMap<String, int[]> wideConCompanions = new LinkedHashMap<>();
  /** Companion class bytes built by the last {@link #compile}, if any. */
  final LinkedHashMap<String, byte[]> wideConBytes = new LinkedHashMap<>();

  /**
   * Wave 22B: true once {@link #compile} emitted the in-class static
   * {@code b<N>$sdirect} forwarders. Gated on {@link #staticDirectEnabled}
   * (default-on), independent of bulk linker condy. Every module
   * emits exactly one {@code .class} file, paired 1-to-1 with its
   * {@code .link.json}.
   */
  boolean sdirectEmitted = false;

  /**
   * Companion class bytes ({@code <internalName>.class} entries) emitted by
   * the last {@link #compile} for wide shapes. Empty unless {@code
   * -Dghcjvm.codegen.wideConSubclasses=true} met a wide constructor.
   */
  Map<String, byte[]> extraClasses() {
    LinkedHashMap<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : wideConBytes.entrySet()) {
      out.put(e.getKey() + ".class", e.getValue());
    }
    return out;
  }
  private final List<Failure> failures = new ArrayList<>();

  /**
   * Wave 10-4 PAP site tables, in first-use order (deterministic rebuilds).
   * Populated during block emission; final before shard helpers emit.
   */
  private final LinkedHashMap<String, Integer> papDescIndex = new LinkedHashMap<>();
  private final List<String> papDescNames = new ArrayList<>();
  private final LinkedHashMap<String, Integer> papRepIndex = new LinkedHashMap<>();
  private final List<byte[]> papRepLayouts = new ArrayList<>();

  /** The top-level binding whose code is being emitted: the owner of new blocks and of failures. */
  private Ident owner;

  /**
   * Wave 19 Track 4: cold slow-path helper ledger for this class. Minted
   * during lowering (see the {@code $direct}-gated delegation sites) and
   * emitted once after the {@code $direct} fixpoint.
   */
  private final HotMethodOutliner outliner = new HotMethodOutliner();

  /** The {@link CodegenCtx} this codegen offers family handlers (S2-3 adapter). */
  private final CodegenCtx ctx = new CtxAdapter();

  record Import(Ident id, int arity, List<Rep> argReps, List<Rep> resultReps, int index) {}

  /** A block: its descriptor fields and the code that fills its method. */
  static final class BlockSpec {
    final int label;
    final int kind;
    final String name;
    int wordArgs;
    int refArgs;
    /** Formal arity (RepArity, voids included, free vars excluded) for FUNCTION kinds (ADR 0018 §1). */
    int formalArity;
    int wordSlots;
    int refSlots;
    /**
     * Per-site proof for THUNK kinds (Goal 0024 THUNK/PAP seam): every
     * captured WORD lane is full machine-word width. Computed at the
     * allocation site from binder reps; default false.
     */
    boolean captureWordsFullWidth;
    /**
     * Wave 22C (ISO-03b): the block carries its label and Info (allocation
     * sites and the run-switch metadata need them) but no emitted {@code
     * b<label>} method body and no run-switch case: the RTS entry never
     * dispatches to it (selector thunks drive the shared target under a
     * frame instead). A dispatched bodyless label faults exactly like an
     * unknown label.
     */
    boolean bodyless;
    boolean bodyEmitted;
    boolean directEmitted;
    java.util.function.Consumer<CodeBuilder> body;
    /**
     * W11-1 scalar entry gate: an intra-module FUNCTION entry whose physical
     * lanes fit ({@code wordArgs <= 4 && refArgs <= 4}, voids excluded) and
     * which no substitution lane (worker/plan/frame/collection) replaces.
     * Fixed in the entry-label pass so callers ordered before the callee see
     * the same gate the emitter honors; order-independent by construction.
     */
    boolean directCapable;
    /** W11-1 scalar body of {@code b<label>$direct}; null unless emitted. */
    java.util.function.Consumer<CodeBuilder> directBody;
    /** Physical lanes of the {@code $direct} signature (words then refs). */
    int directWords;
    int directRefs;
    /**
     * W14-3: body of {@code b<label>$pure}, the fuel-free unboxed worker for
     * a pure-stack leaf whose signature fits the raw convention; null unless
     * emitted. The worker takes unboxed JVM arguments and returns a raw
     * {@code long} or {@code Object} with zero {@code f.w}/{@code f.r}
     * traffic and no explicit-stack touch.
     */
    java.util.function.Consumer<CodeBuilder> pureBody;
    /** Formal reps in order for the {@code $pure} signature. */
    List<Rep> pureParams;
    /** True when the {@code $pure} result is a word ({@code long}). */
    boolean pureWordResult;
    /**
     * W19-1: declared result rep of the {@code $pure} worker. The descriptor
     * maps it lane-aware ({@code DOUBLE} to {@code double}, {@code FLOAT} to
     * {@code float}); the call-site shim converts back to raw {@code long}
     * bits once at the boundary.
     */
    Rep pureResult;
    /**
     * W20-4: true when the {@code $pure} worker takes a trailing {@code
     * int[1]} abort cell (the leaf body holds a guarded division).
     */
    boolean pureNeedsAbort;
    /** Set once the {@code $pure} method is emitted. */
    boolean pureEmitted;
    /**
     * W16-5a: body of {@code b<label>$pureRec}, the depth-bounded unboxed
     * worker for an admitted recursive scalar SCC member; null unless
     * emitted. The worker takes unboxed JVM arguments plus {@code int
     * depth} and {@code int[2] abort}, performs no {@code f.w}/{@code f.r}
     * traffic, touches no explicit stack, and bails out through the abort
     * flag (depth/fuel/async/multi-capability/total-step gates) so the root
     * callsite can run the normal explicit-stack path.
     */
    java.util.function.Consumer<CodeBuilder> pureRecBody;
    /** Formal reps in order for the {@code $pureRec} signature. */
    List<Rep> pureRecParams;
    /** True when the {@code $pureRec} result is a word ({@code long}). */
    boolean pureRecWordResult;
    /** W19-1: declared result rep of the {@code $pureRec} worker (see {@code pureResult}). */
    Rep pureRecResult;
    /** Set once the {@code $pureRec} method is emitted. */
    boolean pureRecEmitted;
    /**
     * W23: body of {@code b<label>$unboxed}, the multi-result sibling for
     * an acyclic multi leaf; null unless emitted. Formal reps in order
     * for the carrier signature; the worker takes unboxed JVM arguments
     * plus a trailing {@code int[1]} cell when guarded and returns a
     * pure-{@code <init>} {@code UnboxedRet} carrier (or null on bounce)
     * with zero {@code f.w}/{@code f.r} traffic.
     */
    java.util.function.Consumer<CodeBuilder> pureUnboxedBody;
    /** Formal reps in order for the {@code $unboxed} signature. */
    List<Rep> pureUnboxedParams;
    /**
     * W23: declared non-void result lanes for the {@code $unboxed} carrier
     * (null unless emitted; exactly the verdict's multi lanes).
     */
    List<Rep> pureUnboxedLanes;
    /** W23: true when the {@code $unboxed} worker takes a trailing abort cell. */
    boolean pureUnboxedNeedsAbort;
    /** Set once the {@code $unboxed} method is emitted. */
    boolean pureUnboxedEmitted;
    /**
     * W23: true when this {@code $unboxed} sibling is {@code $direct}-backed
     * (a thin wrapper over {@code b<label>$direct}, not a pure worker).
     * The cold bounce stores through the shared {@code unboxedBounce}
     * helper so the hot path stays inlining-small.
     */
    boolean directUnboxedBody;
    /**
     * W23: declared non-void result lanes for a recursive multi member
     * (null unless emitted; the {@code $pureRec} method returns the
     * carrier instead of a raw lane). The formals reuse {@link
     * #pureRecParams}.
     */
    List<Rep> pureRecMultiLanes;
    /**
     * W13-4 2-lane {@code (Object owner, long offset)} {@code Addr#} entry:
     * true when this entry's formals are exactly 1-2 {@code Addr#} formals
     * plus at most one word formal (voids skipped), matching one of the four
     * {@code Code.runDirectAddr*} shapes. The unboxed worker is purely
     * additive ({@code b<N>$addr2} boxes its lanes and tail-calls
     * {@code b<N>$direct}); {@code b<N>}, {@code $direct} and the
     * {@code Info} entrypoints stay byte-identical for
     * {@code Pap}/boot-archive callers.
     */
    boolean addr2Capable;
    /** Number of {@code Addr#} formals in 2-lane order (1-2 when capable). */
    int addr2Addrs;
    /** Number of word formals after the addresses (0-1 when capable). */
    int addr2Words;
    /** The top-level binding this block belongs to. */
    final Ident owner;

    BlockSpec(int label, int kind, String name, Ident owner) {
      this.label = label;
      this.kind = kind;
      this.name = name;
      this.owner = owner;
    }
  }

  Codegen(Admission admission, Doc doc, Map<String, Verdict> verdicts) {
    this(admission, doc, verdicts, null, null);
  }

  Codegen(Admission admission, Doc doc, Map<String, Verdict> verdicts, WorkerBridge.Sub workerSub) {
    this(admission, doc, verdicts, workerSub, null);
  }

  Codegen(Admission admission, Doc doc, Map<String, Verdict> verdicts,
      WorkerBridge.Sub workerSub, PlanBridge.Selected planSel) {
    this(admission, doc, verdicts, workerSub, planSel, null);
  }

  Codegen(Admission admission, Doc doc, Map<String, Verdict> verdicts,
      WorkerBridge.Sub workerSub, PlanBridge.Selected planSel,
      PlanCollectionBridge.Selected collectionSel) {
    this(admission, doc, verdicts, workerSub, planSel, collectionSel, null);
  }

  Codegen(Admission admission, Doc doc, Map<String, Verdict> verdicts,
      WorkerBridge.Sub workerSub, PlanBridge.Selected planSel,
      PlanCollectionBridge.Selected collectionSel, FrameBridge.Selected frameSel) {
    // F1: shared SrcLoc file strings are never normalized in place. The
    // rewrite below replaces shared file positions with dedicated
    // synthetic bindings (originals untouched) and is a no-op when every
    // file string is already private to its SrcLoc position.
    SrcLocRewrite rewrite = rewriteSrcLoc(doc);
    Doc fixed = rewrite.doc();
    ImportDirectLowering.propagateDoc(doc, fixed);
    Admission adm = admission;
    Map<String, Verdict> vs = verdicts;
    if (fixed != doc) {
      adm = admission.withOverlay(Map.of(fixed.module(), fixed));
      vs = extendVerdictsForSrcLoc(adm, fixed, rewrite.rewritten(), verdicts);
    }
    this.workerSub = workerSub;
    this.planSel = planSel;
    this.collectionSel = collectionSel;
    this.frameSel = frameSel;
    // Wave 26B: outline cold/heavy switch arms of mega-cases into fresh
    // module-local functions (compact dispatch, one method per arm). Runs
    // before entry labels/purity/emission so every pass sees the lifted
    // document; the overlay and verdicts extend to cover the added binds.
    ColdArmOutlining.Result outlined =
        ColdArmOutlining.rewrite(fixed, adm, this::substituted);
    Doc fixed2 = outlined.doc();
    ImportDirectLowering.propagateDoc(fixed, fixed2);
    if (fixed2 != fixed && !outlined.added().isEmpty()) {
      adm = adm.withOverlay(Map.of(fixed2.module(), fixed2));
      vs = ColdArmOutlining.extendVerdicts(adm, fixed2, outlined.added(), vs);
    }
    this.admission = adm;
    this.doc = fixed2;
    this.verdicts = vs;
    this.className = classNameOf(doc.unit(), doc.module());
    this.thisClass = ClassDesc.ofInternalName(className);
    // D-085: retain the normalized file-literal key set from the fixed
    // document so manifest() does not rebuild SrcLocUses from scratch.
    this.srcLocFiles = computeSrcLocFileLiterals(fixed);
  }

  private static Set<String> computeSrcLocFileLiterals(Doc doc) {
    SrcLocUses uses = SrcLocUses.of(doc);
    Set<String> out = new HashSet<>();
    for (String key : uses.stringsByKey.keySet()) {
      if (uses.needsNormalization(key) && uses.exclusivePrivateFileUse(key)) {
        out.add(key);
      }
    }
    return Set.copyOf(out);
  }

  static String classNameOf(String unit, String module) {
    // Units such as pkg-core-0.1.0.0 are illegal as class-path segments;
    // encode them (Goal 0026 packaging) so every unit stays loadable.
    return ghcjvm.rts.UnitPaths.modulePrefix(unit, module);
  }

  // =================================================================== model

  /** Where a local lives: a long slot (word lane) or an Object slot. */
  record Local(int slot, boolean ref) {}

  sealed interface Cont permits Tail, Scrut, ToBlock {}

  record Tail() implements Cont {}

  record Scrut(CaseE caseE, Cont outer) implements Cont {}

  /**
   * Single-cell schedule for otherwise-tail chaining (STRUCT spine fix).
   * The {@link #otherwise} driver loop owns one cell per iteration: a level
   * whose bindAndDispatch arm ends in an otherwise-tail stashes the next
   * default here ({@code advanced=true}) instead of recursing, and the
   * driver advances to it with flat Java stack. Levels that complete
   * inline (multi/poly arms, ENTER path, terminal tails) leave {@code
   * advanced} false and the driver stops. At most one stash happens per
   * iteration (a prim/alg arm stashes exactly once); nested otherwise
   * chains inside alternative right-hand sides drive their own cells, so
   * no cell is ever shared or clobbered. A {@code null} slot selects the
   * legacy recursive path (used by every overload default).
   */
  private static final class ChainSlot {
    Alt next;
    Cont outer;
    boolean advanced;
  }

  /** Deliver values to join block {@code label}, followed by {@code free}. */
  record ToBlock(int label, List<Ident> free, List<Rep> valueReps) implements Cont {}

  /**
   * A join point in scope: its block, arguments and free variables. A jump to
   * a join of a recursive group is a backedge.
   *
   * <p>W12-4: {@code state} is the member index inside a multi-join
   * state-machine block (see {@code tryMultiJoin}), or {@code -1} when the
   * join owns its block (the single-join and non-recursive shapes). Members
   * of one machine share {@code label}; the state selects the member, so
   * scoped maps keep working unchanged: outside jumps transfer with the
   * state word prepended, in-machine jumps move arguments into the shared
   * slots, set the state local, and {@code goto} the dispatch head.
   */
  record Join(int label, List<Binder> args, List<Ident> free, boolean rec, int state) {
    /**
     * W12-4: ordinary (non-machine) joins carry no member index. Kept so
     * existing {@code Join} construction sites keep compiling unchanged.
     */
    Join(int label, List<Binder> args, List<Ident> free, boolean rec) {
      this(label, args, free, rec, -1);
    }
  }

  /**
   * Wave 9-3: a join point lowered inline in the current method. Jumps to it
   * evaluate their arguments, parallel-move them into the parameter slots,
   * and {@code goto} the region label in the same method: no block method, no
   * Haskell-stack frame. Labels and slots are valid only in the method that
   * committed the region; child block methods start with an empty map.
   */
  record InlineJoin(Label label, List<Binder> args, List<Local> slots) {}

  /**
   * A local known function in scope (Goal 0005 freeze §7.6): its block, its
   * arguments, and its lifted free variables, passed after the arguments. A
   * tail call within a recursive group is a backedge.
   */
  record LocalFn(int label, List<Binder> args, List<Ident> lifted, boolean rec) {}

  /**
   * W17-3: emission context of one {@code scc$<id>} supermethod. The union
   * word/ref slots are shared positionally across members (a member's k-th
   * word formal rides {@code wordSlots[k]}); {@code state} selects the
   * member and {@code head} is the dispatch loop top.
   */
  record SccCtx(
      SccSupermethodLowering.Plan plan,
      List<Local> wordSlots,
      List<Local> refSlots,
      Local state,
      Label head) {}

  /**
   * Wave 10-4 plus-delta scalarization: {@code var = plusAddr#(base, delta)}
   * pending fusion. Uses of {@code var} in designated Addr positions of
   * fused primops compile to {@code base.<op>Plus(delta, ...)} with no
   * transient {@code Addr}; any value use refuses fusion so the caller
   * materializes the object. Entries live only in the committing
   * method's map (child block methods start empty, like {@link InlineJoin}).
   */
  record PlusBinding(String baseKey, Arg deltaArg) {}

  /**
   * W20-5 lane-carried {@code Addr#}: a value tracked as the unboxed
   * {@code (Object owner, long offset)} lane pair instead of a boxed
   * {@code Addr}. The owner lane never changes through {@code plusAddr#}
   * chains (plus keeps the owner); the offset lane advances by wrapping
   * adds at each plus site. Loop-carried lane parameters are unboxed once
   * at method entry and forwarded lane-wise across self-tail-call
   * backedges, so pointer-walking loops allocate zero {@code Addr}
   * transients. Any use that needs a genuine object materializes one on
   * demand ({@link #materializeLane}), so carrying is always sound; the
   * lane analysis merely decides where it is profitable.
   */
  record LaneBinding(Local owner, Local off) {}

  /** A plus-bound use resolved to a root base local plus a combined-delta slot. */
  private record PlusResolved(Local base, int deltaSlot) {}

  /**
   * Wave 10-4 fused primops: name to the designated Addr operand positions
   * (0-based in the primop's argument list). Reads, writes, index ops,
   * comparisons, and minus fuse when at most one designated operand names a
   * plus-bound local (the walk refuses wider shapes, so emission never
   * bails back to the transient).
   */
  private static final Map<String, int[]> SCALAR_PLUS_ADDR = Map.ofEntries(
      Map.entry("readInt8OffAddr#", new int[] {0}),
      Map.entry("readWord8OffAddr#", new int[] {0}),
      Map.entry("readCharOffAddr#", new int[] {0}),
      Map.entry("readWord8OffAddrAsChar#", new int[] {0}),
      Map.entry("indexInt8OffAddr#", new int[] {0}),
      Map.entry("indexWord8OffAddr#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsChar#", new int[] {0}),
      Map.entry("writeInt8OffAddr#", new int[] {0}),
      Map.entry("writeWord8OffAddr#", new int[] {0}),
      Map.entry("writeCharOffAddr#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsChar#", new int[] {0}),
      Map.entry("readInt16OffAddr#", new int[] {0}),
      Map.entry("readWord16OffAddr#", new int[] {0}),
      Map.entry("indexInt16OffAddr#", new int[] {0}),
      Map.entry("indexWord16OffAddr#", new int[] {0}),
      Map.entry("writeInt16OffAddr#", new int[] {0}),
      Map.entry("writeWord16OffAddr#", new int[] {0}),
      Map.entry("readWord8OffAddrAsInt16#", new int[] {0}),
      Map.entry("readWord8OffAddrAsWord16#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsInt16#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsWord16#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsInt16#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsWord16#", new int[] {0}),
      Map.entry("readInt32OffAddr#", new int[] {0}),
      Map.entry("readWord32OffAddr#", new int[] {0}),
      Map.entry("indexInt32OffAddr#", new int[] {0}),
      Map.entry("indexWord32OffAddr#", new int[] {0}),
      Map.entry("writeInt32OffAddr#", new int[] {0}),
      Map.entry("writeWord32OffAddr#", new int[] {0}),
      Map.entry("readWord8OffAddrAsWideChar#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsWideChar#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsWideChar#", new int[] {0}),
      Map.entry("readWord8OffAddrAsInt32#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsInt32#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsInt32#", new int[] {0}),
      Map.entry("readWord8OffAddrAsWord32#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsWord32#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsWord32#", new int[] {0}),
      Map.entry("readWord8OffAddrAsFloat#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsFloat#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsFloat#", new int[] {0}),
      Map.entry("readWideCharOffAddr#", new int[] {0}),
      Map.entry("indexWideCharOffAddr#", new int[] {0}),
      Map.entry("writeWideCharOffAddr#", new int[] {0}),
      Map.entry("writeIntOffAddr#", new int[] {0}),
      Map.entry("readFloatOffAddr#", new int[] {0}),
      Map.entry("writeFloatOffAddr#", new int[] {0}),
      Map.entry("indexFloatOffAddr#", new int[] {0}),
      Map.entry("readIntOffAddr#", new int[] {0}),
      Map.entry("indexIntOffAddr#", new int[] {0}),
      Map.entry("readWordOffAddr#", new int[] {0}),
      Map.entry("indexWordOffAddr#", new int[] {0}),
      Map.entry("writeWordOffAddr#", new int[] {0}),
      Map.entry("readInt64OffAddr#", new int[] {0}),
      Map.entry("indexInt64OffAddr#", new int[] {0}),
      Map.entry("writeInt64OffAddr#", new int[] {0}),
      Map.entry("readWord64OffAddr#", new int[] {0}),
      Map.entry("indexWord64OffAddr#", new int[] {0}),
      Map.entry("writeWord64OffAddr#", new int[] {0}),
      Map.entry("readDoubleOffAddr#", new int[] {0}),
      Map.entry("indexDoubleOffAddr#", new int[] {0}),
      Map.entry("writeDoubleOffAddr#", new int[] {0}),
      Map.entry("readWord8OffAddrAsInt#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsInt#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsInt#", new int[] {0}),
      Map.entry("readWord8OffAddrAsWord#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsWord#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsWord#", new int[] {0}),
      Map.entry("readWord8OffAddrAsInt64#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsInt64#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsInt64#", new int[] {0}),
      Map.entry("readWord8OffAddrAsWord64#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsWord64#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsWord64#", new int[] {0}),
      Map.entry("readWord8OffAddrAsDouble#", new int[] {0}),
      Map.entry("indexWord8OffAddrAsDouble#", new int[] {0}),
      Map.entry("writeWord8OffAddrAsDouble#", new int[] {0}),
      Map.entry("eqAddr#", new int[] {0, 1}),
      Map.entry("neAddr#", new int[] {0, 1}),
      Map.entry("ltAddr#", new int[] {0, 1}),
      Map.entry("leAddr#", new int[] {0, 1}),
      Map.entry("gtAddr#", new int[] {0, 1}),
      Map.entry("geAddr#", new int[] {0, 1}),
      Map.entry("minusAddr#", new int[] {0, 1}));

  private static final Set<String> BLOCK_PRIMOPS =
      Set.of(
          "dataToTag#",
          "dataToTagSmall#",
          "dataToTagLarge#",
          "catch#",
          "maskAsyncExceptions#",
          "maskUninterruptible#",
          "unmaskAsyncExceptions#",
          "atomically#",
          "seq#",
          "keepAlive#",
          "prompt#",
          "control0#",
          "finalizeWeak#",
          "cloneStack#");

  private static boolean isInlineOp(OpE op) {
    String kind = op.op().k();
    if ("constructor".equals(kind)) {
      return true;
    }
    return "primop".equals(kind) && !BLOCK_PRIMOPS.contains(op.op().name());
  }

  /**
   * Wave 9-3 region support: the strict scrutinee-primop allowlist for
   * {@link Wave9Region#trivialScrutinee}. A scrutinee evaluates in a
   * non-tail continuation, where several primop handlers push a
   * {@code RETURN_POINT} block (suspending, catching, forking, STM, and
   * foreign primops among them). The Tail-position {@link #BLOCK_PRIMOPS}
   * denylist is therefore unsound here: only primops that provably never
   * allocate a resume block in scrutinee position pass — constructor
   * pseudo-ops, unhandled primops with a registered spec (plain-emitter
   * lowering), and handlers from the ten pure straight-line families below
   * (verified to never call {@code pushReturnFrameIfNeeded} or
   * {@code newBlock}).
   */
  private static final Set<String> INLINE_SCRUT_HANDLER_PRIMOPS = new HashSet<>();
  private static final Object INLINE_SCRUT_LOCK = new Object();
  private static volatile boolean inlineScrutReady;

  private static void ensureInlineScrutHandlers() {
    if (!inlineScrutReady) {
      synchronized (INLINE_SCRUT_LOCK) {
        if (!inlineScrutReady) {
          List<PrimopFamilySpi> fams = List.of(new IntFamily(), new WordFamily(),
              new SizedFamily(), new FloatFamily(), new DoubleFamily(), new CharFamily(),
              new ByteArrayFamily(), new ArrayFamily(), new MutVarFamily(),
              new TagToEnumFamily());
          for (PrimopFamilySpi fam : fams) {
            INLINE_SCRUT_HANDLER_PRIMOPS.addAll(fam.handlers().keySet());
          }
          inlineScrutReady = true;
        }
      }
    }
  }

  static boolean inlineOpForRegion(OpE op) {
    String kind = op.op().k();
    if ("constructor".equals(kind)) {
      return true;
    }
    if (!"primop".equals(kind) || Primops.specOrNull(op.op().name()) == null) {
      return false;
    }
    String name = op.op().name();
    if (!handlers().containsKey(name)) {
      return true;
    }
    ensureInlineScrutHandlers();
    return INLINE_SCRUT_HANDLER_PRIMOPS.contains(name);
  }

  /**
   * Whether a nullary application names a method-local join or known
   * function. Such calls outline in scrutinee (non-tail) position — a
   * {@code LocalFn} call pushes a return block, and a join transfer abandons
   * the current method — so no mentioning case may carry one as its
   * scrutinee. Plain locals, top-level functions, and PAP values lower
   * block-free and stay allowed.
   */
  private static boolean namesLocalOrJoinCall(App app, Method m) {
    String key = app.fun().key();
    return m.fns.containsKey(key) || m.joins.containsKey(key)
        || m.known.contains(app.fun());
  }

  /**
   * The scrutinee-position form of {@link #namesLocalOrJoinCall}: unwraps
   * ticks, then refuses a nullary application of a local join or known
   * function.
   */
  private static boolean scrutineeNamesLocalOrJoin(Expr scrut, Method m) {
    Expr e = scrut;
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e instanceof App a && a.args().isEmpty() && namesLocalOrJoinCall(a, m);
  }

  /**
   * Wave 9-3 region support: shared no-enter predicate for
   * {@link Wave9Region}.
   */
  static boolean noEnterCaseForRegion(CaseE c) {
    return isNoEnterCase(c);
  }

  /**
   * True when inlining {@code c}'s alternatives will not duplicate closure or
   * continuation blocks ({@code LetE} closures, non-tail calls, or
   * {@code materialize} joins) across the inline fast path and {@code enterThenCase}.
   */
  private static boolean allocatesNoBlocks(CaseE c, int depth, Method m) {
    if (depth <= 0 || c.alts().size() > 6) {
      return false;
    }
    for (Alt a : c.alts()) {
      if (!allocatesNoBlocksExpr(a.rhs(), depth - 1, m)) {
        return false;
      }
    }
    return true;
  }

  private static boolean allocatesNoBlocksExpr(Expr e, int depth, Method m) {
    if (depth <= 0) {
      return false;
    }
    return switch (e) {
      case App ignored -> true;
      case LitE ignored -> true;
      case ConE ignored -> true;
      case OpE op -> isInlineOp(op);
      case TickE t -> allocatesNoBlocksExpr(t.body(), depth - 1, m);
      case LetE l -> {
        if (l.noEscape()) {
          // Wave 9-3: a bounded intra-method local join lowers inline (no
          // block method in either copy), so it allocates no blocks exactly
          // when its shape, jump positions, and both copies do. The static
          // predicate is intentionally optimistic about the method-local
          // state: when the region later refuses to commit, both copies
          // outline the join exactly as before, which stays correct and
          // bounded.
          yield inlineRegionNoBlocks(l, depth, m);
        }
        for (Bind b : l.binds()) {
          if (!(b.rhs() instanceof ConRhs)) {
            yield false;
          }
        }
        yield allocatesNoBlocksExpr(l.body(), depth - 1, m);
      }
      case CaseE inner -> {
        boolean scrutInline = switch (inner.scrut()) {
          // P1: a nullary call of a local known function or join outlines
          // in this (non-tail) position, so it is not an inline scrutinee.
          case App a -> a.args().isEmpty() && !namesLocalOrJoinCall(a, m);
          case OpE op -> inlineOpForRegion(op);
          case LitE ignored -> true;
          case ConE ignored -> true;
          default -> false;
        };
        yield scrutInline && allocatesNoBlocks(inner, depth, m);
      }
    };
  }

  /**
   * Wave 9-3: whether a no-escape join group allocates no blocks because it
   * lowers inline in the current method. The structural plan must hold
   * purely statically, every mentioning case's scrutinee must be
   * method-local-block-free, and both the join right-hand side and the body
   * must themselves allocate no blocks. The local-slot estimator needs no
   * change for the inline shape: it already charges the outlined cost (free
   * variables plus arguments plus both copies), which upper-bounds the
   * inline cost (parameter slots plus both copies), so the {@code smallFrame}
   * budget stays sound.
   */
  private static boolean inlineRegionNoBlocks(LetE l, int depth, Method m) {
    if (depth <= 1) {
      return false;
    }
    Wave9Region.RegionPlan plan = Wave9Region.analyze(l);
    if (plan == null) {
      return false;
    }
    Wave9Region.JumpCheck jumps = Wave9Region.checkJumps(plan);
    if (!jumps.ok() || jumps.jumps() == 0) {
      return false;
    }
    for (CaseE c : Wave9Region.mentioningCases(plan)) {
      if (scrutineeNamesLocalOrJoin(c.scrut(), m)) {
        return false;
      }
    }
    return allocatesNoBlocksExpr(plan.closure().body(), depth - 1, m)
        && allocatesNoBlocksExpr(l.body(), depth - 1, m);
  }

  /**
   * W4-1 whole-method frame budget: a block method (caller entry, callee
   * entry, or return block) fits the direct-call fast path when its
   * prologue plus its entire body across all branches needs at most this
   * many JVM local-variable slots. At {@code MAX_DIRECT_DEPTH = 24},
   * {@code 24 * 192 * 8 = 36 KiB} fits comfortably inside {@code -Xss256k}
   * while admitting multi-call functions like {@code tak} (~118 charged
   * slots across its full case tree) and rejecting wide sibling branches.
   */
  private static final int DIRECT_CALL_MAX_LOCALS = 192;

  /**
   * W8-3: per-method budget for proven-WHNF skips. Each skip emits one
   * dispatch inline (never duplicated), so eight skips add only a few
   * kilobytes of dispatch headers to one method; anything further takes
   * the ordinary {@code enterThenCase} path. Keeps pathological nested
   * cases under the 64 KiB per-method limit ({@code ClassLimits} stays
   * fail-closed behind this).
   */
  private static final int MAX_PROVEN_SKIPS = 8;
  /**
   * W8-3 P2: proven-WHNF inline dispatch additionally gates on dispatch
   * shape. A 7-arm outer case of seven 1,000-arm inner cases used only 8
   * skip-counts yet merged ~7,000 alternatives (~154 KiB) into one method.
   * The count gate alone cannot see alternative fan-out, so the inline path
   * also requires a conservative size check: at most this many alternatives
   * in the inlined case, a bounded per-case node budget, and a cumulative
   * per-method node budget (see {@link Method#inlinedWhnfNodes}). Normal
   * loops/wrappers (1-2 alternatives, tiny bodies) always pass; huge
   * multi-hundred-arm switches fall back to {@code enterThenCase} return
   * blocks so every method stays far under 64 KiB.
   */
  private static final int MAX_PROVEN_ALTS = 16;
  /** Per-case transitive node budget for one proven-WHNF inline dispatch. */
  private static final int MAX_PROVEN_CASE_NODES = 120;
  /** Cumulative transitive node budget for proven-WHNF dispatches in one method. */
  private static final int MAX_PROVEN_METHOD_NODES = 400;
  /**
   * W21-1: transitive node budget for one depth-1 resume inline inside an
   * {@code enterThenCase} return block. Comfortably below the Wave 3
   * C2/method-size pins (per-method instruction cap 8000, cumulative 400
   * proven nodes): a resume that fits 64 nodes keeps every method small
   * while admitting one nested parser/lattice case inline.
   */
  private static final int MAX_RESUME_INLINE_NODES = 64;

  /**
   * W8-3: carry proven-WHNF status across a block boundary. The target
   * method binds fresh locals for the same Haskell values (spilled and
   * restored locals, join/function free variables), so a value proven
   * WHNF in {@code from} stays proven in {@code to}. Only exact recorded
   * slots propagate; formals and fresh results are never marked here.
   *
   * <p>P1: deferred {@code spec.body} lambdas MUST NOT call this overload:
   * it reads the mutable {@code from.knownWhnf} lazily when the block body
   * later runs, after the enclosing method may have marked further slots
   * (notably a recursive {@code letrec} knot-tying {@code Con} that
   * overwrites its outer slot only AFTER sibling thunk/{@code Pap} envs
   * captured the pre-knot {@code Thunk} holder). Every deferred site
   * snapshots {@code Set.copyOf(from.knownWhnf)} eagerly at emission and
   * calls {@link #propagateWhnf(Set, Method, Map, Iterable)} instead.
   */
  private static void propagateWhnf(Method from, Method to, Map<String, Local> outerLocals,
      Iterable<Ident> ids) {
    propagateWhnf(Set.copyOf(from.knownWhnf), to, outerLocals, ids);
  }

  /**
   * P1: snapshot overload for deferred block bodies. {@code whnfAtCapture}
   * is an immutable copy taken eagerly at the exact emission point where the
   * block's inputs/saves/captures are read from the enclosing method's
   * slots. Membership is tested against the snapshot, never against a
   * mutable set that later knot-tying or later lets may extend.
   */
  private static void propagateWhnf(Set<Local> whnfAtCapture, Method to,
      Map<String, Local> outerLocals, Iterable<Ident> ids) {
    for (Ident v : ids) {
      Local outer = outerLocals.get(v.key());
      Local inner = to.locals.get(v.key());
      if (outer != null && inner != null && whnfAtCapture.contains(outer)) {
        to.knownWhnf.add(inner);
      }
    }
  }

  /**
   * Shared {@code noEnter} predicate for {@link #bindAndDispatch} and {@link
   * #isSeparatelyGatedAlgCase} so the two sites can never drift.
   * Unlifted/addr/vec BINDERS are ref-lane but never thunks: entering them
   * faults (ENTER of non-closure). An explicit LIFTED/BOXED binder stays
   * authoritative (enter preserved); only a void/empty binder falls back
   * to the scrutinee op's own result rep (primop results are strict
   * values needing no forcing). Inconsistent lifted-binder/unlifted-op
   * metadata keeps today's enter (faults loud); Admission does not yet
   * cross-check binder-vs-result consistency. Regression: Luna arrayview
   * cloneArray# (pure, single UNLIFTED result) under GHC PolyAlt.
   * F-VEC-REF-001: vector values are strict refs, never entered. VEC reps
   * are not interned, so compare by kind, not reference.
   */
  private static boolean isNoEnterCase(CaseE c) {
    List<Rep> breps = c.binder().reps();
    if (breps.size() == 1 && (breps.get(0) == Rep.UNLIFTED || breps.get(0) == Rep.ADDR
        || breps.get(0).kind() == Rep.Kind.VEC)) {
      return true;
    }
    if (isVoidFormal(c.binder()) && c.scrut() instanceof OpE op
        && op.resultReps().size() == 1
        && (op.resultReps().get(0) == Rep.UNLIFTED || op.resultReps().get(0) == Rep.ADDR
            || op.resultReps().get(0).kind() == Rep.Kind.VEC)) {
      return true;
    }
    return false;
  }

  /**
   * Whether a nested case qualifies for header-only counting in {@link
   * #provenCaseNodes}: {@code true} ONLY for an {@code alg} case (never
   * {@code poly}, {@code prim}, or {@code multi} — {@code poly} only ever
   * has 1 {@code DEFAULT} arm, so counting {@code poly} transitively
   * through its {@code DEFAULT} body has zero downside on normal code and
   * catches every UNLIFTED/ADDR/VEC/void/word {@code poly} wrapper) with a
   * non-{@code noEnter} single LIFTED/BOXED binder and at least one
   * {@code data} alternative. Such a case re-enters the {@code
   * allowProvenSkip}/{@code enterThenCase} gate at {@link #bindAndDispatch}
   * when it emits, so the outer decision counts only its header fan-out.
   */
  private static boolean isSeparatelyGatedAlgCase(CaseE c) {
    if (!c.altType().t().equals("alg")) {
      return false;
    }
    if (isNoEnterCase(c)) {
      return false;
    }
    List<Rep> breps = c.binder().reps();
    if (!(breps.size() == 1 && (breps.get(0) == Rep.LIFTED || breps.get(0) == Rep.BOXED))) {
      return false;
    }
    for (Alt a : c.alts()) {
      if (a.c().equals("data")) {
        return true;
      }
    }
    return false;
  }

  /**
   * P2: transitive cost of one proven-WHNF candidate dispatch. Counts every
   * expression node that would remain inline in this method if the skip is
   * taken: the case header, every alternative's binders, the scrutinee, and
   * every right-hand side — including nested primitive switches, which
   * always emit inline with no skip charge of their own (a 7-arm outer case
   * of 1-arm middle cases over 1,000-arm primitive switches consumed all 8
   * skips yet merged ~400 KiB into one method). Let right-hand sides and
   * closure bodies are walked too: they are counted even though closures
   * outline, so the walk can never under-count what an emitter keeps
   * inline. Nested {@code alg} cases satisfying {@link
   * #isSeparatelyGatedAlgCase} contribute only their
   * own header plus alternative/binder counts and their scrutinee (whose
   * value computation always emits inline here): a nested dispatch that
   * inlines does so through its OWN {@link #allowProvenSkip} gate (own skip
   * charge, own transitive vetting, cumulative method budget) or splits via
   * {@code enterThenCase}/W3-1, so the outer decision sees its fan-out
   * without double-charging its separately gated body. Every other nested
   * case — including every {@code poly} wrapper, which bypasses the gate
   * entirely when {@link #isNoEnterCase} holds and emits its
   * {@code DEFAULT} body inline with zero skip/node charge — is counted
   * transitively through its right-hand sides. Every passing skip's
   * real inline subtree is therefore bounded by the per-case budget, and at
   * most {@link #MAX_PROVEN_SKIPS} skips share one method. Returns {@code
   * budget + 1} as soon as the accumulated nodes exceed {@code budget} or
   * the walk exceeds 32 levels (fail-closed, no overflow: children charge
   * the remaining budget, so the sentinel propagates unchanged).
   */
  private static int provenCaseNodes(Expr e, int budget, int depth) {
    if (depth > 32) {
      return budget + 1;
    }
    int n = 1;
    if (n > budget) {
      return budget + 1;
    }
    switch (e) {
      case LitE ignored -> {}
      case App a -> {
        n += a.args().size();
        if (n > budget) {
          return budget + 1;
        }
      }
      case ConE c -> {
        n += c.args().size();
        if (n > budget) {
          return budget + 1;
        }
      }
      case OpE op -> {
        n += op.args().size();
        if (n > budget) {
          return budget + 1;
        }
      }
      case TickE t -> {
        n += provenCaseNodes(t.body(), budget - n, depth + 1);
        if (n > budget) {
          return budget + 1;
        }
      }
      case LetE l -> {
        n += l.binds().size();
        if (n > budget) {
          return budget + 1;
        }
        for (Bind b : l.binds()) {
          switch (b.rhs()) {
            case ConRhs con -> n += 1 + con.args().size();
            case Closure cl -> {
              n += 1 + cl.free().size() + cl.args().size();
              if (n > budget) {
                return budget + 1;
              }
              n += provenCaseNodes(cl.body(), budget - n, depth + 1);
            }
          }
          if (n > budget) {
            return budget + 1;
          }
        }
        n += provenCaseNodes(l.body(), budget - n, depth + 1);
        if (n > budget) {
          return budget + 1;
        }
      }
      case CaseE c -> {
        n += provenCaseNodes(c.scrut(), budget - n, depth + 1);
        if (n > budget) {
          return budget + 1;
        }
        for (Alt a : c.alts()) {
          n += 1 + a.binders().size();
          if (n > budget) {
            return budget + 1;
          }
          if (a.rhs() instanceof CaseE nested && isSeparatelyGatedAlgCase(nested)) {
            // Separately gated nested alg dispatch (see above): header
            // fan-out plus the always-inline scrutinee, never the gated
            // body. Every other nested case (including every poly wrapper)
            // is counted transitively below.
            n += 1 + nested.alts().size();
            if (n > budget) {
              return budget + 1;
            }
            for (Alt na : nested.alts()) {
              n += na.binders().size();
              if (n > budget) {
                return budget + 1;
              }
            }
            n += provenCaseNodes(nested.scrut(), budget - n, depth + 1);
          } else {
            n += provenCaseNodes(a.rhs(), budget - n, depth + 1);
          }
          if (n > budget) {
            return budget + 1;
          }
        }
      }
    }
    return n;
  }

  /**
   * P2: whether a statically proven scrutinee may dispatch inline in this
   * method. Requires the skip-count budget AND the shape budgets: at most
   * {@link #MAX_PROVEN_ALTS} alternatives, a per-case transitive cost within
   * {@link #MAX_PROVEN_CASE_NODES}, and a cumulative per-method cost within
   * {@link #MAX_PROVEN_METHOD_NODES}. On success the caller charges
   * {@code m.provenSkips} and {@code m.inlinedWhnfNodes}; on failure the
   * caller falls back to {@code enterThenCase} (or the W3-1 inline path).
   */
  private static boolean allowProvenSkip(CaseE c, Method m, int[] costOut) {
    if (m.provenSkips >= MAX_PROVEN_SKIPS) {
      return false;
    }
    if (c.alts().size() > MAX_PROVEN_ALTS) {
      return false;
    }
    int cost = provenCaseNodes(c, MAX_PROVEN_CASE_NODES, 0);
    if (cost > MAX_PROVEN_CASE_NODES) {
      return false;
    }
    if (m.inlinedWhnfNodes + cost > MAX_PROVEN_METHOD_NODES) {
      return false;
    }
    costOut[0] = cost;
    return true;
  }

  /**
   * Strict upper bound on the JVM local-variable slots {@link Codegen}
   * allocates while emitting {@code e} into one block method, charged
   * against {@code budget}. Returns the remaining budget, or {@code -1}
   * immediately as soon as the budget goes negative. Conservative by
   * construction: every binder costs two slots, every primop result plus
   * scratch costs {@code 2 * max(1, results) + 4}, every case level costs
   * its binder plus {@code 4}, and alternative right-hand sides accumulate
   * across siblings because emission allocates fresh slots per {@code Alt}
   * ({@code m.next} never rewinds).
   */
  private static int exprSlotUpperBound(Expr e, int budget) {
    if (budget < 0) {
      return -1;
    }
    if (e instanceof LitE) {
      budget -= 2;
      return budget < 0 ? -1 : budget;
    }
    if (e instanceof App a) {
      budget -= 2 * a.args().size() + 4;
      return budget < 0 ? -1 : budget;
    }
    if (e instanceof ConE c) {
      budget -= 2 * c.args().size() + 2;
      return budget < 0 ? -1 : budget;
    }
    if (e instanceof OpE op) {
      int results = op.resultReps() == null ? 0 : op.resultReps().size();
      int args = op.args() == null ? 0 : op.args().size();
      budget -= 2 * args + 2 * Math.max(1, results) + 4;
      return budget < 0 ? -1 : budget;
    }
    if (e instanceof TickE t) {
      return exprSlotUpperBound(t.body(), budget);
    }
    if (e instanceof LetE l) {
      budget -= 4 * l.binds().size();
      if (budget < 0) {
        return -1;
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof ConRhs con) {
          budget -= 2 * con.args().size() + 2;
          if (budget < 0) {
            return -1;
          }
        } else if (b.rhs() instanceof Closure cl) {
          budget -= 2 * cl.free().size() + 2 * cl.args().size();
          if (budget < 0) {
            return -1;
          }
          if (l.noEscape()) {
            budget = exprSlotUpperBound(cl.body(), budget);
            if (budget < 0) {
              return -1;
            }
          }
        }
      }
      return exprSlotUpperBound(l.body(), budget);
    }
    if (e instanceof CaseE c) {
      budget = exprSlotUpperBound(c.scrut(), budget);
      if (budget < 0) {
        return -1;
      }
      return caseSlotUpperBound(c.binder().reps().size(), c.alts(), budget);
    }
    throw new IllegalArgumentException("unknown Expr " + e);
  }

  /**
   * Strict upper bound on the JVM local-variable slots allocated while
   * emitting the return-block resume for continuation {@code k}, charged
   * against {@code budget}. Returns the remaining budget, or {@code -1}
   * immediately as soon as the budget goes negative. A {@code Tail} or a
   * materialized {@code ToBlock} allocates nothing in the return method
   * (the join body runs in its own method; the return block only
   * transfers); a {@code Scrut} dispatches its case inline exactly like
   * {@link #exprSlotUpperBound} for {@code CaseE}, then continues outward.
   */
  private static int contSlotUpperBound(Cont k, int budget) {
    if (budget < 0) {
      return -1;
    }
    if (k instanceof Tail || k instanceof ToBlock) {
      return budget;
    }
    if (k instanceof Scrut s) {
      CaseE c = s.caseE();
      budget = caseSlotUpperBound(c.binder().reps().size(), c.alts(), budget);
      if (budget < 0) {
        return -1;
      }
      return contSlotUpperBound(s.outer(), budget);
    }
    throw new IllegalArgumentException("unknown Cont " + k);
  }

  /**
   * Shared case-dispatch charge: the case binder plus every alternative's
   * binders and right-hand side, accumulated across siblings.
   */
  private static int caseSlotUpperBound(int binderReps, List<Alt> alts, int budget) {
    budget -= 2 * Math.max(1, binderReps) + 4;
    if (budget < 0) {
      return -1;
    }
    for (Alt a : alts) {
      budget -= 2 * a.binders().size();
      if (budget < 0) {
        return -1;
      }
      budget = exprSlotUpperBound(a.rhs(), budget);
      if (budget < 0) {
        return -1;
      }
    }
    return budget;
  }

  /** Per-method state. */
  final class Method {
    final CodeBuilder cb;
    final Map<String, Local> locals = new HashMap<>();
    /**
     * Wave 9-3: joins lowered inline in this method (region label plus
     * parameter slots). Populated only while a committed region emits;
     * restored with the lexical scope afterwards. Child block methods keep
     * this empty: the labels are meaningless outside this method.
     */
    final Map<String, InlineJoin> inlineJoins = new HashMap<>();
    /**
     * Wave 10-4: active plus-delta fusions in this method (case-binder key
     * to its base/delta). Child block methods start empty; inline regions
     * share the map, with the walk refusing any shadowing of protected
     * keys so resolution stays sound.
     */
    final Map<String, PlusBinding> plusAddrs = new HashMap<>();
    /**
     * W20-5 lane-carried {@code Addr} keys in this method (binder key to
     * its {@code (owner, offset)} lane pair). Entries are created for
     * qualifying loop parameters at entry and for {@code plusAddr#}
     * results over lane bases at their case sites; the boxed slot for a
     * lane key holds dead null (fail-loud on any missed use). Child block
     * methods start empty, so cross-block uses materialize through
     * {@link #argVal} instead of reading dead slots.
     */
    final Map<String, LaneBinding> addrLanes = new HashMap<>();
    /**
     * Binder representation per local key (Goal 0024 THUNK/PAP seam):
     * populated by {@link #bind} and propagated at every copy/restore
     * site alongside {@link #locals}, so thunk capture sites can prove
     * full-word width. Keys mirror {@link #locals}; temporaries that are
     * never put in {@link #locals} are never captured and need no entry.
     */
    final Map<String, Rep> repEnv = new HashMap<>();
    final Map<String, Join> joins;
    final Map<String, LocalFn> fns;
    /** The local known functions of the enclosing top-level body. */
    final LocalFunctions known;
    final Set<String> zeroWidth = new HashSet<>();
    /**
     * Inline {@code let} nesting depth emitted into this block's method.
     * Deep chains (MassiveArray: ~500 nested lets at ~168 bytes each)
     * overflow the 64 KiB per-method limit, so {@link #let} outlines the
     * remainder into a spill block past {@link #LET_SPILL_THRESHOLD}.
     */
    int letDepth;
    int next = 2; // 0 = this, 1 = the fiber
    Label loopHead;
    Ident loopFunction;
    List<Local> loopParams;
    /**
     * W20-5 binder keys aligned with {@link #loopParams} (null for void or
     * unbound slots). Set for local-function block methods so the
     * self-tail-call backedge can forward lane-carried parameters; null
     * elsewhere (no lane forwarding).
     */
    List<String> loopParamKeys = null;
    /**
     * W21-5: counted-loop hoisted view (plus the loop-carried array local
     * it was hoisted from). Set once per top-level method by
     * {@link Codegen#maybeHoistCountedLoop} for self-recursive
     * single-{@code ByteArray} loops; both stay null otherwise, and the
     * byte-primop sites fall back to the legacy lanes.
     */
    Local countedLoopView = null;
    Local countedLoopArray = null;
    /**
     * Intra-method self-recursive join backedge (W3-2): the key of the
     * recursive join whose body this method emits, or null outside a join
     * body. A recursive tail jump to the same key stays in this method
     * (parallel copy plus {@code goto loopHead}); any other join target
     * keeps the cross-block backedge.
     */
    String loopJoinKey = null;
    /**
     * Evaluated-scrutinee fast-path budget (W3-1): true only on top-level
     * entry methods (and local join/function methods created before any
     * inline case split). Return blocks, continuation blocks, and blocks
     * emitted inside an inline split keep {@code false} so slow-path and
     * continuation subtrees never re-arm inline splitting.
     */
    boolean allowInlineCase = false;
    /** Number of inline case splits already emitted into this method. */
    int inlinedCases = 0;
    /**
     * W8-3 Cause A: locals statically proven to hold a direct WHNF value
     * ({@code Con}, {@code Fun}, or {@code Pap} — never a {@code Thunk} or
     * a black hole). Recorded for direct constructor allocations, direct
     * function-value (Pap) allocations, and case binders bound to an
     * evaluated dispatch result. Slot-identity tracked (never by name), so
     * shadowing and sibling-scope restores cannot confuse it: only the
     * exact recorded {@link Local} slot skips {@code Abi.ENTER}.
     */
    final Set<Local> knownWhnf = Collections.newSetFromMap(new IdentityHashMap<>());
    /**
     * W15-2: statically proven constructor per slot for eagerly-evaluated
     * bindings (same slot-identity discipline as {@link #knownWhnf}): an
     * entry means the slot holds a direct {@code Con} of exactly this
     * constructor, so a selector over the slot needs no tag proof. Entries
     * are single-assignment per slot (slots are never reused within a
     * method); map restores never remove them because slot values survive
     * name-scope restores. Absence of an entry simply keeps the lazy path.
     */
    final Map<Local, Ident> optimisticCtors = new IdentityHashMap<>();
    /**
     * W15-fix P1: per-field WHNF provenance for eagerly-evaluated slots
     * (same slot-identity discipline as {@link #knownWhnf}): the set of
     * reference-field indices proven WHNF at construction, the proven
     * constructor per such field, and the original field local per such
     * field (null for literals/statics). A selector copies a reference
     * field only when its index is in this set; the result inherits the
     * field's constructor and transitive field provenance.
     */
    final Map<Local, Set<Integer>> optimisticWhnfFields = new IdentityHashMap<>();
    final Map<Local, Map<Integer, Ident>> optimisticFieldCtors = new IdentityHashMap<>();
    final Map<Local, Map<Integer, Local>> optimisticFieldLocals = new IdentityHashMap<>();
    /** Number of proven-WHNF skips already emitted into this method. */
    int provenSkips = 0;
    /**
     * W27: accumulated constructor-allocation charge bytes for the current
     * straight-line run of this block method. Every {@link
     * Codegen#chargeOrAccumulate} site adds its compile-time charge here
     * instead of emitting a per-site debit; {@link Codegen#flushAllocCharge}
     * emits the single combined debit at the next basic-block boundary
     * (call, case dispatch, yield, transfer, tail return, fault, or fuel
     * poll) and resets the accumulator. A fresh {@code Method} starts at
     * zero, so no charge leaks across method boundaries
     * (join/function/return/spill bodies each use their own). Merges are
     * safe by construction: every in-method merge target is reached only
     * through a boundary flush (tail jumps, join jumps, and case splits all
     * flush first), and loop backedges re-execute their allocations, so the
     * accumulated sum always matches exactly the allocations that ran.
     */
    long pendingAllocChargeBytes = 0;
    /**
     * P2: cumulative transitive node cost of proven-WHNF dispatches inlined
     * into this method. Each successful {@link Codegen#allowProvenSkip}
     * charges its case cost here; once the cumulative budget
     * ({@link Codegen#MAX_PROVEN_METHOD_NODES}) is reached, further proven
     * cases fall back to {@code enterThenCase} return blocks.
     */
    int inlinedWhnfNodes = 0;
    /**
     * True when this block method's entire body (across all branches) fits
     * the W4-1 direct-call frame budget: at most {@link
     * #DIRECT_CALL_MAX_LOCALS} JVM local-variable slots. Set at method
     * creation in {@link #entryBlock} and {@link #returnBlock}; every other
     * method keeps the conservative {@code false} and its non-tail calls
     * stay on the bounce path.
     */
    boolean smallFrame = false;

    /**
     * W12-4: method-local hoisted fuel. Null in ordinary methods (their
     * backedges keep the legacy per-poll {@code f.fuel} traffic, which the
     * focused shape pins observe). The multi-join state machine sets this
     * once at entry ({@code f.fuel} loaded into a long local ahead of the
     * dispatch head) and every transition polls the local, flushing it back
     * only on the yield path, so steady-state ping-pong between members
     * costs no field traffic. Never read without a null check: ordinary
     * methods leave it null.
     */
    Local fuelHoist = null;

    /**
     * Wave 19 Track 4: true while emitting a hot {@code b<N>$direct} body.
     * Only direct-lane backedges take the {@code SP_SINGLE_FIBER_UNBOUNDED}
     * fuel-skip guard ({@link #pollFuel}); ordinary block methods keep the
     * legacy shape-pinned fuel traffic byte-identical.
     */
    boolean directLane = false;

    /**
     * Wave 22C (ISO-02a): key of the enclosing top-level function whose
     * body this method emits, or null when unknown. Set on function-body
     * methods alongside {@link #loopFunction} and copied parent to child
     * at block-method creation, so the bounded-tail site can exclude
     * self-tail calls ({@code caller == callee}) that loop lowering did
     * not already divert. Null is fail-open (the bounded path stays
     * available): exclusion is purely an optimization, never a
     * correctness gate.
     */
    String callerKey = null;

    /**
     * Wave 22C (ISO-02b): false while emitting an inlined
     * immediate-return continuation, so a nested direct call inside the
     * inlined region keeps the legacy {@code bReturn} path (zero nested
     * AST duplication). True everywhere else.
     */
    boolean inlineReturnOk = true;

    /**
     * W12-4: shared block label of the multi-join state machine this method
     * emits, or {@code -1} in ordinary methods. Jumps whose target carries
     * a non-negative {@link Join#state} and whose label equals this field
     * are in-machine transitions (shared slots, state local, {@code goto}
     * the dispatch head); the same target from any other method is an
     * ordinary cross-block transfer with the state word prepended.
     */
    int multiJoinLabel = -1;
    /** W12-4: the machine's current-state word local (valid iff {@link #multiJoinLabel} is set). */
    Local multiJoinState = null;
    /** W12-4: shared non-void parameter slots, in jump order (valid iff machine). */
    List<Local> multiJoinParams = null;
    /** W12-4: the machine's invariant free variables (valid iff machine). */
    List<Ident> multiJoinFree = null;
    /** W12-4: tableswitch dispatch head of the machine (valid iff machine). */
    Label multiJoinHead = null;
    /**
     * W17-3: top-level SCC supermethod context, or null in ordinary methods.
     * While set, tail calls to plan members divert to the intra-method
     * transition ({@link Codegen#sccTransition}) instead of the dispatcher
     * bounce; every other position compiles exactly as in a standalone
     * method, so non-tail calls and suspensions keep the explicit-stack
     * discipline (INV-STACK-001..005).
     */
    SccCtx scc = null;

    /**
     * Whether an algebraic or polymorphic case may dispatch inline in this
     * method: allowed while {@link #allowInlineCase} is set, fewer than
     * three splits have been emitted here, the case is in tail position
     * with at most six alternatives, and its alternatives do not allocate
     * child closure/continuation blocks (which would otherwise be duplicated
     * across the inline fast path and the {@code enterThenCase} slow path).
     *
     * <p>W8-3: the proven-WHNF skip in {@link Codegen#bindAndDispatch} is a
     * separate gate and needs none of these conditions: a statically proven
     * scrutinee emits exactly one dispatch (no slow-path copy), so neither
     * tail position nor {@code allocatesNoBlocks} applies.
     */
    boolean canInlineCase(CaseE c, Cont outer) {
      return allowInlineCase
          && inlinedCases < 3
          && c.alts().size() <= 6
          && outer instanceof Tail
          && allocatesNoBlocks(c, 16, this);
    }

    /**
     * Wave 9-3 tier-2 shared fast path: the same gates as {@link
     * #canInlineCase} except the no-blocks requirement is replaced by a
     * small-duplication budget. A case with call- or closure-bearing
     * alternatives still dispatches inline on an evaluated {@code Con}
     * scrutinee; both the fast copy and the {@code enterThenCase} slow copy
     * lower the same alternatives in their own methods, so no block is ever
     * shared across methods. The charge joins the cumulative per-method
     * inline budget.
     */
    boolean canInlineSharedCase(CaseE c, Cont outer, int[] costOut) {
      if (!allowInlineCase
          || inlinedCases >= 3
          || c.alts().size() > 6
          || !(outer instanceof Tail)) {
        return false;
      }
      String t = c.altType().t();
      if (!t.equals("alg") && !t.equals("poly")) {
        return false;
      }
      int cost = Wave9Region.countNodesFull(c, Wave9Region.MAX_SHARED_NODES);
      if (cost > Wave9Region.MAX_SHARED_NODES) {
        return false;
      }
      if (inlinedWhnfNodes + cost > MAX_PROVEN_METHOD_NODES) {
        return false;
      }
      costOut[0] = cost;
      return true;
    }
    /** A local function's lifted free variables: passed again when its self tail call yields. */
    List<Local> loopExtra = List.of();
    int loopLabel;
    /**
     * Formal count (void formals included) of the loop function, for the
     * LocalFunValue saturation check: only a saturated self tail call takes the
     * intra-method backedge. -1 when this method is not a loop body.
     */
    int loopArity = -1;
    /**
     * True when this method is a LocalFunValue (Pap) body whose register order
     * is free variables first, then formals. Its self-tail backedge writes
     * registers in that order (see selfTailCallFunValue); every other loop
     * body writes formals first (see selfTailCall).
     */
    boolean loopIsFunValue;

    Method(CodeBuilder cb, Map<String, Join> joins, Map<String, LocalFn> fns, LocalFunctions known) {
      this.cb = cb;
      this.joins = new HashMap<>(joins);
      this.fns = new HashMap<>(fns);
      this.known = known;
    }

    Local alloc(boolean ref) {
      Local l = new Local(next, ref);
      next += ref ? 1 : 2;
      return l;
    }

    /**
     * W19-1: lane-aware allocation for {@code $pure} workers carrying native
     * FP lanes: {@code FLOAT} takes one JVM local slot, refs one, every
     * other lane two. Ordinary lanes allocate exactly as {@link #alloc}.
     */
    Local allocLane(Rep rep) {
      Local l = new Local(next, rep.isRef());
      next += FloatLaneLowering.slotSize(rep);
      return l;
    }

    Local bind(Binder b) throws Failure {
      if (isVoidFormal(b)) {
        zeroWidth.add(b.id().key());
        return null; // zero-width / State#
      }
      if (b.reps().size() > 1) {
        throw new Failure("binder " + b.id() + " has several representations");
      }
      Local l = alloc(b.reps().get(0).isRef());
      locals.put(b.id().key(), l);
      repEnv.put(b.id().key(), b.reps().get(0));
      // W20-5: rebinding a lane-carried key hides the lanes (shadowing):
      // drop the entry so later uses of the new slot never resolve stale
      // lanes. Lane binders re-record their entry after binding.
      addrLanes.remove(b.id().key());
      return l;
    }

    Local local(Ident id) throws Failure {
      Local l = locals.get(id.key());
      if (l == null) {
        throw new Failure("local " + id + " is not in scope in this block");
      }
      return l;
    }
  }

  /** A value to deliver: a local slot, or a constant word. */
  record Val(Local local, Long word) {
    boolean ref() {
      return local != null && local.ref();
    }
  }

  // ================================================================ compile

  /** Binding keys of the module's recursive top-level groups. */
  private final Set<String> recursiveTop = new LinkedHashSet<>();

  /**
   * W17-3: admitted SCC supermethod plans for this module (empty when the
   * kill switch is off or nothing qualifies). Computed once in {@link
   * #compile} after the entry-label pass; consulted by the tail-call
   * diversion and by {@code buildClass} emission.
   */
  private List<SccSupermethodLowering.Plan> sccPlans = List.of();

  /** Emit the class. Returns its bytes; failures are thrown. */
  byte[] compile() throws Failure {
    if (ffiPlans == null) {
      ffiPlans = collectFfiPlans();
    }
    usedSub = null;
    usedPlan = null;
    usedWorker = null;
    usedCollection.clear();
    replayedCollection.clear();
    if (workerSub != null && planSel != null) {
      throw new Failure("one substitution lane per module: worker and plan sidecars both present");
    }
    if (frameSel != null && (workerSub != null || planSel != null)) {
      throw new Failure("one substitution lane per module: frame and another sidecar both present");
    }
    if (collectionSel != null && (workerSub != null || planSel != null || frameSel != null)) {
      throw new Failure("one substitution lane per module: collection and another sidecar both present");
    }
    // W17-HF2: document-level region escape rewrite, once per compilation.
    // Runs after Admission (top-level binders, rec flags, and ConRhs statics
    // are untouched, so verdict keys stay valid) and after bridge selection
    // (substituted bindings keep their exact admitted AST for the
    // worker/plan/frame/collection matchers), but before the entry-label
    // pass below. isSmallFrameTarget, the constructor manifest, allRhs,
    // topFns, PureWorkerLowering, SccSupermethodLowering, and the blocks
    // pre-pass therefore all see the exact JSTG that will be emitted.
    // Let-level rewriting during emission is redundant after this point.
    // W23: the rewrite builds a new Doc, so copy the Reader intake across
    // (otherwise docVersion goes null and no $unboxed worker ever fires).
    Doc preRegion = this.doc;
    Doc postRegion = RegionEscapeLowering.rewriteDoc(preRegion, this::substituted);
    ImportDirectLowering.propagateDoc(preRegion, postRegion);
    this.doc = postRegion;
    // Entry labels first, so calls between functions resolve in any order.
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (g.rec()) {
            recursiveTop.add(b.binder().id().key());
          }
          Verdict v = verdicts.get(b.binder().id().key());
          if (v.refusal() == null && b.rhs() instanceof Closure cl) {
            owner = b.binder().id();
            // W14-3: every admitted top-level Closure RHS (FUNCTION and
            // THUNK/CAF alike) feeds the $pure call-target census, so a leaf
            // referenced only from a CAF still counts as called.
            allRhs.put(b.binder().id().key(), cl);
            int kind = Admission.isThunkShape(cl) ? Abi.THUNK : Abi.FUNCTION;
            BlockSpec spec = newBlock(kind, b.binder().id().pretty());
            entryLabel.put(b.binder().id().key(), spec.label);
            if (kind == Abi.THUNK) {
              cafLabels.put(b.binder().id().key(), spec.label);
              // Closed top-level CAF: zero captures, so the full-width
              // proof holds vacuously (CAFs refuse before metadata anyway).
              spec.captureWordsFullWidth = true;
            } else {
              // Final FUNCTION ABI metadata is fixed here, before any
              // pass-2 frame check: a caller ordered BEFORE its callee
              // must still see the callee's real lanes (v1.11 fix 3).
              // entryBlock/entryPlan recompute these identically.
              int[] lanes = laneCounts(cl.args());
              spec.wordArgs = lanes[0];
              spec.refArgs = lanes[1];
              spec.formalArity = cl.args().size();
              // W11-1 scalar $direct gate (order-independent): lanes fit, the
              // body fits the small-frame budget (directCallBudgetOk refuses
              // any other callee, so a wider body could never take the fast
              // path), and no substitution lane replaces this entry (mirrors
              // the second pass selection exactly).
              spec.directCapable = lanes[0] <= 4
                  && lanes[1] <= 4
                  && isSmallFrameTarget(cl)
                  && !substituted(b.binder().id());
              // W14-3: FUNCTION closures feed the purity fixpoint.
              topFns.put(b.binder().id().key(), cl);
            }
          }
        }
      }
    }
    // W16-5a: substitution-blocked keys for the $pureRec gate. A worker,
    // plan, frame, or collection sidecar owns these bodies; the check runs
    // in this first pass so emission and call-site selection later see the
    // same gate (mirrors directCapable's order-independence).
    // W23: exported top-level keys feed the $unboxed external-caller gate.
    Set<String> blockedKeys = new HashSet<>();
    Set<String> exportedKeys = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure && substituted(b.binder().id())) {
            blockedKeys.add(b.binder().id().key());
          }
          if (b.binder() != null && b.binder().exported()) {
            exportedKeys.add(b.binder().id().key());
          }
        }
      }
    }
    pureBlocked = Set.copyOf(blockedKeys);
    exportedTop = Set.copyOf(exportedKeys);
    // W14-3: purity fixpoint over the collected FUNCTION closures. Runs
    // after the entry-label pass (all callees visible) and before emission
    // (verdicts gate the shadow/$pure call sites and worker emission). The
    // call-target census scans every admitted RHS (THUNK/CAF bodies
    // included), restricted to FUNCTION keys, so a leaf referenced only
    // from a CAF still counts as called. W16-5a threads the full caller map
    // plus the blocked set so recursive SCCs get the external-caller and
    // substitution gates. W17-HF2: runs on the region-escape-rewritten
    // closures (rewritten once above), so verdicts match the emitted JSTG.
    pureVerdicts = PureWorkerLowering.analyze(topFns, allRhs, key -> {
      Constructor kc = doc.constructors().get(key);
      return kc == null ? null : kc.fieldReps();
    }, pureBlocked::contains, exportedKeys);
    pureCalled = PureWorkerLowering.calledKeys(allRhs, topFns);
    // Wave 22C (ISO-02a): leaf-tail callee set for budget-free tail links.
    // Order-independent: topFns is complete after the entry-label pass,
    // and substituted/$pureRec bodies are excluded (their emitted
    // $direct bodies are workers, not the scanned closures).
    leafTailCallees = computeLeafTailCallees();
    // W17-3: SCC supermethod analysis over the entry-label pass results.
    // Candidates are same-module admitted FUNCTIONs that keep a scalar
    // $direct entry (the forwarder target); substitution lanes are excluded.
    // Fail-closed: refusals inside keep the legacy per-function bodies.
    // W17-HF2: runs after the purity fixpoint above and excludes every
    // $pureRec-admitted function (and every called $pure leaf), so
    // SccSupermethodLowering never overwrites a $pure/$pureRec $direct body
    // or routes $pureRec recursion through scc$<id>. The manifest union
    // keeps refs a subset of emitted constructors.
    sccPlans = SccSupermethodLowering.maybePlan(doc, sccCandidates());
    // W14-3: pre-populate the $pure signature on every eligible FUNCTION
    // entry now (verdict leaf + raw signature + called + no substitution
    // lane, mirroring directCapable). Call-site emission runs in binding
    // order during the second pass, so a caller ordered BEFORE its callee
    // must already see the callee's $pure lanes; entryBlock later attaches
    // the identical worker body.
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && !Admission.isThunkShape(cl)
              && entryLabel.containsKey(b.binder().id().key())
              && !substituted(b.binder().id())) {
            PureWorkerLowering.Verdict pv =
                pureVerdicts.getOrDefault(b.binder().id().key(), PureWorkerLowering.Verdict.NONE);
            if (pv.leaf() && pv.pureSig() && pureCalled.contains(b.binder().id().key())) {
              BlockSpec spec = blocks.get(entryLabel.get(b.binder().id().key()));
              spec.pureParams = pureParamsOf(cl);
              spec.pureWordResult = pv.wordResult();
              spec.pureResult = singleValueRep(cl);
              // W20-4: the same order-independence argument applies to the
              // abort cell: a caller ordered before its guarded callee must
              // already see the trailing int[1] (entryBlock attaches the
              // identical value later).
              spec.pureNeedsAbort = pv.pureGuarded();
            }
            // W16-5a: pre-populate the $pureRec signature on every emitted
            // SCC member (same order-independence argument as $pure above).
            // The verdict already carries the cycle, target-closure,
            // substitution, and external-caller gates.
            if (pv.pureRec() && pv.multi() == null) {
              BlockSpec spec = blocks.get(entryLabel.get(b.binder().id().key()));
              spec.pureRecParams = pureParamsOf(cl);
              spec.pureRecWordResult = pv.wordResult();
              spec.pureRecResult = singleValueRep(cl);
            }
            // W23: pre-populate the multi-result signatures (same
            // order-independence argument). A leaf multi verdict feeds the
            // dedicated $unboxed sibling; a recursive multi verdict reuses
            // the $pureRec name with a carrier return (the single-lane
            // $pureRec branch above is disabled for multi closures so the
            // two flavors never share a method name). Exported functions
            // count as called on ImportBootstrap documents (cross-module
            // $unboxed linkage).
            if (pv.unboxed() && unboxedEmitted(b.binder().id().key())) {
              BlockSpec spec = blocks.get(entryLabel.get(b.binder().id().key()));
              spec.pureUnboxedParams = pureParamsOf(cl);
              spec.pureUnboxedLanes = List.copyOf(pv.multi());
              spec.pureUnboxedNeedsAbort = pv.pureGuarded();
            }
            if (pv.pureRec() && pv.multi() != null) {
              BlockSpec spec = blocks.get(entryLabel.get(b.binder().id().key()));
              spec.pureRecParams = pureParamsOf(cl);
              spec.pureRecMultiLanes = List.copyOf(pv.multi());
            }
            // W23: $direct-backed $unboxed sibling for general
            // multi-result $direct entries (e.g. $wprobe calling BigNat
            // ops): a thin wrapper over b<label>$direct that builds the
            // carrier from the banks on RETURN and bounces (null +
            // f.unboxedStatus) otherwise. Skipped when a pure $unboxed
            // or carrier $pureRec worker already owns the sibling name,
            // and under the $unboxed kill switch (A/B measurement twins).
            if (!pv.unboxed() && !(pv.pureRec() && pv.multi() != null)
                && unboxedEmitted(b.binder().id().key())
                && !noUnboxedSpeculation()) {
              BlockSpec spec = blocks.get(entryLabel.get(b.binder().id().key()));
              if (spec.pureUnboxedParams == null && spec.directCapable) {
                List<Rep> lanes = PureWorkerLowering.multiResult(cl);
                if (lanes != null && PureWorkerLowering.carrierClassFor(lanes) != null
                    && directUnboxedFormalsOk(cl)) {
                  spec.pureUnboxedParams = pureParamsOf(cl);
                  spec.pureUnboxedLanes = List.copyOf(lanes);
                  spec.pureUnboxedNeedsAbort = false;
                  spec.directUnboxedBody = true;
                }
              }
            }
          }
        }
      }
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = verdicts.get(b.binder().id().key());
          if (v.refusal() == null && b.rhs() instanceof Closure cl) {
            if (planSel != null && PlanBridge.matches(planSel, b.binder().id())) {
              entryPlan(b.binder().id(), cl);
              continue;
            }
            if (frameSel != null && FrameBridge.matches(frameSel, b.binder().id())) {
              entryFrame(b.binder().id(), cl,
                  new String(frameSel.frameBytes(), StandardCharsets.UTF_8));
              continue;
            }
            PlanBridge.Selected member = PlanCollectionBridge.memberFor(collectionSel, b.binder().id());
            if (member != null) {
              entryPlan(b.binder().id(), cl, member, true);
              continue;
            }
            WorkerBridge.Sub sub =
                (workerSub != null && WorkerBridge.matches(workerSub, b.binder().id())) ? workerSub : null;
            entryBlock(b.binder().id(), cl, sub);
          }
          if (v.refusal() == null && b.rhs() instanceof ConRhs con) {
            owner = b.binder().id();
            staticDef(b.binder().id(), con);
          }
        }
      }
    }
    // W17-3: admitted members keep their ABI entrypoints as scc$ forwarders.
    swapSccForwarders();
    requireCompleteCollection(false);
    try {
      // D6 / W1.10: refuse oversized method tables before ClassFile.build.
      String ownerPretty = owner == null ? null : owner.pretty();
      // W11-1: every directCapable entry emits one extra $direct method.
      int directCount = 0;
      for (BlockSpec b : blocks) {
        if (b.directCapable) {
          directCount++;
        }
      }
      // W14-3: every pure-leaf entry with a fitting signature emits one
      // extra $pure method.
      int pureCount = 0;
      for (BlockSpec b : blocks) {
        if (b.pureBody != null) {
          pureCount++;
        }
      }
      // W23: every emitted multi-result entry adds one $unboxed sibling
      // (recursive multi members reuse the counted $pureRec slot above via
      // pureRecBody, so only leaves count here).
      int unboxedCount = 0;
      for (BlockSpec b : blocks) {
        if (b.pureUnboxedBody != null) {
          unboxedCount++;
        }
      }
      // W12-4: one runDirect* override per scalar shape with a directCapable
      // entry (at most RUN_DIRECT_SHAPES.length; computed from the same
      // entry pass, so the pre-check stays exact).
      int runDirectCount = 0;
      for (int[] shape : RUN_DIRECT_SHAPES) {
        if (hasDirectShape(shape[0], shape[1])) {
          runDirectCount++;
        }
      }
      // W13-4: one b<N>$addr2 adapter per addr2Capable entry plus one
      // runDirectAddr* override per matched (addresses, words) shape.
      int addr2Count = 0;
      for (BlockSpec b : blocks) {
        if (b.addr2Capable) {
          addr2Count++;
        }
      }
      int runDirectAddrCount = 0;
      for (int[] shape : RUN_DIRECT_ADDR_SHAPES) {
        if (hasAddr2Shape(shape[0], shape[1])) {
          runDirectAddrCount++;
        }
      }
      // W17-3: one synthetic scc$<id> method per admitted plan.
      // Wave 22B Gate-2: every $direct entry adds one in-class $sdirect static
      // forwarder (staticDirect-gated, default-on; bulk condy stays opt-in).
      int sdirectCount = staticDirectEnabled() ? directCount : 0;
      ClassLimits.requireMethodCount(ownerPretty,
          blocks.size() + 3 + directCount + sdirectCount + runDirectCount + addr2Count
              + runDirectAddrCount + pureCount + unboxedCount + sccPlans.size()); // b* + <init> + run + info
      byte[] bytes = ClassFile.of().build(thisClass, this::buildClass);
      // Iso-05 part 2: build one companion class per wide shape met above.
      for (Map.Entry<String, int[]> need : wideConCompanions.entrySet()) {
        int[] wr = need.getValue();
        wideConBytes.put(need.getKey(), WideConSubclass.emit(need.getKey(), wr[0], wr[1]));
      }
      requireCompleteCollection(true);
      ClassLimits.requirePool(ownerPretty, estimatePoolEntries(bytes));
      assertBuiltSizes(bytes);
      return bytes;
    } catch (IllegalArgumentException | IllegalStateException e) {
      throw new Failure(className + ": class emission failed: " + e.getMessage());
    } catch (RuntimeException e) {
      if (e.getCause() instanceof Failure f) {
        throw f;
      }
      throw e;
    }
  }

  /**
   * Conservative constant-pool entry count from a built classfile (u2 at offset 8).
   * Pre-check after build still attributes the failure to {@link #owner} via
   * {@link ClassLimits#requirePool}; a true pre-estimate lands with ClassEmit sharding.
   */
  private static int estimatePoolEntries(byte[] classFile) {
    if (classFile.length < 10) {
      return 0;
    }
    return ((classFile[8] & 0xff) << 8) | (classFile[9] & 0xff);
  }

  private void buildClass(ClassBuilder clb) {
    clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
    clb.withSuperclass(CD_CODE);
    clb.withField("infos", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("imports", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("cons", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    // WT-2 Slice 3: module-owned shared empty lane arrays. The RTS-owned
    // EMPTY_* constants (Pap/Thunk) are not visible to generated code, and
    // zero-length lanes are common (N-shape constructors with one empty
    // lane, capture-free Pap envs). One immutable array per lane per module
    // instance, assigned once in <init>; every empty-lane site loads these
    // instead of allocating a fresh empty array per execution.
    clb.withField("emptyWords", CD_long.arrayType(), ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("emptyRefs", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("emptyReps",
        java.lang.constant.ConstantDescs.CD_byte.arrayType(),
        ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    // Pre-resolved FFI downcall plans, one lazy static per distinct static
    // call key (no <clinit>: the Loader bans initializers in generated
    // modules; each call site resolves its field on first use).
    for (int i = 0; i < ffiPlanCount(); i++) {
      clb.withField("FFI_PLAN_" + i, CD_Object, ClassFile.ACC_PRIVATE | ClassFile.ACC_STATIC);
    }
    // Emitting a block's body can create further blocks, which append to the
    // list; the index loop reaches them too.
    for (int i = 0; i < blocks.size(); i++) {
      BlockSpec b = blocks.get(i);
      if (b.bodyless) {
        // Wave 22C (ISO-03b): bodyless blocks emit no method. The label,
        // Info, and run-switch metadata stay; dispatching to one faults
        // like an unknown label.
        b.bodyEmitted = true;
        continue;
      }
      if (b.body == null) {
        throw new RuntimeException(new Failure("block " + b.label + " (" + b.name + ") has no body"));
      }
      owner = b.owner;
      clb.withMethodBody("b" + b.label, MT_BLOCK, ClassFile.ACC_PRIVATE, b.body);
      b.bodyEmitted = true;
    }
    // W11-1 scalar entries: emitted after the fixpoint above so every b<N>
    // exists. Lowering a $direct body creates return blocks (their bodies
    // are set synchronously at creation, so this index loop reaches a
    // fixpoint that emits them too); $direct methods themselves reference
    // only by name, so order within the class is irrelevant.
    for (int i = 0; i < blocks.size(); i++) {
      BlockSpec b = blocks.get(i);
      if (b.directBody != null && !b.directEmitted) {
        b.directEmitted = true;
        owner = b.owner;
        // W12-4: $direct entries are public final so cross-module callers
        // (Info.invokeDirect* trampolines, Apply fast paths) and the JIT
        // (receiver-type-profiled inlining across dynamically linked
        // modules) reach them directly. The block list is final only after
        // this loop; runDirect* overrides are emitted next.
        clb.withMethodBody("b" + b.label + "$direct",
            directMt(b.directWords, b.directRefs),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL, b.directBody);
      }
      if (b.bodyless) {
        // Wave 22C (ISO-03b): bodyless blocks emit no method (see above).
        b.bodyEmitted = true;
      } else if (b.body == null) {
        throw new RuntimeException(new Failure("block " + b.label + " (" + b.name + ") has no body"));
      } else if (!b.bodyEmitted) {
        b.bodyEmitted = true;
        owner = b.owner;
        clb.withMethodBody("b" + b.label, MT_BLOCK, ClassFile.ACC_PRIVATE, b.body);
      }
    }
    // Wave 22B Gate-2: in-class static $sdirect forwarders (one per emitted
    // $direct worker, staticDirect-gated default-on). Each forwarder loads the
    // single module-singleton condy through LinkerCondyBootstrap and
    // tail-delegates to the instance worker, keeping the exact $direct
    // shape for same-module callers, runDirect overrides, and the
    // ImportBootstrap handle path. Static, so cross-JAR callers link with
    // a direct invokestatic to the module's own class: every module still
    // emits exactly one .class file.
    sdirectEmitted = false;
    if (staticDirectEnabled()) {
      for (int i = 0; i < blocks.size(); i++) {
        BlockSpec b = blocks.get(i);
        if (b.directBody != null) {
          owner = b.owner;
          emitSdirectForwarder(clb, b);
          sdirectEmitted = true;
        }
      }
    }
    // Wave 19 Track 4: outlined cold slow-path helpers (shared per shape
    // across the class). Emitted after the $direct fixpoint so every
    // delegation site has minted its helper; bodies reference only Fiber
    // lanes, so order within the class is irrelevant.
    outliner.emitHelpers(clb);
    // W17-3: SCC supermethods (member $direct bodies already swapped to
    // forwarders above, so the $direct fixpoint emitted them). Arm
    // compilation creates ordinary blocks; the trailing sweep inside emits
    // them. The block list only grows here, never shrinks, so later
    // fixpoints stay exact.
    emitSccSupermethods(clb);
    // W14-3: $pure unboxed workers. Pure bodies create no blocks (the
    // emitter lowers straight-line values only), so one pass suffices; the
    // list cannot grow here.
    for (int i = 0; i < blocks.size(); i++) {
      BlockSpec b = blocks.get(i);
      if (b.pureBody != null && !b.pureEmitted) {
        b.pureEmitted = true;
        owner = b.owner;
        clb.withMethodBody("b" + b.label + "$pure",
            pureMt(b.pureParams, b.pureResult, b.pureNeedsAbort),
            ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL, b.pureBody);
      }
    }
    // W16-5a: $pureRec unboxed workers. Recursive bodies create no blocks
    // either (the emitter lowers values plus depth-bounded calls only), so
    // one pass suffices here as well.
    for (int i = 0; i < blocks.size(); i++) {
      BlockSpec b = blocks.get(i);
      if (b.pureRecBody != null && !b.pureRecEmitted) {
        b.pureRecEmitted = true;
        owner = b.owner;
        // W23: a carrier $pureRec (recursive multi member) returns the
        // carrier instead of a raw lane; it stays private (recursive multi
        // workers are an intra-module linkage in v1; cross-module callers
        // link the $unboxed sibling or fall back to the eager path).
        if (b.pureRecMultiLanes != null) {
          clb.withMethodBody("b" + b.label + "$pureRec",
              pureRecCarrierMt(b.pureRecParams, b.pureRecMultiLanes),
              ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL, b.pureRecBody);
        } else {
          clb.withMethodBody("b" + b.label + "$pureRec",
              pureRecMt(b.pureRecParams, b.pureRecResult),
              ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL, b.pureRecBody);
        }
      }
    }
    // W23: $unboxed multi-result siblings. Leaf bodies create no blocks
    // either, so one pass suffices. Public (unlike the private $pure
    // workers) so cross-module ImportBootstrap linkage resolves them
    // through MethodHandles.publicLookup, exactly like $direct.
    for (int i = 0; i < blocks.size(); i++) {
      BlockSpec b = blocks.get(i);
      if (b.pureUnboxedBody != null && !b.pureUnboxedEmitted) {
        b.pureUnboxedEmitted = true;
        owner = b.owner;
        clb.withMethodBody("b" + b.label + "$unboxed",
            unboxedMt(b.pureUnboxedParams, b.pureUnboxedLanes, b.pureUnboxedNeedsAbort),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL, b.pureUnboxedBody);
      }
    }
    // W23: shared cold path for $direct-backed $unboxed siblings: record
    // the non-RETURN status where callers spill (zero stale GC roots: the
    // carrier return is null) and return null. Outlined so every hot
    // wrapper stays small enough to inline.
    boolean needBounce = false;
    for (int i = 0; i < blocks.size(); i++) {
      if (blocks.get(i).directUnboxedBody) {
        needBounce = true;
        break;
      }
    }
    if (needBounce) {
      clb.withMethodBody("unboxedBounce",
          MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.UnboxedRet"), CD_FIBER, CD_int),
          ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL, cb -> {
            cb.aload(1);
            cb.iload(2);
            cb.putfield(CD_FIBER, "unboxedStatus", CD_int);
            cb.aconst_null();
            cb.areturn();
          });
    }
    // W12-4: cross-module scalar entry overrides. The block list ran to a
    // fixpoint above, so the per-shape label sets below are exact.
    emitRunDirectOverrides(clb);
    // W13-4: additive 2-lane Addr# adapters plus their runDirectAddr*
    // overrides. The block list is final here, so both the per-entry worker
    // set and the per-shape override sets are exact. Standard b<N>/$direct
    // methods emitted above are untouched.
    for (int i = 0; i < blocks.size(); i++) {
      BlockSpec b = blocks.get(i);
      if (b.addr2Capable) {
        owner = b.owner;
        clb.withMethodBody(AddrAbiLowering.addr2WorkerName(b.label),
            addr2WorkerMt(b.addr2Addrs, b.addr2Words),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL,
            cb -> emitAddr2Adapter(cb, b));
      }
    }
    emitRunDirectAddrOverrides(clb);
    if (!failures.isEmpty()) {
      throw new RuntimeException(failures.get(0));
    }
    // The block list is final here (the index loop above ran to a fixpoint),
    // so the shard plan below is exact. Aggregate checks stay ownerless (null
    // owner): a mechanical size limit refuses the module, never an unrelated
    // binding for F4 retry.
    // Wave 10-4: PAP site tables are final here too (registered during block
    // emission above). Fields exist only when the module has PAP sites, so
    // PAP-free modules keep today's shape byte-identical.
    if (!papDescNames.isEmpty()) {
      clb.withField("papDescriptors", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    }
    if (!papRepLayouts.isEmpty()) {
      clb.withField("papRepTemplates", CD_BYTE_ARR_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    }
    // D-087: partition CAF shards once and reuse across plan/helpers/ctor.
    cachedCafShards = computeCafShards();
    try {
      checkShardPlan();
    } catch (Failure f) {
      throw new RuntimeException(new Failure(className + ": " + f.getMessage()));
    }
    emitShardHelpers(clb);
    constructor(clb);
    run(clb);
    clb.withMethodBody("info", MethodTypeDesc.of(CD_INFO, CD_int), ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0);
      cb.getfield(thisClass, "infos", CD_INFO_ARR);
      cb.iload(1);
      cb.aaload();
      cb.areturn();
    });
  }

  /**
   * D-074: route to the sharded {@code <init>} whenever the combined
   * {@code <init>} estimate (blocks plus inlined CAF registrations) exceeds
   * the method cap, even at or under {@link ClassLimits#SHARD_BLOCKS} blocks.
   * The block estimate is kind-aware (THUNK fills are 30 B worst case,
   * every other kind 33 B): a uniform 33 B per block would shard the
   * 1401-block/700-CAF module that {@code CompilerAbiCheck} pins to the
   * single shape, while the kind-aware worst case (64494 B) still fits.
   */
  private boolean needsShardedInit() {
    if (blocks.size() > ClassLimits.SHARD_BLOCKS) {
      return true;
    }
    if (cafLabels.isEmpty()) {
      return false;
    }
    long emitting = 0;
    for (String key : cafLabels.keySet()) {
      if (statics.get(key) != null) {
        emitting++;
      }
    }
    if (emitting == 0) {
      return false;
    }
    long thunks = 0;
    for (BlockSpec b : blocks) {
      if (b.kind == Abi.THUNK) {
        thunks++;
      }
    }
    long estimate =
        thunks * ClassLimits.INIT_BYTES_PER_THUNK_BLOCK_MAX
            + (blocks.size() - thunks) * ClassLimits.INIT_BYTES_PER_BLOCK_MAX
            + emitting * ClassLimits.CAF_BYTES_PER_ENTRY_MAX
            + 64;
    // Wave 10-4: PAP tables init through helpers, so <init> only pays the
    // array setups plus one call per helper.
    estimate += 64L + 16L * (papDescShards() + papRepShards());
    return estimate > ClassLimits.METHOD_CODE_MAX;
  }

  private void constructor(ClassBuilder clb) {
    if (needsShardedInit()) {
      constructorSharded(clb);
    } else {
      constructorSingle(clb);
    }
  }

  private void constructorSingle(ClassBuilder clb) {
    MethodTypeDesc mt = MethodTypeDesc.of(CD_void, CD_INFO_ARR, CD_OBJECT_ARR, CD_INFO_ARR);
    clb.withMethodBody("<init>", mt, ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0);
      cb.invokespecial(CD_CODE, "<init>", MethodTypeDesc.of(CD_void));
      cb.aload(0);
      cb.aload(1);
      cb.putfield(thisClass, "imports", CD_INFO_ARR);
      cb.aload(0);
      cb.aload(2);
      cb.putfield(thisClass, "statics", CD_OBJECT_ARR);
      cb.aload(0);
      cb.aload(3);
      cb.putfield(thisClass, "cons", CD_INFO_ARR);
      initEmptyLanes(cb);
      initPapSites(cb, 4);
      cb.aload(0);
      cb.ldc(blocks.size());
      cb.anewarray(CD_INFO);
      for (BlockSpec b : blocks) {
        cb.dup();
        emitBlockInfo(cb, b);
      }
      cb.putfield(thisClass, "infos", CD_INFO_ARR);
      // CAF statics: Linker left null; register Thunk via CafRegistry.RUNTIME.
      for (Map.Entry<String, Integer> e : cafLabels.entrySet()) {
        Integer index = statics.get(e.getKey());
        if (index == null) {
          continue;
        }
        cb.aload(2); // statics parameter
        cb.ldc(index);
        cb.getstatic(CD_CAF_REGISTRY, "RUNTIME", CD_CAF_REGISTRY);
        cb.ldc(doc.module() + "." + e.getKey());
        cb.aload(0);
        cb.getfield(thisClass, "infos", CD_INFO_ARR);
        cb.ldc(e.getValue());
        cb.aaload();
        cb.invokestatic(CD_THUNK, "cafThunk", MT_THUNK_CAF);
        cb.invokevirtual(CD_CAF_REGISTRY, "putIfAbsent", MT_CAF_PUT);
        cb.aastore();
      }
      cb.return_();
    });
  }

  /**
   * Sharded {@code <init>}: same signature and same {@code infos} contents as
   * {@link #constructorSingle}, but the per-block fill runs in {@code initInfos$k}
   * helpers and the CAF registrations in {@code fillCafs$k} helpers. Final
   * fields are still assigned exactly once here; helpers only fill arrays
   * passed as parameters, so the final-field freeze keeps today's guarantee.
   */
  private void constructorSharded(ClassBuilder clb) {
    MethodTypeDesc mt = MethodTypeDesc.of(CD_void, CD_INFO_ARR, CD_OBJECT_ARR, CD_INFO_ARR);
    int shards = ClassLimits.shardCount(blocks.size(), ClassLimits.SHARD_BLOCKS);
    List<List<Map.Entry<String, Integer>>> cafs = cafShards();
    clb.withMethodBody("<init>", mt, ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0);
      cb.invokespecial(CD_CODE, "<init>", MethodTypeDesc.of(CD_void));
      cb.aload(0);
      cb.aload(1);
      cb.putfield(thisClass, "imports", CD_INFO_ARR);
      cb.aload(0);
      cb.aload(2);
      cb.putfield(thisClass, "statics", CD_OBJECT_ARR);
      cb.aload(0);
      cb.aload(3);
      cb.putfield(thisClass, "cons", CD_INFO_ARR);
      initEmptyLanes(cb);
      initPapSites(cb, 5);
      cb.ldc(blocks.size());
      cb.anewarray(CD_INFO);
      cb.astore(4);
      for (int k = 0; k < shards; k++) {
        cb.aload(0);
        cb.aload(4);
        cb.invokevirtual(thisClass, "initInfos$" + k, MT_INIT_INFOS);
      }
      cb.aload(0);
      cb.aload(4);
      cb.putfield(thisClass, "infos", CD_INFO_ARR);
      // CAF statics: Linker left null; register Thunk via CafRegistry.RUNTIME.
      for (int k = 0; k < shards; k++) {
        if (cafs.get(k).isEmpty()) {
          continue;
        }
        cb.aload(0);
        cb.aload(2); // statics parameter
        cb.invokevirtual(thisClass, "fillCafs$" + k, MT_FILL_CAF);
      }
      cb.return_();
    });
  }

  /**
   * Assign the three shared empty lane arrays (WT-2 Slice 3). Called once
   * from each {@code <init>} shape while {@code this} is under
   * construction; the fields are final, so every empty-lane load below
   * observes the same immutable zero-length arrays.
   */
  private void initEmptyLanes(CodeBuilder cb) {
    cb.aload(0);
    cb.ldc(0);
    cb.newarray(java.lang.classfile.TypeKind.LONG);
    cb.putfield(thisClass, "emptyWords", CD_long.arrayType());
    cb.aload(0);
    cb.ldc(0);
    cb.anewarray(CD_Object);
    cb.putfield(thisClass, "emptyRefs", CD_OBJECT_ARR);
    cb.aload(0);
    cb.ldc(0);
    cb.newarray(java.lang.classfile.TypeKind.BYTE);
    cb.putfield(thisClass, "emptyReps",
        java.lang.constant.ConstantDescs.CD_byte.arrayType());
  }

  /**
   * Wave 10-4: allocate and fill the PAP site tables from the shard
   * helpers, assigning the final fields exactly once. No-op when the
   * module has no table of that kind (the field is not even declared
   * then). Array temporaries live in raw locals starting at {@code base}.
   */
  private void initPapSites(CodeBuilder cb, int base) {
    if (!papDescNames.isEmpty()) {
      cb.ldc(papDescNames.size());
      cb.anewarray(CD_INFO);
      cb.astore(base);
      int shards = papDescShards();
      for (int k = 0; k < shards; k++) {
        cb.aload(0);
        cb.aload(base);
        cb.invokevirtual(thisClass, "initPapDescs$" + k, MT_INIT_PAP_DESCS);
      }
      cb.aload(0);
      cb.aload(base);
      cb.putfield(thisClass, "papDescriptors", CD_INFO_ARR);
    }
    if (!papRepLayouts.isEmpty()) {
      int repBase = base + (papDescNames.isEmpty() ? 0 : 1);
      cb.ldc(papRepLayouts.size());
      cb.anewarray(CD_BYTE_ARR);
      cb.astore(repBase);
      int shards = papRepShards();
      for (int k = 0; k < shards; k++) {
        cb.aload(0);
        cb.aload(repBase);
        cb.invokevirtual(thisClass, "initPapReps$" + k, MT_INIT_PAP_REPS);
      }
      cb.aload(0);
      cb.aload(repBase);
      cb.putfield(thisClass, "papRepTemplates", CD_BYTE_ARR_ARR);
    }
  }

  /** Load the shared empty words array instead of allocating one. */
  private void loadEmptyWords(CodeBuilder cb) {
    cb.aload(0);
    cb.getfield(thisClass, "emptyWords", CD_long.arrayType());
  }

  /** Load the shared empty refs array instead of allocating one. */
  private void loadEmptyRefs(CodeBuilder cb) {
    cb.aload(0);
    cb.getfield(thisClass, "emptyRefs", CD_OBJECT_ARR);
  }

  /** Load the shared empty argReps array instead of allocating one. */
  private void loadEmptyReps(CodeBuilder cb) {
    cb.aload(0);
    cb.getfield(thisClass, "emptyReps",
        java.lang.constant.ConstantDescs.CD_byte.arrayType());
  }

  /**
   * Wave 10-4 PAP hoisting: index of the deduplicated descriptor for {@code
   * name}, registering it on first use (emission order, deterministic).
   */
  private int papDescriptorIndex(String name) {
    Integer i = papDescIndex.get(name);
    if (i == null) {
      i = papDescNames.size();
      papDescNames.add(name);
      papDescIndex.put(name, i);
    }
    return i;
  }

  /**
   * Wave 10-4 PAP hoisting: index of the deduplicated {@code argReps}
   * template for {@code reps} (lane order, {@link Abi#REP_REF}/{@link
   * Abi#REP_INT} bytes), registering it on first use.
   */
  private int papRepIndexFor(List<Byte> reps) {
    StringBuilder key = new StringBuilder(reps.size());
    byte[] layout = new byte[reps.size()];
    for (int i = 0; i < reps.size(); i++) {
      layout[i] = reps.get(i);
      key.append((char) ('0' + reps.get(i)));
    }
    String k = key.toString();
    Integer i = papRepIndex.get(k);
    if (i == null) {
      i = papRepLayouts.size();
      papRepLayouts.add(layout);
      papRepIndex.put(k, i);
    }
    return i;
  }

  /** Load the hoisted PAP descriptor {@code papDescriptors[idx]} from {@code this}. */
  private void loadPapDescriptor(CodeBuilder cb, int idx) {
    cb.aload(0);
    cb.getfield(thisClass, "papDescriptors", CD_INFO_ARR);
    cb.ldc(idx);
    cb.aaload();
  }

  /** Load the hoisted {@code argReps} template {@code papRepTemplates[idx]} from {@code this}. */
  private void loadPapRepTemplate(CodeBuilder cb, int idx) {
    cb.aload(0);
    cb.getfield(thisClass, "papRepTemplates", CD_BYTE_ARR_ARR);
    cb.ldc(idx);
    cb.aaload();
  }

  /**
   * Fill one {@code papDescriptors[i]} entry (the canonical {@link
   * ghcjvm.rts.Pap} descriptor for that name) from the array on the stack.
   */
  private void emitPapDescriptorAt(CodeBuilder cb, int i) {
    cb.ldc(i);
    cb.ldc(papDescNames.get(i));
    cb.invokestatic(CD_PAP, "descriptor", MT_PAP_DESCRIPTOR);
    cb.aastore();
  }

  /** Fill one {@code papRepTemplates[i]} entry from the array on the stack. */
  private void emitPapRepAt(CodeBuilder cb, int i) {
    byte[] layout = papRepLayouts.get(i);
    cb.ldc(i);
    cb.ldc(layout.length);
    cb.newarray(java.lang.classfile.TypeKind.BYTE);
    for (int j = 0; j < layout.length; j++) {
      cb.dup();
      cb.ldc(j);
      cb.ldc((int) layout[j]);
      cb.bastore();
    }
    cb.aastore();
  }

  /** Fills {@code papDescriptors} entries for {@code [lo, hi)} (shard helper). */
  private void initPapDescsShard(ClassBuilder clb, int shard, int lo, int hi) {
    clb.withMethodBody("initPapDescs$" + shard, MT_INIT_PAP_DESCS, ClassFile.ACC_PRIVATE, cb -> {
      for (int i = lo; i < hi; i++) {
        cb.aload(1); // papDescriptors array parameter
        emitPapDescriptorAt(cb, i);
      }
      cb.return_();
    });
  }

  /** Fills {@code papRepTemplates} entries for {@code [lo, hi)} (shard helper). */
  private void initPapRepsShard(ClassBuilder clb, int shard, int lo, int hi) {
    clb.withMethodBody("initPapReps$" + shard, MT_INIT_PAP_REPS, ClassFile.ACC_PRIVATE, cb -> {
      for (int i = lo; i < hi; i++) {
        cb.aload(1); // papRepTemplates array parameter
        emitPapRepAt(cb, i);
      }
      cb.return_();
    });
  }

  /**
   * Wave 10-4 P2: dynamic shard ranges {@code [lo, hi)} over PAP table
   * entries, bounded by the cumulative worst-case byte budget ({@link
   * #PAP_SHARD_BYTES}) and the legacy entry cap ({@link #PAP_SHARD_ENTRIES}),
   * whichever binds first. A fixed 256-entry chunk overestimates small
   * entries and underestimates wide ones: 256 distinct 32-argument rep
   * layouts cost {@code 256 * (16 + 8*32) = 69,632} worst-case bytes in one
   * shard, over the method cap. The per-entry models match {@link
   * #checkShardPlan}: 16 bytes per descriptor entry, {@code 16 + 8 * len}
   * per rep entry, plus the 64-byte method estimate headroom that {@link
   * ClassLimits#requireShardEstimate} adds. A single over-budget entry still
   * emits alone (the exact post-build backstop measures it).
   */
  private List<int[]> papDescRanges() {
    List<int[]> out = new ArrayList<>();
    int n = papDescNames.size();
    int lo = 0;
    while (lo < n) {
      int hi = lo;
      long acc = 64;
      while (hi < n && hi - lo < PAP_SHARD_ENTRIES && acc + 16 <= PAP_SHARD_BYTES) {
        acc += 16;
        hi++;
      }
      if (hi == lo) {
        hi = lo + 1;
      }
      out.add(new int[] {lo, hi});
      lo = hi;
    }
    return out;
  }

  private List<int[]> papRepRanges() {
    List<int[]> out = new ArrayList<>();
    int n = papRepLayouts.size();
    int lo = 0;
    while (lo < n) {
      int hi = lo;
      long acc = 64;
      while (hi < n && hi - lo < PAP_SHARD_ENTRIES) {
        long entry = 16L + 8L * papRepLayouts.get(hi).length;
        if (hi > lo && acc + entry > PAP_SHARD_BYTES) {
          break;
        }
        acc += entry;
        hi++;
      }
      if (hi == lo) {
        hi = lo + 1;
      }
      out.add(new int[] {lo, hi});
      lo = hi;
    }
    return out;
  }

  /** PAP helper shard counts (0 when the table is empty: no field, no helper). */
  private int papDescShards() {
    return papDescRanges().size();
  }

  private int papRepShards() {
    return papRepRanges().size();
  }

  /**
   * Shared per-block {@code Info} fill (CS1-1): the single-shape {@code <init>}
   * and the {@code initInfos$k} shard helpers build every entry through this
   * one method, so the two shapes cannot diverge again. Stack on entry
   * {@code [..., arrayRef]} (the caller pushes the array with {@code dup} or
   * {@code aload}); on exit {@code [...]}. FUNCTION kinds use the
   * explicit-arity overload (ADR 0018 §8, R-6); every other kind uses the
   * lanes-sum default. Any change to this sequence must update
   * {@link ClassLimits#INIT_BYTES_PER_BLOCK_MAX} (derived from this emitter
   * by {@code CompilerAbiCheck}, not merely pinned).
   */
  static void emitBlockInfo(CodeBuilder cb, BlockSpec b) {
    if (b.kind == Abi.THUNK) {
      emitThunkBlockInfo(cb, b);
      return;
    }
    cb.ldc(b.label);
    cb.aload(0);
    cb.ldc(b.label);
    cb.ldc(b.kind);
    cb.ldc(b.name);
    cb.ldc(b.wordArgs);
    cb.ldc(b.refArgs);
    if (b.kind == Abi.FUNCTION) {
      // S1 (ADR 0018 §8, R-6): every FUNCTION Info carries its explicit
      // formal arity; the lanes-sum default is test-only.
      cb.ldc(b.formalArity);
      cb.ldc(b.wordSlots);
      cb.ldc(b.refSlots);
      cb.invokestatic(CD_INFO, "blockWithFormal", MT_INFO_BLOCK_WITH_FORMAL);
    } else {
      cb.ldc(b.wordSlots);
      cb.ldc(b.refSlots);
      cb.invokestatic(CD_INFO, "block", MT_INFO_BLOCK);
    }
    cb.aastore();
  }

  /**
   * THUNK/PAP seam: THUNK descriptors build through {@code
   * Info.thunkBlock} with the per-site proof bit. Same 8-constant fill
   * shape as the generic path (the kind constant is replaced by the
   * proof bit), so the derived per-block bound is unchanged.
   */
  private static void emitThunkBlockInfo(CodeBuilder cb, BlockSpec b) {
    cb.ldc(b.label);
    cb.aload(0);
    cb.ldc(b.label);
    cb.ldc(b.name);
    cb.ldc(b.wordArgs);
    cb.ldc(b.refArgs);
    cb.ldc(b.wordSlots);
    cb.ldc(b.refSlots);
    cb.ldc(b.captureWordsFullWidth ? 1 : 0);
    cb.invokestatic(CD_INFO, "thunkBlock", MT_INFO_THUNK_BLOCK);
    cb.aastore();
  }

  /** Fills {@code infos} entries for blocks {@code [lo, hi)} (shard helper). */
  private void initInfosShard(ClassBuilder clb, int shard, int lo, int hi) {
    clb.withMethodBody("initInfos$" + shard, MT_INIT_INFOS, ClassFile.ACC_PRIVATE, cb -> {
      for (int i = lo; i < hi; i++) {
        BlockSpec b = blocks.get(i);
        cb.aload(1); // infos array parameter
        emitBlockInfo(cb, b);
      }
      cb.return_();
    });
  }

  /** Registers the CAF entries assigned to one shard (shard helper). */
  private void fillCafsShard(ClassBuilder clb, int shard, List<Map.Entry<String, Integer>> entries) {
    clb.withMethodBody("fillCafs$" + shard, MT_FILL_CAF, ClassFile.ACC_PRIVATE, cb -> {
      for (Map.Entry<String, Integer> e : entries) {
        Integer index = statics.get(e.getKey());
        if (index == null) {
          continue;
        }
        cb.aload(1); // statics parameter
        cb.ldc(index);
        cb.getstatic(CD_CAF_REGISTRY, "RUNTIME", CD_CAF_REGISTRY);
        cb.ldc(doc.module() + "." + e.getKey());
        cb.aload(0);
        cb.getfield(thisClass, "infos", CD_INFO_ARR);
        cb.ldc(e.getValue());
        cb.aaload();
        cb.invokestatic(CD_THUNK, "cafThunk", MT_THUNK_CAF);
        cb.invokevirtual(CD_CAF_REGISTRY, "putIfAbsent", MT_CAF_PUT);
        cb.aastore();
      }
      cb.return_();
    });
  }

  /**
   * CAF entries per {@code <init>} shard, by the shard holding the entry's block
   * label. Only entries with a statics slot emit code; empty shards emit no
   * helper and no call. Label order is deterministic, so the partition is.
   *
   * <p>D-087: computed once after block emission finishes and reused across
   * {@link #checkShardPlan}, {@link #emitShardHelpers}, and
   * {@link #constructorSharded}.
   */
  private List<List<Map.Entry<String, Integer>>> cafShards() {
    if (cachedCafShards != null) {
      return cachedCafShards;
    }
    return computeCafShards();
  }

  private List<List<Map.Entry<String, Integer>>> computeCafShards() {
    int shards = ClassLimits.shardCount(blocks.size(), ClassLimits.SHARD_BLOCKS);
    List<List<Map.Entry<String, Integer>>> out = new ArrayList<>();
    for (int k = 0; k < shards; k++) {
      out.add(new ArrayList<>());
    }
    for (Map.Entry<String, Integer> e : cafLabels.entrySet()) {
      if (statics.get(e.getKey()) == null) {
        continue;
      }
      out.get(e.getValue() / ClassLimits.SHARD_BLOCKS).add(e);
    }
    return out;
  }

  private void run(ClassBuilder clb) {
    if (blocks.size() > ClassLimits.RUN_SHARD_BLOCKS) {
      runSharded(clb);
    } else {
      runSingle(clb);
    }
  }

  private void runSingle(ClassBuilder clb) {
    MethodTypeDesc mt = MethodTypeDesc.of(CD_int, CD_int, CD_FIBER);
    clb.withMethodBody("run", mt, ClassFile.ACC_PUBLIC, cb -> {
      // Single-dispatch shape (OPT-02 reverted): every block returns its
      // status to Dispatcher.runInner, which owns the block-boundary
      // async/delivery checks (INV-RTS-002: deferredAsync, pending async,
      // capability inbox drain). No in-method re-dispatch loop.
      Label bad = cb.newLabel();
      List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
      List<Label> targets = new ArrayList<>();
      for (BlockSpec b : blocks) {
        if (b.bodyless) {
          // Wave 22C (ISO-03b): a bodyless label dispatches to the same
          // fault as an unknown label; no case body, no method reference.
          cases.add(java.lang.classfile.instruction.SwitchCase.of(b.label, bad));
          continue;
        }
        Label l = cb.newLabel();
        targets.add(l);
        cases.add(java.lang.classfile.instruction.SwitchCase.of(b.label, l));
      }
      cb.iload(1);
      if (blocks.isEmpty()) {
        cb.pop();
        cb.goto_(bad);
      } else {
        cb.tableswitch(0, blocks.size() - 1, bad, cases);
      }
      int t = 0;
      for (int i = 0; i < blocks.size(); i++) {
        if (blocks.get(i).bodyless) {
          continue;
        }
        cb.labelBinding(targets.get(t++));
        cb.aload(0);
        cb.aload(2);
        cb.invokevirtual(thisClass, "b" + blocks.get(i).label, MT_BLOCK);
        cb.ireturn();
      }
      cb.labelBinding(bad);
      cb.aload(2);
      cb.ldc("no block with this label");
      cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
      cb.ireturn();
    });
  }

  /**
   * Sharded {@code run}: same signature, but an if-chain dispatcher over
   * {@code runRange$k} helpers (S1 micro-decision for note Q3: an if-chain over
   * absolute ranges, no quotient switch, no base subtraction). Reaching the
   * last shard means the label is at/above its base; its tableswitch default
   * faults for every label outside its range, so negative, past-end, and
   * in-shard out-of-range labels all fault exactly like the single shape.
   */
  private void runSharded(ClassBuilder clb) {
    int n = blocks.size();
    int shards = ClassLimits.shardCount(n, ClassLimits.RUN_SHARD_BLOCKS);
    MethodTypeDesc mt = MethodTypeDesc.of(CD_int, CD_int, CD_FIBER);
    clb.withMethodBody("run", mt, ClassFile.ACC_PUBLIC, cb -> {
      // Single-dispatch shape (OPT-02 reverted): each shard helper returns
      // its status to Dispatcher.runInner, which owns the block-boundary
      // async/delivery checks (INV-RTS-002). No in-method re-dispatch loop.
      // OPT-09: at 4+ shards dispatch on the quotient (label / RUN_SHARD_BLOCKS)
      // via tableswitch; negative labels fault (Java -1 / 250 == 0 would
      // otherwise hit shard 0).
      if (shards >= 4) {
        Label bad = cb.newLabel();
        cb.iload(1);
        cb.iflt(bad);
        cb.iload(1);
        cb.ldc(ClassLimits.RUN_SHARD_BLOCKS);
        cb.idiv();
        List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
        List<Label> targets = new ArrayList<>();
        for (int k = 0; k < shards; k++) {
          Label t = cb.newLabel();
          targets.add(t);
          cases.add(java.lang.classfile.instruction.SwitchCase.of(k, t));
        }
        cb.tableswitch(0, shards - 1, bad, cases);
        for (int k = 0; k < shards; k++) {
          cb.labelBinding(targets.get(k));
          cb.aload(0);
          cb.iload(1);
          cb.aload(2);
          cb.invokevirtual(thisClass, "runRange$" + k, MT_RUN_RANGE);
          cb.ireturn();
        }
        cb.labelBinding(bad);
        cb.aload(2);
        cb.ldc("no block with this label");
        cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
        cb.ireturn();
        return;
      }
      for (int k = 0; k < shards - 1; k++) {
        Label next = cb.newLabel();
        cb.iload(1);
        cb.ldc((k + 1) * ClassLimits.RUN_SHARD_BLOCKS);
        cb.if_icmpge(next);
        cb.aload(0);
        cb.iload(1);
        cb.aload(2);
        cb.invokevirtual(thisClass, "runRange$" + k, MT_RUN_RANGE);
        cb.ireturn();
        cb.labelBinding(next);
      }
      cb.aload(0);
      cb.iload(1);
      cb.aload(2);
      cb.invokevirtual(thisClass, "runRange$" + (shards - 1), MT_RUN_RANGE);
      cb.ireturn();
    });
  }

  /** Dispatches labels in one shard's range (shard helper). */
  private void runRangeShard(ClassBuilder clb, int shard, int lo, int hi) {
    MethodTypeDesc mt = MethodTypeDesc.of(CD_int, CD_int, CD_FIBER);
    clb.withMethodBody("runRange$" + shard, mt, ClassFile.ACC_PRIVATE, cb -> {
      Label bad = cb.newLabel();
      List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
      List<Label> targets = new ArrayList<>();
      for (int i = lo; i < hi; i++) {
        BlockSpec b = blocks.get(i);
        if (b.bodyless) {
          // Wave 22C (ISO-03b): a bodyless label dispatches to the same
          // fault as an unknown label; no case body, no method reference.
          cases.add(java.lang.classfile.instruction.SwitchCase.of(b.label, bad));
          continue;
        }
        Label l = cb.newLabel();
        targets.add(l);
        cases.add(java.lang.classfile.instruction.SwitchCase.of(b.label, l));
      }
      cb.iload(1);
      cb.tableswitch(blocks.get(lo).label, blocks.get(hi - 1).label, bad, cases);
      int t = lo;
      for (int j = 0; j < targets.size(); j++) {
        while (blocks.get(t).bodyless) {
          t++;
        }
        cb.labelBinding(targets.get(j));
        cb.aload(0);
        cb.aload(2);
        cb.invokevirtual(thisClass, "b" + blocks.get(t).label, MT_BLOCK);
        cb.ireturn();
        t++;
      }
      cb.labelBinding(bad);
      cb.aload(2);
      cb.ldc("no block with this label");
      cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
      cb.ireturn();
    });
  }

  /** Emits the shard helpers for the final block list (no-shard fast path: none). */
  private void emitShardHelpers(ClassBuilder clb) {
    int n = blocks.size();
    if (needsShardedInit()) {
      int shards = ClassLimits.shardCount(n, ClassLimits.SHARD_BLOCKS);
      for (int k = 0; k < shards; k++) {
        int lo = k * ClassLimits.SHARD_BLOCKS;
        int hi = Math.min(lo + ClassLimits.SHARD_BLOCKS, n);
        initInfosShard(clb, k, lo, hi);
      }
      List<List<Map.Entry<String, Integer>>> cafs = cafShards();
      for (int k = 0; k < shards; k++) {
        if (!cafs.get(k).isEmpty()) {
          fillCafsShard(clb, k, cafs.get(k));
        }
      }
    }
    // Wave 10-4: PAP site helpers always run through shards (even one), so
    // <init> stays a small dispatcher no matter how many PAP sites exist.
    List<int[]> descRanges = papDescRanges();
    for (int k = 0; k < descRanges.size(); k++) {
      initPapDescsShard(clb, k, descRanges.get(k)[0], descRanges.get(k)[1]);
    }
    List<int[]> repRanges = papRepRanges();
    for (int k = 0; k < repRanges.size(); k++) {
      initPapRepsShard(clb, k, repRanges.get(k)[0], repRanges.get(k)[1]);
    }
    if (n > ClassLimits.RUN_SHARD_BLOCKS) {
      int runShards = ClassLimits.shardCount(n, ClassLimits.RUN_SHARD_BLOCKS);
      for (int k = 0; k < runShards; k++) {
        int lo = k * ClassLimits.RUN_SHARD_BLOCKS;
        int hi = Math.min(lo + ClassLimits.RUN_SHARD_BLOCKS, n);
        runRangeShard(clb, k, lo, hi);
      }
    }
  }

  /**
   * Worst-case estimate for every shard plus the exact method count, on the
   * final block list. Refuses (ownerless) instead of emitting over the bound.
   */
  private void checkShardPlan() throws Failure {
    int n = blocks.size();
    int helpers = 0;
    if (needsShardedInit()) {
      int shards = ClassLimits.shardCount(n, ClassLimits.SHARD_BLOCKS);
      for (int k = 0; k < shards; k++) {
        int lo = k * ClassLimits.SHARD_BLOCKS;
        int entries = Math.min(lo + ClassLimits.SHARD_BLOCKS, n) - lo;
        ClassLimits.requireShardEstimate(null, "initInfos$" + k, entries, ClassLimits.INIT_BYTES_PER_BLOCK_MAX);
      }
      helpers += shards;
      for (List<Map.Entry<String, Integer>> shard : cafShards()) {
        if (shard.isEmpty()) {
          continue;
        }
        ClassLimits.requireShardEstimate(null, "fillCafs", shard.size(), ClassLimits.CAF_BYTES_PER_ENTRY_MAX);
        helpers += 1;
      }
    }
    // Wave 10-4 P2: PAP helpers (always sharded, even one shard) follow the
    // same dynamic ranges the emitter uses. The per-shard estimate is the
    // exact cumulative worst-case bytes (rounded up to a per-entry rate so
    // the estimate shape stays (entries, bytesPerEntry)): descriptor entries
    // cost 16 bytes each, rep entries cost 16 + 8 * len. The post-build size
    // backstop still measures every helper exactly.
    List<int[]> descRanges = papDescRanges();
    for (int k = 0; k < descRanges.size(); k++) {
      int entries = descRanges.get(k)[1] - descRanges.get(k)[0];
      ClassLimits.requireShardEstimate(null, "initPapDescs$" + k, entries, 16);
    }
    helpers += descRanges.size();
    List<int[]> repRanges = papRepRanges();
    for (int k = 0; k < repRanges.size(); k++) {
      int lo = repRanges.get(k)[0];
      int hi = repRanges.get(k)[1];
      long total = 0;
      for (int i = lo; i < hi; i++) {
        total += 16L + 8L * papRepLayouts.get(i).length;
      }
      int count = hi - lo;
      int perEntry = (int) ((total + count - 1) / count);
      ClassLimits.requireShardEstimate(null, "initPapReps$" + k, count, perEntry);
    }
    helpers += repRanges.size();
    if (n > ClassLimits.RUN_SHARD_BLOCKS) {
      int runShards = ClassLimits.shardCount(n, ClassLimits.RUN_SHARD_BLOCKS);
      for (int k = 0; k < runShards; k++) {
        int lo = k * ClassLimits.RUN_SHARD_BLOCKS;
        int entries = Math.min(lo + ClassLimits.RUN_SHARD_BLOCKS, n) - lo;
        ClassLimits.requireShardEstimate(null, "runRange$" + k, entries, ClassLimits.RUN_BYTES_PER_BLOCK_MAX);
      }
      helpers += runShards;
    }
    ClassLimits.requireMethodCount(null, n + 3 + helpers);
  }

  /**
   * Post-build assertion (fail-closed, not a refusal): measures every emitted
   * method's {@code code_length} and applies the JVMS cap, the 60 KiB shard
   * backstop for {@code initInfos$k}/{@code fillCafs$k}/{@code
   * initPapDescs$k}/{@code initPapReps$k} helpers, and the Stage-2 footprint
   * trigger. Emission drift fails here with an attributed diagnostic instead
   * of a bare JDK throw.
   */
  private void assertBuiltSizes(byte[] bytes) throws Failure {
    try {
      int methods = 0;
      for (MethodModel method : ClassFile.of().parse(bytes).methods()) {
        methods++;
        String name = method.methodName().stringValue();
        Optional<CodeModel> code = method.code();
        if (code.isEmpty()) {
          continue;
        }
        if (!(code.get() instanceof CodeAttribute attr)) {
          throw new Failure(className + ": <module>: cannot measure code length of " + name);
        }
        int length = attr.codeLength();
        try {
          if (name.startsWith("initInfos$") || name.startsWith("fillCafs$")
              || name.startsWith("initPapDescs$") || name.startsWith("initPapReps$")) {
            ClassLimits.requireShardCode(null, name, length);
          } else {
            ClassLimits.requireMethodCode(null, length);
          }
        } catch (Failure f) {
          throw new Failure(className + ": " + f.getMessage());
        }
      }
      try {
        ClassLimits.requireStage1Footprint(null, estimatePoolEntries(bytes), methods);
      } catch (Failure f) {
        throw new Failure(className + ": " + f.getMessage());
      }
    } catch (IllegalArgumentException e) {
      throw new Failure(className + ": <module>: built class does not parse: " + e.getMessage());
    }
  }

  private BlockSpec newBlock(int kind, String name) {
    return newBlock(kind, name, owner);
  }

  /**
   * A block explicitly owned by the given binding, independent of the
   * mutable {@link #owner} cursor (v1.11 fix 4: the frame resume block
   * is owned by the admitted caller, never by whatever binding the
   * cursor last visited).
   */
  private BlockSpec newBlock(int kind, String name, Ident owner) {
    BlockSpec b = new BlockSpec(blocks.size(), kind, name, owner);
    blocks.add(b);
    return b;
  }

  // =========================================================== entry blocks

  /**
   * W11-1: whether a substitution lane replaces this entry in the second pass
   * (worker, plan, frame, or collection member). Mirrors the second-pass
   * selection exactly; used by the first pass so the {@code $direct} gate is
   * order-independent.
   */
  private boolean substituted(Ident id) {
    if (planSel != null && PlanBridge.matches(planSel, id)) {
      return true;
    }
    if (frameSel != null && FrameBridge.matches(frameSel, id)) {
      return true;
    }
    if (collectionSel != null && PlanCollectionBridge.memberFor(collectionSel, id) != null) {
      return true;
    }
    return workerSub != null && WorkerBridge.matches(workerSub, id);
  }

  /**
   * W17-3: SCC supermethod candidates: same-module admitted non-thunk
   * FUNCTIONs that keep a scalar {@code $direct} entry (the forwarder
   * target), minus every substitution lane. Keyed by binding key in
   * document order; {@link SccSupermethodLowering} sorts internally so
   * plans are deterministic.
   */
  private Map<String, Closure> sccCandidates() {
    Map<String, Closure> out = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (!(b.rhs() instanceof Closure cl) || Admission.isThunkShape(cl)) {
            continue;
          }
          Integer lab = entryLabel.get(b.binder().id().key());
          if (lab == null) {
            continue;
          }
          BlockSpec spec = blocks.get(lab);
          if (spec.kind != Abi.FUNCTION || !spec.directCapable) {
            continue;
          }
          if (substituted(b.binder().id())) {
            continue;
          }
          // W17-HF2: never swallow a $pure/$pureRec function into scc$<id>.
          // $pureRec mutual/self recursion (tak-style SCCs) and called $pure
          // leaves keep their worker bodies and direct entries; SCC
          // supermethods own only the allocating/stateful remainder.
          PureWorkerLowering.Verdict pv = pureVerdicts.getOrDefault(b.binder().id().key(),
              PureWorkerLowering.Verdict.NONE);
          if (pv.pureRec()) {
            continue;
          }
          if (pv.leaf() && pv.pureSig() && pureCalled.contains(b.binder().id().key())) {
            continue;
          }
          // W23: never swallow an emitted multi-result worker's $direct
          // entry either (the entry is the eager fallback target; the
          // $unboxed sibling is independent of it). Multi-recursion is
          // already excluded by the pureRec() gate above. A $direct-backed
          // wrapper keeps its $direct entry for the same reason.
          BlockSpec bs = blocks.get(entryLabel.get(b.binder().id().key()));
          if ((pv.unboxed() && unboxedEmitted(b.binder().id().key()))
              || (bs != null && bs.directUnboxedBody)) {
            continue;
          }
          out.put(b.binder().id().key(), cl);
        }
      }
    }
    return out;
  }

  /**
   * W17-3: replace admitted members' {@code $direct} bodies with
   * three-line forwarders into their {@code scc$<id>} plan. Signatures are
   * untouched, so {@code Pap}s, {@code Info.invokeDirect*} trampolines,
   * {@code runDirect*} overrides, and {@code Dispatcher} resume keep
   * working with zero RTS ABI changes. Runs after the second pass (entries
   * exist) and before {@code buildClass} (which emits the swapped bodies).
   */
  private void swapSccForwarders() {
    for (SccSupermethodLowering.Plan plan : sccPlans) {
      for (int i = 0; i < plan.members().size(); i++) {
        SccSupermethodLowering.Member member = plan.members().get(i);
        Integer lab = entryLabel.get(member.key());
        if (lab == null) {
          continue;
        }
        BlockSpec spec = blocks.get(lab);
        if (spec.kind != Abi.FUNCTION || spec.directBody == null) {
          continue;
        }
        final int idx = i;
        final int mw = spec.directWords;
        final int mr = spec.directRefs;
        spec.directBody = cb -> guarded(() -> SccSupermethodLowering.emitForwarder(
            cb, thisClass, plan, idx, mw, mr));
      }
    }
  }

  /** Method type of a scalar {@code $direct} entry: {@code (Fiber, words.., refs..) -> int}. */
  private static MethodTypeDesc directMt(int words, int refs) {
    ClassDesc[] params = new ClassDesc[1 + words + refs];
    params[0] = CD_FIBER;
    for (int i = 0; i < words; i++) {
      params[1 + i] = CD_long;
    }
    for (int i = 0; i < refs; i++) {
      params[1 + words + i] = CD_Object;
    }
    return MethodTypeDesc.of(CD_int, params);
  }

  /**
   * W12-4: scalar lane shapes with a {@code Code.runDirect*} override and a
   * matching {@code Info.invokeDirect*} trampoline: {@code (words, refs)}.
   * Each entry is {@code (Fiber, long * words, Object * refs) -> int}; the
   * label rides the int slot beside the fiber. Shapes outside this table
   * (wider lanes) keep the register path.
   */
  private static final int[][] RUN_DIRECT_SHAPES = {
    {0, 0}, {1, 0}, {2, 0}, {3, 0}, {0, 1}, {0, 2}, {0, 3}, {1, 1}, {2, 1}, {1, 2},
  };

  /**
   * W13-4: 2-lane {@code Addr#} shapes with a {@code Code.runDirectAddr*}
   * override and a matching {@code b<N>$addr2} worker: {@code (addresses,
   * words)} where addresses is 1-2 and words is 0-1.
   */
  private static final int[][] RUN_DIRECT_ADDR_SHAPES = {
    {1, 0}, {2, 0}, {1, 1}, {2, 1},
  };

  /**
   * Wave 22A (ISO-02a) eligibility, Wave 22C-refined: a known
   * cross-function tail call may go direct only when the callee has a
   * scalar {@code $direct} entry of the exact call shape. Same-module
   * targets need a direct-capable FUNCTION block with matching lanes;
   * cross-module targets need a scalar {@code RUN_DIRECT_SHAPES} lane
   * count (the callee's own {@code runDirect*} override runs its {@code
   * $direct} entry, or the {@code Code} fallback materializes the
   * registers — one bounded Java frame either way). Anything else keeps
   * the exact bounce path.
   *
   * <p>Wave 22C (ISO-02a): self-tail calls ({@code callerKey} names the
   * callee) are excluded: self-recursive tail calls that loop lowering
   * did not divert keep their dedicated loop/backedge handling instead
   * of consuming budget and bouncing every {@code tailBudget}
   * iterations. A null {@code callerKey} (unknown enclosing function) is
   * fail-open.
   */
  private boolean boundedTailEligible(
      Ident f, Closure callee, List<Val> vals, boolean own, String callerKey) {
    if (own && callerKey != null && callerKey.equals(f.key())) {
      return false;
    }
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    if (own) {
      Integer lab = entryLabel.get(f.key());
      if (lab == null || lab < 0 || lab >= blocks.size()) {
        return false;
      }
      BlockSpec target = blocks.get(lab);
      return target.kind == Abi.FUNCTION && target.directCapable
          && nw == target.wordArgs && nr == target.refArgs;
    }
    for (int[] shape : RUN_DIRECT_SHAPES) {
      if (shape[0] == nw && shape[1] == nr) {
        return true;
      }
    }
    return false;
  }

  /**
   * Wave 22C (ISO-02a): leaf-tail callee set. A same-module FUNCTION is a
   * leaf when its {@code $direct} body contains no tail-position {@code
   * App} anywhere — the top body or any nested thunk/closure body, which
   * the emitter also compiles with a tail continuation (a scrutinee call
   * is non-tail and never chains, so only the alternatives and let
   * bodies/closures count). Substituted bodies (emitted as workers, not
   * the scanned JSTG) and {@code $pureRec} members are excluded
   * fail-closed.
   */
  private Set<String> computeLeafTailCallees() {
    Set<String> out = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup g)) {
        continue;
      }
      for (Bind b : g.binds()) {
        if (!(b.rhs() instanceof Closure cl)) {
          continue;
        }
        String key = b.binder().id().key();
        if (!topFns.containsKey(key)) {
          // THUNK/CAF/refused: never a direct-capable FUNCTION callee.
          continue;
        }
        PureWorkerLowering.Verdict pv =
            pureVerdicts.getOrDefault(key, PureWorkerLowering.Verdict.NONE);
        if (pv.pureRec()) {
          continue;
        }
        if (substituted(b.binder().id())) {
          // Worker/plan/frame/collection bridges emit a worker body, not
          // the scanned JSTG: exclude fail-closed.
          continue;
        }
        Set<String> bound = new HashSet<>();
        for (Binder a : cl.args()) {
          bound.add(a.id().key());
        }
        if (hasTailCall(cl.body(), true, bound)) {
          continue;
        }
        out.add(key);
      }
    }
    return out;
  }

  /**
   * True when {@code e} contains a static tail call: a tail-position
   * {@code App} whose function is not locally bound (formals, case/alt
   * binders, let binders, and nested closure formals are tracked in
   * {@code bound}). A locally bound variable in tail position enters a
   * heap value (never a {@code $direct} link: the bounded path requires
   * an admitted top-level entry), so only free references can chain;
   * unknown free references (imports) count fail-closed. Covered
   * positions: the expression itself (when {@code tail}), any
   * case-alternative RHS, any let body, and any nested closure body
   * (thunk bodies compile with a tail continuation). Scrutinees and call
   * arguments are non-tail.
   */
  private static boolean hasTailCall(Expr e, boolean tail, Set<String> bound) {
    if (e == null) {
      return false;
    }
    switch (e) {
      case App app -> {
        return tail && !bound.contains(app.fun().key());
      }
      case LitE ignored -> {
        return false;
      }
      case ConE ignored -> {
        return false;
      }
      case OpE ignored -> {
        return false;
      }
      case TickE t -> {
        return hasTailCall(t.body(), tail, bound);
      }
      case CaseE c -> {
        for (Alt alt : c.alts()) {
          Set<String> inner = new HashSet<>(bound);
          if (c.binder() != null) {
            inner.add(c.binder().id().key());
          }
          for (Binder b : alt.binders()) {
            inner.add(b.id().key());
          }
          if (hasTailCall(alt.rhs(), tail, inner)) {
            return true;
          }
        }
        return false;
      }
      case LetE l -> {
        // Body scope: all bound binders (both rec and non-rec). Binding
        // bodies see siblings only in a rec group (non-rec STG scopes
        // each rhs over the outer scope alone).
        Set<String> bodyBound = new HashSet<>(bound);
        for (Bind b : l.binds()) {
          bodyBound.add(b.binder().id().key());
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            Set<String> nested = new HashSet<>(l.rec() ? bodyBound : bound);
            for (Binder a : cl.args()) {
              nested.add(a.id().key());
            }
            if (hasTailCall(cl.body(), true, nested)) {
              return true;
            }
          }
        }
        return hasTailCall(l.body(), tail, bodyBound);
      }
    }
  }

  /**
   * Wave 22A (ISO-03) compiler gate: {@code
   * -Dghcjvm.codegen.singleEntryThunk} (default true). Read here in the
   * compiler process; generated code never names {@code java.lang.System}
   * (the Loader allowlist rejects it).
   */
  static boolean singleEntryThunkEnabled() {
    return SingleEntryThunkLowering.enabled();
  }

  /**
   * Wave 22A (ISO-03) compiler gate: {@code
   * -Dghcjvm.codegen.selectorThunk} and {@code
   * -Dghcjvm.rts.selectorThunk} (both default true).
   */
  static boolean selectorThunkEnabled() {
    return SelectorThunkLowering.enabled();
  }

  /** Whether any directCapable entry has exactly {@code (words, refs)} lanes. */
  private boolean hasDirectShape(int words, int refs) {
    for (BlockSpec b : blocks) {
      if (b.directCapable && b.directWords == words && b.directRefs == refs) {
        return true;
      }
    }
    return false;
  }

  /** The {@code Code.runDirect*} override name for a scalar shape. */
  private static String runDirectName(int words, int refs) {
    if (words == 0 && refs == 0) {
      return "runDirect0";
    }
    if (refs == 0 && words >= 1 && words <= 3) {
      return "runDirectW" + words;
    }
    if (words == 0 && refs >= 1 && refs <= 3) {
      return "runDirectR" + refs;
    }
    if (words == 1 && refs == 1) {
      return "runDirectW1R1";
    }
    if (words == 2 && refs == 1) {
      return "runDirectW2R1";
    }
    if (words == 1 && refs == 2) {
      return "runDirectW1R2";
    }
    throw new IllegalArgumentException("no runDirect shape for " + words + " words, " + refs + " refs");
  }

  /**
   * The {@code Info.invokeDirect*} trampoline name for a scalar shape, or
   * null when the shape has no trampoline (wider lanes keep the register
   * path). Mirrors {@link #runDirectName} exactly.
   */
  static String invokeDirectName(int words, int refs) {
    if (words == 0 && refs == 0) {
      return "invokeDirect0";
    }
    if (refs == 0 && words >= 1 && words <= 3) {
      return "invokeDirectW" + words;
    }
    if (words == 0 && refs >= 1 && refs <= 3) {
      return "invokeDirectR" + refs;
    }
    if (words == 1 && refs == 1) {
      return "invokeDirectW1R1";
    }
    if (words == 2 && refs == 1) {
      return "invokeDirectW2R1";
    }
    if (words == 1 && refs == 2) {
      return "invokeDirectW1R2";
    }
    return null;
  }

  /**
   * W13-4: classify entry formals into a 2-lane {@code Addr#} shape. Returns
   * {@code {nAddr, nWord}} when the formals are exactly 1-2 single-rep
   * {@code Addr#} formals plus at most one single-word formal (void formals
   * skipped, formal order arbitrary), matching one of the four
   * {@code Code.runDirectAddr*} shapes; null otherwise. The 2-lane worker
   * binds the addresses in formal order ({@code o1/t1} is the first
   * {@code Addr#} formal), so the adapter is order-independent.
   */
  static int[] addr2Shape(List<Binder> formals) {
    int nAddr = 0;
    int nWord = 0;
    for (Binder b : formals) {
      if (isVoidFormal(b)) {
        continue;
      }
      List<Rep> reps = b.reps();
      if (reps.size() != 1) {
        return null;
      }
      Rep r = reps.get(0);
      if (r == Rep.ADDR) {
        nAddr++;
      } else if (!r.isRef() && !r.isVoid()) {
        nWord++;
      } else {
        return null;
      }
    }
    if (nWord > 1 || nAddr < 1 || nAddr > 2) {
      return null;
    }
    if (!((nAddr == 1 && nWord == 0) || (nAddr == 2 && nWord == 0)
        || (nAddr == 1 && nWord == 1) || (nAddr == 2 && nWord == 1))) {
      return null;
    }
    return new int[] {nAddr, nWord};
  }

  /** The {@code Code.runDirectAddr*} override name for an (addresses, words) shape. */
  private static String runDirectAddrName(int addrs, int words) {
    if (addrs == 1 && words == 0) {
      return "runDirectAddr";
    }
    if (addrs == 2 && words == 0) {
      return "runDirectAddr2";
    }
    if (addrs == 1 && words == 1) {
      return "runDirectAddrW1";
    }
    if (addrs == 2 && words == 1) {
      return "runDirectAddr2W1";
    }
    throw new IllegalArgumentException("no runDirectAddr shape for " + addrs + " addrs, " + words + " words");
  }

  /** Method type of a {@code Code.runDirectAddr*} override: {@code (int, Fiber, (Object, long) * addrs, long * words) -> int}. */
  private static MethodTypeDesc runDirectAddrMt(int addrs, int words) {
    ClassDesc[] params = new ClassDesc[2 + addrs * 2 + words];
    params[0] = CD_int;
    params[1] = CD_FIBER;
    int i = 2;
    for (int a = 0; a < addrs; a++) {
      params[i++] = CD_Object;
      params[i++] = CD_long;
    }
    for (int w = 0; w < words; w++) {
      params[i++] = CD_long;
    }
    return MethodTypeDesc.of(CD_int, params);
  }

  /** Method type of a {@code b<N>$addr2} worker: {@code (Fiber, (Object, long) * addrs, long * words) -> int}. */
  private static MethodTypeDesc addr2WorkerMt(int addrs, int words) {
    ClassDesc[] params = new ClassDesc[1 + addrs * 2 + words];
    params[0] = CD_FIBER;
    int i = 1;
    for (int a = 0; a < addrs; a++) {
      params[i++] = CD_Object;
      params[i++] = CD_long;
    }
    for (int w = 0; w < words; w++) {
      params[i++] = CD_long;
    }
    return MethodTypeDesc.of(CD_int, params);
  }

  /** Whether any {@code addr2Capable} entry has exactly the (addresses, words) shape. */
  private boolean hasAddr2Shape(int addrs, int words) {
    for (BlockSpec b : blocks) {
      if (b.addr2Capable && b.addr2Addrs == addrs && b.addr2Words == words) {
        return true;
      }
    }
    return false;
  }

  /** Method type of a {@code Code.runDirect*} override: {@code (int, Fiber, words.., refs..) -> int}. */
  private static MethodTypeDesc runDirectMt(int words, int refs) {
    ClassDesc[] params = new ClassDesc[2 + words + refs];
    params[0] = CD_int;
    params[1] = CD_FIBER;
    for (int i = 0; i < words; i++) {
      params[2 + i] = CD_long;
    }
    for (int i = 0; i < refs; i++) {
      params[2 + words + i] = CD_Object;
    }
    return MethodTypeDesc.of(CD_int, params);
  }

  /** Method type of an {@code Info.invokeDirect*} trampoline: {@code (Fiber, words.., refs..) -> int}. */
  static MethodTypeDesc invokeDirectMt(int words, int refs) {
    return directMt(words, refs);
  }

  /**
   * W12-4: emit one {@code Code.runDirect*} override per scalar shape with
   * a directCapable entry. Each override switches on the label into the
   * matching public {@code b<N>$direct} scalar method with zero
   * {@code f.w[]}/{@code f.r[]} traffic; labels without a scalar entry of
   * that shape fall back to {@code super} (register materialization plus
   * {@code run}), so hand-built and wider-lane callees keep working. The
   * dispatcher still owns every block-boundary safe point: these overrides
   * only run when a caller already holds a {@link Fiber#tryEnterDirect}
   * grant, and every other status propagates with the explicit stack
   * intact (INV-STACK-001/002/003 hold by construction: no unique live
   * Haskell state ever sits only in JVM arguments).
   */
  private void emitRunDirectOverrides(ClassBuilder clb) {
    for (int[] shape : RUN_DIRECT_SHAPES) {
      int nw = shape[0];
      int nr = shape[1];
      List<BlockSpec> matching = new ArrayList<>();
      for (BlockSpec b : blocks) {
        if (b.directCapable && b.directWords == nw && b.directRefs == nr) {
          matching.add(b);
        }
      }
      if (matching.isEmpty()) {
        continue;
      }
      String name = runDirectName(nw, nr);
      MethodTypeDesc mt = runDirectMt(nw, nr);
      clb.withMethodBody(name, mt, ClassFile.ACC_PUBLIC, cb -> {
        Label bad = cb.newLabel();
        List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
        List<Label> targets = new ArrayList<>();
        // Labels ascend in block order, so the case list is already sorted
        // as the switch builder requires. The two-argument form derives the
        // range from the cases (same form the case-dispatch switcher uses),
        // so sparse label sets dispatch correctly with the default arm.
        for (BlockSpec b : matching) {
          Label t = cb.newLabel();
          targets.add(t);
          cases.add(java.lang.classfile.instruction.SwitchCase.of(b.label, t));
        }
        cb.iload(1);
        cb.tableswitch(bad, cases);
        for (int i = 0; i < matching.size(); i++) {
          // Per-label arm: (this, fiber, scalars) into b<N>$direct. The
          // label int is the dispatch key, never a call argument.
          cb.labelBinding(targets.get(i));
          cb.aload(0);
          cb.aload(2);
          loadScalars(cb, nw, nr);
          cb.invokevirtual(thisClass, "b" + matching.get(i).label + "$direct", directMt(nw, nr));
          cb.ireturn();
        }
        // Fallback: (this, label, fiber, scalars) into super, which
        // materializes the registers and bounces through run.
        cb.labelBinding(bad);
        cb.aload(0);
        cb.iload(1);
        cb.aload(2);
        loadScalars(cb, nw, nr);
        cb.invokespecial(CD_CODE, name, mt);
        cb.ireturn();
      });
    }
  }

  /**
   * Load the word then reference scalars of a {@code runDirect*} frame.
   * The frame is {@code (int label, Fiber fiber, words.., refs..)}, so the
   * first scalar lives in slot 3. Shared by the per-label arms (which add
   * their own receiver prefix) and the {@code super} fallback.
   */
  private static void loadScalars(CodeBuilder cb, int words, int refs) {
    int s = 3;
    for (int i = 0; i < words; i++) {
      cb.lload(s);
      s += 2;
    }
    for (int i = 0; i < refs; i++) {
      cb.aload(s);
      s += 1;
    }
  }

  /**
   * W13-4: emit one {@code Code.runDirectAddr*} override per 2-lane shape
   * with an {@code addr2Capable} entry. Each override switches on the label
   * into the matching public {@code b<N>$addr2} adapter with zero
   * {@code f.w[]}/{@code f.r[]} traffic; labels without a 2-lane entry of
   * that shape fall back to {@code super} (lane staging plus {@code run}),
   * so hand-built callees keep working. Same safe-point discipline as the
   * scalar overrides: these run only under a {@link Fiber#tryEnterDirect}
   * grant held by the caller.
   */
  private void emitRunDirectAddrOverrides(ClassBuilder clb) {
    for (int[] shape : RUN_DIRECT_ADDR_SHAPES) {
      int na = shape[0];
      int nw = shape[1];
      List<BlockSpec> matching = new ArrayList<>();
      for (BlockSpec b : blocks) {
        if (b.addr2Capable && b.addr2Addrs == na && b.addr2Words == nw) {
          matching.add(b);
        }
      }
      if (matching.isEmpty()) {
        continue;
      }
      String name = runDirectAddrName(na, nw);
      MethodTypeDesc mt = runDirectAddrMt(na, nw);
      clb.withMethodBody(name, mt, ClassFile.ACC_PUBLIC, cb -> {
        Label bad = cb.newLabel();
        List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
        List<Label> targets = new ArrayList<>();
        for (BlockSpec b : matching) {
          Label t = cb.newLabel();
          targets.add(t);
          cases.add(java.lang.classfile.instruction.SwitchCase.of(b.label, t));
        }
        cb.iload(1);
        cb.tableswitch(bad, cases);
        for (int i = 0; i < matching.size(); i++) {
          // Per-label arm: (this, fiber, lanes) into b<N>$addr2. The label
          // int is the dispatch key, never a call argument.
          cb.labelBinding(targets.get(i));
          cb.aload(0);
          cb.aload(2);
          loadAddr2Scalars(cb, na, nw);
          cb.invokevirtual(thisClass, "b" + matching.get(i).label + "$addr2",
              addr2WorkerMt(na, nw));
          cb.ireturn();
        }
        // Fallback: (this, label, fiber, lanes) into super, which stages
        // the lanes into the registers and bounces through run.
        cb.labelBinding(bad);
        cb.aload(0);
        cb.iload(1);
        cb.aload(2);
        loadAddr2Scalars(cb, na, nw);
        cb.invokespecial(CD_CODE, name, mt);
        cb.ireturn();
      });
    }
  }

  /**
   * Load the 2-lane scalars of a {@code runDirectAddr*} frame. The frame is
   * {@code (int label, Fiber fiber, (owner, offset) * addrs, words..)}, so
   * the first scalar lives in slot 3. Shared by the per-label arms (which
   * add their own receiver prefix) and the {@code super} fallback.
   */
  private static void loadAddr2Scalars(CodeBuilder cb, int addrs, int words) {
    int s = 3;
    for (int a = 0; a < addrs; a++) {
      cb.aload(s++);
      cb.lload(s);
      s += 2;
    }
    for (int w = 0; w < words; w++) {
      cb.lload(s);
      s += 2;
    }
  }

  /**
   * W13-4: emit the body of a {@code b<N>$addr2} adapter. The worker takes
   * the entry's addresses as {@code (Object owner, long offset)} lane pairs
   * (then word formals), boxes each pair once via {@code Addr.box} (whose
   * null/pure singleton fast path keeps the steady state allocation-free),
   * and tail-calls the entry's own {@code b<N>$direct} in scalar
   * (words-first) order. The Haskell body is shared verbatim with the
   * boxed paths: no semantic divergence is possible by construction.
   */
  private void emitAddr2Adapter(CodeBuilder cb, BlockSpec b) {
    int addrs = b.addr2Addrs;
    int words = b.addr2Words;
    // Param slots: this=0, fiber=1, then (owner, offset) per address, then words.
    int s = 2;
    int[] owners = new int[addrs];
    int[] offsets = new int[addrs];
    for (int a = 0; a < addrs; a++) {
      owners[a] = s++;
      offsets[a] = s;
      s += 2;
    }
    int[] wordSlots = new int[words];
    for (int w = 0; w < words; w++) {
      wordSlots[w] = s;
      s += 2;
    }
    // Box each lane pair into a scratch ref local past the params.
    int scratch = s;
    for (int a = 0; a < addrs; a++) {
      cb.aload(owners[a]);
      cb.lload(offsets[a]);
      AddrAbiLowering.emitBoxAddr(cb);
      cb.astore(scratch + a);
    }
    // Tail-call the entry's own $direct in scalar (words-first) order.
    cb.aload(0);
    cb.aload(1);
    for (int w = 0; w < words; w++) {
      cb.lload(wordSlots[w]);
    }
    for (int a = 0; a < addrs; a++) {
      cb.aload(scratch + a);
    }
    cb.invokevirtual(thisClass, "b" + b.label + "$direct",
        directMt(b.directWords, b.directRefs));
    cb.ireturn();
  }

  private void entryBlock(Ident fn, Closure cl) {
    entryBlock(fn, cl, null);
  }

  /**
   * Entry block with an optional native-worker substitution. The
   * prologue (formal binding, word/ref loads, loop anchors) is
   * identical in both lanes; only the body tail differs. A
   * non-{@code null} {@code sub} must select exactly this binding
   * (checked by the caller).
   */
  private void entryBlock(Ident fn, Closure cl, WorkerBridge.Sub sub) {
    BlockSpec spec = blocks.get(entryLabel.get(fn.key()));
    int[] lanes = laneCounts(cl.args());
    spec.wordArgs = lanes[0];
    spec.refArgs = lanes[1];
    spec.formalArity = cl.args().size();
    if (sub == null) {
      emitPureEntry(fn, cl, spec);
    }
    if (spec.directCapable) {
      // W11-1 scalar entry: b<N> is a thin wrapper that reads the registers
      // and tail-calls b<N>$direct; the whole body lives in $direct, so the
      // frame budget, fuel/backedge polls, stack reserves and slot
      // initialization are identical on both paths by construction (the
      // wrapper never yields: registers are fully read before the call).
      spec.directWords = lanes[0];
      spec.directRefs = lanes[1];
      // W13-4 2-lane Addr# worker: when the formals match one of the four
      // Code.runDirectAddr* shapes, the additive b<N>$addr2 adapter (lanes
      // -> box -> $direct) is emitted alongside. b<N>, $direct and the Info
      // entrypoints are untouched: Pap and boot-archive callers keep working.
      int[] addr2 = addr2Shape(cl.args());
      if (addr2 != null) {
        spec.addr2Capable = true;
        spec.addr2Addrs = addr2[0];
        spec.addr2Words = addr2[1];
      }
      spec.body = cb -> guarded(() -> {
        Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
        m.smallFrame = isSmallFrameTarget(cl);
        m.allowInlineCase = true;
        List<Local> params = new ArrayList<>();
        int wi = 0;
        int ri = 0;
        for (Binder a : cl.args()) {
          Local l = m.bind(a);
          params.add(l);
          if (l == null) {
            continue;
          }
          if (l.ref()) {
            loadTakeR(cb, ri++);
            cb.astore(l.slot());
          } else {
            loadW(cb, wi++);
            cb.lstore(l.slot());
          }
        }
        cb.aload(0);
        cb.aload(1);
        for (Local l : params) {
          if (l != null && !l.ref()) {
            cb.lload(l.slot());
          }
        }
        for (Local l : params) {
          if (l != null && l.ref()) {
            cb.aload(l.slot());
          }
        }
        cb.invokevirtual(
            thisClass, "b" + spec.label + "$direct", directMt(spec.directWords, spec.directRefs));
        cb.ireturn();
      });
      spec.directBody = cb -> guarded(() -> {
        Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
        m.smallFrame = isSmallFrameTarget(cl);
        m.allowInlineCase = true;
        // Wave 19 Track 4: this is a hot $direct body: backedges may skip
        // the fuel decrement while SP_SINGLE_FIBER_UNBOUNDED holds.
        m.directLane = true;
        // Scalar parameters arrive as JVM arguments (this=0, fiber=1,
        // words first, then refs): rebind the formals to those slots,
        // keeping formal order in the loop parameters.
        List<Binder> formals = cl.args();
        List<Local> bound = new ArrayList<>(formals.size());
        for (Binder a : formals) {
          bound.add(m.bind(a));
        }
        List<Local> params = new ArrayList<>(formals.size());
        for (int i = 0; i < formals.size(); i++) {
          params.add(null);
        }
        int s = 2;
        for (int i = 0; i < formals.size(); i++) {
          Local l = bound.get(i);
          if (l != null && !l.ref()) {
            Local p = new Local(s, false);
            s += 2;
            m.locals.put(formals.get(i).id().key(), p);
            params.set(i, p);
          }
        }
        for (int i = 0; i < formals.size(); i++) {
          Local l = bound.get(i);
          if (l != null && l.ref()) {
            Local p = new Local(s, true);
            s += 1;
            m.locals.put(formals.get(i).id().key(), p);
            params.set(i, p);
          }
        }
        m.next = s;
        emitFunctionTail(fn, cl, sub, spec, m, params);
      });
      return;
    }
    spec.body = cb -> guarded(() -> {
      Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
      m.smallFrame = isSmallFrameTarget(cl);
      m.allowInlineCase = true;
      List<Local> params = new ArrayList<>();
      int wi = 0;
      int ri = 0;
      for (Binder a : cl.args()) {
        Local l = m.bind(a);
        params.add(l);
        if (l == null) {
          continue;
        }
        if (l.ref()) {
          loadTakeR(cb, ri++);
          cb.astore(l.slot());
        } else {
          loadW(cb, wi++);
          cb.lstore(l.slot());
        }
      }
      emitFunctionTail(fn, cl, sub, spec, m, params);
    });
  }

  /**
   * W11-1: the function body shared by {@code b<N>} (register prologue) and
   * {@code b<N>$direct} (scalar parameters). Loop anchors, fast-path
   * intrinsics and the STG body are identical; only parameter intake differs.
   */
  private void emitFunctionTail(Ident fn, Closure cl, WorkerBridge.Sub sub, BlockSpec spec,
      Method m, List<Local> params) throws Failure {
    if (sub == null && TmcLowering.isEnabled()) {
      Optional<TmcLowering.Plan> tmc = TmcLowering.analyze(fn, cl, doc.constructors());
      if (tmc.isPresent()) {
        try {
          emitTmcLoop(fn, cl, tmc.get(), m, params);
          return;
        } catch (Failure f) {
          // Fail-closed: a vetted plan the emitter cannot lay out
          // (register pressure, unexpected lanes) keeps the legacy
          // recursive lowering instead of failing the compile.
        }
      }
    }
    m.loopHead = m.cb.newLabel();
    m.loopFunction = fn;
    m.callerKey = fn.key();
    m.loopParams = params;
    m.loopLabel = spec.label;
    m.loopArity = cl.args().size();
    if (sub == null) {
      // W21-5: whole-function fast-path preludes. Each emits a fast path
      // plus a slow label and falls through to the legacy body below when
      // taken; all fail closed. The counted-loop view hoists ahead of the
      // loop head (backedges target the head, so it runs once per call).
      BigNatIntrinsic.tryEmitPow2(this, doc, fn, cl, m);
      BigNatIntrinsic.tryEmitShowLength(this, doc, fn, cl, m);
      maybeHoistCountedLoop(fn, cl, m);
    }
    m.cb.labelBinding(m.loopHead);
    if (sub == null) {
      BigNatIntrinsic.emitFastPathIfApplicable(this, doc.unit(), doc.module(), fn, cl, m);
      ConcSyncIntrinsic.emitFastPathIfApplicable(this, fn, cl, m);
      expr(cl.body(), new Tail(), m);
    } else {
      emitWorkerBody(fn, cl, sub, m);
    }
  }

  /**
   * ISO-06 Tail Modulo Cons loop (ADR 0013 section 1; Wave 26A promotes it
   * to default-on, gated off by {@code -Dghcjvm.codegen.tmc=false}).
   *
   * <p>Lowers a {@link TmcLowering.Plan} to three ordinary block methods
   * plus an entry trampoline, all under existing dispatcher contracts (no
   * new frame kinds, no Loader allowlist deltas: the only cross-method
   * references are {@code ghcjvm/rts/Con} statics and the already
   * allowlisted {@code ghcjvm/rts/Con$TmcR2} shape):
   *
   * <ul>
   *   <li>Entry trampoline (this method's tail): seeds {@code tmcHead}/
   *       {@code tmcPrev} with {@link Con#TMC_EMPTY} and transfers to the
   *       loop block with the carried formals.
   *   <li>Loop block: reloads the loop state from Fiber registers, then
   *       replays the original outer case with the cons arm rewritten to a
   *       tail jump at the link helper and every base alternative delivered
   *       to the seal block. Cons arms allocate no frames (binding lets
   *       only allocate, the jump is a frame-free transfer); base
   *       evaluation runs exactly once at loop exit.
   *   <li>Link helper block: allocates one {@code Con.TmcR2} cell, links
   *       it after {@code tmcPrev} ({@link Con#tmcCell}/{@link Con#tmcLink}),
   *       and takes the loop backedge (which ticks fuel and may yield with
   *       the full loop state already in registers and {@code f.next} set,
   *       so INV-STACK-003 holds and async unwind simply discards the
   *       unescaped partial spine).
   *   <li>Seal block: links the base value and publishes the spine with a
   *       single {@code storeStoreFence} ({@link Con#tmcSeal}), then
   *       returns it.
   * </ul>
   *
   * <p>Java stack stays {@code O(1)} (every transfer returns to the
   * dispatcher) and the explicit Haskell stack stays {@code O(1)} (zero
   * frames per element: the recursion became register-carried loop
   * state). Only evaluated tail-modulo-cons shapes are claimed (see
   * {@link TmcLowering}): strict append, strict map (let- or case-bound
   * head), strict filter (skip plus cons arms), and strict replicate
   * counter loops. Lazy thunk tails keep the legacy lowering, so
   * termination on infinite streams is unchanged.
   */
  private void emitTmcLoop(Ident fn, Closure cl, TmcLowering.Plan plan, Method m,
      List<Local> params) throws Failure {
    List<Binder> formals = plan.formals();
    List<Binder> carried = new ArrayList<>();
    List<Local> carriedLocals = new ArrayList<>();
    for (int i = 0; i < formals.size(); i++) {
      Binder b = formals.get(i);
      if (b.reps().isEmpty() || (b.reps().size() == 1 && b.reps().get(0).isVoid())) {
        continue;
      }
      if (b.reps().size() != 1) {
        throw new Failure("tmc loop formal " + b.id().pretty() + " has several representations",
            fn);
      }
      Local l = i < params.size() ? params.get(i) : null;
      if (l == null) {
        l = m.local(b.id());
      }
      carried.add(b);
      carriedLocals.add(l);
    }
    Map<String, Binder> binderOf = new HashMap<>();
    for (Binder b : plan.consBinders()) {
      binderOf.put(b.id().key(), b);
    }
    for (Bind b : plan.headBinds()) {
      binderOf.put(b.binder().id().key(), b.binder());
    }
    for (Binder b : plan.treeBinders()) {
      binderOf.putIfAbsent(b.id().key(), b);
    }
    for (Binder b : formals) {
      binderOf.put(b.id().key(), b);
    }
    if (plan.outerBinder() != null) {
      binderOf.putIfAbsent(plan.outerBinder().id().key(), plan.outerBinder());
    }
    Binder headBinder = binderOf.get(plan.headVarKey());
    if (headBinder == null
        || headBinder.reps().size() != 1
        || !headBinder.reps().get(0).isRef()) {
      throw new Failure("tmc cons head is not a single reference", fn);
    }
    int wordLanes = 0;
    int refLanes = 3;
    for (Binder b : carried) {
      if (b.reps().get(0).isRef()) {
        refLanes++;
      } else {
        wordLanes++;
      }
    }
    // Wave 26A: slots may be references or words (unboxed counters ride
    // the word lane); anything lanless is refused here, fail-closed.
    for (Ident s : plan.slotVars()) {
      Binder sb = binderOf.get(s.key());
      if (sb == null || sb.reps().size() != 1 || sb.reps().get(0).isVoid()) {
        throw new Failure("tmc slot variable has no single lane", fn);
      }
      if (sb.reps().get(0).isRef()) {
        refLanes++;
      } else {
        wordLanes++;
      }
    }
    capacity(new int[] {wordLanes, refLanes}, "tmc loop " + fn.pretty());
    Ident tHId =
        new Ident("tmc:head:" + fn.key(), "binding", null, null, "v", "tmcHead", null, -1);
    Ident tPId =
        new Ident("tmc:prev:" + fn.key(), "binding", null, null, "v", "tmcPrev", null, -1);
    Ident baseId =
        new Ident("tmc:base:" + fn.key(), "binding", null, null, "v", "tmcBase", null, -1);
    Local tH = m.alloc(true);
    m.locals.put(tHId.key(), tH);
    m.repEnv.put(tHId.key(), Rep.LIFTED);
    Local tP = m.alloc(true);
    m.locals.put(tPId.key(), tP);
    m.repEnv.put(tPId.key(), Rep.LIFTED);
    CodeBuilder cb = m.cb;
    cb.getstatic(CD_CON, "TMC_EMPTY", CD_Object);
    cb.astore(tH.slot());
    cb.getstatic(CD_CON, "TMC_EMPTY", CD_Object);
    cb.astore(tP.slot());
    BlockSpec loop = newBlock(Abi.JOIN, "<tmc loop " + fn.pretty() + ">", fn);
    BlockSpec link = newBlock(Abi.JOIN, "<tmc link " + fn.pretty() + ">", fn);
    BlockSpec seal = newBlock(Abi.JOIN, "<tmc seal " + fn.pretty() + ">", fn);
    loop.wordArgs = wordLanes;
    loop.refArgs = refLanes;
    link.wordArgs = wordLanes;
    link.refArgs = refLanes + 1;
    seal.wordArgs = 0;
    seal.refArgs = 3;
    Ident linkId =
        new Ident("tmc:link:" + fn.key(), "binding", null, null, "v", "tmcLink", null, -1);
    List<Binder> linkArgs = new ArrayList<>();
    linkArgs.add(new Binder(headBinder.id(), List.of(headBinder.reps().get(0)), false));
    linkArgs.add(new Binder(tHId, List.of(Rep.LIFTED), false));
    linkArgs.add(new Binder(tPId, List.of(Rep.LIFTED), false));
    linkArgs.addAll(carried);
    for (Ident s : plan.slotVars()) {
      Binder sb = binderOf.get(s.key());
      linkArgs.add(new Binder(s, List.of(sb.reps().get(0)), false));
    }
    Join linkJoin = new Join(link.label, linkArgs, List.of(), false);
    Map<String, Join> joins = new HashMap<>(m.joins);
    joins.put(linkId.key(), linkJoin);
    // Wave 26A: skip-leaf backedge target (the loop head with the carried
    // loop state). rec=true so the jump ticks fuel and may yield exactly
    // like the link backedge.
    Ident loopId =
        new Ident("tmc:loop:" + fn.key(), "binding", null, null, "v", "tmcLoop", null, -1);
    List<Binder> loopJoinArgs = new ArrayList<>();
    loopJoinArgs.add(new Binder(tHId, List.of(Rep.LIFTED), false));
    loopJoinArgs.add(new Binder(tPId, List.of(Rep.LIFTED), false));
    loopJoinArgs.addAll(carried);
    joins.put(loopId.key(), new Join(loop.label, loopJoinArgs, List.of(), true));
    Map<String, LocalFn> fns = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    List<Val> init = new ArrayList<>();
    init.add(new Val(tH, null));
    init.add(new Val(tP, null));
    for (Local l : carriedLocals) {
      init.add(new Val(l, null));
    }
    transfer(loop.label, init, List.of(), m, Abi.CONTINUE);
    final List<Binder> linkArgsFinal = List.copyOf(linkArgs);
    final List<Binder> carriedFinal = List.copyOf(carried);
    loop.body = loopCb -> guarded(() -> tmcLoopBody(loopCb, fn, plan, loop, link, seal, linkId,
        loopId, tHId, tPId, baseId, carriedFinal, joins, fns, known));
    link.body = linkCb -> guarded(
        () -> tmcLinkBody(linkCb, fn, plan, loop, linkArgsFinal, joins, fns, known));
    seal.body =
        sealCb -> guarded(() -> tmcSealBody(sealCb, fn, seal, tHId, tPId, baseId));
    TmcLowering.noteEmission();
  }

  /** Loop block: reload loop state, replay the outer case with TMC arms. */
  private void tmcLoopBody(CodeBuilder cb, Ident fn, TmcLowering.Plan plan, BlockSpec loop,
      BlockSpec link, BlockSpec seal, Ident linkId, Ident loopId, Ident tHId, Ident tPId,
      Ident baseId, List<Binder> carried, Map<String, Join> joins, Map<String, LocalFn> fns,
      LocalFunctions known) throws Failure {
    Method lm = new Method(cb, joins, fns, known);
    Counter c = new Counter();
    Local tH = lm.alloc(true);
    lm.locals.put(tHId.key(), tH);
    lm.repEnv.put(tHId.key(), Rep.LIFTED);
    loadParam(cb, tH, c);
    Local tP = lm.alloc(true);
    lm.locals.put(tPId.key(), tP);
    lm.repEnv.put(tPId.key(), Rep.LIFTED);
    loadParam(cb, tP, c);
    for (Binder b : carried) {
      Local l = lm.alloc(b.reps().get(0).isRef());
      lm.locals.put(b.id().key(), l);
      lm.repEnv.put(b.id().key(), b.reps().get(0));
      loadParam(cb, l, c);
    }
    Ident headIdent = null;
    for (Binder b : plan.consBinders()) {
      if (b.id().key().equals(plan.headVarKey())) {
        headIdent = b.id();
      }
    }
    if (headIdent == null) {
      for (Bind b : plan.headBinds()) {
        if (b.binder().id().key().equals(plan.headVarKey())) {
          headIdent = b.binder().id();
        }
      }
    }
    if (headIdent == null) {
      for (Binder b : plan.treeBinders()) {
        if (b.id().key().equals(plan.headVarKey())) {
          headIdent = b.id();
        }
      }
    }
    if (headIdent == null) {
      for (Binder b : carried) {
        if (b.id().key().equals(plan.headVarKey())) {
          headIdent = b.id();
        }
      }
    }
    if (headIdent == null) {
      throw new Failure("tmc cons head is not bound in the loop", fn);
    }
    List<Arg> linkJumpArgs = new ArrayList<>();
    linkJumpArgs.add(new VarArg(headIdent));
    linkJumpArgs.add(new VarArg(tHId));
    linkJumpArgs.add(new VarArg(tPId));
    for (Binder b : carried) {
      linkJumpArgs.add(new VarArg(b.id()));
    }
    for (Ident s : plan.slotVars()) {
      linkJumpArgs.add(new VarArg(s));
    }
    // Wave 26A: the spine template replays in place (lets stay lazy, guard
    // cases still force their scrutinee on the same path); LINK leaves jump
    // to the link block, SKIP leaves take the loop backedge without
    // linking. The replayed outer case keeps source alternative order.
    Expr spineExpr = buildTmcSpine(plan.spine(), fn, linkId, linkJumpArgs, loopId, tHId, tPId);
    List<Alt> replay = new ArrayList<>();
    List<Alt> src = plan.outerAlts();
    for (int i = 0; i < src.size(); i++) {
      Alt a = src.get(i);
      if (i == plan.spineIndex()) {
        replay.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), spineExpr));
      } else {
        replay.add(a);
      }
    }
    CaseE dispatch =
        new CaseE(plan.outerScrut(), plan.outerBinder(), plan.outerAltType(), replay);
    Cont sealCont = new ToBlock(seal.label, List.of(tHId, tPId), List.of(Rep.LIFTED));
    Expr scrut = plan.outerScrut();
    if (scrut instanceof App s && s.args().isEmpty() && lm.locals.containsKey(s.fun().key())) {
      // Loop-head variable (the LIST list formal, or a formal counter):
      // dispatch directly on the resident local, exactly as before.
      Val scrutinee = new Val(lm.local(s.fun()), null);
      bindAndDispatch(dispatch, List.of(scrutinee), sealCont, lm);
      return;
    }
    if (scrut instanceof App) {
      throw new Failure("tmc loop scrutinee is not bound in the loop", fn);
    }
    // COUNTER family with a computed scrutinee (e.g. a prim comparison):
    // evaluate it once per iteration through the ordinary case machinery.
    expr(scrut, new Scrut(dispatch, sealCont), lm, null);
  }

  /**
   * Wave 26A: substitute one classified TMC spine template into JSTG. The
   * template keeps lets and guard cases in place (same evaluation order
   * and laziness as the source arm); only the leaves resolve: LINK leaves
   * jump to the link block with the head plus carried and slot state,
   * SKIP leaves jump to the loop head with the carried next state.
   */
  private Expr buildTmcSpine(TmcLowering.Spine s, Ident fn, Ident linkId, List<Arg> linkJumpArgs,
      Ident loopId, Ident tHId, Ident tPId) throws Failure {
    if (s instanceof TmcLowering.Spine.SLet l) {
      return new LetE(false, false, l.binds(),
          buildTmcSpine(l.body(), fn, linkId, linkJumpArgs, loopId, tHId, tPId));
    }
    if (s instanceof TmcLowering.Spine.SCase c) {
      List<Alt> as = new ArrayList<>();
      for (TmcLowering.SAlt a : c.alts()) {
        as.add(new Alt(a.c(), a.con(), a.lit(), a.binders(),
            buildTmcSpine(a.body(), fn, linkId, linkJumpArgs, loopId, tHId, tPId)));
      }
      return new CaseE(c.scrut(), c.binder(), c.altType(), as);
    }
    if (s instanceof TmcLowering.Spine.SLink) {
      return new App(linkId, linkJumpArgs);
    }
    if (s instanceof TmcLowering.Spine.SSkip sk) {
      List<Arg> args = new ArrayList<>();
      args.add(new VarArg(tHId));
      args.add(new VarArg(tPId));
      args.addAll(sk.carriedNext());
      return new App(loopId, args);
    }
    if (s instanceof TmcLowering.Spine.SExit x) {
      // Recursion-free exit value (a nested base case): replay verbatim.
      // The ordinary arm continuation delivers it to the seal block.
      return x.value();
    }
    throw new Failure("tmc spine template has an unknown node", fn);
  }

  /** Link helper block: allocate one cell, link it, take the loop backedge. */
  private void tmcLinkBody(CodeBuilder cb, Ident fn, TmcLowering.Plan plan, BlockSpec loop,
      List<Binder> linkArgs, Map<String, Join> joins, Map<String, LocalFn> fns,
      LocalFunctions known) throws Failure {
    Method cm = new Method(cb, joins, fns, known);
    Counter c = new Counter();
    List<Local> argLocals = new ArrayList<>();
    for (Binder b : linkArgs) {
      Local l = cm.alloc(b.reps().get(0).isRef());
      cm.locals.put(b.id().key(), l);
      cm.repEnv.put(b.id().key(), b.reps().get(0));
      loadParam(cb, l, c);
      argLocals.add(l);
    }
    Local headLocal = argLocals.get(0);
    Local prevLocal = argLocals.get(2);
    int ci = cons.computeIfAbsent(plan.consKey(), x -> cons.size());
    cb.aload(0);
    cb.getfield(thisClass, "cons", CD_INFO_ARR);
    cb.ldc(ci);
    cb.aaload();
    load(new Val(headLocal, null), cb);
    cb.invokestatic(CD_CON, "tmcCell",
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Con$TmcR2"), CD_INFO, CD_Object));
    Local cell = cm.alloc(true);
    cb.astore(cell.slot());
    load(new Val(argLocals.get(1), null), cb);
    load(new Val(prevLocal, null), cb);
    load(new Val(cell, null), cb);
    cb.invokestatic(CD_CON, "tmcLink",
        MethodTypeDesc.of(CD_Object, CD_Object, CD_Object, CD_Object));
    Local newHead = cm.alloc(true);
    cb.astore(newHead.slot());
    List<Binder> formals = plan.formals();
    List<Val> back = new ArrayList<>();
    back.add(new Val(newHead, null));
    back.add(new Val(cell, null));
    for (int i = 0; i < formals.size(); i++) {
      Binder b = formals.get(i);
      if (b.reps().isEmpty() || (b.reps().size() == 1 && b.reps().get(0).isVoid())) {
        continue;
      }
      Arg next = plan.nextArgs().get(i);
      if (!(next instanceof VarArg v)) {
        throw new Failure("tmc backedge argument is not a variable", fn);
      }
      back.add(new Val(cm.local(v.id()), null));
    }
    backedge(loop.label, back, List.of(), cm);
  }

  /** Seal block: link the base value, fence once, return the list. */
  private void tmcSealBody(CodeBuilder cb, Ident fn, BlockSpec seal, Ident tHId, Ident tPId,
      Ident baseId) throws Failure {
    Map<String, Join> noJoins = new HashMap<>();
    Map<String, LocalFn> noFns = new HashMap<>();
    Method sm = new Method(cb, noJoins, noFns, null);
    Counter c = new Counter();
    Local base = sm.alloc(true);
    sm.locals.put(baseId.key(), base);
    sm.repEnv.put(baseId.key(), Rep.LIFTED);
    loadParam(cb, base, c);
    Local tH = sm.alloc(true);
    sm.locals.put(tHId.key(), tH);
    sm.repEnv.put(tHId.key(), Rep.LIFTED);
    loadParam(cb, tH, c);
    Local tP = sm.alloc(true);
    sm.locals.put(tPId.key(), tP);
    sm.repEnv.put(tPId.key(), Rep.LIFTED);
    loadParam(cb, tP, c);
    load(new Val(tH, null), cb);
    load(new Val(tP, null), cb);
    load(new Val(base, null), cb);
    cb.invokestatic(CD_CON, "tmcSeal",
        MethodTypeDesc.of(CD_Object, CD_Object, CD_Object, CD_Object));
    Local result = sm.alloc(true);
    cb.astore(result.slot());
    writeResults(List.of(new Val(result, null)), sm);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  /**
   * Native-worker body substitution: the real O1 worker body is a
   * bare primop op returning the raw word (boxing lives in the
   * wrapper, which is untouched). The Haskell-lowered T1 worker
   * inlines through {@link IrBodyEmitter#emitInline} using the
   * method's own allocator (never a separate cursor), and the raw
   * result word delivers through the entry tail continuation exactly
   * like the reference primop path. Entry records, runMainIO, and
   * the explicit stack are untouched.
   *
   * <p>No body inspection HERE: selection already proved the
   * content independently (worker identity, document hash, T1
   * gate, plus a source-shape proof over the admitted document
   * bytes mirroring the Haskell gate). Only the single raw-word
   * formal is required at emission; anything else refuses
   * instead of substituting.
   */
  private void emitWorkerBody(Ident fn, Closure cl, WorkerBridge.Sub sub, Method m) throws Failure {
    if (cl.args().size() != 1) {
      throw new Failure("worker substitution " + fn.pretty() + " needs one formal", fn);
    }
    Binder formal = cl.args().get(0);
    Local arg = m.local(formal.id());
    if (arg.ref()) {
      throw new Failure("worker substitution " + fn.pretty() + " needs a raw word formal", fn);
    }
    int result;
    try {
      result = IrBodyEmitter.emitInline(m.cb, sub.func(), arg.slot(), () -> m.alloc(false).slot());
    } catch (IrV0.Refused e) {
      throw new Failure("worker substitution " + fn.pretty() + " refused: " + e.getMessage(), fn);
    }
    usedSub = sub;
    usedWorker = fn;
    deliver(List.of(new Val(new Local(result, false), null)), new Tail(), m);
  }

  /**
   * Target method context for a plan substitution: the plan method
   * must name exactly the {@code b<label>} method of the class
   * actually being emitted. Owner and name are both checked (the
   * name alone is not a binding proof: a plan for another module's
   * block refuses here instead of emitting into this class).
   */
  static void checkPlanTarget(Plan.PlanData plan, String className, String want) throws Failure {
    if (!plan.method().owner().equals(className)) {
      throw new Failure("method plan owner " + plan.method().owner()
          + " is not the emitted class " + className);
    }
    if (!plan.method().name().equals(want)) {
      throw new Failure("method plan targets " + plan.method().name()
          + " but the admitted binding resolves to " + want);
    }
  }

  /**
   * Whole-method plan substitution (ADR 0026): the Haskell-produced
   * plan already contains the prologue, the arithmetic, and the tail,
   * so it replaces {@code spec.body} BEFORE the normal Java argument
   * prologue instead of running it. The target context check resolves
   * the admitted binding's entry label first, so the check is
   * order-independent. The resolved target for later runs is recorded
   * by the driver from the final admitted target map (see Main), not
   * here: this lane runs only with an already-supplied plan.
   */
  private void entryPlan(Ident fn, Closure cl) throws Failure {
    entryPlan(fn, cl, planSel, false);
  }

  private void entryPlan(Ident fn, Closure cl, PlanBridge.Selected selected,
      boolean collection) throws Failure {
    if (collection && usedCollection.containsKey(selected)) {
      throw new Failure("method plan collection selected the same member more than once");
    }
    Plan.PlanData plan = selected.plan();
    Integer label = entryLabel.get(fn.key());
    if (label == null) {
      throw new Failure("method plan for " + fn.pretty() + " has no entry block");
    }
    String want = "b" + label;
    try {
      checkPlanTarget(plan, className, want);
    } catch (Failure e) {
      throw new Failure(e.getMessage() + " for admitted binding " + fn.pretty());
    }
    BlockSpec spec = blocks.get(label);
    int[] lanes = laneCounts(cl.args());
    spec.wordArgs = lanes[0];
    spec.refArgs = lanes[1];
    spec.formalArity = cl.args().size();
    if (Plan.GATE_V15.equals(plan.admission().gate())) {
      spec.body = cb -> guarded(() -> {
        try {
          replayTailResolved(cb, plan, fn);
        } catch (PlanRefused e) {
          throw new Failure("tail plan replay refused for " + fn.pretty() + ": " + e.getMessage(), fn);
        }
      });
    } else {
      spec.body = cb -> guarded(() -> {
        try {
          PlanReplay.replay(cb, plan);
          if (collection && !replayedCollection.add(selected)) {
            throw new Failure("method plan collection replayed a member more than once");
          }
        } catch (PlanRefused e) {
          throw new Failure("method plan replay refused for " + fn.pretty() + ": " + e.getMessage(), fn);
        }
      });
    }
    if (collection) {
      usedCollection.put(selected, fn);
    } else {
      usedPlan = selected;
      usedWorker = fn;
    }
  }

  /** A partial registration/replay is a whole-module refusal, never a retry fallback. */
  private void requireCompleteCollection(boolean replayed) throws Failure {
    if (collectionSel == null) return;
    for (PlanBridge.Selected member : collectionSel.members()) {
      Ident worker = usedCollection.get(member);
      Verdict verdict = worker == null ? null : verdicts.get(worker.key());
      if (verdict == null || verdict.refusal() != null
          || (replayed && !replayedCollection.contains(member))) {
        throw new Failure("method plan collection did not consume both selected members");
      }
    }
    if (usedCollection.size() != 2 || (replayed && replayedCollection.size() != 2)) {
      throw new Failure("method plan collection consumption is not exactly two");
    }
  }

  /**
   * v1.5 tail-call resolution and replay (accepted ADR 0029
   * amendment). Runs at emission time, so the callee key resolves
   * against the final entry map after any retry or renumbering — a
   * stale target-record label alone never suffices. Refuses when the
   * caller or callee is recursive-top (the frozen immediate
   * {@code CONTINUE 0} must not bypass Codegen's {@code recursiveTop}
   * continue-or-yield path), when the callee has no entry block, when
   * the resolved label disagrees with the hashed method name, or when
   * the callee block is not unary {@code FUNCTION} with
   * wordArgs 1/refArgs 0. No fallback.
   */
  private void replayTailResolved(CodeBuilder cb, Plan.PlanData plan, Ident caller) throws Failure {
    Plan.TailTarget hashed = null;
    for (Plan.Op op : plan.code()) {
      if (op instanceof Plan.GetOwnInfoOp get) {
        if (hashed != null) {
          throw new Failure("v1.5 plan has duplicate get_own_info");
        }
        hashed = get.target();
      }
    }
    if (hashed == null) {
      throw new Failure("v1.5 plan has no get_own_info");
    }
    Map<String, Object> keyMap = new HashMap<>();
    keyMap.put("entity", hashed.identity().entity());
    keyMap.put("module", hashed.identity().module());
    keyMap.put("name", hashed.identity().name());
    keyMap.put("ns", hashed.identity().ns());
    keyMap.put("unit", hashed.identity().unit());
    if (hashed.identity().ord() != null) {
      keyMap.put("ord", hashed.identity().ord());
    }
    String calleeKey = Json.render(keyMap);
    if (recursiveTop.contains(caller.key())) {
      throw new Failure("tail caller is recursive-top: " + caller.pretty());
    }
    if (recursiveTop.contains(calleeKey)) {
      throw new Failure("tail callee is recursive-top");
    }
    Integer callerLabel = entryLabel.get(caller.key());
    BlockSpec callerSpec =
        callerLabel == null ? null : blocks.get(callerLabel);
    if (callerSpec == null
        || callerSpec.kind != Abi.FUNCTION
        || callerSpec.formalArity != 1
        || callerSpec.wordArgs != 1
        || callerSpec.refArgs != 0) {
      throw new Failure("tail caller is not unary FUNCTION wordArgs 1/refArgs 0");
    }
    Integer calleeLabel = entryLabel.get(calleeKey);
    if (calleeLabel == null) {
      throw new Failure("tail target has no entry block");
    }
    BlockSpec callee = blocks.get(calleeLabel);
    if (callee == null) {
      throw new Failure("tail target entry has no block");
    }
    if (callee.kind != Abi.FUNCTION) {
      throw new Failure("tail target is not a FUNCTION block");
    }
    if (callee.formalArity != 1 || callee.wordArgs != 1 || callee.refArgs != 0) {
      throw new Failure("tail target is not unary wordArgs 1/refArgs 0");
    }
    if (!("b" + calleeLabel).equals(hashed.method().name())) {
      throw new Failure("resolved label disagrees with the hashed method name");
    }
    Plan.ResolvedTarget resolved =
        new Plan.ResolvedTarget(hashed, className, calleeLabel);
    try {
      PlanReplay.replayResolved(cb, plan, resolved);
    } catch (PlanRefused e) {
      throw new Failure("tail plan replay refused for " + caller.pretty() + ": " + e.getMessage(), caller);
    }
  }

  /**
   * Maps one Haskell-owned Info kind text to its {@link Abi} block kind
   * mechanically (v1.11 fix 1): the supplied descriptor owns the field,
   * never a Java constant. Unknown kinds refuse; nothing defaults.
   */
  private static int frameInfoKind(String kind, String which, Ident owner) throws Failure {
    return switch (kind) {
      case "FUNCTION" -> Abi.FUNCTION;
      case "RETURN_POINT" -> Abi.RETURN_POINT;
      default -> throw new Failure(
          "frame " + which + " info kind `" + kind + "` is not FUNCTION or RETURN_POINT", owner);
    };
  }

  /**
   * v1.11 non-tail frame substitution: the Haskell-produced pair already
   * contains the entry body plus the symbolic {@code return_point} resume
   * body, so it replaces the caller entry block body BEFORE the normal
   * Java argument prologue and appends one fresh {@code RETURN_POINT}
   * block for the resume, exactly like {@link #entryPlan} replaces {@code
   * spec.body} before the prologue. The fresh resume infos-table entry
   * and both supplied Haskell-owned Info descriptors are built BEFORE
   * dependent replay: the entry block lanes come from the supplied {@code
   * FUNCTION arity2/W2/R0} descriptor and the fresh resume block lanes
   * from the supplied {@code RETURN_POINT incomingW1/R0 savedW1/R0}
   * descriptor, never by inference.
   *
   * <p>Runs at emission time, so the callee key resolves against the
   * final entry map after any retry or renumbering — a stale
   * target-record label alone never suffices. Refuses when the caller
   * closure does not carry exactly two formals, when the entry method
   * does not name the admitted binding's {@code b<label>} block of the
   * class actually being emitted, when caller or callee is
   * recursive-top (the frozen immediate {@code CONTINUE 0} must not
   * bypass the {@code recursiveTop} continue-or-yield path), when the
   * callee is the caller itself, when the callee class entry is not the
   * emitted class, when the callee has no entry block, when the callee
   * block is not unary {@code FUNCTION} with wordArgs 1/refArgs 0, or
   * when the resolved label disagrees with the hashed method name. No
   * fallback, no {@code returnBlock} lowering for the resume, no {@code
   * bN} guessing.
   *
   * <p>Reserve-once, hard-64 expanded limits, and the explicit Haskell
   * stack/capture rule ride on {@link PlanFrame111#verify}, which every
   * half replay re-runs; a single half can never weaken them.
   *
   * @param fn the admitted caller binding being emitted
   * @param cl the caller closure (exactly two formals: saved x, actual y)
   * @param sidecarJson the exact Haskell-encoded sidecar bytes, retained
   *     for the {@code plan_sha256} receipt binding
   */
  void entryFrame(Ident fn, Closure cl, String sidecarJson) throws Failure {
    if (usedSub != null || usedPlan != null || usedFrame != null || !usedCollection.isEmpty()) {
      throw new Failure("frame substitution needs exactly one lane per module", fn);
    }
    if (sidecarJson == null) {
      throw new Failure("frame substitution needs sidecar bytes", fn);
    }
    PlanFrame111.FramePair pair;
    try {
      pair = PlanFrame111.decode(sidecarJson);
      PlanFrame111.verify(pair);
    } catch (PlanRefused e) {
      throw new Failure("frame pair refused for " + fn.pretty() + ": " + e.getMessage(), fn);
    }
    // Haskell owns the Info fields (v1.11 fix 1): every descriptor below
    // comes from the supplied pair, never from a Java constant. The
    // frozen values still hold because verify pins them; this consumer
    // would honor a future descriptor without a code change.
    PlanFrame111.InfoDescriptor entryInfo = pair.entryInfo();
    PlanFrame111.InfoDescriptor resumeInfo = pair.resumeInfo();
    int callerKind = frameInfoKind(entryInfo.kind(), "entry", fn);
    int resumeKind = frameInfoKind(resumeInfo.kind(), "resume", fn);
    // Exact caller identity (v1.11 fix 2): the pair's entry worker must
    // be exactly the admitted binding. FrameBridge.matches binds the
    // caller on the production path; this direct check keeps the
    // consumer/refusal boundary sound for any direct caller too.
    Plan.Worker entryWorker = pair.entry().worker();
    if (!entryWorker.unit().equals(fn.unit())
        || !entryWorker.module().equals(fn.module())
        || !entryWorker.name().equals(fn.name())
        || !entryWorker.ns().equals(fn.ns())) {
      throw new Failure("frame entry worker " + entryWorker.unit() + ":" + entryWorker.module()
          + ":" + entryWorker.name() + ":" + entryWorker.ns()
          + " is not the admitted caller " + fn.pretty(), fn);
    }
    // Actual caller ABI (v1.11 fix 2): the formal count AND the real
    // argument lanes must equal the supplied entry Info. REF/VOID
    // caller shapes refuse here and are never overwritten to words.
    // Every check below precedes any BlockSpec mutation.
    int[] callerLanes = laneCounts(cl.args());
    if (cl.args().size() != entryInfo.arity()
        || callerLanes[0] != entryInfo.words()
        || callerLanes[1] != entryInfo.refs()) {
      throw new Failure("frame caller ABI formals " + cl.args().size()
          + " W" + callerLanes[0] + "/R" + callerLanes[1]
          + " differs from supplied entry info arity " + entryInfo.arity()
          + " W" + entryInfo.words() + "/R" + entryInfo.refs()
          + " for " + fn.pretty(), fn);
    }
    Integer callerLabel = entryLabel.get(fn.key());
    if (callerLabel == null) {
      throw new Failure("frame caller has no entry block for " + fn.pretty(), fn);
    }
    PlanFrame111.Body entry = pair.entry();
    if (!entry.method().owner().equals(className)) {
      throw new Failure("frame entry owner " + entry.method().owner()
          + " is not the emitted class " + className, fn);
    }
    if (!entry.method().name().equals("b" + callerLabel)) {
      throw new Failure("frame entry targets " + entry.method().name()
          + " but the admitted binding resolves to b" + callerLabel, fn);
    }
    Plan.TailTarget hashed = PlanFrame111.entryTarget(pair);
    Map<String, Object> keyMap = new HashMap<>();
    keyMap.put("entity", hashed.identity().entity());
    keyMap.put("module", hashed.identity().module());
    keyMap.put("name", hashed.identity().name());
    keyMap.put("ns", hashed.identity().ns());
    keyMap.put("unit", hashed.identity().unit());
    if (hashed.identity().ord() != null) {
      keyMap.put("ord", hashed.identity().ord());
    }
    String calleeKey = Json.render(keyMap);
    if (recursiveTop.contains(fn.key())) {
      throw new Failure("frame caller is recursive-top: " + fn.pretty());
    }
    if (recursiveTop.contains(calleeKey)) {
      throw new Failure("frame callee is recursive-top");
    }
    if (calleeKey.equals(fn.key())) {
      throw new Failure("frame callee is the caller itself", fn);
    }
    if (!hashed.classEntry().equals(className + ".class")) {
      throw new Failure("frame callee class entry is not the emitted class", fn);
    }
    if (hashed.method().name().equals(entry.method().name())) {
      throw new Failure("frame callee method is the caller method", fn);
    }
    Integer calleeLabel = entryLabel.get(calleeKey);
    if (calleeLabel == null) {
      throw new Failure("frame target has no entry block");
    }
    BlockSpec callee = blocks.get(calleeLabel);
    if (callee == null) {
      throw new Failure("frame target entry has no block");
    }
    if (callee.kind != Abi.FUNCTION) {
      throw new Failure("frame target is not a FUNCTION block");
    }
    if (callee.formalArity != 1 || callee.wordArgs != 1 || callee.refArgs != 0) {
      throw new Failure("frame target is not unary wordArgs 1/refArgs 0");
    }
    if (!("b" + calleeLabel).equals(hashed.method().name())) {
      throw new Failure("resolved label disagrees with the hashed method name");
    }
    BlockSpec callerSpec = blocks.get(callerLabel);
    if (callerSpec == null || callerSpec.kind != callerKind) {
      throw new Failure("frame caller is not a FUNCTION block", fn);
    }
    callerSpec.wordArgs = entryInfo.words();
    callerSpec.refArgs = entryInfo.refs();
    callerSpec.formalArity = entryInfo.arity();
    callerSpec.wordSlots = entryInfo.savedWords();
    callerSpec.refSlots = entryInfo.savedRefs();
    // Explicitly owned by the admitted caller (v1.11 fix 4): never by
    // whatever binding the mutable owner cursor last visited.
    BlockSpec resumeSpec = newBlock(resumeKind, "<frame " + fn.pretty() + " return>", fn);
    resumeSpec.wordArgs = resumeInfo.words();
    resumeSpec.refArgs = resumeInfo.refs();
    resumeSpec.formalArity = resumeInfo.arity();
    resumeSpec.wordSlots = resumeInfo.savedWords();
    resumeSpec.refSlots = resumeInfo.savedRefs();
    Plan.ResolvedTarget resolved =
        new Plan.ResolvedTarget(hashed, className, calleeLabel);
    int resumeInfoLabel = resumeSpec.label;
    callerSpec.body = cb -> guarded(() -> {
      try {
        PlanFrame111.replayEntry(cb, pair, resolved, resumeInfoLabel);
        replayedFrameEntry = true;
      } catch (PlanRefused e) {
        throw new Failure("frame entry replay refused for " + fn.pretty() + ": " + e.getMessage(), fn);
      }
    });
    resumeSpec.body = cb -> guarded(() -> {
      try {
        PlanFrame111.replayResume(cb, pair, resolved, resumeInfoLabel);
        replayedFrameResume = true;
      } catch (PlanRefused e) {
        throw new Failure("frame resume replay refused for " + fn.pretty() + ": " + e.getMessage(), fn);
      }
    });
    usedFrame = pair;
    usedFrameCaller = fn;
    usedFrameJson = sidecarJson;
    usedFrameEntryLabel = callerLabel;
    usedFrameResumeLabel = resumeSpec.label;
    usedFrameCallee = resolved;
  }

  /**
   * Renders one Haskell-owned Info descriptor canonically (keys sorted).
   */
  static String renderFrameInfo(PlanFrame111.InfoDescriptor info) {
    StringBuilder sb = new StringBuilder("{\"arity\":");
    sb.append(info.arity());
    sb.append(",\"kind\":").append(Json.render(info.kind()));
    sb.append(",\"refs\":").append(info.refs());
    sb.append(",\"saved_refs\":").append(info.savedRefs());
    sb.append(",\"saved_words\":").append(info.savedWords());
    sb.append(",\"words\":").append(info.words());
    sb.append("}");
    return sb.toString();
  }

  /**
   * The v1.11 frame replay receipt for an emitted frame substitution,
   * or {@code null} when this module substituted no frame. FROZEN
   * receipt schema (owned by the Goal29 E2E author from here on):
   * exactly the keys {@code class_sha256}, {@code emitted_class},
   * {@code entry_info}, {@code non-tail-call-replay-receipt-v1},
   * {@code plan_sha256}, {@code replay}, {@code resume_info}, in that
   * (sorted) order. {@code entry_info}/{@code resume_info} are the
   * exact supplied Haskell-owned descriptors the consumer built the
   * block metadata from; the nested native-ownership receipt (exact
   * {@link PlanFrame111#receipt} text) covers BOTH Haskell-owned
   * bodies, their linkage, and the frozen reserve/descriptor rules;
   * {@code plan_sha256} binds the exact sidecar bytes the assembler
   * embeds (the pair itself, with source and class attestation);
   * {@code replay} names both emitted bodies (the caller entry block
   * and the fresh {@code RETURN_POINT} resume block). A helper-only
   * {@link PlanFrame111#receipt} without both-halves replay through
   * {@link #entryFrame} yields {@code null} here, never a receipt.
   */
  byte[] frameReceipt(byte[] cls) {
    if (usedFrame == null || usedFrameCaller == null || usedFrameJson == null
        || usedFrameCallee == null || !replayedFrameEntry || !replayedFrameResume) {
      return null;
    }
    String ownership;
    try {
      ownership = PlanFrame111.receipt(usedFrame);
    } catch (PlanRefused e) {
      return null;
    }
    String clsSha = WorkerBridge.sha256HexUnchecked(cls);
    String sidecarSha = WorkerBridge.sha256HexUnchecked(
        usedFrameJson.getBytes(StandardCharsets.UTF_8));
    // Canonical order: keys strictly sorted (the strict reader
    // refuses unsorted objects).
    StringBuilder out = new StringBuilder("{\"class_sha256\":");
    out.append(Json.render(clsSha));
    out.append(",\"emitted_class\":").append(Json.render(className + ".class"));
    out.append(",\"entry_info\":").append(renderFrameInfo(usedFrame.entryInfo()));
    out.append(",\"non-tail-call-replay-receipt-v1\":").append(ownership);
    out.append(",\"plan_sha256\":").append(Json.render(sidecarSha));
    out.append(",\"replay\":{\"entry_block\":").append(usedFrameEntryLabel);
    out.append(",\"resume_block\":").append(usedFrameResumeLabel);
    out.append("},\"resume_info\":").append(renderFrameInfo(usedFrame.resumeInfo()));
    out.append("}");
    return out.toString().getBytes(StandardCharsets.UTF_8);
  }

  /**
   * The lowering receipt for an emitted substitution, or {@code null}
   * when this module substituted nothing. Frozen v1 contract: exactly
   * the keys {@code schema}, {@code worker}, {@code source_sha256},
   * {@code jstg_sha256}, {@code t1}, {@code emitted_class}, {@code
   * class_sha256}. {@code jstg_sha256} binds the exact input document
   * bytes the assembler embeds under {@link WorkerBridge#JSTG_PATH}
   * (selection proved the sidecar hash equals those bytes, and the
   * caller embeds that same array); {@code emitted_class} names the
   * class archive entry whose bytes {@code class_sha256} hashes.
   */
  byte[] loweringReceipt(byte[] cls) {
    if (usedSub == null || usedWorker == null) {
      return null;
    }
    Verdict v = verdicts.get(usedWorker.key());
    if (v == null || v.refusal() != null) {
      return null;
    }
    String sha = WorkerBridge.sha256HexUnchecked(cls);
    // Canonical V1.1 order: keys strictly sorted (the strict reader
    // refuses unsorted objects).
    StringBuilder out = new StringBuilder("{\"class_sha256\":");
    out.append(ghcjvm.rts.Json.render(sha));
    out.append(",\"emitted_class\":").append(ghcjvm.rts.Json.render(className + ".class"));
    out.append(",\"jstg_sha256\":").append(ghcjvm.rts.Json.render(usedSub.docSha256()));
    out.append(",\"schema\":1");
    out.append(",\"source_sha256\":").append(ghcjvm.rts.Json.render(usedSub.sourceSha256()));
    out.append(",\"t1\":").append(ghcjvm.rts.Json.render(usedSub.t1()));
    out.append(",\"worker\":{\"module\":").append(ghcjvm.rts.Json.render(usedSub.module()));
    out.append(",\"name\":").append(ghcjvm.rts.Json.render(usedSub.name()));
    out.append(",\"ns\":").append(ghcjvm.rts.Json.render(usedSub.ns()));
    out.append(",\"unit\":").append(ghcjvm.rts.Json.render(usedSub.unit()));
    out.append("}}");
    return out.toString().getBytes(StandardCharsets.UTF_8);
  }

  /**
   * The plan lowering receipt for a substituted whole-method plan,
   * or {@code null} when this module substituted nothing. Exact
   * ADR 0026 normative scope under {@link
   * PlanBridge#PLAN_RECEIPT_PATH}: {@code plan_receipt_schema},
   * {@code worker}, {@code source_sha256}, {@code plan_sha256},
   * {@code emitted_class}, {@code class_sha256}. The frozen T1
   * receipt contract is untouched (no {@code t1} field here, no
   * const cross-coupling). {@code plan_sha256} binds the exact
   * sidecar bytes the assembler embeds under {@link
   * PlanBridge#PLAN_PATH}; {@code emitted_class} names the class
   * archive entry whose bytes {@code class_sha256} hashes.
   */
  byte[] planReceipt(byte[] cls) {
    if (usedPlan == null || usedWorker == null) {
      return null;
    }
    Verdict v = verdicts.get(usedWorker.key());
    if (v == null || v.refusal() != null) {
      return null;
    }
    return receiptFor(usedPlan, cls);
  }

  /** Ordered wrapper of unchanged six-key member receipts, bound to ONE final class. */
  byte[] planCollectionReceipt(byte[] cls) throws Failure {
    if (collectionSel == null) return null;
    requireCompleteCollection(true);
    StringBuilder out = new StringBuilder("{\"method_plan_collection_receipt_schema\":1,\"receipts\":[");
    for (int i = 0; i < collectionSel.members().size(); i++) {
      if (i != 0) out.append(',');
      out.append(new String(receiptFor(collectionSel.members().get(i), cls), StandardCharsets.UTF_8));
    }
    return out.append("]}").toString().getBytes(StandardCharsets.UTF_8);
  }

  private byte[] receiptFor(PlanBridge.Selected selected, byte[] cls) {
    Plan.PlanData plan = selected.plan();
    String clsSha = WorkerBridge.sha256HexUnchecked(cls);
    String planSha = WorkerBridge.sha256HexUnchecked(selected.planBytes());
    // Canonical order: keys strictly sorted (the strict reader
    // refuses unsorted objects).
    StringBuilder out = new StringBuilder("{\"class_sha256\":");
    out.append(ghcjvm.rts.Json.render(clsSha));
    out.append(",\"emitted_class\":").append(ghcjvm.rts.Json.render(className + ".class"));
    out.append(",\"plan_receipt_schema\":1");
    out.append(",\"plan_sha256\":").append(ghcjvm.rts.Json.render(planSha));
    out.append(",\"source_sha256\":").append(ghcjvm.rts.Json.render(plan.sourceSha256()));
    out.append(",\"worker\":{\"module\":").append(ghcjvm.rts.Json.render(plan.worker().module()));
    out.append(",\"name\":").append(ghcjvm.rts.Json.render(plan.worker().name()));
    out.append(",\"ns\":").append(ghcjvm.rts.Json.render(plan.worker().ns()));
    out.append(",\"unit\":").append(ghcjvm.rts.Json.render(plan.worker().unit()));
    out.append("}}");
    return out.toString().getBytes(StandardCharsets.UTF_8);
  }

  // ================================================================ expressions

  private void expr(Expr e, Cont k, Method m) throws Failure {
    expr(e, k, m, null);
  }

  /**
   * Expression lowering with otherwise-tail scheduling. A non-{@code null}
   * {@code slot} threads only through strict-primop scrutinee descents
   * (Case arm with an {@code OpE} scrutinee, Op arm plain primops): every
   * other arm lowers with a {@code null} slot, so literal/constructor/
   * application/let scrutinees, foreign/primcall ops, and nested
   * alternative bodies keep the legacy recursive behavior (nested {@code
   * otherwise} drivers where they chain, fail-closed overflow where they
   * nest deeply). A {@code null} slot behaves exactly like the legacy
   * entry.
   */
  private void expr(Expr e, Cont k, Method m, ChainSlot slot) throws Failure {
    switch (e) {
      // SHOW-A1 F3: an empty case evaluates the scrutinee in the case's OWN
      // continuation — enter, never return. Exactly GHC CoreToStg (Note [Empty
      // case alternatives]): no Scrut is built, no return frame is pushed, no
      // locals are saved. Once the SDR slice lands, file intake (Reader 2.2
      // dead_end gate + Admission V6.4'b re-check) guarantees this shape
      // reaches here only on a saturated dead-end call; until then the
      // Reader SAC-1 refusal keeps file-driven compiles fail-closed and only
      // below-intake tests drive this arm with empty alts.
      // A1-TODO(SDR) SDR-3/SDA-5: the V6.4'b per-binding re-check plugs in at Admission.
      case CaseE c -> {
        // W27: no flush here — the scrutinee evaluates straight-line, so
        // its charges merge with the prefix run; deliver(Scrut) flushes the
        // single combined debit before dispatch, and every alternative then
        // starts with an empty accumulator (merges stay exact).
        ChainSlot down = (slot != null && c.scrut() instanceof OpE) ? slot : null;
        if (c.alts().isEmpty()) {
          expr(c.scrut(), k, m, down);
        } else if (tryLanePlusCase(c, k, m)) {
          // W20-5 lane-fused: plus transient eliminated, (owner, offset)
          // lanes tracked instead of a boxed Addr.
        } else if (tryScalarPlusCase(c, k, m)) {
          // Wave 10-4 fused: plus transient eliminated, body already emitted.
          // Fires under an otherwise chain slot too: the fused body lowers
          // through the legacy-recursive path (slot abandoned), which simply
          // stops the otherwise driver with everything already emitted.
        } else {
          expr(c.scrut(), new Scrut(c, k), m, down);
        }
      }
      case LetE let -> let(let, k, m);
      case App app -> {
        // W27: a call ends the straight-line run and may observe the
        // counter (or arm a limit): flush the exact block bytes first.
        flushAllocCharge(m);
        app(app, k, m);
      }
      case LitE l -> deliver(List.of(litVal(l.lit(), m)), k, m, null);
      case ConE c -> conApp(c, k, m);
      case OpE op -> {
        // W27: a primop/foreign call ends the straight-line run and may
        // read the counter (getAllocationCounter) or arm/replace it
        // (setters drop the nursery buffer, so pending bytes must land
        // first): flush the exact block bytes before any call emission.
        flushAllocCharge(m);
        if ("foreign".equals(op.op().k())) {
          emitForeign(op, k, m);
        } else if ("primcall".equals(op.op().k())) {
          if (Admission.CLONE_STACK_LABEL.equals(op.op().name())) {
            emitCloneStack(op, k, m);
          } else if (Admission.ALLOC_CURRENT_LABEL.equals(op.op().name())
              || Admission.ALLOC_OTHER_LABEL.equals(op.op().name())) {
            emitAllocCounter(op, k, m);
          } else if (Admission.PANIC_PRIMCALL_LABEL.equals(op.op().name())
              || Admission.ABSENT_ERROR_PRIMCALL_LABEL.equals(op.op().name())) {
            emitPanicPrimcall(op, k, m);
          } else {
            emitStackDecode(op, k, m);
          }
        } else {
          primop(op, k, m, slot);
        }
      }
      case TickE t -> throw new Failure("tick reached code generation");
    }
  }

  /**
   * One block method holds at most this many nested inline {@code let}s.
   * Past it the remainder rides the explicit Haskell stack into a spill
   * block (same shape as a non-tail call frame), so straight-line chains
   * like MassiveArray stay far under the 64 KiB per-method limit no matter
   * how many bindings they hold. 150 lets at the observed ~168 bytes each
   * is ~25 KiB per block method.
   */
  private static final int LET_SPILL_THRESHOLD = 150;

  private void let(LetE let, Cont k, Method m) throws Failure {
    if (m.letDepth >= LET_SPILL_THRESHOLD && trySpillLet(let, k, m)) {
      return;
    }
    m.letDepth++;
    try {
      letInline(let, k, m);
    } finally {
      m.letDepth--;
    }
  }

  /**
   * Outline a deep {@code let} remainder into a spill block. The live
   * locals the remainder needs are pushed onto the explicit Haskell stack
   * (words then refs, INV-STACK-003: nothing live stays only in Java
   * locals) behind a reserve, followed by the spill block's own Info
   * frame so the stack stays decodable in flight; the spill block pops
   * its Info and the spill slots, then emits the remainder with the same
   * continuation. Register banks are untouched, so the 64-register lane
   * cap never binds here. Returns false when the remainder may return
   * to this method's loop head (a self tail call is a cross-method
   * {@code goto} away), leaving the chain inline as before.
   */
  private boolean trySpillLet(LetE let, Cont k, Method m) throws Failure {
    if (m.loopFunction != null && (mentionsLoopApp(let, m.loopFunction) || mentionsLoopCont(k, m.loopFunction))) {
      return false;
    }
    TreeSet<Ident> live = new TreeSet<>((a, b) -> a.key().compareTo(b.key()));
    live.addAll(freeExpr(let, m, Set.of()));
    live.addAll(freeCont(k, m));
    live.removeIf(v -> !m.locals.containsKey(v.key()) || m.zeroWidth.contains(v.key()));
    // Wave 10-4 P1: a fused plusAddr# local rides a dead (null) slot in this
    // method; outlining the remainder into a spill block would resume it in
    // a child method whose plusAddrs map is empty (INV-STACK-003: no unique
    // live Haskell state stays only in the outlined frame). Decline the
    // spill so letInline stays in the current method. W20-5: lane-carried
    // Addr keys ride dead slots with the same constraint.
    if (!m.plusAddrs.isEmpty() || !m.addrLanes.isEmpty()) {
      for (Ident v : live) {
        if (m.plusAddrs.containsKey(v.key())) {
          return false;
        }
      }
    }
    List<Ident> words = new ArrayList<>();
    List<Ident> refs = new ArrayList<>();
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    for (Ident v : live) {
      (outerLocals.get(v.key()).ref() ? refs : words).add(v);
    }
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    Map<String, Join> joins = new HashMap<>(m.joins);
    Map<String, LocalFn> fns = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    Set<String> outerZero = new HashSet<>(m.zeroWidth);
    BlockSpec spec = newBlock(Abi.RETURN_POINT, "<let spill to " + describe(k) + ">");
    spec.wordArgs = 0;
    spec.refArgs = 0;
    spec.wordSlots = words.size();
    spec.refSlots = refs.size();
    // W27: deep let-nests may carry pending block bytes here; both spill
    // exits below (reserve-fail ireturn, spill+ireturn) leave this method,
    // so flush the exact prefix bytes first. The spill block uses a fresh
    // method and starts empty.
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(words.size());
    cb.ldc(refs.size() + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : words) {
      cb.aload(1);
      cb.lload(outerLocals.get(v.key()).slot());
      cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
    }
    for (Ident v : refs) {
      cb.aload(1);
      cb.aload(outerLocals.get(v.key()).slot());
      cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
    }
    cb.aload(1);
    infoLoad(spec.label).accept(cb);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    setNext(infoLoad(spec.label), m);
    cb.ldc(Abi.CONTINUE);
    cb.ireturn();
    List<Ident> wordList = List.copyOf(words);
    List<Ident> refList = List.copyOf(refs);
    // P1: snapshot WHNF eagerly: the spill restores the exact pushed values;
    // later lets in m must not leak into the resume's WHNF set.
    Set<Local> spillWhnf = Set.copyOf(m.knownWhnf);
    spec.body = scb -> guarded(() -> {
      Method rm = new Method(scb, joins, fns, known);
      rm.callerKey = m.callerKey;
      rm.zeroWidth.addAll(outerZero);
      scb.aload(1);
      scb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      scb.pop(); // the spill block's own Info
      for (int i = refList.size() - 1; i >= 0; i--) {
        Ident v = refList.get(i);
        Local l = rm.alloc(true);
        rm.locals.put(v.key(), l);
        rm.repEnv.put(v.key(), outerReps.get(v.key()));
        scb.aload(1);
        scb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
        scb.astore(l.slot());
      }
      for (int i = wordList.size() - 1; i >= 0; i--) {
        Ident v = wordList.get(i);
        Local l = rm.alloc(false);
        rm.locals.put(v.key(), l);
        rm.repEnv.put(v.key(), outerReps.get(v.key()));
        scb.aload(1);
        scb.invokevirtual(CD_FIBER, "popW", MethodTypeDesc.of(CD_long));
        scb.lstore(l.slot());
      }
      // W8-3: spilled live values are unchanged; carry their WHNF status.
      // P1: snapshot taken at spill emission (spillWhnf), not m's later set.
      propagateWhnf(spillWhnf, rm, outerLocals, live);
      letInline(let, k, rm);
    });
    return true;
  }

  /** Any {@code App} of {@code loopFn} in {@code e} (any position: conservative). */
  private static boolean mentionsLoopApp(Expr e, Ident loopFn) {
    return switch (e) {
      case App app -> app.fun().key().equals(loopFn.key());
      case LitE l -> false;
      case ConE c -> false;
      case OpE op -> false;
      case CaseE c -> mentionsLoopApp(c.scrut(), loopFn)
          || c.alts().stream().anyMatch(a -> mentionsLoopApp(a.rhs(), loopFn));
      case LetE l -> l.binds().stream().anyMatch(b -> b.rhs() instanceof Closure cl
          && mentionsLoopApp(cl.body(), loopFn)) || mentionsLoopApp(l.body(), loopFn);
      case TickE t -> mentionsLoopApp(t.body(), loopFn);
    };
  }

  /**
   * W12-4: whether {@code e} applies any member of a join group (by key).
   * Same conservative walk as {@link #mentionsLoopApp} (any position,
   * including under cases and nested lets), but never throws, so it is
   * safe to use as a lowering gate.
   */
  private static boolean mentionsGroupApp(Expr e, Set<String> group) {
    return switch (e) {
      case App app -> group.contains(app.fun().key());
      case LitE l -> false;
      case ConE c -> false;
      case OpE op -> false;
      case CaseE c -> mentionsGroupApp(c.scrut(), group)
          || c.alts().stream().anyMatch(a -> mentionsGroupApp(a.rhs(), group));
      case LetE l -> l.binds().stream().anyMatch(b -> b.rhs() instanceof Closure cl
          && mentionsGroupApp(cl.body(), group)) || mentionsGroupApp(l.body(), group);
      case TickE t -> mentionsGroupApp(t.body(), group);
    };
  }

  /**
   * Whether {@code k} can run a self tail call inline in the current
   * method: alternative right-hand sides of an in-flight case do, join
   * targets do not (their bodies run in their own methods).
   */
  private static boolean mentionsLoopCont(Cont k, Ident loopFn) {
    return switch (k) {
      case Tail t -> false;
      case ToBlock tb -> false;
      case Scrut s -> mentionsLoopApp(s.caseE().scrut(), loopFn)
          || s.caseE().alts().stream().anyMatch(a -> mentionsLoopApp(a.rhs(), loopFn))
          || mentionsLoopCont(s.outer(), loopFn);
    };
  }

  /** W12-4: maximum members of one multi-join state machine. */
  private static final int MULTI_JOIN_MAX_MEMBERS = 6;
  /**
   * W12-4: node budget for one multi-join state machine (sum over member
   * bodies, via {@link Wave9Region#countNodesFull}). Members that outline
   * case dispatch keep the shared method compact; anything larger keeps
   * one block per join.
   */
  private static final int MULTI_JOIN_NODE_BUDGET = 128;

  /**
   * W12-4: per-position lane kind of a join member's formals: 0 for a
   * zero-width formal, 1 for a word lane, 2 for a reference lane. Members
   * of one state machine must agree element-wise, so every member reads
   * and writes the shared parameter slots in the same order.
   */
  private static List<Byte> joinLaneShape(Closure cl) {
    List<Byte> out = new ArrayList<>(cl.args().size());
    for (Binder a : cl.args()) {
      if (isVoidFormal(a)) {
        out.add((byte) 0);
      } else if (a.reps().size() != 1) {
        return null;
      } else if (a.reps().get(0).isRef()) {
        out.add((byte) 2);
      } else {
        out.add((byte) 1);
      }
    }
    return out;
  }

  /**
   * W12-4: try lowering a recursive group of two or more joins with
   * identical lane shapes to one shared state-machine block. Returns false
   * without emitting anything when any gate refuses; the caller then
   * lowers one block per join.
   *
   * <p>Gates (all fail-closed): no-escape recursive group, tail
   * continuation, 2..6 members, every member a closure, identical
   * formal lane shapes, register capacity for the state word plus member
   * and free lanes, a small AST node budget, and no enclosing machine
   * (nested multi-join groups keep the outlined shape).
   *
   * <p>The shared block takes the member state as its first word lane,
   * then the member parameters in jump order, then the group free
   * variables; its body loads them once, hoists fuel, and dispatches on
   * the state via {@code tableswitch}. In-machine jumps move arguments
   * into the shared slots, set the state local, and {@code goto} the
   * dispatch head (one hoisted fuel poll per transition, spill plus
   * {@code YIELD} on exhaustion). Jumps from any other method transfer
   * with the state word prepended. Every exit writes registers plus
   * {@code f.next} before returning, so INV-STACK-001/002/003 hold at
   * every safe point exactly as in the outlined shape.
   */
  private boolean tryMultiJoin(LetE let, Cont k, Method m) throws Failure {
    if (!let.noEscape() || !let.rec()) {
      return false;
    }
    if (!(k instanceof Tail)) {
      return false;
    }
    if (m.multiJoinLabel != -1) {
      return false;
    }
    int n = let.binds().size();
    if (n < 2 || n > MULTI_JOIN_MAX_MEMBERS) {
      return false;
    }
    List<Closure> members = new ArrayList<>(n);
    for (Bind b : let.binds()) {
      if (!(b.rhs() instanceof Closure cl)) {
        return false;
      }
      members.add(cl);
    }
    List<Byte> shape = joinLaneShape(members.get(0));
    if (shape == null) {
      return false;
    }
    for (int i = 1; i < n; i++) {
      if (!shape.equals(joinLaneShape(members.get(i)))) {
        return false;
      }
    }
    Set<String> group = new LinkedHashSet<>();
    for (Bind b : let.binds()) {
      group.add(b.binder().id().key());
    }
    // W12-4: the state machine is only for mutually tail-recursive joins:
    // every member must apply at least one group member, or the group
    // keeps one block per join.
    for (Closure cl : members) {
      if (!mentionsGroupApp(cl.body(), group)) {
        return false;
      }
    }
    TreeSet<Ident> free = new TreeSet<>((a, b) -> a.key().compareTo(b.key()));
    for (Closure cl : members) {
      Set<String> bound = new LinkedHashSet<>();
      for (Binder a : cl.args()) {
        bound.add(a.id().key());
      }
      for (Ident v : freeExpr(cl.body(), m, group)) {
        if (!bound.contains(v.key())) {
          free.add(v);
        }
      }
    }
    free.addAll(freeCont(k, m));
    free.removeIf(v -> group.contains(v.key()));
    List<Ident> freeList = List.copyOf(free);
    List<Rep> paramReps = new ArrayList<>();
    for (Binder a : members.get(0).args()) {
      paramReps.addAll(a.reps());
    }
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    for (Ident v : freeList) {
      paramReps.add(repOf(v, outerLocals));
    }
    int[] lanes = laneCountsOfReps(paramReps);
    if (lanes[0] + 1 > Abi.REGISTER_CAPACITY || lanes[1] > Abi.REGISTER_CAPACITY) {
      return false;
    }
    int total = 0;
    for (Closure cl : members) {
      int c = Wave9Region.countNodesFull(cl.body(), MULTI_JOIN_NODE_BUDGET - total);
      if (c > MULTI_JOIN_NODE_BUDGET - total) {
        return false;
      }
      total += c;
    }
    BlockSpec spec = newBlock(Abi.JOIN, "<multi-join>");
    spec.wordArgs = lanes[0] + 1;
    spec.refArgs = lanes[1];
    Map<String, Join> scope = new HashMap<>(m.joins);
    for (int i = 0; i < n; i++) {
      Bind b = let.binds().get(i);
      scope.put(b.binder().id().key(),
          new Join(spec.label, ((Closure) b.rhs()).args(), freeList, true, i));
    }
    m.joins.putAll(scope);
    Map<String, Join> joinsForBody = new HashMap<>(scope);
    Map<String, LocalFn> fnsForBody = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    Set<Local> machineWhnf = Set.copyOf(m.knownWhnf);
    List<Binder> firstFormals = List.copyOf(members.get(0).args());
    spec.body = cb -> guarded(() -> {
      Method mm = new Method(cb, joinsForBody, fnsForBody, known);
      mm.callerKey = m.callerKey;
      mm.allowInlineCase = false;
      mm.smallFrame = false;
      mm.multiJoinLabel = spec.label;
      Counter c = new Counter();
      // Entry register image: state word first, then member parameters in
      // jump order (non-void formals only), then free variables. Every
      // member shares the lane order by the shape gate above.
      Local stateLocal = mm.alloc(false);
      mm.multiJoinState = stateLocal;
      loadParam(cb, stateLocal, c);
      List<Local> params = new ArrayList<>();
      for (Binder a : firstFormals) {
        if (isVoidFormal(a)) {
          continue;
        }
        Local l = mm.alloc(a.reps().get(0).isRef());
        loadParam(cb, l, c);
        params.add(l);
      }
      mm.multiJoinParams = params;
      for (Ident v : freeList) {
        Local l = mm.alloc(outerLocals.get(v.key()).ref());
        mm.locals.put(v.key(), l);
        mm.repEnv.put(v.key(), outerReps.get(v.key()));
        loadParam(cb, l, c);
      }
      mm.multiJoinFree = freeList;
      // W8-3: free variables carry the same values; keep WHNF status.
      propagateWhnf(machineWhnf, mm, outerLocals, freeList);
      hoistFuel(mm);
      Label head = cb.newLabel();
      mm.multiJoinHead = head;
      cb.labelBinding(head);
      Label bad = cb.newLabel();
      List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
      List<Label> targets = new ArrayList<>();
      for (int i = 0; i < n; i++) {
        Label t = cb.newLabel();
        targets.add(t);
        cases.add(java.lang.classfile.instruction.SwitchCase.of(i, t));
      }
      cb.lload(stateLocal.slot());
      cb.l2i();
      cb.tableswitch(0, n - 1, bad, cases);
      // Entry scope snapshot: parameter slots plus free variables are
      // shared across members, so each member emission restores this
      // scope first and maps only its own formals over the slots.
      Map<String, Local> entryLocals = new HashMap<>(mm.locals);
      Map<String, Rep> entryReps = new HashMap<>(mm.repEnv);
      Set<String> entryZero = new HashSet<>(mm.zeroWidth);
      Map<String, Join> entryJoins = new HashMap<>(mm.joins);
      Map<String, LocalFn> entryFns = new HashMap<>(mm.fns);
      Map<String, InlineJoin> entryInline = new HashMap<>(mm.inlineJoins);
      Map<String, PlusBinding> entryPlus = new HashMap<>(mm.plusAddrs);
      Set<Local> entryWhnf = Set.copyOf(mm.knownWhnf);
      for (int i = 0; i < n; i++) {
        cb.labelBinding(targets.get(i));
        mm.locals.clear();
        mm.locals.putAll(entryLocals);
        mm.repEnv.clear();
        mm.repEnv.putAll(entryReps);
        mm.zeroWidth.clear();
        mm.zeroWidth.addAll(entryZero);
        mm.joins.clear();
        mm.joins.putAll(entryJoins);
        mm.fns.clear();
        mm.fns.putAll(entryFns);
        mm.inlineJoins.clear();
        mm.inlineJoins.putAll(entryInline);
        mm.plusAddrs.clear();
        mm.plusAddrs.putAll(entryPlus);
        mm.knownWhnf.retainAll(entryWhnf);
        int pi = 0;
        for (Binder a : members.get(i).args()) {
          if (isVoidFormal(a)) {
            mm.zeroWidth.add(a.id().key());
            continue;
          }
          mm.locals.put(a.id().key(), params.get(pi));
          mm.repEnv.put(a.id().key(), a.reps().get(0));
          pi++;
        }
        expr(members.get(i).body(), k, mm);
      }
      cb.labelBinding(bad);
      cb.aload(1);
      cb.ldc("bad join state");
      cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
      cb.ireturn();
    });
    expr(let.body(), k, m);
    return true;
  }

  /**
   * W12-4: an in-machine jump to a multi-join member. The new state plus
   * arguments are parallel-copied into the shared slots (identity moves
   * need no code; a destination that a later source still reads goes
   * through a temporary, mirroring {@link #selfTailCallJoin}), then the
   * hoisted fuel poll either spills state, arguments, and free variables
   * to the registers plus {@code f.next} and yields, or {@code goto}s the
   * dispatch head: no register spill, no dispatcher visit on the fast
   * path. INV-STACK-003 holds at the yield exactly as in the outlined
   * backedge.
   */
  private void multiJoinJump(int state, int label, List<Val> vals, List<Ident> free, Method m)
      throws Failure {
    // W27: in-machine transition to the shared dispatch head (a merge
    // target) — flush first so iterations stay exact.
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    List<Val> sources = new ArrayList<>(vals.size() + 1);
    sources.add(new Val(null, (long) state));
    sources.addAll(vals);
    List<Local> dests = new ArrayList<>(vals.size() + 1);
    dests.add(m.multiJoinState);
    dests.addAll(m.multiJoinParams);
    if (sources.size() != dests.size()) {
      throw new Failure("multi-join jump arity " + vals.size() + " does not match machine parameters "
          + (dests.size() - 1));
    }
    List<Local> temps = new ArrayList<>();
    List<Boolean> identity = new ArrayList<>();
    for (int i = 0; i < sources.size(); i++) {
      Val v = sources.get(i);
      Local dst = dests.get(i);
      if (v.local() != null && v.local().slot() == dst.slot() && v.local().ref() == dst.ref()) {
        temps.add(null);
        identity.add(true);
        continue;
      }
      identity.add(false);
      boolean threatened = false;
      for (int j = i + 1; j < sources.size(); j++) {
        Val w = sources.get(j);
        if (w.local() != null && w.local().slot() == dst.slot() && w.local().ref() == dst.ref()) {
          threatened = true;
          break;
        }
      }
      if (threatened) {
        Local t = m.alloc(v.ref());
        load(v, cb);
        store(t, cb);
        temps.add(t);
      } else {
        temps.add(null);
      }
    }
    Label go = cb.newLabel();
    pollFuel(m, go);
    List<Val> spill = new ArrayList<>(sources.size() + free.size());
    spill.addAll(sources);
    for (Ident v : free) {
      spill.add(new Val(m.local(v), null));
    }
    yieldAt(label, spill, m);
    cb.labelBinding(go);
    for (int i = 0; i < sources.size(); i++) {
      if (identity.get(i) || temps.get(i) != null) {
        continue;
      }
      load(sources.get(i), cb);
      store(dests.get(i), cb);
    }
    for (int i = 0; i < sources.size(); i++) {
      Local t = temps.get(i);
      if (t == null) {
        continue;
      }
      load(new Val(t, null), cb);
      store(dests.get(i), cb);
    }
    cb.goto_(m.multiJoinHead);
  }

  /**
   * W17-3: an in-supermethod transition to plan member {@code state}. The
   * new state plus the evaluated arguments are parallel-copied into the
   * shared union slots (identity moves need no code; a destination that a
   * later source still reads goes through a temporary, mirroring {@link
   * #multiJoinJump}), then the hoisted fuel poll either spills state,
   * arguments, and the target block into the registers plus {@code f.next}
   * and yields, or {@code goto}s the dispatch head: no register spill, no
   * dispatcher visit on the fast path. INV-STACK-003 holds at the yield
   * exactly as in the outlined backedge: the registers plus {@code f.next}
   * fully describe the resume state (resume re-enters through the target
   * member's normal {@code b<N>}/{@code $direct} entrypoints), and the
   * fast path touches only JVM locals.
   */
  private void sccTransition(int state, List<Val> vals, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    SccSupermethodLowering.Plan plan = m.scc.plan();
    SccSupermethodLowering.Member target = plan.members().get(state);
    List<Local> dests = new ArrayList<>(vals.size() + 1);
    dests.add(m.scc.state());
    int vi = 0;
    int wk = 0;
    int rk = 0;
    for (Binder a : target.closure().args()) {
      if (SccSupermethodLowering.isVoidBinder(a)) {
        continue;
      }
      if (vi >= vals.size()) {
        throw new Failure("SCC tail arity mismatch for " + target.key());
      }
      Val v = vals.get(vi++);
      if (a.reps().size() != 1 || (v.ref() != a.reps().get(0).isRef())) {
        throw new Failure("SCC tail lane mismatch for " + target.key());
      }
      if (v.ref()) {
        if (rk >= m.scc.refSlots().size()) {
          throw new Failure("SCC tail ref overflow for " + target.key());
        }
        dests.add(m.scc.refSlots().get(rk++));
      } else {
        if (wk >= m.scc.wordSlots().size()) {
          throw new Failure("SCC tail word overflow for " + target.key());
        }
        dests.add(m.scc.wordSlots().get(wk++));
      }
    }
    if (vi != vals.size()) {
      throw new Failure("SCC tail arity mismatch for " + target.key());
    }
    List<Val> sources = new ArrayList<>(vals.size() + 1);
    sources.add(new Val(null, (long) state));
    sources.addAll(vals);
    List<Local> temps = new ArrayList<>();
    List<Boolean> identity = new ArrayList<>();
    for (int i = 0; i < sources.size(); i++) {
      Val v = sources.get(i);
      Local dst = dests.get(i);
      // W21-5: loop-invariant parameters (arg_i == formal_i, e.g. an
      // unchanged dictionary reference) need no copy or shuffle; see
      // SccSupermethodLowering#isSameSlot.
      if (SccSupermethodLowering.isSameSlot(v, dst)) {
        temps.add(null);
        identity.add(true);
        continue;
      }
      identity.add(false);
      boolean threatened = false;
      for (int j = i + 1; j < sources.size(); j++) {
        Val w = sources.get(j);
        if (w.local() != null && w.local().slot() == dst.slot() && w.local().ref() == dst.ref()) {
          threatened = true;
          break;
        }
      }
      if (threatened) {
        Local t = m.alloc(v.ref());
        load(v, cb);
        store(t, cb);
        temps.add(t);
      } else {
        temps.add(null);
      }
    }
    Label go = cb.newLabel();
    pollFuel(m, go);
    Integer lab = entryLabel.get(target.key());
    if (lab == null) {
      throw new Failure("SCC target has no entry block: " + target.key());
    }
    yieldAt(lab, spillView(sources), m);
    cb.labelBinding(go);
    for (int i = 0; i < sources.size(); i++) {
      if (identity.get(i) || temps.get(i) != null) {
        continue;
      }
      load(sources.get(i), cb);
      store(dests.get(i), cb);
    }
    for (int i = 0; i < sources.size(); i++) {
      Local t = temps.get(i);
      if (t == null) {
        continue;
      }
      load(new Val(t, null), cb);
      store(dests.get(i), cb);
    }
    cb.goto_(m.scc.head());
  }

  /**
   * W17-3: the register image spilled on an {@code scc$} fuel-exhaustion
   * yield. The state word is dropped (it is implied by {@code f.next},
   * which names the target member's block); the argument values ride in
   * lane order exactly as the target's register-lane entry prologue reads
   * them back.
   */
  private static List<Val> spillView(List<Val> sources) {
    return List.copyOf(sources.subList(1, sources.size()));
  }

  /**
   * W17-3: emit every admitted {@code scc$<id>} supermethod: a private
   * instance method {@code (Fiber, long state, long * W, Object * R) -> int}
   * whose body hoists fuel once, dispatches on the state via {@code
   * tableswitch}, and compiles each member body inline with its formals
   * bound positionally to the shared union slots. Member-target tail calls
   * inside divert to {@link #sccTransition}; every other position compiles
   * through the shared {@code expr} machinery, so non-tail calls push
   * their normal {@code RETURN_POINT} frames and suspend through
   * {@code Abi} identically to standalone functions.
   *
   * <p>Runs in {@code buildClass} right after the {@code $direct} fixpoint
   * (forwarders already swapped in); return/continuation blocks created
   * while compiling arms join the trailing block sweep, exactly like the
   * {@code $direct} fixpoint above.
   */
  private void emitSccSupermethods(ClassBuilder clb) {
    for (SccSupermethodLowering.Plan plan : sccPlans) {
      int words = plan.wordSlots();
      int refs = plan.refSlots();
      owner = plan.members().get(0).id();
      clb.withMethodBody(plan.methodName(),
          SccSupermethodLowering.supermethodMt(words, refs),
          ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL, cb -> guarded(() -> {
            Method mm = new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
            // Admitted members bind no local known functions (checked at
            // admission), so no per-member LocalFunctions scope is needed:
            // joins use the per-arm scope maps below, top-level references
            // resolve through the shared admission tables.
            mm.smallFrame = false;
            mm.allowInlineCase = true;
            // Positional union slots alias the JVM parameters directly:
            // this=0, fiber=1, state(long)=2..3, words from 4, then refs.
            Local stateLocal = new Local(2, false);
            List<Local> wordSlots = new ArrayList<>(words);
            for (int i = 0; i < words; i++) {
              wordSlots.add(new Local(4 + 2 * i, false));
            }
            List<Local> refSlots = new ArrayList<>(refs);
            for (int i = 0; i < refs; i++) {
              refSlots.add(new Local(4 + 2 * words + i, true));
            }
            mm.next = 4 + 2 * words + refs;
            mm.scc = new SccCtx(plan, List.copyOf(wordSlots), List.copyOf(refSlots), stateLocal,
                cb.newLabel());
            hoistFuel(mm);
            cb.labelBinding(mm.scc.head());
            Label bad = cb.newLabel();
            List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
            List<Label> targets = new ArrayList<>();
            for (int i = 0; i < plan.members().size(); i++) {
              Label t = cb.newLabel();
              targets.add(t);
              cases.add(java.lang.classfile.instruction.SwitchCase.of(i, t));
            }
            cb.lload(stateLocal.slot());
            cb.l2i();
            cb.tableswitch(0, plan.members().size() - 1, bad, cases);
            Map<String, Local> entryLocals = new HashMap<>(mm.locals);
            Map<String, Rep> entryReps = new HashMap<>(mm.repEnv);
            Set<String> entryZero = new HashSet<>(mm.zeroWidth);
            Map<String, Join> entryJoins = new HashMap<>(mm.joins);
            Map<String, LocalFn> entryFns = new HashMap<>(mm.fns);
            Map<String, InlineJoin> entryInline = new HashMap<>(mm.inlineJoins);
            Map<String, PlusBinding> entryPlus = new HashMap<>(mm.plusAddrs);
            Set<Local> entryWhnf = Set.copyOf(mm.knownWhnf);
            for (int i = 0; i < plan.members().size(); i++) {
              SccSupermethodLowering.Member member = plan.members().get(i);
              owner = member.id();
              cb.labelBinding(targets.get(i));
              mm.locals.clear();
              mm.locals.putAll(entryLocals);
              mm.repEnv.clear();
              mm.repEnv.putAll(entryReps);
              mm.zeroWidth.clear();
              mm.zeroWidth.addAll(entryZero);
              mm.joins.clear();
              mm.joins.putAll(entryJoins);
              mm.fns.clear();
              mm.fns.putAll(entryFns);
              mm.inlineJoins.clear();
              mm.inlineJoins.putAll(entryInline);
              mm.plusAddrs.clear();
              mm.plusAddrs.putAll(entryPlus);
              mm.knownWhnf.retainAll(entryWhnf);
              // Slot-identity proofs from a sibling arm never cross over:
              // union slots are rebinding-shared, so per-arm constructor
              // and field provenance restarts empty (mirrors the WHNF
              // retain above at the slot-identity discipline).
              mm.optimisticCtors.clear();
              mm.optimisticWhnfFields.clear();
              mm.optimisticFieldCtors.clear();
              mm.optimisticFieldLocals.clear();
              int wk = 0;
              int rk = 0;
              for (Binder a : member.closure().args()) {
                if (SccSupermethodLowering.isVoidBinder(a)) {
                  mm.zeroWidth.add(a.id().key());
                  continue;
                }
                if (a.reps().size() != 1) {
                  throw new Failure("SCC member formal has several representations: " + a.id());
                }
                Local slot = a.reps().get(0).isRef()
                    ? mm.scc.refSlots().get(rk++)
                    : mm.scc.wordSlots().get(wk++);
                mm.locals.put(a.id().key(), slot);
                mm.repEnv.put(a.id().key(), a.reps().get(0));
              }
              // W17-HF2: per-arm self-loop. The arm's own head label plus
              // this member as the loop function routes f_i -> f_i tail
              // calls through the shared selfTailCall path (direct goto,
              // zero state store, zero tableswitch dispatch), sharing the
              // SCC-hoisted fuel local so fuel/yield accounting is exact on
              // both the self-loop and cross-member transitions
              // (INV-STACK-004). loopLabel names the member's own entry
              // block, so a fuel-exhaustion yield resumes exactly where the
              // cross-member transition would resume. Restored afterwards so
              // sibling arms start clean.
              Integer armEntry = entryLabel.get(member.key());
              if (armEntry == null) {
                throw new Failure("SCC member has no entry block: " + member.key());
              }
              Label armHead = cb.newLabel();
              cb.labelBinding(armHead);
              List<Local> armParams = new ArrayList<>(member.closure().args().size());
              for (Binder a : member.closure().args()) {
                armParams.add(SccSupermethodLowering.isVoidBinder(a)
                    ? null
                    : mm.locals.get(a.id().key()));
              }
              Ident savedLoopFunction = mm.loopFunction;
              List<Local> savedLoopParams = mm.loopParams;
              Label savedLoopHead = mm.loopHead;
              int savedLoopLabel = mm.loopLabel;
              int savedLoopArity = mm.loopArity;
              List<Local> savedLoopExtra = mm.loopExtra;
              mm.loopHead = armHead;
              mm.loopFunction = member.id();
              // Void formals occupy null lanes (as in emitFunctionTail);
              // ArrayList (not List.copyOf) tolerates those nulls.
              mm.loopParams = new ArrayList<>(armParams);
              mm.loopLabel = armEntry;
              mm.loopArity = member.closure().args().size();
              mm.loopExtra = List.of();
              expr(member.closure().body(), new Tail(), mm);
              mm.loopFunction = savedLoopFunction;
              mm.loopParams = savedLoopParams;
              mm.loopHead = savedLoopHead;
              mm.loopLabel = savedLoopLabel;
              mm.loopArity = savedLoopArity;
              mm.loopExtra = savedLoopExtra;
            }
            cb.labelBinding(bad);
            cb.aload(1);
            cb.ldc("bad scc state");
            cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
            cb.ireturn();
          }));
    }
    // Blocks created while compiling arms (return/continuation/thunk/join
    // blocks) are ordinary methods: sweep them like the $direct fixpoint.
    for (int i = 0; i < blocks.size(); i++) {
      BlockSpec b = blocks.get(i);
      if (b.body != null && !b.bodyEmitted) {
        b.bodyEmitted = true;
        owner = b.owner;
        clb.withMethodBody("b" + b.label, MT_BLOCK, ClassFile.ACC_PRIVATE, b.body);
      }
    }
  }

  /**
   * Wave 9-3: try lowering a bounded non-recursive {@code let-no-escape} join
   * inline in the current method. On commit, jumps to the join evaluate
   * their arguments, parallel-move them into dedicated parameter slots, and
   * goto the region label; the join right-hand side runs at that label in
   * the exact same enclosing loop/tail context, so a tail jump back to an
   * enclosing {@code selfTailCall}/{@code selfTailCallJoin} loop target still
   * sees the intra-method loop head. The commit is atomic: every mentioning
   * case provably dispatches in this method with zero enter-then-case
   * continuation block, every mentioning scrutinee provably emits
   * block-free, and the inlined copies stay under the let-spill budget, so
   * no child block method can reference the method-local label. Returns
   * false without emitting anything when any gate refuses; the caller then
   * lowers the join as a block.
   */
  private boolean tryInlineRegion(LetE let, Cont k, Method m) throws Failure {
    Wave9Region.RegionPlan plan = Wave9Region.analyze(let);
    if (plan == null || !(k instanceof Tail) || !m.allowInlineCase) {
      return false;
    }
    if (m.inlineJoins.containsKey(plan.key())) {
      return false;
    }
    if (m.inlinedCases + plan.tCount() > 3) {
      return false;
    }
    // P2: the inlined copies emit nested lets into this same method, so the
    // deepest copy must stay under the spill threshold. m.letDepth already
    // counts this very let (Codegen.let incremented before letInline).
    if (m.letDepth + plan.maxChildLetDepth() >= LET_SPILL_THRESHOLD) {
      return false;
    }
    // P1: a nullary call of a local known function or join outlines in
    // scrutinee position, so no mentioning case may carry one.
    for (CaseE c : Wave9Region.mentioningCases(plan)) {
      if (scrutineeNamesLocalOrJoin(c.scrut(), m)) {
        return false;
      }
    }
    if (m.inlinedWhnfNodes + plan.nodeTotal() > MAX_PROVEN_METHOD_NODES) {
      return false;
    }
    Wave9Region.JumpCheck jumps = Wave9Region.checkJumps(plan);
    if (!jumps.ok() || jumps.jumps() == 0) {
      return false;
    }
    Closure cl = plan.closure();
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    Map<String, Join> outerJoins = new HashMap<>(m.joins);
    Map<String, LocalFn> outerFns = new HashMap<>(m.fns);
    Set<String> outerZero = new HashSet<>(m.zeroWidth);
    Map<String, InlineJoin> outerInline = new HashMap<>(m.inlineJoins);
    Set<Local> outerWhnf = Set.copyOf(m.knownWhnf);
    List<Local> slots = new ArrayList<>();
    for (Binder a : cl.args()) {
      if (isVoidFormal(a)) {
        continue;
      }
      slots.add(m.alloc(a.reps().get(0).isRef()));
    }
    CodeBuilder cb = m.cb;
    Label storeLabel = cb.newLabel();
    Label bodyLabel = cb.newLabel();
    Label endLabel = cb.newLabel();
    // Layout: the entry jumps over the right-hand side to the body; the body
    // jumps back to the right-hand side label. No guard goto is emitted after
    // either copy: every lowering path with a tail continuation provably ends
    // in ireturn/goto (the same property every block body relies on), and an
    // unreachable guard branch breaks ClassFile construction.
    m.inlineJoins.put(plan.key(), new InlineJoin(storeLabel, cl.args(), slots));
    cb.goto_(bodyLabel);
    cb.labelBinding(storeLabel);
    int vi = 0;
    for (Binder a : cl.args()) {
      if (isVoidFormal(a)) {
        m.zeroWidth.add(a.id().key());
        continue;
      }
      Local s = slots.get(vi++);
      m.locals.put(a.id().key(), s);
      m.repEnv.put(a.id().key(), a.reps().get(0));
      // W20-5: same-method inline-join rebind hides any outer lane entry.
      m.addrLanes.remove(a.id().key());
    }
    expr(cl.body(), k, m);
    cb.labelBinding(bodyLabel);
    expr(let.body(), k, m);
    cb.labelBinding(endLabel);
    m.locals.clear();
    m.locals.putAll(outerLocals);
    m.repEnv.clear();
    m.repEnv.putAll(outerReps);
    m.joins.clear();
    m.joins.putAll(outerJoins);
    m.fns.clear();
    m.fns.putAll(outerFns);
    m.zeroWidth.clear();
    m.zeroWidth.addAll(outerZero);
    m.inlineJoins.clear();
    m.inlineJoins.putAll(outerInline);
    m.knownWhnf.retainAll(outerWhnf);
    m.inlinedWhnfNodes += plan.nodeTotal();
    return true;
  }

  /*
   * Wave 10-4: try fusing {@code case plusAddr#(base, delta) of r -> body}.
   * When every use of {@code r} in the single default body is a fused
   * dereference, the transient is never materialized: {@code r} is bound to
   * a dead (null) slot so scope machinery keeps working, the fusion is
   * recorded, and the body emits with fused calls. Any value use, capture,
   * or shadowing refuses (returns false) so the caller lowers the plus
   * normally. Only runs with a null chain slot; otherwise-chained plus
   * cases keep the legacy path.
   */
  /**
   * W20-5: fuse {@code case plusAddr#(base, delta) of r -> body} when
   * {@code base} is lane-carried. The carrier validation runs once at the
   * case site ({@link Addr#validatePlusLane}, same checks as the unfused
   * {@code plusAddr#}); the advanced offset is a wrapping add (bit-identical
   * to the unfused token arithmetic, whose overflow is refused exactly once
   * at use). {@code r} is bound to a dead slot plus a lane entry instead
   * of a boxed transient, so consumers lower to static 2-lane calls and
   * self-tail backedges forward lanes with zero {@code new Addr} per
   * iteration. Fails closed (returns false) on any shape surprise, leaving
   * the boxed/generic paths to materialize.
   */
  private boolean tryLanePlusCase(CaseE c, Cont k, Method m) throws Failure {
    if (!(c.scrut() instanceof OpE op) || !"primop".equals(op.op().k())
        || !"plusAddr#".equals(op.op().name()) || op.args().size() != 2) {
      return false;
    }
    if (c.alts().size() != 1) {
      return false;
    }
    Alt alt = c.alts().get(0);
    if (!alt.c().equals("default") || !alt.binders().isEmpty()) {
      return false;
    }
    if (isVoidFormal(c.binder()) || c.binder().reps().size() != 1
        || c.binder().reps().get(0) != Rep.ADDR) {
      return false;
    }
    if (!(op.args().get(0) instanceof VarArg base)) {
      return false;
    }
    LaneBinding bb = m.addrLanes.get(base.id().key());
    if (bb == null) {
      return false;
    }
    Arg delta = op.args().get(1);
    if (delta instanceof VarArg dv) {
      Local dl = m.locals.get(dv.id().key());
      if (dl == null || dl.ref() || m.addrLanes.containsKey(dv.id().key())) {
        return false;
      }
    } else if (!(delta instanceof LitArg)) {
      return false;
    }
    String r = c.binder().id().key();
    // A shadowed binder would clobber a live slot (boxed and lane alike);
    // decline so the generic path binds a genuine object.
    if (m.plusAddrs.containsKey(r) || m.zeroWidth.contains(r)
        || m.locals.containsKey(r) || m.joins.containsKey(r) || m.fns.containsKey(r)
        || m.inlineJoins.containsKey(r)) {
      return false;
    }
    // Validate the carrier lanes once, exactly the unfused checks.
    int deltaSlot = wordSlot(delta, m);
    m.cb.aload(bb.owner().slot());
    m.cb.invokestatic(CD_ADDR, "validatePlusLane", MT_ADDR_VALIDATE_PLUS_LANE);
    Local rOff = m.alloc(false);
    m.cb.lload(bb.off().slot());
    m.cb.lload(deltaSlot);
    m.cb.ladd();
    m.cb.lstore(rOff.slot());
    Local prevLocal = m.locals.get(r);
    Rep prevRep = m.repEnv.get(r);
    boolean prevZero = m.zeroWidth.contains(r);
    LaneBinding prevLane = m.addrLanes.get(r);
    Local rl = m.bind(c.binder());
    if (rl != null) {
      m.cb.aconst_null();
      m.cb.astore(rl.slot());
    }
    m.addrLanes.put(r, new LaneBinding(bb.owner(), rOff));
    try {
      expr(alt.rhs(), k, m);
    } finally {
      if (prevLane == null) {
        m.addrLanes.remove(r);
      } else {
        m.addrLanes.put(r, prevLane);
      }
      if (prevLocal == null) {
        m.locals.remove(r);
      } else {
        m.locals.put(r, prevLocal);
      }
      if (prevRep == null) {
        m.repEnv.remove(r);
      } else {
        m.repEnv.put(r, prevRep);
      }
      if (!prevZero) {
        m.zeroWidth.remove(r);
      }
    }
    return true;
  }

  private boolean tryScalarPlusCase(CaseE c, Cont k, Method m) throws Failure {
    if (!(c.scrut() instanceof OpE op) || !"primop".equals(op.op().k())
        || !"plusAddr#".equals(op.op().name()) || op.args().size() != 2) {
      return false;
    }
    if (c.alts().size() != 1) {
      return false;
    }
    Alt alt = c.alts().get(0);
    if (!alt.c().equals("default") || !alt.binders().isEmpty()) {
      return false;
    }
    if (isVoidFormal(c.binder()) || c.binder().reps().size() != 1
        || c.binder().reps().get(0) != Rep.ADDR) {
      return false;
    }
    if (!(op.args().get(0) instanceof VarArg base)
        || !m.locals.containsKey(base.id().key())
        || !m.locals.get(base.id().key()).ref()) {
      return false;
    }
    // W20-5: lane-carried bases fuse through the lane path (which tracks
    // (owner, offset) pairs without materializing); the boxed path below
    // would read a dead slot.
    if (m.addrLanes.containsKey(base.id().key())) {
      return false;
    }
    Arg delta = op.args().get(1);
    if (delta instanceof VarArg dv) {
      Local dl = m.locals.get(dv.id().key());
      if (dl == null || dl.ref()) {
        return false;
      }
    } else if (!(delta instanceof LitArg)) {
      return false;
    }
    String r = c.binder().id().key();
    // Wave 10-4 P1 (delta fix 2): a plus-bound transient or a zero-width
    // name as the case binder can never fuse: refuse outright. Shadowing a
    // live method local also refuses fusion — binding it would overwrite
    // m.locals with a dead null slot (poisoning the outer continuation) or
    // loop resolvePlus forever — and instead falls back to a clean unfused
    // lowering under a freshened binder (see tryShadowedPlusCase), so the
    // outer slot survives for k and the specified bytes are read.
    if (m.plusAddrs.containsKey(r) || m.zeroWidth.contains(r)) {
      return false;
    }
    if (m.locals.containsKey(r) || m.joins.containsKey(r) || m.fns.containsKey(r)
        || m.inlineJoins.containsKey(r)) {
      return tryShadowedPlusCase(c, alt, k, m);
    }
    Map<String, PlusBinding> env = new HashMap<>(m.plusAddrs);
    env.put(r, new PlusBinding(base.id().key(), delta));
    Set<String> prot = protectedKeys(env);
    // Method-scope names the fused walk must never rebind: shadowing one
    // would clobber the live slot the outer continuation still reads.
    Set<String> scope = new HashSet<>(m.locals.keySet());
    scope.addAll(m.zeroWidth);
    if (!plusUsesFusible(alt.rhs(), env, prot, scope)) {
      return false;
    }
    // Wave 10-4 P4: strict validation at the case site. Unfused
    // plusAddr# validates the carrier when the scrutinee runs, even when
    // the bound transient is never used or only used on an untaken branch;
    // emit the same zero-allocation validation here so unused or
    // conditionally used binders refuse identically instead of answering 0.
    // A chained base (itself plus-bound in this method) needs no fresh
    // check: the outer case site already validated the root carrier, and
    // the outer transient is always a genuine Addr, so the unfused inner
    // plusAddr# over it cannot refuse.
    if (!m.plusAddrs.containsKey(base.id().key())) {
      Local baseLocal = m.locals.get(base.id().key());
      int deltaSlot = wordSlot(delta, m);
      m.cb.aload(baseLocal.slot());
      m.cb.lload(deltaSlot);
      m.cb.invokestatic(CD_ADDR, "validatePlusCarrier", MT_ADDR_VALIDATE_PLUS_CARRIER);
    }
    Local prevLocal = m.locals.get(r);
    Rep prevRep = m.repEnv.get(r);
    boolean prevZero = m.zeroWidth.contains(r);
    Local rl = m.bind(c.binder());
    if (rl != null) {
      // Dead slot: nothing on a fused path reads it (spills save/restore
      // the null harmlessly); any walk hole surfaces as a loud NPE rather
      // than an uninitialized-local verifier failure.
      m.cb.aconst_null();
      m.cb.astore(rl.slot());
    }
    Map<String, PlusBinding> saved = new HashMap<>(m.plusAddrs);
    m.plusAddrs.put(r, new PlusBinding(base.id().key(), delta));
    try {
      expr(alt.rhs(), k, m);
    } finally {
      m.plusAddrs.clear();
      m.plusAddrs.putAll(saved);
      // The binder was fresh on entry (guard above), so it cannot leak a
      // dead null slot into the outer continuation: restore exactly.
      if (prevLocal == null) {
        m.locals.remove(r);
      } else {
        m.locals.put(r, prevLocal);
      }
      if (prevRep == null) {
        m.repEnv.remove(r);
      } else {
        m.repEnv.put(r, prevRep);
      }
      if (!prevZero) {
        m.zeroWidth.remove(r);
      }
    }
    return true;
  }

  /**
   * Wave 10-4 P1 (delta fix 2): clean unfused fallback for a
   * {@code plusAddr#} case whose binder shadows a live method local.
   * Ordinary lowering would bind the shadowed key to the transient slot
   * and leak it into the outer continuation; instead alpha-convert the
   * case to a fresh binder (rewriting its right-hand side) and lower that
   * through the ordinary path. The transient materializes, the outer slot
   * survives for {@code k}, and exactly the specified bytes are read.
   * The renamer is total, so this always succeeds and returns true.
   */
  private boolean tryShadowedPlusCase(CaseE c, Alt alt, Cont k, Method m) throws Failure {
    String r = c.binder().id().key();
    // The fresh binder must be absent from every scope the renamed body can
    // observe: method locals, plus transients, zero-width names, and every
    // identifier or binder key mentioned anywhere inside the right-hand
    // side (a bare variable return is App(x, []) in JSTG, so even a
    // binder-position mention would capture).
    String fresh = r;
    do {
      fresh = r + "$plus" + (plusShadowFresh++);
    } while (m.locals.containsKey(fresh) || m.plusAddrs.containsKey(fresh)
        || m.zeroWidth.contains(fresh) || m.joins.containsKey(fresh)
        || m.fns.containsKey(fresh) || m.inlineJoins.containsKey(fresh)
        || exprMentionsKey(alt.rhs(), fresh));
    Ident base = c.binder().id();
    Ident freshId =
        new Ident(fresh, base.entity(), base.unit(), base.module(), base.ns(), base.name(),
            base.parent(), base.ord());
    // A nested binder colliding with the outer method scope would be bound
    // to its own slot by ordinary lowering and leak into the outer
    // continuation (which runs inside the same method under the same
    // lexical map): alpha-convert every such binder first, so the outer
    // slots the continuation reads stay intact. Scoping mirrors lowering:
    // recursive and join groups bind first, non-recursive escaping groups
    // bind sequentially, matching renameBound below.
    Set<String> avoid = new HashSet<>(m.locals.keySet());
    avoid.addAll(m.plusAddrs.keySet());
    avoid.addAll(m.zeroWidth);
    avoid.addAll(m.joins.keySet());
    avoid.addAll(m.fns.keySet());
    avoid.addAll(m.inlineJoins.keySet());
    avoid.add(fresh);
    Expr pre = freshenShadowed(alt.rhs(), avoid);
    Expr renamed = renameBound(pre, r, freshId, new HashSet<>());
    Binder freshBinder = new Binder(freshId, c.binder().reps(), c.binder().exported());
    CaseE c2 = new CaseE(c.scrut(), freshBinder, c.altType(),
        List.of(new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), renamed)));
    // Fresh is absent from every map on entry and from k (it appears
    // nowhere outside the renamed body), so it cannot leak into the outer
    // continuation; still, restore exactly so no sibling scope observes it.
    // The renamed case always lowers through the ordinary unfused path, so
    // a shadowed binder keeps its specified materialization behavior.
    Local prevLocal = m.locals.get(fresh);
    Rep prevRep = m.repEnv.get(fresh);
    boolean prevZero = m.zeroWidth.contains(fresh);
    try {
      expr(c2.scrut(), new Scrut(c2, k), m, null);
    } finally {
      if (prevLocal == null) {
        m.locals.remove(fresh);
      } else {
        m.locals.put(fresh, prevLocal);
      }
      if (prevRep == null) {
        m.repEnv.remove(fresh);
      } else {
        m.repEnv.put(fresh, prevRep);
      }
      if (!prevZero) {
        m.zeroWidth.remove(fresh);
      }
    }
    return true;
  }

  /** Fresh-key counter for shadowed plus-binder alpha-conversion. */
  private int plusShadowFresh;

  /**
   * Alpha-convert free occurrences of the key {@code from} to {@code to}
   * under {@code e}, tracking nested rebinding lexically. Total: every
   * construct rewrites (leafing shadowed scopes unchanged), so this never
   * returns null and the caller never falls back to clobbering lowering.
   * Scoping matches the rest of lowering: a case binder scopes over its
   * alternatives only; a recursive group (or a join group, which binds
   * first exactly like a recursive group in {@code letInline}) scopes
   * every binder over every right-hand side and the body; a non-recursive
   * escaping group evaluates right-hand sides in the outer scope with
   * sequential bindings (matching {@code letInline}, which binds each
   * slot before allocating the next value) while every binder scopes over
   * the body.
   */
  private static Expr renameBound(Expr e, String from, Ident to, Set<String> rebound) {
    return switch (e) {
      case LitE ignored -> e;
      case App a -> {
        // A bare variable return is App(x, []) in JSTG, and any other fun
        // position naming the transient is a value use of the case binder:
        // rewrite it exactly like an argument occurrence.
        Ident fun = (!rebound.contains(from) && a.fun().key().equals(from)) ? to : a.fun();
        yield new App(fun, renameArgs(a.args(), from, to, rebound));
      }
      case ConE c -> new ConE(c.con(), renameArgs(c.args(), from, to, rebound), c.argReps());
      case OpE op ->
        new OpE(op.op(), renameArgs(op.args(), from, to, rebound), op.resultReps(), op.resultTycon());
      case TickE t -> new TickE(t.tick(), renameBound(t.body(), from, to, rebound));
      case CaseE c -> {
        Expr s = renameBound(c.scrut(), from, to, rebound);
        Set<String> inner = new HashSet<>(rebound);
        if (c.binder().id().key().equals(from)) {
          // A nested case rebinding the same key keeps its own scope.
          inner.add(from);
        }
        List<Alt> alts = new ArrayList<>();
        for (Alt a : c.alts()) {
          Set<String> arm = new HashSet<>(inner);
          for (Binder b : a.binders()) {
            arm.add(b.id().key());
          }
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), renameBound(a.rhs(), from, to, arm)));
        }
        yield new CaseE(s, c.binder(), c.altType(), alts);
      }
      case LetE l -> {
        if (l.rec()) {
          // Every binder scopes over every right-hand side and the body:
          // a rebinding shadows the transient throughout the whole group.
          for (Bind b : l.binds()) {
            if (b.binder().id().key().equals(from)) {
              yield l;
            }
          }
          Set<String> inner = new HashSet<>(rebound);
          for (Bind b : l.binds()) {
            inner.add(b.binder().id().key());
          }
          List<Bind> binds = new ArrayList<>();
          for (Bind b : l.binds()) {
            binds.add(new Bind(b.binder(), renameRhs(b.rhs(), from, to, inner)));
          }
          yield new LetE(l.noEscape(), l.rec(), binds, renameBound(l.body(), from, to, inner));
        }
        if (l.noEscape()) {
          // Non-recursive join group: binders scope over the body only;
          // right-hand sides evaluate in the outer scope.
          Set<String> inner = new HashSet<>(rebound);
          for (Bind b : l.binds()) {
            inner.add(b.binder().id().key());
          }
          List<Bind> binds = new ArrayList<>();
          for (Bind b : l.binds()) {
            binds.add(new Bind(b.binder(), renameRhs(b.rhs(), from, to, rebound)));
          }
          yield new LetE(l.noEscape(), l.rec(), binds, renameBound(l.body(), from, to, inner));
        }
        Set<String> cur = new HashSet<>(rebound);
        List<Bind> binds = new ArrayList<>();
        for (Bind b : l.binds()) {
          binds.add(new Bind(b.binder(), renameRhs(b.rhs(), from, to, cur)));
          cur.add(b.binder().id().key());
        }
        yield new LetE(l.noEscape(), l.rec(), binds, renameBound(l.body(), from, to, cur));
      }
    };
  }

  /** Rename free {@code from} occurrences to {@code to} in an argument list. */
  private static List<Arg> renameArgs(
      List<Arg> args, String from, Ident to, Set<String> rebound) {
    if (rebound.contains(from)) {
      return args;
    }
    boolean changed = false;
    List<Arg> out = new ArrayList<>(args.size());
    for (Arg a : args) {
      if (a instanceof VarArg va && va.id().key().equals(from)) {
        out.add(new VarArg(to));
        changed = true;
      } else {
        out.add(a);
      }
    }
    return changed ? List.copyOf(out) : args;
  }

  /** Rename free {@code from} occurrences to {@code to} in a right-hand side. */
  private static Rhs renameRhs(Rhs rhs, String from, Ident to, Set<String> rebound) {
    return switch (rhs) {
      case ConRhs c -> new ConRhs(c.ccs(), c.con(), renameArgs(c.args(), from, to, rebound), c.ticks());
      case Closure cl -> {
        // Free variables are captured from the enclosing scope, where
        // formal parameters never reach: rewrite them exactly like any
        // other free occurrence. The body additionally scopes under the
        // closure's own formals.
        List<Ident> free = cl.free();
        if (!rebound.contains(from)) {
          List<Ident> out = new ArrayList<>(free.size());
          Set<String> seen = new HashSet<>();
          boolean changed = false;
          for (Ident v : free) {
            Ident w = v.key().equals(from) ? to : v;
            if (w != v) {
              changed = true;
            }
            if (seen.add(w.key())) {
              out.add(w);
            } else {
              changed = true;
            }
          }
          if (changed) {
            free = List.copyOf(out);
          }
        }
        Set<String> inner = new HashSet<>(rebound);
        for (Binder b : cl.args()) {
          inner.add(b.id().key());
        }
        yield new Closure(cl.update(), cl.ccs(), free, cl.args(),
            renameBound(cl.body(), from, to, inner), cl.typeReps(), cl.deadEnd());
      }
    };
  }

  /**
   * Whether the key {@code key} appears anywhere inside {@code e} as an
   * identifier (a {@code VarArg} use, an {@code App} callee, a closure free
   * variable) or as a binder (a case binder, an alternative binder, a
   * {@code let} binder, or a closure formal). Used to keep the shadowed
   * plus-binder alpha-conversion fresh against the whole right-hand side.
   */
  private static boolean exprMentionsKey(Expr e, String key) {
    return switch (e) {
      case LitE ignored -> false;
      case App a -> a.fun().key().equals(key) || argsMentionKey(a.args(), key);
      case ConE c -> argsMentionKey(c.args(), key);
      case OpE op -> argsMentionKey(op.args(), key);
      case TickE t -> exprMentionsKey(t.body(), key);
      case CaseE c -> c.binder().id().key().equals(key) || exprMentionsKey(c.scrut(), key)
          || c.alts().stream().anyMatch(a -> altMentionsKey(a, key));
      case LetE l -> l.binds().stream()
          .anyMatch(b -> b.binder().id().key().equals(key) || rhsMentionsKey(b.rhs(), key))
          || exprMentionsKey(l.body(), key);
    };
  }

  /** Whether {@code a} binds or mentions {@code key}. */
  private static boolean altMentionsKey(Alt a, String key) {
    for (Binder b : a.binders()) {
      if (b.id().key().equals(key)) {
        return true;
      }
    }
    return exprMentionsKey(a.rhs(), key);
  }

  /** Whether {@code rhs} mentions {@code key} in its frees, formals, or body. */
  private static boolean rhsMentionsKey(Rhs rhs, String key) {
    return switch (rhs) {
      case ConRhs c -> argsMentionKey(c.args(), key);
      case Closure cl -> cl.free().stream().anyMatch(v -> v.key().equals(key))
          || cl.args().stream().anyMatch(b -> b.id().key().equals(key))
          || exprMentionsKey(cl.body(), key);
    };
  }

  /** Whether any of {@code args} names {@code key} as a value. */
  private static boolean argsMentionKey(List<Arg> args, String key) {
    for (Arg a : args) {
      if (a instanceof VarArg va && va.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Alpha-convert every binder in {@code e} that collides with
   * {@code avoid} (the outer method scope) to a globally fresh key,
   * rewriting its bound occurrences. Ordinary lowering binds each such
   * binder to a new slot that would otherwise leak into the outer
   * continuation through the shared lexical map; after this pass no
   * binder in the tree can capture an outer slot. Total and
   * semantics-preserving: bound occurrences are rewritten consistently,
   * and free occurrences of outer keys are untouched.
   */
  private Expr freshenShadowed(Expr e, Set<String> avoid) {
    Set<String> taken = new HashSet<>(avoid);
    collectKeys(e, taken);
    return freshenTree(e, taken, avoid, new HashMap<>());
  }

  /** Copy {@code id} under a new key, preserving every other field. */
  private static Ident rekey(Ident id, String key) {
    return new Ident(key, id.entity(), id.unit(), id.module(), id.ns(), id.name(),
        id.parent(), id.ord());
  }

  /** Mint a key absent from {@code taken} and reserve it there. */
  private String mintKey(String base, Set<String> taken) {
    String cand = base;
    do {
      cand = base + "$hole" + (plusShadowFresh++);
    } while (!taken.add(cand));
    return cand;
  }

  /** Rewrite one bound occurrence through the active freshening. */
  private static Ident freshenId(Ident v, Map<String, Ident> subst) {
    return subst.getOrDefault(v.key(), v);
  }

  /** Freshen a binder colliding with the outer scope, extending {@code subst}. */
  private Binder freshenBinder(Binder b, Set<String> taken, Set<String> avoid,
      Map<String, Ident> subst) {
    String key = b.id().key();
    if (!avoid.contains(key) && !subst.containsKey(key)
        && subst.values().stream().noneMatch(v -> v.key().equals(key))) {
      return b;
    }
    Ident to = rekey(b.id(), mintKey(key, taken));
    subst.put(key, to);
    return new Binder(to, b.reps(), b.exported());
  }

  /** Alpha-convert bound occurrences under {@code e} through {@code subst}. */
  private Expr freshenTree(Expr e, Set<String> taken, Set<String> avoid,
      Map<String, Ident> subst) {
    return switch (e) {
      case LitE ignored -> e;
      case App a ->
        new App(freshenId(a.fun(), subst), freshenArgs(a.args(), subst));
      case ConE c ->
        new ConE(c.con(), freshenArgs(c.args(), subst), c.argReps());
      case OpE op -> new OpE(op.op(), freshenArgs(op.args(), subst), op.resultReps(),
          op.resultTycon());
      case TickE t -> new TickE(t.tick(), freshenTree(t.body(), taken, avoid, subst));
      case CaseE c -> {
        Expr s = freshenTree(c.scrut(), taken, avoid, subst);
        Map<String, Ident> caseScope = new HashMap<>(subst);
        Binder b = freshenBinder(c.binder(), taken, avoid, caseScope);
        List<Alt> alts = new ArrayList<>();
        for (Alt a : c.alts()) {
          Map<String, Ident> arm = new HashMap<>(caseScope);
          List<Binder> binders = new ArrayList<>();
          for (Binder f : a.binders()) {
            binders.add(freshenBinder(f, taken, avoid, arm));
          }
          alts.add(new Alt(a.c(), a.con(), a.lit(), binders,
              freshenTree(a.rhs(), taken, avoid, arm)));
        }
        yield new CaseE(s, b, c.altType(), alts);
      }
      case LetE l -> {
        if (l.rec()) {
          Map<String, Ident> inner = new HashMap<>(subst);
          List<Binder> binders = new ArrayList<>();
          for (Bind b : l.binds()) {
            binders.add(freshenBinder(b.binder(), taken, avoid, inner));
          }
          List<Bind> binds = new ArrayList<>();
          for (int i = 0; i < l.binds().size(); i++) {
            binds.add(new Bind(binders.get(i),
                freshenRhs(l.binds().get(i).rhs(), taken, avoid, inner)));
          }
          yield new LetE(l.noEscape(), l.rec(), binds,
              freshenTree(l.body(), taken, avoid, inner));
        }
        if (l.noEscape()) {
          Map<String, Ident> inner = new HashMap<>(subst);
          List<Binder> binders = new ArrayList<>();
          for (Bind b : l.binds()) {
            binders.add(freshenBinder(b.binder(), taken, avoid, inner));
          }
          List<Bind> binds = new ArrayList<>();
          for (int i = 0; i < l.binds().size(); i++) {
            binds.add(new Bind(binders.get(i),
                freshenRhs(l.binds().get(i).rhs(), taken, avoid, subst)));
          }
          yield new LetE(l.noEscape(), l.rec(), binds,
              freshenTree(l.body(), taken, avoid, inner));
        }
        Map<String, Ident> cur = new HashMap<>(subst);
        List<Bind> binds = new ArrayList<>();
        for (Bind b : l.binds()) {
          Rhs rhs = freshenRhs(b.rhs(), taken, avoid, cur);
          binds.add(new Bind(freshenBinder(b.binder(), taken, avoid, cur), rhs));
        }
        yield new LetE(l.noEscape(), l.rec(), binds,
            freshenTree(l.body(), taken, avoid, cur));
      }
    };
  }

  /** Alpha-convert bound occurrences in an argument list. */
  private static List<Arg> freshenArgs(List<Arg> args, Map<String, Ident> subst) {
    if (subst.isEmpty()) {
      return args;
    }
    boolean changed = false;
    List<Arg> out = new ArrayList<>(args.size());
    for (Arg a : args) {
      if (a instanceof VarArg va) {
        Ident w = freshenId(va.id(), subst);
        out.add(w == va.id() ? a : new VarArg(w));
        changed |= w != va.id();
      } else {
        out.add(a);
      }
    }
    return changed ? List.copyOf(out) : args;
  }

  /** Alpha-convert bound occurrences in a right-hand side. */
  private Rhs freshenRhs(Rhs rhs, Set<String> taken, Set<String> avoid,
      Map<String, Ident> subst) {
    return switch (rhs) {
      case ConRhs c -> new ConRhs(c.ccs(), c.con(), freshenArgs(c.args(), subst), c.ticks());
      case Closure cl -> {
        List<Ident> free = cl.free();
        if (!subst.isEmpty()) {
          List<Ident> out = new ArrayList<>(free.size());
          boolean changed = false;
          for (Ident v : free) {
            Ident w = freshenId(v, subst);
            out.add(w);
            changed |= w != v;
          }
          if (changed) {
            free = List.copyOf(out);
          }
        }
        Map<String, Ident> inner = new HashMap<>(subst);
        List<Binder> args = new ArrayList<>();
        for (Binder f : cl.args()) {
          args.add(freshenBinder(f, taken, avoid, inner));
        }
        yield new Closure(cl.update(), cl.ccs(), free, args,
            freshenTree(cl.body(), taken, avoid, inner), cl.typeReps(), cl.deadEnd());
      }
    };
  }

  /** Collect every identifier and binder key in {@code e} into {@code out}. */
  private static void collectKeys(Expr e, Set<String> out) {
    switch (e) {
      case LitE ignored -> {}
      case App a -> {
        out.add(a.fun().key());
        collectArgKeys(a.args(), out);
      }
      case ConE c -> collectArgKeys(c.args(), out);
      case OpE op -> collectArgKeys(op.args(), out);
      case TickE t -> collectKeys(t.body(), out);
      case CaseE c -> {
        out.add(c.binder().id().key());
        collectKeys(c.scrut(), out);
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            out.add(b.id().key());
          }
          collectKeys(a.rhs(), out);
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          out.add(b.binder().id().key());
          collectRhsKeys(b.rhs(), out);
        }
        collectKeys(l.body(), out);
      }
    }
  }

  /** Collect every key in a right-hand side into {@code out}. */
  private static void collectRhsKeys(Rhs rhs, Set<String> out) {
    switch (rhs) {
      case ConRhs c -> collectArgKeys(c.args(), out);
      case Closure cl -> {
        for (Ident v : cl.free()) {
          out.add(v.key());
        }
        for (Binder b : cl.args()) {
          out.add(b.id().key());
        }
        collectKeys(cl.body(), out);
      }
    }
  }

  /** Collect every argument key into {@code out}. */
  private static void collectArgKeys(List<Arg> args, Set<String> out) {
    for (Arg a : args) {
      if (a instanceof VarArg va) {
        out.add(va.id().key());
      }
    }
  }

  /** Every key whose shadowing inside a fused region refuses fusion (fail-closed). */
  private static Set<String> protectedKeys(Map<String, PlusBinding> env) {
    Set<String> out = new HashSet<>(env.keySet());
    for (PlusBinding b : env.values()) {
      out.add(b.baseKey());
      if (b.deltaArg() instanceof VarArg va) {
        out.add(va.id().key());
      }
    }
    return out;
  }

  /** Whether any of {@code args} names a protected key as a value. */
  private static boolean argsMentionProt(List<Arg> args, Set<String> prot) {
    for (Arg a : args) {
      if (a instanceof VarArg va && prot.contains(va.id().key())) {
        return true;
      }
    }
    return false;
  }

  /** Whether any of {@code args} names a plus-bound (fusable) key as a value. */
  private static boolean argsMentionFused(List<Arg> args, Map<String, PlusBinding> env) {
    for (Arg a : args) {
      if (a instanceof VarArg va && env.containsKey(va.id().key())) {
        return true;
      }
    }
    return false;
  }

  /** Syntactic mention of a protected key anywhere in {@code e} (fail-closed over-approximation). */
  private boolean exprMentionsProt(Expr e, Set<String> prot) {
    return switch (e) {
      case LitE ignored -> false;
      case App a -> prot.contains(a.fun().key()) || argsMentionProt(a.args(), prot);
      case ConE c -> argsMentionProt(c.args(), prot);
      case OpE op -> argsMentionProt(op.args(), prot);
      case TickE t -> exprMentionsProt(t.body(), prot);
      case CaseE c -> exprMentionsProt(c.scrut(), prot)
          || c.alts().stream().anyMatch(a -> exprMentionsProt(a.rhs(), prot));
      case LetE l -> l.binds().stream().anyMatch(b -> switch (b.rhs()) {
        case ConRhs con -> argsMentionProt(con.args(), prot);
        case Closure cl -> cl.free().stream().anyMatch(v -> prot.contains(v.key()))
            || exprMentionsProt(cl.body(), prot);
      }) || exprMentionsProt(l.body(), prot);
    };
  }

  /** Syntactic mention of a plus-bound (dead-slot) key anywhere in {@code e}. */
  private boolean exprMentionsFused(Expr e, Map<String, PlusBinding> env) {
    return switch (e) {
      case LitE ignored -> false;
      case App a -> env.containsKey(a.fun().key()) || argsMentionFused(a.args(), env);
      case ConE c -> argsMentionFused(c.args(), env);
      case OpE op -> argsMentionFused(op.args(), env);
      case TickE t -> exprMentionsFused(t.body(), env);
      case CaseE c -> exprMentionsFused(c.scrut(), env)
          || c.alts().stream().anyMatch(a -> exprMentionsFused(a.rhs(), env));
      case LetE l -> l.binds().stream().anyMatch(b -> switch (b.rhs()) {
        case ConRhs con -> argsMentionFused(con.args(), env);
        case Closure cl -> cl.free().stream().anyMatch(v -> env.containsKey(v.key()))
            || exprMentionsFused(cl.body(), env);
      }) || exprMentionsFused(l.body(), env);
    };
  }

  /** Whether {@code op} is a saturated {@code plusAddr#} over two materializable operands. */
  private static boolean isPlusOp(OpE op) {
    return "primop".equals(op.op().k()) && "plusAddr#".equals(op.op().name()) && op.args().size() == 2;
  }

  /**
   * Wave 10-4 P1: whether a case scrutinee lowers inline in the current
   * method, creating no outlined continuation block. Literals and
   * constructor applications deliver inline; an inline-bytecode primop
   * (non-blocking, non-control, handler-free, with a registered spec)
   * lowers through the plain emitter and delivers inline. Everything else
   * may outline: calls and foreign/primcall/suspending primops build
   * return blocks, {@code dataToTag#} and ENTER-seeking cases build return
   * blocks, and nested cases and lets may outline their own remainders.
   */
  private static boolean isInlineScrutinee(Expr s) {
    return switch (s) {
      case LitE ignored -> true;
      case ConE ignored -> true;
      case OpE sop when "primop".equals(sop.op().k())
          && !BLOCK_PRIMOPS.contains(sop.op().name())
          && !Primops.isControlEffect(sop.op().name())
          && handlers().get(sop.op().name()) == null
          && Primops.specOrNull(sop.op().name()) != null -> true;
      default -> false;
    };
  }

  /**
   * Whether every use of a plus-bound variable under {@code e} is fusible:
   * designated Addr positions of fused primops (at most one fused operand
   * per op), the exact chain shape ({@code plusAddr#} over a fused base),
   * or plain uses of non-fused locals. Value uses, captures under nested
   * closures, outlining scrutinee positions, and shadowing of protected
   * keys all refuse. {@code scope} is the method-local/zero-width name set
   * live at the outer case site: a chained {@code plusAddr#} binder
   * shadowing one would clobber the live slot, so it refuses too.
   */
  private boolean plusUsesFusible(
      Expr e, Map<String, PlusBinding> env, Set<String> prot, Set<String> scope) {
    return switch (e) {
      case LitE ignored -> true;
      case App a -> {
        if (a.fun().key() != null && env.containsKey(a.fun().key())) {
          yield false;
        }
        // Only plus-bound (dead-slot) locals refuse here: threading a
        // materialized base/delta local as an argument is ordinary code.
        yield !argsMentionFused(a.args(), env);
      }
      case ConE c -> !argsMentionFused(c.args(), env);
      case OpE op -> {
        if (!argsMentionFused(op.args(), env)) {
          // No plus-bound operand: plain-local mentions (even of bases or
          // deltas) lower through the generic path, fused or not.
          yield true;
        }
        if (!"primop".equals(op.op().k())) {
          yield false;
        }
        int[] positions = SCALAR_PLUS_ADDR.get(op.op().name());
        if (positions == null) {
          // Non-fusible primop: only plain-local mentions are fine; a
          // plus-bound operand would need its transient.
          yield !argsMentionFused(op.args(), env);
        }
        Set<Integer> addrPos = new HashSet<>();
        for (int p : positions) {
          addrPos.add(p);
        }
        int fused = 0;
        for (int i = 0; i < op.args().size(); i++) {
          Arg a = op.args().get(i);
          if (a instanceof VarArg va && env.containsKey(va.id().key())) {
            if (!addrPos.contains(i)) {
              yield false;
            }
            fused++;
          }
        }
        // Two fused operands would need two transients or a two-sided
        // helper: refuse so the caller materializes normally. (W13-4
        // probed a two-sided 2-lane emitter here and reverted it: the
        // case/block machinery never delivers both transients to one
        // primop block, so the permission would be dead and the single
        // path must keep seeing at most one fused operand.)
        yield fused <= 1;
      }
      case TickE t -> plusUsesFusible(t.body(), env, prot, scope);
      case CaseE c -> {
        if (prot.contains(c.binder().id().key())) {
          yield false;
        }
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            if (!isVoidFormal(b) && prot.contains(b.id().key())) {
              yield false;
            }
          }
        }
        if (c.scrut() instanceof OpE sop && isPlusOp(sop)
            && sop.args().get(0) instanceof VarArg vb && prot.contains(vb.id().key())) {
          if (c.alts().size() != 1 || !c.alts().get(0).c().equals("default")
              || !c.alts().get(0).binders().isEmpty()) {
            yield false;
          }
          if (isVoidFormal(c.binder()) || c.binder().reps().size() != 1
              || c.binder().reps().get(0) != Rep.ADDR) {
            yield false;
          }
          Arg d = sop.args().get(1);
          if (d instanceof VarArg dv && prot.contains(dv.id().key())) {
            yield false;
          }
          if (!(d instanceof LitArg) && !(d instanceof VarArg)) {
            yield false;
          }
          String innerR = c.binder().id().key();
          if (prot.contains(innerR)) {
            yield false;
          }
          // Wave 10-4 P1 (delta fix 2): a chained binder shadowing a live
          // method local (or zero-width name) would clobber that slot with
          // a dead null when the inner case commits: refuse the chain.
          if (scope.contains(innerR)) {
            yield false;
          }
          Map<String, PlusBinding> inner = new HashMap<>(env);
          inner.put(innerR, new PlusBinding(vb.id().key(), d));
          yield plusUsesFusible(c.alts().get(0).rhs(), inner, protectedKeys(inner), scope);
        }
        // Wave 10-4 P1: a fused variable live in any alternative runs in
        // this method ONLY when the scrutinee lowers inline here AND the
        // Scrut dispatch stays inline here. Any outlined lowering of the
        // scrutinee (non-tail call return block, ToBlock join, dataToTag /
        // foreign / primcall / catch / mask / suspension block, ENTER return
        // block) resumes the alternatives in a child method whose plusAddrs
        // map is empty, so the dead slot reads null (INV-STACK-003). A
        // fused scrutinee feeding a multi-way dispatch may additionally join
        // the OUTER continuation (materialize), whose free variables can
        // name fused locals this walk cannot see. Fail closed: demand an
        // inline scrutinee, a single default alternative, and (for algebraic
        // or polymorphic dispatch) no ENTER round trip.
        boolean altsMentionFused =
            c.alts().stream().anyMatch(a -> exprMentionsFused(a.rhs(), env));
        boolean scrutMentionsFused = exprMentionsFused(c.scrut(), env);
        if (altsMentionFused || (scrutMentionsFused && c.alts().size() > 1)) {
          if (!isInlineScrutinee(c.scrut())) {
            yield false;
          }
          if (c.alts().size() != 1 || !c.alts().get(0).c().equals("default")) {
            yield false;
          }
          String dispatch = c.altType().t();
          if ((dispatch.equals("alg") || dispatch.equals("poly")) && !isNoEnterCase(c)) {
            yield false;
          }
        }
        // Only plus-bound (dead-slot) scrutinee mentions need a fused
        // form; materialized bases/deltas scrutinize normally.
        if (exprMentionsFused(c.scrut(), env)) {
          if (!(c.scrut() instanceof OpE sop2 && "primop".equals(sop2.op().k())
              && SCALAR_PLUS_ADDR.containsKey(sop2.op().name())
              && plusOpAddrClean(sop2, env))) {
            yield false;
          }
        }
        boolean ok = true;
        for (Alt a : c.alts()) {
          if (!plusUsesFusible(a.rhs(), env, prot, scope)) {
            ok = false;
            break;
          }
        }
        yield ok;
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          if (prot.contains(b.binder().id().key())) {
            yield false;
          }
          switch (b.rhs()) {
            case ConRhs con -> {
              if (argsMentionFused(con.args(), env)) {
                yield false;
              }
            }
            case Closure cl -> {
              // A plus-bound local captured here would read its dead slot
              // from a child block method (fresh scope): refuse so the
              // caller materializes the transient instead.
              for (Ident v : cl.free()) {
                if (env.containsKey(v.key())) {
                  yield false;
                }
              }
              for (Binder f : cl.args()) {
                if (prot.contains(f.id().key())) {
                  yield false;
                }
              }
              if (exprMentionsFused(cl.body(), env)) {
                yield false;
              }
            }
          }
        }
        yield plusUsesFusible(l.body(), env, prot, scope);
      }
    };
  }

  /**
   * Whether a scrutinee-position fused primop mentions plus-bound locals
   * only in designated Addr positions (at most one fused operand).
   */
  private static boolean plusOpAddrClean(OpE op, Map<String, PlusBinding> env) {
    int[] positions = SCALAR_PLUS_ADDR.get(op.op().name());
    if (positions == null) {
      return false;
    }
    Set<Integer> addrPos = new HashSet<>();
    for (int p : positions) {
      addrPos.add(p);
    }
    int fused = 0;
    for (int i = 0; i < op.args().size(); i++) {
      Arg a = op.args().get(i);
      if (a instanceof VarArg va && env.containsKey(va.id().key())) {
        if (!addrPos.contains(i)) {
          return false;
        }
        fused++;
      }
    }
    return fused <= 1;
  }

  /**
   * Resolve a fused Addr operand to its root base local plus a combined
   * delta slot, folding chains ({@code plusAddr#} over a fused base) with
   * wrapping adds. Returns null when the operand is not plus-bound (the
   * caller lowers it normally). Fail-closed: a missing base local throws
   * instead of emitting against a dead slot.
   */
  private PlusResolved resolvePlus(Arg a, Method m) throws Failure {
    if (!(a instanceof VarArg va)) {
      return null;
    }
    PlusBinding b = m.plusAddrs.get(va.id().key());
    if (b == null) {
      return null;
    }
    List<Arg> deltas = new ArrayList<>();
    deltas.add(b.deltaArg());
    String curBase = b.baseKey();
    // Wave 10-4 P1 (delta fix 2): fail-closed cycle guard. The entry
    // freshness check above makes a cycle unconstructible, but a cyclic
    // map here would otherwise append deltas until OOM: refuse loudly.
    Set<String> seen = new HashSet<>();
    seen.add(va.id().key());
    while (m.plusAddrs.containsKey(curBase)) {
      if (!seen.add(curBase)) {
        throw new Failure("plusAddr# fusion cycle at " + curBase);
      }
      PlusBinding inner = m.plusAddrs.get(curBase);
      deltas.add(inner.deltaArg());
      curBase = inner.baseKey();
    }
    Local baseLocal = m.locals.get(curBase);
    if (baseLocal == null) {
      throw new Failure("plus base " + curBase + " is not in scope in this block");
    }
    if (!baseLocal.ref()) {
      throw new Failure("plus base " + curBase + " must ride the reference lane");
    }
    return new PlusResolved(baseLocal, combineDeltas(deltas, m));
  }

  /** Materialize each delta to a word slot, folding chains with wrapping adds. */
  private int combineDeltas(List<Arg> deltas, Method m) throws Failure {
    List<Integer> slots = new ArrayList<>();
    for (Arg d : deltas) {
      Val v = argVal(d, m);
      if (v.local() != null) {
        if (v.local().ref()) {
          throw new Failure("plus delta must ride the word lane");
        }
        slots.add(v.local().slot());
      } else {
        Local t = m.alloc(false);
        m.cb.ldc(v.word());
        m.cb.lstore(t.slot());
        slots.add(t.slot());
      }
    }
    if (slots.size() == 1) {
      return slots.get(0);
    }
    Local acc = m.alloc(false);
    CodeBuilder cb = m.cb;
    cb.lload(slots.get(0));
    cb.lload(slots.get(1));
    cb.ladd();
    cb.lstore(acc.slot());
    for (int i = 2; i < slots.size(); i++) {
      cb.lload(acc.slot());
      cb.lload(slots.get(i));
      cb.ladd();
      cb.lstore(acc.slot());
    }
    return acc.slot();
  }

  /** Materialize a word-lane operand to a slot (local or fresh const temp). */
  private int wordSlot(Arg a, Method m) throws Failure {
    Val v = argVal(a, m);
    if (v.local() != null) {
      if (v.local().ref()) {
        throw new Failure("word operand rides the reference lane");
      }
      return v.local().slot();
    }
    Local t = m.alloc(false);
    m.cb.ldc(v.word());
    m.cb.lstore(t.slot());
    return t.slot();
  }

  /** Materialize a reference-lane operand to a slot (must be a bound local). */
  private int refSlot(Arg a, Method m) throws Failure {
    Val v = argVal(a, m);
    if (v.local() == null || !v.local().ref()) {
      throw new Failure("reference operand has no reference local");
    }
    return v.local().slot();
  }

  /**
   * W20-5: materialize a lane-carried {@code Addr} key into a genuine boxed
   * {@code Addr} local on demand. Used by the generic paths ({@link #argVal}
   * and the lane escape hatch) whenever a value use needs an object: the
   * lanes always describe a valid address, so reboxing plus revalidation at
   * the use site is exactly the unfused behavior, just allocated lazily.
   * Never returns the dead boxed slot.
   */
  private Local materializeLane(String key, Method m) throws Failure {
    LaneBinding lb = m.addrLanes.get(key);
    if (lb == null) {
      throw new Failure("materializeLane of non-lane " + key);
    }
    Local out = m.alloc(true);
    CodeBuilder cb = m.cb;
    cb.aload(lb.owner().slot());
    cb.lload(lb.off().slot());
    cb.invokestatic(CD_ADDR, "box", AddrAbiLowering.MT_BOX);
    cb.astore(out.slot());
    return out;
  }

  /**
   * W20-5: unbox carried {@code Addr} params into {@code (owner, offset)}
   * lanes at method entry (fresh call and yield-resume alike: both reload
   * the boxed registers first, so the lanes are always re-derived from a
   * genuine object). The boxed slot is poisoned with null so any missed
   * use fails loudly instead of reading a stale object.
   */
  private void bindLaneParams(Method m, Closure cl, Set<String> laneKeys) throws Failure {
    CodeBuilder cb = m.cb;
    for (Binder a : cl.args()) {
      if (isVoidFormal(a) || !laneKeys.contains(a.id().key())) {
        continue;
      }
      Local boxed = m.locals.get(a.id().key());
      if (boxed == null || !boxed.ref()) {
        throw new Failure("lane param " + a.id() + " has no boxed slot");
      }
      Local owner = m.alloc(true);
      Local off = m.alloc(false);
      cb.aload(boxed.slot());
      cb.checkcast(CD_ADDR);
      cb.getfield(CD_ADDR, "owner", CD_Object);
      cb.astore(owner.slot());
      cb.aload(boxed.slot());
      cb.checkcast(CD_ADDR);
      cb.getfield(CD_ADDR, "token", CD_long);
      cb.lstore(off.slot());
      cb.aconst_null();
      cb.astore(boxed.slot());
      m.addrLanes.put(a.id().key(), new LaneBinding(owner, off));
    }
  }

  /** W20-5 lane-analysis context: the enclosing function plus backedge records. */
  private record LaneCtx(String fnKey, List<Binder> formals, Set<String> forwarded,
      List<LaneCall> calls, boolean inClosure) {
    LaneCtx(String fnKey, List<Binder> formals) {
      this(fnKey, formals, new HashSet<>(), new ArrayList<>(), false);
    }
  }

  /** W20-5 one recorded self-call argument: formal index, formal key, lane root (or null). */
  private record LaneCall(int formalIdx, String formalKey, String argRoot) {}

  /**
   * W20-5: which {@code ADDR} formals of a directly self-recursive local
   * function can ride {@code (owner, offset)} lanes. A formal is carried
   * when the body is a pointer-walking loop over it: every self-backedge
   * forwards it (or a plus-derived value with the same owner), witnessed
   * by at least one derived forwarding. All other uses are harmless by
   * construction ({@link #argVal} materializes lane keys on demand), so
   * the walk only tracks plus-chains/aliases and records backedge args;
   * anything unexpected simply never becomes lane-tracked at emission.
   * Fail-closed: any doubt drops the formal (boxed behavior unchanged).
   */
  private static Set<String> analyzeLaneParams(Closure cl, Ident fnId) {
    Set<String> cands = new LinkedHashSet<>();
    for (Binder a : cl.args()) {
      if (!isVoidFormal(a) && a.reps().size() == 1 && a.reps().get(0) == Rep.ADDR) {
        cands.add(a.id().key());
      }
    }
    if (cands.isEmpty()) {
      return Set.of();
    }
    LaneCtx ctx = new LaneCtx(fnId.key(), cl.args());
    Map<String, String> env = new HashMap<>();
    for (String p : cands) {
      env.put(p, p);
    }
    walkLane(cl.body(), env, ctx);
    // Post-pass: a carried formal needs every recorded backedge arg to be
    // lane-forwarded with the same root (otherwise the emission backedge
    // could not move lanes and would fail loudly).
    Set<String> bad = new HashSet<>();
    for (LaneCall c : ctx.calls()) {
      if (cands.contains(c.formalKey()) && !c.formalKey().equals(c.argRoot())) {
        bad.add(c.formalKey());
      }
    }
    Set<String> out = new LinkedHashSet<>(cands);
    out.removeAll(bad);
    // Gate: at least one derived (non-identity) forwarding into a carried
    // formal, i.e. a genuine pointer-advance backedge. Pure threading
    // (`go p` with `p` unchanged) gains nothing from lanes. Derived
    // values use a different binder key than the formal while sharing its
    // root; identity forwarding reuses the formal key.
    boolean advancing = false;
    for (String f : out) {
      if (ctx.forwarded().contains(f)) {
        advancing = true;
        break;
      }
    }
    if (!advancing) {
      return Set.of();
    }
    return out;
  }

  /**
   * W20-5 lane walk: tracks {@code (owner, offset)} values through
   * {@code plusAddr#} chains and unboxed eval-aliases, and records
   * self-backedge arguments. Binder shadowing hides outer lane entries
   * within the shadowing subtree (the inner value is a different object).
   * Value uses (constructors, calls, captures) need no action: emission
   * materializes them on demand.
   */
  private static void walkLane(Expr e, Map<String, String> env, LaneCtx ctx) {
    switch (e) {
      case LitE ignored -> {}
      case App a -> {
        if (a.fun().key().equals(ctx.fnKey())) {
          List<Binder> formals = ctx.formals();
          for (int i = 0; i < a.args().size() && i < formals.size(); i++) {
            Binder formal = formals.get(i);
            if (isVoidFormal(formal)) {
              continue;
            }
            Arg arg = a.args().get(i);
            if (arg instanceof VarArg va) {
              String root = ctx.inClosure() ? null : env.get(va.id().key());
              ctx.calls().add(new LaneCall(i, formal.id().key(), root));
              if (root != null && root.equals(formal.id().key())
                  && !va.id().key().equals(formal.id().key())) {
                ctx.forwarded().add(formal.id().key());
              }
            } else {
              ctx.calls().add(new LaneCall(i, formal.id().key(), null));
            }
          }
        }
      }
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE t -> walkLane(t.body(), env, ctx);
      case CaseE c -> {
        if (c.scrut() instanceof OpE sop && isPlusOp(sop)
            && sop.args().get(0) instanceof VarArg vb
            && env.containsKey(vb.id().key())
            && laneDeltaOk(sop.args().get(1), env)
            && c.alts().size() == 1
            && c.alts().get(0).c().equals("default")
            && c.alts().get(0).binders().isEmpty()
            && !isVoidFormal(c.binder())
            && c.binder().reps().size() == 1
            && c.binder().reps().get(0) == Rep.ADDR) {
          String r = c.binder().id().key();
          String root = env.get(vb.id().key());
          String prev = env.put(r, root);
          walkLane(c.alts().get(0).rhs(), env, ctx);
          if (prev == null) {
            env.remove(r);
          } else {
            env.put(r, prev);
          }
          return;
        }
        if (c.scrut() instanceof App vapp && vapp.args().isEmpty()
            && env.containsKey(vapp.fun().key())
            && c.alts().size() == 1
            && c.alts().get(0).c().equals("default")
            && c.alts().get(0).binders().isEmpty()
            && !isVoidFormal(c.binder())
            && c.binder().reps().size() == 1
            && c.binder().reps().get(0) == Rep.ADDR) {
          // Unboxed eval-alias (`case r of q -> ...`): Addr# values are
          // always in WHNF, so this is a pure rename.
          String q = c.binder().id().key();
          String root = env.get(vapp.fun().key());
          String prev = env.put(q, root);
          walkLane(c.alts().get(0).rhs(), env, ctx);
          if (prev == null) {
            env.remove(q);
          } else {
            env.put(q, prev);
          }
          return;
        }
        walkLane(c.scrut(), env, ctx);
        Set<String> hidden = laneBinders(c);
        Map<String, String> saved = hideAll(env, hidden);
        for (Alt a : c.alts()) {
          walkLane(a.rhs(), env, ctx);
        }
        restoreAll(env, saved);
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          switch (b.rhs()) {
            case ConRhs ignored -> {}
            case Closure cl2 -> {
              Set<String> hidden = new HashSet<>();
              for (Binder f : cl2.args()) {
                if (!isVoidFormal(f)) {
                  hidden.add(f.id().key());
                }
              }
              Map<String, String> saved = hideAll(env, hidden);
              LaneCtx inner = new LaneCtx(ctx.fnKey(), ctx.formals(),
                  ctx.forwarded(), ctx.calls(), true);
              walkLane(cl2.body(), env, inner);
              restoreAll(env, saved);
            }
          }
        }
        Set<String> hidden = new HashSet<>();
        for (Bind b : l.binds()) {
          hidden.add(b.binder().id().key());
        }
        Map<String, String> saved = hideAll(env, hidden);
        walkLane(l.body(), env, ctx);
        restoreAll(env, saved);
      }
    }
  }

  /** W20-5: a plus delta is lane-compatible when it is a literal or a non-lane word local. */
  private static boolean laneDeltaOk(Arg d, Map<String, String> env) {
    if (d instanceof LitArg) {
      return true;
    }
    if (d instanceof VarArg dv) {
      return !env.containsKey(dv.id().key());
    }
    return false;
  }

  /** W20-5: every binder key introduced by a case (binder plus alternative binders). */
  private static Set<String> laneBinders(CaseE c) {
    Set<String> out = new HashSet<>();
    if (!isVoidFormal(c.binder())) {
      out.add(c.binder().id().key());
    }
    for (Alt a : c.alts()) {
      for (Binder b : a.binders()) {
        if (!isVoidFormal(b)) {
          out.add(b.id().key());
        }
      }
    }
    return out;
  }

  /** W20-5: hide keys from the lane env, returning the saved entries for restore. */
  private static Map<String, String> hideAll(Map<String, String> env, Set<String> keys) {
    Map<String, String> saved = new HashMap<>();
    for (String k : keys) {
      if (env.containsKey(k)) {
        saved.put(k, env.get(k));
        env.remove(k);
      }
    }
    return saved;
  }

  /** W20-5: restore hidden lane entries. */
  private static void restoreAll(Map<String, String> env, Map<String, String> saved) {
    env.putAll(saved);
  }

  /**
   * W20-5 lane consumer fusion: when a designated {@code Addr} operand of a
   * scalar primop is lane-carried, lower to the static 2-lane
   * {@code Addr} helper with the already-combined {@code (owner, offset)}
   * lanes (no transient, no virtual dispatch). Non-lane designated
   * operands lower from their boxed locals inline. Returns false when no
   * designated operand is lane-carried (the boxed/generic paths own the
   * op), and also when any designated operand is plus-bound (the boxed
   * path owns mixed ops: reading a dead plus slot here would be wrong).
   */
  private boolean tryLanePlusOp(OpE op, Primops.Spec spec, Cont k, Method m) throws Failure {
    if (m.addrLanes.isEmpty() || !"primop".equals(op.op().k())) {
      return false;
    }
    int[] positions = SCALAR_PLUS_ADDR.get(op.op().name());
    if (positions == null) {
      return false;
    }
    List<Arg> args = op.args();
    for (int p : positions) {
      if (p < args.size() && args.get(p) instanceof VarArg va
          && m.plusAddrs.containsKey(va.id().key())) {
        return false;
      }
    }
    LaneBinding[] lanes = new LaneBinding[args.size()];
    boolean any = false;
    for (int p : positions) {
      if (p < args.size() && args.get(p) instanceof VarArg va) {
        LaneBinding lb = m.addrLanes.get(va.id().key());
        if (lb != null) {
          lanes[p] = lb;
          any = true;
        }
      }
    }
    if (!any) {
      return false;
    }
    CodeBuilder cb = m.cb;
    ClassLimits.requireMethodCode("lane:" + op.op().name(), 64 + args.size() * 8);
    String name = op.op().name();
    if (isReadGroup(name)) {
      emitLaneRead(name, args, lanes, m);
    } else if (isWriteGroup(name)) {
      emitLaneWrite(name, args, lanes, m);
    } else if (isCompareGroup(name)) {
      emitLaneCompare(name, args, lanes, m);
    } else if ("minusAddr#".equals(name)) {
      emitLaneMinus(args, lanes, m);
    } else {
      return false;
    }
    List<Val> results = new ArrayList<>();
    for (int i = 0; i < spec.results(); i++) {
      if (spec.resultReps().get(i).isVoid()) {
        continue;
      }
      Local r = m.alloc(spec.resultIsRef(i));
      results.add(new Val(r, null));
    }
    storeFusedResults(results, m);
    deliver(results, k, m);
    return true;
  }

  /** W20-5: load (owner, offset, opOffset) for a lane-resolved read/index head. */
  private void loadLaneReadHead(List<Arg> args, LaneBinding[] lanes, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    LaneBinding lb = lanes[0];
    int offSlot = wordSlot(args.get(1), m);
    cb.aload(lb.owner().slot());
    cb.lload(lb.off().slot());
    cb.lload(offSlot);
  }

  /**
   * W20-5: mirror of {@link #emitFusedRead} over static 2-lane helpers.
   * The grouping and post-processing are exactly the boxed fused ones
   * (same order of loads, same conversions); only the carrier call shape
   * changes from virtual {@code *Plus} to static 2-lane with the
   * already-combined offset.
   */
  private void emitLaneRead(String name, List<Arg> args, LaneBinding[] lanes, Method m)
      throws Failure {
    CodeBuilder cb = m.cb;
    switch (name) {
      case "readInt8OffAddr#", "indexInt8OffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt8Off",
            MethodTypeDesc.of(CD_byte, CD_Object, CD_long, CD_long));
        cb.i2l();
      }
      case "readWord8OffAddr#", "readCharOffAddr#", "readWord8OffAddrAsChar#",
          "indexWord8OffAddr#", "indexWord8OffAddrAsChar#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt8Off",
            MethodTypeDesc.of(CD_byte, CD_Object, CD_long, CD_long));
        cb.sipush(0xFF);
        cb.iand();
        cb.i2l();
      }
      case "readInt8OffAddrAsInt#", "indexInt8OffAddrAsInt#" -> {
        // Narrow int8 loads lifted into the word lane: not in the scalar
        // map (unfused lowers them generically), so this arm only keeps the
        // mirror total if the map ever admits them; today it is dead.
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt8Off",
            MethodTypeDesc.of(CD_byte, CD_Object, CD_long, CD_long));
        cb.sipush(0xFF);
        cb.iand();
        cb.i2l();
      }
      case "indexCharOffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readCharOff",
            MethodTypeDesc.of(CD_char, CD_Object, CD_long, CD_long));
        cb.i2l();
      }
      case "readInt16OffAddr#", "indexInt16OffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt16Off",
            MethodTypeDesc.of(CD_short, CD_Object, CD_long, CD_long));
        cb.i2l();
      }
      case "readWord16OffAddr#", "indexWord16OffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt16Off",
            MethodTypeDesc.of(CD_short, CD_Object, CD_long, CD_long));
        cb.i2l();
        cb.ldc(0xffffL);
        cb.land();
      }
      case "readWord8OffAddrAsInt16#", "indexWord8OffAddrAsInt16#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt16OffAt",
            MethodTypeDesc.of(CD_short, CD_Object, CD_long, CD_long));
        cb.i2l();
      }
      case "readWord8OffAddrAsWord16#", "indexWord8OffAddrAsWord16#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt16OffAt",
            MethodTypeDesc.of(CD_short, CD_Object, CD_long, CD_long));
        cb.i2l();
        cb.ldc(0xffffL);
        cb.land();
      }
      case "readInt32OffAddr#", "indexInt32OffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readWideCharOff",
            MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
        cb.l2i();
        cb.i2l();
      }
      case "readWord32OffAddr#", "readFloatOffAddr#", "indexWord32OffAddr#", "indexFloatOffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readWideCharOff",
            MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
      }
      case "readWord8OffAddrAsWideChar#", "indexWord8OffAddrAsWideChar#",
          "readWord8OffAddrAsWord32#", "indexWord8OffAddrAsWord32#",
          "readWord8OffAddrAsFloat#", "indexWord8OffAddrAsFloat#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt32OffAt",
            MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
        cb.ldc(0xFFFF_FFFFL);
        cb.land();
      }
      case "readWord8OffAddrAsInt32#", "indexWord8OffAddrAsInt32#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt32OffAt",
            MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
        cb.l2i();
        cb.i2l();
      }
      case "readWideCharOffAddr#", "indexWideCharOffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readWideCharOff",
            MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
      }
      case "readIntOffAddr#", "indexIntOffAddr#", "readWordOffAddr#", "indexWordOffAddr#",
          "readInt64OffAddr#", "indexInt64OffAddr#", "readWord64OffAddr#", "indexWord64OffAddr#",
          "readDoubleOffAddr#", "indexDoubleOffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt64Off",
            MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
      }
      case "readWord8OffAddrAsInt#", "indexWord8OffAddrAsInt#", "readWord8OffAddrAsWord#",
          "indexWord8OffAddrAsWord#", "readWord8OffAddrAsInt64#", "indexWord8OffAddrAsInt64#",
          "readWord8OffAddrAsWord64#", "indexWord8OffAddrAsWord64#", "readWord8OffAddrAsDouble#",
          "indexWord8OffAddrAsDouble#" -> {
        loadLaneReadHead(args, lanes, m);
        cb.invokestatic(CD_ADDR, "readInt64OffAt",
            MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
      }
      default -> throw new Failure("no lane read emitter for " + name);
    }
  }

  /** W20-5: load (owner, offset, opOffset) plus the value slot for a lane write. */
  private void loadLaneWriteHead(List<Arg> args, LaneBinding[] lanes, Method m) throws Failure {
    loadLaneReadHead(args, lanes, m);
    int valueSlot = wordSlot(args.get(2), m);
    m.cb.lload(valueSlot);
  }

  /**
   * W20-5: mirror of {@link #emitFusedWrite} over static 2-lane helpers.
   * Same grouping split as the boxed path (element group uses the scaled
   * helper, the {@code Word8} byte group the raw one); the 8/16-bit stores
   * truncate exactly like the unfused emitters.
   */
  private void emitLaneWrite(String name, List<Arg> args, LaneBinding[] lanes, Method m)
      throws Failure {
    CodeBuilder cb = m.cb;
    switch (name) {
      case "writeInt8OffAddr#", "writeWord8OffAddr#", "writeCharOffAddr#",
          "writeWord8OffAddrAsChar#" -> {
        loadLaneWriteHead(args, lanes, m);
        cb.l2i();
        cb.i2b();
        cb.invokestatic(CD_ADDR, "writeInt8Off",
            MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_byte));
      }
      case "writeInt16OffAddr#", "writeWord16OffAddr#", "writeWord8OffAddrAsInt16#",
          "writeWord8OffAddrAsWord16#" -> {
        loadLaneWriteHead(args, lanes, m);
        cb.l2i();
        cb.i2s();
        if (name.contains("Word8")) {
          cb.invokestatic(CD_ADDR, "writeInt16OffAt",
              MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_short));
        } else {
          cb.invokestatic(CD_ADDR, "writeInt16Off",
              MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_short));
        }
      }
      case "writeInt32OffAddr#", "writeWord32OffAddr#", "writeFloatOffAddr#",
          "writeWideCharOffAddr#" -> {
        loadLaneReadHead(args, lanes, m);
        int valueSlot = wordSlot(args.get(2), m);
        cb.lload(valueSlot);
        cb.invokestatic(CD_ADDR, "writeWideCharOff",
            MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_long));
      }
      case "writeWord8OffAddrAsWideChar#", "writeWord8OffAddrAsInt32#",
          "writeWord8OffAddrAsWord32#", "writeWord8OffAddrAsFloat#" -> {
        loadLaneReadHead(args, lanes, m);
        int valueSlot = wordSlot(args.get(2), m);
        cb.lload(valueSlot);
        cb.invokestatic(CD_ADDR, "writeInt32OffAt",
            MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_long));
      }
      case "writeIntOffAddr#", "writeWordOffAddr#", "writeInt64OffAddr#", "writeWord64OffAddr#",
          "writeDoubleOffAddr#", "writeWord8OffAddrAsInt#", "writeWord8OffAddrAsWord#",
          "writeWord8OffAddrAsInt64#", "writeWord8OffAddrAsWord64#",
          "writeWord8OffAddrAsDouble#" -> {
        loadLaneReadHead(args, lanes, m);
        int valueSlot = wordSlot(args.get(2), m);
        cb.lload(valueSlot);
        if (name.contains("Word8")) {
          cb.invokestatic(CD_ADDR, "writeInt64OffAt",
              MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_long));
        } else {
          cb.invokestatic(CD_ADDR, "writeInt64Off",
              MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_long));
        }
      }
      default -> throw new Failure("no lane write emitter for " + name);
    }
  }

  /**
   * W20-5: push one compare/minus side as {@code (owner, offset)}. A
   * lane-carried side uses its tracked lanes; any other side is a genuine
   * boxed {@code Addr} unboxed inline (the lane path refuses plus-bound
   * sides up front, so no dead slot can reach here).
   */
  private void loadLaneAddrSide(Arg a, LaneBinding lane, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    if (lane != null) {
      cb.aload(lane.owner().slot());
      cb.lload(lane.off().slot());
      return;
    }
    Val v = argVal(a, m);
    if (v.local() == null || !v.local().ref()) {
      throw new Failure("lane compare side is not a boxed Addr");
    }
    cb.aload(v.local().slot());
    cb.checkcast(CD_ADDR);
    cb.getfield(CD_ADDR, "owner", CD_Object);
    cb.aload(v.local().slot());
    cb.checkcast(CD_ADDR);
    cb.getfield(CD_ADDR, "token", CD_long);
  }

  /** W20-5: lane equality/ordering over static 2-lane helpers, same 0/1 delivery as fused. */
  private void emitLaneCompare(String name, List<Arg> args, LaneBinding[] lanes, Method m)
      throws Failure {
    CodeBuilder cb = m.cb;
    loadLaneAddrSide(args.get(0), lanes[0], m);
    loadLaneAddrSide(args.get(1), lanes.length > 1 ? lanes[1] : null, m);
    String method = switch (name) {
      case "eqAddr#", "neAddr#" -> "eqAddr";
      case "ltAddr#" -> "ltAddr";
      case "leAddr#" -> "leAddr";
      case "gtAddr#" -> "gtAddr";
      case "geAddr#" -> "geAddr";
      default -> throw new Failure("no lane compare emitter for " + name);
    };
    cb.invokestatic(CD_ADDR, method, MT_LANE_CMP2);
    Label yes = cb.newLabel();
    Label done = cb.newLabel();
    if ("neAddr#".equals(name)) {
      cb.ifeq(yes);
    } else {
      cb.ifne(yes);
    }
    cb.lconst_0();
    cb.goto_(done);
    cb.labelBinding(yes);
    cb.lconst_1();
    cb.labelBinding(done);
  }

  /** W20-5: lane {@code minusAddr#} over the static 2-lane helper. */
  private void emitLaneMinus(List<Arg> args, LaneBinding[] lanes, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    loadLaneAddrSide(args.get(0), lanes[0], m);
    loadLaneAddrSide(args.get(1), lanes.length > 1 ? lanes[1] : null, m);
    cb.invokestatic(CD_ADDR, "minusAddr",
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_Object, CD_long));
  }

  /**
   * Wave 10-4: try lowering {@code op} with a plus-bound Addr operand as a
   * fused {@code Addr.*Plus} call (no transient). Returns false when no
   * designated operand is plus-bound, so the caller takes the generic
   * path. The walk guarantees at most one fused operand per op and no
   * escaping uses, so a committed fusion always emits.
   */
  private boolean tryScalarPlusOp(OpE op, Primops.Spec spec, Cont k, Method m) throws Failure {
    if (m.addrLanes.isEmpty()) {
      // W20-5 fast path: no lane state, the boxed path below owns the op.
    } else if (tryLanePlusOp(op, spec, k, m)) {
      return true;
    }
    if (m.plusAddrs.isEmpty() || !"primop".equals(op.op().k())) {
      return false;
    }
    int[] positions = SCALAR_PLUS_ADDR.get(op.op().name());
    if (positions == null) {
      return false;
    }
    List<Arg> args = op.args();
    PlusResolved[] resolved = new PlusResolved[args.size()];
    boolean any = false;
    for (int p : positions) {
      if (p < args.size()) {
        PlusResolved r = resolvePlus(args.get(p), m);
        if (r != null) {
          resolved[p] = r;
          any = true;
        }
      }
    }
    if (!any) {
      return false;
    }
    CodeBuilder cb = m.cb;
    ClassLimits.requireMethodCode(
        owner == null ? op.op().name() : owner.pretty(), 64 + args.size() * 8);
    String name = op.op().name();
    if (isReadGroup(name)) {
      // Narrow/wide group dispatch first (element scaling lives in the helper).
      emitFusedRead(name, args, resolved, m);
    } else if (isWriteGroup(name)) {
      emitFusedWrite(name, args, resolved, m);
    } else if (isCompareGroup(name)) {
      emitFusedCompare(name, args, resolved, m);
    } else if ("minusAddr#".equals(name)) {
      emitFusedMinus(args, resolved, m);
    } else {
      return false;
    }
    List<Val> results = new ArrayList<>();
    for (int i = 0; i < spec.results(); i++) {
      if (spec.resultReps().get(i).isVoid()) {
        continue;
      }
      Local r = m.alloc(spec.resultIsRef(i));
      results.add(new Val(r, null));
    }
    // The fused call leaves its single result on the stack (compares leave
    // 0/1); writes leave nothing. Store into the result slots.
    storeFusedResults(results, m);
    deliver(results, k, m);
    return true;
  }

  private static boolean isReadGroup(String name) {
    return name.startsWith("read") || name.startsWith("index");
  }

  private static boolean isWriteGroup(String name) {
    return name.startsWith("write");
  }

  private static boolean isCompareGroup(String name) {
    return name.endsWith("Addr#") && (name.startsWith("eq") || name.startsWith("ne")
        || name.startsWith("lt") || name.startsWith("le") || name.startsWith("gt")
        || name.startsWith("ge"));
  }

  /** Store the stacked fused-call results into fresh result slots. */
  private void storeFusedResults(List<Val> results, Method m) {
    // Reads/index/compares/minus produce exactly one non-void result; the
    // fused call leaves it on top of the stack.
    if (!results.isEmpty()) {
      store(results.get(0).local(), m.cb);
    }
  }

  /** Load (base, delta, offset/index) for a fused read/index call. */
  private void loadFusedReadHead(
      List<Arg> args, PlusResolved[] resolved, int addrPos, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    PlusResolved r = resolved[addrPos];
    int offSlot = wordSlot(args.get(1), m);
    cb.aload(r.base().slot());
    cb.checkcast(CD_ADDR);
    cb.lload(r.deltaSlot());
    cb.lload(offSlot);
  }

  /** Emit a fused read/index call with the family's exact post-processing. */
  private void emitFusedRead(
      String name, List<Arg> args, PlusResolved[] resolved, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    loadFusedReadHead(args, resolved, 0, m);
    switch (name) {
      case "readInt8OffAddr#", "indexInt8OffAddr#" -> {
        cb.invokevirtual(CD_ADDR, "readInt8OffPlus", MT_ADDR_READ8_PLUS);
        cb.i2l();
      }
      case "readWord8OffAddr#", "readCharOffAddr#", "readWord8OffAddrAsChar#",
          "indexWord8OffAddr#", "indexWord8OffAddrAsChar#" -> {
        cb.invokevirtual(CD_ADDR, "readInt8OffPlus", MT_ADDR_READ8_PLUS);
        cb.sipush(0xFF);
        cb.iand();
        cb.i2l();
      }
      case "readInt16OffAddr#", "indexInt16OffAddr#" -> {
        // The helper already sign-extends (getShortOpen widens); the legacy
        // emitter stores it directly, so the fused path does too.
        cb.invokevirtual(CD_ADDR, "readInt16OffPlus", MT_ADDR_READ_PLUS);
      }
      case "readWord16OffAddr#", "indexWord16OffAddr#" -> {
        cb.invokevirtual(CD_ADDR, "readInt16OffPlus", MT_ADDR_READ_PLUS);
        cb.ldc(0xffffL);
        cb.land();
      }
      case "readWord8OffAddrAsInt16#", "indexWord8OffAddrAsInt16#" -> {
        // Same sign-extended store as the legacy emitter (no re-extension).
        cb.invokevirtual(CD_ADDR, "readInt16OffAtPlus", MT_ADDR_READ_PLUS);
      }
      case "readWord8OffAddrAsWord16#", "indexWord8OffAddrAsWord16#" -> {
        cb.invokevirtual(CD_ADDR, "readInt16OffAtPlus", MT_ADDR_READ_PLUS);
        cb.ldc(0xffffL);
        cb.land();
      }
      case "readInt32OffAddr#", "indexInt32OffAddr#" -> {
        cb.invokevirtual(CD_ADDR, "readWideCharOffPlus", MT_ADDR_READ_PLUS);
        cb.l2i();
        cb.i2l();
      }
      case "readWord32OffAddr#", "readFloatOffAddr#", "indexWord32OffAddr#", "indexFloatOffAddr#" -> {
        cb.invokevirtual(CD_ADDR, "readWideCharOffPlus", MT_ADDR_READ_PLUS);
      }
      case "readWord8OffAddrAsWideChar#", "indexWord8OffAddrAsWideChar#",
          "readWord8OffAddrAsWord32#", "indexWord8OffAddrAsWord32#",
          "readWord8OffAddrAsFloat#", "indexWord8OffAddrAsFloat#" -> {
        cb.invokevirtual(CD_ADDR, "readInt32OffAtPlus", MT_ADDR_READ_PLUS);
        cb.ldc(0xFFFF_FFFFL);
        cb.land();
      }
      case "readWord8OffAddrAsInt32#", "indexWord8OffAddrAsInt32#" -> {
        cb.invokevirtual(CD_ADDR, "readInt32OffAtPlus", MT_ADDR_READ_PLUS);
        cb.l2i();
        cb.i2l();
      }
      case "readWideCharOffAddr#", "indexWideCharOffAddr#" -> {
        cb.invokevirtual(CD_ADDR, "readWideCharOffPlus", MT_ADDR_READ_PLUS);
      }
      case "readIntOffAddr#", "indexIntOffAddr#", "readWordOffAddr#", "indexWordOffAddr#",
          "readInt64OffAddr#", "indexInt64OffAddr#", "readWord64OffAddr#", "indexWord64OffAddr#",
          "readDoubleOffAddr#", "indexDoubleOffAddr#", "readWord8OffAddrAsInt#",
          "indexWord8OffAddrAsInt#", "readWord8OffAddrAsWord#", "indexWord8OffAddrAsWord#",
          "readWord8OffAddrAsInt64#", "indexWord8OffAddrAsInt64#", "readWord8OffAddrAsWord64#",
          "indexWord8OffAddrAsWord64#", "readWord8OffAddrAsDouble#",
          "indexWord8OffAddrAsDouble#" -> {
        // Element group uses the scaled helper; byte group the raw helper.
        if (name.contains("Word8")) {
          cb.invokevirtual(CD_ADDR, "readInt64OffAtPlus", MT_ADDR_READ_PLUS);
        } else {
          cb.invokevirtual(CD_ADDR, "readInt64OffPlus", MT_ADDR_READ_PLUS);
        }
      }
      default -> throw new Failure("no fused read emitter for " + name);
    }
  }

  /** Load (base, delta, offset/index, value) for a fused write call. */
  private void loadFusedWriteHead(
      List<Arg> args, PlusResolved[] resolved, int addrPos, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    PlusResolved r = resolved[addrPos];
    int offSlot = wordSlot(args.get(1), m);
    int valSlot = wordSlot(args.get(2), m);
    cb.aload(r.base().slot());
    cb.checkcast(CD_ADDR);
    cb.lload(r.deltaSlot());
    cb.lload(offSlot);
    cb.lload(valSlot);
  }

  /** Emit a fused write call with the family's exact value truncation. */
  private void emitFusedWrite(
      String name, List<Arg> args, PlusResolved[] resolved, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    loadFusedWriteHead(args, resolved, 0, m);
    switch (name) {
      case "writeInt8OffAddr#", "writeWord8OffAddr#", "writeCharOffAddr#",
          "writeWord8OffAddrAsChar#" -> {
        cb.l2i();
        cb.i2b();
        cb.invokevirtual(CD_ADDR, "writeInt8OffPlus", MT_ADDR_WRITE8_PLUS);
      }
      case "writeInt16OffAddr#", "writeWord16OffAddr#", "writeWord8OffAddrAsInt16#",
          "writeWord8OffAddrAsWord16#" -> {
        cb.l2i();
        cb.i2s();
        cb.i2l();
        if (name.contains("Word8")) {
          cb.invokevirtual(CD_ADDR, "writeInt16OffAtPlus", MT_ADDR_WRITE_PLUS);
        } else {
          cb.invokevirtual(CD_ADDR, "writeInt16OffPlus", MT_ADDR_WRITE_PLUS);
        }
      }
      case "writeInt32OffAddr#", "writeWord32OffAddr#", "writeFloatOffAddr#",
          "writeWideCharOffAddr#" -> {
        cb.invokevirtual(CD_ADDR, "writeWideCharOffPlus", MT_ADDR_WRITE_PLUS);
      }
      case "writeWord8OffAddrAsWideChar#", "writeWord8OffAddrAsInt32#",
          "writeWord8OffAddrAsWord32#", "writeWord8OffAddrAsFloat#" -> {
        cb.invokevirtual(CD_ADDR, "writeInt32OffAtPlus", MT_ADDR_WRITE_PLUS);
      }
      case "writeIntOffAddr#", "writeWordOffAddr#", "writeInt64OffAddr#", "writeWord64OffAddr#",
          "writeDoubleOffAddr#", "writeWord8OffAddrAsInt#", "writeWord8OffAddrAsWord#",
          "writeWord8OffAddrAsInt64#", "writeWord8OffAddrAsWord64#",
          "writeWord8OffAddrAsDouble#" -> {
        if (name.contains("Word8")) {
          cb.invokevirtual(CD_ADDR, "writeInt64OffAtPlus", MT_ADDR_WRITE_PLUS);
        } else {
          cb.invokevirtual(CD_ADDR, "writeInt64OffPlus", MT_ADDR_WRITE_PLUS);
        }
      }
      default -> throw new Failure("no fused write emitter for " + name);
    }
  }

  /** Emit a fused comparison (carrier-aware eq/ne, unsigned order row). */
  private void emitFusedCompare(
      String name, List<Arg> args, PlusResolved[] resolved, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    if ("eqAddr#".equals(name) || "neAddr#".equals(name)) {
      // Equality is symmetric: fuse whichever side is plus-bound.
      PlusResolved r0 = resolved[0];
      PlusResolved r1 = resolved.length > 1 ? resolved[1] : null;
      if (r0 != null) {
        int other = refSlot(args.get(1), m);
        cb.aload(r0.base().slot());
        cb.lload(r0.deltaSlot());
        cb.aload(other);
        cb.invokestatic(CD_ADDR, "eqPlusCarrier", MT_ADDR_EQ_PLUS_CARRIER);
      } else if (r1 != null) {
        int other = refSlot(args.get(0), m);
        cb.aload(r1.base().slot());
        cb.lload(r1.deltaSlot());
        cb.aload(other);
        cb.invokestatic(CD_ADDR, "eqPlusCarrier", MT_ADDR_EQ_PLUS_CARRIER);
      } else {
        throw new Failure("fused " + name + " has no fused operand");
      }
      Label yes = cb.newLabel();
      Label done = cb.newLabel();
      if ("eqAddr#".equals(name)) {
        cb.ifne(yes);
      } else {
        cb.ifeq(yes);
      }
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(yes);
      cb.lconst_1();
      cb.labelBinding(done);
      return;
    }
    String fused;
    boolean leftFused = resolved[0] != null;
    switch (name) {
      case "ltAddr#" -> fused = leftFused ? "ltPlus" : "ltByPlus";
      case "leAddr#" -> fused = leftFused ? "lePlus" : "leByPlus";
      case "gtAddr#" -> fused = leftFused ? "gtPlus" : "gtByPlus";
      case "geAddr#" -> fused = leftFused ? "gePlus" : "geByPlus";
      default -> throw new Failure("no fused compare emitter for " + name);
    }
    PlusResolved r = leftFused ? resolved[0] : resolved[1];
    int other = refSlot(args.get(leftFused ? 1 : 0), m);
    if (leftFused) {
      // Receiver is the plus base; helper takes (other, delta) in order.
      cb.aload(r.base().slot());
      cb.checkcast(CD_ADDR);
      cb.aload(other);
      cb.checkcast(CD_ADDR);
      cb.lload(r.deltaSlot());
      cb.invokevirtual(CD_ADDR, fused, MT_ADDR_CMP_PLUS);
    } else {
      cb.aload(other);
      cb.checkcast(CD_ADDR);
      cb.aload(r.base().slot());
      cb.checkcast(CD_ADDR);
      cb.lload(r.deltaSlot());
      cb.invokevirtual(CD_ADDR, fused, MT_ADDR_CMP_PLUS);
    }
    Label yes = cb.newLabel();
    Label done = cb.newLabel();
    cb.ifne(yes);
    cb.lconst_0();
    cb.goto_(done);
    cb.labelBinding(yes);
    cb.lconst_1();
    cb.labelBinding(done);
  }

  /** Emit a fused {@code minusAddr#} (either side plus-bound). */
  private void emitFusedMinus(List<Arg> args, PlusResolved[] resolved, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    if (resolved[0] != null) {
      int other = refSlot(args.get(1), m);
      cb.aload(resolved[0].base().slot());
      cb.lload(resolved[0].deltaSlot());
      cb.aload(other);
      cb.invokestatic(CD_ADDR, "minusPlusCarrier", MT_ADDR_MINUS_PLUS_CARRIER);
    } else if (resolved.length > 1 && resolved[1] != null) {
      int other = refSlot(args.get(0), m);
      cb.aload(other);
      cb.aload(resolved[1].base().slot());
      cb.lload(resolved[1].deltaSlot());
      cb.invokestatic(CD_ADDR, "minusByPlusCarrier", MT_ADDR_MINUS_BY_PLUS_CARRIER);
    } else {
      throw new Failure("fused minusAddr# has no fused operand");
    }
  }

  private void letInline(LetE let, Cont k, Method m) throws Failure {
    // W21-5: strict accumulator list-comprehension sum fusion (pure JSTG
    // rewrite, fail-closed): a local non-escaping recursive producer
    // consumed solely by a strict foldl' (+#) loop in the same scope fuses
    // into one unboxed accumulator loop with zero intermediate (:)/I#
    // allocation. Disabled by -Dghcjvm.comprehensionSumFusion=false. Runs
    // first so the fused loop (a recursive local, excluded from PapCoalesce
    // fusion below) keeps its producer/consumer shape; both this pass and
    // PapCoalesce are fail-closed, so either order preserves non-matching
    // shapes exactly.
    LetE fused = ComprehensionSumLowering.isEnabled()
        ? ComprehensionSumLowering.rewriteLet(let, doc.constructors(),
            RegionEscapeLowering.scopeKeys(m))
        : let;
    // W21-5: speculative unboxed IS loop (strict Integer tail loops run
    // their accumulator/index in long registers with exact overflow deopt
    // to the kept boxed loop). Total and fail-closed like the pass above;
    // runs after it so an already-fused comprehension loop is never
    // re-matched (the IS recognizer only fires on boxed Integer updates).
    LetE specFused = SpeculativeIsLoopLowering.isEnabled()
        ? SpeculativeIsLoopLowering.rewriteLet(fused, doc.constructors(),
            RegionEscapeLowering.scopeKeys(m))
        : fused;
    // W21-5: strict foldl'-over-show consumer fusion (pure JSTG rewrite,
    // fail-closed): a foldl' whose list is a recognized show producer with a
    // provably nil tail becomes a recursive byte-index loop over
    // integerToStringBytes# with the consumer applied per byte (no Con.R2
    // spine). Runs after the speculative loop pass so an already-fused
    // register loop is never re-matched (the fused loop has no foldl'
    // shape); both passes are fail-closed, so either order preserves
    // non-matching shapes exactly.
    LetE foldFused = FoldShowLowering.isEnabled()
        ? FoldShowLowering.rewriteLet(specFused, doc.constructors(),
            RegionEscapeLowering.scopeKeys(m))
        : specFused;
    // W20-6: fuse single-use staged unknown applications (let p1 =
    // App(f, args1) in App(p1, args2) -> App(f, args1 ++ args2)) before
    // region analysis, so the fused shape is what escape analysis and
    // emission see. Fixed-arity callees (local functions, joins, inline
    // joins, the loop function) keep their exact-arity calls.
    Expr fusedRoot =
        PapCoalesce.coalesceLets(
            foldFused,
            key ->
                m.fns.containsKey(key)
                    || m.joins.containsKey(key)
                    || m.inlineJoins.containsKey(key)
                    || (m.loopFunction != null && m.loopFunction.key().equals(key)));
    if (!(fusedRoot instanceof LetE fusedLet)) {
      expr(fusedRoot, k, m);
      return;
    }
    // W17-HF2 note: the document-level RegionEscapeLowering rewrite already
    // ran in compile(); this per-let rewrite re-runs only on the freshly
    // fused shape with a freshly computed method-local scope (not the stale
    // avoid set HF2 removed), so the fused App is what escape analysis and
    // emission see. Disabled by -Dghcjvm.regionEscape=false.
    emitLetInline(
        RegionEscapeLowering.rewriteLet(
            fusedLet, doc.constructors(), RegionEscapeLowering.scopeKeys(m)),
        k, m);
  }

  private void emitLetInline(LetE let, Cont k, Method m) throws Failure {
    if (!let.noEscape()) {
      // R-1: recursive groups mix thunks and fun-values; bind every slot,
      // allocate every Thunk/Pap, then fill environments so free-variable
      // aload never sees an uninitialized sibling.
      if (let.rec()) {
        preRegisterRecClosures(let, m);
      }
      localFunctions(let, m);
      List<ThunkPlan> thunks = allocateLocalThunks(let, m);
      List<FunPlan> funs = allocateLocalFunValues(let, m);
      fillLocalThunkEnvs(thunks, m);
      fillLocalFunValueEnvs(funs, m);
      // W27: every charged boxed constructor in the group accumulates into
      // the block-method window (no per-group open/close, no site-count
      // gate): the next basic-block boundary flushes one combined debit
      // for the whole straight-line run, so sibling groups in one block
      // share a single charge. A lone constructor keeps the exact legacy
      // shape (one aload_1, one ldc2_w constant, one chargeAfterSuccess)
      // via the boundary flush.
      for (Bind b : let.binds()) {
        if (b.rhs() instanceof ConRhs con) {
          if (let.rec()) {
            Local l = m.locals.get(b.binder().id().key());
            m.cb.aload(l.slot());
            allocate(con.con(), con.args(), m, letBoxEscapes(let, b, k, m));
            m.cb.dup_x1();
            m.cb.invokevirtual(CD_THUNK, "publish", MethodTypeDesc.of(CD_void, CD_Object));
            m.cb.astore(l.slot());
            // W8-3 Cause A (P1): the slot now holds the fresh Con directly
            // (stack before publish is [holder, Con]; dup_x1 + publish
            // consumes both and leaves [Con]; astore writes the Con). The
            // holder object itself is updated to an INDIRECTION Thunk, but
            // the JVM local no longer names it, so ONLY this outer slot is
            // WHNF. Sibling thunk/Pap envs filled BEFORE this publish still
            // name the holder Thunk object: their deferred bodies snapshot
            // pre-knot WHNF (thunkWhnf/papWhnf) and correctly do NOT inherit
            // WHNF for the captured constructor. SSA: m.alloc/m.bind always
            // mint fresh slots (m.next++); this knot overwrite is the sole
            // store to an already-live slot, and it stores WHNF.
            m.knownWhnf.add(l);
          } else {
            Local l = m.bind(b.binder());
            allocate(con.con(), con.args(), m, letBoxEscapes(let, b, k, m));
            m.cb.astore(l.slot());
            // W8-3 Cause A: direct constructor allocation is WHNF already.
            if (l != null) {
              m.knownWhnf.add(l);
            }
          }
        }
      }
      expr(let.body(), k, m);
      return;
    }
    // Wave 9-3: a bounded non-recursive local join lowers inline in this
    // method when the region commits; otherwise the join keeps its block.
    if (tryInlineRegion(let, k, m)) {
      return;
    }
    // W12-4: a recursive group of two or more mutually tail-recursive joins
    // with identical lane shapes lowers to one shared state-machine block
    // (tableswitch dispatch, single hoisted fuel poll); otherwise each join
    // keeps its block.
    if (tryMultiJoin(let, k, m)) {
      return;
    }
    // Join points: one block each. Their free variables are those of their
    // bodies and of the continuation they share, minus the group itself.
    Set<String> group = new LinkedHashSet<>();
    for (Bind b : let.binds()) {
      group.add(b.binder().id().key());
    }
    TreeSet<Ident> free = new TreeSet<>((a, b) -> a.key().compareTo(b.key()));
    for (Bind b : let.binds()) {
      Closure cl = (Closure) b.rhs();
      Set<String> bound = new LinkedHashSet<>();
      for (Binder a : cl.args()) {
        bound.add(a.id().key());
      }
      for (Ident v : freeExpr(cl.body(), m, group)) {
        if (!bound.contains(v.key())) {
          free.add(v);
        }
      }
    }
    free.addAll(freeCont(k, m));
    free.removeIf(v -> group.contains(v.key()));
    List<Ident> freeList = List.copyOf(free);
    Map<String, Join> scope = new HashMap<>(m.joins);
    List<BlockSpec> specs = new ArrayList<>();
    for (Bind b : let.binds()) {
      BlockSpec spec = newBlock(Abi.JOIN, b.binder().id().pretty());
      specs.add(spec);
      scope.put(b.binder().id().key(),
          new Join(spec.label, ((Closure) b.rhs()).args(), freeList, let.rec(), -1));
    }
    m.joins.putAll(scope);
    for (int i = 0; i < let.binds().size(); i++) {
      Bind b = let.binds().get(i);
      Closure cl = (Closure) b.rhs();
      BlockSpec spec = specs.get(i);
      List<Rep> paramReps = new ArrayList<>();
      for (Binder a : cl.args()) {
        paramReps.addAll(a.reps());
      }
      Map<String, Local> outerLocals = new HashMap<>(m.locals);
      Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
      for (Ident v : freeList) {
        paramReps.add(repOf(v, outerLocals));
      }
      int[] lanes = laneCountsOfReps(paramReps);
      capacity(lanes, "join point " + b.binder().id());
      spec.wordArgs = lanes[0];
      spec.refArgs = lanes[1];
      Map<String, Join> joinsForBody = new HashMap<>(scope);
      Map<String, LocalFn> fnsForBody = new HashMap<>(m.fns);
      LocalFunctions known = m.known;
      boolean allowInline = m.allowInlineCase && m.inlinedCases == 0;
      // P1: snapshot WHNF with the outerLocals copy: later lets in m (after
      // this join group) must not leak into the join body's WHNF set.
      Set<Local> joinWhnf = Set.copyOf(m.knownWhnf);
      spec.body = cb -> guarded(() -> {
        Method jm = new Method(cb, joinsForBody, fnsForBody, known);
        jm.callerKey = m.callerKey;
        jm.allowInlineCase = allowInline;
        Counter c = new Counter();
        // W3-2: formal parameter slots in jump order (non-void formals only,
        // exactly the order the jump site collects vals in). Free variables
        // are invariant across self tail calls and are not loop parameters.
        List<Local> joinParams = new ArrayList<>();
        for (Binder a : cl.args()) {
          Local l = jm.bind(a);
          if (l != null) {
            loadParam(cb, l, c);
            joinParams.add(l);
          }
        }
        for (Ident v : freeList) {
          Local l = jm.alloc(outerLocals.get(v.key()).ref());
          jm.locals.put(v.key(), l);
          jm.repEnv.put(v.key(), outerReps.get(v.key()));
          loadParam(cb, l, c);
        }
        // W8-3: join free variables carry the same values; keep WHNF status.
        // P1: snapshot joinWhnf taken at join emission.
        propagateWhnf(joinWhnf, jm, outerLocals, freeList);
        if (let.rec()) {
          // W3-2: a recursive join body loops inside this method. The
          // backedge stays a goto to the head: W3-1 inline splits inside
          // the alternatives leave these fields active by design.
          jm.loopJoinKey = b.binder().id().key();
          jm.loopParams = joinParams;
          jm.loopHead = cb.newLabel();
          cb.labelBinding(jm.loopHead);
        }
        expr(cl.body(), k, jm);
      });
    }
    expr(let.body(), k, m);
  }

  /**
   * Allocate a local slot for every thunk and fun-value binder in a recursive
   * {@code let} before {@link #localThunks} / {@link #localFunValues} analyse
   * free variables. Known functions stay block-only (no slot).
   */
  private void preRegisterRecClosures(LetE let, Method m) throws Failure {
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof ConRhs) {
        String key = b.binder().id().key();
        if (!m.locals.containsKey(key) && !m.zeroWidth.contains(key)) {
          Local l = m.bind(b.binder());
          m.cb.invokestatic(CD_THUNK, "linkHolder", MethodTypeDesc.of(CD_THUNK));
          m.cb.astore(l.slot());
          // P1: the placeholder is a Thunk holder, never WHNF. Fresh slots
          // start absent from knownWhnf; remove defensively so a reused
          // Local object can never be mistaken for a direct Con.
          m.knownWhnf.remove(l);
        }
        continue;
      }
      if (!(b.rhs() instanceof Closure cl)) {
        continue;
      }
      if (m.known.contains(b.binder().id())) {
        continue;
      }
      if (!Admission.isThunkShape(cl) && !Admission.isFunValueShape(cl)) {
        continue;
      }
      String key = b.binder().id().key();
      if (m.locals.containsKey(key) || m.zeroWidth.contains(key)) {
        continue;
      }
      m.bind(b.binder());
    }
  }

  /**
   * Blocks for the local known functions a {@code let} binds (freeze §7.6).
   * Nothing is allocated at run time: each is a block with its own Info, whose
   * parameters are its arguments and then its lifted free variables.
   */
  private void localFunctions(LetE let, Method m) throws Failure {
    List<Bind> fns = new ArrayList<>();
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof Closure) {
        if (!m.known.contains(b.binder().id())) {
          continue; // thunk or refused form; thunks are emitted by localThunks
        }
        fns.add(b);
      }
    }
    if (fns.isEmpty()) {
      return;
    }
    Map<String, LocalFn> scope = new HashMap<>(m.fns);
    List<BlockSpec> specs = new ArrayList<>();
    for (Bind b : fns) {
      BlockSpec spec = newBlock(Abi.FUNCTION, b.binder().id().pretty());
      specs.add(spec);
      List<Ident> lifted = liftedLocals(b.binder().id(), m);
      scope.put(b.binder().id().key(), new LocalFn(spec.label, ((Closure) b.rhs()).args(), lifted, let.rec()));
    }
    m.fns.putAll(scope);
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    LocalFunctions known = m.known;
    // P1: snapshot WHNF with the outerLocals copy. Local-function bodies run
    // later; sibling thunk/Pap/Con slots allocated after this point (and the
    // recursive Con knot) must not leak in. Only values already proven WHNF
    // at this emission point propagate.
    Set<Local> funWhnf = Set.copyOf(m.knownWhnf);
    for (int i = 0; i < fns.size(); i++) {
      Bind b = fns.get(i);
      Closure cl = (Closure) b.rhs();
      BlockSpec spec = specs.get(i);
      LocalFn fn = scope.get(b.binder().id().key());
      List<Rep> paramReps = new ArrayList<>();
      for (Binder a : cl.args()) {
        paramReps.addAll(a.reps());
      }
      for (Ident v : fn.lifted()) {
        paramReps.add(repOf(v, outerLocals));
      }
      int[] lanes = laneCountsOfReps(paramReps);
      spec.wordArgs = lanes[0];
      spec.refArgs = lanes[1];
      spec.formalArity = cl.args().size();
      Map<String, LocalFn> fnsForBody = new HashMap<>(scope);
      boolean allowInline = m.allowInlineCase && m.inlinedCases == 0;
      spec.body = cb -> guarded(() -> {
        Method fm = new Method(cb, Map.of(), fnsForBody, known);
        fm.allowInlineCase = allowInline;
        Counter c = new Counter();
        List<Local> params = new ArrayList<>();
        for (Binder a : cl.args()) {
          Local l = fm.bind(a);
          params.add(l);
          if (l != null) {
            loadParam(cb, l, c);
          }
        }
        List<Local> extra = new ArrayList<>();
        for (Ident v : fn.lifted()) {
          Local l = fm.alloc(outerLocals.get(v.key()).ref());
          fm.locals.put(v.key(), l);
          fm.repEnv.put(v.key(), outerReps.get(v.key()));
          loadParam(cb, l, c);
          extra.add(l);
        }
        // W8-3: lifted free variables carry the same values; keep WHNF status.
        // P1: snapshot funWhnf taken at function-group emission.
        propagateWhnf(funWhnf, fm, outerLocals, fn.lifted());
        fm.loopHead = cb.newLabel();
        fm.loopFunction = b.binder().id();
        fm.callerKey = b.binder().id().key();
        fm.loopParams = params;
        fm.loopExtra = extra;
        fm.loopLabel = spec.label;
        fm.loopArity = cl.args().size();
        // W20-5: lane-carry pointer-walking loops. The analysis is purely
        // syntactic and fail-closed; carried Addr params are unboxed once
        // here (no validation yet: deferred to the first lane use, exactly
        // like the boxed path) and their boxed slots poisoned.
        Set<String> laneKeys = analyzeLaneParams(cl, b.binder().id());
        if (!laneKeys.isEmpty()) {
          List<String> keys = new ArrayList<>();
          for (Binder a : cl.args()) {
            keys.add(isVoidFormal(a) ? null : a.id().key());
          }
          fm.loopParamKeys = keys;
          bindLaneParams(fm, cl, laneKeys);
        }
        cb.labelBinding(fm.loopHead);
        expr(cl.body(), new Tail(), fm);
      });
    }
  }

  /**
   * Let-bound updatable/single-entry thunks: a THUNK entry block plus a
   * {@link ghcjvm.rts.Thunk} allocated into a local. Free variables are
   * captured in the thunk environment and installed as argument registers on
   * enter. Allocation is separated from {@link #fillLocalThunkEnvs} so a
   * recursive mix with fun-values can construct every Pap first (R-1).
   */
  private record ThunkPlan(Bind bind, BlockSpec spec, Local slot, List<Ident> free,
      boolean envFilled) {}

  /**
   * Per-site full-width proof for one local thunk (Goal 0024 THUNK/PAP
   * seam): true iff every captured WORD-lane free variable has a full
   * machine-word representation. Reference lanes are classified at
   * runtime and need no proof. A missing rep record is a loud internal
   * failure, never a silent false (which would refuse future
   * observations mysteriously).
   */
  private boolean captureWordsFullWidth(Method m, Set<Ident> free, Ident owner) throws Failure {
    for (Ident v : free) {
      Local loc = m.locals.get(v.key());
      if (loc.ref()) {
        continue;
      }
      Rep rep = m.repEnv.get(v.key());
      if (rep == null) {
        throw new Failure("no recorded rep for captured " + v + " of thunk " + owner);
      }
      if (!isFullWordRep(rep)) {
        return false;
      }
    }
    return true;
  }

  /** Full machine-word width: INT/INT64/WORD/WORD64/DOUBLE (narrow lanes and FLOAT are not). */
  private static boolean isFullWordRep(Rep rep) {
    return switch (rep.kind()) {
      case INT, INT64, WORD, WORD64, DOUBLE -> true;
      default -> false;
    };
  }

  private List<ThunkPlan> allocateLocalThunks(LetE let, Method m) throws Failure {
    List<Bind> thunks = new ArrayList<>();
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof Closure cl
          && !m.known.contains(b.binder().id())
          && Admission.isThunkShape(cl)) {
        thunks.add(b);
      }
    }
    if (thunks.isEmpty()) {
      return List.of();
    }
    List<ThunkPlan> plans = new ArrayList<>();
    // Bind every thunk local first so recursive free refs resolve to slots.
    // Rec groups may already hold slots from preRegisterRecClosures (R-1).
    // W15-2: BlockSpecs are created in the allocation loop below (lazy binds
    // only), so eagerly-evaluated binds never consume a block or a label; a
    // group with no eager bind keeps byte-identical labels.
    for (Bind b : thunks) {
      Local slot = m.locals.get(b.binder().id().key());
      if (slot == null && !m.zeroWidth.contains(b.binder().id().key())) {
        slot = m.bind(b.binder());
      }
      plans.add(new ThunkPlan(b, null, slot, List.of(), false));
    }
    List<ThunkPlan> withFree = new ArrayList<>();
    for (ThunkPlan p : plans) {
      Closure cl = (Closure) p.bind().rhs();
      TreeSet<Ident> free = new TreeSet<>((a, c) -> a.key().compareTo(c.key()));
      for (Ident v : freeExpr(cl.body(), m, Set.of())) {
        if (m.zeroWidth.contains(v.key())) {
          continue;
        }
        if (!m.locals.containsKey(v.key())) {
          throw new Failure("free variable " + v + " of thunk " + p.bind().binder().id() + " is not in scope");
        }
        free.add(v);
      }
      withFree.add(new ThunkPlan(p.bind(), null, p.slot(), List.copyOf(free), false));
    }
    plans = withFree;
    // W15-2 optimistic evaluation: per-bind state for the allocation loop.
    // `available` holds binder keys whose slots are bound AND initialized at
    // the current emission point (outer scope plus earlier same-group binds
    // in order); later siblings and sibling constructors/Paps bound
    // afterwards are excluded, so an eager body can never read an
    // uninitialized slot.
    Set<String> available = new LinkedHashSet<>(m.locals.keySet());
    for (Bind b : thunks) {
      available.remove(b.binder().id().key());
    }
    Map<String, Boolean> optimisticRefOf = new HashMap<>();
    Set<String> optimisticEvaluated = new HashSet<>();
    for (Map.Entry<String, Local> e : m.locals.entrySet()) {
      optimisticRefOf.put(e.getKey(), e.getValue().ref());
      if (m.knownWhnf.contains(e.getValue())) {
        optimisticEvaluated.add(e.getKey());
      }
    }
    java.util.function.Function<String, Closure> optimisticCallees = null;
    if (!let.rec()) {
      optimisticCallees = key -> {
        Closure c = topFns.get(key);
        if (c == null || c.args().isEmpty() || !entryLabel.containsKey(key)) {
          return null;
        }
        Verdict v = verdicts.get(key);
        if (v == null || v.refusal() != null) {
          return null;
        }
        return c;
      };
    }
    java.util.function.Function<String, Closure> callees = optimisticCallees;
    // Allocate Thunk objects first so recursive free refs can name siblings.
    // A non-recursive let's free variables are already bound and initialized,
    // so its small-shape thunks allocate directly through the flat factories
    // with the environment filled at construction; recursive groups keep
    // `new Thunk` so every sibling reference lands in its slot before any
    // sibling (or Pap) reads it, with environments filled afterwards.
    // W15-2: a non-recursive thunk whose body classifies total/cheap (Tier 1)
    // or bounded-speculative-total (Tier 2) evaluates inline here with zero
    // Thunk allocation instead; every other bind keeps the exact legacy path.
    for (int i = 0; i < plans.size(); i++) {
      ThunkPlan p = plans.get(i);
      CodeBuilder cb = m.cb;
      Map<String, Local> envLocals = new HashMap<>(m.locals);
      List<Ident> words = new ArrayList<>();
      List<Ident> refs = new ArrayList<>();
      for (Ident v : p.free()) {
        (envLocals.get(v.key()).ref() ? refs : words).add(v);
      }
      String bindKey = p.bind().binder().id().key();
      OptimisticEval.Decision optimistic = null;
      if (!let.rec() && p.slot() != null && p.slot().ref()) {
        Set<String> staticRefs = new HashSet<>();
        for (Ident v : p.free()) {
          if (!v.isLocal()) {
            try {
              if (admission.top(v) != null
                  || doc.constructors().containsKey(Admission.conKeyOfWorker(v))) {
                staticRefs.add(v.key());
              }
            } catch (RuntimeException e) {
              // Not a resolvable program reference: stays lazy below.
            }
          }
        }
        java.util.function.Function<String, Ident> ctorOf = key -> {
          Local found = m.locals.get(key);
          return found == null ? null : m.optimisticCtors.get(found);
        };
        java.util.function.Function<String, Set<Integer>> whnfFieldsOf = key -> {
          Local found = m.locals.get(key);
          if (found == null) {
            return Set.of();
          }
          Set<Integer> s = m.optimisticWhnfFields.get(found);
          return s == null ? Set.of() : Set.copyOf(s);
        };
        java.util.function.BiFunction<String, Integer, String> fieldCtorOf = (key, idx) -> {
          Local found = m.locals.get(key);
          if (found == null) {
            return null;
          }
          Map<Integer, Ident> fctors = m.optimisticFieldCtors.get(found);
          Ident fc = fctors == null ? null : fctors.get(idx);
          return fc == null ? null : fc.key();
        };
        OptimisticEval.Ctx ctx = new OptimisticEval.Ctx(bindKey, Set.copyOf(available),
            Set.copyOf(optimisticEvaluated), Map.copyOf(optimisticRefOf),
            ctorOf, doc.constructors(), callees, staticRefs,
            doc.module() + "::" + bindKey, whnfFieldsOf, fieldCtorOf);
        optimistic = OptimisticEval.classify(((Closure) p.bind().rhs()).body(), ctx);
        optimisticSites.put(doc.module() + "::" + bindKey, optimistic.reason());
        if (optimistic.eager()) {
          List<Arg> guardDivisors = guardedDivisors(optimistic.tree());
          if (!guardDivisors.isEmpty()) {
            // W20-3 guarded division: the tree divides by an outer word
            // local, so evaluate eagerly only when every divisor is non-zero
            // and allocate the lazy Thunk otherwise (divZeroError laziness
            // preserved: an unused zero-divisor bind never throws).
            BlockSpec gspec = newBlock(Abi.THUNK, p.bind().binder().id().pretty());
            gspec.captureWordsFullWidth =
                captureWordsFullWidth(m, new LinkedHashSet<>(p.free()), p.bind().binder().id());
            Label fallback = m.cb.newLabel();
            Label done = m.cb.newLabel();
            for (Arg d : guardDivisors) {
              Val dv;
              try {
                dv = argVal(d, m);
              } catch (Failure f2) {
                throw new Failure(
                    "optimistic guarded division has no emittable divisor: " + d);
              }
              if (dv.ref() || (dv.local() == null && dv.word() == null)) {
                throw new Failure(
                    "optimistic guarded division divisor is not a word value: " + d);
              }
              load(dv, m.cb);
              m.cb.ldc(0L);
              m.cb.lcmp();
              m.cb.ifeq(fallback);
            }
            emitOptimisticEager(p.bind(), p.slot(), optimistic.tree(), ctx, m);
            // The zero path stores a Thunk, so the slot is NOT proven WHNF:
            // scrub any per-slot provenance the eager emission recorded so
            // later selectors revalidate instead of trusting it.
            m.optimisticWhnfFields.remove(p.slot());
            m.optimisticFieldCtors.remove(p.slot());
            m.optimisticFieldLocals.remove(p.slot());
            m.cb.goto_(done);
            m.cb.labelBinding(fallback);
            boolean gfilled = emitLazyThunkAlloc(m.cb, p, gspec, words, refs, envLocals, m,
                !let.rec() && isSmallFlatShape(words.size(), refs.size()));
            if (!gfilled) {
              // The slot provably holds the fresh thunk on this branch: fill
              // its environment now. The post-join fill must skip this plan
              // (the slot may hold an evaluated Con instead).
              fillOneThunkEnv(m.cb, p.slot(), words, refs, envLocals);
              gfilled = true;
            }
            m.cb.labelBinding(done);
            optimisticSites.put(doc.module() + "::" + bindKey,
                optimistic.reason() + "+guarded-div");
            available.add(bindKey);
            optimisticRefOf.put(bindKey, true);
            plans.set(i, new ThunkPlan(p.bind(), gspec, p.slot(), p.free(), gfilled));
            continue;
          }
          Ident produced = emitOptimisticEager(p.bind(), p.slot(), optimistic.tree(), ctx, m);
          // W8-3 Cause A: the slot now holds a direct WHNF value, so later
          // uses skip ENTER through the proven path.
          m.knownWhnf.add(p.slot());
          if (produced != null) {
            m.optimisticCtors.put(p.slot(), produced);
          }
          available.add(bindKey);
          optimisticRefOf.put(bindKey, true);
          optimisticEvaluated.add(bindKey);
          plans.set(i, new ThunkPlan(p.bind(), null, p.slot(), p.free(), true));
          continue;
        }
      } else if (p.slot() != null) {
        optimisticSites.put(doc.module() + "::" + bindKey,
            let.rec() ? "lazy:recursive-group" : "lazy:non-reference-slot");
      }
      // Wave 22A (ISO-03) single-entry thunks, Wave 22C-widened to every
      // environment shape. Runs after optimistic eager evaluation (which
      // already eliminates total/cheap bodies with zero allocation); a
      // lowering hit allocates a SingleEntry with the environment at
      // construction and never pushes an update frame. Word-capturing and
      // wider-than-2-ref shapes route through the general
      // Thunk.singleEntry(words, refs) factory. Kill switch:
      // -Dghcjvm.codegen.singleEntryThunk=false.
      if (!let.rec()
          && singleEntryThunkEnabled()
          && p.slot() != null
          && p.slot().ref()
          && SingleEntryThunkLowering.isEligible(let, p.bind())) {
        BlockSpec seSpec = newBlock(Abi.THUNK, p.bind().binder().id().pretty());
        seSpec.captureWordsFullWidth = true;
        emitSingleEntryAlloc(cb,
            new ThunkPlan(p.bind(), seSpec, p.slot(), p.free(), false), words, refs, envLocals);
        m.knownWhnf.remove(p.slot());
        plans.set(i, new ThunkPlan(p.bind(), seSpec, p.slot(), p.free(), true));
        available.add(bindKey);
        optimisticRefOf.put(bindKey, p.slot().ref());
        continue;
      }
      // Wave 22A (ISO-03) selector thunks, Wave 22C-trimmed. A matched
      // projection allocates Selector(info, target, fieldIndex) with the
      // eager in-place WHNF peek in the factory; the block carries the
      // selector's Info but no emitted body (Selector.enter never runs
      // block code, driving the shared target under a SelectorFrame or
      // the lazy field under a ThunkUpdate frame instead). Field
      // projection reads Con.ref(i), covering the Wave 21
      // W1R3/W1R4/W3/W4 shapes. Kill switches:
      // -Dghcjvm.codegen.selectorThunk=false (or the RTS shortening
      // switch).
      if (!let.rec()
          && selectorThunkEnabled()
          && p.slot() != null
          && p.slot().ref()
          && words.isEmpty()
          && refs.size() == 1
          && p.bind().rhs() instanceof Closure selCl
          && selCl.update().equals("updatable")) {
        java.util.Optional<SelectorThunkLowering.Spec> selSpec =
            SelectorThunkLowering.match(p.bind(), doc.constructors());
        if (selSpec.isPresent()
            && refs.get(0).key().equals(selSpec.get().targetKey())
            && m.locals.containsKey(selSpec.get().targetKey())) {
          BlockSpec selBlock = newBlock(Abi.THUNK, p.bind().binder().id().pretty());
          selBlock.captureWordsFullWidth = true;
          // Wave 22C (ISO-03b): dead selector body blocks are not
          // emitted (see BlockSpec.bodyless): allocation needs the
          // label's Info only.
          selBlock.bodyless = true;
          infoLoad(selBlock.label).accept(cb);
          cb.aload(m.locals.get(selSpec.get().targetKey()).slot());
          cb.ldc(selSpec.get().fieldRefIndex());
          cb.invokestatic(CD_THUNK, "selector", MT_THUNK_SELECTOR);
          cb.astore(p.slot().slot());
          m.knownWhnf.remove(p.slot());
          plans.set(i, new ThunkPlan(p.bind(), selBlock, p.slot(), p.free(), true));
          available.add(bindKey);
          optimisticRefOf.put(bindKey, p.slot().ref());
          continue;
        }
      }
      BlockSpec spec = newBlock(Abi.THUNK, p.bind().binder().id().pretty());
      spec.captureWordsFullWidth =
          captureWordsFullWidth(m, new LinkedHashSet<>(p.free()), p.bind().binder().id());
      boolean filled = emitLazyThunkAlloc(cb, p, spec, words, refs, envLocals, m,
          !let.rec() && isSmallFlatShape(words.size(), refs.size()));
      plans.set(i, new ThunkPlan(p.bind(), spec, p.slot(), p.free(), filled));
      available.add(bindKey);
      if (p.slot() != null) {
        optimisticRefOf.put(bindKey, p.slot().ref());
      }
    }
    LocalFunctions known = m.known;
    Map<String, LocalFn> fnsForBody = new HashMap<>(m.fns);
    for (ThunkPlan p : plans) {
      if (p.spec() == null) {
        // W15-2 eager bind: evaluated inline in the allocation loop above;
        // no block, no body, no environment to fill.
        continue;
      }
      Closure cl = (Closure) p.bind().rhs();
      BlockSpec spec = p.spec();
      List<Rep> paramReps = new ArrayList<>();
      Map<String, Local> envLocals = new HashMap<>(m.locals);
      Map<String, Rep> envReps = new HashMap<>(m.repEnv);
      for (Ident v : p.free()) {
        Local loc = envLocals.get(v.key());
        paramReps.add(loc.ref() ? Rep.LIFTED : Rep.INT);
      }
      int[] lanes = laneCountsOfReps(paramReps);
      capacity(lanes, "thunk " + p.bind().binder().id());
      spec.wordArgs = lanes[0];
      spec.refArgs = lanes[1];
      if (spec.bodyless) {
        // Wave 22C (ISO-03b): dead selector body blocks are not emitted.
        // Lane metadata above still feeds the block's Info; the RTS
        // entry never runs block code.
        continue;
      }
      List<Ident> freeList = p.free();
      // P1: snapshot WHNF eagerly at thunk emission. In a recursive letrec
      // this precedes the Con knot-tying publish: a sibling Con slot still
      // holds its Thunk holder here, so it is (correctly) absent from the
      // snapshot even though m.knownWhnf will contain it later. Never read
      // m.knownWhnf lazily inside the deferred body.
      Set<Local> thunkWhnf = Set.copyOf(m.knownWhnf);
      spec.body = cb -> guarded(() -> {
        Method tm = new Method(cb, Map.of(), fnsForBody, known);
        tm.callerKey = m.callerKey;
        Counter c = new Counter();
        for (Ident v : freeList) {
          Local outer = envLocals.get(v.key());
          Local l = tm.alloc(outer.ref());
          tm.locals.put(v.key(), l);
          tm.repEnv.put(v.key(), envReps.get(v.key()));
          loadParam(cb, l, c);
        }
        // W8-3: captured free variables carry the same values; keep WHNF status.
        // P1: snapshot thunkWhnf taken at thunk emission (pre-knot).
        propagateWhnf(thunkWhnf, tm, envLocals, freeList);
        expr(cl.body(), new Tail(), tm);
      });
    }
    return plans;
  }

  /** Flat inline shapes: at most one word lane and two reference lanes. */
  private static boolean isSmallFlatShape(int wordCount, int refCount) {
    return (wordCount == 0 && refCount <= 2) || (wordCount == 1 && refCount <= 1);
  }

  /**
   * W15-2: evaluate an optimistic-evaluation bind inline into {@code slot}.
   * The body was classified total/cheap (Tier 1) or bounded-speculative-total
   * (Tier 2) by {@link OptimisticEval}; this emits the same straight-line
   * bytecode the lazy thunk body would execute on first entry, but at
   * let-entry with zero {@code Thunk} allocation. Returns the produced
   * constructor when the value is statically a constructor application.
   * Every accepted shape is revalidated here and fails the compile on any
   * mismatch, so a classifier bug can only break compilation, never runtime
   * bottom preservation.
   */
  private Ident emitOptimisticEager(Bind b, Local slot, Expr tree, OptimisticEval.Ctx ctx,
      Method m) throws Failure {
    return emitEagerRef(tree, slot, ctx, m);
  }

  /**
   * W15-2: statically proven constructor for a name in the current scope, or
   * null. Resolves through the live slot so shadowing and scope restores
   * stay sound; a miss simply keeps the lazy path.
   */
  private Ident optimisticCtorOf(String key, Method m) {
    Local found = m.locals.get(key);
    return found == null ? null : m.optimisticCtors.get(found);
  }

  /**
   * W15-2: emit a lifted-valued eager tree into {@code slot}. Case binders
   * are bound as ordinary locals (snapshotted and restored per case below),
   * so {@link #argVal} and {@link #allocate} work unchanged. Returns the
   * produced constructor, or null when the constructor is not statically
   * known.
   */
  private Ident emitEagerRef(Expr e, Local slot, OptimisticEval.Ctx ctx, Method m)
      throws Failure {
    if (e instanceof ConE con) {
      Constructor desc = doc.constructors().get(con.con().key());
      if (desc == null) {
        throw new Failure("optimistic constructor " + con.con() + " has no descriptor");
      }
      if (desc.fieldReps() == null || con.args().size() != desc.fieldReps().size()) {
        throw new Failure("optimistic constructor " + con.con() + " arity mismatch");
      }
      allocate(con.con(), con.args(), m);
      m.cb.astore(slot.slot());
      // P1: record per-field WHNF provenance for future selectors. A
      // reference field is proven WHNF only when its argument is a literal
      // reference, a static reference, or a local already proven WHNF.
      Set<Integer> whnf = new HashSet<>();
      Map<Integer, Ident> fctors = new HashMap<>();
      Map<Integer, Local> flocs = new HashMap<>();
      for (int i = 0; i < desc.fieldReps().size(); i++) {
        if (!desc.fieldReps().get(i).isRef()) {
          continue;
        }
        Arg arg = con.args().get(i);
        if (arg instanceof LitArg) {
          whnf.add(i);
        } else if (arg instanceof VarArg va) {
          if (!va.id().isLocal()) {
            if (ctx.staticRefs().contains(va.id().key())) {
              whnf.add(i);
            }
            continue;
          }
          Local src = m.locals.get(va.id().key());
          if (src != null && m.knownWhnf.contains(src)) {
            whnf.add(i);
            Ident fc = m.optimisticCtors.get(src);
            if (fc != null) {
              fctors.put(i, fc);
            }
            flocs.put(i, src);
          }
        }
      }
      m.optimisticWhnfFields.put(slot, whnf);
      m.optimisticFieldCtors.put(slot, fctors);
      m.optimisticFieldLocals.put(slot, flocs);
      return con.con();
    }
    if (e instanceof App app && app.args().isEmpty()) {
      Local src = m.local(app.fun());
      if (!src.ref() || !slot.ref()) {
        throw new Failure("optimistic copy bank mismatch for " + app.fun());
      }
      load(new Val(src, null), m.cb);
      store(slot, m.cb);
      // P1: a copy aliases the source object, so it inherits the source's
      // per-field provenance.
      Set<Integer> sw = m.optimisticWhnfFields.get(src);
      Map<Integer, Ident> sc = m.optimisticFieldCtors.get(src);
      Map<Integer, Local> sl = m.optimisticFieldLocals.get(src);
      m.optimisticWhnfFields.put(slot, sw == null ? Set.of() : new HashSet<>(sw));
      m.optimisticFieldCtors.put(slot, sc == null ? new HashMap<>() : new HashMap<>(sc));
      m.optimisticFieldLocals.put(slot, sl == null ? new HashMap<>() : new HashMap<>(sl));
      return optimisticCtorOf(app.fun().key(), m);
    }
    if (e instanceof CaseE c) {
      return emitEagerCase(c, slot, ctx, m);
    }
    throw new Failure("optimistic evaluation reached a non-eager shape: " + e);
  }

  /**
   * W15-2: emit an eager case tree. Map snapshots around the whole case keep
   * sibling alternatives and outer scopes sound under shadowing: every name
   * bound here is invisible outside this subtree.
   */
  private Ident emitEagerCase(CaseE c, Local slot, OptimisticEval.Ctx ctx, Method m)
      throws Failure {
    Map<String, Local> savedLocals = new HashMap<>(m.locals);
    Map<String, Rep> savedReps = new HashMap<>(m.repEnv);
    try {
      String t = c.altType().t();
      if (t.equals("prim")) {
        return emitEagerPrimCase(c, slot, ctx, m);
      }
      if (t.equals("alg") || t.equals("poly")) {
        return emitEagerAlgCase(c, slot, ctx, m);
      }
      throw new Failure("optimistic evaluation reached a " + t + " case");
    } finally {
      m.locals.clear();
      m.locals.putAll(savedLocals);
      m.repEnv.clear();
      m.repEnv.putAll(savedReps);
    }
  }

  /** W15-2: bind a case binder as an ordinary local when it carries a value. */
  private Local bindEagerBinder(Binder binder, Method m) throws Failure {
    if (binder.reps().size() != 1 || binder.reps().get(0).isVoid()) {
      return null;
    }
    return m.bind(binder);
  }

  /** W15-2: primitive case over a total scrutinee with total alternatives. */
  private Ident emitEagerPrimCase(CaseE c, Local slot, OptimisticEval.Ctx ctx, Method m)
      throws Failure {
    Local temp = emitEagerWord(c.scrut(), m);
    Local bound = null;
    if (c.binder().reps().size() == 1 && !c.binder().reps().get(0).isVoid()) {
      if (c.binder().reps().get(0).isRef()) {
        throw new Failure("optimistic primitive case binds a reference");
      }
      bound = m.bind(c.binder());
      load(new Val(temp, null), m.cb);
      store(bound, m.cb);
    }
    List<Alt> lits = new ArrayList<>();
    Alt deflt = null;
    for (Alt alt : c.alts()) {
      if (alt.c().equals("lit")) {
        if (alt.lit() == null) {
          throw new Failure("optimistic literal case has no literal");
        }
        lits.add(alt);
      } else if (alt.c().equals("default")) {
        if (deflt != null) {
          throw new Failure("optimistic case has two defaults");
        }
        deflt = alt;
      } else {
        throw new Failure("optimistic primitive case has a " + alt.c() + " alternative");
      }
    }
    boolean single = lits.size() + (deflt == null ? 0 : 1) == 1;
    Label done = m.cb.newLabel();
    Ident produced = null;
    for (Alt alt : lits) {
      Label next = m.cb.newLabel();
      compareLiteral(m.cb, temp, alt.lit());
      m.cb.ifne(next);
      Ident arm = emitEagerRef(alt.rhs(), slot, ctx, m);
      if (single) {
        produced = arm;
      }
      m.cb.goto_(done);
      m.cb.labelBinding(next);
    }
    if (deflt != null) {
      Ident arm = emitEagerRef(deflt.rhs(), slot, ctx, m);
      produced = single ? arm : null;
    } else {
      // P2: a primitive case without an explicit default is partial and
      // must never be evaluated eagerly; the classifier keeps it lazy, and
      // this revalidation fails the compile on any mismatch.
      throw new Failure("optimistic primitive case has no default");
    }
    m.cb.labelBinding(done);
    return produced;
  }

  /** W15-2: default-only dispatch over an evaluated reference, or a selector. */
  private Ident emitEagerAlgCase(CaseE c, Local slot, OptimisticEval.Ctx ctx, Method m)
      throws Failure {
    List<Alt> datas = new ArrayList<>();
    Alt deflt = null;
    for (Alt alt : c.alts()) {
      if (alt.c().equals("data")) {
        datas.add(alt);
      } else if (alt.c().equals("default")) {
        if (deflt != null) {
          throw new Failure("optimistic case has two defaults");
        }
        deflt = alt;
      } else {
        throw new Failure("optimistic algebraic case has a " + alt.c() + " alternative");
      }
    }
    if (!(c.scrut() instanceof App scrut) || !scrut.args().isEmpty()) {
      throw new Failure("optimistic algebraic case has a non-variable scrutinee");
    }
    Local src = m.local(scrut.fun());
    if (!src.ref()) {
      throw new Failure("optimistic algebraic case scrutinee is not a reference");
    }
    if (datas.isEmpty()) {
      if (deflt == null) {
        throw new Failure("optimistic algebraic case has no alternative");
      }
      Local bound = bindEagerBinder(c.binder(), m);
      if (bound != null) {
        if (!bound.ref()) {
          throw new Failure("optimistic algebraic case binds a word");
        }
        load(new Val(src, null), m.cb);
        store(bound, m.cb);
        Ident scrutCtor = optimisticCtorOf(scrut.fun().key(), m);
        if (scrutCtor != null) {
          m.optimisticCtors.put(bound, scrutCtor);
        }
        // P1: the binder aliases the scrutinee object, so it inherits the
        // scrutinee's per-field provenance.
        Set<Integer> sw = m.optimisticWhnfFields.get(src);
        Map<Integer, Ident> sc = m.optimisticFieldCtors.get(src);
        Map<Integer, Local> sl = m.optimisticFieldLocals.get(src);
        m.optimisticWhnfFields.put(bound, sw == null ? Set.of() : new HashSet<>(sw));
        m.optimisticFieldCtors.put(bound, sc == null ? new HashMap<>() : new HashMap<>(sc));
        m.optimisticFieldLocals.put(bound, sl == null ? new HashMap<>() : new HashMap<>(sl));
      }
      return emitEagerRef(deflt.rhs(), slot, ctx, m);
    }
    if (datas.size() != 1) {
      throw new Failure("optimistic selector has several constructors");
    }
    Alt data = datas.get(0);
    Ident ctor = optimisticCtorOf(scrut.fun().key(), m);
    if (ctor == null || data.con() == null || !data.con().key().equals(ctor.key())) {
      throw new Failure("optimistic selector has no proven constructor");
    }
    Constructor desc = doc.constructors().get(ctor.key());
    if (desc == null || desc.fieldReps() == null
        || data.binders().size() != desc.fieldReps().size()) {
      throw new Failure("optimistic selector has no descriptor");
    }
    for (int i = 0; i < data.binders().size(); i++) {
      Binder binder = data.binders().get(i);
      Rep field = desc.fieldReps().get(i);
      if (field == null || field.isVoid() || binder.reps().size() != 1
          || binder.reps().get(0).isVoid()
          || binder.reps().get(0).isRef() != field.isRef()) {
        throw new Failure("optimistic selector field " + i + " mismatches its binder");
      }
    }
    if (!(data.rhs() instanceof App rhs) || !rhs.args().isEmpty()) {
      throw new Failure("optimistic selector copies no field");
    }
    int selIdx = -1;
    for (int i = 0; i < data.binders().size(); i++) {
      Binder binder = data.binders().get(i);
      if (binder.id().key().equals(rhs.fun().key())) {
        if (binder.reps().size() != 1 || !binder.reps().get(0).isRef()) {
          throw new Failure("optimistic selector copies a word field");
        }
        selIdx = i;
      }
    }
    if (selIdx < 0) {
      throw new Failure("optimistic selector copies no field");
    }
    // P1 revalidation: the selected reference field must itself be proven
    // WHNF at construction; otherwise the copy would move an unevaluated
    // Thunk without entering it. The classifier keeps such selectors lazy,
    // so reaching here is a defect and must fail the compile.
    Set<Integer> liveWhnf = m.optimisticWhnfFields.get(src);
    if (liveWhnf == null || !liveWhnf.contains(selIdx)) {
      throw new Failure("optimistic selector copies a field that is not proven WHNF");
    }
    try {
      Set<Integer> ctxWhnf = ctx.whnfFieldsOf().apply(scrut.fun().key());
      if (ctxWhnf == null || !ctxWhnf.contains(selIdx)) {
        throw new Failure("optimistic selector copies a field that is not proven WHNF");
      }
    } catch (RuntimeException e) {
      throw new Failure("optimistic selector copies a field that is not proven WHNF");
    }
    // Describe every constructor matched here, so the linker knows it even
    // when this module never allocates one (mirrors the lazy dispatch).
    cons.computeIfAbsent(data.con().key(), x -> cons.size());
    Local tag = m.alloc(false);
    m.cb.aload(src.slot());
    m.cb.checkcast(CD_CON);
    m.cb.getfield(CD_CON, "info", CD_INFO);
    m.cb.getfield(CD_INFO, "tag", CD_int);
    m.cb.i2l();
    m.cb.lstore(tag.slot());
    Label next = m.cb.newLabel();
    Label done = m.cb.newLabel();
    m.cb.lload(tag.slot());
    m.cb.ldc((long) desc.tag());
    m.cb.lcmp();
    m.cb.ifne(next);
    readFields(src, desc, data.binders(), m);
    // P1: seed the selected field binder with the field's proven
    // constructor and transitive provenance so the copy below inherits
    // the exact WHNF value (and the result slot marks WHNF downstream).
    Local selLocal = m.locals.get(rhs.fun().key());
    if (selLocal != null) {
      Map<Integer, Ident> srcFctors = m.optimisticFieldCtors.get(src);
      Map<Integer, Local> srcFlocs = m.optimisticFieldLocals.get(src);
      Ident fctor = srcFctors == null ? null : srcFctors.get(selIdx);
      Local orig = srcFlocs == null ? null : srcFlocs.get(selIdx);
      if (fctor != null) {
        m.optimisticCtors.put(selLocal, fctor);
      }
      if (orig != null) {
        Set<Integer> ow = m.optimisticWhnfFields.get(orig);
        Map<Integer, Ident> oc = m.optimisticFieldCtors.get(orig);
        Map<Integer, Local> ol = m.optimisticFieldLocals.get(orig);
        m.optimisticWhnfFields.put(selLocal, ow == null ? Set.of() : new HashSet<>(ow));
        m.optimisticFieldCtors.put(selLocal, oc == null ? new HashMap<>() : new HashMap<>(oc));
        m.optimisticFieldLocals.put(selLocal, ol == null ? new HashMap<>() : new HashMap<>(ol));
      } else {
        m.optimisticWhnfFields.put(selLocal, Set.of());
        m.optimisticFieldCtors.put(selLocal, new HashMap<>());
        m.optimisticFieldLocals.put(selLocal, new HashMap<>());
      }
    }
    Ident produced = emitEagerRef(data.rhs(), slot, ctx, m);
    m.cb.goto_(done);
    m.cb.labelBinding(next);
    if (deflt != null) {
      emitEagerRef(deflt.rhs(), slot, ctx, m);
      produced = null;
    } else {
      otherwise(null, null, m);
    }
    m.cb.labelBinding(done);
    return produced;
  }

  /**
   * W15-2: emit an unboxed-word eager tree into a fresh local, mirroring the
   * generic primop path exactly (same emitter, same slot resolution, same
   * method-limit accounting), so the bytecode matches what the lazy thunk
   * body would execute on first entry.
   */
  private Local emitEagerWord(Expr e, Method m) throws Failure {
    if (e instanceof App app && app.args().isEmpty()) {
      Local src = m.local(app.fun());
      if (src.ref()) {
        throw new Failure("optimistic word use names a reference");
      }
      Local temp = m.alloc(false);
      load(new Val(src, null), m.cb);
      store(temp, m.cb);
      return temp;
    }
    if (e instanceof LitE lit) {
      Val v = literal(lit.lit());
      if (v.local() != null || v.word() == null) {
        throw new Failure("optimistic literal has no word value");
      }
      Local temp = m.alloc(false);
      m.cb.ldc(v.word());
      m.cb.lstore(temp.slot());
      return temp;
    }
    if (e instanceof OpE op) {
      Primops.Spec spec = Primops.specOrNull(op.op().name());
      if (spec == null) {
        throw new Failure("optimistic primop " + op.op().name() + " has no spec");
      }
      if (op.args().size() != spec.arity()) {
        throw new Failure("optimistic primop " + op.op().name() + " arity mismatch");
      }
      if (handlers().get(op.op().name()) != null) {
        throw new Failure("optimistic primop " + op.op().name() + " needs its handler");
      }
      if (Primops.isControlEffect(op.op().name())) {
        throw new Failure("optimistic primop " + op.op().name() + " is a control effect");
      }
      for (Rep rep : spec.argReps()) {
        if (rep.isVoid()) {
          throw new Failure("optimistic primop " + op.op().name() + " has a void lane");
        }
      }
      int words = 0;
      for (int i = 0; i < spec.resultReps().size(); i++) {
        if (!spec.resultReps().get(i).isVoid()) {
          if (spec.resultIsRef(i)) {
            throw new Failure("optimistic primop " + op.op().name() + " has a reference result");
          }
          words++;
        }
      }
      if (words != 1) {
        throw new Failure("optimistic primop " + op.op().name() + " has no single word result");
      }
      if (OptimisticEval.isGuardedDivPrimop(op.op().name())) {
        // W20-3 revalidation: the bind-level divisor guard dominates this
        // emission, so the divisor must be a provably non-zero literal or a
        // word local the guard loaded. Anything else means the classifier
        // admitted a shape the emitter cannot guard: fail the compile,
        // never miscompile (a literal-zero divisor must stay lazy so
        // divZeroError bottom is preserved).
        if (op.args().size() != 2) {
          throw new Failure(
              "optimistic guarded division " + op.op().name() + " arity mismatch");
        }
        Arg div = op.args().get(1);
        if (div instanceof LitArg la) {
          if (!OptimisticEval.isNonZeroDivisorLit(la.lit())) {
            throw new Failure(
                "optimistic guarded division " + op.op().name() + " has a zero divisor");
          }
        } else if (div instanceof VarArg va) {
          if (!va.id().isLocal()) {
            throw new Failure(
                "optimistic guarded division " + op.op().name() + " divisor is not local");
          }
          if (m.local(va.id()).ref()) {
            throw new Failure(
                "optimistic guarded division " + op.op().name() + " divisor is not a word");
          }
        } else {
          throw new Failure(
              "optimistic guarded division " + op.op().name() + " has no emittable divisor");
        }
      }
      int[] argSlots = new int[spec.argSlots()];
      int ai = 0;
      for (int i = 0; i < op.args().size(); i++) {
        if (spec.argReps().get(i).isVoid()) {
          continue;
        }
        Val v = argVal(op.args().get(i), m);
        if (v.ref() != spec.argIsRef(i)) {
          throw new Failure("optimistic primop " + op.op().name() + " argument " + i + " bank mismatch");
        }
        if (v.local() != null) {
          argSlots[ai++] = v.local().slot();
        } else if (v.word() != null) {
          Local t = m.alloc(false);
          m.cb.ldc(v.word());
          m.cb.lstore(t.slot());
          argSlots[ai++] = t.slot();
        } else {
          throw new Failure("optimistic primop " + op.op().name() + " argument " + i + " has no value");
        }
      }
      ClassLimits.requireMethodCode(owner == null ? op.op().name() : owner.pretty(),
          32 + argSlots.length * 8 + 8);
      Local result = m.alloc(false);
      spec.emitter().emit(m.cb, argSlots, new int[] {result.slot()});
      return result;
    }
    throw new Failure("optimistic evaluation reached a non-word shape: " + e);
  }

  /**
   * W15-2/W20-3: allocate one lazy thunk (flat factory or general shape) and
   * store it in the plan slot. Returns whether the environment is filled at
   * this point (flat shapes always are; general shapes still need
   * {@link #fillLocalThunkEnvs}). Shared by the plain lazy path and the
   * W20-3 guarded-division zero fallback.
   */
  private boolean emitLazyThunkAlloc(CodeBuilder cb, ThunkPlan p, BlockSpec spec,
      List<Ident> words, List<Ident> refs, Map<String, Local> envLocals, Method m,
      boolean flat) {
    if (flat) {
      emitFlatThunkAlloc(cb, new ThunkPlan(p.bind(), spec, p.slot(), p.free(), false), words,
          refs, envLocals);
      // P1: flat factories still build a Thunk object: never WHNF.
      if (p.slot() != null) {
        m.knownWhnf.remove(p.slot());
      }
      return true;
    }
    cb.new_(CD_THUNK);
    cb.dup();
    infoLoad(spec.label).accept(cb);
    cb.invokespecial(CD_THUNK, "<init>", MT_THUNK_INFO);
    cb.astore(p.slot().slot());
    // P1: Thunk slots never hold WHNF (not even after evaluation: the
    // slot still names the Thunk object; the entered path must ENTER).
    // Remove defensively so a later knot-tie of a different binding
    // reusing this Local object cannot inherit WHNF status.
    if (p.slot() != null) {
      m.knownWhnf.remove(p.slot());
    }
    // `new Thunk(info)` already initializes the empty environment, so a
    // capture-free plan needs no fill even in a recursive group.
    return words.isEmpty() && refs.isEmpty();
  }

  /**
   * W20-3: non-literal divisors of guarded-division primops in an eager
   * tree. The classifier admitted each one as an outer available word local;
   * the caller emits one combined {@code divisor != 0} branch over them
   * before the eager tree. Empty when the tree needs no runtime guard
   * (non-zero literals only).
   */
  private static List<Arg> guardedDivisors(Expr tree) {
    List<Arg> out = new ArrayList<>();
    collectGuardedDivisors(tree, out);
    return out;
  }

  /** Walk an eager tree collecting guarded-division divisors (see above). */
  private static void collectGuardedDivisors(Expr e, List<Arg> out) {
    if (e instanceof OpE op) {
      // OpE arguments are Args, never nested Exprs: nothing below.
      if (OptimisticEval.isGuardedDivPrimop(op.op().name()) && op.args().size() == 2
          && !(op.args().get(1) instanceof LitArg)) {
        out.add(op.args().get(1));
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectGuardedDivisors(c.scrut(), out);
      for (Alt alt : c.alts()) {
        collectGuardedDivisors(alt.rhs(), out);
      }
      return;
    }
    // ConE, App, LitE and TickE carry no nested Exprs.
  }

  /**
   * Wave 22A (ISO-03), Wave 22C-widened (ISO-03a): allocate a non-updating
   * {@code SingleEntry} with the environment filled at construction. The
   * entry block still carries the faithful body: {@code SingleEntry.enter}
   * jumps straight to it with no update frame, no claim CAS, and no
   * completion indirection. Word-capturing and wider-than-2-ref shapes
   * route through the general {@code Thunk.singleEntry(words, refs)}
   * factory with inline array builds (mirroring the general lazy-thunk
   * fill); the 0/1/2-ref wordless shapes keep their thin factories.
   */
  private void emitSingleEntryAlloc(CodeBuilder cb, ThunkPlan p, List<Ident> words,
      List<Ident> refs, Map<String, Local> envLocals) {
    infoLoad(p.spec().label).accept(cb);
    if (words.isEmpty() && refs.isEmpty()) {
      cb.invokestatic(CD_THUNK, "singleEntryOf0", MT_THUNK_SINGLEENTRY_OF0);
    } else if (words.isEmpty() && refs.size() == 1) {
      cb.aload(envLocals.get(refs.get(0).key()).slot());
      cb.invokestatic(CD_THUNK, "singleEntryOfRef1", MT_THUNK_SINGLEENTRY_OF_REF1);
    } else if (words.isEmpty() && refs.size() == 2) {
      cb.aload(envLocals.get(refs.get(0).key()).slot());
      cb.aload(envLocals.get(refs.get(1).key()).slot());
      cb.invokestatic(CD_THUNK, "singleEntryOfRef2", MT_THUNK_SINGLEENTRY_OF_REF2);
    } else {
      if (words.isEmpty()) {
        loadEmptyWords(cb);
      } else {
        cb.ldc(words.size());
        cb.newarray(java.lang.classfile.TypeKind.LONG);
        for (int i = 0; i < words.size(); i++) {
          cb.dup();
          cb.ldc(i);
          cb.lload(envLocals.get(words.get(i).key()).slot());
          cb.lastore();
        }
      }
      if (refs.isEmpty()) {
        loadEmptyRefs(cb);
      } else {
        cb.ldc(refs.size());
        cb.anewarray(CD_Object);
        for (int i = 0; i < refs.size(); i++) {
          cb.dup();
          cb.ldc(i);
          cb.aload(envLocals.get(refs.get(i).key()).slot());
          cb.aastore();
        }
      }
      cb.invokestatic(CD_THUNK, "singleEntry", MT_THUNK_SINGLEENTRY);
    }
    cb.astore(p.slot().slot());
  }

  /** Allocate a small-shape non-recursive thunk through a flat factory. */
  private void emitFlatThunkAlloc(CodeBuilder cb, ThunkPlan p, List<Ident> words,
      List<Ident> refs, Map<String, Local> envLocals) {
    infoLoad(p.spec().label).accept(cb);
    if (words.isEmpty() && refs.isEmpty()) {
      cb.invokestatic(CD_THUNK, "of0", MT_THUNK_OF0);
    } else if (words.isEmpty() && refs.size() == 1) {
      cb.aload(envLocals.get(refs.get(0).key()).slot());
      cb.invokestatic(CD_THUNK, "ofRef1", MT_THUNK_OF_REF1);
    } else if (words.isEmpty() && refs.size() == 2) {
      cb.aload(envLocals.get(refs.get(0).key()).slot());
      cb.aload(envLocals.get(refs.get(1).key()).slot());
      cb.invokestatic(CD_THUNK, "ofRef2", MT_THUNK_OF_REF2);
    } else if (words.size() == 1 && refs.isEmpty()) {
      cb.lload(envLocals.get(words.get(0).key()).slot());
      cb.invokestatic(CD_THUNK, "ofWord1", MT_THUNK_OF_WORD1);
    } else {
      cb.lload(envLocals.get(words.get(0).key()).slot());
      cb.aload(envLocals.get(refs.get(0).key()).slot());
      cb.invokestatic(CD_THUNK, "ofWord1Ref1", MT_THUNK_OF_WORD1_REF1);
    }
    cb.astore(p.slot().slot());
  }

  private void fillLocalThunkEnvs(List<ThunkPlan> plans, Method m) throws Failure {
    for (ThunkPlan p : plans) {
      if (p.envFilled()) {
        continue;
      }
      Map<String, Local> envLocals = new HashMap<>(m.locals);
      List<Ident> words = new ArrayList<>();
      List<Ident> refs = new ArrayList<>();
      for (Ident v : p.free()) {
        (envLocals.get(v.key()).ref() ? refs : words).add(v);
      }
      fillOneThunkEnv(m.cb, p.slot(), words, refs, envLocals);
    }
  }

  /**
   * W20-3: emit the environment fill for one general-shape lazy thunk into
   * {@code cb}: {@code slot.setEnv(words, refs)}. The slot must hold the
   * freshly allocated {@link Thunk} at this point — never a speculatively
   * evaluated value — so the guarded-division fallback calls this inside
   * its zero branch (where the slot is provably the new thunk) instead of
   * letting the post-join fill run over a maybe-{@code Con} slot.
   */
  private void fillOneThunkEnv(CodeBuilder cb, Local slot, List<Ident> words,
      List<Ident> refs, Map<String, Local> envLocals) {
      if (isSmallFlatShape(words.size(), refs.size())) {
        cb.aload(slot.slot());
        if (words.isEmpty() && refs.size() == 1) {
          cb.aload(envLocals.get(refs.get(0).key()).slot());
          cb.invokevirtual(CD_THUNK, "setEnvRef1", MT_THUNK_SET_REF1);
          return;
        }
        if (words.isEmpty() && refs.size() == 2) {
          cb.aload(envLocals.get(refs.get(0).key()).slot());
          cb.aload(envLocals.get(refs.get(1).key()).slot());
          cb.invokevirtual(CD_THUNK, "setEnvRef2", MT_THUNK_SET_REF2);
          return;
        }
        if (words.size() == 1 && refs.isEmpty()) {
          cb.lload(envLocals.get(words.get(0).key()).slot());
          cb.invokevirtual(CD_THUNK, "setEnvWord1", MT_THUNK_SET_WORD1);
          return;
        }
        if (words.size() == 1 && refs.size() == 1) {
          cb.lload(envLocals.get(words.get(0).key()).slot());
          cb.aload(envLocals.get(refs.get(0).key()).slot());
          cb.invokevirtual(CD_THUNK, "setEnvWord1Ref1", MT_THUNK_SET_WORD1_REF1);
          return;
        }
        // (0, 0) plans are envFilled at allocation; the constructor state is
        // already correct if one ever arrives here.
        return;
      }
      cb.aload(slot.slot());
      // WT-2 Slice 3: capture-free thunks share the module empty arrays;
      // setEnv substitutes its own EMPTY for zero-length lanes, so the
      // shared arrays are never retained.
      if (words.isEmpty()) {
        loadEmptyWords(cb);
      } else {
        cb.ldc(words.size());
        cb.newarray(java.lang.classfile.TypeKind.LONG);
        for (int i = 0; i < words.size(); i++) {
          cb.dup();
          cb.ldc(i);
          cb.lload(envLocals.get(words.get(i).key()).slot());
          cb.lastore();
        }
      }
      if (refs.isEmpty()) {
        loadEmptyRefs(cb);
      } else {
        cb.ldc(refs.size());
        cb.anewarray(CD_Object);
        for (int i = 0; i < refs.size(); i++) {
          cb.dup();
          cb.ldc(i);
          cb.aload(envLocals.get(refs.get(i).key()).slot());
          cb.aastore();
        }
      }
      cb.invokevirtual(CD_THUNK, "setEnv", MT_THUNK_ENV);
  }

  /**
   * Let-bound re-entrant closures used as values: a FUNCTION entry block whose
   * parameters are free variables then formals, plus a {@link ghcjvm.rts.Pap}
   * capturing the free variables with {@code arityLeft} equal to the formal
   * count. Allocation (CG-1) is separated from {@link #fillLocalFunValueEnvs}
   * so mixed recursive groups can construct every Thunk first (R-1).
   */
  private record FunPlan(Bind bind, BlockSpec spec, Local slot, List<Ident> free) {}

  private List<FunPlan> allocateLocalFunValues(LetE let, Method m) throws Failure {
    List<Bind> funs = new ArrayList<>();
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof Closure cl
          && !m.known.contains(b.binder().id())
          && Admission.isFunValueShape(cl)) {
        funs.add(b);
      }
    }
    if (funs.isEmpty()) {
      return List.of();
    }
    List<FunPlan> plans = new ArrayList<>();
    // Rec groups may already hold slots from preRegisterRecClosures (R-1).
    for (Bind b : funs) {
      BlockSpec spec = newBlock(Abi.FUNCTION, b.binder().id().pretty());
      Local slot = m.locals.get(b.binder().id().key());
      if (slot == null && !m.zeroWidth.contains(b.binder().id().key())) {
        slot = m.bind(b.binder());
      }
      plans.add(new FunPlan(b, spec, slot, List.of()));
    }
    List<FunPlan> withFree = new ArrayList<>();
    for (FunPlan p : plans) {
      Closure cl = (Closure) p.bind().rhs();
      TreeSet<Ident> free = new TreeSet<>((a, c) -> a.key().compareTo(c.key()));
      for (Ident v : cl.free()) {
        if (m.zeroWidth.contains(v.key())) {
          continue;
        }
        if (!m.locals.containsKey(v.key())) {
          throw new Failure(
              "free variable " + v + " of function value " + p.bind().binder().id() + " is not in scope");
        }
        free.add(v);
      }
      withFree.add(new FunPlan(p.bind(), p.spec(), p.slot(), List.copyOf(free)));
    }
    plans = withFree;
    // Phase 1 (CG-1): allocate shared env arrays and construct every Pap over
    // those final array references before any free-ref aload of a sibling.
    for (FunPlan p : plans) {
      int nw = 0;
      int nr = 0;
      for (Ident v : p.free()) {
        if (m.locals.get(v.key()).ref()) {
          nr++;
        } else {
          nw++;
        }
      }
      int arityLeft = ((Closure) p.bind().rhs()).args().size();
      CodeBuilder cb = m.cb;
      // Wave 10-4: the PAP descriptor is hoisted to the module instance
      // (initialized once in <init>), not looked up per allocation.
      loadPapDescriptor(cb, papDescriptorIndex(p.bind().binder().id().pretty() + "/pap"));
      infoLoad(p.spec().label).accept(cb);
      // WT-2 Slice 3: capture-free lanes share the module empty arrays.
      // unsafeSharingEnv retains the references, which is safe: the fill
      // loops below store no elements into an empty lane.
      if (nw == 0) {
        loadEmptyWords(cb);
      } else {
        cb.ldc(nw);
        cb.newarray(java.lang.classfile.TypeKind.LONG);
      }
      if (nr == 0) {
        loadEmptyRefs(cb);
      } else {
        cb.ldc(nr);
        cb.anewarray(CD_Object);
      }
      if (nw + nr == 0) {
        loadEmptyReps(cb);
      } else {
        // Wave 10-4: the argReps template is hoisted to the module
        // instance, pre-populated in <init>. unsafeSharingEnv retains the
        // reference without cloning, which is safe: generated code never
        // mutates argReps after the seal fence (only words/refs are
        // filled below), and Pap itself never mutates it either.
        List<Byte> repTemplate = new ArrayList<>(nw + nr);
        for (Ident v : p.free()) {
          repTemplate.add(m.locals.get(v.key()).ref() ? Abi.REP_REF : Abi.REP_INT);
        }
        loadPapRepTemplate(cb, papRepIndexFor(repTemplate));
      }
      cb.ldc(arityLeft);
      cb.invokestatic(CD_PAP, "unsafeSharingEnv", MT_PAP_UNSAFE_SHARING_ENV);
      cb.astore(p.slot().slot());
      // W8-3 Cause A: a Pap is a WHNF function value, never a Thunk.
      // A null slot is zero-width (no lane to scrutinize); skip it.
      if (p.slot() != null) {
        m.knownWhnf.add(p.slot());
      }
    }
    LocalFunctions known = m.known;
    Map<String, LocalFn> fnsForBody = new HashMap<>(m.fns);
    for (FunPlan p : plans) {
      Closure cl = (Closure) p.bind().rhs();
      BlockSpec spec = p.spec();
      List<Binder> formals = cl.args();
      List<Rep> paramReps = new ArrayList<>();
      Map<String, Local> envLocals = new HashMap<>(m.locals);
      Map<String, Rep> envReps = new HashMap<>(m.repEnv);
      for (Ident v : p.free()) {
        Local loc = envLocals.get(v.key());
        paramReps.add(loc.ref() ? Rep.LIFTED : Rep.INT);
      }
      for (Binder a : formals) {
        paramReps.addAll(a.reps());
      }
      int[] lanes = laneCountsOfReps(paramReps);
      capacity(lanes, "function value " + p.bind().binder().id());
      spec.wordArgs = lanes[0];
      spec.refArgs = lanes[1];
      spec.formalArity = formals.size();
      List<Ident> freeList = p.free();
      // P1: snapshot WHNF eagerly at Pap emission. This runs after every
      // sibling Pap is allocated (all Pap slots already WHNF) but before the
      // recursive Con knot-tying publish, so sibling Paps propagate while a
      // sibling Con holder (still a Thunk) correctly does not. Never read
      // m.knownWhnf lazily inside the deferred body.
      Set<Local> papWhnf = Set.copyOf(m.knownWhnf);
      spec.body = cb -> guarded(() -> {
        Method fm = new Method(cb, Map.of(), fnsForBody, known);
        Counter c = new Counter();
        List<Local> captured = new ArrayList<>();
        for (Ident v : freeList) {
          Local outer = envLocals.get(v.key());
          Local l = fm.alloc(outer.ref());
          fm.locals.put(v.key(), l);
          fm.repEnv.put(v.key(), envReps.get(v.key()));
          loadParam(cb, l, c);
          captured.add(l);
        }
        // W8-3: captured free variables carry the same values; keep WHNF status.
        // P1: snapshot papWhnf taken at Pap emission (pre-knot).
        propagateWhnf(papWhnf, fm, envLocals, freeList);
        List<Local> params = new ArrayList<>();
        for (Binder a : formals) {
          Local l = fm.bind(a);
          params.add(l);
          if (l != null) {
            loadParam(cb, l, c);
          }
        }
        // Intra-method self-tail-call loop (LocalFunValue): a saturated tail
        // call to this very binding shuffles the formals and GOTOs the header
        // below instead of bouncing through Apply (see selfTailCallFunValue).
        // The captured lexical environment stays in its locals across
        // iterations and rides the registers across fuel-exhaustion yields,
        // preserving INV-STACK-001..005.
        fm.loopHead = cb.newLabel();
        fm.loopFunction = p.bind().binder().id();
        fm.callerKey = p.bind().binder().id().key();
        fm.loopParams = params;
        fm.loopExtra = captured;
        fm.loopLabel = spec.label;
        fm.loopArity = formals.size();
        fm.loopIsFunValue = true;
        cb.labelBinding(fm.loopHead);
        expr(cl.body(), new Tail(), fm);
      });
    }
    return plans;
  }

  private void fillLocalFunValueEnvs(List<FunPlan> plans, Method m) throws Failure {
    if (plans.isEmpty()) {
      return;
    }
    for (FunPlan p : plans) {
      Map<String, Local> envLocals = new HashMap<>(m.locals);
      List<Ident> freeList = p.free();
      // Phase 2: fill shared env array elements (siblings already in slots).
      CodeBuilder cb = m.cb;
      List<Ident> words = new ArrayList<>();
      List<Ident> refs = new ArrayList<>();
      for (Ident v : freeList) {
        if (envLocals.get(v.key()).ref()) {
          refs.add(v);
        } else {
          words.add(v);
        }
      }
      // WT-2 Slice 2: cache the env array references in JVM locals once per
      // Pap instead of reloading the Pap fields per element. Safe: the
      // arrays are freshly built in phase 1, the Pap is not shared yet,
      // and no call occurs between the cached loads and their uses, so no
      // reassignment of the final fields is observable here. Capture-free
      // Paps skip the prologue (no fill runs, so no cache is read).
      // WT-2 polish: each lane is cached only when it has an element to
      // fill, so a words-only env emits no refs cache and vice versa.
      // Wave 10-4: the argReps lane is NOT filled here. Phase 1 loaded the
      // hoisted pre-populated template, so no bastore runs per allocation.
      Local wordsArr = null;
      Local refsArr = null;
      if (!words.isEmpty()) {
        wordsArr = m.alloc(true);
        cb.aload(p.slot().slot());
        cb.checkcast(CD_PAP_N);
        cb.getfield(CD_PAP_N, "words", CD_long.arrayType());
        cb.astore(wordsArr.slot());
      }
      if (!refs.isEmpty()) {
        refsArr = m.alloc(true);
        cb.aload(p.slot().slot());
        cb.checkcast(CD_PAP_N);
        cb.getfield(CD_PAP_N, "refs", CD_OBJECT_ARR);
        cb.astore(refsArr.slot());
      }
      for (int i = 0; i < words.size(); i++) {
        cb.aload(wordsArr.slot());
        cb.ldc(i);
        cb.lload(envLocals.get(words.get(i).key()).slot());
        cb.lastore();
      }
      for (int i = 0; i < refs.size(); i++) {
        cb.aload(refsArr.slot());
        cb.ldc(i);
        cb.aload(envLocals.get(refs.get(i).key()).slot());
        cb.aastore();
      }
    }
    // I2-2: JLS 17.5 does not freeze post-ctor element stores; one release
    // fence after the last store of the group (ADR 0013 amendment proposal).
    m.cb.invokestatic(CD_PAP, "seal", MT_PAP_SEAL);
  }

  /** The lifted free variables of {@code fn} that occupy a slot; a zero-width one carries nothing. */
  private static List<Ident> liftedLocals(Ident fn, Method m) throws Failure {
    List<Ident> out = new ArrayList<>();
    for (Ident v : m.known.lifted(fn)) {
      if (m.locals.containsKey(v.key())) {
        out.add(v);
      } else if (!m.zeroWidth.contains(v.key())) {
        throw new Failure("lifted free variable " + v + " of " + fn + " is not in scope");
      }
    }
    return List.copyOf(out);
  }

  /** A call of a local known function: ADR 0012 section 3, lifted free variables after the arguments. */
  private void localCall(Ident f, LocalFn fn, List<Arg> args, Cont k, Method m) throws Failure {
    if (k instanceof Tail && m.loopFunction != null && m.loopFunction.key().equals(f.key())
        && m.loopParamKeys != null && !m.addrLanes.isEmpty()) {
      // W20-5: self-tail backedge in a lane-carrying method. Lane
      // positions move (owner, offset) pairs instead of boxed Addrs, so
      // pointer-walking loops allocate zero transients per iteration.
      selfTailCallLane(f, fn, args, m);
      return;
    }
    List<Val> vals = new ArrayList<>();
    for (int i = 0; i < args.size(); i++) {
      if (!isVoidFormal(fn.args().get(i))) {
        vals.add(argVal(args.get(i), m));
      }
    }
    if (k instanceof Tail && m.loopFunction != null && m.loopFunction.key().equals(f.key())) {
      selfTailCall(vals, m);
      return;
    }
    for (Ident v : fn.lifted()) {
      vals.add(new Val(m.local(v), null));
    }
    if (k instanceof Tail) {
      writeArgs(vals, m);
      setNext(infoLoad(fn.label()), m);
      if (fn.rec()) {
        continueOrYield(m);
      } else {
        m.cb.ldc(Abi.CONTINUE);
        m.cb.ireturn();
      }
      return;
    }
    call(vals, infoLoad(fn.label()), k, m);
  }

  private void app(App app, Cont k, Method m) throws Failure {
    Ident f = app.fun();
    List<Arg> args = app.args();
    if (f.isLocal()) {
      LocalFn fn = m.fns.get(f.key());
      if (fn != null) {
        if (args.size() < fn.args().size()) {
          throw new Failure("under-saturated call of local function " + f + " reached code generation");
        }
        if (args.size() > fn.args().size()) {
          oversatLocalCall(f, fn, args, k, m);
          return;
        }
        localCall(f, fn, args, k, m);
        return;
      }
      InlineJoin ij = m.inlineJoins.get(f.key());
      if (ij != null) {
        // Wave 9-3: a jump to an inline region join stays in this method:
        // evaluate the arguments, parallel-move them into the region's
        // parameter slots, and goto the region label. Joins only appear in
        // tail position, so any other continuation refuses fail-closed.
        if (!(k instanceof Tail)) {
          throw new Failure("jump to inline join " + f + " in non-tail continuation");
        }
        List<Binder> formals = ij.args();
        if (args.size() != formals.size()) {
          throw new Failure("jump to inline join " + f + " has " + args.size()
              + " arguments, needs " + formals.size());
        }
        List<Val> ivals = new ArrayList<>();
        for (int i = 0; i < args.size(); i++) {
          if (isVoidFormal(formals.get(i))) {
            continue;
          }
          ivals.add(argVal(args.get(i), m));
        }
        inlineJoinJump(ij, ivals, m);
        return;
      }
      Join j = m.joins.get(f.key());
      if (j != null) {
        List<Val> vals = new ArrayList<>();
        List<Rep> reps = new ArrayList<>();
        for (int i = 0; i < args.size(); i++) {
          if (isVoidFormal(j.args().get(i))) {
            continue;
          }
          vals.add(argVal(args.get(i), m));
          reps.add(j.args().get(i).reps().get(0));
        }
        if (j.state() >= 0 && j.label() == m.multiJoinLabel && m.multiJoinHead != null) {
          // W12-4: in-machine transition. The new state plus arguments move
          // into the shared slots and control gotos the dispatch head: no
          // register spill, no dispatcher visit on the fast path.
          multiJoinJump(j.state(), j.label(), vals, j.free(), m);
          return;
        }
        if (j.state() >= 0) {
          // W12-4: outside jump into a state machine. The state word rides
          // first, then arguments, then free variables — the machine entry
          // register image — followed by the ordinary cross-block
          // transfer, so registers plus f.next are fully written before
          // the bounce (INV-STACK-003 holds as in the outlined shape).
          List<Val> svals = new ArrayList<>(vals.size() + 1);
          svals.add(new Val(null, (long) j.state()));
          svals.addAll(vals);
          if (j.rec()) {
            backedge(j.label(), svals, j.free(), m);
          } else {
            transfer(j.label(), svals, j.free(), m, Abi.CONTINUE);
          }
          return;
        }
        if (j.rec()) {
          // W3-2: j was resolved by f.key(), so comparing f.key() with the
          // enclosing join body's key is the intra-method test. Inside the
          // join's own block method the recursive tail jump shuffles into
          // the loop parameters and gotos the head; from anywhere else it
          // keeps the cross-block backedge.
          if (f.key().equals(m.loopJoinKey) && m.loopHead != null) {
            selfTailCallJoin(j.label(), vals, j.free(), m);
          } else {
            backedge(j.label(), vals, j.free(), m);
          }
        } else {
          transfer(j.label(), vals, j.free(), m, Abi.CONTINUE);
        }
        return;
      }
      if (!args.isEmpty()) {
        if (k instanceof Tail
            && m.loopIsFunValue
            && m.loopFunction != null
            && m.loopFunction.key().equals(f.key())
            && m.loopArity == args.size()) {
          // Saturated self tail call of a local LetRec function value (Pap):
          // shuffle the formals and GOTO the loop header instead of bouncing
          // through Apply. Void formals occupy no lane (loopParams holds null
          // there) and consume their actual positionally, exactly like the
          // known-function paths. Anything else (undersaturated, oversaturated,
          // non-tail, or a call of a different binding) keeps genericApply.
          List<Val> selfVals = new ArrayList<>();
          for (int i = 0; i < args.size(); i++) {
            if (m.loopParams.get(i) == null) {
              continue;
            }
            selfVals.add(argVal(args.get(i), m));
          }
          selfTailCallFunValue(selfVals, m);
          return;
        }
        genericApply(new Val(m.local(f), null), args, k, m);
        return;
      }
      if (m.zeroWidth.contains(f.key())) {
        deliver(List.of(), k, m);
        return;
      }
      if (k instanceof Tail && m.local(f).ref()) {
        // TL-9: StgApp x [] in tail position enters x. A raw RETURN would
        // publish an unevaluated thunk as this closure's UPDATE payload, and
        // the next ENTER would hand it to a context expecting WHNF
        // (ClassCastException at the case checkcast). A value that is not a
        // thunk (Con, Pap, Addr#, ...) is already WHNF and returns raw.
        Local l = m.local(f);
        // W17-1: provably-WHNF binders (frontend tag_sig plus intra-module
        // Con/case propagation, see ImportDirectLowering) skip the Thunk
        // probe: they take the RETURN path directly with identical results.
        // W17-HF3: the per-closure slot-identity knownWhnf set also elides the
        // probe for an intra-closure evaluated binder whose key is reused in
        // a sibling closure (module-wide WHNF is poisoned there by design).
        if ((ImportDirectLowering.isImportBootstrapDoc(doc) && m.knownWhnf.contains(l))
            || ImportDirectLowering.isProvablyWhnf(doc, f.key())) {
          writeResults(List.of(new Val(l, null)), m);
          m.cb.ldc(Abi.RETURN);
          m.cb.ireturn();
          return;
        }
        Label doEnter = m.cb.newLabel();
        m.cb.aload(l.slot());
        m.cb.dup();
        m.cb.instanceOf(CD_THUNK);
        m.cb.ifne(doEnter);
        m.cb.pop();
        writeResults(List.of(new Val(l, null)), m);
        m.cb.ldc(Abi.RETURN);
        m.cb.ireturn();
        m.cb.labelBinding(doEnter);
        m.cb.pop();
        m.cb.aload(1);
        m.cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
        m.cb.ldc(0);
        m.cb.aload(l.slot());
        m.cb.aastore();
        m.cb.ldc(Abi.ENTER);
        m.cb.ireturn();
        return;
      }
      deliver(List.of(new Val(m.local(f), null)), k, m);
      return;
    }
    Admission.Top top = admission.top(f);
    if (top == null || top.kind() != Admission.TopKind.FUNCTION) {
      if (!args.isEmpty()) {
        if (top != null && top.kind() == Admission.TopKind.THUNK) {
          // CALL-OF-THUNK (AC15): enter-then-apply. The static is the CAF's
          // Thunk; Apply.applyRef/Word enter it behind an apply frame, and
          // surplus args become APPLY frames, exactly like the local path
          // above. A single zero-width actual lowers through Apply.applyVoid
          // (HELLO-VOID-APPLY); every other void shape was refused in
          // admission, and genericApply backstops anyway (owned refusal, F4).
          if (args.size() == 1 && zeroWidthArg(args.get(0), m)) {
            thunkApplyVoid(staticVal(f, m), k, m);
            return;
          }
          // VV CAF mirror: exactly two zero-width actuals against the
          // function-valued CAF static take the shared VV shape.
          if (args.size() == 2 && zeroWidthArg(args.get(0), m) && zeroWidthArg(args.get(1), m)) {
            unknownApplyVV(staticVal(f, m), k, m);
            return;
          }
          genericApply(staticVal(f, m), args, k, m);
          return;
        }
        throw new Failure("call of " + f + " reached code generation");
      }
      if (zeroWidthGlobal(f)) {
        deliver(List.of(), k, m);
        return;
      }
      Val sv = staticVal(f, m);
      if (k instanceof Tail && sv.ref()) {
        // TL-9B: the :1099 sibling for a top-level tail var. StgApp x []
        // in tail position enters x. A raw RETURN would publish an
        // unevaluated thunk as this closure's UPDATE payload, and the next
        // ENTER would hand it to a context expecting WHNF
        // (ClassCastException at the case checkcast). A value that is not a
        // thunk (Con, Pap, Addr#, ...) is already WHNF and returns raw.
        Local l = sv.local();
        // W17-1: provably-WHNF binders (frontend tag_sig plus intra-module
        // Con/case propagation, see ImportDirectLowering) skip the Thunk
        // probe: they take the RETURN path directly with identical results.
        // W17-HF3: a TopKind.THUNK (Caf) static always passes through the
        // probe: its field holds a Caf extends Thunk until first entered.
        if ((top == null || top.kind() != Admission.TopKind.THUNK)
            && ImportDirectLowering.isProvablyWhnf(doc, f.key())) {
          writeResults(List.of(new Val(l, null)), m);
          m.cb.ldc(Abi.RETURN);
          m.cb.ireturn();
          return;
        }
        Label doEnter = m.cb.newLabel();
        m.cb.aload(l.slot());
        m.cb.dup();
        m.cb.instanceOf(CD_THUNK);
        m.cb.ifne(doEnter);
        m.cb.pop();
        writeResults(List.of(new Val(l, null)), m);
        m.cb.ldc(Abi.RETURN);
        m.cb.ireturn();
        m.cb.labelBinding(doEnter);
        m.cb.pop();
        m.cb.aload(1);
        m.cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
        m.cb.ldc(0);
        m.cb.aload(l.slot());
        m.cb.aastore();
        m.cb.ldc(Abi.ENTER);
        m.cb.ireturn();
        return;
      }
      deliver(List.of(sv), k, m);
      return;
    }
    if (args.isEmpty()) {
      deliver(List.of(functionVal(f, top, m)), k, m);
      return;
    }
    if (args.size() < top.arity()) {
      deliver(List.of(undersatPap(f, top, args, m)), k, m);
      return;
    }
    if (args.size() > top.arity()) {
      oversatCall(f, top, args, k, m);
      return;
    }
    Closure callee = (Closure) top.bind().rhs();
    List<Val> vals = new ArrayList<>();
    for (int i = 0; i < args.size(); i++) {
      if (isVoidFormal(callee.args().get(i))) {
        continue;
      }
      vals.add(argVal(args.get(i), m));
    }
    boolean own = f.module().equals(doc.module());
    if (own && !entryLabel.containsKey(f.key())) {
      // The callee is refused and has no block. This binding's refs name the
      // callee, so the linker refuses the call if it is reachable (ADR 0012
      // section 8); if it is not, the block is never run.
      m.cb.aload(1);
      m.cb.ldc("call of refused binding " + f.pretty());
      m.cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
      m.cb.ireturn();
      return;
    }
    // W11-1 cross-module arithmetic fast path (quotInt/remInt/divInt/modInt).
    if (!own && emitBaseArithCallSite(f, top, callee, vals, k, m)) {
      return;
    }
    // Wave 22B item (4): inline tiny settled ghc-internal/base Int wrappers
    // ($fNumInt $c+/$c-/$c*/$cnegate, $fIntegralInt $cquot/$crem) at exact
    // arity on REP_REF Int boxes. Gated (default on); off keeps the normal
    // imported call byte-identically.
    if (!own && inlineBaseIntWrappersEnabled()
        && emitBaseIntWrapperCallSite(f, top, callee, vals, k, m)) {
      return;
    }
    // Wave 22B item (4b): Bits/Word/Char wrappers (shiftL/shiftR/.|./.&./
    // xor/complement/popCount/byteSwap/ord) at exact scalar/boxed arity.
    if (!own && inlineBaseIntWrappersEnabled()
        && emitBaseBitsCallSite(f, top, callee, vals, k, m)) {
      return;
    }
    // W17-HF2: a self tail call keeps the direct intra-method loop even
    // inside an scc$<id> arm (each arm binds its own loopFunction/loopHead
    // below, sharing the SCC-hoisted fuel local): f_i -> f_i is a plain
    // goto to the arm's own loop label with zero state store and zero
    // tableswitch dispatch, while cross-member f_i -> f_j (i != j) still
    // routes through sccTransition. Checking the loop first is exact in
    // ordinary methods too (m.scc is null there), and local-function loops
    // can never collide (their keys live in the local namespace).
    if (k instanceof Tail && m.loopFunction != null && m.loopFunction.key().equals(f.key())) {
      selfTailCall(vals, m);
      return;
    }
    // W19-2 fused CString unpack / Latin-1 Char predicates (bulk spine and
    // foldr driver via RTS CStringOps, tables via CharPredTables; the
    // reference body stays as the miss target). Fail-closed inside.
    if (!own && CStringIntrinsic.emitCallSiteIfApplicable(this, f, top, callee, vals, k, m)) {
      return;
    }
    if (k instanceof Tail && m.scc != null) {
      int sccState = own ? m.scc.plan().indexOf(f.key()) : -1;
      if (sccState >= 0) {
        // W17-3: intra-SCC tail call: shuffle arguments into the union
        // slots and goto the dispatch head (zero Dispatcher bounce, zero
        // register traffic, zero new Java frame on the fast path).
        sccTransition(sccState, vals, m);
        return;
      }
      // Leaving the SCC through a tail call: sync the hoisted fuel local
      // first so the legacy field-based fuel path below (and the
      // dispatcher's quantum accounting) observes the consumed fuel.
      flushFuel(m);
    }
    if (k instanceof Tail) {
      // Wave 22A promotion of the proven ISO-02a winner: a known
      // $direct-capable cross-function tail call f -> g invokes the
      // callee's $direct entry directly on the Java stack while the
      // tail budget grants, returning its status immediately. A tail
      // call leaves zero live caller state behind (INV-STACK-003), so no
      // frame is pushed and no register image is materialized; when the
      // budget or fuel runs out the exact bounce below runs instead,
      // which re-arms the budget at the next dispatcher iteration and
      // bounds Java nesting to <= TAIL_BUDGET (INV-STACK-001/004/005).
      // Kill switch: -Dghcjvm.codegen.boundedDirectTail=false.
      //
      // Wave 22C (ISO-02a) refinements: self-tail calls are excluded in
      // boundedTailEligible (dedicated loop/backedge handling instead);
      // statically proven leaf callees skip the grant entirely; and the
      // slow lane shares its argument spill through the outlined
      // per-shape bounce helper.
      // A statically proven leaf callee (§leafTailCallees) makes no
      // further tail calls, so its link needs no budget, fuel, or inbox
      // check: at most one Java frame nests, and its non-tail nesting is
      // independently depth-bounded.
      boolean leafLink = own && leafTailCallees.contains(f.key());
      if (ImmediateContAndTailLowering.boundedDirectTail()
          && boundedTailEligible(f, callee, vals, own, m.callerKey)) {
        int nw = 0;
        int nr = 0;
        for (Val v : vals) {
          if (v.ref()) {
            nr++;
          } else {
            nw++;
          }
        }
        Label slowTail = null;
        if (!leafLink) {
          slowTail = m.cb.newLabel();
          m.cb.aload(1);
          m.cb.invokevirtual(CD_FIBER, "tryEnterBoundedTail",
              MethodTypeDesc.of(CD_boolean));
          m.cb.ifeq(slowTail);
        }
        if (own) {
          int lab = entryLabel.get(f.key());
          m.cb.aload(0);
          m.cb.aload(1);
          for (Val v : vals) {
            if (!v.ref()) {
              load(v, m.cb);
            }
          }
          for (Val v : vals) {
            if (v.ref()) {
              load(v, m.cb);
            }
          }
          m.cb.invokevirtual(thisClass, "b" + lab + "$direct", directMt(nw, nr));
        } else {
          importLoad(f, callee).accept(m.cb);
          m.cb.aload(1);
          for (Val v : vals) {
            if (!v.ref()) {
              load(v, m.cb);
            }
          }
          for (Val v : vals) {
            if (v.ref()) {
              load(v, m.cb);
            }
          }
          m.cb.invokevirtual(CD_INFO, invokeDirectName(nw, nr), invokeDirectMt(nw, nr));
        }
        m.cb.ireturn();
        if (!leafLink) {
          m.cb.labelBinding(slowTail);
          if (useOutliner(m) && !(own && recursiveTop.contains(f.key()))) {
            // Share the slow-path argument spill through the per-shape
            // outlined bounce helper (one helper plus a call per site
            // instead of re-emitted loads/stores). The recursive-group
            // backedge keeps its fuel-polling legacy lane below.
            String slowBounce = outliner.bounceHelper(nw, nr);
            m.cb.aload(1);
            (own ? infoLoad(entryLabel.get(f.key())) : importLoad(f, callee)).accept(m.cb);
            for (Val v : vals) {
              if (!v.ref()) {
                load(v, m.cb);
              }
            }
            for (Val v : vals) {
              if (v.ref()) {
                load(v, m.cb);
              }
            }
            m.cb.invokestatic(thisClass, slowBounce,
                HotMethodOutliner.helperMt(nw, nr, true));
            m.cb.ireturn();
          } else {
            writeArgs(vals, m);
            setNext(own ? infoLoad(entryLabel.get(f.key())) : importLoad(f, callee), m);
            if (own && recursiveTop.contains(f.key())) {
              // A tail call within a recursive group is a backedge (ADR 0012 section 5).
              continueOrYield(m);
            } else {
              m.cb.ldc(Abi.CONTINUE);
              m.cb.ireturn();
            }
          }
        }
        // Wave 22C: the eligible call is fully emitted above (every lane
        // ends in a return). Falling through would leave dead code the
        // class builder rewrites with athrow + Throwable handler, which
        // the Loader refuses. The legacy bounce below serves only the
        // ineligible fall-through.
        return;
      }
      writeArgs(vals, m);
      setNext(own ? infoLoad(entryLabel.get(f.key())) : importLoad(f, callee), m);
      if (own && recursiveTop.contains(f.key())) {
        // A tail call within a recursive group is a backedge (ADR 0012 section 5).
        continueOrYield(m);
      } else {
        m.cb.ldc(Abi.CONTINUE);
        m.cb.ireturn();
      }
      return;
    }
    // W14-3: pure-stack leaf call sites. A leaf callee pushes no frame on
    // any path, so the caller may keep its frame lazy (shadow slots): at
    // most one frame materializes per cascade and the layout stays
    // order-correct. Raw-signature leaves run as $pure invokes with zero
    // register traffic; other leaves run through $direct with an inline
    // continuation. Recursive callees keep the eager $direct path below.
    PureWorkerLowering.Verdict pv =
        pureVerdicts.getOrDefault(f.key(), PureWorkerLowering.Verdict.NONE);
    if (own && entryLabel.containsKey(f.key()) && pv.leaf()
        && directCallBudgetOk(callee, vals, k, m) && shadowDoubleFit(k, m)) {
      int lab = entryLabel.get(f.key());
      BlockSpec target = blocks.get(lab);
      List<Rep> callResults = valueReps(k);
      int anw = 0;
      int anr = 0;
      for (Val av : vals) {
        if (av.ref()) {
          anr++;
        } else {
          anw++;
        }
      }
      boolean direct =
          target.directCapable && anw == target.directWords && anr == target.directRefs;
      // The $pure path needs the callee's pre-populated raw lanes (computed
      // order-independently right after the fixpoint): a null pureParams
      // means the callee never qualified (uncalled, substituted, or no
      // raw-signature fit) even when the local verdict bits agree.
      // Multi-result callees never take this path (their workers return
      // carriers, not raw lanes); the W23 branch above owns them.
      if (pv.multi() == null && pv.pureSig() && target.pureParams != null
          && target.pureResult != null
          && callResults.size() == 1
          && !callResults.get(0).isVoid()) {
        pureLeafCall(lab, vals, k, m);
        return;
      }
      if (direct) {
        shadowLeafCall(lab, vals, k, m);
        return;
      }
    }
    // W16-5a: non-tail call to an emitted recursive scalar SCC member. The
    // caller keeps its frame lazy (shadow slots) while the callee runs as a
    // depth-bounded $pureRec invoke with zero register traffic; a bailout
    // (depth/fuel/async/multi-capability/total-step) falls back to the eager
    // path below. Intra-SCC callsites route here too (the target is
    // emitted), so nested speculation re-enters $pureRec with a fresh depth
    // budget; self-contained SCCs are never emitted and keep the eager
    // path, which keeps their modules byte-identical.
    if (pv.pureRec() && pv.multi() == null && own && entryLabel.containsKey(f.key())
        && directCallBudgetOk(callee, vals, k, m) && shadowDoubleFit(k, m)) {
      int lab = entryLabel.get(f.key());
      BlockSpec target = blocks.get(lab);
      List<Rep> callResults = valueReps(k);
      if (target.pureRecParams != null && target.pureRecResult != null
          && callResults.size() == 1
          && !callResults.get(0).isVoid()
          && callResults.get(0).isRef() == !target.pureRecWordResult
          && rawLanesMatch(vals, target.pureRecParams)) {
        pureRecCall(lab, vals, k, m);
        return;
      }
    }
    // W23: case-of-$unboxed-call. A case scrutinee that is a saturated
    // call to a multi-admitted callee with a matching multi continuation
    // runs the dedicated sibling worker ($unboxed for leaves, carrier
    // $pureRec for recursive members) with zero f.w[]/f.r[] traffic; a
    // null bounce falls back to the eager path below. Unknown and
    // indirect callers keep the standard $direct wrapper entrypoints, so
    // the universal return ABI is untouched.
    if (k instanceof Scrut s && isMultiScrutiny(s.caseE()) && own
        && entryLabel.containsKey(f.key())
        && directCallBudgetOk(callee, vals, k, m) && shadowDoubleFit(k, m)
        && !noUnboxedSpeculation()) {
      int lab = entryLabel.get(f.key());
      BlockSpec target = blocks.get(lab);
      List<Rep> callResults = valueReps(k);
      // W23: the sibling worker owns the gate (a pure $unboxed leaf or a
      // $direct-backed wrapper): $direct-backed members carry no pure
      // verdict, so the target fields decide, matched against the declared
      // carrier lanes rather than the verdict's multi lanes.
      if (target.pureUnboxedParams != null && target.pureUnboxedLanes != null
          && callShapeMatches(callResults, target.pureUnboxedLanes)
          && rawLanesMatch(vals, target.pureUnboxedParams)) {
        unboxedLeafCall(lab, vals, k, m);
        return;
      }
      if (pv.pureRec() && pv.multi() != null && target.pureRecParams != null
          && target.pureRecMultiLanes != null
          && callShapeMatches(callResults, pv.multi())
          && rawLanesMatch(vals, target.pureRecParams)) {
        unboxedRecCall(lab, vals, k, m);
        return;
      }
    }
    if (own && entryLabel.containsKey(f.key()) && directCallBudgetOk(callee, vals, k, m)) {
      // W4-1: exact-saturation same-module FUNCTION call in non-tail position.
      // The return frame, argument registers and f.next are materialized
      // exactly as on the bounce path; the direct invokevirtual below only
      // runs when Fiber grants bounded depth, fuel, and inbox clearance.
      // Wide frames/argument lists keep the bounce path (P1 frame budget).
      directCall(entryLabel.get(f.key()), vals, k, m);
      return;
    }
    // W23: cross-module case-of-call to a multi-result callee. Routes
    // ahead of the scalar $direct import below: a compatible $unboxed
    // sibling skips the register round-trip, anything else falls back to
    // the eager trampoline at link time, still correct.
    if (!own && k instanceof Scrut s2 && isMultiScrutiny(s2.caseE())
        && directCallBudgetOk(callee, vals, k, m) && importUnboxedShapeOk(callee, vals)
        && !noUnboxedSpeculation()) {
      unboxedImportCall(f, callee, vals, k, m);
      return;
    }
    if (!own && directCallBudgetOk(callee, vals, k, m) && importDirectShapeOk(vals)) {
      // W12-4: exact-saturation cross-module FUNCTION call in non-tail
      // position. Same frame/budget discipline as the same-module path;
      // the scalar invokeDirect* trampoline runs the callee's own
      // $direct entry with zero register traffic, falling back to super
      // (register materialization plus run) when the callee has no scalar
      // entry of that shape. Tail calls keep the bounce path (safe point).
      directImportCall(f, callee, vals, k, m);
      return;
    }
    call(vals, own ? infoLoad(entryLabel.get(f.key())) : importLoad(f, callee), k, m);
  }

  /** A top-level function used as a value: {@code Pap.ofFunction(info)}. */
  private Val functionVal(Ident id, Admission.Top top, Method m) throws Failure {
    Closure callee = (Closure) top.bind().rhs();
    boolean own = id.module().equals(doc.module());
    if (own && !entryLabel.containsKey(id.key())) {
      // The function is refused and has no block; the call paths emit a fault
      // block for this, but a value use cannot fall through, so the user is
      // refused with the reason instead of crashing on a missing label.
      throw owned(new Failure("use of refused binding " + id + " as a value"));
    }
    Local l = m.alloc(true);
    if (own) {
      infoLoad(entryLabel.get(id.key())).accept(m.cb);
    } else {
      importLoad(id, callee).accept(m.cb);
    }
    m.cb.invokestatic(CD_PAP, "ofFunction", MT_PAP_OF_FUNCTION);
    m.cb.astore(l.slot());
    return new Val(l, null);
  }

  /** Under-saturated known call: capture the given arguments into a PAP. */
  private Val undersatPap(Ident id, Admission.Top top, List<Arg> args, Method m) throws Failure {
    Closure callee = (Closure) top.bind().rhs();
    boolean own = id.module().equals(doc.module());
    if (own && !entryLabel.containsKey(id.key())) {
      throw owned(new Failure("use of refused binding " + id + " as a value"));
    }
    // D-082 / OPT-04: evaluate non-void actuals left-to-right first (argVal
    // may emit code), then build the PAP in one allocation. Void formals
    // (ADR 0018 §1) consume arity with no payload, like Pap.applyVoid.
    List<Val> vals = new ArrayList<>();
    for (int i = 0; i < args.size(); i++) {
      if (isVoidFormal(callee.args().get(i))) {
        continue;
      }
      vals.add(argVal(args.get(i), m));
    }
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    int arityLeft = callee.args().size() - args.size();
    CodeBuilder cb = m.cb;
    // W11-1: small captures (nw <= 2 && nr <= 2) build through the flat
    // Pap.of* overloads directly: no array allocation, no seal. Larger
    // captures and recursive letrec groups keep unsafeSharingEnv + fill +
    // seal below.
    if (nw <= 2 && nr <= 2) {
      return undersatPapFlat(id, own, callee, vals, arityLeft, m);
    }
    // Wave 10-4: the PAP descriptor is hoisted to the module instance
    // (initialized once in <init>), not looked up per allocation.
    loadPapDescriptor(cb, papDescriptorIndex(id.pretty() + "/pap"));
    if (own) {
      infoLoad(entryLabel.get(id.key())).accept(cb);
    } else {
      importLoad(id, callee).accept(cb);
    }
    // WT-2 Slice 3: uncaptured lanes share the module empty arrays (same
    // safety argument as allocateLocalFunValues above).
    if (nw == 0) {
      loadEmptyWords(cb);
    } else {
      cb.ldc(nw);
      cb.newarray(java.lang.classfile.TypeKind.LONG);
    }
    if (nr == 0) {
      loadEmptyRefs(cb);
    } else {
      cb.ldc(nr);
      cb.anewarray(CD_Object);
    }
    if (nw + nr == 0) {
      loadEmptyReps(cb);
    } else {
      // Wave 10-4: the argReps template is hoisted to the module instance,
      // pre-populated in <init> (same sharing safety as the local-fun
      // path: no post-seal mutation by generated code or Pap).
      List<Byte> repTemplate = new ArrayList<>(nw + nr);
      for (Val v : vals) {
        repTemplate.add(v.ref() ? Abi.REP_REF : Abi.REP_INT);
      }
      loadPapRepTemplate(cb, papRepIndexFor(repTemplate));
    }
    cb.ldc(arityLeft);
    cb.invokestatic(CD_PAP, "unsafeSharingEnv", MT_PAP_UNSAFE_SHARING_ENV);
    Local pap = m.alloc(true);
    cb.astore(pap.slot());
    // WT-2 Slice 2: cache the env array references in JVM locals once per
    // Pap instead of reloading the Pap fields per captured argument. Safe:
    // the arrays are freshly built above, the Pap is not shared yet (seal
    // runs after the fill), and only local loads occur between the cached
    // loads and their uses. A Pap capturing nothing (all-void actuals)
    // skips the prologue: no fill runs, so no cache is read. WT-2 polish:
    // each lane is cached only when it has at least one element to fill,
    // so a words-only Pap emits no refs cache and vice versa.
    // Wave 10-4: the argReps lane needs no cache: the hoisted template
    // arrives pre-populated, so no bastore runs per allocation.
    Local papWords = null;
    Local papRefs = null;
    if (nw > 0) {
      papWords = m.alloc(true);
      cb.aload(pap.slot());
      cb.checkcast(CD_PAP_N);
      cb.getfield(CD_PAP_N, "words", CD_long.arrayType());
      cb.astore(papWords.slot());
    }
    if (nr > 0) {
      papRefs = m.alloc(true);
      cb.aload(pap.slot());
      cb.checkcast(CD_PAP_N);
      cb.getfield(CD_PAP_N, "refs", CD_OBJECT_ARR);
      cb.astore(papRefs.slot());
    }
    int wi = 0;
    int ri = 0;
    for (Val v : vals) {
      if (v.ref()) {
        cb.aload(papRefs.slot());
        cb.ldc(ri++);
        load(v, cb);
        cb.aastore();
      } else {
        cb.aload(papWords.slot());
        cb.ldc(wi++);
        load(v, cb);
        cb.lastore();
      }
    }
    cb.invokestatic(CD_PAP, "seal", MT_PAP_SEAL);
    return new Val(pap, null);
  }

  /**
   * W11-1 flat small-capture PAP: {@code nw <= 2 && nr <= 2} builds through
   * the matching {@code Pap.of*} overload with no array allocation and no
   * seal (the arguments are fully built before the call, and the hoisted
   * {@code argReps} template is immutable and stored by reference). Values
   * ride words-then-refs; the template keeps capture (formal) order exactly
   * like the {@code unsafeSharingEnv} path above.
   */
  private Val undersatPapFlat(Ident id, boolean own, Closure callee, List<Val> vals, int arityLeft,
      Method m) throws Failure {
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    List<Val> words = new ArrayList<>(nw);
    List<Val> refs = new ArrayList<>(nr);
    for (Val v : vals) {
      (v.ref() ? refs : words).add(v);
    }
    CodeBuilder cb = m.cb;
    loadPapDescriptor(cb, papDescriptorIndex(id.pretty() + "/pap"));
    if (own) {
      infoLoad(entryLabel.get(id.key())).accept(cb);
    } else {
      importLoad(id, callee).accept(cb);
    }
    for (Val w : words) {
      load(w, cb);
    }
    for (Val r : refs) {
      load(r, cb);
    }
    List<ClassDesc> params = new ArrayList<>();
    params.add(CD_INFO);
    params.add(CD_INFO);
    for (int i = 0; i < nw; i++) {
      params.add(CD_long);
    }
    for (int i = 0; i < nr; i++) {
      params.add(CD_Object);
    }
    String ofName = nw == 0 && nr == 0
        ? "of0"
        : "of" + (nw == 0 ? "" : "W" + nw) + (nr == 0 ? "" : "R" + nr);
    if (!ofName.equals("of0")) {
      List<Byte> repTemplate = new ArrayList<>(nw + nr);
      for (Val v : vals) {
        repTemplate.add(v.ref() ? Abi.REP_REF : Abi.REP_INT);
      }
      loadPapRepTemplate(cb, papRepIndexFor(repTemplate));
      params.add(CD_byte.arrayType());
    }
    params.add(CD_int);
    cb.ldc(arityLeft);
    cb.invokestatic(
        CD_PAP, ofName, MethodTypeDesc.of(CD_PAP, params.toArray(new ClassDesc[0])));
    Local pap = m.alloc(true);
    cb.astore(pap.slot());
    return new Val(pap, null);
  }

  /**
   * Oversaturated known top-level call: push {@link ghcjvm.rts.ApplyFrame}s for
   * surplus args (rightmost first), then transfer with the formal arity.
   */
  private void oversatCall(Ident f, Admission.Top top, List<Arg> args, Cont k, Method m) throws Failure {
    Closure callee = (Closure) top.bind().rhs();
    List<Arg> formal = List.copyOf(args.subList(0, top.arity()));
    List<Arg> surplus = List.copyOf(args.subList(top.arity(), args.size()));
    List<Val> vals = new ArrayList<>();
    for (int i = 0; i < formal.size(); i++) {
      if (isVoidFormal(callee.args().get(i))) {
        continue;
      }
      vals.add(argVal(formal.get(i), m));
    }
    boolean own = f.module().equals(doc.module());
    if (own && !entryLabel.containsKey(f.key())) {
      m.cb.aload(1);
      m.cb.ldc("call of refused binding " + f.pretty());
      m.cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
      m.cb.ireturn();
      return;
    }
    java.util.function.Consumer<CodeBuilder> target =
        own ? infoLoad(entryLabel.get(f.key())) : importLoad(f, callee);
    if (!(k instanceof Tail)) {
      List<Ident> saved = List.copyOf(freeCont(k, m));
      List<Rep> results = valueReps(k);
      int returnLabel = returnBlock(k, saved, results, m);
      int[] savedLanes = laneCountsOfIdents(saved, m);
      CodeBuilder cb = m.cb;
      cb.aload(1);
      cb.ldc(savedLanes[0]);
      cb.ldc(savedLanes[1] + 1);
      cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
      Label ok = cb.newLabel();
      cb.ifne(ok);
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
      cb.ireturn();
      cb.labelBinding(ok);
      for (Ident v : saved) {
        Local l = m.local(v);
        if (!l.ref()) {
          cb.aload(1);
          cb.lload(l.slot());
          cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
        }
      }
      for (Ident v : saved) {
        Local l = m.local(v);
        if (l.ref()) {
          cb.aload(1);
          cb.aload(l.slot());
          cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
        }
      }
      cb.aload(1);
      infoLoad(returnLabel).accept(cb);
      cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    }
    pushKnownOversatFrames(callee, surplus, m);
    writeArgs(vals, m);
    setNext(target, m);
    m.cb.ldc(Abi.CONTINUE);
    m.cb.ireturn();
  }

  /** Oversaturated local known function: APPLY frames + localCall formal. */
  private void oversatLocalCall(Ident f, LocalFn fn, List<Arg> args, Cont k, Method m) throws Failure {
    List<Arg> formal = List.copyOf(args.subList(0, fn.args().size()));
    List<Arg> surplus = List.copyOf(args.subList(fn.args().size(), args.size()));
    if (!(k instanceof Tail)) {
      throw new Failure("non-tail oversaturated local call of " + f + " not yet lowered");
    }
    pushApplyFrames(surplus, m);
    localCall(f, fn, formal, new Tail(), m);
  }

  /**
   * Known top-level oversaturation with a void surplus (ka5, generalized for
   * Hello205 {@code flushWriteBuffer/newBuffer/seek [R,R(,R),V]}): a known
   * call returning lifted with surplus {@code [lane×k, VOID]} — zero or more
   * nonzero surplus actuals of any lane kind plus exactly one trailing
   * zero-width actual (stg_ap_v "apply now": enter the returned value after
   * the lane applications). The void-enter marker goes deepest, then the
   * lane APPLY frames rightmost-first via the shared {@link #pushApplyFrame}
   * (which already handles word lanes); the caller transfers with the
   * formal arity. The {@code [V]} and {@code [R,V]} shapes emit
   * byte-identically to before. The frame structure and left-to-right order
   * argument are lane-kind agnostic, matching the {@link #genericApply}
   * uniform rule. Surplus with VOID-first/middle, extra/lone VOID, or a
   * non-lifted callee result keeps the owned refusal below.
   */
  private void pushKnownOversatFrames(Closure callee, List<Arg> surplus, Method m) throws Failure {
    if (List.of(Rep.LIFTED).equals(callee.typeReps()) && !surplus.isEmpty()
        && zeroWidthArg(surplus.get(surplus.size() - 1), m)) {
      List<Val> lanes = new ArrayList<>(surplus.size());
      boolean lanesOk = true;
      for (int i = 0; i < surplus.size() - 1 && lanesOk; i++) {
        if (zeroWidthArg(surplus.get(i), m)) {
          lanesOk = false;
        } else {
          lanes.add(argVal(surplus.get(i), m));
        }
      }
      if (lanesOk) {
        // Rightmost first: lanes execute left-to-right before the pending
        // VOID step, which enters the final value last.
        CodeBuilder cb = m.cb;
        cb.aload(1);
        cb.ldc(0);
        cb.ldc(1);
        cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
        Label ok = cb.newLabel();
        cb.ifne(ok);
        cb.aload(1);
        cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
        cb.ireturn();
        cb.labelBinding(ok);
        cb.aload(1);
        cb.invokestatic(CD_APPLY_FRAME, "voidFrame", MT_APPLY_FRAME_VOID);
        cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
        for (int i = lanes.size() - 1; i >= 0; i--) {
          pushApplyFrame(lanes.get(i), m);
        }
        return;
      }
    }
    pushApplyFrames(surplus, m);
  }

  /** Push APPLY frames for surplus args, rightmost first. */
  private void pushApplyFrames(List<Arg> surplus, Method m) throws Failure {
    for (int i = surplus.size() - 1; i >= 0; i--) {
      // A surplus zero-width argument is GHC's "apply now" (stg_ap_v): it
      // enters the function value the call returns. Dropping it would return
      // the unentered function, so the application is refused (fail closed).
      if (zeroWidthArg(surplus.get(i), m)) {
        throw owned(new Failure(
            "zero-width argument in an unknown/surplus application is not lowered (void arity, ADR pending)"));
      }
      Val v = argVal(surplus.get(i), m);
      pushApplyFrame(v, m);
    }
  }

  /** One existing payload-bearing APPLY frame, shared with the narrow opt-in. */
  private void pushApplyFrame(Val v, Method m) {
    CodeBuilder cb = m.cb;
    cb.aload(1);
    if (v.ref()) {
      cb.ldc(0);
      cb.ldc(2);
    } else {
      cb.ldc(1);
      cb.ldc(1);
    }
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    cb.aload(1);
    load(v, cb);
    if (v.ref()) {
      cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
      cb.aload(1);
      cb.invokestatic(CD_APPLY_FRAME, "ref", MethodTypeDesc.of(CD_INFO));
    } else {
      cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
      cb.aload(1);
      cb.invokestatic(CD_APPLY_FRAME, "word", MethodTypeDesc.of(CD_INFO));
    }
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
  }

  /**
   * Unknown call of a function value (PAP) in a local. One argument is applied
   * through {@link ghcjvm.rts.Apply}; further args become APPLY frames.
   */
  private void genericApply(Val target, List<Arg> args, Cont k, Method m) throws Failure {
    if (args.isEmpty()) {
      throw new Failure("empty unknown apply reached code generation");
    }
    // An Apply consumes one PAP argument per value; zero-width arguments carry
    // none, so they are omitted like zero-width formal arguments are.
    List<Arg> passing = new ArrayList<>();
    for (Arg a : args) {
      if (!zeroWidthArg(a, m)) {
        passing.add(a);
      }
    }
    if (passing.isEmpty()) {
      // Q2 (S2 flips th; ka10 $fMonadIO1/$wrunFinalizerBatch): exact unknown
      // single-VOID — one zero-width actual against a function-valued ref
      // local — lowers through Queue2VoidApply.applyVoids with voids=1
      // (exact-one-VOID contract; the helper faults on anything else before
      // any mutation). Return frame first (tail no-op), then the helper
      // call; the status propagates. Two-or-more all-void actuals, and a
      // non-ref target, keep the owned refusal.
      if (args.size() == 1 && target.ref()) {
        pushReturnFrameIfNeeded(k, m);
        CodeBuilder cb = m.cb;
        cb.aload(1);
        load(target, cb);
        cb.ldc(1);
        cb.invokestatic(CD_QUEUE2_VOID_APPLY, "applyVoids", MT_QUEUE2_VOID_APPLY);
        cb.ireturn();
        return;
      }
      // VV (UNKNOWN EXACT, Goal 0024 revision 2026-10-19): exact unknown
      // two-VOID — two zero-width actuals against a function-valued ref
      // local — lowers V1 now and V2 later through one marker-only void
      // frame: return frame first (tail no-op), reserve(0,1) with
      // immediate failure propagation, the void frame deepest (the void
      // step runs last), then applyVoids(f,target,1) for V1 with its
      // status returned immediately. The dispatcher applies V2 through
      // the pushed marker; no loop, no two immediate apply calls. Three
      // or more all-void actuals, and a non-ref target, keep the owned
      // refusal below.
      if (args.size() == 2 && target.ref()) {
        unknownApplyVV(target, k, m);
        return;
      }
      throw owned(new Failure("unknown apply passes only zero-width arguments"));
    }
    if (passing.size() != args.size()) {
      // S6 (ka6 collectExceptionAnnotation1), extended (Hello void-arity
      // surplus Option A), generalized (Hello205 $witerFrames [W,R,V]):
      // unknown [lane×(1..k), VOID] — one or more nonzero actuals of any
      // lane kind plus exactly one trailing zero-width actual — lowers
      // through the marker-only void frame under the lane APPLY frames:
      // return frame first (tail no-op), reserve(0,1) + voidFrame deepest
      // (the void step runs last), lane frames rightmost-first via the
      // shared pushApplyFrame (which already handles word lanes with
      // pushW + word frames), then the head applyRef/applyWord immediate
      // by the head lane kind. The void frame sits below any frame Apply
      // adds for a thunk and above the saved continuation. The exact
      // [REF, VOID] pair emits byte-identically to before (no lane
      // frames); all-REF shapes emit byte-identically to S6X. The frame
      // structure and left-to-right order argument are lane-kind
      // agnostic, so WORD lanes need no separate rule. Every other mixed
      // shape (VOID-first/middle, extra/lone VOID) keeps the owned
      // refusal, as do known-local oversaturation (never routed here)
      // and the default pushApplyFrames path.
      if (target.ref() && args.size() >= 2 && zeroWidthArg(args.get(args.size() - 1), m)) {
        // Width first (S4 order): a zero-width local takes no slot, so
        // argVal runs only on width-proven leading actuals of any lane.
        List<Val> lanes = new ArrayList<>(args.size() - 1);
        boolean lanesOk = true;
        for (int i = 0; i < args.size() - 1 && lanesOk; i++) {
          if (zeroWidthArg(args.get(i), m)) {
            lanesOk = false;
          } else {
            lanes.add(argVal(args.get(i), m));
          }
        }
        if (lanesOk && !lanes.isEmpty()) {
          pushReturnFrameIfNeeded(k, m);
          CodeBuilder cb = m.cb;
          cb.aload(1);
          cb.ldc(0);
          cb.ldc(1);
          cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
          Label vok = cb.newLabel();
          cb.ifne(vok);
          cb.aload(1);
          cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
          cb.ireturn();
          cb.labelBinding(vok);
          cb.aload(1);
          cb.invokestatic(CD_APPLY_FRAME, "voidFrame", MT_APPLY_FRAME_VOID);
          cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
          for (int i = lanes.size() - 1; i >= 1; i--) {
            pushApplyFrame(lanes.get(i), m);
          }
          cb.aload(1);
          load(target, cb);
          load(lanes.get(0), cb);
          if (lanes.get(0).ref()) {
            indyApply(cb, "applyRef", MT_APPLY_REF, BSM_REF);
          } else {
            indyApply(cb, "applyWord", MT_APPLY_WORD, BSM_WORD);
          }
          cb.ireturn();
          return;
        }
      }
      // A mixed application still owes the void argument its "apply now"
      // step; omitting it would return the unentered function (CF-1).
      throw owned(new Failure(
          "zero-width argument in an unknown/surplus application is not lowered (void arity, ADR pending)"));
    }
    Arg a = passing.get(0);
    Val arg = argVal(a, m);
    // Exact two-argument unknown apply (no voids: the mixed block above returns
    // or throws whenever passing.size() != args.size(), so both arguments here
    // are non-void): route the pair through the dedicated
    // Apply.applyRR/RW/WR/WW entry points instead of one head apply plus a
    // pending frame. Arity/thunk/oversaturation semantics match sequential
    // single-arg applies exactly (Apply W3-4).
    String apply2 = null;
    MethodTypeDesc apply2Mt = null;
    Val arg1 = null;
    if (passing.size() == 2) {
      arg1 = argVal(passing.get(1), m);
      if (arg.ref()) {
        if (arg1.ref()) {
          apply2 = "applyRR";
          apply2Mt = MT_APPLY_RR;
        } else {
          apply2 = "applyRW";
          apply2Mt = MT_APPLY_RW;
        }
      } else {
        if (arg1.ref()) {
          apply2 = "applyWR";
          apply2Mt = MT_APPLY_WR;
        } else {
          apply2 = "applyWW";
          apply2Mt = MT_APPLY_WW;
        }
      }
    }
    if (k instanceof Tail) {
      if (apply2 != null) {
        m.cb.aload(1);
        load(target, m.cb);
        load(arg, m.cb);
        load(arg1, m.cb);
        indyApply(m.cb, apply2, apply2Mt, bsmForApply2(apply2));
        m.cb.ireturn();
        return;
      }
      if (passing.size() > 1) {
        pushApplyFrames(List.copyOf(passing.subList(1, passing.size())), m);
      }
      m.cb.aload(1);
      load(target, m.cb);
      load(arg, m.cb);
      if (arg.ref()) {
        indyApply(m.cb, "applyRef", MT_APPLY_REF, BSM_REF);
      } else {
        indyApply(m.cb, "applyWord", MT_APPLY_WORD, BSM_WORD);
      }
      m.cb.ireturn();
      return;
    }
    // Non-tail: return frame first, then surplus APPLY frames, then the first arg.
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : saved) {
      Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
      }
    }
    for (Ident v : saved) {
      Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
      }
    }
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    if (apply2 != null) {
      cb.aload(1);
      load(target, cb);
      load(arg, cb);
      load(arg1, cb);
      indyApply(cb, apply2, apply2Mt, bsmForApply2(apply2));
      cb.ireturn();
      return;
    }
    if (passing.size() > 1) {
      pushApplyFrames(List.copyOf(passing.subList(1, passing.size())), m);
    }
    cb.aload(1);
    load(target, cb);
    load(arg, cb);
    if (arg.ref()) {
      indyApply(cb, "applyRef", MT_APPLY_REF, BSM_REF);
    } else {
      indyApply(cb, "applyWord", MT_APPLY_WORD, BSM_WORD);
    }
    cb.ireturn();
  }

  /**
   * Unknown exact two-void call of a function-valued reference (VV, Goal
   * 0024 revision 2026-10-19): V1 applies now through the existing
   * Queue2VoidApply exact-one contract, V2 later through one pushed
   * marker-only void frame. Shared by the local-unknown and the CAF-static
   * paths; the target value is already in a local in both.
   */
  private void unknownApplyVV(Val target, Cont k, Method m) throws Failure {
    // The non-tail prologue is pushReturnFrameIfNeeded (a no-op on Tail,
    // so the tail branch merges into the same code).
    pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(0);
    cb.ldc(1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label vok = cb.newLabel();
    cb.ifne(vok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(vok);
    cb.aload(1);
    cb.invokestatic(CD_APPLY_FRAME, "voidFrame", MT_APPLY_FRAME_VOID);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    cb.aload(1);
    load(target, cb);
    cb.ldc(1);
    cb.invokestatic(CD_QUEUE2_VOID_APPLY, "applyVoids", MT_QUEUE2_VOID_APPLY);
    cb.ireturn();
  }

  /**
   * Single-void call of a top-level THUNK/CAF value through
   * {@link ghcjvm.rts.Apply#applyVoid} (HELLO-VOID-APPLY, CT-1): the static
   * is the CAF's Thunk; applyVoid enters it behind a marker-only void frame,
   * then applies the void to the value (ADR 0018 S1, RTS-owned). Tail calls
   * transfer directly; non-tail calls push the return frame first, exactly
   * like {@link #genericApply} (no surplus frames: the one void actual
   * carries no value). No Haskell state lives only in Java locals across
   * the transfer (INV-STACK-003 holds as for the applyRef/Word path).
   *
   * <p>Scoped to THUNK targets on purpose: a local unknown applied to a
   * single void ({@code th void#}) is void-arg S2's flip (S1-VK pins its
   * refusal), so {@code genericApply} is untouched and keeps refusing it.
   */
  private void thunkApplyVoid(Val target, Cont k, Method m) throws Failure {
    // HVA-2: the non-tail prologue is pushReturnFrameIfNeeded (a no-op on
    // Tail, so the tail branch merges into the same code). Behaviour
    // identical; the HVA suites guard it.
    pushReturnFrameIfNeeded(k, m);
    m.cb.aload(1);
    load(target, m.cb);
    indyApply(m.cb, "applyVoid", MT_APPLY_VOID, BSM_VOID);
    m.cb.ireturn();
  }

  /** A non-tail call: save the continuation's live variables in a frame, then transfer to {@code target}. */
  private void call(List<Val> vals, java.util.function.Consumer<CodeBuilder> target, Cont k, Method m) throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : saved) {
      Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
      }
    }
    for (Ident v : saved) {
      Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
      }
    }
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    writeArgs(vals, m);
    setNext(target, m);
    cb.ldc(Abi.CONTINUE);
    cb.ireturn();
  }

  /**
   * W11-1 cross-module arithmetic fast path for
   * {@code ghc-internal:GHC.Internal.Base} {@code quotInt}/{@code remInt}/
   * {@code divInt}/{@code modInt} (verified boxed {@code Int -> Int -> Int}:
   * two lifted formals, lifted result, bodies forcing both {@code I#} boxes
   * before the primop). When both call-site values are evaluated {@code I#}
   * boxes with a nonzero, non-overflowing divisor, the quotient/remainder is
   * computed inline and a fresh {@code I#} is delivered to the continuation;
   * otherwise the normal imported call runs, forcing thunks and raising
   * {@code divZeroError} exactly as GHC. Fail-closed: any shape surprise
   * (arity, reps, missing {@code I#} descriptor, non-reference values)
   * returns false and the normal path runs unchanged.
   */
  private boolean emitBaseArithCallSite(Ident f, Admission.Top top, Closure callee, List<Val> vals,
      Cont k, Method m) throws Failure {
    int op;
    if ("quotInt".equals(f.name())) {
      op = 0;
    } else if ("remInt".equals(f.name())) {
      op = 1;
    } else if ("divInt".equals(f.name())) {
      op = 2;
    } else if ("modInt".equals(f.name())) {
      op = 3;
    } else {
      return false;
    }
    if (!"ghc-internal".equals(f.unit()) || !"GHC.Internal.Base".equals(f.module())) {
      return false;
    }
    if (top.arity() != 2 || callee.args().size() != 2 || vals.size() != 2) {
      return false;
    }
    for (Binder a : callee.args()) {
      if (a.reps().size() != 1 || a.reps().get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
    }
    if (callee.typeReps() != null) {
      List<Rep> results = new ArrayList<>();
      for (Rep r : callee.typeReps()) {
        if (!r.isVoid()) {
          results.add(r);
        }
      }
      if (results.size() != 1 || results.get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
    }
    Val av = vals.get(0);
    Val bv = vals.get(1);
    if (!av.ref() || !bv.ref() || av.local() == null || bv.local() == null) {
      return false;
    }
    Constructor icon = null;
    for (Constructor c : doc.constructors().values()) {
      if ("ghc-internal".equals(c.id().unit())
          && "GHC.Internal.Types".equals(c.id().module())
          && "I#".equals(c.id().name())
          && "d".equals(c.id().ns())) {
        icon = c;
        break;
      }
    }
    if (icon == null
        || icon.unboxed() != null
        || icon.fieldReps() == null
        || !icon.fieldReps().equals(List.of(Rep.INT))) {
      return false;
    }
    CodeBuilder cb = m.cb;
    ClassDesc w1 = shapeClass(Con.shape(1, 0));
    int ci = cons.computeIfAbsent(icon.id().key(), x -> cons.size());
    Label fallback = cb.newLabel();
    Local infoI = m.alloc(true);
    loadConsInfo(icon.id().unit(), icon.id().module(), icon.id().key(), ci, cb);
    cb.astore(infoI.slot());
    // Fast-path guard: both values are I# boxes (info identity, so a Word#
    // box with the same W1 shape cannot alias), the divisor is nonzero, and
    // the MIN_VALUE / -1 overflow pair bails to the reference body.
    Local xa = av.local();
    Local xb = bv.local();
    cb.aload(xa.slot());
    cb.instanceOf(w1);
    cb.ifeq(fallback);
    cb.aload(xa.slot());
    cb.checkcast(w1);
    cb.getfield(w1, "info", CD_INFO);
    cb.aload(infoI.slot());
    cb.if_acmpne(fallback);
    cb.aload(xb.slot());
    cb.instanceOf(w1);
    cb.ifeq(fallback);
    cb.aload(xb.slot());
    cb.checkcast(w1);
    cb.getfield(w1, "info", CD_INFO);
    cb.aload(infoI.slot());
    cb.if_acmpne(fallback);
    cb.aload(xa.slot());
    cb.checkcast(w1);
    cb.getfield(w1, "w0", CD_long);
    cb.aload(xb.slot());
    cb.checkcast(w1);
    cb.getfield(w1, "w0", CD_long);
    Local xs = m.alloc(false);
    Local ys = m.alloc(false);
    cb.lstore(ys.slot());
    cb.lstore(xs.slot());
    cb.lload(ys.slot());
    cb.lconst_0();
    cb.lcmp();
    cb.ifeq(fallback);
    cb.lload(xs.slot());
    cb.ldc(Long.MIN_VALUE);
    cb.lcmp();
    Label noOverflow = cb.newLabel();
    cb.ifne(noOverflow);
    cb.lload(ys.slot());
    cb.ldc(-1L);
    cb.lcmp();
    cb.ifeq(fallback);
    cb.labelBinding(noOverflow);
    cb.lload(xs.slot());
    cb.lload(ys.slot());
    if (op == 0) {
      cb.ldiv();
    } else if (op == 1) {
      cb.lrem();
    } else if (op == 2) {
      cb.invokestatic(ClassDesc.of("java.lang.Math"), "floorDiv",
          MethodTypeDesc.of(CD_long, CD_long, CD_long));
    } else {
      cb.invokestatic(ClassDesc.of("java.lang.Math"), "floorMod",
          MethodTypeDesc.of(CD_long, CD_long, CD_long));
    }
    cb.lstore(xs.slot());
    cb.new_(w1);
    cb.dup();
    cb.aload(infoI.slot());
    cb.lload(xs.slot());
    cb.invokespecial(w1, "<init>", MethodTypeDesc.of(CD_void, CD_INFO, CD_long));
    chargeOrAccumulate(List.of(Rep.INT), m);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    // The fast path always terminates in deliver (every continuation ends in
    // ireturn; a Scrut case with a null slot cannot fall through), so no
    // join point follows: a dead goto or an end-dangling label would be
    // rewritten by the class builder (athrow + Throwable handler), which the
    // loader refuses.
    deliver(List.of(new Val(out, null)), k, m);
    cb.labelBinding(fallback);
    if (k instanceof Tail) {
      writeArgs(vals, m);
      setNext(importLoad(f, callee), m);
      cb.ldc(Abi.CONTINUE);
      cb.ireturn();
    } else {
      call(vals, importLoad(f, callee), k, m);
    }
    return true;
  }

  /**
   * Wave 22B item (4): inline tiny settled {@code ghc-internal}/{@code base}
   * {@code Int} wrappers called as known external functions ({@code
   * GHC.Internal.Num.$fNumInt} {@code $c+} / {@code $c-} / {@code $c*} /
   * {@code $cnegate} at exact arity 2/2/2/1 and {@code
   * GHC.Internal.Real.$fIntegralInt} {@code $cquot} / {@code $crem} at exact
   * arity 2 on {@code REP_REF} {@code Int} boxes). Both arguments (or the
   * single one)
   * must already be evaluated {@code I#} ({@code Con.W1}) boxes proven by
   * info identity; anything else — including a {@code Thunk} — takes the
   * fallback, which runs the normal imported call and forces through the
   * standard WHNF machine with identical results. Scalar ops use wrapping
   * two's-complement {@code ladd}/{@code lsub}/{@code lmul} ({@code NOT}
   * {@code addExact}: Haskell {@code Int} wraps) and {@code lneg}; {@code
   * quot}/{@code rem} check {@code divisor == 0} and fall back to the normal
   * call so {@code DivideByZero} Haskell-exception semantics stay 100%
   * identical (plus the {@code MIN_VALUE}/-{@code 1} overflow bail shared
   * with {@link #emitBaseArithCallSite}).
   */
  private boolean emitBaseIntWrapperCallSite(Ident f, Admission.Top top, Closure callee,
      List<Val> vals, Cont k, Method m) throws Failure {
    final int opAdd = 0;
    final int opSub = 1;
    final int opMul = 2;
    final int opNeg = 3;
    final int opQuot = 4;
    final int opRem = 5;
    int op = -1;
    int arity = -1;
    String unit = f.unit();
    String mod = f.module();
    String name = f.name();
    boolean intUnit = "ghc-internal".equals(unit) || "base".equals(unit);
    if (intUnit && ("GHC.Internal.Num".equals(mod) || "GHC.Num".equals(mod))) {
      switch (name) {
        case "$fNumInt_$c+" -> {
          op = opAdd;
          arity = 2;
        }
        case "$fNumInt_$c-" -> {
          op = opSub;
          arity = 2;
        }
        case "$fNumInt_$c*" -> {
          op = opMul;
          arity = 2;
        }
        case "$fNumInt_$cnegate" -> {
          op = opNeg;
          arity = 1;
        }
        default -> {
        }
      }
    } else if (intUnit && ("GHC.Internal.Real".equals(mod) || "GHC.Real".equals(mod))) {
      switch (name) {
        case "$fIntegralInt_$cquot" -> {
          op = opQuot;
          arity = 2;
        }
        case "$fIntegralInt_$crem" -> {
          op = opRem;
          arity = 2;
        }
        default -> {
        }
      }
    }
    if (op < 0) {
      return false;
    }
    if (top.arity() != arity || callee.args().size() != arity || vals.size() != arity) {
      return false;
    }
    for (Binder a : callee.args()) {
      if (a.reps().size() != 1 || a.reps().get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
    }
    if (callee.typeReps() != null) {
      List<Rep> results = new ArrayList<>();
      for (Rep r : callee.typeReps()) {
        if (!r.isVoid()) {
          results.add(r);
        }
      }
      if (results.size() != 1 || results.get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
    }
    for (Val v : vals) {
      if (!v.ref() || v.local() == null) {
        return false;
      }
    }
    Constructor icon = null;
    for (Constructor c : doc.constructors().values()) {
      if ("ghc-internal".equals(c.id().unit())
          && "GHC.Internal.Types".equals(c.id().module())
          && "I#".equals(c.id().name())
          && "d".equals(c.id().ns())) {
        icon = c;
        break;
      }
    }
    if (icon == null
        || icon.unboxed() != null
        || icon.fieldReps() == null
        || !icon.fieldReps().equals(List.of(Rep.INT))) {
      return false;
    }
    CodeBuilder cb = m.cb;
    ClassDesc w1 = shapeClass(Con.shape(1, 0));
    int ci = cons.computeIfAbsent(icon.id().key(), x -> cons.size());
    Label fallback = cb.newLabel();
    Local infoI = m.alloc(true);
    loadConsInfo(icon.id().unit(), icon.id().module(), icon.id().key(), ci, cb);
    cb.astore(infoI.slot());
    if (op == opNeg) {
      // Single-box guard: an I# box with the matching descriptor; thunks and
      // other shapes fall back to the normal call (standard WHNF forcing).
      Local xa = vals.get(0).local();
      cb.aload(xa.slot());
      cb.instanceOf(w1);
      cb.ifeq(fallback);
      cb.aload(xa.slot());
      cb.checkcast(w1);
      cb.getfield(w1, "info", CD_INFO);
      cb.aload(infoI.slot());
      cb.if_acmpne(fallback);
      cb.aload(xa.slot());
      cb.checkcast(w1);
      cb.getfield(w1, "w0", CD_long);
      cb.lneg();
      Local rs = m.alloc(false);
      cb.lstore(rs.slot());
      cb.new_(w1);
      cb.dup();
      cb.aload(infoI.slot());
      cb.lload(rs.slot());
      cb.invokespecial(w1, "<init>", MethodTypeDesc.of(CD_void, CD_INFO, CD_long));
      chargeOrAccumulate(List.of(Rep.INT), m);
      Local negOut = m.alloc(true);
      cb.astore(negOut.slot());
      deliver(List.of(new Val(negOut, null)), k, m);
      cb.labelBinding(fallback);
      if (k instanceof Tail) {
        writeArgs(vals, m);
        setNext(importLoad(f, callee), m);
        cb.ldc(Abi.CONTINUE);
        cb.ireturn();
      } else {
        call(vals, importLoad(f, callee), k, m);
      }
      return true;
    } else {
      // Fast-path guard: both values are I# boxes (info identity, so a Word#
      // box with the same W1 shape cannot alias). Thunks take the fallback.
      Local xa = vals.get(0).local();
      Local xb = vals.get(1).local();
      cb.aload(xa.slot());
      cb.instanceOf(w1);
      cb.ifeq(fallback);
      cb.aload(xa.slot());
      cb.checkcast(w1);
      cb.getfield(w1, "info", CD_INFO);
      cb.aload(infoI.slot());
      cb.if_acmpne(fallback);
      cb.aload(xb.slot());
      cb.instanceOf(w1);
      cb.ifeq(fallback);
      cb.aload(xb.slot());
      cb.checkcast(w1);
      cb.getfield(w1, "info", CD_INFO);
      cb.aload(infoI.slot());
      cb.if_acmpne(fallback);
      cb.aload(xa.slot());
      cb.checkcast(w1);
      cb.getfield(w1, "w0", CD_long);
      cb.aload(xb.slot());
      cb.checkcast(w1);
      cb.getfield(w1, "w0", CD_long);
      Local xs = m.alloc(false);
      Local ys = m.alloc(false);
      cb.lstore(ys.slot());
      cb.lstore(xs.slot());
      if (op == opQuot || op == opRem) {
        // Zero divisor (and MIN_VALUE/-1) raises through the normal call so
        // DivideByZero semantics stay identical.
        cb.lload(ys.slot());
        cb.lconst_0();
        cb.lcmp();
        cb.ifeq(fallback);
        cb.lload(xs.slot());
        cb.ldc(Long.MIN_VALUE);
        cb.lcmp();
        Label noOverflow = cb.newLabel();
        cb.ifne(noOverflow);
        cb.lload(ys.slot());
        cb.ldc(-1L);
        cb.lcmp();
        cb.ifeq(fallback);
        cb.labelBinding(noOverflow);
      } else {
        cb.lload(xs.slot());
        cb.lload(ys.slot());
      }
      // Wrapping two's-complement: Haskell Int wraps (never addExact).
      if (op == opAdd) {
        cb.ladd();
      } else if (op == opSub) {
        cb.lsub();
      } else if (op == opMul) {
        cb.lmul();
      } else if (op == opQuot) {
        cb.lload(xs.slot());
        cb.lload(ys.slot());
        cb.ldiv();
      } else {
        cb.lload(xs.slot());
        cb.lload(ys.slot());
        cb.lrem();
      }
      // Non-negate ops leave the scalar on the stack; stash it for boxing.
      Local res = m.alloc(false);
      cb.lstore(res.slot());
      cb.new_(w1);
      cb.dup();
      cb.aload(infoI.slot());
      cb.lload(res.slot());
      cb.invokespecial(w1, "<init>", MethodTypeDesc.of(CD_void, CD_INFO, CD_long));
      chargeOrAccumulate(List.of(Rep.INT), m);
      Local out = m.alloc(true);
      cb.astore(out.slot());
      // The fast path always terminates in deliver (every continuation ends
      // in ireturn; a Scrut case with a null slot cannot fall through), so no
      // join point follows.
      deliver(List.of(new Val(out, null)), k, m);
      cb.labelBinding(fallback);
      if (k instanceof Tail) {
        writeArgs(vals, m);
        setNext(importLoad(f, callee), m);
        cb.ldc(Abi.CONTINUE);
        cb.ireturn();
      } else {
        call(vals, importLoad(f, callee), k, m);
      }
      return true;
    }
  }

  /**
   * Wave 22B item (4b): inline tiny settled cross-module {@code Bits} /
   * {@code Word} / {@code Char} wrappers called as known external functions.
   * Covered, all on single-word boxes with exact scalar/boxed signatures:
   *
   * <ul>
   *   <li>{@code $fBits<Int|Word|Int64|Word64|Int32|Word32>_$c} {@code
   *       shiftL}/{@code shiftR}/{@code unsafeShiftL}/{@code
   *       unsafeShiftR}/{@code shift} at arity 2, {@code .|.}/{@code .&.}/
   *       {@code xor} at arity 2, {@code complement} at arity 1, {@code
   *       popCount} at arity 1 (result is an {@code I#} box);</li>
   *   <li>{@code byteSwap64}/{@code byteSwap32} (1 arg, same box back);</li>
   *   <li>{@code ord} (1 arg, {@code C#} box to {@code I#} box).</li>
   * </ul>
   *
   * <p>Every value stays a canonical box: both operands (plus the {@code
   * Int} shift amount) must already be evaluated boxes proven by info
   * identity, shifts run only for {@code 0 <= n < width} (anything else —
   * including a {@code Thunk} — takes the fallback, which runs the normal
   * imported call with identical results), and narrow results are masked to
   * their width. {@code fromIntegral} has no entry here: its target box is
   * not identifiable from the call-site {@code LIFTED} reps, so guessing
   * would risk miscompilation; the Bits selectors above are fully
   * determined by the callee coordinates.
   */
  private boolean emitBaseBitsCallSite(Ident f, Admission.Top top, Closure callee,
      List<Val> vals, Cont k, Method m) throws Failure {
    final int opAnd = 0;
    final int opOr = 1;
    final int opXor = 2;
    final int opCompl = 3;
    final int opShl = 4;
    final int opShr = 5;
    final int opPop = 6;
    final int opBswap = 7;
    final int opOrd = 8;
    final int boxI = 0;
    final int boxW = 1;
    final int boxI64 = 2;
    final int boxW64 = 3;
    final int boxI32 = 4;
    final int boxW32 = 5;
    final int boxC = 6;
    int op = -1;
    int box = -1;
    int arity = -1;
    String unit = f.unit();
    String mod = f.module();
    String name = f.name();
    boolean bitsUnit = "ghc-internal".equals(unit) || "base".equals(unit);
    if (bitsUnit && ("GHC.Internal.Bits".equals(mod) || "GHC.Bits".equals(mod)) && name != null) {
      int sep = name.indexOf("_$c");
      if (sep > 6 && name.startsWith("$fBits")) {
        String dict = name.substring(0, sep);
        String meth = name.substring(sep + 3);
        if ("$fBitsInt".equals(dict)) {
          box = boxI;
        } else if ("$fBitsWord".equals(dict)) {
          box = boxW;
        } else if ("$fBitsInt64".equals(dict)) {
          box = boxI64;
        } else if ("$fBitsWord64".equals(dict)) {
          box = boxW64;
        } else if ("$fBitsInt32".equals(dict)) {
          box = boxI32;
        } else if ("$fBitsWord32".equals(dict)) {
          box = boxW32;
        }
        if (box >= 0) {
          if (".&.".equals(meth)) {
            op = opAnd;
            arity = 2;
          } else if (".|.".equals(meth)) {
            op = opOr;
            arity = 2;
          } else if ("xor".equals(meth)) {
            op = opXor;
            arity = 2;
          } else if ("complement".equals(meth)) {
            op = opCompl;
            arity = 1;
          } else if ("shiftL".equals(meth) || "unsafeShiftL".equals(meth)
              || "shift".equals(meth)) {
            op = opShl;
            arity = 2;
          } else if ("shiftR".equals(meth) || "unsafeShiftR".equals(meth)) {
            op = opShr;
            arity = 2;
          } else if ("popCount".equals(meth)) {
            op = opPop;
            arity = 1;
          }
        }
      }
    } else if (bitsUnit && ("GHC.Internal.Word".equals(mod) || "GHC.Word".equals(mod))) {
      if ("byteSwap64".equals(name)) {
        box = boxW64;
        op = opBswap;
        arity = 1;
      } else if ("byteSwap32".equals(name)) {
        box = boxW32;
        op = opBswap;
        arity = 1;
      }
    } else if (bitsUnit && ("GHC.Internal.Char".equals(mod) || "GHC.Char".equals(mod))) {
      if ("ord".equals(name)) {
        box = boxC;
        op = opOrd;
        arity = 1;
      }
    }
    if (op < 0 || box < 0) {
      return false;
    }
    if (top.arity() != arity || callee.args().size() != arity || vals.size() != arity) {
      return false;
    }
    for (Binder a : callee.args()) {
      if (a.reps().size() != 1 || a.reps().get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
    }
    if (callee.typeReps() != null) {
      List<Rep> results = new ArrayList<>();
      for (Rep r : callee.typeReps()) {
        if (!r.isVoid()) {
          results.add(r);
        }
      }
      if (results.size() != 1 || results.get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
    }
    for (Val v : vals) {
      if (!v.ref() || v.local() == null) {
        return false;
      }
    }
    boolean shift = op == opShl || op == opShr;
    boolean narrow = box == boxI32 || box == boxW32;
    boolean signed = box == boxI || box == boxI64 || box == boxI32;
    long width = narrow ? 32L : 64L;
    Constructor srcBox = bitsBoxCon(box);
    if (srcBox == null) {
      return false;
    }
    Constructor resBox = (op == opPop || op == opOrd) ? bitsBoxCon(boxI) : srcBox;
    if (resBox == null) {
      return false;
    }
    Constructor amtBox = shift ? bitsBoxCon(boxI) : null;
    if (shift && amtBox == null) {
      return false;
    }
    CodeBuilder cb = m.cb;
    ClassDesc w1 = shapeClass(Con.shape(1, 0));
    Label fallback = cb.newLabel();
    Local infoSrc = bitsBoxInfo(srcBox, w1, m);
    Local infoRes = resBox == srcBox ? infoSrc : bitsBoxInfo(resBox, w1, m);
    Local infoAmt = null;
    if (shift) {
      infoAmt = amtBox == srcBox ? infoSrc
          : amtBox == resBox ? infoRes : bitsBoxInfo(amtBox, w1, m);
    }
    bitsGuardBox(vals.get(0).local(), infoSrc, w1, cb, fallback);
    Local xs = m.alloc(false);
    cb.getfield(w1, "w0", CD_long);
    normalizeBitsPayload(box, cb);
    cb.lstore(xs.slot());
    Local ys = null;
    Local ns = null;
    if (arity == 2 && !shift) {
      bitsGuardBox(vals.get(1).local(), infoSrc, w1, cb, fallback);
      ys = m.alloc(false);
      cb.getfield(w1, "w0", CD_long);
      normalizeBitsPayload(box, cb);
      cb.lstore(ys.slot());
    }
    if (shift) {
      bitsGuardBox(vals.get(1).local(), infoAmt, w1, cb, fallback);
      ns = m.alloc(false);
      cb.getfield(w1, "w0", CD_long);
      cb.lstore(ns.slot());
      // Haskell shifts outside [0, width) take the reference path.
      cb.lload(ns.slot());
      cb.lconst_0();
      cb.lcmp();
      cb.iflt(fallback);
      cb.lload(ns.slot());
      cb.ldc(width);
      cb.lcmp();
      cb.ifge(fallback);
    }
    cb.lload(xs.slot());
    if (op == opAnd || op == opOr || op == opXor) {
      cb.lload(ys.slot());
      if (op == opAnd) {
        cb.land();
      } else if (op == opOr) {
        cb.lor();
      } else {
        cb.lxor();
      }
    } else if (op == opCompl) {
      cb.ldc(narrow ? 0xFFFFFFFFL : -1L);
      cb.lxor();
    } else if (op == opShl || op == opShr) {
      cb.lload(ns.slot());
      if (op == opShl) {
        cb.lshl();
      } else if (signed) {
        cb.lshr();
      } else {
        cb.lushr();
      }
    } else if (op == opPop) {
      cb.invokestatic(ClassDesc.of("java.lang.Long"), "bitCount",
          MethodTypeDesc.of(CD_int, CD_long));
      cb.i2l();
    } else if (op == opBswap) {
      if (narrow) {
        cb.l2i();
        cb.invokestatic(ClassDesc.of("java.lang.Integer"), "reverseBytes",
            MethodTypeDesc.of(CD_int, CD_int));
        cb.i2l();
      } else {
        cb.invokestatic(ClassDesc.of("java.lang.Long"), "reverseBytes",
            MethodTypeDesc.of(CD_long, CD_long));
      }
    }
    if (narrow && op != opOrd) {
      cb.ldc(0xFFFFFFFFL);
      cb.land();
    }
    Local res = m.alloc(false);
    cb.lstore(res.slot());
    bitsRebox(resBox, infoRes, res, w1, cb, m);
    chargeOrAccumulate(List.of(resBox.fieldReps().get(0)), m);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    // The fast path always terminates in deliver (every continuation ends
    // in ireturn; a Scrut case with a null slot cannot fall through), so no
    // join point follows.
    deliver(List.of(new Val(out, null)), k, m);
    cb.labelBinding(fallback);
    if (k instanceof Tail) {
      writeArgs(vals, m);
      setNext(importLoad(f, callee), m);
      cb.ldc(Abi.CONTINUE);
      cb.ireturn();
    } else {
      call(vals, importLoad(f, callee), k, m);
    }
    return true;
  }

  /**
   * The canonical single-word box constructor for a Bits box kind, or null
   * when the document has no matching descriptor (the caller falls back).
   * Fail-closed: any shape surprise keeps the normal imported call.
   */
  private Constructor bitsBoxCon(int box) {
    String wantName;
    List<String> wantModules;
    switch (box) {
      case 0 -> {
        wantName = "I#";
        wantModules = List.of("GHC.Internal.Types", "GHC.Types");
      }
      case 1 -> {
        wantName = "W#";
        wantModules = List.of("GHC.Internal.Types", "GHC.Types");
      }
      case 2 -> {
        wantName = "I64#";
        wantModules = List.of("GHC.Internal.Int", "GHC.Int");
      }
      case 3 -> {
        wantName = "W64#";
        wantModules = List.of("GHC.Internal.Word", "GHC.Word");
      }
      case 4 -> {
        wantName = "I32#";
        wantModules = List.of("GHC.Internal.Int", "GHC.Int");
      }
      case 5 -> {
        wantName = "W32#";
        wantModules = List.of("GHC.Internal.Word", "GHC.Word");
      }
      default -> {
        wantName = "C#";
        wantModules = List.of("GHC.Internal.Types", "GHC.Types");
      }
    }
    for (String mod : wantModules) {
      for (Constructor c : doc.constructors().values()) {
        if (mod.equals(c.id().module())
            && "ghc-internal".equals(c.id().unit())
            && wantName.equals(c.id().name())
            && "d".equals(c.id().ns())) {
          // Any single scalar lane rides Con.W1.w0 as a long; the info
          // identity guard distinguishes the boxes.
          if (c.unboxed() == null && c.fieldReps() != null && c.fieldReps().size() == 1) {
            return c;
          }
        }
      }
    }
    return null;
  }

  /** Load a box constructor's info and stash it in a fresh local. */
  private Local bitsBoxInfo(Constructor con, ClassDesc w1, Method m) throws Failure {
    int ci = cons.computeIfAbsent(con.id().key(), x -> cons.size());
    Local info = m.alloc(true);
    loadConsInfo(con.id().unit(), con.id().module(), con.id().key(), ci, m.cb);
    m.cb.astore(info.slot());
    return info;
  }

  /** Guard that a local is an evaluated box with the expected info. */
  private void bitsGuardBox(Local xa, Local info, ClassDesc w1, CodeBuilder cb, Label fallback) {
    cb.aload(xa.slot());
    cb.instanceOf(w1);
    cb.ifeq(fallback);
    cb.aload(xa.slot());
    cb.checkcast(w1);
    cb.getfield(w1, "info", CD_INFO);
    cb.aload(info.slot());
    cb.if_acmpne(fallback);
    cb.aload(xa.slot());
    cb.checkcast(w1);
  }

  /**
   * Canonicalize a just-unboxed narrow payload: zero-extend unsigned lanes
   * and sign-extend signed lanes from the low 32 bits, so every op below is
   * exact even if the box carried high-bit garbage.
   */
  private void normalizeBitsPayload(int box, CodeBuilder cb) {
    if (box != 4 && box != 5) {
      return;
    }
    if (box == 5) {
      cb.ldc(0xFFFFFFFFL);
      cb.land();
    } else {
      cb.ldc(0xFFFFFFFFL);
      cb.land();
      cb.ldc(32);
      cb.lshl();
      cb.ldc(32);
      cb.lshr();
    }
  }

  /** Box a computed long into the target box constructor. */
  private void bitsRebox(Constructor resBox, Local infoRes, Local res, ClassDesc w1,
      CodeBuilder cb, Method m) {
    cb.new_(w1);
    cb.dup();
    cb.aload(infoRes.slot());
    cb.lload(res.slot());
    cb.invokespecial(w1, "<init>", MethodTypeDesc.of(CD_void, CD_INFO, CD_long));
  }

  /**
   * Whether a top-level function body fits the W4-1 whole-method frame
   * budget: the entry prologue ({@code this}, formals, free variables) fits
   * 16 slots and the body's entire slot demand across all branches fits the
   * remaining {@link #DIRECT_CALL_MAX_LOCALS} method budget.
   */
  private boolean isSmallFrameTarget(Closure cl) {
    int base = 2 + 2 * cl.args().size() + 2 * cl.free().size();
    return base <= 16 && exprSlotUpperBound(cl.body(), DIRECT_CALL_MAX_LOCALS - base) >= 0;
  }

  /**
   * Whether a non-tail same-module call may use the direct-call fast path.
   * Whole-method frame budget (P1, WT-W4-DIRECT-CALL): the caller's entire
   * method across all branches must fit {@link #DIRECT_CALL_MAX_LOCALS}
   * slots ({@code m.smallFrame}, still checked live at the call site via
   * {@code m.next <= 32}), the callee's entire body must fit {@link
   * #DIRECT_CALL_MAX_LOCALS} slots, and the return continuation's entire
   * body must fit {@link #DIRECT_CALL_MAX_LOCALS} slots. A late sibling
   * alternative that blows a
   * method's final {@code maxLocals} past the budget therefore forces the
   * standard bounce path even when the call site itself looks small. Wide
   * argument lists keep the bounce path too, so deep chains cannot overflow
   * small Java stacks (e.g. {@code -Xss256k} with 512-slot frames).
   */
  private boolean directCallBudgetOk(Closure callee, List<Val> vals, Cont k, Method m)
      throws Failure {
    if (!m.smallFrame || m.next > 32) {
      return false;
    }
    if (vals.size() > 8) {
      return false;
    }
    if (!isSmallFrameTarget(callee)) {
      return false;
    }
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int base = 2 + 2 * saved.size() + 2 * results.size();
    return base <= 16 && contSlotUpperBound(k, DIRECT_CALL_MAX_LOCALS - base) >= 0;
  }

  /**
   * Wave 22C (ISO-02b): shared immediate-return epilogue for the two
   * {@code $direct} non-tail call shapes ({@link #directCall} and {@link
   * #directImportCall}). After the {@code BLOCK} isolation, a granted
   * {@code tryDirectReturn} (immediate {@code RETURN} with fuel and
   * inbox clearance) either pops the pushed continuation frame and
   * continues straight-line into a tiny inlined continuation ({@link
   * #inlineImmediateReturn}, only when {@link
   * ImmediateContAndTailLowering#immediateReturnEligible} admits the
   * single-alternative scalar/unbox shape) or dispatches through {@code
   * b<return>} exactly like the legacy path. The frame is still pushed
   * before the call and {@code b<return>} is still emitted, so every
   * non-{@code RETURN} status suspends with a canonical inspectable
   * stack and resumes through the slow path (INV-STACK-001..003).
   * Pop-then-inline is status-agnostic exactly like the return-block
   * prologue: {@code popFrame} nulls the popped ref slots (INV-HEAP-002)
   * and the results ride the registers, which the inlined continuation
   * reads via the same {@code loadParam} image the return block would
   * have read.
   */
  private void emitDirectReturnEpilogue(CodeBuilder cb, Local st, int returnLabel,
      List<Rep> results, Cont k, Method m) throws Failure {
    cb.aload(1);
    cb.iload(st.slot());
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "tryDirectReturn",
        MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_boolean, CD_int, CD_INFO));
    Label skipReturn = cb.newLabel();
    cb.ifeq(skipReturn);
    if (ImmediateContAndTailLowering.immediateReturnCont() && m.inlineReturnOk
        && k instanceof Scrut s && s.outer() instanceof Tail
        && ImmediateContAndTailLowering.immediateReturnEligible(s.caseE(), true, results)) {
      inlineImmediateReturn(returnLabel, results, k, m);
    } else {
      cb.aload(0);
      cb.aload(1);
      cb.invokevirtual(thisClass, "b" + returnLabel, MT_BLOCK);
      cb.istore(st.slot());
      // Same isolation for a BLOCK raised inside the return block.
      cb.iload(st.slot());
      cb.ldc(Abi.BLOCK);
      Label blockReturn = cb.newLabel();
      cb.if_icmpne(blockReturn);
      cb.iload(st.slot());
      cb.ireturn();
      cb.labelBinding(blockReturn);
    }
    cb.labelBinding(skipReturn);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.iload(st.slot());
    cb.ireturn();
  }

  /**
   * Wave 22C (ISO-02b): pop the eagerly-pushed continuation frame,
   * release the direct grant, and lower the continuation inline. Only
   * called after a granted {@code tryDirectReturn} (immediate {@code
   * RETURN} with fuel and inbox clearance), so no safe point is crossed
   * and no stack or register state is disturbed before the inlined
   * continuation reads it. While the continuation emits, {@link
   * Method#inlineReturnOk} is false so a nested direct call inside the
   * inlined region keeps the legacy {@code bReturn} path (zero nested
   * AST duplication).
   */
  private void inlineImmediateReturn(int returnLabel, List<Rep> results, Cont k, Method m)
      throws Failure {
    CodeBuilder cb = m.cb;
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "popFrame", MethodTypeDesc.of(CD_void, CD_INFO));
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    Counter c = new Counter();
    List<Val> rvals = new ArrayList<>();
    for (Rep r : results) {
      Local l = m.alloc(r.isRef());
      loadParam(cb, l, c);
      rvals.add(new Val(l, null));
    }
    boolean saved = m.inlineReturnOk;
    m.inlineReturnOk = false;
    try {
      deliver(rvals, k, m);
    } finally {
      m.inlineReturnOk = saved;
    }
  }

  /**
   * W4-1 bounded direct-call accelerator for a non-tail, exactly-saturated
   * call to a same-module {@code FUNCTION} entry block ({@code targetLabel}).
   *
   * <p>The return frame, saved locals, argument registers, and {@code f.next}
   * are materialized exactly as in {@link #call}: no unique live Haskell
   * state ever lives only in Java frames or locals (INV-STACK-001/002/003),
   * and stack decoding, GC tracing, and exception unwinding see the identical
   * explicit stack at every instant. Past that point:
   *
   * <pre>
   * if (!f.tryEnterDirect()) return CONTINUE;   // identical to bounce path
   * int st = this.b&lt;target&gt;(f);                 // bounded Java nesting
   * if (st == BLOCK) return BLOCK;              // park already zeroed depth: touch nothing
   * if (f.tryDirectReturn(st, returnInfo)) st = this.b&lt;return&gt;(f);
   * if (st == BLOCK) return BLOCK;              // same: touch nothing
   * f.leaveDirect();
   * return st;
   * </pre>
   *
   * <p>Any status other than a materialized {@code RETURN} (thunk {@code
   * ENTER}, {@code YIELD}, {@code RAISE}, {@code FAULT},
   * {@code DONE}, ...) propagates upward with the explicit stack intact, and
   * the dispatcher resumes from it, paired with {@code leaveDirect}.
   * {@code BLOCK} is the exception: {@link ghcjvm.rts.Fiber#park} already
   * reset {@code directDepth} to zero before linking, and the post-park
   * prohibition forbids touching {@code f} while unwinding, so a
   * {@code BLOCK} status returns immediately with no
   * {@code tryDirectReturn}/{@code leaveDirect} call. {@code directDepth} is
   * incremented across both the target and the return-block invocation, so
   * the number of active {@code b<label>} Java frames above the dispatcher
   * never exceeds {@link ghcjvm.rts.Fiber#MAX_DIRECT_DEPTH} plus one
   * (INV-STACK-004/005).
   */
  private void directCall(int targetLabel, List<Val> vals, Cont k, Method m) throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : saved) {
      Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
      }
    }
    for (Ident v : saved) {
      Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
      }
    }
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    // W11-1 scalar $direct: when the target has a scalar entry with matching
    // lanes, grant depth/fuel/inbox clearance BEFORE touching the registers,
    // then pass the values as JVM arguments (zero f.w[]/f.r[] stores, zero
    // f.next store, zero takeR nulling). The bounce lane materializes the
    // registers exactly like the legacy path. tryDirectReturn/leaveDirect
    // and both post-BLOCK immediate returns below are untouched.
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    boolean direct = targetLabel >= 0
        && targetLabel < blocks.size()
        && blocks.get(targetLabel).kind == Abi.FUNCTION
        && blocks.get(targetLabel).directCapable
        && nw == blocks.get(targetLabel).wordArgs
        && nr == blocks.get(targetLabel).refArgs;
    if (!direct) {
      writeArgs(vals, m);
      setNext(infoLoad(targetLabel), m);
    }
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect",
        MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_boolean));
    Label bounce = cb.newLabel();
    cb.ifeq(bounce);
    Local st = m.alloc(false);
    cb.aload(0);
    cb.aload(1);
    if (direct) {
      for (Val v : vals) {
        if (!v.ref()) {
          load(v, cb);
        }
      }
      for (Val v : vals) {
        if (v.ref()) {
          load(v, cb);
        }
      }
      cb.invokevirtual(thisClass, "b" + targetLabel + "$direct", directMt(nw, nr));
    } else {
      cb.invokevirtual(thisClass, "b" + targetLabel, MT_BLOCK);
    }
    cb.istore(st.slot());
    // P1 BLOCK isolation: park() already zeroed directDepth before linking,
    // and the post-park prohibition forbids touching f while unwinding, so a
    // BLOCK status returns immediately with no tryDirectReturn/leaveDirect.
    cb.iload(st.slot());
    cb.ldc(Abi.BLOCK);
    Label blockTarget = cb.newLabel();
    cb.if_icmpne(blockTarget);
    cb.iload(st.slot());
    cb.ireturn();
    cb.labelBinding(blockTarget);
    emitDirectReturnEpilogue(cb, st, returnLabel, results, k, m);
    cb.labelBinding(bounce);
    if (direct) {
      // Bounce lane: materialize the registers exactly like the legacy path.
      if (useOutliner(m)) {
        // Wave 19 Track 4: outline the cold bounce materialization into a
        // shared per-shape helper (see $direct budget notes above).
        String slowBounce = outliner.bounceHelper(nw, nr);
        cb.aload(1);
        infoLoad(targetLabel).accept(cb);
        for (Val v : vals) {
          if (!v.ref()) {
            load(v, cb);
          }
        }
        for (Val v : vals) {
          if (v.ref()) {
            load(v, cb);
          }
        }
        cb.invokestatic(thisClass, slowBounce,
            HotMethodOutliner.helperMt(nw, nr, true));
        cb.ireturn();
      } else {
        writeArgs(vals, m);
        setNext(infoLoad(targetLabel), m);
        cb.ldc(Abi.CONTINUE);
        cb.ireturn();
      }
    } else {
      cb.ldc(Abi.CONTINUE);
      cb.ireturn();
    }
  }

  /**
   * W12-4: whether a call's lanes fit a scalar {@code invokeDirect*}
   * trampoline. Counts word/reference lanes of the call values; shapes
   * outside {@link #RUN_DIRECT_SHAPES} keep the register path.
   */
  private static boolean importDirectShapeOk(List<Val> vals) {
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    return invokeDirectName(nw, nr) != null;
  }

  /**
   * W12-4: bounded direct-call accelerator for a non-tail,
   * exactly-saturated call to a cross-module {@code FUNCTION} entry. The
   * return frame, saved locals, and (on the bounce lane) the argument
   * registers plus {@code f.next} are materialized exactly as in {@link
   * #call}: no unique live Haskell state ever lives only in Java frames or
   * locals (INV-STACK-001/002/003), and stack decoding, GC tracing, and
   * exception unwinding see the identical explicit stack at every instant.
   * Past that point:
   *
   * <pre>
   * if (!f.tryEnterDirect()) return CONTINUE;   // identical to bounce path
   * int st = imports[idx].invokeDirect*(f, scalars);  // bounded Java nesting
   * if (st == BLOCK) return BLOCK;              // park already zeroed depth: touch nothing
   * if (f.tryDirectReturn(st, returnInfo)) st = this.b&lt;return&gt;(f);
   * if (st == BLOCK) return BLOCK;              // same: touch nothing
   * f.leaveDirect();
   * return st;
   * </pre>
   *
   * <p>The callee's own {@code Code.runDirect*} override switches into its
   * public {@code b<N>$direct} scalar method with zero register traffic;
   * when the callee has no scalar entry of that shape (hand-built Code,
   * wider lanes, substituted entry) the override delegates to {@code super},
   * which materializes the registers and runs the block exactly like the
   * bounce path. Tail cross-module calls intentionally keep the bounce
   * path: the dispatcher visit is their load-bearing safe point
   * (INV-RTS-002 async delivery, capability inbox, stack-limit checks).
   */
  private void directImportCall(Ident f, Closure callee, List<Val> vals, Cont k, Method m)
      throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : saved) {
      Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
      }
    }
    for (Ident v : saved) {
      Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
      }
    }
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    String invokeName = invokeDirectName(nw, nr);
    if (invokeName == null) {
      throw new Failure("cross-module direct call has no scalar shape for "
          + nw + " words, " + nr + " refs");
    }
    MethodTypeDesc invokeMt = invokeDirectMt(nw, nr);
    java.util.function.Consumer<CodeBuilder> target = importLoad(f, callee);
    // Wave 22B: when the imported target's static worker name is statically
    // known (the callee Ident already names a b<N>$worker), emit a direct
    // invokestatic to the target module's class (zero this.infos[] loads,
    // -XX:AOTCache-clean; Loader.checkDirectWorkers allowlists the shape).
    // Otherwise keep the ImportBootstrap ConstantCallSite for separate-JAR
    // $direct imports whose exact label index b<N> is not in this doc.
    String directWorker = directStaticWorkerName(f);
    // Only $direct/$sdirect workers share this path's (Fiber, lanes...)->int
    // shape; $pure/$pureRec/$unboxed/$jvmDirect have their own conventions
    // and keep the bootstrap/register path. The static target is always the
    // in-class $sdirect forwarder on the callee module's own class: an
    // instance $direct worker must never be called statically.
    if (directWorker != null && directWorker.endsWith("$direct")) {
      directWorker =
          directWorker.substring(0, directWorker.length() - "$direct".length()) + "$sdirect";
    } else if (directWorker != null && !directWorker.endsWith("$sdirect")) {
      directWorker = null;
    }
    // Wave 22B: real cross-JAR static linking. A plain Haskell symbol (the
    // 0-occurrence case for directStaticWorkerName) resolves through the
    // --cp worker index: the callee module's own manifest filed its
    // b<N>$sdirect forwarder at its compile time, so this compile can name
    // it. The target is always the in-class static forwarder
    // (condy-singleton delegate) on the callee module's own class: an
    // instance worker must never be called statically, so entries without
    // an $sdirect keep the ImportBootstrap ConstantCallSite below. The lane
    // descriptor must match exactly; anything else (unknown module,
    // arity/lane drift, non-public owner) falls back cleanly to
    // ImportBootstrap below.
    ClassDesc directWorkerClass = null;
    if (directWorker == null && !f.isLocal() && f.unit() != null && f.module() != null
        && f.name() != null) {
      CrossJarWorkers.Entry xe = CrossJarWorkers.resolve(f.unit(), f.module(), f.name());
      if (xe != null && xe.direct() != null && xe.directDesc() != null
          && xe.directDesc().equals(invokeMt.descriptorString())
          && xe.cls() != null && xe.cls().startsWith("hs/")) {
        directWorker = xe.direct();
        directWorkerClass = ClassDesc.ofInternalName(xe.cls());
      }
    }
    // W17-1/int: Reader-registered callers (2.0-draft .. 2.3-draft) link
    // cross-module $direct calls through per-callsite invokedynamic
    // ImportBootstrap (ADR 0012 §1c); hand-built callers keep the
    // Info.invokeDirect* path byte-identically (the site is null unless
    // ImportDirectLowering.isImportBootstrapDoc holds).
    java.lang.constant.DynamicCallSiteDesc importSite = directWorker != null
        ? null
        : ImportDirectLowering.importSite(doc, f, vals.size(), invokeMt);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect",
        MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_boolean));
    Label bounce = cb.newLabel();
    cb.ifeq(bounce);
    Local st = m.alloc(false);
    if (importSite == null && directWorker == null) {
      target.accept(cb);
    }
    cb.aload(1);
    for (Val v : vals) {
      if (!v.ref()) {
        load(v, cb);
      }
    }
    for (Val v : vals) {
      if (v.ref()) {
        load(v, cb);
      }
    }
    if (directWorker != null) {
      directStaticImport(cb,
          directWorkerClass != null
              ? directWorkerClass
              : ClassDesc.ofInternalName(classNameOf(f.unit(), f.module())),
          directWorker, invokeMt);
    } else if (importSite == null) {
      cb.invokevirtual(CD_INFO, invokeName, invokeMt);
    } else {
      cb.invokedynamic(importSite);
    }
    cb.istore(st.slot());
    // P1 BLOCK isolation (same contract as the same-module path): park()
    // already zeroed directDepth before linking, and the post-park
    // prohibition forbids touching f while unwinding.
    cb.iload(st.slot());
    cb.ldc(Abi.BLOCK);
    Label blockTarget = cb.newLabel();
    cb.if_icmpne(blockTarget);
    cb.iload(st.slot());
    cb.ireturn();
    cb.labelBinding(blockTarget);
    emitDirectReturnEpilogue(cb, st, returnLabel, results, k, m);
    cb.labelBinding(bounce);
    // Bounce lane: materialize the registers exactly like the legacy path.
    writeArgs(vals, m);
    setNext(target, m);
    cb.ldc(Abi.CONTINUE);
    cb.ireturn();
  }

  /**
   * W14-3: method type of a {@code b<N>$pure} worker entry: {@code (Fiber,
   * formals in order) -> long} for word results, {@code -> Object} for
   * reference results.
   *
   * <p>W19-1: lane-aware. Word lanes stay {@code long} (bit-lane ABI, so
   * cross-module callers built from the same helper can never disagree),
   * but {@code DOUBLE}/{@code FLOAT} lanes ride native {@code double} /
   * {@code float} inside these private workers: the descriptors are built
   * from the same reps on both the emission and the call sides, so they
   * agree by construction. The public {@code $direct} ABI is untouched
   * (every word lane a {@code long}), which is what keeps cross-module
   * callers free of {@code NoSuchMethodError}.
   *
   * <p>W20-4: a guarded leaf ({@code needsAbort}) takes a trailing {@code
   * int[1]} abort cell and the root callsite runs the eager path when the
   * flag is set (the same bailout contract as {@code $pureRec}, whose
   * trailing {@code int} depth plus {@code int[2]} cell stay unchanged).
   */
  static MethodTypeDesc pureMt(List<Rep> params, Rep result, boolean needsAbort) {
    List<ClassDesc> ps = new ArrayList<>();
    ps.add(CD_FIBER);
    for (Rep r : params) {
      ps.add(FloatLaneLowering.laneDesc(r));
    }
    if (needsAbort) {
      ps.add(CD_int.arrayType());
    }
    return MethodTypeDesc.of(FloatLaneLowering.laneDesc(result), ps.toArray(new ClassDesc[0]));
  }

  /**
   * W16-5a: method type of a {@code b<N>$pureRec} worker entry: {@code
   * (Fiber, formals in order, int depth, int[] abort) -> long} for word
   * results, {@code -> Object} for reference results. The depth countdown
   * bounds Java-frame nesting; the shared abort cell carries the bailout
   * flag (slot 0) and the total-step counter (slot 1).
   *
   * <p>W19-1: lane-aware like {@link #pureMt}; see that method for the ABI
   * argument.
   */
  static MethodTypeDesc pureRecMt(List<Rep> params, Rep result) {
    List<ClassDesc> ps = new ArrayList<>();
    ps.add(CD_FIBER);
    for (Rep r : params) {
      ps.add(FloatLaneLowering.laneDesc(r));
    }
    ps.add(CD_int);
    ps.add(CD_int.arrayType());
    return MethodTypeDesc.of(FloatLaneLowering.laneDesc(result), ps.toArray(new ClassDesc[0]));
  }

  /**
   * W23: method type of a {@code b<N>$unboxed} worker entry: {@code
   * (Fiber, formals in order[, int[1]]) -> UnboxedRet$<Carrier>}. The
   * carrier class is the verdict's shape (see {@link
   * PureWorkerLowering#carrierClassFor}); the null bounce needs no
   * sentinel type, so it stays verifier-clean for every shape. A guarded
   * leaf takes the same trailing {@code int[1]} abort cell as {@code
   * $pure}. The method is {@code public} (unlike the private {@code $pure}
   * workers) so cross-module {@code ImportBootstrap} linkage can resolve
   * it through {@code MethodHandles.publicLookup}, exactly like {@code
   * $direct}.
   */
  static MethodTypeDesc unboxedMt(List<Rep> params, List<Rep> lanes, boolean needsAbort) {
    ClassDesc carrier = PureWorkerLowering.carrierClassFor(lanes);
    if (carrier == null) {
      throw new IllegalArgumentException("no carrier for lanes " + lanes);
    }
    List<ClassDesc> ps = new ArrayList<>();
    ps.add(CD_FIBER);
    for (Rep r : params) {
      ps.add(FloatLaneLowering.laneDesc(r));
    }
    if (needsAbort) {
      ps.add(CD_int.arrayType());
    }
    return MethodTypeDesc.of(carrier, ps.toArray(new ClassDesc[0]));
  }

  /**
   * W23: method type of a recursive multi-result worker (a {@code $pureRec}
   * method with a carrier return): {@code (Fiber, formals in order, int
   * depth, int[] abort) -> UnboxedRet$<Carrier>}. Public like {@code
   * $unboxed} so cross-module linkage resolves it.
   */
  static MethodTypeDesc pureRecCarrierMt(List<Rep> params, List<Rep> lanes) {
    ClassDesc carrier = PureWorkerLowering.carrierClassFor(lanes);
    if (carrier == null) {
      throw new IllegalArgumentException("no carrier for lanes " + lanes);
    }
    List<ClassDesc> ps = new ArrayList<>();
    ps.add(CD_FIBER);
    for (Rep r : params) {
      ps.add(FloatLaneLowering.laneDesc(r));
    }
    ps.add(CD_int);
    ps.add(CD_int.arrayType());
    return MethodTypeDesc.of(carrier, ps.toArray(new ClassDesc[0]));
  }

  /**
   * W23: native lane descriptor of one carrier lane for mainline
   * extraction: word lanes ride {@code long}, doubles ride {@code double}
   * at the worker boundary (converted to raw bits once, like {@link
   * #storePureResult}), refs ride {@code Object}.
   */
  static ClassDesc carrierLaneDesc(Rep lane) {
    if (lane == null || lane.isVoid()) {
      throw new IllegalArgumentException("no carrier lane for " + lane);
    }
    return switch (lane.kind()) {
      case DOUBLE -> java.lang.constant.ConstantDescs.CD_double;
      case LIFTED, UNLIFTED -> CD_Object;
      default -> CD_long;
    };
  }

  /**
   * W23: the invocation name of a cross-module {@code $unboxed} site,
   * mirroring {@link ImportDirectLowering#importSite}: observational only,
   * the callee coordinates ride the four static bootstrap arguments.
   */
  static final String UNBOXED_SITE_NAME = "runUnboxed";

  /**
   * W14-3: raw {@code $pure} formal lanes of a signature-fitting closure.
   * Only called for verdict-qualified entries, so every formal has exactly
   * one non-void rep.
   */
  private static List<Rep> pureParamsOf(Closure cl) {
    List<Rep> params = new ArrayList<>();
    for (Binder a : cl.args()) {
      if (PureWorkerLowering.isVoidBinder(a)) {
        continue;
      }
      params.add(a.reps().get(0));
    }
    return List.copyOf(params);
  }

  /**
   * W23: whether a {@code $direct}-capable multi-result closure may take a
   * {@code $direct}-backed {@code $unboxed} sibling: at most 8 non-void
   * formals, each a {@code long}/{@code Object} lane (the {@code
   * ImportBootstrap} lane gate, so the sibling stays cross-module-linkable).
   */
  private static boolean directUnboxedFormalsOk(Closure cl) {
    int n = 0;
    for (Binder a : cl.args()) {
      if (PureWorkerLowering.isVoidBinder(a)) {
        continue;
      }
      if (a.reps() == null || a.reps().size() != 1 || a.reps().get(0).isVoid()) {
        return false;
      }
      if (!PureWorkerLowering.importFormalOk(a.reps().get(0))) {
        return false;
      }
      n++;
      if (n > 8) {
        return false;
      }
    }
    return true;
  }

  /**
   * W19-1: the single non-void result rep of a verdict-qualified closure
   * (pureSig guarantees exactly one). Feeds the lane-aware {@code $pure} /
   * {@code $pureRec} descriptors.
   */
  private static Rep singleValueRep(Closure cl) {
    if (cl.typeReps() == null) {
      return null;
    }
    Rep out = null;
    for (Rep r : cl.typeReps()) {
      if (r.isVoid()) {
        continue;
      }
      if (out != null) {
        return null;
      }
      out = r;
    }
    return out;
  }

  /**
   * W14-3: attach the {@code $pure} worker body for a pure-stack leaf whose
   * signature fits the raw convention. Skipped for substituted entries (the
   * worker/plan lane owns the body) and for thunk-kind bindings (their
   * closures are not in the FUNCTION fixpoint, so no verdict exists).
   */
  private void emitPureEntry(Ident fn, Closure cl, BlockSpec spec) {
    PureWorkerLowering.Verdict v =
        pureVerdicts.getOrDefault(fn.key(), PureWorkerLowering.Verdict.NONE);
    if (v.leaf() && v.pureSig() && pureCalled.contains(fn.key())) {
      spec.pureParams = pureParamsOf(cl);
      spec.pureWordResult = v.wordResult();
      spec.pureResult = singleValueRep(cl);
      spec.pureNeedsAbort = v.pureGuarded();
      spec.pureBody = cb -> guarded(() -> {
        Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
        m.callerKey = fn.key();
        int s = 2;
        for (Binder a : cl.args()) {
          if (isVoidFormal(a)) {
            continue;
          }
          Local p = new Local(s, a.reps().get(0).isRef());
          // W19-1: native lane widths (FLOAT takes one slot; refs one; all
          // other lanes two) so FP formals land on correctly spaced slots.
          s += FloatLaneLowering.slotSize(a.reps().get(0));
          m.locals.put(a.id().key(), p);
          m.repEnv.put(a.id().key(), a.reps().get(0));
        }
        // W20-4: a guarded leaf binds its trailing int[1] abort cell after
        // the value formals (word lanes take two slots, refs and the cell
        // take one each).
        Local guardFlag = null;
        if (v.pureGuarded()) {
          guardFlag = new Local(s, true);
          s += 1;
        }
        m.next = s;
        PureWorkerLowering.emitPure(m, cl, pureCtx(), v.wordResult(), guardFlag);
      });
    }
    // W16-5a: attach the $pureRec worker body for an emitted SCC member.
    // The formals stay mutable for self-tail loop-back; depth, abort-cell,
    // and quantum-scratch locals follow them (slot 1 is still the fiber, so
    // constructor charge paths keep working).
    if (v.pureRec() && v.multi() == null) {
      spec.pureRecParams = pureParamsOf(cl);
      spec.pureRecWordResult = v.wordResult();
      spec.pureRecResult = singleValueRep(cl);
      spec.pureRecBody = cb -> guarded(() -> {
        Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
        m.callerKey = fn.key();
        int s = 2;
        List<Rep> formalReps = new ArrayList<>();
        List<Local> formals = new ArrayList<>();
        for (Binder a : cl.args()) {
          if (isVoidFormal(a)) {
            continue;
          }
          Local p = new Local(s, a.reps().get(0).isRef());
          // W19-1: native lane widths, as in the $pure formal loop above.
          s += FloatLaneLowering.slotSize(a.reps().get(0));
          m.locals.put(a.id().key(), p);
          m.repEnv.put(a.id().key(), a.reps().get(0));
          formalReps.add(a.reps().get(0));
          formals.add(p);
        }
        // W16-5a: the $pureRec tail params are single-slot (int depth,
        // int[] abort), unlike word-lane locals which take two slots.
        Local depth = new Local(s, false);
        s += 1;
        Local flag = new Local(s, true);
        s += 1;
        Local tmp = new Local(s, false);
        s += 1;
        m.next = s;
        PureWorkerLowering.emitPureRec(m, cl, pureCtx(),
            new PureWorkerLowering.RecInfo(fn.key(), List.copyOf(formalReps), List.copyOf(formals),
                depth, flag, tmp, v.wordResult(), singleValueRep(cl)));
      });
    }
    // W23: attach the $unboxed worker body for an emitted multi leaf (the
    // dedicated sibling; guarded leaves thread a trailing int[1] cell like
    // $pure). Recursive multi members reuse the $pureRec name with a
    // carrier return (attached below).
    if (v.unboxed() && unboxedEmitted(fn.key())) {
      spec.pureUnboxedParams = pureParamsOf(cl);
      spec.pureUnboxedLanes = List.copyOf(v.multi());
      spec.pureUnboxedNeedsAbort = v.pureGuarded();
      List<Rep> lanes = spec.pureUnboxedLanes;
      boolean needsAbort = spec.pureUnboxedNeedsAbort;
      spec.pureUnboxedBody = cb -> guarded(() -> {
        Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
        int s = 2;
        for (Binder a : cl.args()) {
          if (isVoidFormal(a)) {
            continue;
          }
          Local p = new Local(s, a.reps().get(0).isRef());
          s += FloatLaneLowering.slotSize(a.reps().get(0));
          m.locals.put(a.id().key(), p);
          m.repEnv.put(a.id().key(), a.reps().get(0));
        }
        Local guardFlag = null;
        if (needsAbort) {
          guardFlag = new Local(s, true);
          s += 1;
        }
        m.next = s;
        PureWorkerLowering.emitUnboxed(m, cl, pureCtx(), lanes, guardFlag);
      });
    }
    // W23: attach the carrier $pureRec body for an emitted recursive
    // multi member (same linkage as single $pureRec, carrier return).
    if (v.pureRec() && v.multi() != null) {
      spec.pureRecParams = pureParamsOf(cl);
      spec.pureRecMultiLanes = List.copyOf(v.multi());
      List<Rep> lanes = spec.pureRecMultiLanes;
      spec.pureRecBody = cb -> guarded(() -> {
        Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
        int s = 2;
        List<Rep> formalReps = new ArrayList<>();
        List<Local> formals = new ArrayList<>();
        for (Binder a : cl.args()) {
          if (isVoidFormal(a)) {
            continue;
          }
          Local p = new Local(s, a.reps().get(0).isRef());
          s += FloatLaneLowering.slotSize(a.reps().get(0));
          m.locals.put(a.id().key(), p);
          m.repEnv.put(a.id().key(), a.reps().get(0));
          formalReps.add(a.reps().get(0));
          formals.add(p);
        }
        Local depth = new Local(s, false);
        s += 1;
        Local flag = new Local(s, true);
        s += 1;
        Local tmp = new Local(s, false);
        s += 1;
        m.next = s;
        PureWorkerLowering.emitPureRecMulti(m, cl, pureCtx(),
            new PureWorkerLowering.RecInfo(fn.key(), List.copyOf(formalReps), List.copyOf(formals),
                depth, flag, tmp, false, null),
            lanes);
      });
    }
    // W23: $direct-backed $unboxed sibling body (signature pre-populated
    // above for callers ordered before the callee). Attached here in the
    // second pass; the wrapper invokes b<label>$direct and builds the
    // carrier from the banks on RETURN.
    if (spec.pureUnboxedBody == null && spec.directUnboxedBody
        && spec.pureUnboxedParams != null && spec.pureUnboxedLanes != null
        && !v.unboxed() && !(v.pureRec() && v.multi() != null)
        && !noUnboxedSpeculation()) {
      Integer lab = entryLabel.get(fn.key());
      List<Rep> dParams = spec.pureUnboxedParams;
      List<Rep> dLanes = spec.pureUnboxedLanes;
      if (lab != null) {
        final int labF = lab;
        spec.pureUnboxedBody = cb -> guarded(
            () -> emitDirectUnboxedWrapper(cb, labF, cl, dParams, dLanes));
      }
    }
  }

  /**
   * W23: emit the body of a {@code $direct}-backed {@code $unboxed} sibling:
   * invoke {@code b<label>$direct} with words-then-refs JVM argument order,
   * bounce (null plus {@code f.unboxedStatus}) on any non-{@code RETURN}
   * status, else build the pure-{@code <init>} carrier from the register
   * banks. Reference lanes transfer via {@code takeR} (no stale roots);
   * double lanes convert from raw word bits. The cold bounce stores through
   * the shared {@code unboxedBounce} helper so the hot path stays small
   * enough for C2 to inline both this wrapper and the {@code $direct} body
   * and scalar-replace the carrier.
   */
  private void emitDirectUnboxedWrapper(CodeBuilder cb, int lab, Closure cl,
      List<Rep> params, List<Rep> lanes) throws Failure {
    BlockSpec target = blocks.get(lab);
    int nw = target.directWords;
    int nr = target.directRefs;
    Method m = new Method(cb, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
    int s = 2;
    List<Local> wordFormals = new ArrayList<>();
    List<Local> refFormals = new ArrayList<>();
    List<Binder> formals = new ArrayList<>();
    for (Binder a : cl.args()) {
      if (isVoidFormal(a)) {
        continue;
      }
      formals.add(a);
    }
    if (formals.size() != params.size()) {
      throw new Failure("direct-backed $unboxed: formal/lane mismatch");
    }
    ClassDesc carrierForCheck = PureWorkerLowering.carrierClassFor(lanes);
    if (carrierForCheck == null) {
      throw new Failure("direct-backed $unboxed: no carrier for lanes");
    }
    for (int i = 0; i < formals.size(); i++) {
      Rep r = params.get(i);
      Local p = new Local(s, r.isRef());
      s += FloatLaneLowering.slotSize(r);
      m.locals.put(formals.get(i).id().key(), p);
      m.repEnv.put(formals.get(i).id().key(), r);
      if (r.isRef()) {
        refFormals.add(p);
      } else {
        wordFormals.add(p);
      }
    }
    if (wordFormals.size() + refFormals.size() != params.size()
        || wordFormals.size() != nw || refFormals.size() != nr) {
      throw new Failure("direct-backed $unboxed: lane/shape mismatch");
    }
    m.next = s;
    Local st = m.alloc(false);
    cb.aload(0);
    cb.aload(1);
    for (Local w : wordFormals) {
      cb.lload(w.slot());
    }
    for (Local r : refFormals) {
      cb.aload(r.slot());
    }
    cb.invokevirtual(thisClass, "b" + lab + "$direct", directMt(nw, nr));
    cb.istore(st.slot());
    cb.iload(st.slot());
    cb.ldc(Abi.RETURN);
    Label ok = cb.newLabel();
    cb.if_icmpeq(ok);
    cb.aload(0);
    cb.aload(1);
    cb.iload(st.slot());
    cb.invokevirtual(thisClass, "unboxedBounce",
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.UnboxedRet"), CD_FIBER, CD_int));
    // The shared helper returns the base carrier type (always null here);
    // narrow to the declared sibling carrier so the method verifies.
    cb.checkcast(carrierForCheck);
    cb.areturn();
    cb.labelBinding(ok);
    ClassDesc carrier = PureWorkerLowering.carrierClassFor(lanes);
    if (carrier == null) {
      throw new Failure("direct-backed $unboxed: no carrier for lanes");
    }
    cb.new_(carrier);
    cb.dup();
    List<ClassDesc> ctor = new ArrayList<>();
    int wi = 0;
    int ri = 0;
    for (Rep lane : lanes) {
      if (lane.isRef()) {
        cb.aload(1);
        cb.ldc(ri++);
        cb.invokevirtual(CD_FIBER, "takeR", MethodTypeDesc.of(CD_Object, CD_int));
        ctor.add(CD_Object);
      } else if (lane.kind() == Rep.Kind.DOUBLE) {
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_long.arrayType());
        cb.ldc(wi++);
        cb.laload();
        cb.invokestatic(ClassDesc.of("java.lang.Double"), "longBitsToDouble",
            MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_double, CD_long));
        ctor.add(java.lang.constant.ConstantDescs.CD_double);
      } else {
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_long.arrayType());
        cb.ldc(wi++);
        cb.laload();
        ctor.add(CD_long);
      }
    }
    cb.invokespecial(carrier, "<init>",
        MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_void, ctor.toArray(new ClassDesc[0])));
    cb.areturn();
  }

  /** W14-3: constructor metadata and table allocation for {@code $pure} emission. */
  private PureWorkerLowering.Ctx pureCtx() {
    return new PureWorkerLowering.Ctx() {
      @Override
      public ClassDesc thisClass() {
        return Codegen.this.thisClass;
      }

      @Override
      public int consIndex(String key) {
        return cons.computeIfAbsent(key, x -> cons.size());
      }

      @Override
      public int conTag(String key) throws Failure {
        Constructor kc = doc.constructors().get(key);
        if (kc == null) {
          throw new Failure("pure worker: unknown constructor " + key);
        }
        return kc.tag();
      }

      @Override
      public List<Rep> conFields(String key) throws Failure {
        Constructor kc = doc.constructors().get(key);
        if (kc == null || kc.fieldReps() == null) {
          throw new Failure("pure worker: unknown constructor " + key);
        }
        return kc.fieldReps();
      }

      @Override
      public PureWorkerLowering.RecTarget recTarget(String key) {
        PureWorkerLowering.Verdict tv =
            pureVerdicts.getOrDefault(key, PureWorkerLowering.Verdict.NONE);
        Integer lab = entryLabel.get(key);
        if (lab == null) {
          return null;
        }
        BlockSpec ts = blocks.get(lab);
        if (tv.pureRec() && ts.pureRecParams != null && ts.pureRecResult != null
            && !pureBlocked.contains(key)) {
          return new PureWorkerLowering.RecTarget(
              lab, ts.pureRecParams, ts.pureRecWordResult, ts.pureRecResult, true, false);
        }
        if (tv.leaf() && tv.pureSig() && ts.pureParams != null && ts.pureResult != null
            && !pureBlocked.contains(key) && pureCalled.contains(key)) {
          return new PureWorkerLowering.RecTarget(
              lab, ts.pureParams, ts.pureWordResult, ts.pureResult, false,
              tv.pureGuarded() && ts.pureNeedsAbort);
        }
        return null;
      }

      @Override
      public PureWorkerLowering.UnboxedTarget unboxedTarget(String key) {
        PureWorkerLowering.Verdict tv =
            pureVerdicts.getOrDefault(key, PureWorkerLowering.Verdict.NONE);
        if (tv.multi() == null || pureBlocked.contains(key)) {
          return null;
        }
        Integer lab = entryLabel.get(key);
        if (lab == null) {
          return null;
        }
        BlockSpec ts = blocks.get(lab);
        // W23: the sibling fields own the gate (a pure leaf or a
        // $direct-backed wrapper, which carries no pure verdict).
        // Exported functions count as called on ImportBootstrap documents.
        if (ts.pureUnboxedParams != null && ts.pureUnboxedLanes != null
            && unboxedEmitted(key)) {
          return new PureWorkerLowering.UnboxedTarget(
              lab, ts.pureUnboxedParams, ts.pureUnboxedLanes, false,
              tv.pureGuarded() && ts.pureUnboxedNeedsAbort);
        }
        if (tv.pureRec() && ts.pureRecParams != null && ts.pureRecMultiLanes != null) {
          return new PureWorkerLowering.UnboxedTarget(
              lab, ts.pureRecParams, ts.pureRecMultiLanes, true, false);
        }
        return null;
      }
    };
  }

  /**
   * W14-3: emit the explicit-frame push sequence (saved words, saved refs,
   * return {@code Info}) shared by the lazy-frame slow paths. Identical to
   * the eager {@code directCall} prologue; the fast path skips it entirely
   * and the slow path runs it only when the status cannot continue inline.
   */
  private void emitPushFrame(List<Ident> saved, int returnLabel, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    for (Ident v : saved) {
      Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
      }
    }
    for (Ident v : saved) {
      Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
      }
    }
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
  }

  /**
   * W14-3: extra frame-budget check for inlined continuations. The eager path
   * fits the continuation once (in its return block); the lazy fast path
   * inlines it a second time at the call site, so the continuation must fit
   * twice over. Failing sites keep the eager path.
   */
  private boolean shadowDoubleFit(Cont k, Method m) throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int base = 2 + 2 * saved.size() + 2 * results.size();
    return contSlotUpperBound(k, DIRECT_CALL_MAX_LOCALS - 2 * base) >= 0;
  }

  /**
   * W23: whether a case dispatches on a produced unboxed tuple: exactly one
   * {@code data} alternative (the multi shape the JSTG frontend emits for
   * {@code case f args of (# x, y #) -> ...}). Only consulted by the
   * case-of-call interception; every other case keeps its path.
   */
  private static boolean isMultiScrutiny(CaseE c) {
    return c != null && c.altType() != null && "multi".equals(c.altType().t())
        && c.alts() != null && c.alts().size() == 1
        && "data".equals(c.alts().get(0).c());
  }

  /**
   * W23: whether a multi continuation's binder reps (void lanes filtered)
   * land on a declared carrier shape. Both sides canonicalize through the
   * one carrier table, so kind spellings that share a lane class (e.g.
   * {@code INT} vs {@code WORD} binders against a word lane) agree while
   * shape mismatches keep the eager path, fail-closed.
   */
  private static boolean callShapeMatches(List<Rep> results, List<Rep> decl) {
    if (results == null || decl == null) {
      return false;
    }
    List<Rep> got = new ArrayList<>();
    for (Rep r : results) {
      if (!r.isVoid()) {
        got.add(r);
      }
    }
    PureWorkerLowering.CarrierShape have = PureWorkerLowering.carrierShapeFor(got);
    PureWorkerLowering.CarrierShape want = PureWorkerLowering.carrierShapeFor(decl);
    return have != null && have.equals(want);
  }

  /**
   * W23: whether a cross-module case-of-call may link the {@code $unboxed}
   * sibling. The indy site descriptor carries {@code long}/{@code Object}
   * lanes only (the {@code ImportBootstrap} lane gate), so float-lane
   * formals keep the eager path; the result must be an admitted carrier
   * shape and the actuals must match the declared formal ref-ness.
   * Recursive members are not excluded: when the callee exposes no
   * compatible {@code $unboxed} entry, link-time falls back to the eager
   * trampoline, still correct.
   */
  private static boolean importUnboxedShapeOk(Closure callee, List<Val> vals) {
    if (callee.args() == null) {
      return false;
    }
    List<Rep> formals = new ArrayList<>();
    for (Binder b : callee.args()) {
      if (isVoidFormal(b)) {
        continue;
      }
      if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
        return false;
      }
      Rep r = b.reps().get(0);
      if (!PureWorkerLowering.importFormalOk(r)) {
        return false;
      }
      formals.add(r);
    }
    if (PureWorkerLowering.multiResult(callee) == null) {
      return false;
    }
    if (!rawLanesMatch(vals, formals)) {
      return false;
    }
    // The eager trampoline only exists for the scalar lane table (the
    // link-time fallback for callees without a compiled $unboxed entry);
    // anything else keeps the eager path. Mirrors importDirectShapeOk.
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    return invokeDirectName(nw, nr) != null;
  }

  /**
   * W23: non-void formal reps of a call target, skipping zero-width
   * formals exactly like the actuals construction at the call site.
   */
  private static List<Rep> callFormals(Closure callee) {
    List<Rep> formals = new ArrayList<>();
    for (Binder b : callee.args()) {
      if (isVoidFormal(b)) {
        continue;
      }
      formals.add(b.reps().get(0));
    }
    return List.copyOf(formals);
  }

  /**
   * W23: extract carrier lanes into mainline values for a multi
   * continuation. The multi alternative's binders are consumed
   * positionally (void binders skipped, mirroring {@code
   * bindAndDispatch}); double lanes convert to raw bits once, word lanes
   * ride {@code long}, refs ride {@code Object}. The carrier temp is the
   * only new local, so nested multi calls compose with zero Capability
   * scratch.
   */
  private List<Val> extractCarrier(CodeBuilder cb, Method m, List<Rep> lanes, Cont k)
      throws Failure {
    if (!(k instanceof Scrut s) || !isMultiScrutiny(s.caseE())) {
      throw new Failure("unboxed worker: bad multi continuation");
    }
    Alt alt = s.caseE().alts().get(s.caseE().alts().size() - 1);
    ClassDesc carrier = PureWorkerLowering.carrierClassFor(lanes);
    if (carrier == null || alt.binders() == null) {
      throw new Failure("unboxed worker: no carrier for lanes");
    }
    Local car = m.alloc(true);
    cb.astore(car.slot());
    List<Val> out = new ArrayList<>();
    int wi = 0;
    int di = 0;
    int ri = 0;
    int bi = 0;
    for (Binder b : alt.binders()) {
      if (isVoidFormal(b)) {
        continue;
      }
      if (bi >= lanes.size()) {
        throw new Failure("unboxed worker: binder/lane mismatch");
      }
      Rep lane = lanes.get(bi++);
      cb.aload(car.slot());
      PureWorkerLowering.UnboxedLane ul = PureWorkerLowering.carrierLane(lane);
      if (ul == PureWorkerLowering.UnboxedLane.WORD) {
        cb.getfield(carrier, "w" + wi++, CD_long);
      } else if (ul == PureWorkerLowering.UnboxedLane.DOUBLE) {
        cb.getfield(carrier, "d" + di++, carrierLaneDesc(lane));
        FloatLaneLowering.emitDoubleToLongBits(cb);
      } else if (ul == PureWorkerLowering.UnboxedLane.REF) {
        cb.getfield(carrier, "r" + ri++, CD_Object);
      } else {
        throw new Failure("unboxed worker: bad carrier lane");
      }
      Local l = m.alloc(ul == PureWorkerLowering.UnboxedLane.REF);
      store(l, cb);
      out.add(new Val(l, null));
    }
    if (bi != lanes.size()) {
      throw new Failure("unboxed worker: binder/lane mismatch");
    }
    return List.copyOf(out);
  }

  /**
   * W23: non-tail case-of-call to a multi leaf. The caller reserves its
   * frame (stack-limit check only; nothing is written), and while {@code
   * SP_NO_PROMPTS} holds the callee runs as a {@code $unboxed} invoke with
   * zero register traffic: a null bounce runs the eager path, a carrier
   * extracts into the multi continuation. The standard {@code $direct}
   * wrapper entrypoint is untouched, so unknown callers keep the universal
   * return ABI.
   */
  private void unboxedLeafCall(int targetLabel, List<Val> vals, Cont k, Method m) throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    BlockSpec target = blocks.get(targetLabel);
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    Label eager = cb.newLabel();
    cb.invokestatic(CD_INFO, "isNoPrompts", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.ldc(1L);
    cb.lcmp();
    Label fuelOk = cb.newLabel();
    cb.ifgt(fuelOk);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.goto_(eager);
    cb.labelBinding(fuelOk);
    boolean directBacked = target.directUnboxedBody;
    if (directBacked) {
      // W23: $direct-backed siblings may suspend with stack effects, so the
      // caller frame is pushed BEFORE the speculative invoke (exactly the
      // directCall layout: words, refs, return Info). On a null bounce the
      // explicit stack already holds the caller frame below any callee
      // frames, so the recovered status simply propagates.
      emitPushFrame(saved, returnLabel, m);
    }
    // W23: clear any stale bounce status: a null return with a zero status
    // is a retryable pure bounce (re-run eager); a nonzero status was
    // stored by the callee and propagates without re-execution.
    cb.aload(1);
    cb.ldc(0);
    cb.putfield(CD_FIBER, "unboxedStatus", CD_int);
    cb.aload(0);
    cb.aload(1);
    loadPureArgs(vals, target.pureUnboxedParams, m);
    Local abortCell = null;
    if (target.pureUnboxedNeedsAbort) {
      // W20-4, carrier flavor: a guarded leaf's zero divisor sets this
      // cell and returns null; the root site runs the eager path on it.
      cb.ldc(1);
      cb.newarray(java.lang.classfile.TypeKind.INT);
      cb.dup();
      abortCell = m.alloc(true);
      cb.astore(abortCell.slot());
    }
    cb.invokevirtual(thisClass, "b" + targetLabel + "$unboxed",
        unboxedMt(target.pureUnboxedParams, target.pureUnboxedLanes,
            target.pureUnboxedNeedsAbort));
    Label present = cb.newLabel();
    cb.dup();
    cb.ifnonnull(present);
    cb.pop();
    if (!directBacked) {
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
      cb.goto_(eager);
    } else {
      // W23: uniform slow path for a $direct-backed bounce. Recover the
      // $direct status the wrapper stored; the frames are already stacked,
      // so it propagates (park() already zeroed the grant depth on BLOCK,
      // every other status releases the grant first).
      Local st = new Local(m.next, false);
      m.next += 1;
      cb.aload(1);
      cb.getfield(CD_FIBER, "unboxedStatus", CD_int);
      cb.istore(st.slot());
      cb.iload(st.slot());
      cb.ldc(Abi.BLOCK);
      Label notBlock = cb.newLabel();
      cb.if_icmpne(notBlock);
      cb.iload(st.slot());
      cb.ireturn();
      cb.labelBinding(notBlock);
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
      cb.iload(st.slot());
      cb.ireturn();
    }
    cb.labelBinding(present);
    if (!directBacked) {
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
      List<Val> laneVals = extractCarrier(cb, m, target.pureUnboxedLanes, k);
      if (abortCell != null) {
        cb.aload(abortCell.slot());
        cb.ldc(0);
        cb.iaload();
        cb.ifne(eager);
      }
      deliver(laneVals, k, m);
      cb.labelBinding(eager);
      call(vals, infoLoad(targetLabel), k, m);
      return;
    }
    // W23: $direct-backed hot path. Pop the pushed caller frame, release
    // the grant, and deliver the scalar-replaced carrier inline.
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "popFrame", MethodTypeDesc.of(CD_void, CD_INFO));
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    List<Val> laneVals = extractCarrier(cb, m, target.pureUnboxedLanes, k);
    deliver(laneVals, k, m);
    cb.labelBinding(eager);
    call(vals, infoLoad(targetLabel), k, m);
  }

  /**
   * W23: non-tail case-of-call to a recursive multi member. Same frame and
   * grant discipline as {@code pureRecCall} (fresh depth budget plus a
   * shared step counter); the invoke returns the carrier instead of a raw
   * lane, so a null bounce or a set abort flag runs the eager path and a
   * carrier extracts into the multi continuation.
   */
  private void unboxedRecCall(int targetLabel, List<Val> vals, Cont k, Method m) throws Failure {
    if (noUnboxedSpeculation()) {
      call(vals, infoLoad(targetLabel), k, m);
      return;
    }
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    CodeBuilder cb = m.cb;
    BlockSpec target = blocks.get(targetLabel);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    Label eager = cb.newLabel();
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    cb.invokestatic(CD_INFO, "isNoPrompts", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.ldc((long) PureWorkerLowering.PURE_MIN_FUEL);
    cb.lcmp();
    Label fuelOk = cb.newLabel();
    cb.ifge(fuelOk);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.goto_(eager);
    cb.labelBinding(fuelOk);
    Local ab = m.alloc(true);
    cb.ldc(2);
    cb.newarray(java.lang.classfile.TypeKind.INT);
    cb.astore(ab.slot());
    cb.aload(0);
    cb.aload(1);
    loadPureArgs(vals, target.pureRecParams, m);
    cb.ldc(PureWorkerLowering.MAX_PURE_DEPTH);
    cb.aload(ab.slot());
    cb.invokevirtual(thisClass, "b" + targetLabel + "$pureRec",
        pureRecCarrierMt(target.pureRecParams, target.pureRecMultiLanes));
    Label present = cb.newLabel();
    cb.dup();
    cb.ifnonnull(present);
    cb.pop();
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.goto_(eager);
    cb.labelBinding(present);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    List<Val> laneVals = extractCarrier(cb, m, target.pureRecMultiLanes, k);
    // The abort check runs after the extract with an empty operand stack:
    // the carrier is already consumed into locals, so the abort-taken edge
    // merges at eager: cleanly. Checking above the extract would carry the
    // live carrier into the merge and fail verification (same discipline
    // as the leaf call's guarded abort check).
    cb.aload(ab.slot());
    cb.ldc(0);
    cb.iaload();
    cb.ifne(eager);
    deliver(laneVals, k, m);
    cb.labelBinding(eager);
    call(vals, infoLoad(targetLabel), k, m);
  }

  /**
   * W23: cross-module case-of-call to a multi-result callee. Links the
   * {@code $unboxed} sibling through {@code ImportBootstrap} with an
   * exact-typed site {@code (Fiber, formals..) -> UnboxedRet$<Carrier>};
   * link-time resolves a bound worker handle or falls back to the eager
   * trampoline (still correct for callees compiled without Wave 23 or for
   * guarded callees, whose {@code int[1]} cell the importer cannot know).
   * A null bounce runs the legacy cross-module path, so every status the
   * eager path can produce still propagates.
   */
  private void unboxedImportCall(Ident f, Closure callee, List<Val> vals, Cont k, Method m)
      throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    List<Rep> formals = callFormals(callee);
    List<Rep> lanes = PureWorkerLowering.multiResult(callee);
    if (lanes == null || !rawLanesMatch(vals, formals)) {
      call(vals, importLoad(f, callee), k, m);
      return;
    }
    DynamicCallSiteDesc importSite = ImportDirectLowering.importSiteUnboxed(
        doc, f, vals.size(), unboxedMt(formals, lanes, false));
    if (importSite == null) {
      call(vals, importLoad(f, callee), k, m);
      return;
    }
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    Label eager = cb.newLabel();
    cb.invokestatic(CD_INFO, "isNoPrompts", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.ldc(1L);
    cb.lcmp();
    Label fuelOk = cb.newLabel();
    cb.ifgt(fuelOk);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.goto_(eager);
    cb.labelBinding(fuelOk);
    // W23: the callee's sibling flavor is unknown statically (a pure leaf
    // or a $direct-backed wrapper), and a $direct-backed bounce may carry
    // stack effects, so the caller frame is pushed BEFORE the speculative
    // indy (the directCall layout). A null bounce then propagates the
    // stored status with the frames already stacked; only a zero status
    // (a retryable pure bounce, or a fallback that never ran) re-runs
    // eager.
    emitPushFrame(saved, returnLabel, m);
    cb.aload(1);
    cb.ldc(0);
    cb.putfield(CD_FIBER, "unboxedStatus", CD_int);
    cb.aload(1);
    loadPureArgs(vals, formals, m);
    cb.invokedynamic(importSite);
    Label present = cb.newLabel();
    cb.dup();
    cb.ifnonnull(present);
    cb.pop();
    Local st = new Local(m.next, false);
    m.next += 1;
    cb.aload(1);
    cb.getfield(CD_FIBER, "unboxedStatus", CD_int);
    cb.istore(st.slot());
    cb.iload(st.slot());
    cb.ldc(0);
    Label retry = cb.newLabel();
    cb.if_icmpeq(retry);
    cb.iload(st.slot());
    cb.ldc(Abi.BLOCK);
    Label notBlock = cb.newLabel();
    cb.if_icmpne(notBlock);
    cb.iload(st.slot());
    cb.ireturn();
    cb.labelBinding(notBlock);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.iload(st.slot());
    cb.ireturn();
    cb.labelBinding(retry);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.goto_(eager);
    cb.labelBinding(present);
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "popFrame", MethodTypeDesc.of(CD_void, CD_INFO));
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    List<Val> laneVals = extractCarrier(cb, m, lanes, k);
    deliver(laneVals, k, m);
    cb.labelBinding(eager);
    call(vals, importLoad(f, callee), k, m);
  }

  /**
   * W14-3: non-tail call to a pure-stack leaf with a raw-signature fit. The
   * caller reserves its frame (stack-limit check only; nothing is written),
   * and while {@code SP_NO_PROMPTS} holds the callee runs as a raw {@code
   * $pure} invoke with zero register traffic:
   *
   * <pre>
   * reserve(nw, nr + 1);                                    // limit check only
   * if (!Info.isNoPrompts()) goto eager;                   // prompt era: eager
   * if (!f.tryEnterDirect()) goto eager;                   // depth/fuel/inbox
   * if (f.fuel &lt;= 1) { f.leaveDirect(); goto eager; }   // prompt dispatch
   * raw = this.b&lt;target&gt;$pure(f, args...);           // zero f.w/f.r
   * f.leaveDirect();
   * &lt;bind raw to a local, deliver the continuation inline&gt;
   * eager: &lt;materialize the frame and registers, run the entry&gt;
   * </pre>
   *
   * <p>The leaf pushes no frame on any path (no calls, so no reserve, no
   * nested yield/raise frame), therefore at most the caller's own frame
   * materializes per dispatcher-to-dispatcher cascade and the
   * bottom-to-top layout stays order-correct by construction. Any
   * non-{@code RETURN} outcome is impossible from {@code $pure} itself; the
   * eager fallback covers the guard/grant/fuel edges with the standard
   * register path.
   *
   * <p>W20-4: a guarded leaf takes a trailing {@code int[1]} abort cell. A
   * zero divisor inside sets the flag and the invoke returns a dummy, so
   * the callsite takes the eager path exactly like a {@code $pureRec}
   * bailout and the standard RTS division-by-zero path runs with exact
   * Haskell frames.
   */
  private void pureLeafCall(int targetLabel, List<Val> vals, Cont k, Method m) throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    BlockSpec target = blocks.get(targetLabel);
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    Label eager = cb.newLabel();
    cb.invokestatic(CD_INFO, "isNoPrompts", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect",
        MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_boolean));
    cb.ifeq(eager);
    cb.aload(1);
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.ldc(1L);
    cb.lcmp();
    Label fuelOk = cb.newLabel();
    cb.ifgt(fuelOk);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.goto_(eager);
    cb.labelBinding(fuelOk);
    cb.aload(0);
    cb.aload(1);
    // W19-1: lane-aware loads (raw long bits convert to double/float once
    // at the worker boundary); word/ref lanes load unchanged.
    loadPureArgs(vals, target.pureParams, m);
    // W20-4: a guarded leaf receives a fresh int[1] abort cell; a zero
    // divisor inside sets slot 0 and the check below takes the eager path
    // (same bailout contract as pureRecCall).
    Local abortCell = null;
    if (target.pureNeedsAbort) {
      cb.ldc(1);
      cb.newarray(java.lang.classfile.TypeKind.INT);
      cb.dup();
      abortCell = m.alloc(true);
      cb.astore(abortCell.slot());
    }
    cb.invokevirtual(thisClass, "b" + targetLabel + "$pure",
        pureMt(target.pureParams, target.pureResult, target.pureNeedsAbort));
    Local out = storePureResult(m, results.get(0), target.pureResult, cb);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    if (abortCell != null) {
      cb.aload(abortCell.slot());
      cb.ldc(0);
      cb.iaload();
      cb.ifne(eager);
    }
    deliver(List.of(new Val(out, null)), k, m);
    cb.labelBinding(eager);
    call(vals, infoLoad(targetLabel), k, m);
  }

  /**
   * W19-1: load {@code $pure}/{$pureRec} actuals, converting raw
   * {@code long} bits to native {@code double}/{@code float} exactly once
   * at the worker boundary. Word/ref lanes load unchanged; the worker body
   * itself then runs conversion-free. The public {@code $direct} ABI is
   * untouched: only these private-worker invokes convert.
   */
  private void loadPureArgs(List<Val> vals, List<Rep> params, Method m) throws Failure {
    if (params == null || vals.size() != params.size()) {
      for (Val v : vals) {
        load(v, m.cb);
      }
      return;
    }
    for (int i = 0; i < vals.size(); i++) {
      load(vals.get(i), m.cb);
      Rep p = params.get(i);
      if (p != null && !p.isRef()) {
        if (p.kind() == Rep.Kind.DOUBLE) {
          FloatLaneLowering.emitLongBitsToDouble(m.cb);
        } else if (p.kind() == Rep.Kind.FLOAT) {
          FloatLaneLowering.emitLongBitsToFloat(m.cb);
        }
      }
    }
  }

  /**
   * W19-1: store a {@code $pure}/{$pureRec} result into a mainline local.
   * Mainline lanes always hold FP values as raw {@code long} bits, so a
   * native worker result converts back once here; word/ref results store
   * directly. Returns the bound local.
   */
  private Local storePureResult(Method m, Rep mainResult, Rep workerResult, CodeBuilder cb) {
    if (workerResult != null && workerResult.kind() == Rep.Kind.DOUBLE) {
      FloatLaneLowering.emitDoubleToLongBits(cb);
    } else if (workerResult != null && workerResult.kind() == Rep.Kind.FLOAT) {
      FloatLaneLowering.emitFloatToLongBits(cb);
    }
    Local out = m.alloc(mainResult.isRef());
    store(out, cb);
    return out;
  }

  /**
   * W16-5a: defensive raw-lane match of evaluated call arguments against a
   * {@code $pureRec} worker's formal reps (word vs reference lane per
   * position). Admission guarantees the match; a mismatch falls back to the
   * eager path instead of miscompiling.
   */
  private static boolean rawLanesMatch(List<Val> vals, List<Rep> params) {
    if (vals.size() != params.size()) {
      return false;
    }
    for (int i = 0; i < vals.size(); i++) {
      if (vals.get(i).ref() != params.get(i).isRef()) {
        return false;
      }
    }
    return true;
  }

  /**
   * W16-5a: non-tail call to an emitted recursive scalar SCC member with a
   * raw-signature fit. The caller checks the prompt era, the direct grant,
   * and the fuel minimum. While all hold the callee runs as a raw {@code
   * $pureRec} invoke with zero register traffic:
   *
   * <pre>
   * if (!Info.isNoPrompts()) goto eager;                   // prompt era: eager
   * if (!f.tryEnterDirect()) goto eager;                   // depth/fuel/inbox
   * if (f.fuel &lt; 64) { f.leaveDirect(); goto eager; }   // due a yield
   * ab = new int[2];                                       // abort cell
   * raw = this.b&lt;target&gt;$pureRec(f, args..., 64, ab);
   * f.leaveDirect();
   * if (ab[0] != 0) goto eager;                            // bailed out
   * &lt;bind raw to a local, deliver the continuation inline&gt;
   * eager: &lt;materialize the frame and registers, run the entry&gt;
   * </pre>
   *
   * <p>When the compiler-side {@code -Dghcjvm.noPureWorker=true} kill switch
   * is set, no speculation is emitted at all: the callsite compiles straight
   * to the eager path. The switch is read by the compiler (generated code
   * may not reference {@code java/lang/System}, which the Loader allowlist
   * rejects), so A/B measurement compiles the module twice.
   *
   * <p>There is deliberately no explicit-stack headroom probe here. {@code
   * Fiber.reserve} records {@code raised}/{@code fault} when it fails and
   * generated code has no Loader-clean way to clear that state, so a probe
   * miss followed by a successful eager run would report DONE with a stale
   * Haskell overflow attached. Small-{@code -K} fidelity (INV-STACK-005)
   * holds without a probe: the worker's own Java nesting is bounded by the
   * depth countdown (so {@code StackOverflowError} never implements Haskell
   * overflow), and any abort unwind runs the normal entry whose own reserves
   * raise the exact Haskell overflow identically to a non-{@code $pureRec}
   * build. A set abort flag likewise runs the normal entry, which delivers
   * pending async exceptions, yields, and grows the explicit stack exactly
   * (INV-RTS-001/002, INV-STACK-001).
   */
  private void pureRecCall(int targetLabel, List<Val> vals, Cont k, Method m) throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    CodeBuilder cb = m.cb;
    BlockSpec target = blocks.get(targetLabel);
    if (noPureRecSpeculation()) {
      call(vals, infoLoad(targetLabel), k, m);
      return;
    }
    Label eager = cb.newLabel();
    cb.invokestatic(CD_INFO, "isNoPrompts", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect",
        MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_boolean));
    cb.ifeq(eager);
    cb.aload(1);
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.ldc((long) PureWorkerLowering.PURE_MIN_FUEL);
    cb.lcmp();
    Label fuelOk = cb.newLabel();
    cb.ifge(fuelOk);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.goto_(eager);
    cb.labelBinding(fuelOk);
    cb.ldc(2);
    cb.newarray(java.lang.classfile.TypeKind.INT);
    Local abortCell = m.alloc(true);
    cb.astore(abortCell.slot());
    cb.aload(0);
    cb.aload(1);
    loadPureArgs(vals, target.pureRecParams, m);
    cb.ldc(PureWorkerLowering.MAX_PURE_DEPTH);
    cb.aload(abortCell.slot());
    cb.invokevirtual(thisClass, "b" + targetLabel + "$pureRec",
        pureRecMt(target.pureRecParams, target.pureRecResult));
    Local out = storePureResult(m, results.get(0), target.pureRecResult, cb);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.aload(abortCell.slot());
    cb.ldc(0);
    cb.iaload();
    cb.ifne(eager);
    deliver(List.of(new Val(out, null)), k, m);
    cb.labelBinding(eager);
    call(vals, infoLoad(targetLabel), k, m);
  }

  /**
   * W14-3: non-tail call to a pure-stack leaf without a raw-signature fit
   * (several results, wide lanes). The caller reserves its frame (limit
   * check only) and while {@code SP_NO_PROMPTS} holds the callee runs
   * through its {@code $direct} entry; on {@code Abi.RETURN} with fuel to
   * spare the continuation is delivered inline with the frame still
   * unwritten:
   *
   * <pre>
   * reserve(nw, nr + 1);                                    // limit check only
   * if (!Info.isNoPrompts()) goto eager;                   // prompt era: eager
   * if (!f.tryEnterDirect()) { materialize; bounce; }      // depth/fuel/inbox
   * st = this.b&lt;target&gt;$direct(f, args...);
   * if (st == BLOCK) return BLOCK;                         // unreachable: leaf
   * if (st != RETURN || f.fuel &lt;= 1) { materialize; f.leaveDirect(); return st; }
   * f.leaveDirect();
   * &lt;bind results from registers, deliver the continuation inline&gt;
   * </pre>
   *
   * <p>Soundness is single-materialization: the leaf callee pushes nothing
   * on any path, so the slow path pushes exactly one frame (the caller's)
   * and order is trivially correct. A {@code BLOCK} status returns
   * immediately with no stack touch (the same isolation as {@code
   * directCall}); the leaf verdict excludes every parking operation, so the
   * edge is unreachable in practice.
   */
  private void shadowLeafCall(int targetLabel, List<Val> vals, Cont k, Method m) throws Failure {
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    BlockSpec target = blocks.get(targetLabel);
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    Label eager = cb.newLabel();
    cb.invokestatic(CD_INFO, "isNoPrompts", MethodTypeDesc.of(ghcjvm_boolean()));
    cb.ifeq(eager);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "tryEnterDirect",
        MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_boolean));
    Label bounce = cb.newLabel();
    cb.ifeq(bounce);
    Local st = m.alloc(false);
    int nw = 0;
    int nr = 0;
    for (Val v : vals) {
      if (v.ref()) {
        nr++;
      } else {
        nw++;
      }
    }
    cb.aload(0);
    cb.aload(1);
    for (Val v : vals) {
      if (!v.ref()) {
        load(v, cb);
      }
    }
    for (Val v : vals) {
      if (v.ref()) {
        load(v, cb);
      }
    }
    cb.invokevirtual(thisClass, "b" + targetLabel + "$direct", directMt(nw, nr));
    cb.istore(st.slot());
    // BLOCK isolation (same contract as directCall): park() already zeroed
    // directDepth before linking, so return immediately with no stack touch.
    cb.iload(st.slot());
    cb.ldc(Abi.BLOCK);
    Label notBlock = cb.newLabel();
    cb.if_icmpne(notBlock);
    cb.iload(st.slot());
    cb.ireturn();
    cb.labelBinding(notBlock);
    cb.iload(st.slot());
    cb.ldc(Abi.RETURN);
    Label slowmat = cb.newLabel();
    cb.if_icmpne(slowmat);
    cb.aload(1);
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.ldc(1L);
    cb.lcmp();
    cb.ifle(slowmat);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    Counter c = new Counter();
    List<Val> rvals = new ArrayList<>();
    for (Rep r : results) {
      Local l = m.alloc(r.isRef());
      loadParam(cb, l, c);
      rvals.add(new Val(l, null));
    }
    deliver(rvals, k, m);
    cb.labelBinding(slowmat);
    if (useOutliner(m)) {
      // Wave 19 Track 4: outlined slow lanes (shared per-shape helpers).
      emitSlowPushRet(saved, savedLanes, returnLabel, m);
    } else {
      emitPushFrame(saved, returnLabel, m);
    }
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "leaveDirect", MethodTypeDesc.of(CD_void));
    cb.iload(st.slot());
    cb.ireturn();
    cb.labelBinding(bounce);
    if (useOutliner(m)) {
      emitSlowPushRet(saved, savedLanes, returnLabel, m);
      String slowBounce = outliner.bounceHelper(nw, nr);
      cb.aload(1);
      infoLoad(targetLabel).accept(cb);
      for (Val v : vals) {
        if (!v.ref()) {
          load(v, cb);
        }
      }
      for (Val v : vals) {
        if (v.ref()) {
          load(v, cb);
        }
      }
      cb.invokestatic(thisClass, slowBounce,
          HotMethodOutliner.helperMt(nw, nr, true));
      cb.ireturn();
    } else {
      emitPushFrame(saved, returnLabel, m);
      writeArgs(vals, m);
      setNext(infoLoad(targetLabel), m);
      cb.ldc(Abi.CONTINUE);
      cb.ireturn();
    }
    cb.labelBinding(eager);
    call(vals, infoLoad(targetLabel), k, m);
  }

  /**
   * Wave 19 Track 4: emit a call to the shared per-shape frame-materialization
   * helper for the given saved set (words then refs, then the return
   * {@code Info}). Identical values and order to {@link #emitPushFrame}.
   */
  private void emitSlowPushRet(List<Ident> saved, int[] savedLanes, int returnLabel, Method m)
      throws Failure {
    CodeBuilder cb = m.cb;
    String slowPush = outliner.pushRetHelper(savedLanes[0], savedLanes[1]);
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    for (Ident v : saved) {
      Local l = m.local(v);
      if (!l.ref()) {
        load(new Val(l, null), cb);
      }
    }
    for (Ident v : saved) {
      Local l = m.local(v);
      if (l.ref()) {
        load(new Val(l, null), cb);
      }
    }
    cb.invokestatic(thisClass, slowPush,
        HotMethodOutliner.helperMt(savedLanes[0], savedLanes[1], false));
  }

  private static ClassDesc ghcjvm_boolean() {
    return java.lang.constant.ConstantDescs.CD_boolean;
  }

  /**
   * W20-5 lane self-tail backedge. Same parallel-assignment, identity
   * skipping, and fuel-poll discipline as {@link #selfTailCall}, but
   * lane-carried {@code Addr} positions move {@code (owner, offset)} pairs:
   * a lane-forwarded argument (same owner lane) moves only its offset lane,
   * while any other argument for a lane position re-syncs the lanes from
   * its materialized box (fail-closed: always sound, at most one
   * allocation on a path the analysis proved cold). The yield arm boxes
   * the new lanes so the register image stays exactly the legacy boxed
   * one (resume re-enters at the block top and re-unboxes); the goto arm
   * stores lanes only, allocating nothing per iteration.
   */
  private void selfTailCallLane(Ident f, LocalFn fn, List<Arg> args, Method m) throws Failure {
    CodeBuilder cb = m.cb;
    // Aligned plan per loopParam position: legacy boxed move, lane fast
    // move (offset snapshot only), or lane re-sync (owner+offset snapshots
    // from a materialized box; fail-closed on any input the analysis did
    // not prove lane-forwarded).
    record Move(Local dst, Local tmp, LaneBinding formal, Local laneOff, Local laneOwner) {}
    List<Move> plan = new ArrayList<>();
    int ai = 0;
    for (int pi = 0; pi < m.loopParams.size(); pi++) {
      Local p = m.loopParams.get(pi);
      if (p == null) {
        plan.add(null);
        continue;
      }
      String formalKey = m.loopParamKeys != null && pi < m.loopParamKeys.size()
          ? m.loopParamKeys.get(pi) : null;
      // Advance ai past void formals to the arg feeding this position.
      while (ai < fn.args().size() && isVoidFormal(fn.args().get(ai))) {
        ai++;
      }
      if (ai >= args.size()) {
        throw new Failure("lane backedge arity mismatch for " + f);
      }
      Arg arg = args.get(ai++);
      LaneBinding formalLane = formalKey == null ? null : m.addrLanes.get(formalKey);
      if (formalLane == null) {
        Val v = argVal(arg, m);
        if (v.local() != null && v.local().slot() == p.slot() && v.local().ref() == p.ref()) {
          plan.add(new Move(p, null, null, null, null));
        } else {
          Local t = m.alloc(v.ref());
          load(v, cb);
          store(t, cb);
          plan.add(new Move(p, t, null, null, null));
        }
        continue;
      }
      // Lane-carried formal: resolve the argument without materializing
      // when it forwards lanes with the same owner.
      Local srcOff = null;
      boolean resync = true;
      if (arg instanceof VarArg va && va.id().isLocal()) {
        LaneBinding src = m.addrLanes.get(va.id().key());
        if (src != null && src.owner().slot() == formalLane.owner().slot()) {
          srcOff = src.off();
          resync = false;
        }
      }
      if (resync) {
        // Fail-closed re-sync: materialize the argument, then snapshot
        // both lanes from the box. Sound on any input; the analysis keeps
        // this path cold.
        Val v = argVal(arg, m);
        if (v.local() == null || !v.local().ref()) {
          throw new Failure("lane backedge re-sync needs a boxed Addr for " + f);
        }
        Local box = v.local();
        Local ownerTmp = m.alloc(true);
        Local offTmp = m.alloc(false);
        cb.aload(box.slot());
        cb.checkcast(CD_ADDR);
        cb.getfield(CD_ADDR, "owner", CD_Object);
        cb.astore(ownerTmp.slot());
        cb.aload(box.slot());
        cb.checkcast(CD_ADDR);
        cb.getfield(CD_ADDR, "token", CD_long);
        cb.lstore(offTmp.slot());
        plan.add(new Move(p, null, formalLane, offTmp, ownerTmp));
        continue;
      }
      if (srcOff.slot() == formalLane.off().slot()) {
        plan.add(new Move(p, null, formalLane, formalLane.off(), null));
      } else {
        Local offTmp = m.alloc(false);
        cb.lload(srcOff.slot());
        cb.lstore(offTmp.slot());
        plan.add(new Move(p, null, formalLane, offTmp, null));
      }
    }
    // Yield arm: box the new lanes so the spilled register image matches
    // the legacy boxed one exactly (resume re-enters at the block top and
    // re-unboxes).
    Label go = cb.newLabel();
    pollFuel(m, go);
    List<Val> tempVals = new ArrayList<>();
    for (Move mv : plan) {
      if (mv == null) {
        continue;
      }
      if (mv.formal() == null) {
        tempVals.add(mv.tmp() == null ? new Val(mv.dst(), null) : new Val(mv.tmp(), null));
        continue;
      }
      Local ownerSrc = mv.laneOwner() != null ? mv.laneOwner() : mv.formal().owner();
      Local box = m.alloc(true);
      cb.aload(ownerSrc.slot());
      cb.lload(mv.laneOff().slot());
      cb.invokestatic(CD_ADDR, "box", AddrAbiLowering.MT_BOX);
      cb.astore(box.slot());
      tempVals.add(new Val(box, null));
    }
    for (Local x : m.loopExtra) {
      tempVals.add(new Val(x, null));
    }
    yieldAt(m.loopLabel, tempVals, m);
    cb.labelBinding(go);
    for (Move mv : plan) {
      if (mv == null) {
        continue;
      }
      if (mv.formal() == null) {
        if (mv.tmp() == null) {
          continue;
        }
        load(new Val(mv.tmp(), null), cb);
        store(mv.dst(), cb);
        continue;
      }
      if (mv.laneOwner() != null) {
        load(new Val(mv.laneOwner(), null), cb);
        store(mv.formal().owner(), cb);
      }
      // Identity (self-forward) needs no store; every other lane source
      // was snapshotted before any store, preserving parallel semantics.
      if (mv.laneOff().slot() != mv.formal().off().slot()) {
        load(new Val(mv.laneOff(), null), cb);
        store(mv.formal().off(), cb);
      }
    }
    cb.goto_(m.loopHead);
  }

  private void selfTailCall(List<Val> vals, Method m) throws Failure {
    // W27: loop backedge — flush before the poll so each iteration's bytes
    // land exactly (re-executed allocations stay exact across iterations).
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    // W20-5: a lane-carrying method must use the lane backedge (which keeps
    // the offset lanes in step); the legacy boxed move would leave stale
    // lanes behind silently. Route through selfTailCallLane instead.
    if (m.loopParamKeys != null && !m.addrLanes.isEmpty()) {
      throw new Failure("lane-carrying method on legacy backedge");
    }
    // Compute the new arguments first: a parallel assignment. A parameter
    // whose new value already lives in its own slot (same slot and lane)
    // needs no temp and no writeback (WT-2 Slice 2: state-machine loops
    // that thread state through unchanged skip the shuffle entirely).
    // Every non-identity source is still snapshotted before any store, so
    // permutations keep parallel-assignment semantics.
    List<Local> temps = new ArrayList<>();
    int vi = 0;
    for (Local p : m.loopParams) {
      if (p == null) {
        continue;
      }
      Val v = vals.get(vi++);
      if (v.local() != null && v.local().slot() == p.slot() && v.local().ref() == p.ref()) {
        temps.add(null);
        continue;
      }
      Local t = m.alloc(v.ref());
      load(v, cb);
      store(t, cb);
      temps.add(t);
    }
    // The backedge poll: at zero fuel, yield with the arguments in registers.
    Label go = cb.newLabel();
    pollFuel(m, go);
    List<Val> tempVals = new ArrayList<>();
    int ti = 0;
    for (Local p : m.loopParams) {
      if (p == null) {
        continue;
      }
      Local t = temps.get(ti++);
      tempVals.add(new Val(t == null ? p : t, null));
    }
    for (Local x : m.loopExtra) {
      tempVals.add(new Val(x, null));
    }
    yieldAt(m.loopLabel, tempVals, m);
    cb.labelBinding(go);
    int tj = 0;
    for (Local p : m.loopParams) {
      if (p == null) {
        continue;
      }
      Local t = temps.get(tj++);
      if (t == null) {
        continue;
      }
      load(new Val(t, null), cb);
      store(p, cb);
    }
    cb.goto_(m.loopHead);
  }

  /**
   * Self tail call inside a {@code LocalFunValue} (Pap) body. Same parallel
   * assignment, identity skipping, and fuel-poll discipline as {@link
   * #selfTailCall}, but the register order is the Pap entry order: captured
   * free variables first, then the new formals (the Pap block loads its
   * parameters in exactly that order, matching {@code Pap.enter}, which
   * installs the environment lanes before the argument lanes). The captured
   * locals are untouched by the in-block shuffle and are reinstalled into the
   * registers on the fuel-exhaustion bounce, so the lexical environment
   * survives both the {@code GOTO} fast path and yields (INV-STACK-001..005:
   * registers plus {@code f.next} are fully written before the yield).
   */
  private void selfTailCallFunValue(List<Val> vals, Method m) throws Failure {
    // W27: loop backedge — flush before the poll (see selfTailCall).
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    List<Local> temps = new ArrayList<>();
    int vi = 0;
    for (Local p : m.loopParams) {
      if (p == null) {
        continue;
      }
      Val v = vals.get(vi++);
      if (v.local() != null && v.local().slot() == p.slot() && v.local().ref() == p.ref()) {
        temps.add(null);
        continue;
      }
      Local t = m.alloc(v.ref());
      load(v, cb);
      store(t, cb);
      temps.add(t);
    }
    Label go = cb.newLabel();
    pollFuel(m, go);
    List<Val> regVals = new ArrayList<>();
    for (Local x : m.loopExtra) {
      regVals.add(new Val(x, null));
    }
    int ti = 0;
    for (Local p : m.loopParams) {
      if (p == null) {
        continue;
      }
      Local t = temps.get(ti++);
      regVals.add(new Val(t == null ? p : t, null));
    }
    yieldAt(m.loopLabel, regVals, m);
    cb.labelBinding(go);
    int tj = 0;
    for (Local p : m.loopParams) {
      if (p == null) {
        continue;
      }
      Local t = temps.get(tj++);
      if (t == null) {
        continue;
      }
      load(new Val(t, null), cb);
      store(p, cb);
    }
    cb.goto_(m.loopHead);
  }

  /**
   * W3-2: self tail call inside a recursive join body reached from its own
   * block method. The new arguments are parallel-copied into the loop
   * parameters and control gotos the loop head: no register spill, no
   * dispatcher visit. Identity moves need no code; a destination that a
   * later source still reads goes through a temporary; every other move is
   * direct. On fuel exhaustion the join arguments plus the invariant free
   * variables are spilled to the registers, {@code f.next} is set to the
   * join block, and the method yields — the same safe-point contract as the
   * function self tail call (INV-STACK-003 holds at the yield: registers
   * plus {@code f.next} are fully written before it).
   */
  private void selfTailCallJoin(int label, List<Val> vals, List<Ident> free, Method m)
      throws Failure {
    // W27: join backedge — flush before the poll (see selfTailCall).
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    if (m.loopParams == null || vals.size() != m.loopParams.size()) {
      throw new Failure("join backedge arity " + vals.size() + " does not match loop parameters "
          + (m.loopParams == null ? -1 : m.loopParams.size()));
    }
    List<Local> temps = new ArrayList<>();
    List<Boolean> identity = new ArrayList<>();
    for (int i = 0; i < vals.size(); i++) {
      Val v = vals.get(i);
      Local dst = m.loopParams.get(i);
      if (v.local() != null && v.local().slot() == dst.slot() && v.local().ref() == dst.ref()) {
        temps.add(null);
        identity.add(true);
        continue;
      }
      identity.add(false);
      boolean threatened = false;
      for (int j = i + 1; j < vals.size(); j++) {
        Val w = vals.get(j);
        if (w.local() != null && w.local().slot() == dst.slot() && w.local().ref() == dst.ref()) {
          threatened = true;
          break;
        }
      }
      if (threatened) {
        Local t = m.alloc(v.ref());
        load(v, cb);
        store(t, cb);
        temps.add(t);
      } else {
        temps.add(null);
      }
    }
    // The backedge poll: at zero fuel, yield with the arguments and the
    // invariant free variables in the registers (Fiber has no yieldTo
    // method, so the spill plus the established setNext/YIELD sequence
    // stands in for it). W12-4: unified through the shared poll/yield
    // helpers, so the exhaustion test matches every other backedge
    // (continue iff the new fuel value is positive).
    Label fuelOk = cb.newLabel();
    pollFuel(m, fuelOk);
    List<Val> spill = new ArrayList<>(vals);
    for (Ident v : free) {
      spill.add(new Val(m.local(v), null));
    }
    yieldAt(label, spill, m);
    cb.labelBinding(fuelOk);
    for (int i = 0; i < vals.size(); i++) {
      if (identity.get(i) || temps.get(i) != null) {
        continue;
      }
      load(vals.get(i), cb);
      store(m.loopParams.get(i), cb);
    }
    for (int i = 0; i < vals.size(); i++) {
      Local t = temps.get(i);
      if (t == null) {
        continue;
      }
      load(new Val(t, null), cb);
      store(m.loopParams.get(i), cb);
    }
    cb.goto_(m.loopHead);
  }

  /**
   * Wave 9-3: a tail jump to an inline region join. The new arguments are
   * parallel-copied into the region's parameter slots and control gotos the
   * region label: no register spill, no fuel poll (this is a straight-line
   * branch, not a loop backedge), no dispatcher visit. Identity moves need
   * no code; a destination that a later source still reads goes through a
   * temporary; every other move is direct.
   */
  private void inlineJoinJump(InlineJoin ij, List<Val> vals, Method m) throws Failure {
    // W27: the region copy is a merge target for possibly several jumps —
    // flush first so it always starts with an empty accumulator.
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    List<Local> dsts = ij.slots();
    if (vals.size() != dsts.size()) {
      throw new Failure("inline join jump arity " + vals.size() + " does not match parameters "
          + dsts.size());
    }
    List<Local> temps = new ArrayList<>();
    List<Boolean> identity = new ArrayList<>();
    for (int i = 0; i < vals.size(); i++) {
      Val v = vals.get(i);
      Local dst = dsts.get(i);
      if (v.local() != null && v.local().slot() == dst.slot() && v.local().ref() == dst.ref()) {
        temps.add(null);
        identity.add(true);
        continue;
      }
      identity.add(false);
      boolean threatened = false;
      for (int j = i + 1; j < vals.size(); j++) {
        Val w = vals.get(j);
        if (w.local() != null && w.local().slot() == dst.slot() && w.local().ref() == dst.ref()) {
          threatened = true;
          break;
        }
      }
      if (threatened) {
        Local t = m.alloc(v.ref());
        load(v, cb);
        store(t, cb);
        temps.add(t);
      } else {
        temps.add(null);
      }
    }
    for (int i = 0; i < vals.size(); i++) {
      if (identity.get(i) || temps.get(i) != null) {
        continue;
      }
      load(vals.get(i), cb);
      store(dsts.get(i), cb);
    }
    for (int i = 0; i < vals.size(); i++) {
      Local t = temps.get(i);
      if (t == null) {
        continue;
      }
      load(new Val(t, null), cb);
      store(dsts.get(i), cb);
    }
    cb.goto_(ij.label());
  }

  /**
   * W3-2: spill join arguments plus the join's invariant free variables into
   * the register banks, in join parameter order (arguments first, then
   * frees — the order the join block loads them back).
   */
  private void writeJoinArgs(List<Val> vals, List<Ident> free, Method m) throws Failure {
    List<Val> all = new ArrayList<>(vals);
    for (Ident v : free) {
      all.add(new Val(m.local(v), null));
    }
    writeArgs(all, m);
  }

  private void conApp(ConE c, Cont k, Method m) throws Failure {
    Constructor con = doc.constructors().get(c.con().key());
    if (con == null) {
      throw new Failure("constructor " + c.con() + " has no descriptor");
    }
    if ("tuple".equals(con.unboxed())) {
      // After unarisation a tuple application carries no zero-width argument,
      // and arg_reps is always empty in codegen-input STG (spec V6.2), so each
      // argument's own lane decides.
      List<Val> vals = new ArrayList<>();
      for (Arg a : c.args()) {
        vals.add(argVal(a, m));
      }
      deliver(vals, k, m);
      return;
    }
    Local l = m.alloc(true);
    allocate(c.con(), c.args(), m, boxEscapesIn(k));
    m.cb.astore(l.slot());
    deliver(List.of(new Val(l, null)), k, m);
  }

  /**
   * S2 dispatch: the handler registries of the 36 families by external primop name.
   *
   * <p>Populated lazily by {@link #ensureHandlers}: building the registries
   * instantiates every family, and some families' class initialization reads
   * back Codegen constants (WhereFromFamily). Building them inside
   * {@code Codegen.<clinit>} deadlocks against a thread already inside one
   * of those families' initialization (parallel closure compilation hangs
   * with zero CPU: one thread holds WhereFromFamily waiting on Codegen
   * while another holds Codegen waiting on WhereFromFamily). Deferring to
   * first use - always after Codegen itself is fully initialized - keeps
   * the initialization graph acyclic. The field stays (populated before
   * any dispatch) for the reflective wiring checks.
   */
  private static final Map<String, Handler> HANDLERS = new LinkedHashMap<>();
  private static final Object HANDLERS_LOCK = new Object();
  private static volatile boolean handlersReady;

  /** Populate the S2 handler registry once (idempotent, thread-safe). */
  static void ensureHandlers() {
    if (!handlersReady) {
      synchronized (HANDLERS_LOCK) {
        if (!handlersReady) {
          HANDLERS.putAll(buildHandlers());
          handlersReady = true;
        }
      }
    }
  }

  private static Map<String, Handler> handlers() {
    ensureHandlers();
    return HANDLERS;
  }

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    List<PrimopFamilySpi> families = List.of(
        new AllocationCounterFamily(),
        new ApStackValFamily(),
        new ArrayFamily(),
        new HeapAddrFamily(),
        new BcoFamily(),
        new ByteArrayFamily(),
        new CompactRegionFamily(),
        new CcsFamily(),
        new CharFamily(),
        new ConcurrencyFamily(),
        new DelayFamily(),
        new DoubleFamily(),
        new ExceptionFamily(),
        new FdWaitFamily(),
        new FloatFamily(),
        new ForkFamily(),
        new HeapClosureFamily(),
        new IntFamily(),
        new KeepAliveFamily(),
        new MutVarFamily(),
        new MVarFamily(),
        new NandFamily(),
        new SizedFamily(),
        new StmFamily(),
        new CatchStmFamily(),
        new ContinuationFamily(),
        new PromptTagFamily(),
        new SparkFamily(),
        new TagFamily(),
        new TagToEnumFamily(),
        new AnnotateStackFamily(),
        new ThreadFamily(),
        new UnpackClosureFamily(),
        new WeakFamily(),
        new WhereFromFamily(),
        new WordFamily());
    for (PrimopFamilySpi fam : families) {
      for (Map.Entry<String, Handler> e : fam.handlers().entrySet()) {
        if (out.put(e.getKey(), e.getValue()) != null) {
          throw new IllegalStateException("duplicate handler for " + e.getKey());
        }
      }
    }
    return Map.copyOf(out);
  }

  /**
   * S2-3: this codegen provides {@link CodegenCtx} to family handlers through
   * this private inner adapter object (Codegen itself cannot implement it
   * without widening same-named private helpers to public).
   */
  private final class CtxAdapter implements CodegenCtx {
    @Override
    public Val argVal(Arg arg, Method m) throws Failure {
      return Codegen.this.argVal(arg, m);
    }

    @Override
    public void pushReturnFrameIfNeeded(Cont k, Method m) throws Failure {
      Codegen.this.pushReturnFrameIfNeeded(k, m);
    }

    @Override
    public void enterNullary(int targetSlot, Method m) {
      Codegen.this.enterNullary(targetSlot, m);
    }

    @Override
    public java.util.function.Consumer<CodeBuilder> infoLoad(int label) {
      return Codegen.this.infoLoad(label);
    }

    @Override
    public int catchHandlerTrampoline() {
      return Codegen.this.catchHandlerTrampoline();
    }

    @Override
    public int catchPopFrame(List<Rep> incoming) {
      return Codegen.this.catchPopFrame(incoming);
    }

    @Override
    public void deliver(List<Val> vals, Cont k, Method m) throws Failure {
      Codegen.this.deliver(vals, k, m);
    }

    @Override
    public String ownerPretty(String fallback) {
      return owner == null ? fallback : owner.pretty();
    }

    @Override
    public Set<Ident> freeCont(Cont k, Method m) throws Failure {
      return Codegen.this.freeCont(k, m);
    }

    @Override
    public int[] laneCountsOfIdents(List<Ident> ids, Method m) throws Failure {
      return Codegen.laneCountsOfIdents(ids, m);
    }

    @Override
    public void load(Val v, CodeBuilder cb) {
      Codegen.this.load(v, cb);
    }

    @Override
    public int dataToTagReturnBlock(String name, Cont k, List<Ident> saved, Method m)
        throws Failure {
      return Codegen.this.dataToTagReturnBlock(name, k, saved, m);
    }

    @Override
    public void emitTagToEnum(OpE op, Cont k, Method m) throws Failure {
      Codegen.this.emitTagToEnum(op, k, m);
    }
  }

  /**
   * Lower a primop using {@link Primops.Spec} lanes (W0.8 / W1.10). Word results stay
   * in {@code long} locals; reference results use {@code Object} locals.
   * {@link Rep#VOID} / {@code State#} Spec positions are omitted from emitter
   * slot arrays. Admission owns PR-3 / PR-7 diagnostics; mismatches here are
   * defence in depth. Control-effect rows ({@code raise#}, {@code catch#})
   * return an Abi status and skip ordinary delivery.
   */
  private void primop(OpE op, Cont k, Method m) throws Failure {
    primop(op, k, m, null);
  }

  /**
   * W19-1: constant-divisor {@code quotInt#}/{@code remInt#} (any nonzero
   * constant, via the Hacker's Delight magic chain) and {@code quotWord#}/
   * {@code remWord#} (powers of two, via shift/mask) without {@code ldiv}/
   * {@code lrem}. A zero divisor keeps the generic raising emitter
   * (fail-closed: division by zero must raise); every other constant is
   * total, so the fast path preserves exact semantics. Unboxed
   * {@code divInt#}/{@code modInt#} have no Spec rows in this codebase
   * (flooring lives in the boxed {@code Base} fast path, which keeps its
   * reference shape); the flooring helpers in {@link EmitterSupport} cover
   * those semantics and are verified against {@code Math.floorDiv}/
   * {@code floorMod} by the Wave 19 check.
   */
  private boolean tryConstDiv(OpE op, Primops.Spec spec, Cont k, Method m, ChainSlot slot)
      throws Failure {
    String name = op.op().name();
    boolean isQuot;
    boolean isWord;
    switch (name) {
      case "quotInt#" -> {
        isQuot = true;
        isWord = false;
      }
      case "remInt#" -> {
        isQuot = false;
        isWord = false;
      }
      case "quotWord#" -> {
        isQuot = true;
        isWord = true;
      }
      case "remWord#" -> {
        isQuot = false;
        isWord = true;
      }
      default -> {
        return false;
      }
    }
    if (op.args().size() != 2 || spec.argReps().size() != 2) {
      return false;
    }
    Arg divArg = op.args().get(1);
    if (!(divArg instanceof LitArg la)) {
      return false;
    }
    long d;
    try {
      Val lit = literal(la.lit());
      if (lit.word() == null) {
        return false;
      }
      d = lit.word();
    } catch (Failure f) {
      return false;
    }
    if (d == 0) {
      return false;
    }
    if (isWord && !EmitterSupport.isPow2Divisor(d)) {
      return false;
    }
    Val dv = argVal(op.args().get(0), m);
    if (dv.ref() != spec.argIsRef(0)) {
      throw new Failure("primop " + name + " argument 0 expects "
          + (spec.argIsRef(0) ? "reference" : "word") + " lane");
    }
    Local num;
    if (dv.local() != null) {
      num = dv.local();
    } else {
      num = m.alloc(false);
      m.cb.ldc(dv.word());
      m.cb.lstore(num.slot());
    }
    Local res = m.alloc(false);
    ClassLimits.requireMethodCode(
        owner == null ? name : owner.pretty(), 64);
    if (!isWord) {
      if (isQuot) {
        EmitterSupport.emitQuotIntConst(m.cb, num.slot(), d, res.slot());
      } else {
        Local t = m.alloc(false);
        EmitterSupport.emitRemIntConst(m.cb, num.slot(), d, res.slot(), t.slot());
      }
    } else {
      if (isQuot) {
        EmitterSupport.emitQuotWordPow2(m.cb, num.slot(), d, res.slot());
      } else {
        EmitterSupport.emitRemWordPow2(m.cb, num.slot(), d, res.slot());
      }
    }
    deliver(List.of(new Val(res, null)), k, m, slot);
    return true;
  }

  /**
   * Primop lowering with otherwise-tail scheduling. The {@code h.lower}
   * handler path keeps the shared legacy context; only the direct lower
   * path threads {@code slot} to its terminal delivery. A {@code null}
   * slot behaves exactly like the legacy entry.
   */
  private void primop(OpE op, Cont k, Method m, ChainSlot slot) throws Failure {
    // W19-1: exact-pow2 FP division peephole (bit-identical multiply by the
    // exact reciprocal; see FloatLaneLowering for the IEEE argument).
    java.util.Optional<OpE> divPow2 = FloatLaneLowering.tryDivPow2(op);
    if (divPow2.isPresent()) {
      primop(divPow2.get(), k, m, slot);
      return;
    }
    Primops.Spec spec = Primops.spec(op.op().name());
    List<Arg> args = op.args();
    if (args.size() != spec.arity()) {
      throw new Failure("primop " + op.op().name() + " with " + args.size() + " arguments");
    }
    Handler h = handlers().get(op.op().name());
    if (h != null) {
      h.lower(op, k, m, ctx);
      return;
    }
    // Wave 10-4: plus-bound Addr operands fuse into Addr.*Plus calls.
    if (tryScalarPlusOp(op, spec, k, m)) {
      return;
    }
    // W19-1: constant-divisor magic division (no ldiv/lrem stall).
    if (tryConstDiv(op, spec, k, m, slot)) {
      return;
    }
    // W21-5: counted-loop byte lane over the preheader-hoisted view
    // (zero-volatile words[] call, exact legacy fallback).
    if (tryCountedLoopByteOp(op, k, m, slot)) {
      return;
    }
    int[] argSlots = new int[spec.argSlots()];
    int ai = 0;
    for (int i = 0; i < args.size(); i++) {
      if (spec.argReps().get(i).isVoid()) {
        continue;
      }
      Val v = argVal(args.get(i), m);
      boolean wantRef = spec.argIsRef(i);
      if (v.ref() != wantRef) {
        throw new Failure("primop " + op.op().name() + " argument " + i + " expects "
            + (wantRef ? "reference" : "word") + " lane");
      }
      if (v.local() != null) {
        argSlots[ai++] = v.local().slot();
      } else if (wantRef) {
        throw new Failure("primop " + op.op().name() + " argument " + i + " has no reference local");
      } else {
        Local t = m.alloc(false);
        m.cb.ldc(v.word());
        m.cb.lstore(t.slot());
        argSlots[ai++] = t.slot();
      }
    }
    if (Primops.isControlEffect(op.op().name())) {
      // raise# / raiseIO#: emitter ireturns Abi.RAISE; no result delivery.
      ClassLimits.requireMethodCode(
          owner == null ? op.op().name() : owner.pretty(), 64);
      spec.emitter().emit(m.cb, argSlots, new int[0]);
      return;
    }
    int[] resultSlots = new int[spec.resultSlots()];
    List<Val> results = new ArrayList<>();
    int ri = 0;
    for (int i = 0; i < spec.results(); i++) {
      if (spec.resultReps().get(i).isVoid()) {
        continue;
      }
      boolean ref = spec.resultIsRef(i);
      Local r = m.alloc(ref);
      resultSlots[ri++] = r.slot();
      results.add(new Val(r, null));
    }
    ClassLimits.requireMethodCode(
        owner == null ? op.op().name() : owner.pretty(),
        32 + argSlots.length * 8 + resultSlots.length * 8);
    spec.emitter().emit(m.cb, argSlots, resultSlots);
    deliver(results, k, m, slot);
  }

  /**
   * Return block after dataToTag ENTER: restore the saved locals, read the
   * zero-indexed tag from the evaluated value, deliver the {@code Int#} to
   * the outer continuation. {@code Con.tag()} is the 1-based
   * {@code dataConTag}; native code subtracts one on the pointer-tag path
   * and reads a zero-indexed field on the info-table path, so the result is
   * {@code tag - 1} either way.
   */
  private int dataToTagReturnBlock(String name, Cont k, List<Ident> saved, Method m)
      throws Failure {
    requireNoPlusEscape(saved, m, "dataToTag " + name + " return");
    BlockSpec spec = newBlock(Abi.RETURN_POINT, "<dataToTag " + name + " return>");
    List<Rep> results = List.of(Rep.LIFTED);
    int[] resultLanes = laneCountsOfReps(results);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    spec.wordArgs = resultLanes[0];
    spec.refArgs = resultLanes[1];
    spec.wordSlots = savedLanes[0];
    spec.refSlots = savedLanes[1];
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    Map<String, Join> joins = new HashMap<>(m.joins);
    Map<String, LocalFn> fns = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    // P1: snapshot WHNF with the outerLocals copy: the return restores the
    // exact spilled values; later emission in m must not leak in.
    Set<Local> dataToTagWhnf = Set.copyOf(m.knownWhnf);
    spec.body = cb -> guarded(() -> {
      Method rm = new Method(cb, joins, fns, known);
      rm.callerKey = m.callerKey;
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      cb.pop(); // the return Info itself
      List<Ident> refs = new ArrayList<>();
      List<Ident> words = new ArrayList<>();
      for (Ident v : saved) {
        (outerLocals.get(v.key()).ref() ? refs : words).add(v);
      }
      for (int i = refs.size() - 1; i >= 0; i--) {
        Local l = rm.alloc(true);
        rm.locals.put(refs.get(i).key(), l);
        rm.repEnv.put(refs.get(i).key(), outerReps.get(refs.get(i).key()));
        cb.aload(1);
        cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
        cb.astore(l.slot());
      }
      for (int i = words.size() - 1; i >= 0; i--) {
        Local l = rm.alloc(false);
        rm.locals.put(words.get(i).key(), l);
        rm.repEnv.put(words.get(i).key(), outerReps.get(words.get(i).key()));
        cb.aload(1);
        cb.invokevirtual(CD_FIBER, "popW", MethodTypeDesc.of(CD_long));
        cb.lstore(l.slot());
      }
      Counter ctr = new Counter();
      Local value = rm.alloc(true);
      loadParam(cb, value, ctr);
      // W8-3: restored saved locals carry the same values; keep WHNF status.
      // P1: snapshot dataToTagWhnf taken at block emission.
      propagateWhnf(dataToTagWhnf, rm, outerLocals, saved);
      cb.aload(value.slot());
      cb.checkcast(CD_CON);
      cb.getfield(CD_CON, "info", CD_INFO);
      cb.getfield(CD_INFO, "tag", CD_int);
      cb.ldc(1);
      cb.isub();
      cb.i2l();
      Local tag = rm.alloc(false);
      cb.lstore(tag.slot());
      deliver(List.of(new Val(tag, null)), k, rm);
    });
    return spec.label;
  }

  // TAGTOENUM-CODE TC-3 region (private to the tagToEnum# lowering below,
  // entered post-S2b via the TagToEnumFamily handler through CodegenCtx).

  private static final ClassDesc CD_TAGTOENUM_HS_EXCEPTION =
      ClassDesc.of("ghcjvm.rts.HsException");
  private static final ClassDesc CD_TAGTOENUM_RTS_EXCEPTIONS =
      ClassDesc.of("ghcjvm.rts.RtsExceptions");
  private static final MethodTypeDesc MT_TAGTOENUM_HS_EXCEPTION =
      MethodTypeDesc.of(CD_void, CD_String, CD_Object);
  private static final MethodTypeDesc MT_TAGTOENUM_RAISE =
      MethodTypeDesc.of(CD_int, CD_TAGTOENUM_HS_EXCEPTION);
  private static final MethodTypeDesc MT_TAGTOENUM_OUT_OF_RANGE =
      MethodTypeDesc.of(CD_CON);

  /**
   * {@code tagToEnum# tag#} at the enumeration named by the op's {@code
   * result_tycon} (ADR 0017 D4): tag <i>t</i> denotes the constructor with
   * JSTG {@code tag == t+1} (GHC tags count from 0, JSTG tags are the
   * one-based {@code dataConTag}). The tag is bounds-checked as a signed
   * 64-bit {@code Int#} against {@code 0 <= t < n}; a tag outside the range
   * raises the {@link ghcjvm.rts.RtsExceptions#tagToEnumOutOfRange}
   * placeholder through the {@code raise#} protocol (a {@code "user"}
   * {@link ghcjvm.rts.HsException} via {@code Fiber.raise}), so {@code
   * catch#} observes it and the top handler renders the profile's {@code
   * target_defined.tagtoenum_out_of_range} class and message. Interim
   * (EF-1 revert to the disclosed CP-2 placeholder): a typed handler
   * cannot match it until the exception-roots slice retires the
   * placeholder (XU-D5), which owns that switch. No typed catchability
   * is claimed until then; TC-R2 and Goal 0026 AC4 stay open.
   *
   * <p>Table agreement (the named tycon exists, is an enumeration, lists
   * dense tags, every constructor has a descriptor) is the jstg2
   * validator's finding (M1/M5/M7); anything the reader admits but the
   * tables cannot resolve fails closed here with {@link Failure}.
   * In-range results are allocated exactly like a {@code con} occurrence
   * ({@link #allocate}), so {@code tagToEnum# t} behaves as the compiled
   * constructor literal. A literal out-of-range tag is still a runtime
   * raise, never a compile refusal (ADR 0017 D6).
   */
  private void emitTagToEnum(OpE op, Cont k, Method m) throws Failure {
    String name = op.op().name();
    // Defence in depth: the Spec result position is rep-polymorphic (the
    // table's bare `a`), so admission checks non-void only; the lowering
    // always delivers the lifted constructor, and anything else is refused
    // rather than trusted (the validator refuses it first on the merged tree).
    if (!op.resultReps().equals(List.of(Rep.LIFTED))) {
      throw new Failure(name + " declares a non-lifted result");
    }
    List<Ident> byTag = tagToEnumConstructors(op);
    int n = byTag.size();
    Val tagArg = argVal(op.args().get(0), m);
    Local tag;
    if (tagArg.local() != null) {
      if (tagArg.ref()) {
        throw new Failure(name + " expects a word-lane (Int#) tag argument");
      }
      tag = tagArg.local();
    } else if (tagArg.word() != null) {
      tag = m.alloc(false);
      m.cb.ldc(tagArg.word());
      m.cb.lstore(tag.slot());
    } else {
      throw new Failure(name + " tag argument has no value");
    }
    ClassLimits.requireMethodCode(owner == null ? name : owner.pretty(), 256 + 64 * n);
    CodeBuilder cb = m.cb;
    Label oor = cb.newLabel();
    Label done = cb.newLabel();
    // Signed 64-bit bounds check: t < 0 and t >= n both raise, including
    // tags that only fit after a truncating narrowing (AR-7: no silent l2i).
    cb.lload(tag.slot());
    cb.lconst_0();
    cb.lcmp();
    cb.iflt(oor);
    cb.lload(tag.slot());
    cb.ldc((long) n);
    cb.lcmp();
    cb.ifge(oor);
    // The dominating check pins 0 <= t < n, so this narrowing is exact.
    cb.lload(tag.slot());
    cb.l2i();
    List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
    List<Label> targets = new ArrayList<>();
    for (int t = 0; t < n; t++) {
      Label l = cb.newLabel();
      targets.add(l);
      cases.add(java.lang.classfile.instruction.SwitchCase.of(t, l));
    }
    cb.tableswitch(0, n - 1, oor, cases);
    Local result = m.alloc(true);
    for (int t = 0; t < n; t++) {
      cb.labelBinding(targets.get(t));
      allocate(byTag.get(t), List.of(), m);
      cb.astore(result.slot());
      cb.goto_(done);
    }
    cb.labelBinding(oor);
    cb.aload(1);
    cb.new_(CD_TAGTOENUM_HS_EXCEPTION);
    cb.dup();
    cb.ldc(ghcjvm.rts.HsException.USER);
    cb.invokestatic(CD_TAGTOENUM_RTS_EXCEPTIONS, "tagToEnumOutOfRange",
        MT_TAGTOENUM_OUT_OF_RANGE);
    cb.invokespecial(CD_TAGTOENUM_HS_EXCEPTION, "<init>", MT_TAGTOENUM_HS_EXCEPTION);
    cb.invokevirtual(CD_FIBER, "raise", MT_TAGTOENUM_RAISE);
    cb.ireturn();
    cb.labelBinding(done);
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * The {@code result_tycon} enumeration as constructor identities indexed
   * by zero-based tag: entry {@code t} is the constructor with JSTG {@code
   * tag == t+1}. Fails closed ({@link Failure}) on a missing field, an
   * unknown tycon, an empty or non-dense tag row, a constructor without a
   * descriptor, or a non-nullary constructor entry.
   */
  private List<Ident> tagToEnumConstructors(OpE op) throws Failure {
    Ident tc = op.resultTycon();
    if (tc == null) {
      throw new Failure("tagToEnum# without result_tycon");
    }
    Jstg.TyConEntry entry = doc.tycons().get(tc.key());
    if (entry == null) {
      throw new Failure("tagToEnum# names unknown tycon " + tc.pretty());
    }
    int n = entry.constructors().size();
    if (n == 0) {
      throw new Failure("tagToEnum# names empty tycon " + tc.pretty());
    }
    Map<Integer, Ident> byTag = new HashMap<>();
    for (int i = 0; i < n; i++) {
      Ident con = entry.constructors().get(i);
      int tag = entry.tags().get(i);
      Constructor descriptor = doc.constructors().get(con.key());
      if (descriptor == null) {
        throw new Failure("tagToEnum# constructor " + con.pretty() + " has no descriptor");
      }
      if (descriptor.tag() != tag) {
        throw new Failure("tagToEnum# constructor " + con.pretty() + " tag disagrees");
      }
      if (descriptor.repArity() != 0 || !descriptor.fieldReps().isEmpty()) {
        throw new Failure("tagToEnum# constructor " + con.pretty() + " is not nullary");
      }
      if (byTag.put(tag, con) != null) {
        throw new Failure("tagToEnum# tycon " + tc.pretty() + " repeats tag " + tag);
      }
    }
    List<Ident> ordered = new ArrayList<>(n);
    for (int t = 0; t < n; t++) {
      Ident con = byTag.get(t + 1);
      if (con == null) {
        throw new Failure("tagToEnum# tycon " + tc.pretty() + " has no tag " + (t + 1));
      }
      ordered.add(con);
    }
    return ordered;
  }

  /**
   * Push a {@link Abi#RETURN_POINT} frame for a non-tail continuation so a later
   * {@link Abi#RETURN} (including {@link ghcjvm.rts.ContinueResume}) resumes
   * {@code k} with live free variables restored (shared by catch# / mask* / MVar / STM).
   */
  private void pushReturnFrameIfNeeded(Cont k, Method m) throws Failure {
    if (k instanceof Tail) {
      return;
    }
    List<Ident> saved = List.copyOf(freeCont(k, m));
    List<Rep> results = valueReps(k);
    int returnLabel = returnBlock(k, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : saved) {
      Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
      }
    }
    for (Ident v : saved) {
      Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
      }
    }
    cb.aload(1);
    infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
  }

  /**
   * Run a nullary action (thunk / 1-void PAP / bare FUNCTION {@link ghcjvm.rts.Info})
   * by delivering the void step (ADR 0018 §4). Used by {@code catch#} io, {@code mask*},
   * and the STM callers. Thunks are forced with the void frame pushed (VD-2 case (a));
   * formal-0 FUNCTION Infos are entered with the void frame pushed, like THUNK.
   */
  private void enterNullary(int targetSlot, Method m) {
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(targetSlot);
    indyApply(cb, "applyVoid", MT_APPLY_VOID, BSM_VOID);
    cb.ireturn();
  }

  /**
   * Success path for {@code catch#} over a COMPILED frame: the pop-catch
   * {@link Abi#RETURN_POINT} declares the actual incoming result lanes (so
   * the live-extent rule keeps the in-flight results live), discards
   * popFrameInfo, compiledCatchInfo, trampoline, handler, then savedMask,
   * and {@link Abi#RETURN}s into the continuation frame below (or the
   * caller when catch was tail). The body touches only the Haskell stack;
   * the result registers pass through untouched.
   *
   * @param incoming the actual {@code op.resultReps()} incoming lanes
   */
  private int catchPopFrame(List<Rep> incoming) {
    int[] lanes = laneCountsOfReps(incoming);
    BlockSpec spec = newBlock(Abi.RETURN_POINT, "<catch-pop>");
    spec.wordArgs = lanes[0];
    spec.refArgs = lanes[1];
    spec.wordSlots = 0;
    spec.refSlots = 0;
    spec.body = cb -> {
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      cb.pop(); // pop-catch Info
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      cb.pop(); // compiledCatchInfo
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      cb.pop(); // trampoline
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      cb.pop(); // handlerClosure
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popW", MethodTypeDesc.of(CD_long));
      cb.pop2(); // savedMask
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    };
    return spec.label;
  }

  /**
   * Raise path trampoline: exception in {@code f.r[0]}, Haskell handler
   * closure in {@code f.r[1]} (both unwind-sent; no stack pop). Formal
   * arity 2 over 0W2R.
   */
  private int catchHandlerTrampoline() {
    BlockSpec spec = newBlock(Abi.FUNCTION, "<catch-handler>");
    spec.wordArgs = 0;
    spec.refArgs = 2;
    spec.formalArity = 2;
    spec.body = cb -> {
      Method hm = new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
      cb.aload(1);
      cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
      cb.iconst_1();
      cb.aaload();
      Local h = hm.alloc(true);
      cb.astore(h.slot());
      // F1: r1 is consumer-cleared scratch. The handler now lives in the
      // Java local; clear the register so the live-extent rule does not see
      // a stale ref above the applied handler's incoming lanes.
      cb.aload(1);
      cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
      cb.iconst_1();
      cb.aconst_null();
      cb.aastore();
      cb.aload(1);
      cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
      cb.iconst_0();
      cb.aaload();
      Local ex = hm.alloc(true);
      cb.astore(ex.slot());
      // S1 (ADR 0018 §4, VD-1b): the handler is \e s -> ... (formal 2). Push
      // the marker-only void frame BEFORE the lane apply, because applyRef may
      // ENTER or CONTINUE and the pending void lives only in that frame.
      cb.aload(1);
      cb.ldc(0);
      cb.ldc(1);
      cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
      Label vok = cb.newLabel();
      cb.ifne(vok);
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
      cb.ireturn();
      cb.labelBinding(vok);
      cb.aload(1);
      cb.invokestatic(CD_APPLY_FRAME, "voidFrame", MT_APPLY_FRAME_VOID);
      cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
      cb.aload(1);
      cb.aload(h.slot());
      cb.aload(ex.slot());
      indyApply(cb, "applyRef", MT_APPLY_REF, BSM_REF);
      cb.ireturn();
    };
    return spec.label;
  }

  // ============================================================= delivery

  private void deliver(List<Val> vals, Cont k, Method m) throws Failure {
    deliver(vals, k, m, null);
  }

  /**
   * Value delivery with otherwise-tail scheduling. Only the {@code Scrut}
   * arm threads {@code slot}; terminal arms are unchanged. A {@code null}
   * slot behaves exactly like the legacy entry.
   */
  private void deliver(List<Val> vals, Cont k, Method m, ChainSlot slot) throws Failure {
    // W27: every continuation leaves the straight-line run (tail return,
    // block transfer, or case dispatch): flush the exact block bytes so the
    // counter is exact at the safe point. No-op when nothing accumulated.
    flushAllocCharge(m);
    switch (k) {
      case Tail t -> {
        writeResults(vals, m);
        m.cb.ldc(Abi.RETURN);
        m.cb.ireturn();
      }
      case ToBlock tb -> transfer(tb.label(), vals, tb.free(), m, Abi.CONTINUE);
      case Scrut s -> bindAndDispatch(s.caseE(), vals, s.outer(), m, false, slot);
    }
  }

  /** Write values then free variables to registers, set next, return status. */
  private void transfer(int label, List<Val> vals, List<Ident> free, Method m, int status) throws Failure {
    // W27: block exit — the counter must observe every allocation that ran.
    flushAllocCharge(m);
    writeTransfer(label, vals, free, m);
    m.cb.ldc(status);
    m.cb.ireturn();
  }

  /** A transfer inside a recursive group: a backedge (ADR 0012 section 5). */
  private void backedge(int label, List<Val> vals, List<Ident> free, Method m) throws Failure {
    // W27: block exit — flush before the register spill and yield poll.
    flushAllocCharge(m);
    writeTransfer(label, vals, free, m);
    continueOrYield(m);
  }

  private void writeTransfer(int label, List<Val> vals, List<Ident> free, Method m) throws Failure {
    List<Val> all = new ArrayList<>(vals);
    for (Ident v : free) {
      all.add(new Val(m.local(v), null));
    }
    writeArgs(all, m);
    setNext(infoLoad(label), m);
  }

  /**
   * Return CONTINUE after decrementing the fuel, or YIELD when it reaches
   * zero. The registers and {@code f.next} are already written, so the
   * dispatcher resumes at the target either way.
   */
  private static void continueOrYield(Method m) {
    // W27: the yield arm suspends across a dispatcher visit — flush first.
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    Label go = cb.newLabel();
    pollFuel(m, go);
    flushFuel(m);
    cb.ldc(Abi.YIELD);
    cb.ireturn();
    cb.labelBinding(go);
    cb.ldc(Abi.CONTINUE);
    cb.ireturn();
  }

  /**
   * W12-4: shared unconditional-yield helper. Writes the register image
   * plus {@code f.next} and returns {@code YIELD}, for fuel-exhaustion
   * spill paths in loop backedges ({@link #selfTailCall}, {@link
   * #selfTailCallFunValue}, {@link #selfTailCallJoin}) and multi-join
   * state transitions. The registers and {@code f.next} are fully written
   * before the yield, and a hoisted fuel local is flushed first, so the
   * dispatcher resumes at the target with identical state either way
   * (INV-STACK-003 holds: no unique live Haskell state stays only in Java
   * locals at the safe point).
   */
  private void yieldAt(int label, List<Val> regVals, Method m) throws Failure {
    // W27: dispatcher-visible yield — the counter must be exact across it.
    flushAllocCharge(m);
    flushFuel(m);
    writeArgs(regVals, m);
    setNext(infoLoad(label), m);
    m.cb.ldc(Abi.YIELD);
    m.cb.ireturn();
  }

  /**
   * W12-4: start caching {@code f.fuel} in a method local. Emitted once per
   * block-method entry, ahead of the loop dispatch head, so backedges skip
   * it and poll the local instead of the field. Ordinary methods never call
   * this (their {@link #tickFuel} traffic is shape-pinned); the multi-join
   * state machine calls it once at entry. Idempotent per method.
   */
  private static void hoistFuel(Method m) {
    if (m.fuelHoist != null) {
      return;
    }
    m.fuelHoist = m.alloc(false);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.lstore(m.fuelHoist.slot());
  }

  /**
   * W12-4: write a hoisted fuel local back to {@code f.fuel} ahead of a
   * dispatcher-visible exit (yield, and the register spill before it). A
   * no-op in ordinary methods, so legacy emission is byte-identical.
   */
  private static void flushFuel(Method m) {
    if (m.fuelHoist == null) {
      return;
    }
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.lload(m.fuelHoist.slot());
    cb.putfield(CD_FIBER, "fuel", CD_long);
  }

  /**
   * W12-4: backedge fuel poll. In ordinary methods this is exactly {@link
   * #tickFuel} (field decrement, comparison against zero left on the stack);
   * with a hoisted local it decrements the local instead, leaving the same
   * comparison. Yields (falls through) when the new value is not positive,
   * matching every legacy poll: at zero fuel the arguments ride the
   * registers across the yield.
   */
  private static void pollFuel(Method m, Label go) {
    // W27: the fall-through arm yields across a dispatcher visit, and a
    // backedge poll also bounds straight-line accumulation across loop
    // iterations — flush the exact bytes charged so far.
    flushAllocCharge(m);
    CodeBuilder cb = m.cb;
    if (m.directLane) {
      // Wave 19 Track 4: while SP_SINGLE_FIBER_UNBOUNDED holds and fuel is
      // fresh, skip the decrement entirely (zero fuel traffic on the
      // backedge). Every falsifying transition invalidates the guard
      // BEFORE delivery, so an interrupt/throwTo/second-fiber takes the
      // legacy lane at the next backedge and the loop still terminates
      // promptly. The fuel>0 conjunct preserves exact legacy exhaustion:
      // fuel spent through tryEnterDirect (or a prior invalid era) still
      // decrements into the yield.
      cb.invokestatic(CD_INFO, "isSingleFiberUnbounded", MethodTypeDesc.of(ghcjvm_boolean()));
      Label slow = cb.newLabel();
      cb.ifeq(slow);
      cb.aload(1);
      cb.getfield(CD_FIBER, "fuel", CD_long);
      cb.lconst_1();
      cb.lcmp();
      cb.ifle(slow);
      cb.goto_(go);
      cb.labelBinding(slow);
    }
    if (m.fuelHoist != null) {
      cb.lload(m.fuelHoist.slot());
      cb.lconst_1();
      cb.lsub();
      cb.dup2();
      cb.lstore(m.fuelHoist.slot());
      cb.lconst_0();
      cb.lcmp();
    } else {
      tickFuel(cb);
    }
    cb.ifgt(go);
  }

  /**
   * W20-1: counted-loop / basic-block hoisting for tight scalar
   * {@code ByteArray} byte loops. The JIT cannot hoist
   * {@code lengthOwner.pin} (volatile), {@code inlineLength} (volatile), or
   * {@code heapView} (volatile + allocation) across an index loop on its own;
   * generated loops call
   * {@code ByteArray.countedLoopView(ba)} once before the loop to hoist
   * {@code words}/{@code length}/{@code pin == null} into locals, then guard
   * the fast lane with {@code ByteArray.countedLoopSingleCap(view)} (the
   * single-capability zero-volatile {@code words[]} lane, race-free, C2
   * vectorizable/loop-unrollable) and fall back to the exact D2 locked body
   * on any doubt. {@code lazy heapView} stays allocated only for
   * multi-capability / unaligned / FFM callers.
   *
   * <p>W21-5: counted-loop hoist classification (replaces the dead W20-1
   * {@code countedLoopHoistNote} string).
   * {@code countedLoopHoistNote} string). True when {@code fn}/{@code cl}
   * is a top-level self-recursive loop over exactly one lifted {@code
   * ByteArray} formal with no void formals whose body applies a byte-array
   * scalar primop: every direct self-call threads the array formal at its
   * own index (so the loop-head slot always holds the same array), which
   * lets {@link #maybeHoistCountedLoop} float one {@code countedLoopView}
   * allocation to the loop preheader while the byte-primop sites select
   * the zero-volatile {@code words[]} lane with a legacy fallback. Total
   * and fail-closed: shadowing, multiple arrays, void formals, and
   * non-conforming call shapes all refuse.
   */
  static boolean isCountedByteLoopFn(Ident fn, Closure cl) {
    try {
      if (fn == null || cl == null || cl.args() == null) {
        return false;
      }
      String selfKey = fn.key();
      String arrayKey = null;
      int arrayIdx = -1;
      List<Binder> formals = cl.args();
      for (int i = 0; i < formals.size(); i++) {
        Binder b = formals.get(i);
        if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
          return false;
        }
        if (Rep.LIFTED.equals(b.reps().get(0))) {
          if (arrayKey != null) {
            return false;
          }
          arrayKey = b.id().key();
          arrayIdx = i;
        }
      }
      if (arrayKey == null) {
        return false;
      }
      return scanCountedBody(cl.body(), selfKey, arrayKey, arrayIdx,
          formals.size(), new java.util.HashSet<>(), false);
    } catch (RuntimeException e) {
      return false;
    }
  }

  /** Byte-array scalar primops eligible for the hoisted view lane. */
  private static final java.util.Set<String> COUNTED_BYTE_PRIMOPS =
      java.util.Set.of("readWord8Array#", "writeWord8Array#");

  private static boolean scanCountedBody(Expr e, String selfKey, String arrayKey,
      int arrayIdx, int arity, java.util.Set<String> shadowed, boolean nestedFn) {
    // found[0]: a direct self-call threading the array; found[1]: a
    // hoist-eligible byte primop. Both are required: no loop, or no
    // primop sites, means no hoist.
    boolean[] found = new boolean[] {false, false};
    if (!walkCounted(e, selfKey, arrayKey, arrayIdx, arity, shadowed, nestedFn, found)) {
      return false;
    }
    return found[0] && found[1];
  }

  private static boolean walkCounted(Expr e, String selfKey, String arrayKey,
      int arrayIdx, int arity, java.util.Set<String> shadowed, boolean nestedFn,
      boolean[] found) {
    if (e == null) {
      return true;
    }
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(selfKey)) {
        if (!nestedFn) {
          found[0] = true;
          if (a.args().size() != arity) {
            return false;
          }
          Arg at = a.args().get(arrayIdx);
          if (!(at instanceof VarArg v) || !v.id().key().equals(arrayKey)) {
            return false;
          }
        }
      }
      return true;
    }
    if (e instanceof OpE o) {
      if ("primop".equals(o.op().k()) && COUNTED_BYTE_PRIMOPS.contains(o.op().name())) {
        found[1] = true;
      }
      return true;
    }
    if (e instanceof CaseE c) {
      if (!walkCounted(c.scrut(), selfKey, arrayKey, arrayIdx, arity, shadowed, nestedFn, found)) {
        return false;
      }
      for (Alt alt : c.alts()) {
        java.util.Set<String> under = new java.util.HashSet<>(shadowed);
        if (c.binder() != null) {
          under.add(c.binder().id().key());
        }
        if (alt.binders() != null) {
          for (Binder bd : alt.binders()) {
            under.add(bd.id().key());
          }
        }
        if (!walkCounted(alt.rhs(), selfKey, arrayKey, arrayIdx, arity, under, nestedFn, found)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      java.util.Set<String> under = new java.util.HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        String bk = b.binder().id().key();
        if (bk.equals(selfKey) || bk.equals(arrayKey)) {
          return false;
        }
        under.add(bk);
      }
      boolean innerFn = nestedFn;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          innerFn = true;
          java.util.Set<String> scope = new java.util.HashSet<>(under);
          for (Ident v : cl.free()) {
            scope.add(v.key());
          }
          for (Binder a : cl.args()) {
            if (a.id().key().equals(selfKey) || a.id().key().equals(arrayKey)) {
              return false;
            }
            scope.add(a.id().key());
          }
          if (!walkCounted(cl.body(), selfKey, arrayKey, arrayIdx, arity, scope, true, found)) {
            return false;
          }
        }
      }
      return walkCounted(l.body(), selfKey, arrayKey, arrayIdx, arity, under, innerFn, found);
    }
    if (e instanceof TickE t) {
      return walkCounted(t.body(), selfKey, arrayKey, arrayIdx, arity, shadowed, nestedFn, found);
    }
    return true;
  }

  /** W21-5: hoisted counted-loop views installed by {@link #maybeHoistCountedLoop}. */
  static long countedLoopHoists = 0;

  /**
   * W21-5: loop-preheader hoist for classified counted loops. Hoists one
   * {@code ByteArray.countedLoopView(array)} allocation ahead of the loop
   * head (backedges target the head, so the hoist runs once per call) and
   * records the view plus the array local on the method for the
   * byte-primop sites. The hoist tolerates a non-{@code ByteArray} actual
   * argument: the view folds to {@code null} and every site takes the
   * legacy lane, preserving crash behavior bit-for-bit (the reference
   * lane would raise at the first primop instead).
   */
  private void maybeHoistCountedLoop(Ident fn, Closure cl, Method m) throws Failure {
    if (!isCountedByteLoopFn(fn, cl)) {
      return;
    }
    String arrayKey = null;
    for (Binder b : cl.args()) {
      if (Rep.LIFTED.equals(b.reps().get(0))) {
        arrayKey = b.id().key();
      }
    }
    if (arrayKey == null) {
      return;
    }
    Local arr;
    try {
      arr = m.local(new Ident(arrayKey, "", null, null, "", arrayKey, "", -1));
    } catch (Failure e) {
      return;
    }
    if (!arr.ref()) {
      return;
    }
    CodeBuilder cb = m.cb;
    Local view = m.alloc(true);
    m.countedLoopArray = arr;
    m.countedLoopView = view;
    Label isBa = cb.newLabel();
    Label done = cb.newLabel();
    cb.aload(arr.slot());
    cb.instanceOf(CD_BA);
    cb.ifeq(isBa);
    cb.aload(arr.slot());
    cb.checkcast(CD_BA);
    cb.invokestatic(CD_BA, "countedLoopView", MT_COUNTED_LOOP_VIEW);
    cb.goto_(done);
    cb.labelBinding(isBa);
    cb.aconst_null();
    cb.labelBinding(done);
    cb.astore(view.slot());
    countedLoopHoists++;
  }

  /**
   * W21-5: counted-loop byte-primop lane. When the method carries a hoisted
   * view and the array operand is the hoisted array local, emit the
   * view-guarded {@code words[]} call with exact legacy fallback;
   * otherwise return false so the generic lane runs.
   */
  private boolean tryCountedLoopByteOp(OpE op, Cont k, Method m, ChainSlot slot)
      throws Failure {
    String name = op.op().name();
    boolean isRead = name.equals("readWord8Array#");
    if (!isRead && !name.equals("writeWord8Array#")) {
      return false;
    }
    if (m.countedLoopView == null || m.countedLoopArray == null) {
      return false;
    }
    int want = isRead ? 2 : 3;
    if (op.args().size() != want) {
      return false;
    }
    Val arr = argVal(op.args().get(0), m);
    if (arr.local() == null || !arr.local().ref()
        || arr.local().slot() != m.countedLoopArray.slot()) {
      return false;
    }
    Val idx = wordOperand(op.args().get(1), m);
    if (idx == null) {
      return false;
    }
    CodeBuilder cb = m.cb;
    cb.aload(arr.local().slot());
    cb.aload(m.countedLoopView.slot());
    cb.lload(idx.local().slot());
    if (isRead) {
      cb.invokestatic(CD_BA_OPS, "indexWord8Hoisted", MT_INDEX_WORD8_HOISTED);
      Local res = m.alloc(false);
      cb.lstore(res.slot());
      deliver(List.of(new Val(res, null)), k, m, slot);
    } else {
      Val val = wordOperand(op.args().get(2), m);
      if (val == null) {
        return false;
      }
      cb.lload(val.local().slot());
      cb.invokestatic(CD_BA_OPS, "writeWord8Hoisted", MT_WRITE_WORD8_HOISTED);
      deliver(List.of(), k, m, slot);
    }
    return true;
  }

  /**
   * A word-lane operand: an unboxed local, or a literal materialized into
   * a fresh temp (mirroring the generic primop lane). Null on any doubt.
   */
  private Val wordOperand(Arg a, Method m) throws Failure {
    Val v = argVal(a, m);
    if (v.local() != null) {
      return v.local().ref() ? null : v;
    }
    if (v.word() == null) {
      return null;
    }
    Local t = m.alloc(false);
    m.cb.ldc(v.word());
    m.cb.lstore(t.slot());
    return new Val(t, null);
  }

  /**
   * W20-1: speculative unboxed {@code IS} loop accumulator hook. Strict
   * {@code IS}-closed {@code Integer} tail loops
   * ({@code integerFromInt} + {@code add}/{@code sub}/{@code xor}/
   * {@code and}/{@code or}) validate via
   * {@link BigNatIntrinsic#isSpeculativeLoopAccum} and lower the accumulator
   * to an unboxed {@code long} register with overflow deopt to heap
   * {@code Integer} (same predicate as the per-op IS speculation).
   *
   * <p>W21-5: wired. {@link SpeculativeIsLoopLowering} consults this hook
   * for every update operator when validating a loop candidate.
   */
  static boolean isSpeculativeIsLoopOp(String fnName) {
    return BigNatIntrinsic.isSpeculativeLoopAccum(fnName);
  }

  /**
   * W20-1: ASCII {@code byte[]} show consumer fusion hook. {@code length}
   * over {@code show (n :: Integer)} folds to
   * {@code BigNatOps.integerShowLength}, and strict {@code foldl'} char-folds
   * scan the {@code integerToStringBytes#} primop box via
   * {@link FoldShowLowering} with no {@code Con.R2} {@code (:)} cells
   * (the {@code BigNatOps.foldShowBytes} entry serves the same byte scan to
   * direct Java callers with a {@code AsciiStep} step).
   *
   * <p>W21-5: wired. The show-producer match in
   * {@code BigNatIntrinsic.showProducerArg} consults this hook, the
   * {@code length}-of-{@code show} prelude emits the fused call, and the
   * {@code foldl'}-over-{@code show} consumer loop rewrites in
   * {@code letInline} through {@link FoldShowLowering}.
   */
  static boolean isShowFusionOp(String fnName) {
    return BigNatIntrinsic.isShowFusionOp(fnName);
  }

  // (pollFuel callers own their continue label: create it, poll into it,
  // and bind it after the yield arm, exactly as continueOrYield does.)

  /** Decrement {@code f.fuel}; leave the comparison of the new value with zero on the stack. */
  private static void tickFuel(CodeBuilder cb) {
    cb.aload(1);
    cb.dup();
    cb.getfield(CD_FIBER, "fuel", CD_long);
    cb.lconst_1();
    cb.lsub();
    cb.dup2_x1();
    cb.putfield(CD_FIBER, "fuel", CD_long);
    cb.lconst_0();
    cb.lcmp();
  }

  private void bindAndDispatch(CaseE c, List<Val> vals, Cont outer, Method m) throws Failure {
    bindAndDispatch(c, vals, outer, m, false, null);
  }

  /**
   * W3-1: restore the sibling scope snapshot taken before one {@code alg}
   * alternative. Pattern binders and nested lets/joins of the just-lowered
   * alternative stay in their (now dead, but correctly referenced) slots;
   * the next sibling and the default lower against the pre-alternative
   * scope. Restores only lexical scope ({@code locals}, {@code repEnv},
   * {@code joins}, {@code fns}, {@code zeroWidth}) and leaves the
   * per-method inline-case budget ({@code m.inlinedCases}) cumulative
   * across the entire method. Emits no bytecode.
   */
  private static void restoreSiblingScope(Method m, Map<String, Local> locals, Map<String, Rep> reps,
      Map<String, Join> joins, Map<String, LocalFn> fns, Set<String> zeroWidth,
      Map<String, InlineJoin> inlineJoins) {
    m.locals.clear();
    m.locals.putAll(locals);
    m.repEnv.clear();
    m.repEnv.putAll(reps);
    m.joins.clear();
    m.joins.putAll(joins);
    m.fns.clear();
    m.fns.putAll(fns);
    m.zeroWidth.clear();
    m.zeroWidth.addAll(zeroWidth);
    m.inlineJoins.clear();
    m.inlineJoins.putAll(inlineJoins);
  }

  /**
   * ENTER a possible thunk, then resume case dispatch on the evaluated value.
   * The return block calls {@link #bindAndDispatch} with {@code entered=true}
   * so a constructor is not re-entered forever.
   */
  private void enterThenCase(Val target, CaseE c, Cont outer, Method m) throws Failure {
    // W27: the reserve-fail and ENTER exits below leave this method —
    // flush first so neither path loses the straight-line prefix bytes.
    flushAllocCharge(m);
    Cont after = new Scrut(c, outer);
    List<Ident> saved = List.copyOf(freeCont(after, m));
    List<Rep> results = List.of(Rep.LIFTED);
    int returnLabel = enterReturnBlock(c, outer, saved, results, m);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(CD_FIBER, "reserve", MethodTypeDesc.of(ghcjvm_boolean(), CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    if (useOutliner(m)) {
      // Wave 19 Track 4: outline the cold continuation materialization into
      // a shared per-shape helper so the hot $direct body stays under
      // FreqInlineSize. Identical push order and values; only the call
      // shape differs.
      emitSlowPushRet(saved, savedLanes, returnLabel, m);
    } else {
      for (Ident v : saved) {
        Local l = m.local(v);
        if (!l.ref()) {
          cb.aload(1);
          cb.lload(l.slot());
          cb.invokevirtual(CD_FIBER, "pushW", MethodTypeDesc.of(CD_void, CD_long));
        }
      }
      for (Ident v : saved) {
        Local l = m.local(v);
        if (l.ref()) {
          cb.aload(1);
          cb.aload(l.slot());
          cb.invokevirtual(CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));
        }
      }
      cb.aload(1);
      infoLoad(returnLabel).accept(cb);
      cb.invokevirtual(CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, CD_INFO));
    }
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
    cb.ldc(0);
    load(target, cb);
    cb.aastore();
    cb.ldc(Abi.ENTER);
    cb.ireturn();
  }

  /**
   * W21-1 depth-1 gate for budgeted inline in an ENTER resume. Admits one
   * inline split only when the parent method is itself inline-armed with a
   * clean split budget (depth-1: never a resumed resume), the continuation
   * is a tail (only tail resumes can take the tier-1 path), and the resumed
   * case fits comfortably below the Wave 3 method-size pins (bounded
   * transitive node estimate). The alternative-count cap lives on the
   * nested split itself ({@link Method#canInlineCase}); the outer case
   * only needs the node budget, so a wide-but-small outer dispatch (the
   * parser/lattice shape) still admits its nested fast path. Anything
   * deeper or larger refuses, keeping the legacy enter-then-return shape
   * with no method bloat.
   */
  private static boolean allowResumeInlineCase(CaseE c, Cont outer, Method m) {
    if (!(outer instanceof Tail)) {
      return false;
    }
    if (!m.allowInlineCase || m.inlinedCases != 0) {
      return false;
    }
    return provenCaseNodes(c, MAX_RESUME_INLINE_NODES, 1) <= MAX_RESUME_INLINE_NODES;
  }

  /** Return block after ENTER: restore locals, take the evaluated scrutinee, dispatch. */
  private int enterReturnBlock(CaseE c, Cont outer, List<Ident> saved, List<Rep> results, Method m)
      throws Failure {
    requireNoPlusEscape(saved, m, "enter then case " + c.binder().id().pretty());
    BlockSpec spec = newBlock(Abi.RETURN_POINT, "<enter then case " + c.binder().id().pretty() + ">");
    int[] resultLanes = laneCountsOfReps(results);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    spec.wordArgs = resultLanes[0];
    spec.refArgs = resultLanes[1];
    spec.wordSlots = savedLanes[0];
    spec.refSlots = savedLanes[1];
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    Map<String, Join> joins = new HashMap<>(m.joins);
    Map<String, LocalFn> fns = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    // P1: snapshot WHNF with the outerLocals copy: the resume restores the
    // exact spilled values; later emission in m must not leak in.
    Set<Local> enterWhnf = Set.copyOf(m.knownWhnf);
    spec.body = cb -> guarded(() -> {
      Method rm = new Method(cb, joins, fns, known);
      rm.callerKey = m.callerKey;
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      cb.pop(); // the return Info itself
      List<Ident> refs = new ArrayList<>();
      List<Ident> words = new ArrayList<>();
      for (Ident v : saved) {
        (outerLocals.get(v.key()).ref() ? refs : words).add(v);
      }
      for (int i = refs.size() - 1; i >= 0; i--) {
        Local l = rm.alloc(true);
        rm.locals.put(refs.get(i).key(), l);
        rm.repEnv.put(refs.get(i).key(), outerReps.get(refs.get(i).key()));
        cb.aload(1);
        cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
        cb.astore(l.slot());
      }
      for (int i = words.size() - 1; i >= 0; i--) {
        Local l = rm.alloc(false);
        rm.locals.put(words.get(i).key(), l);
        rm.repEnv.put(words.get(i).key(), outerReps.get(words.get(i).key()));
        cb.aload(1);
        cb.invokevirtual(CD_FIBER, "popW", MethodTypeDesc.of(CD_long));
        cb.lstore(l.slot());
      }
      Counter ctr = new Counter();
      List<Val> vals = new ArrayList<>();
      for (Rep r : results) {
        Local l = rm.alloc(r.isRef());
        loadParam(cb, l, ctr);
        vals.add(new Val(l, null));
      }
      // W8-3 Cause C: keep the W3-1 budget pinned — nested cases in the
      // resume keep taking enter-then-return blocks (Wave3CodegenPerfCheck
      // w3n/w3b pin "never a further inline split" per return block), never
      // a second inline copy. The proven-WHNF skip needs no inline flag:
      // when a restored local is statically proven WHNF it dispatches
      // inline with no return block at all (word-bitops:wrapper with a
      // let-bound second box). Saved locals carry the same Haskell values,
      // so their WHNF status propagates to the restored slots.
      // W21-1 depth-1 exception to the rule above: when the resume is
      // small (bounded well below the Wave 3 method-size pins) the
      // return block admits exactly one inline split, so a nested
      // parser/lattice case avoids a second spill round-trip. Deeper
      // nesting or a large continuation keeps the legacy false.
      // P1: snapshot enterWhnf taken at enter emission.
      propagateWhnf(enterWhnf, rm, outerLocals, saved);
      rm.allowInlineCase = allowResumeInlineCase(c, outer, m);
      if (rm.allowInlineCase) {
        rm.inlinedCases = 2;
      }
      bindAndDispatch(c, vals, outer, rm, true);
    });
    return spec.label;
  }

  /**
   * @param entered when true, {@code vals} are already the result of ENTER (a
   *     constructor or other evaluated value); do not ENTER again.
   */
  private void bindAndDispatch(CaseE c, List<Val> vals, Cont outer, Method m, boolean entered) throws Failure {
    bindAndDispatch(c, vals, outer, m, entered, null);
  }

  /**
   * Case dispatch with otherwise-tail scheduling.
   *
   * @param entered when true, {@code vals} are already the result of ENTER (a
   *     constructor or other evaluated value); do not ENTER again.
   * @param slot when non-{@code null}, a prim/alg arm ending in an
   *     otherwise-tail stashes its next default here ({@code advanced=true})
   *     and returns instead of recursing, for the {@link #otherwise}
   *     driver to advance to; a {@code null} slot takes the legacy
   *     recursive path. Alternative bodies always lower with a {@code
   *     null} slot.
   */
  private void bindAndDispatch(CaseE c, List<Val> vals, Cont outer, Method m, boolean entered,
      ChainSlot slot) throws Failure {
    String t = c.altType().t();
    // Admission normally refuses cross-kind arms. Keep direct/forced-verdict
    // lowering typed as well: never ignore an arm or read absent metadata.
    for (Alt alt : c.alts()) {
      boolean allowed = switch (t) {
        case "poly" -> alt.c().equals("default");
        case "prim" -> alt.c().equals("default") || alt.c().equals("lit");
        case "alg", "multi" -> alt.c().equals("default") || alt.c().equals("data");
        default -> true; // Existing alternative-type refusal remains below.
      };
      if (!allowed) {
        throw new Failure("case " + t + " cannot dispatch alternative " + alt.c());
      }
    }
    CodeBuilder cb = m.cb;
    // A continuation shared by several alternatives becomes a join block, so
    // it is emitted once rather than once per alternative.
    if (c.alts().size() > 1 && outer instanceof Scrut s) {
      outer = materialize(s, m, c);
    }
    // Shared predicate: unlifted/addr/vec binders (and void binders over
    // unlifted/addr/vec primop results) never enter; see isNoEnterCase.
    boolean noEnter = isNoEnterCase(c);
    // W8-3: a scrutinee already in this method that is a direct Con (the
    // inline fast path) or statically proven WHNF dispatches without ENTER.
    boolean inlineProven = false;
    if (!entered && (t.equals("alg") || t.equals("poly")) && !vals.isEmpty() && vals.get(0).ref()
        && !noEnter) {
      Val target = vals.get(0);
      // W8-3 Cause A: statically proven WHNF (direct ConE scrutinee, or a
      // slot recorded in knownWhnf: let-bound Con/Pap or an evaluated case
      // binder — never a Thunk, not even an evaluated Thunk indirection,
      // because the entered path casts directly to Con). ENTER is
      // unnecessary: dispatch inline with entered=true. No slow path is
      // emitted at all, so neither tail position nor allocatesNoBlocks
      // gates this; the per-method proven skip-count budget PLUS the
      // alternative-count and transitive/cumulative AST budgets bound
      // dispatch-header growth (no BlockSpec duplication), so huge
      // multi-hundred-arm switches fall back to enterThenCase return blocks.
      // INV-STACK-001..005: locals stay intact, every path ireturns, and no
      // unique live state hides in Java locals (the value is already WHNF,
      // so skipping ENTER crosses no safe point that pending work needs).
      boolean staticWhnf = c.scrut() instanceof ConE
          || (target.local() != null && m.knownWhnf.contains(target.local()));
      if (staticWhnf) {
        int[] whnfCost = new int[1];
        if (allowProvenSkip(c, m, whnfCost)) {
          m.provenSkips++;
          m.inlinedWhnfNodes += whnfCost[0];
          bindAndDispatch(c, vals, outer, m, true);
          return;
        }
      }
      boolean tier1 = m.canInlineCase(c, outer);
      int[] sharedCost = new int[1];
      // Wave 9-3 tier-2: the same fast path for cases whose alternatives need
      // blocks, bounded by the small-duplication budget. Tier-1 keeps
      // priority; tier-2 additionally charges the cumulative inline budget.
      boolean tier2 = !tier1 && m.canInlineSharedCase(c, outer, sharedCost);
      if (tier1 || tier2) {
        // W3-1: evaluated-scrutinee fast path. A scrutinee that is already
        // a WHNF Con skips the spill/ENTER/return-block round trip and
        // dispatches inline with every local intact, so a recursive call in
        // tail position still sees this method's loop head.
        // W8-3 Cause B: a settled evaluated-thunk indirection over a Con
        // takes the same fast edge. unwrapWhnfOrNull is the single public
        // acquire read (W19-3; INV-RTS-004, mirroring Thunk.enter): one
        // getAcquire replaces the old stateAcquire/payload pair, and null
        // (unevaluated, black-holed, raising, suspended, or null-payload)
        // keeps the slow path below with its update frames and black-hole
        // semantics (INV-RTS-002). No safe point is crossed on the fast edge.
        m.inlinedCases++;
        if (tier2) {
          m.inlinedWhnfNodes += sharedCost[0];
        }
        Local dispatch = m.alloc(true);
        Label notThunk = cb.newLabel();
        Label check = cb.newLabel();
        Label slow = cb.newLabel();
        Label go = cb.newLabel();
        // Normalize first: an evaluated-thunk indirection over any payload
        // is replaced by its payload (one acquire read, INV-RTS-004);
        // anything else rides through unchanged. Exactly one instanceof-Con
        // follows, so the W3-1 per-split shape is unchanged.
        load(target, cb);
        cb.instanceOf(CD_THUNK);
        cb.ifeq(notThunk);
        load(target, cb);
        cb.checkcast(CD_THUNK);
        cb.invokevirtual(CD_THUNK, "unwrapWhnfOrNull", MT_THUNK_UNWRAP);
        cb.astore(dispatch.slot());
        cb.aload(dispatch.slot());
        cb.ifnull(slow);
        cb.goto_(check);
        cb.labelBinding(notThunk);
        load(target, cb);
        cb.astore(dispatch.slot());
        cb.labelBinding(check);
        cb.aload(dispatch.slot());
        cb.instanceOf(CD_CON);
        cb.ifne(go);
        cb.labelBinding(slow);
        enterThenCase(target, c, outer, m);
        cb.labelBinding(go);
        List<Val> unwrapped = new ArrayList<>(vals.size());
        unwrapped.add(new Val(dispatch, null));
        for (int i = 1; i < vals.size(); i++) {
          unwrapped.add(vals.get(i));
        }
        vals = unwrapped;
        inlineProven = true;
      } else {
        enterThenCase(target, c, outer, m);
        return;
      }
    }
    if (t.equals("multi")) {
      // SHOW-A1 D5 hardening: unreachable under the F3 interception (which
      // precedes dispatch), but a future path reaching here with [] must
      // refuse cleanly, not IOOBE.
      if (c.alts().isEmpty()) {
        throw new Failure("empty case alternatives lower as the scrutinee, never dispatch");
      }
      Alt alt = c.alts().get(c.alts().size() - 1);
      int need = 0;
      for (Binder b : alt.binders()) {
        if (!isVoidFormal(b)) {
          need++;
        }
      }
      if (need > vals.size()) {
        throw new Failure("multi alternative needs " + need + " values, got " + vals.size());
      }
      int vi = 0;
      for (Binder b : alt.binders()) {
        Local l = m.bind(b);
        if (l != null) {
          load(vals.get(vi++), cb);
          store(l, cb);
        }
      }
      expr(alt.rhs(), outer, m, null);
      return;
    }
    Local scrut = null;
    if (!vals.isEmpty()) {
      scrut = m.bind(c.binder());
      if (scrut == null) {
        scrut = m.alloc(vals.get(0).ref());
      }
      load(vals.get(0), cb);
      store(scrut, cb);
      // W8-3 Cause A: in alg/poly position this slot now holds evaluated
      // WHNF — the ENTER result (entered), the runtime-proved Con (inline
      // fast path), or the statically proven value (proven skip). Pattern
      // binders (readFields) and prim/multi binders are never marked: fields
      // may be thunks and words are not closures at all.
      if ((t.equals("alg") || t.equals("poly")) && (entered || inlineProven)) {
        m.knownWhnf.add(scrut);
      }
    }
    Alt deflt = null;
    List<Alt> alts = new ArrayList<>();
    for (Alt a : c.alts()) {
      if (a.c().equals("default")) {
        deflt = a;
      } else {
        alts.add(a);
      }
    }
    switch (t) {
      case "poly" -> {
        if (deflt == null) {
          throw new Failure("polymorphic case without a default");
        }
        expr(deflt.rhs(), outer, m, null);
      }
      case "prim" -> {
        // W11-1: dense literal dispatch through a JVM switch (no per-arm
        // compare chain). Only integer/word/char keys switch; float/double
        // (value equality: -0.0 == 0.0, NaN matches nothing) and every other
        // literal keeps the legacy chain, as does any duplicate or
        // out-of-int32-range key (first-match semantics preserved exactly).
        List<Long> primKeys = switchKeys(alts);
        if (primKeys != null) {
          emitPrimSwitch(scrut, alts, primKeys, deflt, outer, m, slot);
          break;
        }
        for (Alt a : alts) {
          Label next = cb.newLabel();
          compareLiteral(cb, scrut, a.lit());
          cb.ifne(next);
          expr(a.rhs(), outer, m, null);
          cb.labelBinding(next);
        }
        if (slot != null) {
          slot.next = deflt;
          slot.outer = outer;
          slot.advanced = true;
          return;
        }
        otherwise(deflt, outer, m);
      }
      case "alg" -> {
        // A DEFAULT-only algebraic case dispatches nothing: the scrutinee
        // is already WHNF — either the W3-1 inline path proved it a Con, or
        // enterThenCase forced it — but WHNF is not necessarily a Con —
        // GHC leaves a single-method dictionary as a bare function Pap
        // forced and bound as-is here (T5913/T7126 superclass selection).
        // A checkcast would fault on such values.
        // W11-1: dense tag dispatch through a JVM switch (three or more
        // data alternatives, distinct tags). Duplicate tags keep the legacy
        // first-match chain; the DEFAULT-only case above is untouched (Pap
        // single-method dictionary: no checkcast, T5913/T7126).
        List<Integer> switchTags = algSwitchTags(alts);
        if (switchTags != null) {
          // W3-1 sibling scoping: snapshot before the first alternative;
          // each arm restores it identically to the legacy chain.
          Map<String, Local> sibLocals = new HashMap<>(m.locals);
          Map<String, Rep> sibReps = new HashMap<>(m.repEnv);
          Map<String, Join> sibJoins = new HashMap<>(m.joins);
          Map<String, LocalFn> sibFns = new HashMap<>(m.fns);
          Set<String> sibZero = new HashSet<>(m.zeroWidth);
          Map<String, InlineJoin> sibInline = new HashMap<>(m.inlineJoins);
          emitAlgSwitch(scrut, alts, switchTags, sibLocals, sibReps, sibJoins, sibFns, sibZero,
              sibInline, deflt, outer, m, slot);
          break;
        }
        // W21-1: two data alternatives with no default (Maybe, Bool,
        // Either, Cons/Nil) dispatch on a single int tag comparison
        // instead of a long lcmp chain: the int tag loads once with no
        // i2l widening and compares against the first arm's tag (ifeq
        // for tag 0, if_icmpeq otherwise), falling through to the second
        // arm. On a well-typed scrutinee this is exactly the legacy
        // chain's verdict (first-match included: duplicate tags still take
        // the first arm); the otherwise-tail driver keeps the legacy chain
        // (slot != null), and ill-typed tags keep the legacy trap below.
        if (slot == null && alts.size() == 2 && deflt == null) {
          Constructor con0 = doc.constructors().get(alts.get(0).con().key());
          Constructor con1 = doc.constructors().get(alts.get(1).con().key());
          if (con0 != null && con1 != null) {
            // Describe every constructor matched here, so the linker knows
            // it even when this module never allocates one.
            cons.computeIfAbsent(alts.get(0).con().key(), x -> cons.size());
            cons.computeIfAbsent(alts.get(1).con().key(), x -> cons.size());
            Map<String, Local> sibLocals = new HashMap<>(m.locals);
            Map<String, Rep> sibReps = new HashMap<>(m.repEnv);
            Map<String, Join> sibJoins = new HashMap<>(m.joins);
            Map<String, LocalFn> sibFns = new HashMap<>(m.fns);
            Set<String> sibZero = new HashSet<>(m.zeroWidth);
            Map<String, InlineJoin> sibInline = new HashMap<>(m.inlineJoins);
            cb.aload(scrut.slot());
            cb.checkcast(CD_CON);
            cb.getfield(CD_CON, "info", CD_INFO);
            cb.getfield(CD_INFO, "tag", CD_int);
            Label arm0 = cb.newLabel();
            int t0 = con0.tag();
            if (t0 == 0) {
              cb.ifeq(arm0);
            } else {
              cb.ldc(t0);
              cb.if_icmpeq(arm0);
            }
            readFields(scrut, con1, alts.get(1).binders(), m);
            expr(alts.get(1).rhs(), outer, m, null);
            restoreSiblingScope(m, sibLocals, sibReps, sibJoins, sibFns, sibZero, sibInline);
            cb.labelBinding(arm0);
            readFields(scrut, con0, alts.get(0).binders(), m);
            expr(alts.get(0).rhs(), outer, m, null);
            restoreSiblingScope(m, sibLocals, sibReps, sibJoins, sibFns, sibZero, sibInline);
            break;
          }
          // A missing descriptor refuses exactly like the legacy chain.
        }
        Local tag = m.alloc(false);
        if (!alts.isEmpty()) {
          cb.aload(scrut.slot());
          cb.checkcast(CD_CON);
          cb.getfield(CD_CON, "info", CD_INFO);
          cb.getfield(CD_INFO, "tag", CD_int);
          cb.i2l();
          cb.lstore(tag.slot());
        }
        // W3-1 sibling scoping: pattern binders and nested lowering of one
        // alternative live in fresh slots but must not leak into the next
        // sibling's scope (a shadowed outer name would otherwise resolve to
        // a dead slot). The inline-case budget stays cumulative across
        // siblings: it is a per-method emission counter, not lexical scope.
        Map<String, Local> sibLocals = new HashMap<>(m.locals);
        Map<String, Rep> sibReps = new HashMap<>(m.repEnv);
        Map<String, Join> sibJoins = new HashMap<>(m.joins);
        Map<String, LocalFn> sibFns = new HashMap<>(m.fns);
        Set<String> sibZero = new HashSet<>(m.zeroWidth);
        Map<String, InlineJoin> sibInline = new HashMap<>(m.inlineJoins);
        for (Alt a : alts) {
          Constructor con = doc.constructors().get(a.con().key());
          if (con == null) {
            throw new Failure("constructor " + a.con() + " has no descriptor");
          }
          // Describe every constructor matched here, so the linker knows it
          // even when this module never allocates one.
          cons.computeIfAbsent(a.con().key(), x -> cons.size());
          Label next = cb.newLabel();
          cb.lload(tag.slot());
          cb.ldc((long) con.tag());
          cb.lcmp();
          cb.ifne(next);
          readFields(scrut, con, a.binders(), m);
          expr(a.rhs(), outer, m, null);
          restoreSiblingScope(m, sibLocals, sibReps, sibJoins, sibFns, sibZero, sibInline);
          cb.labelBinding(next);
        }
        restoreSiblingScope(m, sibLocals, sibReps, sibJoins, sibFns, sibZero, sibInline);
        if (slot != null) {
          slot.next = deflt;
          slot.outer = outer;
          slot.advanced = true;
          return;
        }
        otherwise(deflt, outer, m);
      }
      default -> throw new Failure("alternative type " + t);
    }
  }

  /**
   * W11-1: switch keys for a {@code prim} case, or null when the legacy
   * compare chain must run. Applies only with three or more alternatives,
   * only to integer/word/char literals (never float/double/string/addr),
   * only when every key fits int32 (so no 64-bit truncation alias), and
   * only without duplicate keys (first-match semantics preserved exactly).
   */
  private static List<Long> switchKeys(List<Alt> alts) throws Failure {
    if (alts.size() < 3) {
      return null;
    }
    List<Long> keys = new ArrayList<>(alts.size());
    Set<Long> seen = new HashSet<>();
    for (Alt a : alts) {
      if (a.lit() == null
          || (!"number".equals(a.lit().kind()) && !"char".equals(a.lit().kind()))) {
        return null;
      }
      long key = literal(a.lit()).word();
      if (key != (long) (int) key || !seen.add(key)) {
        return null;
      }
      keys.add(key);
    }
    return keys;
  }

  /**
   * W11-1: constructor tags for an {@code alg} switch, or null when the
   * legacy compare chain must run (fewer than three alternatives or any
   * duplicate tag). Missing descriptors refuse exactly like the legacy path.
   * Every matched constructor is registered for the linker, as before.
   */
  private List<Integer> algSwitchTags(List<Alt> alts) throws Failure {
    if (alts.size() < 3) {
      return null;
    }
    List<Integer> tags = new ArrayList<>(alts.size());
    Set<Integer> seen = new HashSet<>();
    for (Alt a : alts) {
      Constructor con = doc.constructors().get(a.con().key());
      if (con == null) {
        throw new Failure("constructor " + a.con() + " has no descriptor");
      }
      // Describe every constructor matched here, so the linker knows it
      // even when this module never allocates one.
      cons.computeIfAbsent(a.con().key(), x -> cons.size());
      if (!seen.add(con.tag())) {
        return null;
      }
      tags.add(con.tag());
    }
    return tags;
  }

  /**
   * W11-1: emit a JVM switch over the given int case keys. The 64-bit
   * aliasing guard runs first: a scrutinee outside int32 range jumps
   * straight to the default with zero false matches. Each arm binds and
   * lowers exactly like the legacy chain (same sibling-scope restores);
   * every arm ends at the common tail so otherwise-tail chaining keeps the
   * exact fallthrough shape of the legacy sequence. Dense spans use
   * {@code tableswitch}, sparse ones {@code lookupswitch}.
   */
  private void emitPrimSwitch(Local scrut, List<Alt> alts, List<Long> keys, Alt deflt, Cont outer,
      Method m, ChainSlot slot) throws Failure {
    CodeBuilder cb = m.cb;
    cb.lload(scrut.slot());
    cb.dup2();
    cb.l2i();
    cb.i2l();
    cb.lcmp();
    Label defL = cb.newLabel();
    cb.ifne(defL);
    cb.lload(scrut.slot());
    cb.l2i();
    List<Label> arms = new ArrayList<>(alts.size());
    for (int i = 0; i < alts.size(); i++) {
      arms.add(cb.newLabel());
    }
    List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>(alts.size());
    for (int i = 0; i < alts.size(); i++) {
      cases.add(java.lang.classfile.instruction.SwitchCase.of((int) (long) keys.get(i), arms.get(i)));
    }
    emitSwitch(cb, keys, defL, cases);
    // The common tail exists only for the otherwise-tail (slot) chain, where
    // arm bodies fall through at runtime and must skip the sibling arms. In
    // the normal case every arm terminates (or loops back), so no join point
    // is emitted at all: a dead goto or a label dangling at the end of the
    // method would be rewritten by the class builder (athrow + Throwable
    // handler), which the loader refuses.
    Label tail = slot != null ? cb.newLabel() : null;
    for (int i = 0; i < alts.size(); i++) {
      cb.labelBinding(arms.get(i));
      expr(alts.get(i).rhs(), outer, m, null);
      if (tail != null) {
        cb.goto_(tail);
      }
    }
    cb.labelBinding(defL);
    if (slot != null) {
      slot.next = deflt;
      slot.outer = outer;
      slot.advanced = true;
      // The arms above jump here; the otherwise driver emits the stashed
      // level next, so this empty tail sits mid-method, never at its end.
      cb.labelBinding(tail);
      return;
    }
    otherwise(deflt, outer, m);
  }

  /**
   * W11-1: emit a JVM switch over constructor tags. The tag stays an int
   * (no {@code i2l}); the DEFAULT-only case never reaches here, so this
   * checkcast runs only when a data alternative matched the legacy shape.
   * Registration, field reads, sibling-scope restores and the tail/default
   * shape mirror the legacy chain exactly.
   */
  private void emitAlgSwitch(Local scrut, List<Alt> alts, List<Integer> tags,
      Map<String, Local> sibLocals, Map<String, Rep> sibReps, Map<String, Join> sibJoins,
      Map<String, LocalFn> sibFns, Set<String> sibZero, Map<String, InlineJoin> sibInline,
      Alt deflt, Cont outer, Method m, ChainSlot slot) throws Failure {
    CodeBuilder cb = m.cb;
    cb.aload(scrut.slot());
    cb.checkcast(CD_CON);
    cb.getfield(CD_CON, "info", CD_INFO);
    cb.getfield(CD_INFO, "tag", CD_int);
    List<Label> arms = new ArrayList<>(alts.size());
    for (int i = 0; i < alts.size(); i++) {
      arms.add(cb.newLabel());
    }
    List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>(alts.size());
    for (int i = 0; i < alts.size(); i++) {
      cases.add(java.lang.classfile.instruction.SwitchCase.of(tags.get(i), arms.get(i)));
    }
    Label defL = cb.newLabel();
    List<Long> longs = new ArrayList<>(tags.size());
    for (int tag : tags) {
      longs.add((long) tag);
    }
    emitSwitch(cb, longs, defL, cases);
    // As in the prim switch: the common tail exists only for the
    // otherwise-tail chain; normally every arm terminates and no join point
    // is emitted.
    Label tail = slot != null ? cb.newLabel() : null;
    for (int i = 0; i < alts.size(); i++) {
      Alt a = alts.get(i);
      cb.labelBinding(arms.get(i));
      Constructor con = doc.constructors().get(a.con().key());
      if (con == null) {
        throw new Failure("constructor " + a.con() + " has no descriptor");
      }
      readFields(scrut, con, a.binders(), m);
      expr(a.rhs(), outer, m, null);
      restoreSiblingScope(m, sibLocals, sibReps, sibJoins, sibFns, sibZero, sibInline);
      if (tail != null) {
        cb.goto_(tail);
      }
    }
    restoreSiblingScope(m, sibLocals, sibReps, sibJoins, sibFns, sibZero, sibInline);
    cb.labelBinding(defL);
    if (slot != null) {
      slot.next = deflt;
      slot.outer = outer;
      slot.advanced = true;
      // The arms above jump here and the driver continues after, so this
      // join point never dangles at the end of the method.
      cb.labelBinding(tail);
      return;
    }
    otherwise(deflt, outer, m);
  }

  /**
   * W11-1: dense spans ({@code max - min <= 2 * size + 4}, overflow-safe in
   * long arithmetic) use {@code tableswitch}, sparse ones
   * {@code lookupswitch}. Callers pass keys in arm order alongside matching
   * case labels.
   */
  private static void emitSwitch(CodeBuilder cb, List<Long> keys, Label defL,
      List<java.lang.classfile.instruction.SwitchCase> cases) {
    long min = Long.MAX_VALUE;
    long max = Long.MIN_VALUE;
    for (long key : keys) {
      if (key < min) {
        min = key;
      }
      if (key > max) {
        max = key;
      }
    }
    if (max - min <= 2L * keys.size() + 4) {
      cb.tableswitch(defL, cases);
    } else {
      cb.lookupswitch(defL, cases);
    }
  }

  /**
   * Compares the scrutinee with a literal alternative, leaving an int that is 0
   * when they match. A Double# or Float# literal matches by value, as GHC's Cmm
   * switch compares with MO_F_Ne: -0.0 matches 0.0 and a NaN matches nothing
   * (Goal 0022 finding A6). Other literals match by their word.
   */
  private static void compareLiteral(CodeBuilder cb, Local scrut, Lit lit) throws Failure {
    long word = literal(lit).word();
    cb.lload(scrut.slot());
    switch (lit.kind()) {
      case "double" -> {
        cb.invokestatic(java.lang.constant.ConstantDescs.CD_Double, "longBitsToDouble",
            MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_double, CD_long));
        cb.ldc(Double.longBitsToDouble(word));
        cb.dcmpl();
      }
      case "float" -> {
        cb.l2i();
        cb.invokestatic(java.lang.constant.ConstantDescs.CD_Float, "intBitsToFloat",
            MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_float, CD_int));
        cb.ldc(Float.intBitsToFloat((int) word));
        cb.fcmpl();
      }
      default -> {
        cb.ldc(word);
        cb.lcmp();
      }
    }
  }

  /**
   * Otherwise-tail driver (STRUCT spine fix): default right-hand sides
   * that are themselves cases are scheduled iteratively with flat Java
   * stack instead of recursing otherwise→expr per level. Each iteration
   * emits exactly one chain level through the existing descent ({@code
   * expr}→{@code primop}→{@code deliver}→{@code bindAndDispatch} with a
   * fresh slot); a level ending in an otherwise-tail stashes its next
   * default and the driver advances, while levels completing inline
   * (multi/poly arms, ENTER path, terminal tails) stop it. Emission
   * order, binders, and branch checks are identical to the recursive
   * form; only the Java-stack shape changes. Non-Case tails lower
   * inline exactly as before.
   */
  private void otherwise(Alt deflt, Cont outer, Method m) throws Failure {
    Alt cur = deflt;
    Cont curOuter = outer;
    for (;;) {
      if (cur == null) {
        m.cb.aload(1);
        m.cb.ldc("no case alternative matched");
        m.cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
        m.cb.ireturn();
        return;
      }
      if (!(cur.rhs() instanceof CaseE next)) {
        expr(cur.rhs(), curOuter, m);
        return;
      }
      ChainSlot slot = new ChainSlot();
      expr(next, curOuter, m, slot);
      if (!slot.advanced) {
        return;
      }
      cur = slot.next;
      curOuter = slot.outer;
    }
  }

  /**
   * Turn a Scrut continuation into a join block and return a ToBlock to it.
   * When the result set fits the banks but the combined result+capture width
   * exceeds them, the continuation instead rides the existing explicit
   * RETURN_POINT prologue: the free variables are captured once on the
   * Haskell stack and the branches deliver only the result via RETURN (the
   * inner case then continues with a tail continuation).
   */
  private Cont materialize(Scrut s, Method m, CaseE inner) throws Failure {
    List<Ident> free = List.copyOf(freeCont(s, m));
    requireNoPlusEscape(free, m, "continuation of " + inner.binder().id().pretty());
    List<Rep> valueReps = valueReps(s);
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    List<Rep> freeReps = new ArrayList<>();
    for (Ident v : free) {
      freeReps.add(repOf(v, outerLocals));
    }
    List<Rep> paramReps = new ArrayList<>(valueReps);
    paramReps.addAll(freeReps);
    int[] resultLanes = laneCountsOfReps(valueReps);
    int[] freeLanes = laneCountsOfReps(freeReps);
    int[] lanes = laneCountsOfReps(paramReps);
    capacity(resultLanes, "continuation of " + inner.binder().id());
    if (resultLanes[0] + freeLanes[0] > Abi.REGISTER_CAPACITY
        || resultLanes[1] + freeLanes[1] > Abi.REGISTER_CAPACITY) {
      pushReturnFrameIfNeeded(s, m);
      return new Tail();
    }
    BlockSpec spec = newBlock(Abi.JOIN, "<continuation of " + inner.binder().id().pretty() + ">");
    capacity(lanes, "continuation of " + inner.binder().id());
    spec.wordArgs = lanes[0];
    spec.refArgs = lanes[1];
    Map<String, Join> joins = new HashMap<>(m.joins);
    Map<String, LocalFn> fns = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    spec.body = cb -> guarded(() -> {
      Method jm = new Method(cb, joins, fns, known);
      jm.callerKey = m.callerKey;
      Counter c = new Counter();
      List<Val> vals = new ArrayList<>();
      for (Rep r : valueReps) {
        Local l = jm.alloc(r.isRef());
        loadParam(cb, l, c);
        vals.add(new Val(l, null));
      }
      for (Ident v : free) {
        Local l = jm.alloc(outerLocals.get(v.key()).ref());
        jm.locals.put(v.key(), l);
        jm.repEnv.put(v.key(), outerReps.get(v.key()));
        loadParam(cb, l, c);
      }
      bindAndDispatch(s.caseE(), vals, s.outer(), jm);
    });
    return new ToBlock(spec.label, free, valueReps);
  }

  /**
   * Wave 10-4 P1 belt-and-suspenders: a fused {@code plusAddr#} local rides
   * a dead (null) slot in this method and must never be saved across an
   * outlined continuation boundary (return block, ToBlock join,
   * dataToTag/ENTER resume, spill block). The child method's
   * {@code plusAddrs} map is empty, so any such capture would read null
   * (INV-STACK-003). The {@link #plusUsesFusible} walk refuses these shapes
   * before lowering; this guard fails the compile loudly if one ever slips
   * through instead of emitting a silent null.
   */
  private void requireNoPlusEscape(List<Ident> ids, Method m, String what) throws Failure {
    if (m.plusAddrs.isEmpty()) {
      return;
    }
    for (Ident v : ids) {
      if (m.plusAddrs.containsKey(v.key())) {
        throw new Failure(
            "fused plusAddr# escaped into outlined continuation: " + v.key() + " at " + what);
      }
    }
  }

  /** A return block for a non-tail call continuing with {@code k}. */
  private int returnBlock(Cont k, List<Ident> saved, List<Rep> results, Method m) throws Failure {
    requireNoPlusEscape(saved, m, "return to " + describe(k));
    BlockSpec spec = newBlock(Abi.RETURN_POINT, "<return to " + describe(k) + ">");
    int[] resultLanes = laneCountsOfReps(results);
    int[] savedLanes = laneCountsOfIdents(saved, m);
    spec.wordArgs = resultLanes[0];
    spec.refArgs = resultLanes[1];
    spec.wordSlots = savedLanes[0];
    spec.refSlots = savedLanes[1];
    Map<String, Local> outerLocals = new HashMap<>(m.locals);
    Map<String, Rep> outerReps = new HashMap<>(m.repEnv);
    Map<String, Join> joins = new HashMap<>(m.joins);
    Map<String, LocalFn> fns = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    // W4-1 whole-method frame budget for this return block: the prologue
    // restores every saved local plus the call results, and the resume
    // dispatches the continuation inline, so the block is small exactly
    // when the continuation's entire body fits the remaining slots.
    int returnBase = 2 + 2 * saved.size() + 2 * results.size();
    boolean returnSmallFrame =
        returnBase <= 16 && contSlotUpperBound(k, DIRECT_CALL_MAX_LOCALS - returnBase) >= 0;
    // P1: snapshot WHNF with the outerLocals copy: the resume restores the
    // exact spilled values; later emission in m must not leak in.
    Set<Local> returnWhnf = Set.copyOf(m.knownWhnf);
    spec.body = cb -> guarded(() -> {
      Method rm = new Method(cb, joins, fns, known);
      rm.callerKey = m.callerKey;
      rm.smallFrame = returnSmallFrame;
      cb.aload(1);
      cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
      cb.pop(); // the return Info itself
      List<Ident> refs = new ArrayList<>();
      List<Ident> words = new ArrayList<>();
      for (Ident v : saved) {
        (outerLocals.get(v.key()).ref() ? refs : words).add(v);
      }
      for (int i = refs.size() - 1; i >= 0; i--) {
        Local l = rm.alloc(true);
        rm.locals.put(refs.get(i).key(), l);
        rm.repEnv.put(refs.get(i).key(), outerReps.get(refs.get(i).key()));
        cb.aload(1);
        cb.invokevirtual(CD_FIBER, "popR", MethodTypeDesc.of(CD_Object));
        cb.astore(l.slot());
      }
      for (int i = words.size() - 1; i >= 0; i--) {
        Local l = rm.alloc(false);
        rm.locals.put(words.get(i).key(), l);
        rm.repEnv.put(words.get(i).key(), outerReps.get(words.get(i).key()));
        cb.aload(1);
        cb.invokevirtual(CD_FIBER, "popW", MethodTypeDesc.of(CD_long));
        cb.lstore(l.slot());
      }
      Counter c = new Counter();
      List<Val> vals = new ArrayList<>();
      for (Rep r : results) {
        Local l = rm.alloc(r.isRef());
        loadParam(cb, l, c);
        vals.add(new Val(l, null));
      }
      // W8-3: restored saved locals carry the same values; keep WHNF status
      // so a proven case resuming here skips its ENTER (Cause C).
      // P1: snapshot returnWhnf taken at call emission.
      propagateWhnf(returnWhnf, rm, outerLocals, saved);
      switch (k) {
        case Scrut s -> bindAndDispatch(s.caseE(), vals, s.outer(), rm);
        case ToBlock tb -> transfer(tb.label(), vals, tb.free(), rm, Abi.CONTINUE);
        case Tail t -> throw new Failure("a return block for a tail call");
      }
    });
    return spec.label;
  }

  // ======================================================= free variables

  /** Local variables a continuation needs, sorted by identity key. */
  private Set<Ident> freeCont(Cont k, Method m) throws Failure {
    TreeSet<Ident> out = new TreeSet<>((a, b) -> a.key().compareTo(b.key()));
    switch (k) {
      case Tail t -> {}
      case ToBlock tb -> out.addAll(tb.free());
      case Scrut s -> {
        Set<String> bound = new LinkedHashSet<>();
        bound.add(s.caseE().binder().id().key());
        for (Alt a : s.caseE().alts()) {
          Set<String> altBound = new LinkedHashSet<>(bound);
          for (Binder b : a.binders()) {
            altBound.add(b.id().key());
          }
          for (Ident v : freeExpr(a.rhs(), m, Set.of())) {
            if (!altBound.contains(v.key())) {
              out.add(v);
            }
          }
        }
        out.addAll(freeCont(s.outer(), m));
      }
    }
    return out;
  }

  /**
   * Local variables an expression uses and does not bind. A jump to a join
   * point bound outside the expression uses that join point's free variables,
   * and a call of a local known function its lifted free variables; one bound
   * inside it ({@code innerJoins}) adds nothing, because its definition is part
   * of the expression.
   */
  private Set<Ident> freeExpr(Expr e, Method m, Set<String> innerJoins) throws Failure {
    return FreeExpr.collect(e, innerJoins, m.joins, m.fns);
  }

  // ============================================================= helpers

  private interface Body {
    void run() throws Failure;
  }

  private void guarded(Body body) {
    try {
      body.run();
    } catch (Failure f) {
      Failure g = owned(f);
      failures.add(g);
      throw new RuntimeException(g);
    }
  }

  /** {@code f}, attributed to the binding being emitted if it names none. */
  private Failure owned(Failure f) {
    return f.owner() != null || owner == null ? f : new Failure(f.getMessage(), owner);
  }

  /**
   * A block's register arguments fit each lane (ADR 0012 section 3); otherwise
   * the enclosing top-level binding is refused (F4, freeze N08).
   */
  private void capacity(int[] lanes, String what) throws Failure {
    if (lanes[0] > Abi.REGISTER_CAPACITY || lanes[1] > Abi.REGISTER_CAPACITY) {
      throw new Failure(what + " needs more than " + Abi.REGISTER_CAPACITY
          + " registers per lane for its arguments and free variables", owner);
    }
  }

  private static final class Counter {
    int words;
    int refs;
  }

  private void loadParam(CodeBuilder cb, Local l, Counter c) {
    if (l.ref()) {
      loadTakeR(cb, c.refs++);
      cb.astore(l.slot());
    } else {
      loadW(cb, c.words++);
      cb.lstore(l.slot());
    }
  }

  private static void loadW(CodeBuilder cb, int i) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_long.arrayType());
    cb.ldc(i);
    cb.laload();
  }

  private static void loadTakeR(CodeBuilder cb, int i) {
    cb.aload(1);
    cb.ldc(i);
    cb.invokevirtual(CD_FIBER, "takeR", MethodTypeDesc.of(CD_Object, CD_int));
  }

  private void writeArgs(List<Val> vals, Method m) throws Failure {
    int wi = 0;
    int ri = 0;
    for (Val v : vals) {
      if (v.ref()) {
        if (ri >= Abi.REGISTER_CAPACITY) {
          throw new Failure("more reference values than registers");
        }
        m.cb.aload(1);
        m.cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
        m.cb.ldc(ri++);
        load(v, m.cb);
        m.cb.aastore();
      } else {
        if (wi >= Abi.REGISTER_CAPACITY) {
          throw new Failure("more word values than registers");
        }
        m.cb.aload(1);
        m.cb.getfield(CD_FIBER, "w", CD_long.arrayType());
        m.cb.ldc(wi++);
        load(v, m.cb);
        m.cb.lastore();
      }
    }
  }

  private void writeResults(List<Val> vals, Method m) throws Failure {
    writeArgs(vals, m);
  }

  private void setNext(java.util.function.Consumer<CodeBuilder> info, Method m) {
    m.cb.aload(1);
    info.accept(m.cb);
    m.cb.putfield(CD_FIBER, "next", CD_INFO);
  }

  private java.util.function.Consumer<CodeBuilder> infoLoad(int label) {
    return cb -> {
      cb.aload(0);
      cb.getfield(thisClass, "infos", CD_INFO_ARR);
      cb.ldc(label);
      cb.aaload();
    };
  }

  private java.util.function.Consumer<CodeBuilder> importLoad(Ident f, Closure callee) {
    Import imp = imports.computeIfAbsent(f.key(), key -> {
      List<Rep> reps = new ArrayList<>();
      for (Binder a : callee.args()) {
        reps.addAll(a.reps());
      }
      // C8 / LR-1: keep null vs empty distinct (binding side writes [] when
      // type_reps is present-and-empty; omitting the import key made the linker
      // refuse a valid void-result cross-module call).
      List<Rep> results = callee.typeReps() == null ? null : List.copyOf(callee.typeReps());
      // D-073: store the 0-based insertion ordinal so importLoad stays O(1)
      // without copying the key set; LinkedHashMap preserves encounter order
      // for manifest().
      return new Import(f, callee.args().size(), List.copyOf(reps), results, imports.size());
    });
    int index = imp.index();
    return cb -> {
      cb.aload(0);
      cb.getfield(thisClass, "imports", CD_INFO_ARR);
      cb.ldc(index);
      cb.aaload();
    };
  }

  private void load(Val v, CodeBuilder cb) {
    if (v.local() == null) {
      cb.ldc(v.word());
    } else if (v.local().ref()) {
      cb.aload(v.local().slot());
    } else {
      cb.lload(v.local().slot());
    }
  }

  private static void store(Local l, CodeBuilder cb) {
    if (l.ref()) {
      cb.astore(l.slot());
    } else {
      cb.lstore(l.slot());
    }
  }

  /**
   * A global the document declares with no representations (a zero-width token
   * such as {@code void#} or a State# token) that has no constructor descriptor
   * to load: it carries no runtime value. A zero-width external WITH a
   * descriptor (the {@code (##)} worker) keeps its established constructor
   * static load.
   */
  private boolean zeroWidthGlobal(Ident id) {
    if (id.isLocal() || program(id)) {
      return false;
    }
    External e = doc.externals().get(id.key());
    return e != null && e.reps() != null && e.reps().isEmpty()
        && !doc.constructors().containsKey(Admission.conKeyOfWorker(id));
  }

  /** An argument that carries no runtime value: a zero-width local, or a global one. */
  private boolean zeroWidthArg(Arg a, Method m) {
    if (a instanceof VarArg va && va.id().isLocal()) {
      return m.zeroWidth.contains(va.id().key());
    }
    return a instanceof VarArg va && zeroWidthGlobal(va.id());
  }

  private Val argVal(Arg a, Method m) throws Failure {
    return switch (a) {
      case LitArg la -> litVal(la.lit(), m);
      case VarArg va -> {
        if (va.id().isLocal()) {
          // W20-5: a lane-carried key's boxed slot is dead (fail-loud);
          // value positions rebox the lanes on demand, exactly the unfused
          // behavior, allocated lazily. Lane fusion sites resolve lanes
          // before reaching this path.
          if (m.addrLanes.containsKey(va.id().key())) {
            yield new Val(materializeLane(va.id().key(), m), null);
          }
          yield new Val(m.local(va.id()), null);
        }
        Admission.Top top = admission.top(va.id());
        if (top != null && top.kind() == Admission.TopKind.FUNCTION) {
          yield functionVal(va.id(), top, m);
        }
        yield staticVal(va.id(), m);
      }
    };
  }

  /** Load a static value (a static constructor binding, CAF, or a nullary constructor) into a new local. */
  private Val staticVal(Ident id, Method m) throws Failure {
    Admission.Top top = admission.top(id);
    if (top != null && top.kind() == Admission.TopKind.FUNCTION) {
      return functionVal(id, top, m);
    }
    String key = id.key();
    String kind = "binding";
    if (!id.isLocal() && (!program(id))) {
      if (zeroWidthGlobal(id)) {
        // A descriptor-less zero-width token (void#, a State# token) has no
        // value to load; refuse the user instead of interning a key the
        // manifest cannot describe.
        throw owned(new Failure("value " + id + " is zero-width and has no runtime representation"));
      }
      key = Admission.conKeyOfWorker(id);
      kind = "constructor";
    } else if (top != null && top.kind() == Admission.TopKind.THUNK) {
      kind = "caf";
    } else if (top != null && top.kind() == Admission.TopKind.ADDR) {
      kind = "addr";
    }
    if (kind.equals("constructor") && !doc.constructors().containsKey(key)) {
      // A nullary constructor use without a descriptor is one binding's
      // refusal, recorded with the reason; it must not fatal the program.
      throw owned(new Failure("constructor " + key + " has no descriptor"));
    }
    int index = statics.computeIfAbsent(key, x -> statics.size());
    staticKinds.put(key, kind);
    if (kind.equals("constructor")) {
      cons.computeIfAbsent(key, x -> cons.size());
    }
    Local l = m.alloc(true);
    if (kind.equals("caf") && CafBootstrap.isEnabled()) {
      // Wave 22B: self-sealing MutableCallSite; seals to the published WHNF
      // value once evaluation completes, else runs the standard machine.
      indyCaf(m.cb, id.unit(), id.module(), key);
    } else if (kind.equals("caf") && LinkerCondyBootstrap.isEnabled()) {
      // Wave 22B: CAFs never resolve via condy (INV-RTS-003 sticky
      // exception). Even with linkerCondy on, CAF loads stay on the array
      // path unless cafBootstrap is on.
      arrayStaticLoad(index, m.cb);
    } else if (kind.equals("constructor") && LinkerCondyBootstrap.isEnabled()) {
      m.cb.ldc(java.lang.constant.DynamicConstantDesc.ofNamed(
          BSM_LINKER_CONDY, "con", CD_CON, id.unit(), id.module(), key));
    } else if (kind.equals("binding") && LinkerCondyBootstrap.isEnabled()
        && doc.constructors().containsKey(key)) {
      // Manifest non-CAF statics with a constructor descriptor share the
      // settled-immutable condy path (same object the array path delivers).
      m.cb.ldc(java.lang.constant.DynamicConstantDesc.ofNamed(
          BSM_LINKER_CONDY, "con", CD_CON, id.unit(), id.module(), key));
    } else {
      arrayStaticLoad(index, m.cb);
    }
    m.cb.astore(l.slot());
    return new Val(l, null);
  }

  /** The plain statics-array load, kept for the flags-off path and as fallback. */
  private void arrayStaticLoad(int index, CodeBuilder cb) {
    cb.aload(0);
    cb.getfield(thisClass, "statics", CD_OBJECT_ARR);
    cb.ldc(index);
    cb.aaload();
  }

  private boolean program(Ident id) {
    return admission.top(id) != null;
  }

  private StringItem stringItem(Ident id) {
    for (Item item : doc.bindings()) {
      if (item instanceof StringItem s && s.binder().id().key().equals(id.key())) {
        return s;
      }
    }
    return null;
  }

  /**
   * A literal value. A string is a reference to its static {@code Addr#};
   * null-addr is the RTS pure zero address (not a static, not a Java null);
   * a no-libdw function label is its token address call. Static
   * constructors take the parallel staticDef path (direct token values).
   */
  private Val litVal(Lit l, Method m) throws Failure {
    if ("string".equals(l.kind())) {
      return loadExprLiteral(l.bytes(), m);
    }
    if ("null-addr".equals(l.kind())) {
      return loadNullAddr(m);
    }
    if ("label".equals(l.kind())) {
      return loadLabelLiteral(l, m);
    }
    return literal(l);
  }

  /**
   * Label literals: the narrowly-recognized addresses. ADR 0015 v5
   * no-libdw function labels lower to direct LibdwDisabled address
   * calls; the {@code enabled_capabilities} data label lowers to the
   * calling fiber's scheduler cell address (expression positions
   * only; statics cannot name a scheduler). Admission has already
   * refused every other label; the guards below stay as backstops.
   */
  private Val loadLabelLiteral(Lit l, Method m) throws Failure {
    if (Admission.ENABLED_CAPABILITIES_LABEL.equals(l.labelName())
        && "data".equals(l.labelWhat())) {
      Local out = m.alloc(true);
      m.cb.aload(1);
      m.cb.invokestatic(CD_SCHEDULER, "enabledCapabilitiesOf", MT_SCHEDULER_ENABLED_CAPABILITIES);
      m.cb.astore(out.slot());
      return new Val(out, null);
    }
    String method;
    if (Admission.LIBDW_POOL_RELEASE_LABEL.equals(l.labelName())
        && "function".equals(l.labelWhat())) {
      method = "poolReleaseAddress";
    } else if (Admission.LIBDW_BACKTRACE_FREE_LABEL.equals(l.labelName())
        && "function".equals(l.labelWhat())) {
      method = "backtraceFreeAddress";
    } else if (Boolean.getBoolean("ghcjvm.allowUserFfi")
        && l.labelName() != null
        && !l.labelName().isEmpty()
        && ("function".equals(l.labelWhat()) || "data".equals(l.labelWhat()))) {
      Local out = m.alloc(true);
      m.cb.ldc(l.labelName());
      m.cb.invokestatic(CD_MALLOCOPS, "resolveLabel", MT_MALLOCOPS_RESOLVE_LABEL);
      m.cb.astore(out.slot());
      return new Val(out, null);
    } else {
      throw new Failure("literal label " + l.labelName());
    }
    Local out = m.alloc(true);
    m.cb.invokestatic(CD_LIBDW, method, MT_LIBDW_ADDR);
    m.cb.astore(out.slot());
    return new Val(out, null);
  }

  /**
   * Boot-archive {@code StaticString} paths carry the absolute Nix store
   * build path ({@code /nix/store/<hash>/libraries/...}) in their
   * {@code SrcLoc} file bytes, while the upstream call-stack normalizer
   * strips only the relative {@code libraries/...} form. Normalize the
   * absolute form back to the relative one so linked {@code Addr} values
   * match Hadrian's relative paths. Pure ASCII prefix search: never
   * decodes the payload, and every other byte array is returned
   * untouched.
   *
   * <p>SrcLoc-only: callers must pass only bytes whose StaticString
   * identity is in {@link #srcLocFileLiterals()}. Ordinary string
   * literals and non-SrcLoc StaticStrings keep their exact bytes.
   */
  static byte[] normalizeNixStoreLibraryPath(byte[] raw) {
    if (raw == null) {
      return null;
    }
    byte[] storePrefix = "/nix/store/".getBytes(StandardCharsets.US_ASCII);
    byte[] libsMarker = "/libraries/".getBytes(StandardCharsets.US_ASCII);
    if (!startsWithBytes(raw, storePrefix)) {
      return raw;
    }
    int at = indexOfBytes(raw, libsMarker, storePrefix.length);
    if (at < 0) {
      return raw;
    }
    byte[] out = new byte[raw.length - at - 1];
    System.arraycopy(raw, at + 1, out, 0, out.length);
    return out;
  }

  private static boolean startsWithBytes(byte[] haystack, byte[] prefix) {
    if (haystack.length < prefix.length) {
      return false;
    }
    for (int i = 0; i < prefix.length; i++) {
      if (haystack[i] != prefix[i]) {
        return false;
      }
    }
    return true;
  }

  private static int indexOfBytes(byte[] haystack, byte[] needle, int from) {
    outer:
    for (int i = Math.max(from, 0); i + needle.length <= haystack.length; i++) {
      for (int j = 0; j < needle.length; j++) {
        if (haystack[i + j] != needle[j]) {
          continue outer;
        }
      }
      return i;
    }
    return -1;
  }

  /**
   * Identity keys of the {@code StaticString} bindings that carry a
   * {@code SrcLoc} source-file path for the {@code Doc} being compiled.
   *
   * <p>A {@code SrcLoc} constructor application ({@code
   * ghc-internal:GHC.Internal.Stack.Types.SrcLoc:d}, 7 arguments:
   * package, module, file, startLine, startCol, endLine, endCol) names
   * its file via its 3rd argument: either directly the StaticString id,
   * or a thunk/fun binding that calls {@code unpackCString#} /
   * {@code unpackCStringUtf8#} on the StaticString id. Only those
   * StaticStrings are normalized in the manifest; every other literal
   * keeps its exact bytes.
   *
   * <p>F1: a file string is listed here only when normalizing it in
   * place is provably private to {@code SrcLoc} file positions (every
   * reference in the whole document is a {@code SrcLoc} 3rd argument or
   * the unpack payload of a thunk used only there, and neither the
   * string nor any such thunk is exported). Anything shared with an
   * ordinary string, with {@code SrcLoc} positions 0/1, or exported is
   * left untouched; its {@code SrcLoc} positions are rewritten to
   * dedicated synthetic bindings by {@link #rewriteSrcLocFileArgs}.
   */
  private Set<String> srcLocFileLiterals() {
    return srcLocFiles;
  }

  private static boolean isSrcLocCon(Ident con) {
    return con != null
        && "ghc-internal".equals(con.unit())
        && "GHC.Internal.Stack.Types".equals(con.module())
        && "SrcLoc".equals(con.name())
        && "d".equals(con.ns());
  }

  private static boolean isUnpackCString(Ident fun) {
    return fun != null
        && ("unpackCString#".equals(fun.name()) || "unpackCStringUtf8#".equals(fun.name()));
  }

  private static boolean isUnpackCStringOp(String name) {
    return "unpackCString#".equals(name) || "unpackCStringUtf8#".equals(name);
  }

  /**
   * The outcome of the F1 {@code SrcLoc} file rewrite: the document to
   * compile (the input instance when no shared file string needed a
   * dedicated binding) and the top-level binding keys whose right-hand
   * side was rewritten.
   */
  private record SrcLocRewrite(Doc doc, Set<String> rewritten) {}

  /**
   * Rewrite shared {@code SrcLoc} file positions to dedicated synthetic
   * bindings (F1). A {@code SrcLoc} 3rd argument that resolves to a
   * {@code StaticString} needing {@link #normalizeNixStoreLibraryPath}
   * keeps its original binding when the string is provably private to
   * file positions (see {@link SrcLocUses#exclusivePrivateFileUse});
   * otherwise the occurrence is repointed at a fresh non-exported
   * synthetic {@code StaticString} (normalized bytes), unpacked through
   * a fresh synthetic thunk when the original position went through an
   * {@code unpackCString#} thunk. Original bindings are never modified.
   * The rewrite is idempotent: synthetic bytes never need normalization
   * and rewritten positions no longer reference the originals.
   */
  static Doc rewriteSrcLocFileArgs(Doc doc) {
    return rewriteSrcLoc(doc).doc();
  }

  private static SrcLocRewrite rewriteSrcLoc(Doc doc) {
    SrcLocUses uses = SrcLocUses.of(doc);
    return uses.rewrite();
  }

  /**
   * Admit the F1 synthetic bindings and refresh the verdicts of
   * rewritten bindings so their {@code refs} cover the synthetic file
   * bindings the linker must reach. Bindings the caller already refused
   * keep the caller's verdict.
   */
  private static Map<String, Verdict> extendVerdictsForSrcLoc(
      Admission admission, Doc fixed, Set<String> rewritten, Map<String, Verdict> verdicts) {
    Map<String, Verdict> out = new HashMap<>(verdicts);
    for (Item item : fixed.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String key = b.binder().id().key();
          Verdict old = out.get(key);
          if (old == null) {
            out.put(key, admission.admitBind(fixed, b));
          } else if (old.refusal() == null && rewritten.contains(key)) {
            Verdict fresh = admission.admitBind(fixed, b);
            out.put(key, fresh.refusal() == null ? fresh : old);
          }
        }
      } else if (item instanceof StringItem s) {
        String key = s.binder().id().key();
        if (!out.containsKey(key)) {
          out.put(key, admission.admit(fixed, s));
        }
      }
    }
    return out;
  }

  /**
   * Whole-document account of {@code SrcLoc} file sharing (F1).
   *
   * <p>A file travels either directly as a {@code StaticString} id in
   * 3rd-argument position or unpacked through a thunk/fun binding.
   * Normalizing a shared {@code StaticString} in place would also
   * rewrite every ordinary string sharing it, so in-place normalization
   * is allowed only for provably private file strings (see {@link
   * #exclusivePrivateFileUse}); shared file positions are rewritten to
   * dedicated synthetic bindings instead.
   */
  private static final class SrcLocUses {
    final Doc doc;
    final Map<String, Bind> bindsByKey = new HashMap<>();
    final Map<String, StringItem> stringsByKey = new HashMap<>();
    /** Every {@code VarArg} / call-target reference in the document, by key. */
    final Map<String, Integer> totalUses = new HashMap<>();
    /** References in {@code SrcLoc} 3rd-argument position, by key. */
    final Map<String, Integer> arg2Uses = new HashMap<>();
    /** Thunk keys whose body unpacks the string key. */
    final Map<String, Set<String>> unpackUsers = new HashMap<>();
    /** String keys unpacked anywhere in the thunk key's body. */
    final Map<String, Set<String>> unpackTargets = new HashMap<>();
    final Map<String, StringItem> synthAddrs = new LinkedHashMap<>();
    final Map<String, Bind> synthThunks = new LinkedHashMap<>();
    final Set<String> rewrittenBinds = new HashSet<>();

    private SrcLocUses(Doc doc) {
      this.doc = doc;
    }

    static SrcLocUses of(Doc doc) {
      SrcLocUses u = new SrcLocUses(doc);
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            u.bindsByKey.putIfAbsent(b.binder().id().key(), b);
          }
        } else if (item instanceof StringItem s) {
          u.stringsByKey.putIfAbsent(s.binder().id().key(), s);
        }
      }
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            u.countBind(b);
          }
        }
      }
      for (Map.Entry<String, Bind> e : u.bindsByKey.entrySet()) {
        if (e.getValue().rhs() instanceof Closure cl) {
          Set<String> targets = new HashSet<>();
          collectUnpackTargets(cl.body(), u.stringsByKey.keySet(), targets);
          if (!targets.isEmpty()) {
            u.unpackTargets.put(e.getKey(), targets);
            for (String t : targets) {
              u.unpackUsers.computeIfAbsent(t, k -> new HashSet<>()).add(e.getKey());
            }
          }
        }
      }
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            if (b.rhs() instanceof ConRhs con) {
              u.countSrcLocArg2(con.con(), con.args());
            } else if (b.rhs() instanceof Closure cl) {
              u.countSrcLocInExpr(cl.body());
            }
          }
        }
      }
      return u;
    }

    private void countBind(Bind b) {
      if (b.rhs() instanceof ConRhs con) {
        countArgs(con.args());
      } else if (b.rhs() instanceof Closure cl) {
        countExpr(cl.body());
      }
    }

    private void countArgs(List<Arg> args) {
      for (Arg a : args) {
        if (a instanceof VarArg va) {
          totalUses.merge(va.id().key(), 1, Integer::sum);
        }
      }
    }

    private void countExpr(Expr e) {
      if (e == null) {
        return;
      }
      switch (e) {
        case App app -> {
          if (app.fun() != null) {
            totalUses.merge(app.fun().key(), 1, Integer::sum);
          }
          countArgs(app.args());
        }
        case LitE ignored -> {}
        case ConE con -> countArgs(con.args());
        case OpE op -> countArgs(op.args());
        case CaseE ce -> {
          countExpr(ce.scrut());
          for (Alt alt : ce.alts()) {
            countExpr(alt.rhs());
          }
        }
        case LetE le -> {
          for (Bind b : le.binds()) {
            countBind(b);
          }
          countExpr(le.body());
        }
        case TickE te -> countExpr(te.body());
      }
    }

    private void countSrcLocArg2(Ident con, List<Arg> args) {
      if (!isSrcLocCon(con) || args.size() != 7 || !(args.get(2) instanceof VarArg va)) {
        return;
      }
      arg2Uses.merge(va.id().key(), 1, Integer::sum);
    }

    private void countSrcLocInExpr(Expr e) {
      if (e == null) {
        return;
      }
      switch (e) {
        case ConE c -> countSrcLocArg2(c.con(), c.args());
        case App ignored -> {}
        case LitE ignored -> {}
        case OpE ignored -> {}
        case CaseE ce -> {
          countSrcLocInExpr(ce.scrut());
          for (Alt alt : ce.alts()) {
            countSrcLocInExpr(alt.rhs());
          }
        }
        case LetE le -> {
          for (Bind b : le.binds()) {
            if (b.rhs() instanceof ConRhs con) {
              countSrcLocArg2(con.con(), con.args());
            } else if (b.rhs() instanceof Closure cl) {
              countSrcLocInExpr(cl.body());
            }
          }
          countSrcLocInExpr(le.body());
        }
        case TickE te -> countSrcLocInExpr(te.body());
      }
    }

    /**
     * The {@code StaticString} key feeding a {@code SrcLoc} file
     * argument: the id itself for a direct reference, or the unique
     * unpacked string for a thunk/fun reference. Null for external or
     * ambiguous references, which are left untouched.
     */
    String resolveFileString(VarArg file) {
      String key = file.id().key();
      if (stringsByKey.containsKey(key)) {
        return key;
      }
      Bind target = bindsByKey.get(key);
      if (target != null && target.rhs() instanceof Closure) {
        Set<String> targets = unpackTargets.get(key);
        if (targets != null && targets.size() == 1) {
          return targets.iterator().next();
        }
      }
      return null;
    }

    boolean needsNormalization(String stringKey) {
      StringItem s = stringsByKey.get(stringKey);
      if (s == null || s.bytes() == null) {
        return false;
      }
      return !Arrays.equals(normalizeNixStoreLibraryPath(s.bytes()), s.bytes());
    }

    /**
     * Whether normalizing the string in place is provably private to
     * {@code SrcLoc} file positions: every reference in the whole
     * document is either directly a {@code SrcLoc} 3rd argument or the
     * unpack payload of a thunk used only as a {@code SrcLoc} 3rd
     * argument, at least one such reference exists, and neither the
     * string nor any such thunk is exported.
     */
    boolean exclusivePrivateFileUse(String stringKey) {
      StringItem s = stringsByKey.get(stringKey);
      if (s == null || s.binder().exported()) {
        return false;
      }
      int direct = arg2Uses.getOrDefault(stringKey, 0);
      Set<String> users = unpackUsers.getOrDefault(stringKey, Set.of());
      int accounted = direct;
      for (String thunk : users) {
        Bind b = bindsByKey.get(thunk);
        if (b == null || b.binder().exported() || !(b.rhs() instanceof Closure cl)) {
          return false;
        }
        accounted += countVarInExpr(cl.body(), stringKey);
        int total = totalUses.getOrDefault(thunk, 0);
        int atArg2 = arg2Uses.getOrDefault(thunk, 0);
        if (atArg2 <= 0 || total != atArg2) {
          return false;
        }
      }
      if (accounted <= 0) {
        return false;
      }
      return totalUses.getOrDefault(stringKey, 0) == accounted;
    }

    private static int countVarInExpr(Expr e, String key) {
      if (e == null) {
        return 0;
      }
      int n = 0;
      switch (e) {
        case App app -> {
          for (Arg a : app.args()) {
            if (a instanceof VarArg va && va.id().key().equals(key)) {
              n++;
            }
          }
        }
        case OpE op -> {
          for (Arg a : op.args()) {
            if (a instanceof VarArg va && va.id().key().equals(key)) {
              n++;
            }
          }
        }
        case LitE ignored -> {}
        case ConE ignored -> {}
        case CaseE ce -> {
          n += countVarInExpr(ce.scrut(), key);
          for (Alt alt : ce.alts()) {
            n += countVarInExpr(alt.rhs(), key);
          }
        }
        case LetE le -> {
          for (Bind b : le.binds()) {
            if (b.rhs() instanceof Closure cl) {
              n += countVarInExpr(cl.body(), key);
            }
          }
          n += countVarInExpr(le.body(), key);
        }
        case TickE te -> n += countVarInExpr(te.body(), key);
      }
      return n;
    }

    /** Collect {@code StaticString} args of an {@code unpackCString#} call in the body. */
    static void collectUnpackTargets(Expr e, Set<String> stringKeys, Set<String> out) {
      if (e == null) {
        return;
      }
      switch (e) {
        case App app -> {
          if (isUnpackCString(app.fun())) {
            for (Arg a : app.args()) {
              if (a instanceof VarArg va && stringKeys.contains(va.id().key())) {
                out.add(va.id().key());
              }
            }
          }
        }
        case OpE op -> {
          if (op.op() != null && isUnpackCStringOp(op.op().name())) {
            for (Arg a : op.args()) {
              if (a instanceof VarArg va && stringKeys.contains(va.id().key())) {
                out.add(va.id().key());
              }
            }
          }
        }
        case LitE ignored -> {}
        case ConE ignored -> {}
        case CaseE ce -> {
          collectUnpackTargets(ce.scrut(), stringKeys, out);
          for (Alt alt : ce.alts()) {
            collectUnpackTargets(alt.rhs(), stringKeys, out);
          }
        }
        case LetE le -> {
          for (Bind b : le.binds()) {
            if (b.rhs() instanceof Closure cl) {
              collectUnpackTargets(cl.body(), stringKeys, out);
            }
          }
          collectUnpackTargets(le.body(), stringKeys, out);
        }
        case TickE te -> collectUnpackTargets(te.body(), stringKeys, out);
      }
    }

    private static Ident unpackFunOf(Expr e) {
      if (e == null) {
        return null;
      }
      switch (e) {
        case App app -> {
          if (isUnpackCString(app.fun())) {
            return app.fun();
          }
          return null;
        }
        case OpE op -> {
          // Primop spellings carry no callee identity to mirror.
          return null;
        }
        case LitE ignored -> { return null; }
        case ConE ignored -> { return null; }
        case CaseE ce -> {
          Ident f = unpackFunOf(ce.scrut());
          if (f != null) {
            return f;
          }
          for (Alt alt : ce.alts()) {
            f = unpackFunOf(alt.rhs());
            if (f != null) {
              return f;
            }
          }
          return null;
        }
        case LetE le -> {
          for (Bind b : le.binds()) {
            if (b.rhs() instanceof Closure cl) {
              Ident f = unpackFunOf(cl.body());
              if (f != null) {
                return f;
              }
            }
          }
          return unpackFunOf(le.body());
        }
        case TickE te -> { return unpackFunOf(te.body()); }
      }
    }

    private static Expr replaceVarInExpr(Expr e, String from, Ident to) {
      if (e == null) {
        return null;
      }
      VarArg replacement = new VarArg(to);
      switch (e) {
        case App app -> {
          List<Arg> args = app.args();
          for (int i = 0; i < args.size(); i++) {
            if (args.get(i) instanceof VarArg va && va.id().key().equals(from)) {
              List<Arg> out = new ArrayList<>(args);
              out.set(i, replacement);
              for (int j = i + 1; j < out.size(); j++) {
                if (out.get(j) instanceof VarArg w && w.id().key().equals(from)) {
                  out.set(j, replacement);
                }
              }
              return new App(app.fun(), List.copyOf(out));
            }
          }
          return e;
        }
        case OpE op -> {
          List<Arg> args = op.args();
          for (int i = 0; i < args.size(); i++) {
            if (args.get(i) instanceof VarArg va && va.id().key().equals(from)) {
              List<Arg> out = new ArrayList<>(args);
              out.set(i, replacement);
              for (int j = i + 1; j < out.size(); j++) {
                if (out.get(j) instanceof VarArg w && w.id().key().equals(from)) {
                  out.set(j, replacement);
                }
              }
              return new OpE(op.op(), List.copyOf(out), op.resultReps(), op.resultTycon());
            }
          }
          return e;
        }
        case LitE ignored -> { return e; }
        case ConE c -> {
          List<Arg> args = c.args();
          for (int i = 0; i < args.size(); i++) {
            if (args.get(i) instanceof VarArg va && va.id().key().equals(from)) {
              List<Arg> out = new ArrayList<>(args);
              out.set(i, replacement);
              for (int j = i + 1; j < out.size(); j++) {
                if (out.get(j) instanceof VarArg w && w.id().key().equals(from)) {
                  out.set(j, replacement);
                }
              }
              return new ConE(c.con(), List.copyOf(out), c.argReps());
            }
          }
          return e;
        }
        case CaseE ce -> {
          Expr scrut = replaceVarInExpr(ce.scrut(), from, to);
          List<Alt> alts = null;
          for (int i = 0; i < ce.alts().size(); i++) {
            Alt a = ce.alts().get(i);
            Expr r = replaceVarInExpr(a.rhs(), from, to);
            if (r != a.rhs()) {
              if (alts == null) {
                alts = new ArrayList<>(ce.alts());
              }
              alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
            }
          }
          if (scrut == ce.scrut() && alts == null) {
            return e;
          }
          return new CaseE(scrut, ce.binder(), ce.altType(), alts == null ? ce.alts() : List.copyOf(alts));
        }
        case LetE le -> {
          List<Bind> binds = null;
          for (int i = 0; i < le.binds().size(); i++) {
            Bind b = le.binds().get(i);
            Bind nb = b;
            if (b.rhs() instanceof Closure cl) {
              Expr body = replaceVarInExpr(cl.body(), from, to);
              if (body != cl.body()) {
                nb = new Bind(b.binder(),
                    new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body, cl.typeReps(), cl.deadEnd()));
              }
            }
            if (nb != b) {
              if (binds == null) {
                binds = new ArrayList<>(le.binds());
              }
              binds.set(i, nb);
            }
          }
          Expr body = replaceVarInExpr(le.body(), from, to);
          if (binds == null && body == le.body()) {
            return e;
          }
          return new LetE(le.noEscape(), le.rec(), binds == null ? le.binds() : List.copyOf(binds), body);
        }
        case TickE te -> {
          Expr body = replaceVarInExpr(te.body(), from, to);
          if (body == te.body()) {
            return e;
          }
          return new TickE(te.tick(), body);
        }
      }
    }

    private static String synthKey(Ident orig, String name) {
      Map<String, Object> id = new LinkedHashMap<>();
      id.put("entity", "binding");
      id.put("module", orig.module());
      id.put("name", name);
      id.put("ns", "v");
      id.put("unit", orig.unit());
      return Json.render(id);
    }

    private boolean taken(String key) {
      if (bindsByKey.containsKey(key) || stringsByKey.containsKey(key)) {
        return true;
      }
      for (StringItem s : synthAddrs.values()) {
        if (s.binder().id().key().equals(key)) {
          return true;
        }
      }
      for (Bind b : synthThunks.values()) {
        if (b.binder().id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }

    private StringItem synthAddr(String stringKey) {
      StringItem have = synthAddrs.get(stringKey);
      if (have != null) {
        return have;
      }
      StringItem orig = stringsByKey.get(stringKey);
      byte[] norm = normalizeNixStoreLibraryPath(orig.bytes());
      String base = orig.binder().id().name() + "$srclocFile";
      String name = base;
      for (int n = 1; taken(synthKey(orig.binder().id(), name)); n++) {
        name = base + n;
      }
      Ident id = new Ident(synthKey(orig.binder().id(), name), "binding", orig.binder().id().unit(),
          orig.binder().id().module(), "v", name, null, -1);
      StringItem synth = new StringItem(new Binder(id, List.of(Rep.ADDR), false), norm);
      synthAddrs.put(stringKey, synth);
      stringsByKey.put(id.key(), synth);
      return synth;
    }

    private Bind synthThunk(String stringKey, String viaThunkKey) {
      if (synthThunks.containsKey(viaThunkKey)) {
        return synthThunks.get(viaThunkKey);
      }
      Bind orig = bindsByKey.get(viaThunkKey);
      if (!(orig.rhs() instanceof Closure cl) || !cl.free().isEmpty() || !cl.args().isEmpty()) {
        return null;
      }
      if (unpackFunOf(cl.body()) == null) {
        return null;
      }
      StringItem synthA = synthAddr(stringKey);
      Expr body = replaceVarInExpr(cl.body(), stringKey, synthA.binder().id());
      if (body == cl.body()) {
        return null;
      }
      String base = orig.binder().id().name() + "$srclocThunk";
      String name = base;
      for (int n = 1; taken(synthKey(orig.binder().id(), name)); n++) {
        name = base + n;
      }
      Ident id = new Ident(synthKey(orig.binder().id(), name), "binding", orig.binder().id().unit(),
          orig.binder().id().module(), "v", name, null, -1);
      Bind synth = new Bind(new Binder(id, orig.binder().reps(), false),
          new Closure(cl.update(), cl.ccs(), List.of(), List.of(), body, cl.typeReps(), cl.deadEnd()));
      synthThunks.put(viaThunkKey, synth);
      bindsByKey.put(id.key(), synth);
      return synth;
    }

    private Arg rewriteFileArg(VarArg file) {
      String target = resolveFileString(file);
      if (target == null || !needsNormalization(target) || exclusivePrivateFileUse(target)) {
        return file;
      }
      if (stringsByKey.containsKey(file.id().key()) && !bindsByKey.containsKey(file.id().key())) {
        return new VarArg(synthAddr(target).binder().id());
      }
      Bind thunk = synthThunk(target, file.id().key());
      if (thunk == null) {
        return file;
      }
      return new VarArg(thunk.binder().id());
    }

    private List<Arg> rewriteSrcLocArgs(Ident con, List<Arg> args) {
      if (!isSrcLocCon(con) || args.size() != 7 || !(args.get(2) instanceof VarArg va)) {
        return args;
      }
      Arg repl = rewriteFileArg(va);
      if (repl == va) {
        return args;
      }
      List<Arg> out = new ArrayList<>(args);
      out.set(2, repl);
      return List.copyOf(out);
    }

    private Bind rewriteBind(Bind b) {
      if (b.rhs() instanceof ConRhs con) {
        List<Arg> nargs = rewriteSrcLocArgs(con.con(), con.args());
        if (nargs == con.args()) {
          return b;
        }
        return new Bind(b.binder(), new ConRhs(con.ccs(), con.con(), nargs, con.ticks()));
      }
      if (b.rhs() instanceof Closure cl) {
        Expr nb = rewriteExpr(cl.body());
        if (nb == cl.body()) {
          return b;
        }
        return new Bind(b.binder(),
            new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), nb, cl.typeReps(), cl.deadEnd()));
      }
      return b;
    }

    private Expr rewriteExpr(Expr e) {
      if (e == null) {
        return null;
      }
      switch (e) {
        case App ignored -> { return e; }
        case LitE ignored -> { return e; }
        case OpE ignored -> { return e; }
        case ConE c -> {
          List<Arg> nargs = rewriteSrcLocArgs(c.con(), c.args());
          if (nargs == c.args()) {
            return e;
          }
          return new ConE(c.con(), nargs, c.argReps());
        }
        case CaseE ce -> {
          Expr scrut = rewriteExpr(ce.scrut());
          List<Alt> alts = null;
          for (int i = 0; i < ce.alts().size(); i++) {
            Alt a = ce.alts().get(i);
            Expr r = rewriteExpr(a.rhs());
            if (r != a.rhs()) {
              if (alts == null) {
                alts = new ArrayList<>(ce.alts());
              }
              alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
            }
          }
          if (scrut == ce.scrut() && alts == null) {
            return e;
          }
          return new CaseE(scrut, ce.binder(), ce.altType(), alts == null ? ce.alts() : List.copyOf(alts));
        }
        case LetE le -> {
          List<Bind> binds = null;
          for (int i = 0; i < le.binds().size(); i++) {
            Bind b = le.binds().get(i);
            Bind nb = rewriteBind(b);
            if (nb != b) {
              if (binds == null) {
                binds = new ArrayList<>(le.binds());
              }
              binds.set(i, nb);
            }
          }
          Expr body = rewriteExpr(le.body());
          if (binds == null && body == le.body()) {
            return e;
          }
          return new LetE(le.noEscape(), le.rec(), binds == null ? le.binds() : List.copyOf(binds), body);
        }
        case TickE te -> {
          Expr body = rewriteExpr(te.body());
          if (body == te.body()) {
            return e;
          }
          return new TickE(te.tick(), body);
        }
      }
    }

    SrcLocRewrite rewrite() {
      List<Item> items = new ArrayList<>(doc.bindings().size() + 2);
      boolean any = false;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          List<Bind> binds = new ArrayList<>(g.binds().size());
          boolean groupChanged = false;
          for (Bind b : g.binds()) {
            Bind nb = rewriteBind(b);
            binds.add(nb);
            if (nb != b) {
              groupChanged = true;
              rewrittenBinds.add(b.binder().id().key());
            }
          }
          items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : g);
          any |= groupChanged;
        } else {
          items.add(item);
        }
      }
      if (!any) {
        return new SrcLocRewrite(doc, Set.of());
      }
      for (StringItem s : synthAddrs.values()) {
        items.add(s);
      }
      if (!synthThunks.isEmpty()) {
        items.add(new BindGroup(false, List.copyOf(synthThunks.values())));
      }
      return new SrcLocRewrite(
          new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items), doc.constructors(),
              doc.tycons(), doc.externals(), doc.iface()),
          Set.copyOf(rewrittenBinds));
    }
  }

  private String registerExprLiteral(byte[] bytes) throws Failure {
    if (bytes == null) {
      throw new Failure("literal string has no bytes");
    }
    String key = Admission.exprLiteralKey(doc.unit(), doc.module(), bytes);
    byte[] prior = exprLiterals.putIfAbsent(key, bytes);
    if (prior != null && !java.util.Arrays.equals(prior, bytes)) {
      throw new Failure("expression string " + key + " has two payloads");
    }
    return key;
  }

  private Val loadExprLiteral(byte[] bytes, Method m) throws Failure {
    String key = registerExprLiteral(bytes);
    int index = statics.computeIfAbsent(key, x -> statics.size());
    staticKinds.put(key, "addr");
    Local l = m.alloc(true);
    m.cb.aload(0);
    m.cb.getfield(thisClass, "statics", CD_OBJECT_ARR);
    m.cb.ldc(index);
    m.cb.aaload();
    m.cb.astore(l.slot());
    return new Val(l, null);
  }

  /**
   * The {@code nullAddr#} pseudoop literal (HELLO-NULLADDR): the RTS pure
   * zero address ({@code Addr.nullAddr()}, PURE profile, token 0). This
   * serves expression and argument positions on the ordinary literal
   * path (no primop dispatch); static positions use the exact
   * {"null_addr":true} marker via staticDef, validated by the Linker.
   */
  private Val loadNullAddr(Method m) {
    Local l = m.alloc(true);
    m.cb.invokestatic(CD_ADDR, "nullAddr", MT_ADDR_NULLADDR);
    m.cb.astore(l.slot());
    return new Val(l, null);
  }

  /**
   * ka7 stack-clone seam: spill the continuation, bounce through a capture
   * block, deliver the managed snapshot. The capture runs at a materialized
   * safe point: the pushed return frame plus outer explicit frames are what
   * the snapshot sees. Java-local compiled flow above stays uncloned by
   * construction (probe 4's cheat). Tail calls spill nothing (no pending
   * continuation at this level) and deliver through the caller frame.
   * Clone failure faults clean with the failure reason.
   */
  private void emitCloneStack(OpE op, Cont k, Method m) throws Failure {
    if (!Admission.CLONE_STACK_LABEL.equals(op.op().name())
        || !Admission.CLONE_STACK_UNIT.equals(op.op().unit())
        || op.args().size() != 1
        || !List.of(Rep.UNLIFTED).equals(op.resultReps())
        || !zeroWidthArg(op.args().get(0), m)) {
      throw new Failure("primcall operation " + op.op().name() + " reached code generation");
    }
    ClassLimits.requireMethodCode(owner == null ? op.op().name() : owner.pretty(), 96);
    pushReturnFrameIfNeeded(k, m);
    BlockSpec cap = newBlock(Abi.FUNCTION, "<clone stack>");
    cap.wordArgs = 0;
    cap.refArgs = 0;
    cap.formalArity = 0;
    Map<String, Join> joins = new HashMap<>(m.joins);
    Map<String, LocalFn> fns = new HashMap<>(m.fns);
    LocalFunctions known = m.known;
    cap.body = cb -> guarded(() -> {
      Method rm = new Method(cb, joins, fns, known);
      rm.callerKey = m.callerKey;
      Local snap = rm.alloc(true);
      Local exc = rm.alloc(true);
      Label start = cb.newLabel();
      Label end = cb.newLabel();
      Label handler = cb.newLabel();
      cb.labelBinding(start);
      cb.aload(1);
      cb.invokestatic(CD_STACKCLONE, "snapshot", MT_STACKCLONE_SNAPSHOT);
      cb.astore(snap.slot());
      cb.aload(1);
      cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
      cb.ldc(0);
      cb.aload(snap.slot());
      cb.aastore();
      cb.labelBinding(end);
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      cb.labelBinding(handler);
      cb.astore(exc.slot());
      cb.aload(1);
      cb.aload(exc.slot());
      cb.invokevirtual(CD_CLONE_FAILED, "getMessage", MethodTypeDesc.of(CD_String));
      cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
      cb.ireturn();
      cb.exceptionCatch(start, end, handler, CD_CLONE_FAILED);
    });
    setNext(infoLoad(cap.label), m);
    m.cb.ldc(Abi.CONTINUE);
    m.cb.ireturn();
  }

  /**
   * Hello StackDecode seam: the 13 admitted {@code GHC.Internal.Stack.Decode}
   * primcalls lower to pure facade reads (DESIGN ka7-minus-capture §2.5: no
   * capture block, no return-frame push — the snapshot carrier is already
   * frozen). Per-label backstop guards mirror {@link
   * Admission#stackDecodePrimcall} exactly (label + unit + argc + exact
   * ordered result reps + snapshot-ref/offset-word lanes); anything else is
   * the same {@code Failure} an unknown primcall always raised. The 9 live
   * entries call {@code StackDecodeFacade} under an inline {@code
   * CloneFailedException} catch that faults clean (clone pattern); the 4
   * absent BCO/RET_FUN getters emit checked never-emit faults (no
   * aliasing to the same-shape real entries).
   */
  private void emitStackDecode(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String unit = op.op().unit();
    if (!Admission.CLONE_STACK_UNIT.equals(unit)) {
      throw new Failure("primcall operation " + label + " reached code generation");
    }
    switch (label) {
      case "getStackFieldszh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.WORD32), false);
        emitDecodeSingle(op, k, m, a, "getStackFields", MT_DECODE_FIELDS, false);
      }
      case "getStackInfoTableAddrzh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.ADDR), false);
        emitDecodeSingle(op, k, m, a, "getStackInfoTableAddr", MT_DECODE_ITBL_ADDR, true);
      }
      case "getStackClosurezh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.LIFTED), true);
        emitDecodeSingle(op, k, m, a, "getStackClosure", MT_DECODE_CLOSURE, true);
      }
      case "getWordzh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.WORD), true);
        emitDecodeSingle(op, k, m, a, "getWord", MT_DECODE_WORD, false);
      }
      case "getUnderflowFrameNextChunkzh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.UNLIFTED), true);
        emitDecodeSingle(op, k, m, a, "getUnderflowFrameNextChunk", MT_DECODE_UNDERFLOW, true);
      }
      case "advanceStackFrameLocationzh" -> {
        DecodeArgs a =
            requireDecodeArgs(op, m, List.of(Rep.UNLIFTED, Rep.WORD, Rep.INT), true);
        emitDecodeTuple(
            op, k, m, a, "advanceStackFrameLocation", MT_DECODE_ADVANCE,
            new boolean[] {true, false, false});
      }
      case "getSmallBitmapzh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.WORD, Rep.WORD), true);
        emitDecodeTuple(
            op, k, m, a, "getSmallBitmap", MT_DECODE_SMALL, new boolean[] {false, false});
      }
      case "getInfoTableAddrszh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.ADDR, Rep.ADDR), true);
        emitDecodeTuple(
            op, k, m, a, "getInfoTableAddrs", MT_DECODE_ITBL, new boolean[] {true, true});
      }
      case "getLargeBitmapzh" -> {
        DecodeArgs a = requireDecodeArgs(op, m, List.of(Rep.ADDR, Rep.WORD), true);
        emitDecodeTuple(
            op, k, m, a, "getLargeBitmap", MT_DECODE_LARGE, new boolean[] {true, false});
      }
      case "getRetFunSmallBitmapzh", "getBCOLargeBitmapzh", "getRetFunLargeBitmapzh",
          "isArgGenBigRetFunTypezh" -> {
        // Admitted-but-never-emit: still backstop the exact admitted shape
        // (a malformed never-emit site must mis-lower nowhere).
        List<Rep> results =
            switch (label) {
              case "getRetFunSmallBitmapzh" -> List.of(Rep.WORD, Rep.WORD);
              case "isArgGenBigRetFunTypezh" -> List.of(Rep.INT);
              default -> List.of(Rep.ADDR, Rep.WORD);
            };
        requireDecodeArgs(op, m, results, true);
        emitDecodeNever(op, m, label);
      }
      default -> throw new Failure("primcall operation " + label + " reached code generation");
    }
  }

  /**
   * Allocation-counter getter primcalls into the synchronous {@code
   * AllocationCounterOps.readCurrent}/{@code readOther} legs
   * (downward bytes, zero nursery offset; the running fiber rides
   * local slot 1). The other-target read catches the documented
   * REFUSED {@code IllegalStateException} and faults clean (StackDecode
   * clone pattern). Admission has already refused every other shape;
   * the guards below stay as backstops.
   */
  private void emitAllocCounter(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.CLONE_STACK_UNIT.equals(op.op().unit())
        || !List.of(Rep.INT64).equals(op.resultReps())) {
      throw new Failure("primcall operation " + label + " reached code generation");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    if (Admission.ALLOC_CURRENT_LABEL.equals(label)) {
      if (op.args().size() != 1 || !zeroWidthArg(op.args().get(0), m)) {
        throw new Failure(label + " argument lanes");
      }
      cb.aload(1);
      cb.invokestatic(CD_ALLOCATIONCOUNTEROPS, "readCurrent", MT_ALLOC_READ_CURRENT);
      Local result = m.alloc(false);
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
      return;
    }
    if (!Admission.ALLOC_OTHER_LABEL.equals(label)
        || op.args().size() != 2
        || !zeroWidthArg(op.args().get(1), m)) {
      throw new Failure("primcall operation " + label + " reached code generation");
    }
    Val tid = argVal(op.args().get(0), m);
    if (!tid.ref()) {
      throw new Failure(label + " argument lanes");
    }
    Local out = m.alloc(false);
    Local exc = m.alloc(true);
    Label start = cb.newLabel();
    Label end = cb.newLabel();
    Label handler = cb.newLabel();
    Label ok = cb.newLabel();
    cb.labelBinding(start);
    cb.aload(1);
    load(tid, cb);
    cb.invokestatic(CD_ALLOCATIONCOUNTEROPS, "readOther", MT_ALLOC_READ_OTHER);
    cb.lstore(out.slot());
    cb.labelBinding(end);
    cb.goto_(ok);
    cb.labelBinding(handler);
    cb.astore(exc.slot());
    cb.aload(1);
    cb.aload(exc.slot());
    cb.invokevirtual(
        ClassDesc.of("java.lang.IllegalStateException"),
        "getMessage",
        MethodTypeDesc.of(CD_String));
    cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
    cb.ireturn();
    cb.exceptionCatch(
        start, end, handler, ClassDesc.of("java.lang.IllegalStateException"));
    cb.labelBinding(ok);
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * Boot-closure panic primcalls: the exact {@code stg_paniczh} /
   * {@code stg_absentErrorzh} {@code (addr, void#) -> []} shapes into the
   * synchronous {@code CStringOps.panic} / {@code absentError} legs (the
   * NUL-terminated message decodes from the ADDR lane; either leg faults
   * the fiber). The int status dispatches FAULT immediately (progArgv
   * precedent); RETURN delivers the empty result. Admission has already
   * refused every other shape; the guards below stay as backstops.
   */
  private void emitPanicPrimcall(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.PANIC_PRIMCALL_LABEL.equals(label)) {
      method = "panic";
    } else if (Admission.ABSENT_ERROR_PRIMCALL_LABEL.equals(label)) {
      method = "absentError";
    } else {
      throw new Failure("primcall operation " + label + " reached code generation");
    }
    if (!Admission.CLONE_STACK_UNIT.equals(op.op().unit())
        || op.args().size() != 2
        || !op.resultReps().isEmpty()) {
      throw new Failure("primcall operation " + label + " reached code generation");
    }
    Val msg = argVal(op.args().get(0), m);
    if (!msg.ref() || !zeroWidthArg(op.args().get(1), m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    load(msg, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_CSTRINGOPS, method, MT_CSTRINGOPS_PANIC);
    Label notFault = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(notFault);
    cb.ireturn();
    cb.labelBinding(notFault);
    cb.pop();
    deliver(List.of(), k, m);
  }

  /** Resolved decode actuals: snapshot ref local + optional offset word local. */
  private record DecodeArgs(Local snap, Local off) {}

  /**
   * Backstop for one admitted decode shape: exact argc, exact ordered
   * result reps, snapshot in the ref lane, offset in the word lane (a
   * WORD-literal actual materializes to a local; real sites pass literal
   * {@code 0}). Lanes resolve once here so static loads never duplicate.
   */
  private DecodeArgs requireDecodeArgs(OpE op, Method m, List<Rep> results, boolean binary)
      throws Failure {
    String bad = "primcall operation " + op.op().name() + " reached code generation";
    if (op.args().size() != (binary ? 2 : 1) || !results.equals(op.resultReps())) {
      throw new Failure(bad);
    }
    Val s = argVal(op.args().get(0), m);
    if (s.local() == null || !s.ref()) {
      throw new Failure(bad);
    }
    Local off = null;
    if (binary) {
      Val o = argVal(op.args().get(1), m);
      if (o.local() != null) {
        if (o.ref()) {
          throw new Failure(bad);
        }
        off = o.local();
      } else if (o.word() != null) {
        off = m.alloc(false);
        m.cb.ldc(o.word());
        m.cb.lstore(off.slot());
      } else {
        throw new Failure(bad);
      }
    }
    return new DecodeArgs(s.local(), off);
  }

  /** One single-value facade read under an inline clone-fault catch. */
  private void emitDecodeSingle(
      OpE op, Cont k, Method m, DecodeArgs a, String method, MethodTypeDesc mt, boolean resultRef)
      throws Failure {
    ClassLimits.requireMethodCode(owner == null ? op.op().name() : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    Local out = m.alloc(resultRef);
    Local exc = m.alloc(true);
    Label start = cb.newLabel();
    Label end = cb.newLabel();
    Label handler = cb.newLabel();
    Label ok = cb.newLabel();
    cb.labelBinding(start);
    cb.aload(a.snap().slot());
    if (a.off() != null) {
      cb.lload(a.off().slot());
    }
    cb.invokestatic(CD_STACKDECODE, method, mt);
    if (resultRef) {
      cb.astore(out.slot());
    } else {
      cb.lstore(out.slot());
    }
    cb.labelBinding(end);
    cb.goto_(ok);
    cb.labelBinding(handler);
    cb.astore(exc.slot());
    cb.aload(1);
    cb.aload(exc.slot());
    cb.invokevirtual(CD_CLONE_FAILED, "getMessage", MethodTypeDesc.of(CD_String));
    cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
    cb.ireturn();
    cb.exceptionCatch(start, end, handler, CD_CLONE_FAILED);
    cb.labelBinding(ok);
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * One tuple facade fill: the Fiber result bank first, then immediate
   * bank-to-local reads in result order ({@code takeR} clears, so each
   * ref slot reads exactly once), then delivery in result order.
   */
  private void emitDecodeTuple(
      OpE op, Cont k, Method m, DecodeArgs a, String method, MethodTypeDesc mt, boolean[] refLanes)
      throws Failure {
    ClassLimits.requireMethodCode(owner == null ? op.op().name() : owner.pretty(), 128);
    CodeBuilder cb = m.cb;
    Local exc = m.alloc(true);
    Label start = cb.newLabel();
    Label end = cb.newLabel();
    Label handler = cb.newLabel();
    Label ok = cb.newLabel();
    cb.labelBinding(start);
    cb.aload(1);
    cb.aload(a.snap().slot());
    cb.lload(a.off().slot());
    cb.invokestatic(CD_STACKDECODE, method, mt);
    cb.labelBinding(end);
    cb.goto_(ok);
    cb.labelBinding(handler);
    cb.astore(exc.slot());
    cb.aload(1);
    cb.aload(exc.slot());
    cb.invokevirtual(CD_CLONE_FAILED, "getMessage", MethodTypeDesc.of(CD_String));
    cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
    cb.ireturn();
    cb.exceptionCatch(start, end, handler, CD_CLONE_FAILED);
    cb.labelBinding(ok);
    List<Val> results = new ArrayList<>(refLanes.length);
    int wi = 0;
    int ri = 0;
    for (boolean ref : refLanes) {
      Local l = m.alloc(ref);
      if (ref) {
        loadTakeR(cb, ri++);
        cb.astore(l.slot());
      } else {
        loadW(cb, wi++);
        cb.lstore(l.slot());
      }
      results.add(new Val(l, null));
    }
    deliver(results, k, m);
  }

  /**
   * Admitted-but-never-emit fault: a runtime {@code FAULT} with a pinned
   * per-label message (link stays green). No delivery: control never
   * continues past a BCO/RET_FUN getter (out of scope by design).
   */
  private void emitDecodeNever(OpE op, Method m, String label) throws Failure {
    ClassLimits.requireMethodCode(owner == null ? op.op().name() : owner.pretty(), 32);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc("stack-decode never-emit: " + label + " (BCO/RET_FUN out of scope)");
    cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
    cb.ireturn();
  }

  /**
   * ADR 0015 v6 foreign dispatch (v5 arms carried). Admission has already refused every
   * non-allowlisted foreign op; the per-label guards below stay as backstops.
   */
  private void emitForeign(OpE op, Cont k, Method m) throws Failure {
    // W18-1: owner-relative heap memchr intrinsic (no pin, no FFI downcall).
    // Fail-closed: any shape surprise keeps the legacy foreign path below.
    if (MemchrIntrinsic.emitIfApplicable(ctx, op, k, m)) {
      return;
    }
    String label = op.op().name();
    if (Admission.H1_WRITE_LABEL.equals(label)) {
      emitH1Write(op, k, m);
    } else if (Admission.MD5_INIT_LABEL.equals(label)
        || Admission.MD5_UPDATE_LABEL.equals(label)
        || Admission.MD5_FINAL_LABEL.equals(label)) {
      emitMd5(op, k, m);
    } else if (Admission.LIBDW_POOL_TAKE_LABEL.equals(label)
        || Admission.LIBDW_POOL_CLEAR_LABEL.equals(label)
        || Admission.LIBDW_GET_BACKTRACE_LABEL.equals(label)
        || Admission.LIBDW_LOOKUP_LOCATION_LABEL.equals(label)) {
      emitLibdw(op, k, m);
    } else if (Admission.IPE_LABEL.equals(label)) {
      emitIpe(op, k, m);
    } else if (Admission.ICONV_LOCALE_LABEL.equals(label)) {
      emitIconvLocale(op, k, m);
    } else if (Admission.ICONV_OPEN_LABEL.equals(label)) {
      emitIconvOpen(op, k, m);
    } else if (Admission.ICONV_CLOSE_LABEL.equals(label)) {
      emitIconvClose(op, k, m);
    } else if (Admission.ICONV_CONVERT_LABEL.equals(label)) {
      emitIconvConvert(op, k, m);
    } else if (Admission.FD_ERRNO_LABEL.equals(label)) {
      emitFdGetErrno(op, k, m);
    } else if (Admission.CLOCK_MONOTONIC_NSEC_LABEL.equals(label)) {
      emitClockMonotonicNsec(op, k, m);
    } else if (Admission.FD_BOUND_LABEL.equals(label)) {
      emitFdBoundThreads(op, k, m);
    } else if (Admission.FD_STRERROR_LABEL.equals(label)) {
      emitFdStrerror(op, k, m);
    } else if (Admission.FD_READ_UNSAFE_LABEL.equals(label)) {
      emitFdReadUnsafe(op, k, m);
    } else if (Admission.FD_WRITE_UNSAFE_LABEL.equals(label)) {
      emitFdWriteUnsafe(op, k, m);
    } else if (Admission.FD_READ_SAFE_LABEL.equals(label)) {
      emitFdReadSafe(op, k, m);
    } else if (Admission.FD_DUP_LABEL.equals(label)) {
      emitFdDup(op, k, m);
    } else if (Admission.FD_UNLOCK_LABEL.equals(label)) {
      emitFdUnlock(op, k, m);
    } else if (Admission.FD_CLOSE_LABEL.equals(label)) {
      emitFdClose(op, k, m);
    } else if (Admission.STDIO_PUTCHAR_LABEL.equals(label)) {
      emitStdioPutchar(op, k, m);
    } else if (Admission.FD_ISATTY_LABEL.equals(label)) {
      emitFdIsatty(op, k, m);
    } else if (Admission.FD_LSEEK_LABEL.equals(label)) {
      emitFdLseek(op, k, m);
    } else if (Admission.SEEK_SET_LABEL.equals(label)
        || Admission.SEEK_CUR_LABEL.equals(label)
        || Admission.SEEK_END_LABEL.equals(label)) {
      emitFdSeekConst(op, k, m);
    } else if (Admission.FD_FTRUNCATE_LABEL.equals(label)) {
      emitFdFtruncate(op, k, m);
    } else if (Admission.FD_DUP2_LABEL.equals(label)) {
      emitFdDup2(op, k, m);
    } else if (Admission.SIG_INSTALL_LABEL.equals(label)) {
      emitSigInstall(op, k, m);
    } else if (Admission.REPORT_STACK_OVERFLOW_LABEL.equals(label)) {
      emitReportStackOverflow(op, k, m);
    } else if (Admission.ERROR_BELCH_LABEL.equals(label)) {
      emitErrorBelch(op, k, m);
    } else if (Admission.GET_PROG_ARGV_LABEL.equals(label)
        || Admission.GET_FULL_PROG_ARGV_LABEL.equals(label)) {
      emitProgArgv(op, k, m);
    } else if (Admission.FLOAT_WORD_DOUBLE_LABEL.equals(label)
        || Admission.FLOAT_INT_DOUBLE_LABEL.equals(label)
        || Admission.FLOAT_WORD_FLOAT_LABEL.equals(label)
        || Admission.FLOAT_INT_FLOAT_LABEL.equals(label)) {
      emitPrimFloat(op, k, m);
    } else if (Admission.RINT_DOUBLE_LABEL.equals(label)
        || Admission.RINT_FLOAT_LABEL.equals(label)) {
      emitRintForeign(op, k, m);
    } else if (Admission.REPORT_HEAP_OVERFLOW_LABEL.equals(label)) {
      emitReportHeapOverflow(op, k, m);
    } else if (Admission.SHUTDOWN_EXIT_LABEL.equals(label)) {
      emitShutdown(op, k, m, true);
    } else if (Admission.SHUTDOWN_SIGNAL_LABEL.equals(label)) {
      emitShutdown(op, k, m, false);
    } else if (Admission.TERMIOS_LFLAG_LABEL.equals(label)
        || Admission.TERMIOS_POKE_LFLAG_LABEL.equals(label)
        || Admission.TERMIOS_PTR_C_CC_LABEL.equals(label)) {
      emitTermiosField(op, k, m);
    } else if (Admission.TERMIOS_ICANON_LABEL.equals(label)
        || Admission.TERMIOS_ECHO_LABEL.equals(label)
        || Admission.TERMIOS_VMIN_LABEL.equals(label)
        || Admission.TERMIOS_VTIME_LABEL.equals(label)
        || Admission.TERMIOS_TCSANOW_LABEL.equals(label)
        || Admission.TERMIOS_SIGTTOU_LABEL.equals(label)
        || Admission.TERMIOS_SIG_BLOCK_LABEL.equals(label)
        || Admission.TERMIOS_SIG_SETMASK_LABEL.equals(label)) {
      emitTermiosConst(op, k, m);
    } else if (Admission.TERMIOS_SIZEOF_TERMIOS_LABEL.equals(label)
        || Admission.TERMIOS_SIZEOF_STAT_LABEL.equals(label)
        || Admission.TERMIOS_SIZEOF_SIGSET_LABEL.equals(label)
        || Admission.TERMIOS_BUFSIZ_LABEL.equals(label)) {
      emitTermiosSize(op, k, m);
    } else if (Admission.TCGETATTR_WRAPPER_LABEL.equals(label)) {
      emitTcgetattr(op, k, m);
    } else if (Admission.SIGEMPTYSET_WRAPPER_LABEL.equals(label)) {
      emitSigemptyset(op, k, m);
    } else if (Admission.SIGADDSET_WRAPPER_LABEL.equals(label)) {
      emitSigaddset(op, k, m);
    } else if (Admission.SIGPROCMASK_WRAPPER_LABEL.equals(label)) {
      emitSigprocmask(op, k, m);
    } else if (Admission.TCSETATTR_WRAPPER_LABEL.equals(label)) {
      emitTcsetattr(op, k, m);
    } else if (Admission.SAVED_TERMIOS_GET_LABEL.equals(label)
        || Admission.SAVED_TERMIOS_SET_LABEL.equals(label)) {
      emitSavedTermios(op, k, m);
    } else if ((Admission.MALLOC_LABEL.equals(label)
            || Admission.FREE_LABEL.equals(label))
        && "unsafe".equals(op.op().safety())) {
      // D-079: only unsafe malloc/free take the pinned emitter; safe /
      // interruptible malloc/free admitted via userForeign fall through
      // to emitUserForeign below.
      emitMallocFree(op, k, m);
    } else if (Admission.MEMMOVE_LABEL.equals(label)) {
      emitMemmoveCopy(op, k, m);
    } else if (Admission.STRLEN_LABEL.equals(label)) {
      emitStrlenCString(op, k, m);
    } else if (Admission.FLOAT_NAN_LABEL.equals(label)
        || Admission.FLOAT_INFINITE_LABEL.equals(label)
        || Admission.FLOAT_DENORMAL_LABEL.equals(label)
        || Admission.FLOAT_NEGZERO_LABEL.equals(label)
        || Admission.FLOAT_FINITE_LABEL.equals(label)) {
      emitFloatClassify(op, k, m);
    } else if (Admission.DOUBLE_NAN_LABEL.equals(label)
        || Admission.DOUBLE_INFINITE_LABEL.equals(label)
        || Admission.DOUBLE_DENORMAL_LABEL.equals(label)
        || Admission.DOUBLE_NEGZERO_LABEL.equals(label)
        || Admission.DOUBLE_FINITE_LABEL.equals(label)) {
      emitDoubleClassify(op, k, m);
    } else if (Admission.FSTAT_LABEL.equals(label)) {
      emitHscoreFstat(op, k, m);
    } else if (Admission.ST_DEV_LABEL.equals(label)
        || Admission.ST_INO_LABEL.equals(label)
        || Admission.ST_MODE_LABEL.equals(label)
        || Admission.ST_SIZE_LABEL.equals(label)) {
      emitStatField(op, k, m);
    } else if (Admission.S_ISDIR_LABEL.equals(label)
        || Admission.S_ISREG_LABEL.equals(label)
        || Admission.S_ISCHR_LABEL.equals(label)
        || Admission.S_ISBLK_LABEL.equals(label)
        || Admission.S_ISFIFO_LABEL.equals(label)
        || Admission.S_ISSOCK_LABEL.equals(label)) {
      emitModeTest(op, k, m);
    } else if (Admission.EVENT_MANAGER_STORE_LABEL.equals(label)
        || Admission.TIMER_MANAGER_STORE_LABEL.equals(label)
        || Admission.SIGNAL_HANDLER_STORE_LABEL.equals(label)) {
      emitEventManagerStore(op, k, m);
    } else if (Admission.EVENT_IO_MANAGER_THREAD_STORE_LABEL.equals(label)
        || Admission.TIMER_IO_MANAGER_THREAD_STORE_LABEL.equals(label)) {
      emitIOManagerThreadStore(op, k, m);
    } else if (Admission.HS_FREE_STABLE_PTR_LABEL.equals(label)) {
      emitHsFreeStablePtr(op, k, m);
    } else if (Admission.FD_WRITE_SAFE_LABEL.equals(label)) {
      emitFdWriteSafe(op, k, m);
    } else if (Admission.FD_READY_LABEL.equals(label)) {
      if ("safe".equals(op.op().safety())) {
        emitFdReadySafe(op, k, m);
      } else {
        emitFdReadyUnsafe(op, k, m);
      }
    } else if (Admission.S0_REALM_LABEL.equals(label)
        || Admission.S0_CAPTURE_LABEL.equals(label)
        || Admission.S0_WRITEBACK_LABEL.equals(label)
        || Admission.S0_RELEASE_LABEL.equals(label)) {
      emitS0ManagedSnapshot(op, k, m);
    } else if (Admission.PERFORM_MAJOR_GC_LABEL.equals(label)
        || Admission.PERFORM_BLOCKING_MAJOR_GC_LABEL.equals(label)
        || Admission.PERFORM_GC_LABEL.equals(label)) {
      emitPerformGcForeign(op, k, m);
    } else if (Admission.SET_MAIN_THREAD_LABEL.equals(label)) {
      emitSetMainThread(op, k, m);
    } else if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      emitUserForeign(op, k, m);
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
  }

  private Rep userFfiArgRep(Arg a, Method m) {
    return switch (a) {
      case LitArg la -> switch (la.lit().kind()) {
        case "number" -> Rep.scalarNamed(la.lit().type());
        case "double" -> Rep.DOUBLE;
        case "float" -> Rep.FLOAT;
        case "char" -> Rep.WORD;
        case "string", "null-addr", "label" -> Rep.ADDR;
        default -> null;
      };
      case VarArg va -> {
        if (va.id().isLocal()) {
          yield m.repEnv.get(va.id().key());
        }
        Admission.Top t = admission.top(va.id());
        if (t != null && t.kind() == Admission.TopKind.ADDR) {
          yield Rep.ADDR;
        }
        External e = doc.externals().get(va.id().key());
        if (e != null && e.reps() != null && e.reps().size() == 1) {
          yield e.reps().get(0);
        }
        // D-070: agree with Admission.argReps: a non-ADDR top whose binder
        // reps are exactly [UNLIFTED] classifies as UNLIFTED.
        if (t != null
            && t.bind() != null
            && t.bind().binder() != null
            && t.bind().binder().reps() != null
            && t.bind().binder().reps().equals(List.of(Rep.UNLIFTED))) {
          yield Rep.UNLIFTED;
        }
        yield Rep.LIFTED;
      }
    };
  }

  /**
   * Pre-resolved FFI plan fields for this emission. A throwaway probe compiles
   * the module once through the legacy path to collect the exact
   * (symbol, signature) keys the real emission will meet (the signature needs
   * the full binder/rep environment, so only a real emission computes it); the
   * real pass then declares one lazy {@code FFI_PLAN_<N>} static per key and
   * emits plan calls. Modules without foreign operations skip the probe.
   */
  private Map<String, Integer> collectFfiPlans() throws Failure {
    if (!mentionsForeign(doc)) {
      return Map.of();
    }
    Codegen probe =
        new Codegen(admission, doc, verdicts, workerSub, planSel, collectionSel, frameSel);
    probe.ffiPlans = Map.of();
    probe.collectedPlanKeys = new ArrayList<>();
    probe.compile();
    Map<String, Integer> out = new LinkedHashMap<>();
    for (String key : probe.collectedPlanKeys) {
      out.putIfAbsent(key, out.size());
    }
    return Map.copyOf(out);
  }

  private static boolean mentionsForeign(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && mentionsForeignExpr(cl.body())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean mentionsForeignExpr(Expr e) {
    return switch (e) {
      case App app -> false;
      case LitE l -> false;
      case ConE c -> false;
      case OpE op -> "foreign".equals(op.op().k());
      case CaseE c -> mentionsForeignExpr(c.scrut())
          || c.alts().stream().anyMatch(a -> mentionsForeignExpr(a.rhs()));
      case LetE l -> l.binds().stream().anyMatch(b -> b.rhs() instanceof Closure cl
          && mentionsForeignExpr(cl.body())) || mentionsForeignExpr(l.body());
      case TickE t -> mentionsForeignExpr(t.body());
    };
  }

  private int ffiPlanCount() {
    return ffiPlans == null ? 0 : ffiPlans.size();
  }

  /**
   * The plan field for this static call site, or null for the legacy path
   * (dynamic, wrapper, stdcall, admitted rows that never reach user foreign, or
   * a key the probe never met). On a collection probe, records every eligible
   * static key and always answers null so the probe emits the legacy path.
   */
  private Integer planIndexFor(String label, String sigStr, Jstg.Op o) {
    boolean eligible = ("ccall".equals(o.conv()) || "capi".equals(o.conv()))
        && "static".equals(o.target())
        && !"wrapper".equals(label)
        && !"<wrapper>".equals(label);
    if (collectedPlanKeys != null) {
      if (eligible) {
        collectedPlanKeys.add(label + "\0" + sigStr);
      }
      return null;
    }
    if (!eligible || ffiPlans == null) {
      return null;
    }
    return ffiPlans.get(label + "\0" + sigStr);
  }

  /**
   * Load the pre-resolved plan for field {@code idx}, resolving it on first use
   * through {@code MallocOps.resolveDowncallPlan} and caching it in the static.
   * There is no {@code <clinit>} (the Loader bans initializers in generated
   * modules); the benign first-use race resolves twice and keeps one winning
   * immutable plan. A {@code null} plan (special symbol) is stored as-is and
   * re-resolved per call, exactly like the legacy path.
   */
  private void emitLazyPlanLoad(CodeBuilder cb, int idx, String symbol, String sigStr) {
    cb.getstatic(thisClass, "FFI_PLAN_" + idx, CD_Object);
    cb.dup();
    Label ready = cb.newLabel();
    cb.ifnonnull(ready);
    cb.pop();
    cb.ldc(symbol);
    cb.ldc(sigStr);
    cb.invokestatic(CD_MALLOCOPS, "resolveDowncallPlan", MT_MALLOCOPS_RESOLVE_PLAN);
    cb.dup();
    cb.putstatic(thisClass, "FFI_PLAN_" + idx, CD_Object);
    cb.labelBinding(ready);
  }

  private void emitUserForeign(OpE op, Cont k, Method m) throws Failure {
    Jstg.Op o = op.op();
    String label = o.name();
    boolean dynamic = "dynamic".equals(o.target());
    if (!("ccall".equals(o.conv()) || "capi".equals(o.conv()) || "stdcall".equals(o.conv()))
        || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()) || "interruptible".equals(o.safety()))
        || !("static".equals(o.target()) || dynamic)
        || op.args().isEmpty()
        || !zeroWidthArg(op.args().get(op.args().size() - 1), m)) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    int n = op.args().size() - 1;
    if (dynamic && n < 1) {
      throw new Failure("dynamic foreign operation " + label + " missing function pointer");
    }
    String resRepName;
    boolean hasResult;
    boolean refResult = false;
    if (op.resultReps().isEmpty()) {
      resRepName = "void";
      hasResult = false;
    } else if (op.resultReps().size() == 1) {
      Rep resRep = op.resultReps().get(0);
      resRepName = Admission.userFfiRepName(resRep);
      if (resRepName == null || "unlifted".equals(resRepName)) {
        throw new Failure("foreign operation " + label + " result rep " + resRep);
      }
      hasResult = true;
      refResult = resRep.isRef();
    } else {
      throw new Failure("foreign operation " + label + " multi result " + op.resultReps());
    }
    StringBuilder sig = new StringBuilder();
    List<Val> vals = new ArrayList<>(n);
    List<String> argRepNames = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      Arg a = op.args().get(i);
      Val v = argVal(a, m);
      Rep r = userFfiArgRep(a, m);
      String rn = r == null ? null : Admission.userFfiRepName(r);
      if (rn == null) {
        throw new Failure("foreign operation " + label + " arg " + i + " rep " + r);
      }
      if (i > 0) {
        sig.append(',');
      }
      sig.append(rn);
      vals.add(v);
      argRepNames.add(rn);
    }
    sig.append("->").append(resRepName);
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64 + 16 * n);
    CodeBuilder cb = m.cb;
    // W7-1/W7-2: direct unboxed RTS ThreadId# helper fast path when GHC inlines
    // Eq/Ord/Show ThreadId foreign calls into user modules (zero Object[] or Long boxing).
    if (!dynamic && hasResult && !refResult) {
      if ("rts_getThreadId".equals(label) && n == 1 && vals.get(0).ref()) {
        load(vals.get(0), cb);
        cb.invokestatic(
            CD_MALLOCOPS, "rtsGetThreadIdFast", MethodTypeDesc.of(CD_long, CD_Object));
        Local out = m.alloc(false);
        cb.lstore(out.slot());
        deliver(List.of(new Val(out, null)), k, m);
        return;
      }
      if (("cmp_thread".equals(label) || "eq_thread".equals(label))
          && n == 2
          && vals.get(0).ref()
          && vals.get(1).ref()) {
        load(vals.get(0), cb);
        load(vals.get(1), cb);
        cb.invokestatic(
            CD_MALLOCOPS,
            "cmp_thread".equals(label) ? "cmpThreadFast" : "eqThreadFast",
            MethodTypeDesc.of(CD_long, CD_Object, CD_Object));
        Local out = m.alloc(false);
        cb.lstore(out.slot());
        deliver(List.of(new Val(out, null)), k, m);
        return;
      }
    }
    String sigStr = sig.toString();
    Integer planIdx = planIndexFor(label, sigStr, o);
    // W11-1: zero- to six-word-argument calls with a word result take the
    // unboxed plan overloads (no caller-side array or boxing); void results
    // take them too and the long answer is discarded. Every other static
    // shape takes the boxed plan call. Pointer arguments and reference
    // results always take the boxed path. Float/double lanes ride the word
    // lane here exactly as before; MallocOps falls back to the boxed path
    // cleanly when no unboxed handle exists for the signature.
    boolean unboxed = planIdx != null
        && !refResult
        && n >= 0
        && n <= 6
        && vals.stream().allMatch(v -> !v.ref());
    // W20-2: ccall unsafe non-interruptible static C symbols with 0..6
    // scalar long-lane arguments and a void/long result emit an
    // invokedynamic FfiDowncallBootstrap site (ADR 0012 §1b) instead of
    // the plan-call path. The bootstrap links through the same cached
    // DowncallPlan the per-call path uses: verified leaves bind their
    // unboxed handle directly (a compile-time constant for C2), every other
    // symbol binds the zero-box invokeForeignPlan<N>L adapter. The inline
    // checkPostCall below is preserved verbatim, so f.raised async
    // exceptions and scheduler exit requests still deliver immediately
    // post-call (INV-RTS-002). Every other shape (pointer/float lanes,
    // safe/interruptible/dynamic targets, wrapper labels) stays on the
    // plan-call path with identical semantics.
    boolean indy = !dynamic
        && "ccall".equals(o.conv())
        && "unsafe".equals(o.safety())
        && "static".equals(o.target())
        && !"wrapper".equals(label)
        && !"<wrapper>".equals(label)
        && !label.startsWith("&")
        && !label.startsWith("<")
        && collectedPlanKeys == null
        && !refResult
        && n >= 0
        && n <= 6
        && vals.stream().allMatch(v -> !v.ref())
        && ("void".equals(resRepName) || isIndyWordRep(resRepName))
        && argRepNames.stream().allMatch(Codegen::isIndyWordRep);
    if (indy) {
      for (Val v : vals) {
        load(v, cb);
      }
      ClassDesc[] indyParams = new ClassDesc[n];
      java.util.Arrays.fill(indyParams, CD_long);
      MethodTypeDesc indyMt = MethodTypeDesc.of(CD_long, indyParams);
      cb.invokedynamic(
          java.lang.constant.DynamicCallSiteDesc.of(bsmForFfiArity(n), label, indyMt, sigStr));
    } else if (planIdx != null) {
      emitLazyPlanLoad(cb, planIdx, label, sigStr);
      cb.ldc(label);
      cb.ldc(sigStr);
    } else {
      cb.ldc(dynamic ? "<dynamic>" : label);
      cb.ldc(sigStr);
    }
    Local unboxedTmp = null;
    if (indy) {
      // The indy site already consumed the loaded longs and answered a
      // long: stash it first so the status check runs on an empty stack,
      // exactly like the unboxed plan path below.
      unboxedTmp = m.alloc(false);
      cb.lstore(unboxedTmp.slot());
    } else if (!unboxed) {
      cb.ldc(n);
      cb.anewarray(CD_Object);
      for (int i = 0; i < n; i++) {
        cb.dup();
        cb.ldc(i);
        Val v = vals.get(i);
        load(v, cb);
        if (!v.ref()) {
          cb.invokestatic(
              java.lang.constant.ConstantDescs.CD_Long,
              "valueOf",
              MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_Long, CD_long));
        }
        cb.aastore();
      }
      cb.invokestatic(CD_MALLOCOPS,
          planIdx != null ? "invokeForeignPlan" : "invokeForeign",
          planIdx != null ? MT_MALLOCOPS_INVOKE_PLAN : MT_MALLOCOPS_INVOKE_FOREIGN);
    } else {
      for (Val v : vals) {
        load(v, cb);
      }
      String[] unboxedNames = {"invokeForeignPlan0L", "invokeForeignPlan1L", "invokeForeignPlan2L",
          "invokeForeignPlan3L", "invokeForeignPlan4L", "invokeForeignPlan5L",
          "invokeForeignPlan6L"};
      MethodTypeDesc[] unboxedMts = {MT_MALLOCOPS_INVOKE_PLAN_0L, MT_MALLOCOPS_INVOKE_PLAN_1L,
          MT_MALLOCOPS_INVOKE_PLAN_2L, MT_MALLOCOPS_INVOKE_PLAN_3L, MT_MALLOCOPS_INVOKE_PLAN_4L,
          MT_MALLOCOPS_INVOKE_PLAN_5L, MT_MALLOCOPS_INVOKE_PLAN_6L};
      cb.invokestatic(CD_MALLOCOPS, unboxedNames[n], unboxedMts[n]);
      // Two-slot values cannot ride the swap dance below (it would not
      // verify): stash the long first so the status check runs on an empty
      // stack. The early return forgets the stashed long; the success path
      // reloads and delivers it (or drops it for a void result).
      unboxedTmp = m.alloc(false);
      cb.lstore(unboxedTmp.slot());
    }
    Label postCallOk = cb.newLabel();
    cb.aload(1);
    cb.invokestatic(CD_MALLOCOPS, "checkPostCall", MT_MALLOCOPS_CHECK_POST_CALL);
    cb.dup();
    cb.ifeq(postCallOk);
    if (!unboxed && !indy) {
      cb.swap();
      cb.pop();
      cb.ireturn();
      cb.labelBinding(postCallOk);
      cb.pop();
    } else {
      cb.ireturn();
      cb.labelBinding(postCallOk);
      cb.pop();
      if (!hasResult) {
        deliver(List.of(), k, m);
      } else {
        cb.lload(unboxedTmp.slot());
        Local out = m.alloc(false);
        cb.lstore(out.slot());
        deliver(List.of(new Val(out, null)), k, m);
      }
      return;
    }
    if (!hasResult) {
      cb.pop();
      deliver(List.of(), k, m);
    } else if (refResult) {
      cb.checkcast(CD_ADDR);
      Local out = m.alloc(true);
      cb.astore(out.slot());
      deliver(List.of(new Val(out, null)), k, m);
    } else {
      cb.checkcast(java.lang.constant.ConstantDescs.CD_Long);
      cb.invokevirtual(
          java.lang.constant.ConstantDescs.CD_Long,
          "longValue",
          MethodTypeDesc.of(CD_long));
      Local out = m.alloc(false);
      cb.lstore(out.slot());
      deliver(List.of(new Val(out, null)), k, m);
    }
  }

  /**
   * HELLO-FFI setMainThread row: the exact {@code (unlifted, void#)
   * -> []} shape into the synchronous {@code
   * TopHandlerOps.installMainThread} leg (Weak# ThreadId root install,
   * opaque carrier popped, no park). The unlifted raw {@code Weak#}
   * value rides the ref lane as a plain Object (no Addr cast: the
   * callee takes Object and shape-gates it). Admission has already
   * refused every other shape; the guards below stay as backstops.
   */
  private void emitSetMainThread(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.SET_MAIN_THREAD_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val weak = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (!weak.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(weak, cb);
    cb.invokestatic(CD_TOPHANDLEROPS, "installMainThread", MT_TOPHANDLEROPS_INSTALL);
    cb.pop();
    deliver(List.of(), k, m);
  }

  /**
   * IPE-META-001 row: checked ADDR lanes into {@code IpeOps.lookup}, WORD8
   * result on a long lane (boolean 0/1 needs no masking). Admission has
   * already refused every other shape; the guards below stay as backstops.
   */
  private void emitIpe(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.IPE_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(Rep.WORD8).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(2);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    Val key = argVal(op.args().get(0), m);
    Val out = argVal(op.args().get(1), m);
    if (!key.ref() || !out.ref()) {
      throw new Failure(label + " address lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(key, cb);
    cb.checkcast(CD_ADDR);
    load(out, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_IPE, "lookup", MT_IPE_LOOKUP);
    Local result = m.alloc(false);
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI iconv row: the exact {@code localeEncoding(void#)} shape
   * into {@code LocaleIconvOwner.localeEncodingAddr}, an owned STATIC
   * codeset Addr on a ref lane. Admission has already refused every
   * other shape; the guards below stay as backstops.
   */
  private void emitIconvLocale(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.ICONV_LOCALE_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !List.of(Rep.ADDR).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.invokestatic(CD_ICONVOWNER, "localeEncodingAddr", MT_ICONVOWNER_LOCALE);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * HELLO-FFI iconv rows: the exact {@code hs_iconv_open(addr,addr,void#)}
   * shape into {@code IconvOps.open} (numeric session id, only {@code -1}
   * and positive ids cross the lane) and {@code hs_iconv_close(int64,
   * void#)} into {@code IconvOps.close} (INT32 rides the long lane).
   * Admission has already refused every other shape; the guards below
   * stay as backstops. No F-A2 state is involved in either leg.
   */
  private void emitIconvOpen(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.ICONV_OPEN_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(Rep.INT64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val to = argVal(op.args().get(0), m);
    Val from = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (!to.ref() || !from.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(to, cb);
    cb.checkcast(CD_ADDR);
    load(from, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_ICONVOPS, "open", MT_ICONVOPS_OPEN);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  private void emitIconvClose(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.ICONV_CLOSE_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val cd = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (cd.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(cd, cb);
    cb.invokestatic(CD_ICONVOPS, "close", MT_ICONVOPS_CLOSE);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI iconv row: the exact {@code
   * hs_iconv(int64,addr,addr,addr,addr,void#)} shape into {@code
   * IconvOps.convert} (WORD64 irreversible-conversion count, or all-ones
   * with errno, riding the long lane). Admission has already refused
   * every other shape; the guards below stay as backstops. The runtime
   * requires F-A2-registered pointer cells and refuses otherwise; no
   * registration is performed or implied at this label lowering.
   */
  private void emitIconvConvert(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.ICONV_CONVERT_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 6
        || !List.of(Rep.WORD64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val cd = argVal(op.args().get(0), m);
    Val inbuf = argVal(op.args().get(1), m);
    Val inleft = argVal(op.args().get(2), m);
    Val outbuf = argVal(op.args().get(3), m);
    Val outleft = argVal(op.args().get(4), m);
    Arg token = op.args().get(5);
    if (cd.ref()
        || !inbuf.ref()
        || !inleft.ref()
        || !outbuf.ref()
        || !outleft.ref()
        || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(cd, cb);
    load(inbuf, cb);
    cb.checkcast(CD_ADDR);
    load(inleft, cb);
    cb.checkcast(CD_ADDR);
    load(outbuf, cb);
    cb.checkcast(CD_ADDR);
    load(outleft, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_ICONVOPS, "convert", MT_ICONVOPS_CONVERT);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code __hscore_get_errno(void#)} shape
   * into {@code DeviceErrno.get}, the fiber/host errno cell read with
   * the INT32 value riding the long lane. Admission has already refused
   * every other shape; the guards below stay as backstops.
   */
  private void emitFdGetErrno(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_ERRNO_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.invokestatic(CD_DEVICE_ERRNO, "get", MT_DEVICE_ERRNO_GET);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * ADR 0015 v6 clock row: the exact {@code getMonotonicNSec(void#)}
   * shape into {@code MonotonicClock.nowNanos} (raw 64 bits on one word
   * lane; JVM-wide epoch origin). Admission has already refused every
   * other shape; the guards below stay as backstops.
   */
  private void emitClockMonotonicNsec(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.CLOCK_MONOTONIC_NSEC_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !List.of(Rep.WORD64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.invokestatic(CD_MONOTONIC_CLOCK, "nowNanos", MT_MONOTONIC_CLOCK_NOW_NANOS);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * Goal 0027 {@code performGC} rows: the exact {@code performMajorGC} /
   * {@code performBlockingMajorGC} / {@code performGC} {@code foreign ccall
   * safe static} function shapes {@code (void#) -> []} into the suspending
   * {@code Weak.performGc} leg. The state token carries no value (validated
   * zero-width, never loaded); all live caller locals are spilled onto the
   * Haskell stack by the non-tail prologue (INV-STACK-003) while dead
   * caller registers die in the cleared bank. {@code f.next =
   * ContinueResume.frame()} is installed BEFORE the RTS call (RC-2; {@code
   * Weak.performGc} re-asserts it), so the YIELD parks with a resume
   * descriptor and the scheduler services the owed pass at the YIELD
   * boundary before resuming into the caller's frame. Admission has already
   * refused every other shape; the guards below stay as backstops.
   */
  private void emitPerformGcForeign(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.PERFORM_MAJOR_GC_LABEL.equals(label)
        && !Admission.PERFORM_BLOCKING_MAJOR_GC_LABEL.equals(label)
        && !Admission.PERFORM_GC_LABEL.equals(label)) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    // The token carries no value and is never loaded: at every opt level the
    // frontend passes the global void# here, which has no runtime
    // representation (see the clock/report/belch rows). Validation only.
    if (!zeroWidthArg(op.args().get(0), m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    // The non-tail prologue spills live caller locals onto f.rs so the
    // cleared register bank below cannot strand live state (INV-STACK-003).
    pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    // f.next = ContinueResume.frame() BEFORE the RTS call (RC-2).
    cb.aload(1);
    cb.invokestatic(CD_CONTINUE_RESUME, "frame", MT_CONTINUE_FRAME);
    cb.putfield(CD_FIBER, "next", CD_INFO);
    cb.aload(1);
    cb.invokestatic(CD_WEAK, "performGc", MT_WEAK_PERFORMGC);
    cb.ireturn(); // YIELD — the scheduler services the pass, then resumes via ContinueResume
  }

  /**
   * Goal 0031 S0 managed-span rows: the exact {@code ghcjvm_s0_*_v1}
   * shapes into {@code S0ManagedSnapshotOps.realmV1} ({@code ()J}),
   * {@code captureV1} ({@code (Ljava/lang/Object;JJ)J}), {@code
   * writebackV1} ({@code (JJLjava/lang/Object;JJ)I}), and {@code
   * releaseV1} ({@code (JJ)I}). The unlifted source/destination lanes
   * ride the reference lane as plain {@code Object} (no {@code Addr}
   * cast: the callee shape-gates the managed {@code ByteArray}); word
   * lanes ride {@code long} locals. The {@code int} writeback/release
   * statuses return the established {@code i2l} convention onto the
   * 64-bit {@code Rep.INT} word slot. Admission has already refused
   * every other shape; the guards below stay as backstops.
   */
  private void emitS0ManagedSnapshot(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    boolean known = Admission.S0_REALM_LABEL.equals(label)
        || Admission.S0_CAPTURE_LABEL.equals(label)
        || Admission.S0_WRITEBACK_LABEL.equals(label)
        || Admission.S0_RELEASE_LABEL.equals(label);
    if (!known
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 128);
    CodeBuilder cb = m.cb;
    if (Admission.S0_REALM_LABEL.equals(label)) {
      if (op.args().size() != 1 || !List.of(Rep.WORD).equals(op.resultReps())) {
        throw new Failure("foreign operation " + label + " reached code generation");
      }
      if (!zeroWidthArg(op.args().get(0), m)) {
        throw new Failure(label + " state token is not void#");
      }
      cb.invokestatic(CD_S0_MANAGED_SNAPSHOT_OPS, "realmV1", MT_S0_REALM);
      Local result = m.alloc(false);
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
    } else if (Admission.S0_CAPTURE_LABEL.equals(label)) {
      if (op.args().size() != 4 || !List.of(Rep.WORD).equals(op.resultReps())) {
        throw new Failure("foreign operation " + label + " reached code generation");
      }
      Val src = argVal(op.args().get(0), m);
      Val off = argVal(op.args().get(1), m);
      Val len = argVal(op.args().get(2), m);
      if (!src.ref() || off.ref() || len.ref() || !zeroWidthArg(op.args().get(3), m)) {
        throw new Failure(label + " argument lanes");
      }
      load(src, cb);
      load(off, cb);
      load(len, cb);
      cb.invokestatic(CD_S0_MANAGED_SNAPSHOT_OPS, "captureV1", MT_S0_CAPTURE);
      Local result = m.alloc(false);
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
    } else if (Admission.S0_WRITEBACK_LABEL.equals(label)) {
      if (op.args().size() != 6 || !List.of(Rep.INT).equals(op.resultReps())) {
        throw new Failure("foreign operation " + label + " reached code generation");
      }
      Val realm = argVal(op.args().get(0), m);
      Val token = argVal(op.args().get(1), m);
      Val dst = argVal(op.args().get(2), m);
      Val off = argVal(op.args().get(3), m);
      Val len = argVal(op.args().get(4), m);
      if (realm.ref()
          || token.ref()
          || !dst.ref()
          || off.ref()
          || len.ref()
          || !zeroWidthArg(op.args().get(5), m)) {
        throw new Failure(label + " argument lanes");
      }
      load(realm, cb);
      load(token, cb);
      load(dst, cb);
      load(off, cb);
      load(len, cb);
      cb.invokestatic(CD_S0_MANAGED_SNAPSHOT_OPS, "writebackV1", MT_S0_WRITEBACK);
      Local result = m.alloc(false);
      // INT results ride long lanes (i2l convention, as in the families).
      cb.i2l();
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
    } else {
      if (op.args().size() != 3 || !List.of(Rep.INT).equals(op.resultReps())) {
        throw new Failure("foreign operation " + label + " reached code generation");
      }
      Val realm = argVal(op.args().get(0), m);
      Val token = argVal(op.args().get(1), m);
      if (realm.ref() || token.ref() || !zeroWidthArg(op.args().get(2), m)) {
        throw new Failure(label + " argument lanes");
      }
      load(realm, cb);
      load(token, cb);
      cb.invokestatic(CD_S0_MANAGED_SNAPSHOT_OPS, "releaseV1", MT_S0_RELEASE);
      Local result = m.alloc(false);
      // INT results ride long lanes (i2l convention, as in the families).
      cb.i2l();
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
    }
  }

  /**
   * HELLO-FFI fd row: the exact {@code rtsSupportsBoundThreads(void#)}
   * shape into {@code ThreadLabelOps.rtsSupportsBoundThreads}
   * (target-defined 0 on the long lane). Admission has already refused
   * every other shape; the guards below stay as backstops.
   */
  private void emitFdBoundThreads(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_BOUND_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !List.of(Rep.INT).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.invokestatic(CD_THREADLABELOPS, "rtsSupportsBoundThreads", MT_THREADLABELOPS_BOUND);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code dup(int32, void#) ->
   * int32} shape into the synchronous {@code PosixFdOps.dup}
   * leg (syscall plus fd-table alias commit; errno on -1). The
   * INT32 fd rides the long lane; the C int result returns the
   * same way (i2l convention). Admission has already refused
   * every other shape; the guards below stay as backstops.
   */
  private void emitFdDup(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_DUP_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (fd.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    cb.invokestatic(CD_POSIXFDOPS, "dup", MT_POSIXFDOPS_DUP);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code unlockFile(word64,
   * void#) -> int32} shape into the synchronous {@code
   * PosixFdTable.unlockFile} leg (absent-branch constant 1,
   * errno preserved). The WORD64 id rides the long lane; the C
   * int result returns the same way (i2l convention). Admission
   * has already refused every other shape; the guards below
   * stay as backstops.
   */
  private void emitFdUnlock(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_UNLOCK_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val id = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (id.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(id, cb);
    cb.invokestatic(CD_POSIXFDTABLE, "unlockFile", MT_POSIXFDTABLE_UNLOCK);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code close(int32, void#) ->
   * int32} shape into the synchronous {@code PosixFdOps.close}
   * leg (really closes, fd-table commit, errno on -1). The
   * INT32 fd rides the long lane; the C int result returns the
   * same way (i2l convention). Admission has already refused
   * every other shape; the guards below stay as backstops.
   */
  private void emitFdClose(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_CLOSE_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (fd.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    cb.invokestatic(CD_POSIXFDOPS, "close", MT_POSIXFDOPS_CLOSE);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * ADR 0015 v7 libc stdio row: the exact {@code putchar(int8,
   * void#) -> int32} shape into the synchronous {@code
   * LibcStdioOps.putchar} leg (signed C char promoted to C int,
   * full C int result: -1 char yields 255, EOF stays -1). The
   * lexical INT8 character rides the long lane; the C int result
   * returns the same way (i2l convention, as in the fd family).
   * Explicit-stack unsafe pattern, mirroring {@link #emitFdClose}:
   * the character loads from its explicit slot and the result
   * delivers to a fresh explicit slot. Admission has already
   * refused every other shape; the guards below stay as backstops.
   */
  private void emitStdioPutchar(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.STDIO_PUTCHAR_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val ch = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (ch.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(ch, cb);
    cb.invokestatic(CD_LIBCSTDIO, "putchar", MT_LIBCSTDIO_PUTCHAR);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code isatty(int32, void#) ->
   * int32} shape into the synchronous {@code DeviceTty.isatty}
   * leg (1/0 on the long lane, documented errno). The leg
   * already returns a long lane, so no i2l step applies.
   * Admission has already refused every other shape; the guards
   * below stay as backstops.
   */
  private void emitFdIsatty(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_ISATTY_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (fd.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    cb.invokestatic(CD_DEVICETTY, "isatty", MT_DEVICETTY_ISATTY);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code (int32, int64, int32,
   * void#) -> int64} shape into the synchronous {@code
   * PosixFdOps.lseek} leg (errno on -1). All lanes are long
   * lanes; the leg returns the long lane directly. Admission has
   * already refused every other shape; the guards below stay as
   * backstops.
   */
  private void emitFdLseek(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_LSEEK_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val offset = argVal(op.args().get(1), m);
    Val whence = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (fd.ref() || offset.ref() || whence.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(offset, cb);
    load(whence, cb);
    cb.invokestatic(CD_POSIXFDOPS, "lseek", MT_POSIXFDOPS_LSEEK);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd rows: the exact nullary {@code (void#) ->
   * int32} SEEK shapes into the synchronous {@code PosixFdOps}
   * const legs (pure, errno untouched, no park). The C int
   * result rides the long lane (i2l convention). Admission has
   * already refused every other shape; the guards below stay as
   * backstops.
   */
  private void emitFdSeekConst(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.SEEK_SET_LABEL.equals(label)) {
      method = "seekSet";
    } else if (Admission.SEEK_CUR_LABEL.equals(label)) {
      method = "seekCur";
    } else if (Admission.SEEK_END_LABEL.equals(label)) {
      method = "seekEnd";
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.invokestatic(CD_POSIXFDOPS, method, MT_POSIXFDOPS_SEEKCONST);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code __hscore_ftruncate(int32,
   * int64, void#) -> int32} shape into the synchronous {@code
   * PosixFdOps.ftruncate} leg (errno unless 0). All lanes are
   * long lanes; the C int result returns via the i2l convention.
   * Admission has already refused every other shape; the guards
   * below stay as backstops.
   */
  private void emitFdFtruncate(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_FTRUNCATE_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val size = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (fd.ref() || size.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(size, cb);
    cb.invokestatic(CD_POSIXFDOPS, "ftruncate", MT_POSIXFDOPS_FTRUNCATE);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code dup2(int32, int32,
   * void#) -> int32} shape into the synchronous {@code
   * PosixFdOps.dup2} leg (mirror commit, errno on -1). All lanes
   * are long lanes; the C int result returns via the i2l
   * convention. Admission has already refused every other shape;
   * the guards below stay as backstops.
   */
  private void emitFdDup2(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_DUP2_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val oldfd = argVal(op.args().get(0), m);
    Val newfd = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (oldfd.ref() || newfd.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(oldfd, cb);
    load(newfd, cb);
    cb.invokestatic(CD_POSIXFDOPS, "dup2", MT_POSIXFDOPS_DUP2);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI signal row: the exact {@code stg_sig_install(int32,
   * int32, addr, void#) -> int32} shape with a null-addr mask literal
   * into the synchronous {@code SignalInstallOps.installNullMask}
   * facade (NULL-mask path; prior SPI or -3 maps directly, no
   * errno-cell consult). The INT32 lanes ride through as longs with NO
   * narrowing in generated code (AR-7 clean: the facade validates the
   * signed C-int ranges before narrowing); the null-addr literal
   * materializes as the actual PURE/token0 {@code Addr.nullAddr()}
   * object, never Java null. The facade returns the sign-extended C
   * int as a long. Admission has already refused every other shape;
   * the guards below stay as backstops.
   */
  private void emitSigInstall(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.SIG_INSTALL_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!(op.args().get(2) instanceof LitArg la) || !"null-addr".equals(la.lit().kind())) {
      throw new Failure(label + " mask is not the null-addr literal");
    }
    Val sig = argVal(op.args().get(0), m);
    Val spi = argVal(op.args().get(1), m);
    Arg token = op.args().get(3);
    if (sig.ref() || spi.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(sig, cb);
    load(spi, cb);
    cb.invokestatic(CD_ADDR, "nullAddr", MT_ADDR_NULLADDR);
    cb.invokestatic(
        CD_SIGNALINSTALLOPS, "installNullMask", MT_SIGNALINSTALLOPS_INSTALL_NULL_MASK);
    Local result = m.alloc(false);
    // The facade returns the C int already sign-extended to long.
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI overflow row: the exact {@code reportStackOverflow(threadid,
   * void#) -> []} shape into the synchronous {@code
   * StackOverflowReportOps.reportOverflow} leg (stderr size line, no
   * exit: the Haskell caller exits 2). The ThreadId# rides a reference
   * lane (shape-gated to a {@code ThreadId} carrier at runtime by the
   * leg); the running fiber (local slot 1, myThreadId# precedent)
   * supplies the guest stack size. Admission has already refused every
   * other shape; the guards below stay as backstops.
   */
  private void emitReportStackOverflow(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.REPORT_STACK_OVERFLOW_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val tid = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (!tid.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    load(tid, cb);
    cb.invokestatic(
        CD_STACKOVERFLOWREPORTOPS, "reportOverflow", MT_STACKOVERFLOWREPORTOPS_REPORT);
    deliver(List.of(), k, m);
  }

  /**
   * HELLO-FFI belch row: the exact {@code errorBelch2(fmt, msg, void#)
   * -> []} shape into the synchronous {@code ErrorBelchOps.errorBelch2}
   * leg (stderr message line, no exit). Both string args ride reference
   * lanes (CString carriers, domain-gated at runtime by the leg); the
   * running fiber (local slot 1) supplies the scheduler program-name
   * metadata. Admission has already refused every other shape; the
   * guards below stay as backstops.
   */
  private void emitErrorBelch(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.ERROR_BELCH_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fmt = argVal(op.args().get(0), m);
    Val msg = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (!fmt.ref() || !msg.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    load(fmt, cb);
    load(msg, cb);
    cb.invokestatic(CD_ERRORBELCHOPS, "errorBelch2", MT_ERRORBELCHOPS_BELCH2);
    deliver(List.of(), k, m);
  }

  /**
   * HELLO-FFI argv rows: the exact {@code getProgArgv(argcOut, argvOut,
   * void#) -> []} shape (and the identical {@code getFullProgArgv}
   * shape) into the synchronous {@code ProgramArgv.fillArgv} leg. Both
   * out-pointers ride reference lanes (Addr carriers, domain-gated at
   * runtime by the leg, NULL outputs permitted); the holder comes from
   * the running fiber's scheduler ({@code f.scheduler.programArgv},
   * null when uncaptured — the leg FAULTs). The int status dispatches
   * FAULT immediately (family-handler precedent); RETURN delivers the
   * empty result. Admission has already refused every other shape; the
   * guards below stay as backstops.
   */
  private void emitProgArgv(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if ((!Admission.GET_PROG_ARGV_LABEL.equals(label)
            && !Admission.GET_FULL_PROG_ARGV_LABEL.equals(label))
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val argcOut = argVal(op.args().get(0), m);
    Val argvOut = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (!argcOut.ref() || !argvOut.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    load(argcOut, cb);
    load(argvOut, cb);
    cb.aload(1);
    cb.getfield(CD_FIBER, "scheduler", CD_SCHEDULER);
    cb.getfield(CD_SCHEDULER, "programArgv", CD_PROGRAMARGV);
    cb.invokestatic(CD_PROGRAMARGV, "fillArgv", MT_PROGRAMARGV_FILL);
    Label notFault = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(notFault);
    cb.ireturn();
    cb.labelBinding(notFault);
    cb.pop();
    deliver(List.of(), k, m);
  }

  /**
   * PrimFloat rows: the four exact pure helpers into the synchronous
   * {@code PrimFloatEncodeOps} legs. Words ride {@code long}; the
   * {@code double}/{@code float} results convert to bit-words ({@code
   * Double.doubleToLongBits}/{@code Float.floatToIntBits} widened),
   * never value-converted. A {@code Float#} in a 64-bit word lane is
   * raw IEEE-754 binary32 bits zero-extended (matching
   * EmitterSupport.storeFloat); the bare i2l would sign-extend
   * instead, corrupting negative-float lanes, so the float legs mask
   * with {@code 0xFFFF_FFFFL} after widening. Admission has already
   * refused every other shape; the guards below stay as backstops.
   */
  private void emitPrimFloat(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    boolean wantDouble;
    if (Admission.FLOAT_WORD_DOUBLE_LABEL.equals(label)) {
      method = "wordEncodeDouble";
      wantDouble = true;
    } else if (Admission.FLOAT_INT_DOUBLE_LABEL.equals(label)) {
      method = "intEncodeDouble";
      wantDouble = true;
    } else if (Admission.FLOAT_WORD_FLOAT_LABEL.equals(label)) {
      method = "wordEncodeFloat";
      wantDouble = false;
    } else if (Admission.FLOAT_INT_FLOAT_LABEL.equals(label)) {
      method = "intEncodeFloat";
      wantDouble = false;
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(wantDouble ? Rep.DOUBLE : Rep.FLOAT).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val mantissa = argVal(op.args().get(0), m);
    Val exponent = argVal(op.args().get(1), m);
    if (mantissa.ref() || exponent.ref() || !zeroWidthArg(op.args().get(2), m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(mantissa, cb);
    load(exponent, cb);
    if (wantDouble) {
      cb.invokestatic(CD_PRIMFLOATENCODEOPS, method, MT_PRIMFLOAT_TO_DOUBLE);
      cb.invokestatic(
          java.lang.constant.ConstantDescs.CD_Double,
          "doubleToLongBits",
          MethodTypeDesc.of(CD_long, java.lang.constant.ConstantDescs.CD_double));
    } else {
      cb.invokestatic(CD_PRIMFLOATENCODEOPS, method, MT_PRIMFLOAT_TO_FLOAT);
      cb.invokestatic(
          java.lang.constant.ConstantDescs.CD_Float,
          "floatToIntBits",
          MethodTypeDesc.of(CD_int, java.lang.constant.ConstantDescs.CD_float));
      cb.i2l();
      // A Float# in a 64-bit word lane is raw IEEE-754 binary32 bits
      // zero-extended (matching EmitterSupport.storeFloat); the bare i2l
      // would sign-extend instead, corrupting castFloatToWord32# lanes.
      cb.ldc(0xFFFF_FFFFL);
      cb.land();
    }
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * Boot-closure rint rows: the exact {@code rintDouble(double, void#)
   * -> double} and {@code rintFloat(float, void#) -> float} shapes into
   * the synchronous {@code PrimFloatEncodeOps} legs. Value lanes ride
   * raw bits as longs (the float leg reads only the low 32 bits); the
   * rounded results convert back to bit-words ({@code
   * Double.doubleToRawLongBits}, {@code Float.floatToRawIntBits}
   * widened), never value-converted. Admission has already refused every
   * other shape; the guards below stay as backstops.
   */
  private void emitRintForeign(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    boolean wantDouble;
    if (Admission.RINT_DOUBLE_LABEL.equals(label)) {
      wantDouble = true;
    } else if (Admission.RINT_FLOAT_LABEL.equals(label)) {
      wantDouble = false;
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(wantDouble ? Rep.DOUBLE : Rep.FLOAT).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val val = argVal(op.args().get(0), m);
    if (val.ref() || !zeroWidthArg(op.args().get(1), m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(val, cb);
    Local result = m.alloc(false);
    if (wantDouble) {
      cb.invokestatic(
          java.lang.constant.ConstantDescs.CD_Double,
          "longBitsToDouble",
          MethodTypeDesc.of(
              java.lang.constant.ConstantDescs.CD_double, CD_long));
      cb.invokestatic(CD_PRIMFLOATENCODEOPS, "rintDouble", MT_PRIMFLOAT_RINT_DOUBLE);
      cb.invokestatic(
          java.lang.constant.ConstantDescs.CD_Double,
          "doubleToRawLongBits",
          MethodTypeDesc.of(
              CD_long, java.lang.constant.ConstantDescs.CD_double));
    } else {
      cb.l2i();
      cb.invokestatic(
          java.lang.constant.ConstantDescs.CD_Float,
          "intBitsToFloat",
          MethodTypeDesc.of(
              java.lang.constant.ConstantDescs.CD_float, CD_int));
      cb.invokestatic(CD_PRIMFLOATENCODEOPS, "rintFloat", MT_PRIMFLOAT_RINT_FLOAT);
      cb.invokestatic(
          java.lang.constant.ConstantDescs.CD_Float,
          "floatToRawIntBits",
          MethodTypeDesc.of(
              CD_int, java.lang.constant.ConstantDescs.CD_float));
      // A Float# in a 64-bit word lane is raw IEEE-754 binary32 bits
      // zero-extended (matching EmitterSupport.storeFloat); the bare i2l
      // would sign-extend instead, corrupting castFloatToWord32# lanes.
      cb.i2l();
      cb.ldc(0xFFFF_FFFFL);
      cb.land();
    }
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI heap row: the exact {@code reportHeapOverflow(void#) -> []}
   * shape into the synchronous {@code HeapOverflowReportOps.reportOverflow}
   * leg (stderr report, no exit: the Haskell caller exits 251). The
   * running fiber (local slot 1) supplies the scheduler program-name
   * metadata. Admission has already refused every other shape; the
   * guards below stay as backstops.
   */
  private void emitReportHeapOverflow(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.REPORT_HEAP_OVERFLOW_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.invokestatic(
        CD_HEAPOVERFLOWREPORTOPS, "reportOverflow", MT_HEAPOVERFLOWREPORTOPS_REPORT);
    deliver(List.of(), k, m);
  }

  /**
   * HELLO-FFI shutdown rows: the exact {@code shutdownHaskellAndExit} /
   * {@code shutdownHaskellAndSignal} {@code (int32, int32, void#) -> []}
   * shapes into {@code RuntimeExitOps.shutdownAndExit} /
   * {@code shutdownAndSignal}. The INT32 lanes ride through as longs
   * (the leg does the CInt conversion; {@code fast} is any-nonzero);
   * the running fiber (local slot 1) owns the request publication. The
   * leg's int result ({@code EXIT_REQUEST}) returns directly from the
   * block: no continuation is emitted (the successor is unreachable by
   * construction, never returned to). Admission has already refused
   * every other shape; the guards below stay as backstops.
   */
  private void emitShutdown(OpE op, Cont k, Method m, boolean exit) throws Failure {
    String want = exit ? Admission.SHUTDOWN_EXIT_LABEL : Admission.SHUTDOWN_SIGNAL_LABEL;
    String label = op.op().name();
    if (!want.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val a0 = argVal(op.args().get(0), m);
    Val a1 = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (a0.ref() || a1.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    load(a0, cb);
    load(a1, cb);
    cb.invokestatic(
        CD_RUNTIMEEXITOPS,
        exit ? "shutdownAndExit" : "shutdownAndSignal",
        exit ? MT_RUNTIMEEXITOPS_EXIT : MT_RUNTIMEEXITOPS_SIGNAL);
    cb.ireturn();
  }

  /**
   * HELLO-FFI termios rows: the exact {@code __hscore_lflag} ({@code
   * (addr, void#)} to a word64), {@code __hscore_poke_lflag} ({@code
   * (addr, word64, void#)} to void), and {@code __hscore_ptr_c_cc}
   * ({@code (addr, void#)} to an addr) shapes into the synchronous
   * {@code PosixTermOps} legs (memory only, errno untouched).
   */
  private void emitTermiosField(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    List<Rep> wantResults;
    boolean poke;
    if (Admission.TERMIOS_LFLAG_LABEL.equals(label)) {
      method = "lflag";
      wantResults = List.of(Rep.WORD64);
      poke = false;
    } else if (Admission.TERMIOS_POKE_LFLAG_LABEL.equals(label)) {
      method = "pokeLflag";
      wantResults = List.of();
      poke = true;
    } else if (Admission.TERMIOS_PTR_C_CC_LABEL.equals(label)) {
      method = "ccAddr";
      wantResults = List.of(Rep.ADDR);
      poke = false;
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != (poke ? 3 : 2)
        || !wantResults.equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val termios = argVal(op.args().get(0), m);
    Val value = poke ? argVal(op.args().get(1), m) : null;
    Arg token = op.args().get(poke ? 2 : 1);
    if (!termios.ref() || (poke && value.ref()) || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(termios, cb);
    cb.checkcast(CD_ADDR);
    if (poke) {
      load(value, cb);
      cb.invokestatic(CD_POSIXTERMOPS, method, MT_POSIXTERMOPS_POKE);
      deliver(List.of(), k, m);
      return;
    }
    if ("lflag".equals(method)) {
      cb.invokestatic(CD_POSIXTERMOPS, method, MT_POSIXTERMOPS_LFLAG);
      Local result = m.alloc(false);
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
      return;
    }
    cb.invokestatic(CD_POSIXTERMOPS, method, MT_POSIXTERMOPS_CCADDR);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * HELLO-FFI tcgetattr row: the exact {@code (int32, addr,
   * void#) -> int32} shape into the synchronous {@code
   * PosixTermOps.tcgetattr} leg (full pinned termios fill,
   * errno discipline as {@code fstat}, no park). The INT32 fd
   * rides the long lane (i2l convention, as in the unsafe
   * read/write rows); the C int result returns to the long
   * lane the same way. Admission has already refused every
   * other shape; the guards below stay as backstops.
   */
  private void emitTcgetattr(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.TCGETATTR_WRAPPER_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val tios = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (fd.ref() || !tios.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(tios, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_POSIXTERMOPS, "tcgetattr", MT_POSIXTERMOPS_TCGETATTR);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI sigemptyset row: the exact {@code (addr, void#)
   * -> int32} shape into the synchronous {@code
   * PosixTermOps.sigemptyset} leg (full pinned set clear,
   * errno discipline as {@code fstat}, no park). The C int
   * result rides the long lane (i2l convention). Admission has
   * already refused every other shape; the guards below stay
   * as backstops.
   */
  private void emitSigemptyset(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.SIGEMPTYSET_WRAPPER_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val set = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (!set.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(set, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_POSIXTERMOPS, "sigemptyset", MT_POSIXTERMOPS_SIGEMPTYSET);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI sigaddset row: the exact {@code (addr, int32,
   * void#) -> int32} shape into the synchronous {@code
   * PosixTermOps.sigaddset} leg (libc bit set, errno discipline
   * as {@code fstat}, no park). The INT32 signo rides the long
   * lane (i2l convention); the C int result returns the same
   * way. Admission has already refused every other shape; the
   * guards below stay as backstops.
   */
  private void emitSigaddset(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.SIGADDSET_WRAPPER_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val set = argVal(op.args().get(0), m);
    Val signo = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (!set.ref() || signo.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(set, cb);
    cb.checkcast(CD_ADDR);
    load(signo, cb);
    cb.invokestatic(CD_POSIXTERMOPS, "sigaddset", MT_POSIXTERMOPS_SIGADDSET);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI sigprocmask row: the exact {@code (int32, addr,
   * addr, void#) -> int32} shape into the synchronous {@code
   * PosixTermOps.sigprocmask} leg (one libc call, errno
   * discipline as {@code fstat}, no park). The INT32 how rides
   * the long lane (i2l convention); the C int result returns
   * the same way. Admission has already refused every other
   * shape; the guards below stay as backstops.
   */
  private void emitSigprocmask(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.SIGPROCMASK_WRAPPER_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val how = argVal(op.args().get(0), m);
    Val set = argVal(op.args().get(1), m);
    Val oldset = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (how.ref() || !set.ref() || !oldset.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(how, cb);
    load(set, cb);
    cb.checkcast(CD_ADDR);
    load(oldset, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_POSIXTERMOPS, "sigprocmask", MT_POSIXTERMOPS_SIGPROCMASK);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI tcsetattr row: the exact {@code (int32, int32,
   * addr, void#) -> int32} shape into the synchronous {@code
   * PosixTermOps.tcsetattr} leg (one libc call, errno
   * discipline as {@code fstat}, no park). Both INT32 lanes
   * ride long (i2l convention); the C int result returns the
   * same way. Admission has already refused every other shape;
   * the guards below stay as backstops.
   */
  private void emitTcsetattr(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.TCSETATTR_WRAPPER_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val action = argVal(op.args().get(1), m);
    Val tios = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (fd.ref() || action.ref() || !tios.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(action, cb);
    load(tios, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_POSIXTERMOPS, "tcsetattr", MT_POSIXTERMOPS_TCSETATTR);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI saved-termios rows: the exact {@code (int32,
   * void#) -> addr} get and {@code (int32, addr, void#) -> []}
   * set shapes into the synchronous {@code SavedTermiosStore}
   * legs (program-lifetime slots, no park, no errno). The set
   * delivers no values (void result, as in the poke row).
   * Admission has already refused every other shape; the guards
   * below stay as backstops.
   */
  private void emitSavedTermios(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    boolean get = Admission.SAVED_TERMIOS_GET_LABEL.equals(label);
    boolean set = Admission.SAVED_TERMIOS_SET_LABEL.equals(label);
    if ((!get && !set)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != (get ? 2 : 3)
        || !(get ? List.of(Rep.ADDR) : List.of()).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val termios = set ? argVal(op.args().get(1), m) : null;
    Arg token = op.args().get(get ? 1 : 2);
    if (fd.ref() || (set && !termios.ref()) || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    if (set) {
      load(termios, cb);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_SAVEDTERMIOSSTORE, "setSavedTermios", MT_SAVEDTERMIOSSTORE_SET);
      deliver(List.of(), k, m);
      return;
    }
    cb.invokestatic(CD_SAVEDTERMIOSSTORE, "getSavedTermios", MT_SAVEDTERMIOSSTORE_GET);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * HELLO-FFI malloc rows: the exact {@code (word64, void#)
   * -> addr} malloc and {@code (addr, void#) -> []} free shapes
   * into the synchronous {@code MallocOps} legs (owner-rooted
   * segments, no park, no errno). Free delivers no values (void
   * result, as in the poke row). Admission has already refused
   * every other shape; the guards below stay as backstops.
   */
  private void emitMallocFree(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    boolean alloc = Admission.MALLOC_LABEL.equals(label);
    boolean release = Admission.FREE_LABEL.equals(label);
    if ((!alloc && !release)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !(alloc ? List.of(Rep.ADDR) : List.of()).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val ptr = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if ((alloc && ptr.ref()) || (release && !ptr.ref()) || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(ptr, cb);
    if (release) {
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_MALLOCOPS, "free", MT_MALLOCOPS_FREE);
      deliver(List.of(), k, m);
      return;
    }
    cb.invokestatic(CD_MALLOCOPS, "malloc", MT_MALLOCOPS_MALLOC);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * UTF8-HANDLES memmove row: the exact {@code (addr dst, addr src,
   * word64 len, void#) -> addr} shape into the synchronous {@code
   * MemMoveOps.move} leg (leased native spans, oversized-unsigned
   * refusal, overlap copy, no park, no errno). The JSTG lanes ride C
   * order (destination first, confirmed by tracing {@code removeAt}:
   * {@code sat10 = base + i*size} is the destination, {@code sat8 =
   * base + (i+1)*size} the source). {@code move} returns the ORIGINAL
   * destination reference — calling the void copy without carrying
   * dst is insufficient — and that reference is what the continuation
   * receives. Admission has already refused every other shape; the
   * guards below stay as backstops.
   */
  private void emitMemmoveCopy(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.MEMMOVE_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.ADDR).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val dst = argVal(op.args().get(0), m);
    Val src = argVal(op.args().get(1), m);
    Val len = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (!dst.ref() || !src.ref() || len.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(dst, cb);
    cb.checkcast(CD_ADDR);
    load(src, cb);
    cb.checkcast(CD_ADDR);
    load(len, cb);
    cb.invokestatic(CD_MEMMOVEOPS, "move", MT_MEMMOVEOPS_MOVE);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * CSTRING strlen row: the exact {@code (addr p, void#) -> int} shape
   * into the synchronous {@code CStringOps.strlen} leg. The pointer
   * lane rides a reference (checked to {@code Addr}); the long result
   * rides the INT lane directly (words ride long). Admission has
   * already refused every other shape; the guards below stay as
   * backstops.
   */
  private void emitStrlenCString(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.STRLEN_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val p = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (!p.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(p, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_CSTRINGOPS, "strlen", MT_CSTRINGOPS_STRLEN);
    Local out = m.alloc(false);
    cb.lstore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * FLOAT/DOUBLE-CLASSIFICATION float rows: the exact {@code (float,
   * void#) -> int} shapes into the synchronous raw-bit {@code
   * FloatClassifyOps} legs. The float value lane already rides raw
   * bits as a long (every value lane is a long; the leg reads only
   * the low 32 bits) and the leg's long 0/1 result rides the INT lane
   * directly (words ride long). Admission has already refused every
   * other shape; the guards below stay as backstops.
   */
  private void emitFloatClassify(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.FLOAT_NAN_LABEL.equals(label)
        || Admission.FLOAT_INFINITE_LABEL.equals(label)
        || Admission.FLOAT_DENORMAL_LABEL.equals(label)
        || Admission.FLOAT_NEGZERO_LABEL.equals(label)
        || Admission.FLOAT_FINITE_LABEL.equals(label)) {
      method = label;
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val x = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (x.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(x, cb);
    cb.invokestatic(CD_FLOATCLASSIFYOPS, method, MT_CLASSIFY_RAWBITS);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * FLOAT/DOUBLE-CLASSIFICATION double rows: the exact {@code (double,
   * void#) -> int} shapes into the synchronous raw-bit {@code
   * DoubleClassifyOps} legs. The double value lane already rides raw
   * bits as a long (every value lane is a long) and the leg's long 0/1
   * result rides the INT lane directly (words ride long). Admission
   * has already refused every other shape; the guards below stay as
   * backstops.
   */
  private void emitDoubleClassify(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.DOUBLE_NAN_LABEL.equals(label)
        || Admission.DOUBLE_INFINITE_LABEL.equals(label)
        || Admission.DOUBLE_DENORMAL_LABEL.equals(label)
        || Admission.DOUBLE_NEGZERO_LABEL.equals(label)
        || Admission.DOUBLE_FINITE_LABEL.equals(label)) {
      method = label;
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val x = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (x.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(x, cb);
    cb.invokestatic(CD_DOUBLECLASSIFYOPS, method, MT_CLASSIFY_RAWBITS);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fstat row: the exact {@code (int32, addr, void#)
   * -> int32} shape into the synchronous {@code
   * PosixTermOps.fstat} leg (platform-exact symbol, errno on
   * {@code -1}, no park). The INT32 fd rides the long lane
   * (i2l convention); the C int result returns the same way.
   * Admission has already refused every other shape; the guards
   * below stay as backstops.
   */
  private void emitHscoreFstat(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FSTAT_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 3
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val stat = argVal(op.args().get(1), m);
    Arg token = op.args().get(2);
    if (fd.ref() || !stat.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(stat, cb);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_POSIXTERMOPS, "fstat", MT_POSIXTERMOPS_FSTAT);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI stat-field rows: the exact {@code (addr, void#)}
   * shapes into the synchronous {@code PosixStatFieldsOps}
   * legs (memory only, errno untouched, no park). Both legs
   * return long lanes directly (st_dev sign-extended int32,
   * st_ino raw word64), so no i2l step applies. An {@code
   * UNLIFTED} struct actual narrows with a {@code checkcast}
   * backstop (the pinned value is an {@code Addr#}). Admission
   * has already refused every other shape; the guards below
   * stay as backstops.
   */
  private void emitStatField(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    boolean dev = Admission.ST_DEV_LABEL.equals(label);
    boolean ino = Admission.ST_INO_LABEL.equals(label);
    boolean mode = Admission.ST_MODE_LABEL.equals(label);
    boolean size = Admission.ST_SIZE_LABEL.equals(label);
    List<Rep> wantResults =
        dev
            ? List.of(Rep.INT32)
            : ino ? List.of(Rep.WORD64) : mode ? List.of(Rep.WORD16) : List.of(Rep.INT64);
    if ((!dev && !ino && !mode && !size)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !wantResults.equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val stat = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (!stat.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(stat, cb);
    cb.checkcast(CD_ADDR);
    if (mode) {
      cb.invokestatic(CD_POSIXTERMOPS, "statMode", MT_POSIXTERMOPS_STATMODE);
      Local result = m.alloc(false);
      // WORD16 results ride long lanes (i2l convention); the leg
      // value is in-range and non-negative, so no mask applies.
      cb.i2l();
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
      return;
    }
    if (size) {
      cb.invokestatic(CD_POSIXTERMOPS, "statSize", MT_POSIXSTATFIELDSOPS_FIELD);
      Local result = m.alloc(false);
      cb.lstore(result.slot());
      deliver(List.of(new Val(result, null)), k, m);
      return;
    }
    cb.invokestatic(CD_POSIXSTATFIELDSOPS, dev ? "statDevice" : "statInode",
        MT_POSIXSTATFIELDSOPS_FIELD);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI mode-test rows: the exact {@code (word16, void#)
   * -> int32} shapes into the synchronous {@code
   * PosixStatFieldsOps} bit-test legs (pure, errno untouched,
   * no park). The WORD16 mode rides the long lane; the C int
   * 1/0 result returns to the long lane (i2l convention).
   * Admission has already refused every other shape; the guards
   * below stay as backstops.
   */
  private void emitModeTest(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.S_ISDIR_LABEL.equals(label)) {
      method = "sIsDir";
    } else if (Admission.S_ISREG_LABEL.equals(label)) {
      method = "sIsReg";
    } else if (Admission.S_ISCHR_LABEL.equals(label)) {
      method = "sIsChr";
    } else if (Admission.S_ISBLK_LABEL.equals(label)) {
      method = "sIsBlk";
    } else if (Admission.S_ISFIFO_LABEL.equals(label)) {
      method = "sIsFifo";
    } else if (Admission.S_ISSOCK_LABEL.equals(label)) {
      method = "sIsSock";
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val mode = argVal(op.args().get(0), m);
    Arg token = op.args().get(1);
    if (mode.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(mode, cb);
    cb.invokestatic(CD_POSIXSTATFIELDSOPS, method, MT_POSIXSTATFIELDSOPS_MODETEST);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI termios rows: the exact nullary {@code (void#)} to
   * int32 constant shapes into the synchronous {@code
   * PosixTermOps} legs (pure constants, errno untouched). The
   * INT32 result rides the long lane (i2l convention).
   */
  private void emitTermiosConst(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.TERMIOS_ICANON_LABEL.equals(label)) {
      method = "icanon";
    } else if (Admission.TERMIOS_ECHO_LABEL.equals(label)) {
      method = "echo";
    } else if (Admission.TERMIOS_VMIN_LABEL.equals(label)) {
      method = "vmin";
    } else if (Admission.TERMIOS_VTIME_LABEL.equals(label)) {
      method = "vtime";
    } else if (Admission.TERMIOS_TCSANOW_LABEL.equals(label)) {
      method = "tcsanow";
    } else if (Admission.TERMIOS_SIGTTOU_LABEL.equals(label)) {
      method = "sigttou";
    } else if (Admission.TERMIOS_SIG_BLOCK_LABEL.equals(label)) {
      method = "sigBlock";
    } else if (Admission.TERMIOS_SIG_SETMASK_LABEL.equals(label)) {
      method = "sigSetmask";
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.invokestatic(CD_POSIXTERMOPS, method, MT_POSIXTERMOPS_CONST);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI termios rows: the exact nullary {@code (void#)} to
   * int size shapes into the synchronous {@code PosixTermOps}
   * legs (pure constants, errno untouched).
   */
  private void emitTermiosSize(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.TERMIOS_SIZEOF_TERMIOS_LABEL.equals(label)) {
      method = "sizeofTermios";
    } else if (Admission.TERMIOS_SIZEOF_STAT_LABEL.equals(label)) {
      method = "sizeofStat";
    } else if (Admission.TERMIOS_SIZEOF_SIGSET_LABEL.equals(label)) {
      method = "sizeofSigset";
    } else if (Admission.TERMIOS_BUFSIZ_LABEL.equals(label)) {
      method = "bufsiz";
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 1
        || !List.of(Rep.INT).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(0);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    cb.invokestatic(CD_POSIXTERMOPS, method, MT_POSIXTERMOPS_SIZEOF);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI store rows: the exact event/timer/signal {@code (addr,
   * void#)} shapes into the {@code EventManagerStore} legs
   * (synchronous first-winner get-or-set; the carrier lane is
   * Object, validated inside the legs).
   */
  private void emitEventManagerStore(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.EVENT_MANAGER_STORE_LABEL.equals(label)) {
      method = "getOrSetSystemEventThread";
    } else if (Admission.TIMER_MANAGER_STORE_LABEL.equals(label)) {
      method = "getOrSetSystemTimerThread";
    } else if (Admission.SIGNAL_HANDLER_STORE_LABEL.equals(label)) {
      method = "getOrSetGHCConcSignalSignalHandlerStore";
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.ADDR).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(1);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    Val v = argVal(op.args().get(0), m);
    if (!v.ref()) {
      throw new Failure(label + " carrier lane");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(v, cb);
    cb.checkcast(CD_Object);
    cb.invokestatic(CD_EVENTMANAGERSTORE, method, MT_EVENTMANAGERSTORE_GETORSET);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * IO-manager-thread store rows: the exact event/timer {@code (addr,
   * void#)} shapes into the {@code IOManagerThreadStore} legs
   * (synchronous first-winner get-or-set; the carrier lane is
   * Object, validated inside the legs).
   */
  private void emitIOManagerThreadStore(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    if (Admission.EVENT_IO_MANAGER_THREAD_STORE_LABEL.equals(label)) {
      method = "getOrSetSystemEventThreadIOManagerThreadStore";
    } else if (Admission.TIMER_IO_MANAGER_THREAD_STORE_LABEL.equals(label)) {
      method = "getOrSetSystemTimerThreadIOManagerThreadStore";
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of(Rep.ADDR).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(1);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    Val v = argVal(op.args().get(0), m);
    if (!v.ref()) {
      throw new Failure(label + " carrier lane");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(v, cb);
    cb.checkcast(CD_Object);
    cb.invokestatic(CD_IOMANAGERTHREADSTORE, method, MT_IOMANAGERTHREADSTORE_GETORSET);
    Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(List.of(new Val(out, null)), k, m);
  }

  /**
   * HELLO-FFI stable row: the exact {@code hs_free_stable_ptr(addr,
   * void#)} shape into {@code StablePtrOps.free} (synchronous table
   * release; the carrier lane is Object, validated inside the leg).
   */
  private void emitHsFreeStablePtr(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.HS_FREE_STABLE_PTR_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 2
        || !List.of().equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(1);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    Val v = argVal(op.args().get(0), m);
    if (!v.ref()) {
      throw new Failure(label + " carrier lane");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(v, cb);
    cb.checkcast(CD_Object);
    cb.invokestatic(CD_STABLEPTROPS, "free", MT_STABLEPTROPS_FREE);
    deliver(List.of(), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact wrapper23 {@code read(int32, addr,
   * word64, void#)} shape into {@code PosixFdOps.read} (ssize_t on
   * the long lane, errno captured on negative). The INT32 fd rides
   * a long lane widened (no narrowing: the callee takes long); the
   * buffer is a checked ADDR lane; the count flows through the long
   * lane. Admission has already refused every other shape
   * (including the safe wrapper22); the guards below stay as
   * backstops. Synchronous unsafe call: may block and retains
   * the capability, exactly like the native {@code read(2)}.
   */
  private void emitFdReadUnsafe(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_READ_UNSAFE_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val buf = argVal(op.args().get(1), m);
    Val count = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (fd.ref() || !buf.ref() || count.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(buf, cb);
    cb.checkcast(CD_ADDR);
    load(count, cb);
    cb.invokestatic(CD_POSIXFDOPS, "read", MT_POSIXFDOPS_READ);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact unsafe wrapper21 {@code
   * write(int32, addr, word64, void#)} shape into the synchronous
   * {@code PosixFdOps.write} leg (bytes written on the long lane,
   * -1 with errno set). Admission has already refused every other
   * shape; the guards below stay as backstops. Synchronous unsafe
   * call.
   */
  private void emitFdWriteUnsafe(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_WRITE_UNSAFE_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val buf = argVal(op.args().get(1), m);
    Val count = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (fd.ref() || !buf.ref() || count.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(buf, cb);
    cb.checkcast(CD_ADDR);
    load(count, cb);
    cb.invokestatic(CD_POSIXFDOPS, "write", MT_POSIXFDOPS_WRITE);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact safe wrapper22 {@code read(int32,
   * addr, word64, void#)} shape into the suspending {@code
   * SafeIoOps.readSafe} leg (ssize_t on the long lane; -1 with
   * errno set). The INT32 fd rides a long lane widened (no
   * narrowing: the callee takes long); the buffer is a checked
   * ADDR lane; the count flows through the long lane. Admission
   * has already refused every other shape (including the unsafe
   * wrapper23); the guards below stay as backstops. Suspending
   * safe call: parks with capability release following the
   * fdReadySafe tri-state protocol (BLOCK resumes via
   * ContinueResume with the owner-applied w[0]; FAULT propagates;
   * CONTINUE re-reads the synchronous w[0]). NEVER a synchronous
   * unsafe call.
   */
  private void emitFdReadSafe(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_READ_SAFE_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val buf = argVal(op.args().get(1), m);
    Val count = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (fd.ref() || !buf.ref() || count.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 128);
    boolean nonTail = !(k instanceof Tail);
    pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    // Normalize the result extent: live values are preserved above.
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
    // f.next = ContinueResume.frame() BEFORE the RTS call (RC-2).
    cb.aload(1);
    cb.invokestatic(CD_CONTINUE_RESUME, "frame", MT_CONTINUE_FRAME);
    cb.putfield(CD_FIBER, "next", CD_INFO);
    cb.aload(1);
    load(fd, cb);
    load(buf, cb);
    cb.checkcast(CD_ADDR);
    load(count, cb);
    cb.invokestatic(CD_SAFEIOOPS, "readSafe", MT_SAFEIOOPS_READSAFE);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    Label ready = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(ready);
    cb.ireturn(); // FAULT — propagate; never deliver
    cb.labelBinding(ready);
    cb.pop(); // CONTINUE code; the synchronous answer is in w[0]
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
    // Re-read w[0] into a result local (clearResultBank preserves words).
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.laload();
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact safe wrapper20 {@code write(int32,
   * addr, word64, void#)} shape into the suspending {@code
   * SafeIoOps.writeSafe} leg (bytes written on the long lane, -1
   * with errno set). Same lanes and suspending protocol as the
   * safe read row. Admission has already refused every other shape
   * (including the unsafe wrapper21); the guards below stay as
   * backstops. NEVER a synchronous unsafe call.
   */
  private void emitFdWriteSafe(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_WRITE_SAFE_LABEL.equals(label)
        || !"capi".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT64).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val buf = argVal(op.args().get(1), m);
    Val count = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (fd.ref() || !buf.ref() || count.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 128);
    boolean nonTail = !(k instanceof Tail);
    pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    // Normalize the result extent: live values are preserved above.
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
    // f.next = ContinueResume.frame() BEFORE the RTS call (RC-2).
    cb.aload(1);
    cb.invokestatic(CD_CONTINUE_RESUME, "frame", MT_CONTINUE_FRAME);
    cb.putfield(CD_FIBER, "next", CD_INFO);
    cb.aload(1);
    load(fd, cb);
    load(buf, cb);
    cb.checkcast(CD_ADDR);
    load(count, cb);
    cb.invokestatic(CD_SAFEIOOPS, "writeSafe", MT_SAFEIOOPS_WRITESAFE);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    Label ready = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(ready);
    cb.ireturn(); // FAULT — propagate; never deliver
    cb.labelBinding(ready);
    cb.pop(); // CONTINUE code; the synchronous answer is in w[0]
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
    // Re-read w[0] into a result local (clearResultBank preserves words).
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.laload();
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact unsafe {@code fdReady(int32,
   * word8, int64, word8, void#)} shape into the synchronous {@code
   * FdWaitOps.pollReady} leg (1/0/-1 on the int lane, widened to
   * the long lane; errno captured on -1). isSock rides a checked
   * word lane but is not passed (ignored on POSIX, native-
   * identical). Admission has already refused every other shape;
   * the guards below stay as backstops. Synchronous unsafe call.
   */
  private void emitFdReadyUnsafe(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_READY_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 5
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val write = argVal(op.args().get(1), m);
    Val msecs = argVal(op.args().get(2), m);
    Val isSock = argVal(op.args().get(3), m);
    Arg token = op.args().get(4);
    if (fd.ref() || write.ref() || msecs.ref() || isSock.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 96);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(write, cb);
    load(msecs, cb);
    cb.invokestatic(CD_FDWAITOPS, "pollReady", MT_FDWAITOPS_POLLREADY);
    Local result = m.alloc(false);
    // INT32 results ride long lanes (i2l convention, as in the families).
    cb.i2l();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact safe {@code fdReady} shape into
   * the parking {@code FdWaitOps.fdReadySafe} leg (killThread
   * blocking shape: bank clear, ContinueResume, BLOCK/CONTINUE/
   * FAULT; tri-state answer arrives in {@code w[0]}, errno in the
   * fiber cell on -1). Never raises: bad fd reports -1 like C.
   * Admission has already refused every other shape; the guards
   * below stay as backstops.
   */
  private void emitFdReadySafe(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_READY_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 5
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Val fd = argVal(op.args().get(0), m);
    Val write = argVal(op.args().get(1), m);
    Val msecs = argVal(op.args().get(2), m);
    Val isSock = argVal(op.args().get(3), m);
    Arg token = op.args().get(4);
    if (fd.ref() || write.ref() || msecs.ref() || isSock.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 128);
    boolean nonTail = !(k instanceof Tail);
    pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    // Normalize the result extent: live values are preserved above.
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
    // f.next = ContinueResume.frame() BEFORE the RTS call (RC-2).
    cb.aload(1);
    cb.invokestatic(CD_CONTINUE_RESUME, "frame", MT_CONTINUE_FRAME);
    cb.putfield(CD_FIBER, "next", CD_INFO);
    cb.aload(1);
    load(fd, cb);
    load(write, cb);
    load(msecs, cb);
    cb.invokestatic(CD_FDWAITOPS, "fdReadySafe", MT_FDWAITOPS_FDREADYSAFE);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    Label ready = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(ready);
    cb.ireturn(); // FAULT — propagate; never deliver
    cb.labelBinding(ready);
    cb.pop(); // CONTINUE code; the tri-state answer is in w[0]
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
    // Re-read w[0] into a result local (clearResultBank preserves words).
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.laload();
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    deliver(List.of(new Val(result, null)), k, m);
  }

  /**
   * HELLO-FFI fd row: the exact {@code base_strerror_r(int32, addr,
   * word64-lit 512, void#)} shape into the row-specific SAFE
   * request/completion path, mirroring the blocking MVar emitters.
   * The INT32 errno rides a long lane and narrows with {@code l2i},
   * which is exact here (admission pinned INT32, so the lane holds a
   * widened 32-bit value — no AR-7 truncation); the buffer is a
   * checked ADDR lane; the 512 literal flows through the long lane.
   * Admission has already refused every other shape; the guards below
   * stay as backstops. The fiber parks with a {@code ContinueResume}
   * return point and {@code StrerrorOps.request} always returns
   * BLOCK; the single INT32 answer arrives in {@code w[0]} after the
   * capability is released and the lane worker completes. There is no
   * synchronous fast path.
   */
  private void emitFdStrerror(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    if (!Admission.FD_STRERROR_LABEL.equals(label)
        || !"ccall".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4
        || !List.of(Rep.INT32).equals(op.resultReps())) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!(op.args().get(2) instanceof LitArg la)
        || !"number".equals(la.lit().kind())
        || !"word64".equals(la.lit().type())
        || !"512".equals(la.lit().value())) {
      throw new Failure(label + " buflen is not the word64 literal 512");
    }
    Val err = argVal(op.args().get(0), m);
    Val buf = argVal(op.args().get(1), m);
    Val buflen = argVal(op.args().get(2), m);
    Arg token = op.args().get(3);
    if (err.ref() || !buf.ref() || buflen.ref() || !zeroWidthArg(token, m)) {
      throw new Failure(label + " argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 192);
    boolean nonTail = !(k instanceof Tail);
    pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    // f.next = ContinueResume.frame()
    cb.aload(1);
    cb.invokestatic(CD_CONTINUE_RESUME, "frame", MT_CONTINUE_FRAME);
    cb.putfield(CD_FIBER, "next", CD_INFO);
    cb.aload(1);
    load(err, cb);
    cb.l2i();
    load(buf, cb);
    cb.checkcast(CD_ADDR);
    load(buflen, cb);
    cb.invokestatic(CD_STRERROROPS, "request", MT_STRERROROPS_REQUEST);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    cb.pop(); // CONTINUE (unreachable: request always BLOCKs; kept for shape)
    if (nonTail) {
      // Results already in fiber registers (w[0]). Enter return frame.
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    // Tail: deliver the INT32 answer from w[0] into caller registers.
    Local result = m.alloc(false);
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.laload();
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  /** The three MD5 rows: checked lanes into FingerprintMd5, void deliver. */
  private void emitMd5(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    int argc;
    if (Admission.MD5_INIT_LABEL.equals(label)) {
      method = "init";
      argc = 2;
    } else if (Admission.MD5_UPDATE_LABEL.equals(label)) {
      method = "update";
      argc = 4;
    } else if (Admission.MD5_FINAL_LABEL.equals(label)) {
      method = "finish";
      argc = 3;
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != argc
        || !op.resultReps().isEmpty()) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(argc - 1);
    if (!zeroWidthArg(token, m)) {
      throw new Failure("MD5 state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    for (int i = 0; i < argc - 1; i++) {
      Val v = argVal(op.args().get(i), m);
      if (i == 2) {
        if (v.ref()) {
          throw new Failure("MD5 length lane");
        }
        load(v, cb);
        cb.l2i();
      } else {
        if (!v.ref()) {
          throw new Failure("MD5 address lane");
        }
        load(v, cb);
        // Ref lanes are Object (Fiber refs/statics); the callee takes Addr.
        cb.checkcast(CD_ADDR);
      }
    }
    MethodTypeDesc mt =
        "update".equals(method) ? MT_MD5_UPDATE : "init".equals(method) ? MT_MD5_INIT : MT_MD5_FINISH;
    cb.invokestatic(CD_MD5, method, mt);
    deliver(List.of(), k, m);
  }

  /**
   * The four no-libdw rows: checked lanes into LibdwDisabled, exact
   * delivery. Take/clear take the VOID token only; getBacktrace adds one
   * ADDR session; lookupLocation adds session, location buffer, and pc.
   */
  private void emitLibdw(OpE op, Cont k, Method m) throws Failure {
    String label = op.op().name();
    String method;
    int argc;
    if (Admission.LIBDW_POOL_TAKE_LABEL.equals(label)) {
      method = "poolTake";
      argc = 1;
    } else if (Admission.LIBDW_POOL_CLEAR_LABEL.equals(label)) {
      method = "poolClear";
      argc = 1;
    } else if (Admission.LIBDW_GET_BACKTRACE_LABEL.equals(label)) {
      method = "getBacktrace";
      argc = 2;
    } else if (Admission.LIBDW_LOOKUP_LOCATION_LABEL.equals(label)) {
      method = "lookupLocation";
      argc = 4;
    } else {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != argc) {
      throw new Failure("foreign operation " + label + " reached code generation");
    }
    Arg token = op.args().get(argc - 1);
    if (!zeroWidthArg(token, m)) {
      throw new Failure(label + " state token is not void#");
    }
    ClassLimits.requireMethodCode(owner == null ? label : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    for (int i = 0; i < argc - 1; i++) {
      Val v = argVal(op.args().get(i), m);
      if (!v.ref()) {
        throw new Failure(label + " address lane");
      }
      load(v, cb);
      // Ref lanes are Object (Fiber refs/statics); the callee takes Object.
      cb.checkcast(CD_Object);
    }
    if ("poolTake".equals(method)) {
      cb.invokestatic(CD_LIBDW, method, MT_LIBDW_TAKE);
      Local out = m.alloc(true);
      cb.astore(out.slot());
      deliver(List.of(new Val(out, null)), k, m);
    } else if ("poolClear".equals(method)) {
      cb.invokestatic(CD_LIBDW, method, MT_LIBDW_CLEAR);
      deliver(List.of(), k, m);
    } else if ("getBacktrace".equals(method)) {
      cb.invokestatic(CD_LIBDW, method, MT_LIBDW_BACKTRACE);
      Local out = m.alloc(true);
      cb.astore(out.slot());
      deliver(List.of(new Val(out, null)), k, m);
    } else {
      cb.invokestatic(CD_LIBDW, method, MT_LIBDW_LOOKUP);
      Local out = m.alloc(false);
      // INT32 results ride long lanes (i2l convention, as in the families).
      cb.i2l();
      cb.lstore(out.slot());
      deliver(List.of(new Val(out, null)), k, m);
    }
  }

  /**
   * The one allowlisted foreign op. Admission has already refused every other
   * foreign operation, so this does not call {@link Primops#spec}.
   */
  private void emitH1Write(OpE op, Cont k, Method m) throws Failure {
    if (!Admission.H1_WRITE_LABEL.equals(op.op().name())
        || !"capi".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())
        || op.args().size() != 4) {
      throw new Failure("foreign operation " + op.op().name() + " reached code generation");
    }
    Arg token = op.args().get(3);
    if (!(token instanceof VarArg va)) {
      throw new Failure("write state token is not void#");
    }
    External external = doc.externals().get(va.id().key());
    if (external == null || external.reps() == null || !external.reps().isEmpty()) {
      throw new Failure("write state token is not void#");
    }
    Val fd = argVal(op.args().get(0), m);
    Val addr = argVal(op.args().get(1), m);
    Val count = argVal(op.args().get(2), m);
    if (fd.ref() || !addr.ref() || count.ref()) {
      throw new Failure("write argument lanes");
    }
    ClassLimits.requireMethodCode(owner == null ? Admission.H1_WRITE_LABEL : owner.pretty(), 64);
    CodeBuilder cb = m.cb;
    load(fd, cb);
    load(addr, cb);
    load(count, cb);
    cb.invokestatic(CD_FD_WRITE, "write", MT_FD_WRITE);
    Local result = m.alloc(false);
    cb.lstore(result.slot());
    deliver(List.of(new Val(result, null)), k, m);
  }

  static Val literal(Lit l) throws Failure {
    return switch (l.kind()) {
      case "number" -> switch (l.type()) {
        // Sized values are canonical (Primops); a document's value is in range for its type.
        case "int", "int8", "int16", "int32", "int64" -> new Val(null, Long.parseLong(l.value()));
        case "word", "word8", "word16", "word32", "word64" -> new Val(null, Long.parseUnsignedLong(l.value()));
        default -> throw new Failure("literal type " + l.type());
      };
      case "char" -> new Val(null, Long.parseLong(l.value()));
      case "float" -> new Val(null, Long.parseLong(l.bits(), 16));
      case "double" -> new Val(null, Long.parseUnsignedLong(l.bits(), 16));
      // Backstop mirror of the admission row: only single word-lane
      // rubbish reaches lowering, as the lane zero (dead by
      // construction; GHC never inspects the value).
      case "rubbish" -> {
        List<Rep> reps = l.rubbishReps();
        boolean wordLane =
            reps != null
                && reps.size() == 1
                && switch (reps.get(0).kind()) {
                  case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> true;
                  default -> false;
                };
        if (!wordLane) {
          throw new Failure("literal rubbish " + reps);
        }
        yield new Val(null, 0L);
      }
      default -> throw new Failure("literal " + l.kind());
    };
  }

  /**
   * Compile-time guest-logical constructor charge for one {@link #allocate}
   * site: {@link #constructorChargeBytes} evaluated over the constructor's
   * admitted physical fields. The value is byte-identical to {@code 8 *
   * HeapClosureOps.constructorSizeWords(cons[ci])} for every admitted boxed
   * constructor (same header word, same pointer/payload packing, same narrow
   * lane widths, same unit floor), but loads as one {@code ldc2_w} constant
   * instead of fetching {@code cons[ci]} and calling through the runtime on
   * every allocation.
   *
   * <p>D-112 guardrail: the debit itself stays {@link
   * ghcjvm.rts.AllocationCharge#chargeAfterSuccess} (one atomic
   * {@code getAndAdd} inside {@code AllocationCounterOps.chargeCurrent}); only
   * the byte-count computation moved to compile time. No batching, no
   * split read/write.
   *
   * <p>Refusal is unreachable here: {@code allocate} already admitted the
   * fields through {@link #boxedFields} (no void, no vectors), so the width
   * switch below is total. Thunk/Pap/fun-value, static, and synthetic
   * (non-{@code allocate}) allocations are intentionally NOT charged by this
   * helper.
   */
  static long constructorChargeBytes(List<Rep> fields) throws Failure {
    // Exact port of the HeapClosureOps.constructorSizeWords packing over the
    // JSTG physical fields: LIFTED/UNLIFTED/BOXED lanes are GC pointers (one
    // word each, matching Info.fieldIsClosure); every other admitted lane is
    // payload with min(8, width) alignment (ADDR rides the word lane at 8
    // bytes, matching Linker.repCode mapping "addr" to REP_REF, which
    // fieldBytes counts as one word of payload, never a pointer).
    int pointers = 0;
    long sectionBytes = 0;
    for (Rep field : fields) {
      switch (field.kind()) {
        case LIFTED, UNLIFTED, BOXED -> pointers++;
        case INT, INT64, WORD, WORD64, DOUBLE, ADDR ->
            sectionBytes = alignUp(sectionBytes, 8) + 8;
        case INT32, WORD32, FLOAT -> sectionBytes = alignUp(sectionBytes, 4) + 4;
        case INT16, WORD16 -> sectionBytes = alignUp(sectionBytes, 2) + 2;
        case INT8, WORD8 -> sectionBytes = alignUp(sectionBytes, 1) + 1;
        default -> throw new Failure(
            "constructor charge has no width for representation " + field.diagnosticName());
      }
    }
    long payloadWords = (long) pointers + (sectionBytes + 8 - 1) / 8;
    // HEADER_WORDS (1) plus the max(1, payload) floor, exactly as the runtime.
    int sizeWords = 1 + (int) Math.max(1, payloadWords);
    return 8L * sizeWords;
  }

  private static long alignUp(long offset, int align) {
    return ((offset + align - 1) / align) * align;
  }

  /**
   * W27: basic-block coalesced constructor charge. Every static-size
   * constructor allocation adds its compile-time byte count to {@link
   * Method#pendingAllocChargeBytes}; the next {@link #flushAllocCharge}
   * boundary emits one combined {@code chargeAfterSuccess} debit for the
   * whole straight-line run (native GHC's single {@code Hp += block_bytes}
   * check per basic block). A run holding a single allocation emits the
   * exact legacy shape (one {@code aload_1}, one {@code ldc2_w} constant,
   * one {@code chargeAfterSuccess}).
   */
  private void chargeOrAccumulate(List<Rep> fields, Method m) throws Failure {
    m.pendingAllocChargeBytes += constructorChargeBytes(fields);
  }

  /**
   * W27: emit the accumulated block charge, if any, and reset the
   * accumulator. Called at every basic-block boundary (call, case dispatch,
   * yield, transfer, tail return, fault, fuel poll): the accumulated bytes
   * correspond exactly to the allocations that already executed on this
   * path, so the counter stays exact at every safe point that can observe
   * it or trip {@code AllocationLimitExceeded} (INV-STACK-003). A zero
   * accumulator emits nothing.
   */
  static void flushAllocCharge(Method m) {
    long total = m.pendingAllocChargeBytes;
    m.pendingAllocChargeBytes = 0;
    if (total != 0) {
      CodeBuilder cb = m.cb;
      cb.aload(1); // running fiber (ByteArrayFamily charged-emitter precedent)
      cb.ldc(total);
      cb.invokestatic(CD_CHARGE, "chargeAfterSuccess", MT_CHARGE_AFTER_SUCCESS);
    }
  }

  /**
   * W27: compile-time static-pointer-constructor test, mirroring {@link
   * Info#isStaticPtrCon} ({@code GHC.Internal.StaticPtr.StaticPtr}, any
   * unit). Only a multi-word allocation of exactly this constructor gates
   * the post-construction {@code MallocOps.registerStaticPtr} call, so
   * every other constructor keeps a pure allocation path for C2/Graal
   * escape analysis.
   */
  private static boolean isStaticPtrConSite(Ident conId) {
    return "StaticPtr".equals(conId.name())
        && "GHC.Internal.StaticPtr".equals(conId.module());
  }

  /**
   * W12-5: canonical {@code ghc-internal:GHC.Internal.Types} {@code I#} /
   * {@code C#} boxing seam: returns the {@link Con} factory ({@code boxInt}
   * / {@code boxChar}) when {@code conId} is the canonical boxed single-word
   * descriptor, or null to keep the legacy {@code new_} / {@code
   * invokespecial} path. Fail-closed: any shape surprise (missing
   * descriptor, unboxed marker, anything but one word-lane field of the
   * exact narrow rep) returns null and the legacy path runs unchanged.
   */
  private static String canonicalBoxSeam(Ident conId, Constructor con, List<Rep> fields) {
    if (!"ghc-internal".equals(conId.unit())
        || !"GHC.Internal.Types".equals(conId.module())
        || !"d".equals(conId.ns())) {
      return null;
    }
    List<Rep> want = switch (conId.name()) {
      case "I#" -> List.of(Rep.INT);
      case "C#" -> List.of(Rep.WORD);
      default -> null;
    };
    if (want == null || !fields.equals(want)) {
      return null;
    }
    if (con == null || con.unboxed() != null) {
      return null;
    }
    return "I#".equals(conId.name()) ? "boxInt" : "boxChar";
  }

  /**
   * True for an admitted boxed nullary constructor application: a
   * present descriptor with representation arity 0, no declared
   * fields, no application arguments, and no unboxed marker. Only
   * positively-declared nullaries share the static slot; degenerate
   * descriptors (missing, null fields) and malformed applications
   * keep the existing fresh-allocation path unchanged.
   */
  private static boolean isSharedNullary(Constructor con, List<Arg> args) {
    return con != null
        && args.isEmpty()
        && con.repArity() == 0
        && con.fieldReps() != null
        && con.fieldReps().isEmpty()
        && con.unboxed() == null;
  }

  private void allocate(Ident conId, List<Arg> args, Method m) throws Failure {
    allocate(conId, args, m, false);
  }

  /**
   * W21-1: whether a freshly allocated {@code I#}/{@code C#} box delivered
   * to {@code k} demonstrably escapes the local JVM scope: returned across
   * blocks ({@link Tail}, register image plus {@code RETURN}), or
   * transferred across blocks ({@link ToBlock}, stored to {@code Fiber.r[]}
   * by the transfer). A {@link Scrut} delivery dispatches in-method (the
   * proven-WHNF skip avoids the spill), so the transient stays local and
   * C2 scalar-replaces it.
   */
  private static boolean boxEscapesIn(Cont k) {
    return k instanceof Tail || k instanceof ToBlock;
  }

  /**
   * W21-1: whether the let-bound {@code I#}/{@code C#} box for {@code
   * target} demonstrably escapes the local JVM scope. A recursive group
   * knot-ties (published, captured) and always escapes. Otherwise the box
   * escapes when its binder stays live across the continuation boundary
   * (saved to the explicit Haskell stack / {@code Fiber} registers), is
   * passed as a reference argument to a sibling constructor, or is captured
   * by a sibling thunk/function environment — or when the let body flows
   * it downstream outside a case-scrutinee position. Scrutinee-only
   * mentions dispatch in-method (the statically-known box takes the
   * proven-WHNF skip with no spill), so they stay local and C2
   * scalar-replaces the transient.
   */
  private boolean letBoxEscapes(LetE let, Bind target, Cont k, Method m) throws Failure {
    if (let.rec()) {
      return true;
    }
    String key = target.binder().id().key();
    for (Ident v : freeCont(k, m)) {
      if (v.key().equals(key)) {
        return true;
      }
    }
    for (Bind b : let.binds()) {
      if (b == target) {
        continue;
      }
      if (rhsMentions(b.rhs(), key)) {
        return true;
      }
    }
    return bodyEscapes(key, let.body());
  }

  /** Whether a sibling right-hand side captures or embeds {@code key}. */
  private static boolean rhsMentions(Rhs rhs, String key) {
    return switch (rhs) {
      case ConRhs c -> c.args().stream().anyMatch(a -> argMentions(a, key));
      case Closure cl -> cl.free().stream().anyMatch(v -> v.key().equals(key))
          || bodyEscapes(key, cl.body());
    };
  }

  /** Whether {@code a} names the {@code key}ed variable. */
  private static boolean argMentions(Arg a, String key) {
    return a instanceof VarArg va && va.id().key().equals(key);
  }

  /**
   * Whether {@code key} flows out of {@code body} past the local scope.
   * Scrutinee subtrees are dispatch inputs (local) and never count; every
   * other mention — constructor/call argument, branch result, nested
   * binding or capture — counts as escaping.
   */
  private static boolean bodyEscapes(String key, Expr body) {
    return switch (body) {
      case App app -> app.fun().key().equals(key)
          || app.args().stream().anyMatch(a -> argMentions(a, key));
      case ConE c -> c.args().stream().anyMatch(a -> argMentions(a, key));
      case OpE op -> op.args().stream().anyMatch(a -> argMentions(a, key));
      case LitE ignored -> false;
      case TickE t -> bodyEscapes(key, t.body());
      case LetE l -> l.binds().stream().anyMatch(b -> rhsMentions(b.rhs(), key))
          || bodyEscapes(key, l.body());
      case CaseE c -> c.alts().stream().anyMatch(a -> bodyEscapes(key, a.rhs()));
    };
  }

  private void allocate(Ident conId, List<Arg> args, Method m, boolean escaping) throws Failure {
    Constructor con = doc.constructors().get(conId.key());
    List<Rep> fields = boxedFields(con, conId);
    if (args.size() != fields.size()) {
      throw new Failure("constructor " + conId + " has " + args.size()
          + " arguments, expected " + fields.size() + " physical fields");
    }
    int ci = cons.computeIfAbsent(conId.key(), x -> cons.size());
    if (isSharedNullary(con, args)) {
      // NULLARY-STATIC-REUSE (Goal 0024): an admitted boxed nullary
      // application reuses the linker's canonical constructor slot
      // instead of a fresh dynamic Con: no allocation, no charge. The
      // slot key is the constructor identity itself, which renders
      // identically to Admission.conKeyOfWorker for real-producer
      // identities (exact 5-field ids, canonical Json.render), so
      // ConE/ConRhs/tagToEnum uses share one carrier with
      // worker-var/staticVal uses. The cons[] entry above is still
      // required: the linker resolves the slot through it.
      int index = statics.computeIfAbsent(conId.key(), x -> statics.size());
      staticKinds.put(conId.key(), "constructor");
      CodeBuilder cb = m.cb;
      if (LinkerCondyBootstrap.isEnabled()) {
        cb.ldc(java.lang.constant.DynamicConstantDesc.ofNamed(
            BSM_LINKER_CONDY, "con", CD_CON, conId.unit(), conId.module(), conId.key()));
      } else {
        cb.aload(0);
        cb.getfield(thisClass, "statics", CD_OBJECT_ARR);
        cb.ldc(index);
        cb.aaload();
      }
      return;
    }
    List<Val> words = new ArrayList<>();
    List<Val> refs = new ArrayList<>();
    for (int i = 0; i < args.size(); i++) {
      Val v = argVal(args.get(i), m);
      Rep r = fields.get(i);
      if (v.ref() != r.isRef()) {
        throw new Failure("constructor " + conId + " argument " + i
            + " has the wrong reference/word bank");
      }
      (r.isRef() ? refs : words).add(v);
    }
    CodeBuilder cb = m.cb;
    String boxSeam = canonicalBoxSeam(conId, con, fields);
    if (boxSeam != null) {
      // W12-5 canonical I#/C# seam: the linker's cons-table Info plus the
      // single word lane. W16-6 C2 escape-analysis restoration: a
      // compile-time literal inside the cached range shares the
      // zero-allocation INTLIKE/CHARLIKE box through the concrete-typed
      // Con.boxIntW1/boxCharW1 seam, while a literal outside the range
      // or a dynamic long compiles to a direct new Con.W1(info, w0).
      // Routing dynamic payloads through Con.boxInt/boxChar would let C2
      // inline boxInt and see Phi(cache[idx], new W1) where the cache
      // side escapes globally via Info.boxedStaticCache: C2 propagates
      // GlobalEscape across the Phi onto the fresh box and scalar
      // replacement of short-lived I#/C# boxes is lost. The direct W1 is
      // an un-aliased exact-type allocation C2 fully scalar-replaces.
      // W21-1 escape-aware routing: a dynamic payload that demonstrably
      // escapes (cross-block return, transfer, ref-arg capture) shares the
      // cached box through boxIntW1/boxCharW1 instead (in-range payloads
      // alias the per-descriptor cache, out-of-range ones allocate fresh
      // inside the seam — identical value, shared identity, and the
      // isSharedStaticBox/CompactOwned rules are unchanged). A
      // local/non-escaping binding keeps the direct new Con.W1 leg so the
      // Wave16 scalar-replacement shape still holds. The constructor
      // charge below is unchanged on every leg.
      Val w0 = words.get(0);
      Long lit = w0.word();
      boolean inRange;
      if (lit == null) {
        inRange = false;
      } else if ("boxInt".equals(boxSeam)) {
        inRange = lit >= -128L && lit <= 255L;
      } else {
        inRange = lit >= 0L && lit <= 255L;
      }
      if (escaping || inRange) {
        String w1Seam = "boxInt".equals(boxSeam) ? "boxIntW1" : "boxCharW1";
        loadConsInfo(conId.unit(), conId.module(), conId.key(), ci, cb);
        load(w0, cb);
        cb.invokestatic(CD_CON, w1Seam,
            MethodTypeDesc.of(shapeClass(Con.Shape.W1), CD_INFO, CD_long));
      } else {
        ClassDesc w1 = shapeClass(Con.Shape.W1);
        cb.new_(w1);
        cb.dup();
        loadConsInfo(conId.unit(), conId.module(), conId.key(), ci, cb);
        load(w0, cb);
        cb.invokespecial(w1, "<init>", MethodTypeDesc.of(CD_void, CD_INFO, CD_long));
      }
      chargeOrAccumulate(fields, m);
      return;
    }
    Con.Shape shape = Con.shape(words.size(), refs.size());
    if (shape == Con.Shape.N && WideConSubclass.enabled()) {
      emitWideCon(words, refs, ci, fields, m);
      return;
    }
    ClassDesc cls = shapeClass(shape);
    if (shape == Con.Shape.N) {
      // W21-1: the N leg calls the static ownership-taking factory (no
      // trailing uninitialized carrier), so it loads only the Info plus
      // the two lanes — no new_/dup_ pair here.
      loadConsInfo(conId.unit(), conId.module(), conId.key(), ci, cb);
      // WT-2 Slice 3: an empty lane loads the shared module array instead
      // of allocating (and ConN-cloning) a fresh empty array per
      // construction. Either lane may be empty (the other still fills).
      if (words.isEmpty()) {
        loadEmptyWords(cb);
      } else {
        cb.ldc(words.size());
        cb.newarray(java.lang.classfile.TypeKind.LONG);
        for (int i = 0; i < words.size(); i++) {
          cb.dup();
          cb.ldc(i);
          load(words.get(i), cb);
          cb.lastore();
        }
      }
      if (refs.isEmpty()) {
        loadEmptyRefs(cb);
      } else {
        cb.ldc(refs.size());
        cb.anewarray(CD_Object);
        for (int i = 0; i < refs.size(); i++) {
          cb.dup();
          cb.ldc(i);
          load(refs.get(i), cb);
          cb.aastore();
        }
      }
      // W21-1: the freshly allocated lanes transfer directly into the ConN
      // through the trusted ownership-taking factory (one heap object,
      // zero re-clones) instead of the defensive-cloning <init>, which
      // stays intact for external/test callers.
      cb.invokestatic(CD_CON, "ofTrustedArrays",
          MethodTypeDesc.of(shapeClass(Con.Shape.N), CD_INFO, CD_long.arrayType(), CD_OBJECT_ARR));
      chargeOrAccumulate(fields, m);
      return;
    }
    cb.new_(cls);
    cb.dup();
    loadConsInfo(conId.unit(), conId.module(), conId.key(), ci, cb);
    List<ClassDesc> params = new ArrayList<>();
    params.add(CD_INFO);
    for (Val w : words) {
      load(w, cb);
      params.add(CD_long);
    }
    for (Val r : refs) {
      load(r, cb);
      params.add(CD_Object);
    }
    cb.invokespecial(cls, "<init>", MethodTypeDesc.of(CD_void, params.toArray(new ClassDesc[0])));
    // W27: the constructor itself stays pure (no in-<init> registration, so
    // C2/Graal can scalar-replace non-escaping allocations). The
    // static-pointer fingerprint registers here, after construction — and
    // only for the StaticPtr constructor, which is the single shape whose
    // runtime Info carries isStaticPtrCon (every other shape emits zero
    // extra bytecode and keeps the pure allocation path).
    if (words.size() >= 2 && isStaticPtrConSite(conId)) {
      Local conTmp = m.alloc(true);
      cb.astore(conTmp.slot());
      load(words.get(0), cb);
      load(words.get(1), cb);
      cb.aload(conTmp.slot());
      cb.invokestatic(CD_MALLOCOPS, "registerStaticPtr", MT_REGISTER_STATIC_PTR);
      cb.aload(conTmp.slot());
    }
    chargeOrAccumulate(fields, m);
  }

  private void readFields(Local scrut, Constructor con, List<Binder> binders, Method m) throws Failure {
    List<Rep> reps = boxedFields(con, con == null ? null : con.id());
    if (binders.size() != reps.size()) {
      throw new Failure("constructor " + con.id() + " has " + binders.size()
          + " pattern binders, expected " + reps.size() + " physical fields");
    }
    // Check the entire binder layout before indexing metadata or emitting any
    // field loads/stores. V9.1 deliberately does not equate rep_arity with it.
    for (int i = 0; i < binders.size(); i++) {
      List<Rep> actual = binders.get(i).reps();
      if (actual == null || actual.size() != 1 || actual.getFirst().isVoid()
          || actual.getFirst().isRef() != reps.get(i).isRef()) {
        throw new Failure("constructor " + con.id() + " pattern binder " + i
            + " does not match its physical field bank");
      }
    }
    CodeBuilder cb = m.cb;
    int words = 0;
    int refs = 0;
    for (Rep r : reps) {
      if (r.isRef()) {
        refs++;
      } else {
        words++;
      }
    }
    Con.Shape shape = Con.shape(words, refs);
    ClassDesc cls = shapeClass(shape);
    // Iso-05 part 2: wide scrutinees may be companions or ConN; cast to the
    // Con base and read through its virtuals when the gate is on.
    ClassDesc readCls = (shape == Con.Shape.N && WideConSubclass.enabled()) ? CD_CON : cls;
    // W11-1: with two or more bound fields, cast once into a typed scrutinee
    // local instead of repeating checkcast per field. Binding order is
    // unchanged (m.bind runs in exact binder order); zero or one bound field
    // keeps the legacy shape with no extra local.
    List<Local> bound = new ArrayList<>(binders.size());
    int live = 0;
    for (Binder b : binders) {
      Local l = m.bind(b);
      bound.add(l);
      if (l != null) {
        live++;
      }
    }
    Local typedScrut = null;
    if (live >= 2) {
      typedScrut = m.alloc(true);
      cb.aload(scrut.slot());
      cb.checkcast(readCls);
      cb.astore(typedScrut.slot());
    }
    int wi = 0;
    int ri = 0;
    for (int i = 0; i < binders.size(); i++) {
      boolean ref = reps.get(i).isRef();
      int index = ref ? ri++ : wi++;
      Local l = bound.get(i);
      if (l == null) {
        continue;
      }
      if (typedScrut != null) {
        cb.aload(typedScrut.slot());
      } else {
        cb.aload(scrut.slot());
        cb.checkcast(readCls);
      }
      if (shape == Con.Shape.N) {
        if (WideConSubclass.enabled()) {
          // Iso-05 part 2: wide scrutinees may be companions or ConN; read
          // through the Con virtuals (both implement them) instead of the
          // ConN-only short names.
          cb.ldc(index);
          cb.invokevirtual(
              CD_CON, ref ? "ref" : "word", MethodTypeDesc.of(ref ? CD_Object : CD_long, CD_int));
        } else {
          cb.ldc(index);
          cb.invokevirtual(cls, ref ? "r" : "w", MethodTypeDesc.of(ref ? CD_Object : CD_long, CD_int));
        }
      } else {
        cb.getfield(cls, (ref ? "r" : "w") + index, ref ? CD_Object : CD_long);
      }
      store(l, cb);
    }
  }

  /** Boxed fields are physical slots, independent of GHC's rep_arity. */
  private static List<Rep> boxedFields(Constructor con, Ident id) throws Failure {
    if (con == null || con.unboxed() != null || con.fieldReps() == null) {
      throw new Failure("boxed constructor " + id + " has no physical field metadata");
    }
    List<Rep> fields = con.fieldReps();
    for (int i = 0; i < fields.size(); i++) {
      if (fields.get(i) == null || fields.get(i).isVoid()) {
        throw new Failure("boxed constructor " + id + " field " + i
            + " has no physical representation");
      }
    }
    return fields;
  }

  /**
   * Iso-05 part 2: construct a wide constructor through its module-private
   * companion ({@code new <Module>$Con_w<W>r<R>(info, longs..., refs...)})
   * instead of the 3-object {@code Con.ConN} fallback. Records the companion
   * for {@link #extraClasses}; the caller returns immediately after this
   * call.
   */
  private void emitWideCon(List<Val> words, List<Val> refs, int ci, List<Rep> fields, Method m)
      throws Failure {
    CodeBuilder cb = m.cb;
    String companion =
        WideConSubclass.companionInternalName(className, words.size(), refs.size());
    wideConCompanions.putIfAbsent(companion, new int[] {words.size(), refs.size()});
    ClassDesc cls = ClassDesc.ofInternalName(companion);
    cb.new_(cls);
    cb.dup();
    cb.aload(0);
    cb.getfield(thisClass, "cons", CD_INFO_ARR);
    cb.ldc(ci);
    cb.aaload();
    List<ClassDesc> params = new ArrayList<>();
    params.add(CD_INFO);
    for (Val w : words) {
      load(w, cb);
      params.add(CD_long);
    }
    for (Val r : refs) {
      load(r, cb);
      params.add(CD_Object);
    }
    cb.invokespecial(cls, "<init>", MethodTypeDesc.of(CD_void, params.toArray(new ClassDesc[0])));
    chargeOrAccumulate(fields, m);
  }

  static ClassDesc shapeClass(Con.Shape shape) {
    return ClassDesc.of("ghcjvm.rts.Con$" + switch (shape) {
      case C0 -> "C0";
      case W1 -> "W1";
      case W2 -> "W2";
      case W3 -> "W3";
      case W4 -> "W4";
      case R1 -> "R1";
      case R2 -> "R2";
      case R3 -> "R3";
      case R4 -> "R4";
      case W1R1 -> "W1R1";
      case W1R2 -> "W1R2";
      case W1R3 -> "W1R3";
      case W1R4 -> "W1R4";
      case W2R1 -> "W2R1";
      case W2R2 -> "W2R2";
      case W2R3 -> "W2R3";
      case W3R1 -> "W3R1";
      case R5 -> "R5";
      case R6 -> "R6";
      case R7 -> "R7";
      case R8 -> "R8";
      case N -> "ConN";
    });
  }

  /** The representations of the values a continuation receives. */
  private List<Rep> valueReps(Cont k) throws Failure {
    return switch (k) {
      case Tail t -> throw new Failure("a tail continuation has no fixed values");
      case ToBlock tb -> tb.valueReps();
      case Scrut s -> {
        CaseE c = s.caseE();
        // SHOW-A1 D5 hardening: the F3 interception never presents an empty
        // case here; return the binder reps so the multi indexing below can
        // never IOOBE however this shape is reached.
        if (c.alts().isEmpty()) {
          yield c.binder().reps();
        }
        if (c.altType().t().equals("multi")) {
          Alt alt = c.alts().get(c.alts().size() - 1);
          if (!alt.c().equals("data")) {
            throw new Failure("multi-value case without a data alternative");
          }
          List<Rep> reps = new ArrayList<>();
          for (Binder b : alt.binders()) {
            reps.addAll(b.reps());
          }
          yield reps;
        }
        yield c.binder().reps();
      }
    };
  }

  private static Rep repOf(Ident v, Map<String, Local> locals) throws Failure {
    Local l = locals.get(v.key());
    if (l == null) {
      throw new Failure("free variable " + v + " is not in scope");
    }
    return l.ref() ? Rep.LIFTED : Rep.INT;
  }

  private static int[] laneCounts(List<Binder> binders) {
    List<Rep> reps = new ArrayList<>();
    for (Binder b : binders) {
      if (b.reps() != null) {
        reps.addAll(b.reps());
      }
    }
    return laneCountsOfReps(reps);
  }

  private static int[] laneCountsOfReps(List<Rep> reps) {
    int w = 0;
    int r = 0;
    for (Rep rep : reps) {
      if (rep.isVoid()) {
        continue;
      }
      if (rep.isRef()) {
        r++;
      } else {
        w++;
      }
    }
    return new int[] {w, r};
  }

  /**
   * The single void-formal predicate (ADR 0018 §2). JSTG emits void formals as
   * empty reps; a single VOID rep is accepted too. Both spellings carry no
   * payload lane.
   */
  static boolean isVoidFormal(Binder b) {
    if (b == null || b.reps() == null || b.reps().isEmpty()) {
      return true;
    }
    if (b.reps().size() != 1) {
      return false;
    }
    return b.reps().get(0).isVoid();
  }

  private static int[] laneCountsOfIdents(List<Ident> ids, Method m) throws Failure {
    int w = 0;
    int r = 0;
    for (Ident v : ids) {
      if (m.local(v).ref()) {
        r++;
      } else {
        w++;
      }
    }
    return new int[] {w, r};
  }

  private static String describe(Cont k) {
    return switch (k) {
      case Tail t -> "caller";
      case ToBlock tb -> "block " + tb.label();
      case Scrut s -> s.caseE().binder().id().pretty();
    };
  }

  // ========================================================= static defs

  record StaticDef(Ident id, Ident con, List<Object> args) {}

  final List<StaticDef> staticDefs = new ArrayList<>();

  private void staticDef(Ident id, ConRhs con) {
    List<Object> args = new ArrayList<>();
    for (Arg a : con.args()) {
      switch (a) {
        case LitArg la -> {
          if ("label".equals(la.lit().kind())) {
            // ADR 0015 v5: function-label literals in static constructors
            // lower to direct token values (Admission already refused every
            // other label; the guard stays as a backstop).
            String name = la.lit().labelName();
            boolean libdw =
                "function".equals(la.lit().labelWhat())
                    && (Admission.LIBDW_POOL_RELEASE_LABEL.equals(name)
                        || Admission.LIBDW_BACKTRACE_FREE_LABEL.equals(name));
            boolean userLabel =
                Boolean.getBoolean("ghcjvm.allowUserFfi")
                    && name != null
                    && !name.isEmpty()
                    && !Admission.ENABLED_CAPABILITIES_LABEL.equals(name)
                    && ("function".equals(la.lit().labelWhat())
                        || "data".equals(la.lit().labelWhat()));
            if (!libdw && !userLabel) {
              failures.add(new Failure("literal label " + name));
            } else {
              args.add(Map.of("label", name));
            }
          } else if ("string".equals(la.lit().kind())) {
            try {
              String key = registerExprLiteral(la.lit().bytes());
              args.add(Map.of("static", key, "kind", "addr"));
            } catch (Failure f) {
              failures.add(f);
            }
          } else if ("null-addr".equals(la.lit().kind())) {
            // Static null address: the exact marker, emitted ONLY for
            // actual null-addr literals. The manifest serializer carries
            // it verbatim below; the Linker validates the singleton
            // shape plus the exact addr field rep, then materializes
            // Addr.nullAddr() (PURE/token0).
            args.add(Map.of("null_addr", Boolean.TRUE));
          } else {
            try {
              args.add(literal(la.lit()).word());
            } catch (Failure f) {
              failures.add(f);
            }
          }
        }
        case VarArg va -> {
          String key = program(va.id()) ? va.id().key() : Admission.conKeyOfWorker(va.id());
          String kind = "binding";
          if (!program(va.id())) {
            kind = "constructor";
          } else {
            Admission.Top t = admission.top(va.id());
            if (t != null && t.kind() == Admission.TopKind.ADDR) {
              kind = "addr";
            }
          }
          args.add(Map.of("static", key, "kind", kind));
        }
      }
    }
    cons.computeIfAbsent(con.con().key(), x -> cons.size());
    staticDefs.add(new StaticDef(id, con.con(), List.copyOf(args)));
  }

  // ============================================================ manifest

  /** The link manifest (canonical JSON). */
  String manifest(List<Verdict> order) throws Failure {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("format", "ghc-jvm-link");
    m.put("version", 2);
    m.put("rts_abi", Abi.RTS_ABI);
    m.put("unit", doc.unit());
    m.put("module", doc.module());
    m.put("class", className);
    // SrcLoc file StaticStrings (HasCallStack metadata) are normalized to
    // the relative libraries/... form; every other literal keeps its
    // exact bytes.
    Set<String> srcLocFiles = srcLocFileLiterals();
    // F1: rewritten SrcLoc bindings carry refreshed verdicts (refs cover
    // the synthetic file bindings), and synthetic bindings missing from
    // the caller's order are appended in document order.
    List<Verdict> effective = new ArrayList<>(order.size());
    Set<String> seen = new HashSet<>();
    for (Verdict v : order) {
      Verdict cur = verdicts.get(v.id().key());
      effective.add(cur != null && v.refusal() == null && cur.refusal() == null ? cur : v);
      seen.add(v.id().key());
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict cur = verdicts.get(b.binder().id().key());
          if (cur != null && seen.add(cur.id().key())) {
            effective.add(cur);
          }
        }
      } else if (item instanceof StringItem s) {
        Verdict cur = verdicts.get(s.binder().id().key());
        if (cur != null && seen.add(cur.id().key())) {
          effective.add(cur);
        }
      }
    }
    // D-078: pre-index declaring-document bindings and strings in one
    // pass over doc.bindings() (first-occurrence wins across both kinds)
    // instead of linear topIn/stringItem scans per verdict. A single
    // unified map reproduces Admission.topIn's document-order resolution
    // exactly when a key pathologically names both a Binding and a
    // StringLit.
    Map<String, Object> topIndex = new HashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind bd : g.binds()) {
          topIndex.putIfAbsent(bd.binder().id().key(), bd);
        }
      } else if (item instanceof StringItem s) {
        topIndex.putIfAbsent(s.binder().id().key(), s);
      }
    }
    // Defined binding identities: every verdict plus every materialized
    // expression literal. A refused binding emitted no code, so its
    // admission refs may name synthetic expression literals nothing
    // materialized (dom-lt: pruning then failed with "reachable binding is
    // missing: $lit..." instead of the genuine refusal). A manifest must
    // be internally consistent (refs subset of bindings): refused rows keep
    // only refs the manifest defines, so pruning reaches the row and the
    // Linker reports the genuine refusal. Admitted rows keep every ref, so
    // a genuinely missing binding still refuses loudly.
    Set<String> defined = new HashSet<>();
    for (Verdict v : effective) {
      defined.add(v.id().key());
    }
    defined.addAll(exprLiterals.keySet());
    List<Object> bindings = new ArrayList<>();
    for (Verdict v : effective) {
      Map<String, Object> b = new LinkedHashMap<>();
      b.put("id", parse(v.id().key()));
      List<Object> refs = new ArrayList<>();
      for (String r : new TreeSet<>(v.refs())) {
        if (v.refusal() == null || defined.contains(r)) {
          refs.add(parse(r));
        }
      }
      b.put("refs", refs);
      Admission.Top top;
      Object indexed = topIndex.get(v.id().key());
      if (indexed instanceof Bind bd) {
        top = Admission.classify(doc, bd);
      } else if (indexed instanceof StringItem) {
        top = new Admission.Top(Admission.TopKind.ADDR, 0, doc, null);
      } else {
        top = null;
      }
      if (v.refusal() != null) {
        b.put("kind", "refused");
        b.put("refusal", v.refusal());
      } else if (top != null && top.kind() == Admission.TopKind.FUNCTION) {
        b.put("kind", "function");
        b.put("label", entryLabel.get(v.id().key()));
        Closure cl = (Closure) top.bind().rhs();
        b.put("arity", cl.args().size());
        b.put("arg_reps", repNames(cl.args()));
        if (cl.typeReps() != null) {
          b.put("result_reps", cl.typeReps().stream().map(r -> (Object) manifestRep(r)).toList());
        }
      } else if (top != null && top.kind() == Admission.TopKind.THUNK) {
        b.put("kind", "caf");
        b.put("label", entryLabel.get(v.id().key()));
      } else if (top != null && top.kind() == Admission.TopKind.ADDR) {
        Object found = topIndex.get(v.id().key());
        if (!(found instanceof StringItem s)) {
          throw new Failure("addr binding " + v.id() + " has no string item");
        }
        b.put("kind", "addr");
        byte[] bytes = s.bytes();
        if (srcLocFiles.contains(v.id().key())) {
          bytes = normalizeNixStoreLibraryPath(bytes);
        }
        b.put("bytes", HexFormat.of().formatHex(bytes));
      } else {
        b.put("kind", "static");
      }
      bindings.add(b);
    }
    for (Map.Entry<String, byte[]> lit : exprLiterals.entrySet()) {
      Map<String, Object> b = new LinkedHashMap<>();
      b.put("id", parse(lit.getKey()));
      b.put("refs", List.of());
      b.put("kind", "addr");
      // Expression literals are content-keyed and shared across uses, so a
      // per-use SrcLoc normalization would corrupt other uses: keep exact bytes.
      b.put("bytes", HexFormat.of().formatHex(lit.getValue()));
      bindings.add(b);
    }
    m.put("bindings", bindings);
    List<Object> imp = new ArrayList<>();
    for (Import i : imports.values()) {
      Map<String, Object> e = new LinkedHashMap<>();
      e.put("id", parse(i.id().key()));
      e.put("arity", i.arity());
      e.put("arg_reps", i.argReps().stream().map(r -> (Object) manifestRep(r)).toList());
      // Mirror bindings: write result_reps whenever the callee has a list,
      // including the empty list for (# #) / State#-only results (LR-1).
      if (i.resultReps() != null) {
        e.put("result_reps", i.resultReps().stream().map(r -> (Object) manifestRep(r)).toList());
      }
      imp.add(e);
    }
    m.put("imports", imp);
    // Wave 22B: optional static-worker descriptors for compile-time
    // cross-module static linking. The Linker ignores this section
    // (backwards compatible): each exported top-level function that emitted
    // an in-class static worker maps its symbol to the owning class plus
    // worker names/descriptors, so a later compile indexing this manifest
    // via --cp can emit a direct invokestatic TargetClass.b<N>$sdirect
    // when arity and the lane descriptor match exactly, falling back to
    // ImportBootstrap otherwise. Private $pure/$pureRec workers are
    // recorded for tooling but never called cross-module.
    Map<String, Object> workers = new LinkedHashMap<>();
    for (Verdict v : effective) {
      if (v.refusal() != null) {
        continue;
      }
      Object indexed = topIndex.get(v.id().key());
      Closure wcl = null;
      if (indexed instanceof Bind bd && bd.rhs() instanceof Closure cl) {
        Admission.Top wt = Admission.classify(doc, bd);
        if (wt == null || wt.kind() != Admission.TopKind.FUNCTION) {
          continue;
        }
        wcl = cl;
      } else {
        continue;
      }
      Integer lab = entryLabel.get(v.id().key());
      if (lab == null || lab < 0 || lab >= blocks.size()) {
        continue;
      }
      BlockSpec spec = blocks.get(lab);
      Map<String, Object> w = new LinkedHashMap<>();
      w.put("class", className);
      w.put("arity", wcl.args().size());
      boolean any = false;
      if (spec.directBody != null && sdirectEmitted) {
        // Wave 22B: the in-class static forwarder (public static,
        // condy-singleton delegate) is the only valid invokestatic target;
        // it lives in the module's own class, so "class" names this module
        // (no companion class, 1-to-1 .class/.link.json pairing). The
        // instance worker keeps serving same-module callers, runDirect
        // overrides, and the ImportBootstrap handle path. Without condy
        // (no forwarder emitted) the section stays absent and cross-module
        // callers keep the ImportBootstrap path.
        w.put("direct", "b" + lab + "$sdirect");
        w.put("directDesc", directMt(spec.directWords, spec.directRefs).descriptorString());
        any = true;
      } else if (spec.directBody != null) {
        any = true;
      }
      if (spec.pureBody != null) {
        w.put("pure", "b" + lab + "$pure");
        w.put("pureDesc",
            pureMt(spec.pureParams, spec.pureResult, spec.pureNeedsAbort).descriptorString());
        any = true;
      }
      if (spec.pureRecBody != null) {
        w.put("pureRec", "b" + lab + "$pureRec");
        if (spec.pureRecMultiLanes != null) {
          w.put("pureRecDesc",
              pureRecCarrierMt(spec.pureRecParams, spec.pureRecMultiLanes).descriptorString());
        } else {
          w.put("pureRecDesc",
              pureRecMt(spec.pureRecParams, spec.pureRecResult).descriptorString());
        }
        any = true;
      }
      if (spec.pureUnboxedBody != null) {
        w.put("unboxed", "b" + lab + "$unboxed");
        w.put("unboxedDesc",
            unboxedMt(spec.pureUnboxedParams, spec.pureUnboxedLanes,
                spec.pureUnboxedNeedsAbort).descriptorString());
        any = true;
      }
      if (any) {
        workers.putIfAbsent(v.id().name(), w);
      }
    }
    m.put("workers", workers);
    List<Object> st = new ArrayList<>();
    for (String key : statics.keySet()) {
      st.add(Map.of("id", parse(key), "kind", staticKinds.get(key)));
    }
    m.put("statics", st);
    List<Object> cs = new ArrayList<>();
    // Wave 17-2: virtualization can eliminate every emission of a
    // constructor while admission refs (pre-rewrite JSTG) still name it.
    // The union keeps refs a subset of the manifest constructors; when
    // nothing was virtualized it equals the emitted set exactly.
    List<List<String>> allRefs = new ArrayList<>(effective.size());
    for (Verdict v : effective) {
      allRefs.add(List.copyOf(v.refs()));
    }
    for (String key :
        RegionEscapeLowering.manifestConstructorKeys(doc.constructors(), cons.keySet(), allRefs)) {
      Constructor c = doc.constructors().get(key);
      if (c == null) {
        throw new Failure("constructor " + key + " has no descriptor");
      }
      Map<String, Object> e = new LinkedHashMap<>();
      e.put("id", parse(key));
      e.put("tag", c.tag());
      e.put("field_reps", c.fieldReps() == null ? List.of() : c.fieldReps().stream().map(r -> (Object) manifestRep(r)).toList());
      cs.add(e);
    }
    m.put("constructors", cs);
    List<Object> defs = new ArrayList<>();
    for (StaticDef d : staticDefs) {
      Map<String, Object> e = new LinkedHashMap<>();
      e.put("id", parse(d.id().key()));
      e.put("con", parse(d.con().key()));
      List<Object> args = new ArrayList<>();
      for (Object a : d.args()) {
        if (a instanceof Long w) {
          args.add(Map.of("word", Long.toString(w)));
        } else if (a instanceof Map<?, ?> mark && mark.containsKey("null_addr")) {
          // Static null address marker: exact singleton, boolean TRUE
          // only. Carried verbatim; the Linker re-validates shape and
          // field rep before materializing Addr.nullAddr().
          if (mark.size() != 1 || !Boolean.TRUE.equals(mark.get("null_addr"))) {
            throw new Failure("static null-addr marker shape");
          }
          args.add(Map.of("null_addr", Boolean.TRUE));
        } else {
          @SuppressWarnings("unchecked")
          Map<String, String> ref = (Map<String, String>) a;
          if (ref.containsKey("label")) {
            args.add(Map.of("label", ref.get("label")));
          } else {
            args.add(Map.of("static", parse(ref.get("static")), "kind", ref.get("kind")));
          }
        }
      }
      e.put("args", args);
      defs.add(e);
    }
    m.put("static_defs", defs);
    return Json.render(m);
  }

  private static List<Object> repNames(List<Binder> args) {
    List<Object> out = new ArrayList<>();
    for (Binder b : args) {
      for (Rep r : b.reps()) {
        out.add(manifestRep(r));
      }
    }
    return out;
  }

  /** Link-manifest spelling of a representation (scalars lowercased; vec keeps count/element). */
  private static String manifestRep(Rep r) {
    return r.kind() == Rep.Kind.VEC ? r.name() : r.diagnosticName();
  }

  private static Object parse(String canonical) throws Failure {
    try {
      return Json.parse(canonical.getBytes(java.nio.charset.StandardCharsets.UTF_8));
    } catch (Json.Refused e) {
      throw new Failure("identity key is not canonical: " + canonical);
    }
  }

  /** Externals are read only to recognise constructor workers. */
  static boolean isConWorker(Doc doc, Ident id) {
    External e = doc.externals().get(id.key());
    return e != null && e.details().equals("con-worker");
  }
  /**
   * Wave 22B: the link-published symbol for a module's {@code Code} singleton
   * instance. The key must be computable identically at compile time (the
   * in-class {@code $sdirect} forwarder emission) and at link time
   * ({@link ghcjvm.rts.Linker#defineModule}, which publishes the instance):
   * the internal class name is unique per module, and the {@code #$code}
   * suffix cannot collide with the JSON-render constructor keys in the same
   * table.
   */
  static String codeSingletonSymbol(String className) {
    return className + "#$code";
  }

  /**
   * Wave 22B: one in-class delegating forwarder per emitted instance
   * {@code b<N>$direct} worker, emitted directly on {@code thisClass}
   * ({@code <Mod>.class} itself): a public static {@code b<N>$sdirect}
   * with the exact {@code $direct} descriptor. Each forwarder loads the
   * module singleton through a {@code LinkerCondyBootstrap} constant
   * (zero {@code this} traffic, so the forwarder is a valid {@code
   * invokestatic} target for cross-JAR callers) and tail-delegates to the
   * instance worker, which keeps its exact shape for same-module callers,
   * {@code runDirect} overrides, and the {@code ImportBootstrap} handle
   * path. Called only with {@link #staticDirectEnabled} on (see {@link #buildClass});
   * with staticDirect off no forwarder is emitted, and every
   * module always emits exactly one {@code .class} file paired 1-to-1 with
   * its {@code .link.json}.
   */
  private void emitSdirectForwarder(ClassBuilder clb, BlockSpec b) {
    MethodTypeDesc mt = directMt(b.directWords, b.directRefs);
    clb.withMethodBody("b" + b.label + "$sdirect", mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL,
        cb -> {
          cb.ldc(java.lang.constant.DynamicConstantDesc.ofNamed(
              BSM_LINKER_CONDY, "code", CD_Object,
              doc.unit(), doc.module(), codeSingletonSymbol(className)));
          cb.checkcast(thisClass);
          int slot = 1;
          cb.aload(0);
          for (ClassDesc param : mt.parameterList().subList(1, mt.parameterList().size())) {
            if (param.equals(CD_long)) {
              cb.lload(slot);
              slot += 2;
            } else if (param.equals(java.lang.constant.ConstantDescs.CD_double)) {
              cb.dload(slot);
              slot += 2;
            } else if (param.equals(java.lang.constant.ConstantDescs.CD_float)) {
              cb.fload(slot);
              slot += 1;
            } else if (param.equals(CD_int)) {
              cb.iload(slot);
              slot += 1;
            } else {
              cb.aload(slot);
              slot += 1;
            }
          }
          cb.invokevirtual(thisClass, "b" + b.label + "$direct", mt);
          cb.ireturn();
        });
  }

}
