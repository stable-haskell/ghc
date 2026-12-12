// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.Collections;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Per-binding admission for the Goal 0022 subset (ADR 0012), extended for
 * Goal 0006 thunks, CAFs, PAPs and function values.
 *
 * <p>Admitted: top-level re-entrant functions with arguments, top-level
 * updatable/single-entry CAFs (empty args), top-level constructor bindings,
 * let-bound updatable/single-entry thunks, let-bound re-entrant closures used
 * as function values (heap PAPs), known calls within the program including
 * under-saturated ones that build PAPs, unknown calls of local/parameter
 * function values via generic apply, join points, local known functions
 * ({@link LocalFunctions}), constructor allocation, case on literals,
 * constructors and unboxed tuples, and the primops in {@link Primops}.
 * Refused: re-entrant top-level closures with empty args, calls
 * whose defining identity is absent from the program, primitive calls, ticks,
 * profiling cost
 * centres, string literals used as case alternatives, and representations other than
 * words, lifted, unboxed tuples, and {@code addr}. Top-level and expression-level
 * string literals are static {@code Addr#} byte regions (H0 / H1): the document's
 * bytes, with no NUL added. One allowlisted {@code capi unsafe} foreign op is
 * admitted here; {@code ffi} stays out of {@link Features#SUPPORTED}, so
 * {@link Check#needFeature} still refuses every other foreign operation.
 * Oversaturated known calls push APPLY frames
 * (Goal 0006; ADR 0013 §4).
 *
 * <p>A verdict carries the identities the binding refers to, so that the
 * linker refuses a program only when a refused binding is reachable.
 */
public final class Admission {
  /**
   * ADR 0015 allowlist version 5: {@link #H1_WRITE_LABEL}, the three MD5
   * rows, the four no-libdw call rows, and the two no-libdw function-label
   * literals below. Any other label, conv, safety, arity, result, or lane
   * stays a refusal. ADR 0015 v6 adds the clock row on new constants and a
   * new predicate below; the v5 text and carriers stay unchanged. ADR 0015
   * v7 adds the libc stdio putchar row the same way; earlier text and
   * carriers stay unchanged.
   */
  static final String H1_WRITE_LABEL = "ghczuwrapperZC0ZCmainZCMainZCwrite";

  /**
   * ADR 0015 v4 MD5 Fingerprint rows: exact {@code ccall unsafe static}
   * function shapes only (Init 2 args, Update 4, Final 3, all void; address
   * lanes plus one int32 length). Native behavior proven by the root 1231-row
   * differential PASS; this admits the compiled path, nothing else.
   */
  static final String MD5_INIT_LABEL = "__hsbase_MD5Init";
  static final String MD5_UPDATE_LABEL = "__hsbase_MD5Update";
  static final String MD5_FINAL_LABEL = "__hsbase_MD5Final";

  /**
   * ADR 0015 v6 clock row: the exact {@code getMonotonicNSec} foreign label.
   * The predicate below admits the compiled helper path only: {@code ccall
   * unsafe static} function with one void# state token and one WORD64
   * result. Native clock contract is pinned in the decision lease; this is
   * the admission seam, not the behavior proof.
   */
  static final String CLOCK_MONOTONIC_NSEC_LABEL = "getMonotonicNSec";

  /**
   * Goal 0031 S0 managed-span rows: the four exact {@code ccall unsafe
   * static} function labels of {@code GHC.JVM.Internal.ManagedSpan}.
   * Realm takes the void# token and returns a WORD; capture takes an
   * unlifted source plus INT offset/length and the token, returning a
   * WORD; writeback takes two WORDs, an unlifted destination, two INTs
   * and the token, returning an INT status; release takes two WORDs and
   * the token, returning an INT status. The predicates below admit only
   * these exact lanes; every other label, conv, safety, target, function
   * flag, arity, or rep stays refused (in particular the native oracle
   * {@code s0_*} labels are not admitted here).
   */
  static final String S0_REALM_LABEL = "ghcjvm_s0_realm_v1";
  static final String S0_CAPTURE_LABEL = "ghcjvm_s0_capture_v1";
  static final String S0_WRITEBACK_LABEL = "ghcjvm_s0_writeback_v1";
  static final String S0_RELEASE_LABEL = "ghcjvm_s0_release_v1";

  /**
   * Goal 0027 {@code performGC} rows: the three exact {@code foreign ccall
   * safe static} function labels of {@code GHC.Internal.System.Mem}
   * ({@code performMajorGC}, {@code performBlockingMajorGC}, {@code
   * performGC}) each taking the single void state token and returning no
   * result. Any other label, conv, safety, target, function flag, arity,
   * or result rep stays refused (in particular the {@code unsafe} and
   * non-function shapes).
   */
  static final String PERFORM_MAJOR_GC_LABEL = "performMajorGC";
  static final String PERFORM_BLOCKING_MAJOR_GC_LABEL = "performBlockingMajorGC";
  static final String PERFORM_GC_LABEL = "performGC";
  /**
   * W297 rc=3 alias row: the {@code performGC_} label observed in the
   * Pixel refusal census (1x) with the same {@code (void#) -> []} shape
   * as {@link #PERFORM_GC_LABEL}. Safety admits {@code safe} or
   * {@code unsafe} for this alias only (the trio above stays
   * {@code safe}-only); lowers to the same {@code Weak.performGc} leg.
   */
  static final String PERFORM_GC_UNDERSCORE_LABEL = "performGC_";

  /**
   * ADR 0015 v5 no-libdw disabled-profile rows: the four exact {@code ccall
   * unsafe static} function call shapes plus the two function-label
   * literals. Disabled semantics proven by the pinned-oracle evidence in
   * docs/adr/0015-allowlist-v5.json; enabled/unknown profiles, data labels,
   * unknown labels, and every other conv/safety/target stay refused.
   */
  static final String LIBDW_POOL_TAKE_LABEL = "libdwPoolTake";
  static final String LIBDW_POOL_CLEAR_LABEL = "libdwPoolClear";
  static final String LIBDW_GET_BACKTRACE_LABEL = "libdwGetBacktrace";
  static final String LIBDW_LOOKUP_LOCATION_LABEL = "libdwLookupLocation";
  static final String LIBDW_POOL_RELEASE_LABEL = "libdwPoolRelease";
  static final String LIBDW_BACKTRACE_FREE_LABEL = "backtraceFree";

  /**
   * HELLO-RTS data row: the exact {@code enabled_capabilities} data
   * label observed in pinned Hello JSTG (read as u32 at offset 0 by
   * {@code readWord32OffAddr#} in {@code eventManager} and {@code
   * ioManagerCapabilitiesChanged2}). Lowers to the calling fiber's
   * scheduler's capability-count cell address (per-scheduler,
   * write-once; no host GHC RTS symbol, no hardcoded count).
   * Expression positions only: static positions stay refused (no
   * fiber/scheduler in scope at static materialization). Every
   * other data label stays refused.
   */
  static final String ENABLED_CAPABILITIES_LABEL = "enabled_capabilities";

  /**
   * W275-s1c hex-table row: the exact {@code hs_bytestring_lower_hex_table}
   * data label (bytestring {@code c_lower_hex_table}, the address taken by
   * {@code Data.ByteString.Builder.Prim.Internal.Base16.lowerTable}). The
   * table is read-only: 512 bytes spelling {@code "00".."ff"} (two
   * lowercase hex chars per octet, high nibble first). Lowers to the same
   * static {@code Addr#} byte region as a string literal carrying those
   * bytes; every other data label stays refused.
   */
  static final String HEX_TABLE_LABEL = "hs_bytestring_lower_hex_table";

  /**
   * IPE-META-001 metadata row: the exact {@code foreign ccall safe static}
   * function shape {@code lookupIPE(addr, addr, void#) -> word8} observed
   * in pinned Hello JSTG ({@code $wlookupIPE}). Target-defined registry
   * provenance (never native info-table bytes); every other conv/safety/
   * target/label/arity/rep stays refused.
   */
  static final String IPE_LABEL = "lookupIPE";

  /**
   * HELLO-FFI iconv row: the exact {@code foreign ccall unsafe static}
   * function shape {@code localeEncoding(void#) -> addr} observed in
   * pinned Hello JSTG ({@code GHC.Internal.IO.Encoding.Iconv.
   * localeEncodingName}). Lowers to an owned read-only NATIVE codeset
   * Addr (the consumer reads with the mutable family, which refuses
   * STATIC); every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String ICONV_LOCALE_LABEL = "localeEncoding";

  /**
   * HELLO-FFI iconv rows: the exact {@code foreign ccall unsafe static}
   * function shapes {@code hs_iconv_open(addr,addr,void#) -> int64} and
   * {@code hs_iconv_close(int64,void#) -> int32} observed in pinned Hello
   * JSTG ({@code GHC.Internal.IO.Encoding.Iconv.iconvEncoding9} and the
   * close sites). Open lowers to a numeric session id (only {@code -1}
   * and positive ids cross the lane); close takes the id. Every other
   * conv/safety/target/label/arity/lane/rep stays refused.
   *
   * <p>The convert row admits the exact single pinned shape {@code
   * hs_iconv(int64,addr,addr,addr,addr,void#) -> word64} ({@code
   * iconvEncoding6}; corpus Iconv doc SHA b11a9011). Link-time only:
   * whether convert executes at runtime is decided by the run, not by
   * admission; the runtime requires F-A2-registered pointer cells
   * (ICONV-OWN-001) and refuses unregistered cells loudly.
   */
  static final String ICONV_OPEN_LABEL = "hs_iconv_open";
  static final String ICONV_CLOSE_LABEL = "hs_iconv_close";
  static final String ICONV_CONVERT_LABEL = "hs_iconv";

  /**
   * HELLO-FFI fd row: the exact {@code foreign ccall unsafe static}
   * function shape {@code __hscore_get_errno(void#) -> int32} observed
   * 22 times in pinned Hello JSTG (event manager, FD, iconv error
   * paths). Lowers to the fiber/host errno cell read; every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_ERRNO_LABEL = "__hscore_get_errno";

  /**
   * W254 timer/wakeup/errno rows: exact {@code foreign ccall unsafe
   * static} labels for the three direct RTS/base C symbols the Pixel
   * {@code temurin-jar} sweep refuses ({@code setTimerManagerControlFd}
   * 69 hits, {@code setIOManagerWakeupFd} 54 hits, {@code
   * __hscore_set_errno} 48 hits):
   * <ul>
   *   <li>{@code setTimerManagerControlFd}: the RTS event-manager
   *   control-fd setter (base {@code GHC.Internal.Event.TimerManager},
   *   {@code CInt -> IO ()}). Shape {@code (int32, void#) -> []}.</li>
   *   <li>{@code setIOManagerWakeupFd}: the RTS I/O-manager wakeup-fd
   *   setter (base {@code GHC.Internal.Event.Thread}, {@code CInt ->
   *   IO ()}). Shape {@code (int32, void#) -> []}.</li>
   *   <li>{@code __hscore_set_errno}: the base errno setter
   *   ({@code GHC.Internal.Foreign.C.Error}, {@code CInt -> IO ()},
   *   the write twin of the admitted {@link #FD_ERRNO_LABEL} read
   *   row). Shape {@code (int32, void#) -> []}.</li>
   * </ul>
   * Lowers to the synchronous {@code PosixFdOps} legs (in-process
   * atomic fd registry for the two setters, the fiber/host errno cell
   * write for the setter; no park, errno set only by the setter
   * itself). Every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String TIMER_MANAGER_CONTROL_FD_LABEL = "setTimerManagerControlFd";
  static final String IO_MANAGER_WAKEUP_FD_LABEL = "setIOManagerWakeupFd";
  static final String FD_SET_ERRNO_LABEL = "__hscore_set_errno";

  /**
   * W260 I/O-manager control-fd row: the exact {@code foreign ccall unsafe
   * static} function {@code setIOManagerControlFd} (base {@code
   * GHC.Internal.Event.Thread}, {@code CInt -> IO ()}), the control-fd
   * twin of the admitted wakeup row above (the remaining
   * {@code TimerManager.cleanup1} / {@code cleanupManager} leaf:
   * cleanup publishes {@code -1} on the timer-control, io-control, and
   * wakeup cells). Shape {@code (int32, void#) -> []}. Lowers to the
   * record-only {@code EventManagerStore.setIOManagerControlFd} leg
   * (the JVM scheduler never parks on fds; no park, errno untouched).
   * Every other conv/safety/target/label/arity/rep stays refused.
   */
  static final String IO_MANAGER_CONTROL_FD_LABEL = "setIOManagerControlFd";

  /**
   * HELLO-FFI fd row: the exact {@code foreign ccall safe static}
   * function shape {@code base_strerror_r(int32, addr, word64-lit 512,
   * void#) -> int32} from {@code GHC.Internal.Foreign.C.Error} (the
   * fixed 512-byte alloca caller beneath the errno row). Lowers to
   * the XSI strerror leg; every other conv/safety/target/label/
   * arity/rep/literal stays refused.
   */
  static final String FD_STRERROR_LABEL = "base_strerror_r";

  /**
   * HELLO-FFI fd row: the exact {@code foreign ccall unsafe static}
   * function shape {@code rtsSupportsBoundThreads(void#) -> int}
   * observed in pinned Hello JSTG (FD/event-manager bound-thread
   * queries). Lowers to the target-defined {@code 0} (no bound-task
   * machinery, D-STARTUP-BIND); every other conv/safety/target/
   * label/arity/rep stays refused.
   */
  static final String FD_BOUND_LABEL = "rtsSupportsBoundThreads";

  /**
   * HELLO-FFI fd row: the exact {@code foreign capi unsafe static}
   * function shape {@code ghczuwrapperZC23...read(int32, addr,
   * word64, void#) -> int64} observed in pinned Hello JSTG (the
   * typed {@code read(fd, buf, count)} call beneath {@code
   * FD.$wreadRawBufferPtr}; pinned {@code Internals.hs:747-748}
   * {@code capi unsafe "HsBase.h read"}). Lowers to the synchronous
   * {@code PosixFdOps.read} leg (unsafe read may block and retains
   * the capability). The safe wrapper22 shape is a DISTINCT row
   * and stays refused here; every other conv/safety/target/label/
   * arity/rep stays refused.
   */
  static final String FD_READ_UNSAFE_LABEL =
      "ghczuwrapperZC23ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread";

  /**
   * HELLO-FFI fd row: exact label for the unsafe POSIX {@code write}
   * wrapper (wrapper21). The safe twin (wrapper20) is a different
   * label and stays refused here; every other conv/safety/target/label/
   * arity/rep stays refused.
   */
  static final String FD_WRITE_UNSAFE_LABEL =
      "ghczuwrapperZC21ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite";

  /**
   * HELLO-FFI fd row: the exact {@code foreign capi safe static}
   * function shape {@code ghczuwrapperZC22...read(int32, addr,
   * word64, void#) -> int64} observed in pinned Hello JSTG (the
   * typed {@code read(fd, buf, count)} call beneath {@code
   * FD.$wreadRawBufferPtr}; pinned {@code Internals.hs} {@code capi
   * safe "HsBase.h read"}). Lowers to the suspending {@code
   * SafeIoOps.readSafe} leg (parks with capability release; the
   * worker runs the downcall; NEVER a synchronous unsafe call).
   * The unsafe wrapper23 shape is a DISTINCT row and stays refused
   * here; every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String FD_READ_SAFE_LABEL =
      "ghczuwrapperZC22ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread";

  /**
   * HELLO-FFI fd row: exact label for the safe POSIX {@code write}
   * wrapper (wrapper20), same shape as the safe read row. Lowers to
   * the suspending {@code SafeIoOps.writeSafe} leg. The unsafe
   * wrapper21 shape is a DISTINCT row and stays refused here;
   * every other conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_WRITE_SAFE_LABEL =
      "ghczuwrapperZC20ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite";

  /**
   * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
   * function shape {@code dup(int32, void#) -> int32} observed in
   * pinned Hello JSTG ({@code GHC.Internal.IO.FD}). Lowers to the
   * synchronous {@code PosixFdOps.dup} leg (syscall plus fd-table
   * alias commit under the lifecycle lock; errno on -1). Every
   * other conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_DUP_LABEL = "dup";

  /**
   * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
   * function shape {@code unlockFile(word64, void#) -> int32}
   * observed in pinned Hello JSTG ({@code GHC.Internal.IO.FD
   * $wclose}). Lowers to the synchronous {@code
   * PosixFdTable.unlockFile} leg (absent-branch constant 1,
   * errno preserved; lockFile stays unadmitted). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_UNLOCK_LABEL = "unlockFile";

  /**
   * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
   * function shape {@code close(int32, void#) -> int32} observed
   * in pinned Hello JSTG ({@code GHC.Internal.IO.FD $wclose}).
   * Lowers to the synchronous {@code PosixFdOps.close} leg
   * (really closes, fd-table close commit, errno on -1). Every
   * other conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_CLOSE_LABEL = "close";

  /**
   * ADR 0015 v7 libc stdio row: the exact {@code foreign ccall unsafe
   * static} function shape {@code putchar(int8, void#) -> int32}
   * observed in pinned cgrun015 JSTG ({@code Main.finish}: signed C
   * {@code char} promoted to C {@code int}, full C {@code int} result).
   * Lowers to the synchronous {@code LibcStdioOps.putchar} leg. Never
   * binder-name matching: only this label, conv, safety, target,
   * function flag, arity, and reps admit; every other shape stays
   * refused. The process-exit {@code fflush(NULL)} operation is
   * internal to the launcher boundary, not a user-admitted symbol.
   */
  static final String STDIO_PUTCHAR_LABEL = "putchar";

  /**
   * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
   * function shape {@code isatty(int32, void#) -> int32}
   * observed in pinned Hello JSTG ({@code GHC.Internal.IO.FD}).
   * Lowers to the synchronous {@code DeviceTty.isatty} leg (1
   * on a terminal else 0, documented errno). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_ISATTY_LABEL = "isatty";

  /**
   * HELLO-FFI fd row: exact {@code foreign capi unsafe static}
   * wrapper label {@code
   * ghczuwrapperZC19ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZClseek}
   * with shape {@code (int32, int64, int32, void#) -> int64}
   * observed in pinned Hello JSTG. Lowers to the synchronous
   * {@code PosixFdOps.lseek} leg (kernel reports EINVAL like
   * C; errno on -1). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_LSEEK_LABEL =
      "ghczuwrapperZC19ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZClseek";

  /**
   * W269 rc=3 lseek64 row: exact {@code foreign ccall unsafe static}
   * function {@code lseek64(int32, int64, int32, void#) -> int64}
   * (the 64-bit lseek handle; {@code PosixFdOps.lseek64} leg, pinned
   * by the $jvmDirect W258 shape, previously refused on the eager
   * JSTG path). Every other conv/safety/target/label/arity/rep stays
   * refused (in particular the {@code capi} lseek wrapper above is a
   * distinct label and shape).
   */
  static final String FD_LSEEK64_LABEL = "lseek64";

  /**
   * HELLO-FFI fd rows: exact {@code foreign capi unsafe static}
   * nullary {@code (void#) -> int32} shapes for the three POSIX
   * whence constants (ZC1 SET, ZC2 CUR, ZC0 END) observed in
   * pinned Hello JSTG. Lower to the synchronous {@code
   * PosixFdOps} const legs (pure, errno untouched, no park).
   * Every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String SEEK_SET_LABEL =
      "ghczuwrapperZC1ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuSET";
  static final String SEEK_CUR_LABEL =
      "ghczuwrapperZC2ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuCUR";
  static final String SEEK_END_LABEL =
      "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuEND";

  /**
   * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
   * function shape {@code __hscore_ftruncate(int32, int64,
   * void#) -> int32} observed in pinned Hello JSTG ({@code
   * $wsetSize}). Lowers to the synchronous {@code
   * PosixFdOps.ftruncate} leg (errno unless 0). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_FTRUNCATE_LABEL = "__hscore_ftruncate";

  /**
   * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
   * function shape {@code dup2(int32, int32, void#) -> int32}
   * observed in pinned Hello JSTG ({@code GHC.Internal.IO.FD}).
   * Lowers to the synchronous {@code PosixFdOps.dup2} leg
   * (mirror commit, errno on -1). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String FD_DUP2_LABEL = "dup2";

  /**
   * W250 fcntl/open rows: exact labels for the {@code setNonBlockingFD}
   * and {@code openFile} chains observed in pinned base JSTG ({@code
   * GHC.Internal.System.Posix.Internals}, {@code GHC.Internal.IO.FD}).
   * The nullary {@code __hscore_f_getfl}/{@code __hscore_f_setfl}
   * command consts and the seven {@code __hscore_o_*} open-flag consts
   * are {@code foreign ccall unsafe static} functions {@code (void#)
   * -> int32}; the fcntl wrappers are {@code foreign capi unsafe
   * static} functions {@code (int32, int32, void#) -> int32} (read,
   * ZC17) and {@code (int32, int32, int64, void#) -> int32} (write,
   * ZC16); {@code __hscore_open} is {@code foreign ccall safe} or
   * {@code interruptible static} {@code (addr, int32, word16, void#)
   * -> int32} (the CMode lane is word16 in pinned JSTG); {@code
   * lockFile} is {@code foreign ccall unsafe static}
   * {@code (word64, word64, word64, int32, void#) -> int32}; {@code
   * rts_isThreaded} is {@code foreign ccall unsafe static} {@code
   * (void#) -> int}. Lower to the synchronous {@code PosixFdOps} /
   * {@code PosixFdTable} / {@code ThreadLabelOps} legs (see Note [W250
   * Fcntl Open] in PosixFdOps). Every other conv/safety/target/label/
   * arity/rep stays refused.
   */
  static final String FCNTL_GETFL_LABEL = "__hscore_f_getfl";
  static final String FCNTL_SETFL_LABEL = "__hscore_f_setfl";
  /**
   * W269 rc=3 fcntl const rows: the remaining pinned {@code
   * __hscore_f_getfd}/{@code __hscore_f_dupfd} nullary consts, same
   * exact {@code foreign ccall unsafe static} {@code (void#) -> int32}
   * shape as {@link #FCNTL_GETFL_LABEL}, lowered through the
   * {@code PosixFdOps.fcntlGetfd}/{@code fcntlDupfd} legs (the
   * $jvmDirect pixel map already pins {@code __hscore_f_getfd}).
   */
  static final String FCNTL_GETFD_LABEL = "__hscore_f_getfd";
  static final String FCNTL_DUPFD_LABEL = "__hscore_f_dupfd";
  static final String FCNTL_READ_LABEL =
      "ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl";
  static final String FCNTL_WRITE_LABEL =
      "ghczuwrapperZC16ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl";

  /**
   * W253 OFD-lock row: exact label for the pinned {@code foreign capi
   * interruptible static} wrapper {@code
   * ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl}
   * (the sole capi import of {@code GHC.Internal.IO.Handle.Lock.LinuxOFD},
   * hence ZC0: {@code c_fcntl :: CInt -> CInt -> Ptr FLock -> IO CInt} over
   * {@code fcntl.h fcntl}, used by {@code lockImpl}/{@code unlockImpl} for
   * the {@code F_OFD_SETLK}/{@code F_OFD_SETLKW} whole-file lock and the
   * {@code F_UNLCK} release). Shape {@code (int32, int32, addr, void#)
   * -> int32} (fd, OFD command, Linux-layout {@code struct flock} storage).
   * The interruptible safety is exact: the pinned source imports it
   * interruptible (blocking {@code F_OFD_SETLKW} must stay killable), so
   * the unsafe and safe shapes stay refused. Every other label, conv,
   * safety, target, function flag, arity, or rep stays refused (in
   * particular the ZC16/ZC17 {@code Posix.Internals} fcntl wrappers are
   * different labels and the raw {@code F_OFD_*} consts are Haskell-side
   * literals, never foreign ops).
   */
  static final String FCNTL_OFD_LOCK_LABEL =
      "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl";
  static final String O_NONBLOCK_LABEL = "__hscore_o_nonblock";
  static final String O_RDONLY_LABEL = "__hscore_o_rdonly";
  static final String O_WRONLY_LABEL = "__hscore_o_wronly";
  static final String O_RDWR_LABEL = "__hscore_o_rdwr";
  static final String O_APPEND_LABEL = "__hscore_o_append";
  static final String O_CREAT_LABEL = "__hscore_o_creat";
  static final String O_NOCTTY_LABEL = "__hscore_o_noctty";
  /**
   * W268 rc=3 flag rows: the remaining pinned {@code __hscore_o_*}
   * nullary consts ({@code __hscore_o_cloexec}, {@code
   * __hscore_o_nofollow}, {@code __hscore_o_directory}), same exact
   * {@code foreign ccall unsafe static} {@code (void#) -> int32} shape
   * as {@link #O_NONBLOCK_LABEL}, values pinned per OS in {@link
   * ghcjvm.rts.PosixOpenFlags} (Darwin {@code <sys/fcntl.h>}, Linux
   * asm-generic) and lowered through the {@code PosixFdOps} const legs.
   * Every other label/conv/safety/target/function-flag/arity/rep
   * (including {@code __hscore_o_sync}/{@code __hscore_o_dsync}, which
   * no pinned import declares) stays refused.
   */
  static final String O_CLOEXEC_LABEL = "__hscore_o_cloexec";
  static final String O_NOFOLLOW_LABEL = "__hscore_o_nofollow";
  static final String O_DIRECTORY_LABEL = "__hscore_o_directory";
  static final String FD_OPEN_LABEL = "__hscore_open";
  static final String FD_LOCK_LABEL = "lockFile";
  static final String RTS_ISTHREADED_LABEL = "rts_isThreaded";

  /**
   * W283 ThreadId-query / allocation-limit rows: the five pinned
   * {@code foreign ccall unsafe static} functions of
   * {@code GHC.Internal.Conc.Sync} ({@code rts_getThreadId :: ThreadId# ->
   * CULLong}, {@code eq_thread}/{@code cmp_thread},
   * {@code rts_enableThreadAllocationLimit}/
   * {@code rts_disableThreadAllocationLimit :: ThreadId# -> IO ()}), landed
   * on the pre-plan {@link ghcjvm.rts.MallocOps} intercepts and the direct
   * {@code ThreadId} fast legs. Without these rows the reachable closures
   * of {@code showThreadId} (listThreads1's {@code print}) and
   * {@code enableAllocationLimit} (allocLimit1) die at link with rc=3
   * ({@code foreign operation ...} refusal) before any RTS leg runs.
   */
  static final String RTS_GET_THREAD_ID_LABEL = "rts_getThreadId";
  static final String EQ_THREAD_LABEL = "eq_thread";
  static final String CMP_THREAD_LABEL = "cmp_thread";
  static final String RTS_ENABLE_ALLOC_LIMIT_LABEL = "rts_enableThreadAllocationLimit";
  static final String RTS_DISABLE_ALLOC_LIMIT_LABEL = "rts_disableThreadAllocationLimit";

  /**
   * W257 open/dir const rows: the five remaining pinned {@code foreign
   * ccall unsafe static} nullary {@code (void#) -> int} functions of
   * {@code GHC.Internal.System.Posix.Internals} whose values {@link
   * ghcjvm.rts.PosixOpenFlags} pins per OS (the {@code WithFileIoOps}
   * open path consumes them: {@code openNewFile}/{@code openTempFile}
   * via {@code o_EXCL}/{@code o_BINARY}, {@code setCloseOnExec} via
   * {@code const_f_setfd}/{@code const_fd_cloexec} over the admitted
   * {@code fcntl} write wrapper). Shapes: the four {@code CInt} consts
   * {@code (void#) -> int32}; the {@code CLong} close-on-exec bit
   * {@code (void#) -> int64} (LP64: 64-bit Unix {@code long}). The
   * pinned JSTG evidence is {@code GHC.Internal.System.Posix.Internals
   * ::o_EXCL/o_TRUNC/o_BINARY/const_f_setfd/const_fd_cloexec}, {@code
   * GHC.Internal.System.IO::openBinaryTempFile5} ({@code o_EXCL} +
   * {@code o_BINARY}), {@code GHC.Internal.System.Posix.Internals::
   * setCloseOnExec}, and {@code GHC.Internal.Event.Control::newControl1}.
   * Codegen routes them through the plan path ({@code emitUserForeign}
   * into {@code MallocOps.invokeForeign}), whose pre-plan switch
   * answers all five from the same host-resolved tables without a
   * native downcall. Every other conv, safety, target, label, function
   * flag, arity, or rep stays refused.
   */
  static final String O_EXCL_LABEL = "__hscore_o_excl";
  static final String O_TRUNC_LABEL = "__hscore_o_trunc";
  static final String O_BINARY_LABEL = "__hscore_o_binary";
  static final String F_SETFD_LABEL = "__hscore_f_setfd";
  static final String FD_CLOEXEC_LABEL = "__hscore_fd_cloexec";

  /**
   * W257 dir rows: the two pinned {@code foreign ccall unsafe static}
   * path functions of {@code GHC.Internal.System.Posix.Internals} /
   * {@code GHC.Internal.System.Environment.ExecutablePath} backed by
   * {@link ghcjvm.rts.DirectoryAndProcessOps}. {@code unlink} is
   * {@code c_unlink :: CString -> IO CInt} ({@code (addr, void#) ->
   * int32}); {@code realpath} is {@code c_realpath :: CString ->
   * CString -> IO CString} ({@code (addr, addr, void#) -> addr}, the
   * caller {@code allocaBytes 1024} buffer). Pinned JSTG evidence:
   * {@code GHC.Internal.System.Posix.Internals::c_unlink} and {@code
   * GHC.Internal.System.Environment.ExecutablePath::executablePath14}.
   * No errno cell is published by these legs (pure-JDK {@code -1} /
   * {@code null} fail-closed contract); {@code link}, {@code chmod},
   * {@code access}, {@code creat}, {@code umask}, {@code mkfifo},
   * {@code utime}, {@code pipe}, {@code fork}, and {@code waitpid} have
   * no leg in {@code DirectoryAndProcessOps} and stay refused, as do
   * {@code __hscore_stat}, {@code __hscore_lstat}, and {@code
   * __hscore_st_mtime} (backed by {@code PosixTermOps}, not this lane).
   * Every other conv, safety, target, label, function flag, arity, or
   * rep stays refused.
   */
  static final String DIR_UNLINK_LABEL = "unlink";
  static final String DIR_REALPATH_LABEL = "realpath";

  /**
   * W280-s1b residual dir-path rows: the exact {@code foreign ccall unsafe
   * static} functions {@code rmdir(addr, void#) -> int32},
   * {@code rename(addr, addr, void#) -> int32},
   * {@code symlink(addr, addr, void#) -> int32},
   * {@code getcwd(addr, word64, void#) -> addr}, and
   * {@code readlink(addr, addr, word64, void#) -> int32} observed in the
   * pinned {@code unix-2.8.8.0} / {@code directory-1.3.10.0} closure JSTG
   * (ByteString variants). Lowers to the synchronous
   * {@link ghcjvm.rts.DirectoryAndProcessOps} legs ({@code rmdir},
   * {@code renamePath} no-overwrite, {@code symlinkPath},
   * {@code getcwd} + {@code writeRealpathBuffer},
   * {@code readlinkPath} + {@code writeRealpathBuffer} + strlen with a
   * fail-closed {@code -1} when the target does not fit the size lane).
   * {@code mkdir} (no mode-honoring leg) and {@code chdir} (no cwd leg)
   * stay refused, as do all safe/interruptible twins and every other
   * conv, safety, target, label, function flag, arity, or rep.
   */
  static final String DIR_RMDIR_LABEL = "rmdir";
  static final String DIR_RENAME_LABEL = "rename";
  static final String DIR_SYMLINK_LABEL = "symlink";
  static final String DIR_GETCWD_LABEL = "getcwd";
  static final String DIR_READLINK_LABEL = "readlink";

  /**
   * W257 RTS-diagnostic row: the pinned {@code foreign ccall unsafe
   * static} function {@code debugErrLn :: MutableByteArray# RealWorld
   * -> IO ()} of {@code GHC.Internal.Debug} ({@code (unlifted, void#)
   * -> []}, the NUL-terminated message built by {@code mkMBA}).
   * Lowers to the synchronous {@link
   * ghcjvm.rts.RtsErrorAndMonadOps#debugBelch2} leg (stderr message
   * line, exactly like native {@code fprintf(stderr, "%s\n", s)}).
   * The stdout twin {@code debugLn} is a distinct W269 row below
   * (its own {@code RtsErrorAndMonadOps.debugLn} stdout leg; routing
   * stdout diagnostics to this stderr leg would corrupt
   * byte-identical stdout). Every
   * other conv, safety, target, label, function flag, arity, or rep
   * stays refused.
   */
  static final String DEBUG_ERR_LN_LABEL = "debugErrLn";

  /**
   * W269 rc=3 stdout twin: the exact {@code foreign ccall unsafe
   * static} function {@code debugLn(unlifted, void#) -> []}
   * ({@code GHC.Internal.Debug.debugLn}, same MutableByteArray
   * carrier as {@link #DEBUG_ERR_LN_LABEL}). Lowers to the
   * {@code RtsErrorAndMonadOps.debugLn} stdout leg (never the stderr
   * leg, so generated stdout stays byte-identical). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String DEBUG_LN_LABEL = "debugLn";

  /**
   * W262-01 getpid row: the pinned {@code foreign ccall unsafe static}
   * function {@code getpid} of {@code GHC.Internal.System.Posix.Internals}
   * ({@code c_getpid :: IO CPid}; {@code CPid} is {@code CInt}, i.e.
   * {@code int32}, on the pinned Unix profile) with shape {@code
   * (void#) -> int32}. GHC 9.14 base declares it {@code unsafe} (never
   * {@code safe}), so the safe/interruptible twins stay refused exactly
   * like the sibling nullary consts. Lowers to the pure-JDK {@link
   * ghcjvm.rts.PosixPidOps#getpid} leg (no downcall, no errno cell, no
   * park). Every other conv, safety, target, label, function flag,
   * arity, or rep stays refused (in particular a 0-arg shape, a 64-bit
   * or float/addr result, and any non-void token).
   */
  static final String GETPID_LABEL = "getpid";

  /**
   * HELLO-FFI signal row: exact label for pinned {@code stg_sig_install}
   * (TopHandler installHandler, unsafe ccall static). Lowers to the
   * synchronous {@code PosixSignalOps.install} leg (NULL-mask path only:
   * the mask arg must be the null-addr literal). Only the exact {@code
   * (INT32, INT32, ADDR-null, VOID) -> [INT32]} shape admits; -3 maps
   * directly (no errno-cell consult); every other conv/safety/target/
   * label/arity/rep stays refused.
   */
  static final String SIG_INSTALL_LABEL = "stg_sig_install";

  /**
   * HELLO-FFI argv rows: exact labels for pinned {@code getProgArgv} /
   * {@code getFullProgArgv} ({@code RtsFlags.c}, unsafe ccall static,
   * {@code void (int *argc, char ***argv)}). Lower to the synchronous
   * {@code ProgramArgv.fillArgv} leg against the scheduler-retained
   * holder (argv0 = jar path, program args only; ordinary/full argv are
   * identical in this slice, no RTS-option parsing). Only the exact
   * {@code (ADDR, ADDR, VOID) -> []} shape admits; either output pointer
   * may be NULL (native permits it); holder/owner/lifetime failures
   * FAULT at runtime. Every other conv/safety/target/label/arity/rep
   * stays refused.
   */
  static final String GET_PROG_ARGV_LABEL = "getProgArgv";
  static final String GET_FULL_PROG_ARGV_LABEL = "getFullProgArgv";

  /**
   * PrimFloat rows: exact labels for the four pinned machine-word
   * mantissa/exponent helpers ({@code rts/StgPrimFloat.c:51-133},
   * {@code rts/include/rts/PrimFloat.h:14-19}, unsafe ccall static).
   * Pure at the Haskell level, but STG threads the {@code realWorld#}
   * state token as the last arg (verified in exported JSTG). Lower to
   * the synchronous {@code PrimFloatEncodeOps} legs
   * (first-round-then-ldexp native order; words ride {@code long},
   * results convert to bit-words). Only the exact 3-arg shapes admit:
   * {@code (WORD, INT, VOID) -> [DOUBLE]}, {@code (INT, INT, VOID) ->
   * [DOUBLE]}, {@code (WORD, INT, VOID) -> [FLOAT]}, {@code (INT, INT,
   * VOID) -> [FLOAT]}. Every other conv/safety/target/label/arity/rep
   * stays refused.
   */
  static final String FLOAT_WORD_DOUBLE_LABEL = "__word_encodeDouble";
  static final String FLOAT_INT_DOUBLE_LABEL = "__int_encodeDouble";
  static final String FLOAT_WORD_FLOAT_LABEL = "__word_encodeFloat";
  static final String FLOAT_INT_FLOAT_LABEL = "__int_encodeFloat";

  /**
   * Allocation-counter getter rows: exact labels for the two pinned
   * {@code foreign import prim} getters ({@code
   * GHC.Internal.Prim.Ext:89}, {@code
   * GHC.Internal.AllocationLimitHandler:78}). They arrive as
   * k=primcall (PrimCallConv desugars via dsPrimCall, not FCallOp).
   * Lower to the synchronous {@code AllocationCounterOps.readCurrent}
   * / {@code readOther} legs (downward bytes, zero nursery offset;
   * unresolvable other-target FAULTs). Only the exact shapes admit:
   * current {@code (VOID) -> [INT64]}, other {@code
   * (UNLIFTED-ThreadId, VOID) -> [INT64]}. Allocation LIMITS stay
   * refused scope. Every other label/unit/arity/rep stays refused.
   */
  static final String ALLOC_CURRENT_LABEL = "stg_getThreadAllocationCounterzh";
  static final String ALLOC_OTHER_LABEL = "stg_getOtherThreadAllocationCounterzh";

  /**
   * Boot-closure panic rows: exact labels for the two pinned {@code
   * foreign import prim} panics ({@code GHC.Internal.Prim.Panic}: {@code
   * stg_paniczh}, {@code stg_absentErrorzh}). They arrive as k=primcall
   * (PrimCallConv desugars via dsPrimCall, not FCallOp). Lower to the
   * synchronous {@code CStringOps.panic} / {@code absentError} legs (the
   * NUL-terminated message decodes from the ADDR lane; either leg faults
   * the fiber and returns FAULT). Only the exact shapes admit: {@code
   * (ADDR, VOID) -> []} under unit {@code ghc-internal}. Every other
   * label/unit/arity/rep stays refused (in particular {@code memcpy} and
   * {@code aToWordzh} are not admitted here).
   */
  static final String PANIC_PRIMCALL_LABEL = "stg_paniczh";
  static final String ABSENT_ERROR_PRIMCALL_LABEL = "stg_absentErrorzh";

  /**
   * W268 rc=3 synthetic-bottom row: the exact identity of
   * {@code GHC.Internal.Prim.Panic.absentSumFieldError} (the
   * strictness-generated zero-argument bottom, {@code panicError
   * "entered absent sum field!"}). When the defining module is absent
   * from the program (or binds nothing under this identity), value
   * and zero-argument call uses admit as a synthetic bottom --
   * Codegen emits the {@code ErrorBelchOps.absentSumFieldError} leg
   * inline naming no binding (raise-alias precedent) -- instead of
   * refusing the whole reachable closure at link. When the module is
   * present with the real binding, the normal path applies unchanged.
   * W273: the same identity in constructor position (ConE/ConRhs)
   * admits through {@code con()} with a synthetic zero-field
   * descriptor, lowered by the same Codegen leg. Any other
   * name/module/unit, and any application with arguments, stays
   * refused.
   */
  static final String ABSENT_SUM_MODULE = "GHC.Internal.Prim.Panic";
  static final String ABSENT_SUM_UNIT = "ghc-internal";
  static final String ABSENT_SUM_NAME = "absentSumFieldError";

  /** Exact synthetic-bottom identity test (module, unit, name). */
  static boolean isAbsentSumBottom(Ident id) {
    return id != null
        && ABSENT_SUM_NAME.equals(id.name())
        && ABSENT_SUM_MODULE.equals(id.module())
        && ABSENT_SUM_UNIT.equals(id.unit());
  }

  /**
   * W273 applicative-conditional row: the exact identities of
   * {@code GHC.Internal.Control.Monad.unless} and {@code when} (the
   * one-line {@code INLINABLE} helpers {@code unless p s = if p then
   * pure () else s} / {@code when p s = if p then s else pure ()}).
   * Their defining module is absent from both the 207-module boot
   * closure and the testsuite extra closure (every O1 use inlines, so
   * no closure producer ever materializes it), so an O0 call -- the
   * pixel {@code normal} way -- refused the whole reachable closure
   * (cgrun079) even though {@code GHC.Internal.Base} (the Applicative
   * dictionary and its {@code C:Applicative} constructor) is present.
   * When the defining module is absent, the exact saturated shape
   * {@code (dict, cond, action)} with variable dict/cond/action
   * admits: Codegen lowers it to the defining case split inline
   * (raise-alias precedent), extracting {@code pure} from the passed
   * dictionary by constructor pattern so any Applicative instance is
   * honoured. Any other name/module/unit, arity, or non-variable
   * dict/cond/action shape stays refused, and a present defining
   * module keeps the normal call path unchanged.
   */
  static final String APPLICATIVE_COND_MODULE = "GHC.Internal.Control.Monad";
  static final String APPLICATIVE_COND_UNIT = "ghc-internal";

  /** Exact applicative-conditional identity test (module, unit, name). */
  static boolean isApplicativeConditional(Ident id) {
    return id != null
        && ("binding".equals(id.entity()))
        && APPLICATIVE_COND_UNIT.equals(id.unit())
        && APPLICATIVE_COND_MODULE.equals(id.module())
        && "v".equals(id.ns())
        && id.ord() < 0
        && ("unless".equals(id.name()) || "when".equals(id.name()));
  }

  /**
   * The {@code pure} field identity of an Applicative dictionary
   * binding: the exact {@code C:Applicative} constructor binding whose
   * second field (after the Functor superclass field) is a variable.
   * Null for every other shape (fail-closed: the conditional lane
   * then keeps its legacy refusal).
   */
  Ident applicativePure(Ident dict) {
    return dict == null ? null : applicativePureOf(top(dict));
  }

  /** {@link #applicativePure} over an already-resolved top binding. */
  static Ident applicativePureOf(Top t) {
    if (t == null || t.bind() == null || !(t.bind().rhs() instanceof ConRhs conRhs)) {
      return null;
    }
    Ident con = conRhs.con();
    if (con == null
        || !"C:Applicative".equals(con.name())
        || !"GHC.Internal.Base".equals(con.module())
        || !"ghc-internal".equals(con.unit())
        || !"constructor".equals(con.entity())
        || conRhs.args().size() != 6
        || !(conRhs.args().get(1) instanceof VarArg pure)) {
      return null;
    }
    return pure.id();
  }

  /**
   * Whether a document carries both Bool constructor descriptors (the
   * synthetic conditional split cases on them; a document without them
   * keeps the legacy refusal so compile-case lookup stays total).
   */
  static boolean hasBoolConstructors(Doc doc) {
    boolean trueSeen = false;
    boolean falseSeen = false;
    for (Constructor c : doc.constructors().values()) {
      Ident id = c.id();
      if (id != null
          && "GHC.Internal.Types".equals(id.module())
          && "ghc-internal".equals(id.unit())
          && "constructor".equals(id.entity())) {
        if ("True".equals(id.name())) {
          trueSeen = true;
        } else if ("False".equals(id.name())) {
          falseSeen = true;
        }
      }
    }
    return trueSeen && falseSeen;
  }

  /**
   * Heap-closure pointer-view rows: exact labels for the two pinned {@code
   * foreign import prim} pointer views behind {@code
   * GHC.Internal.Heap.Closures} ({@code aToWordzh}, {@code
   * reallyUnsafePtrEqualityUpToTag}). They arrive as k=primcall
   * (PrimCallConv desugars via dsPrimCall, not FCallOp). Lower to the
   * synchronous {@code ClosurePtrOps.aToWordzh} / {@code
   * HeapClosureOps.areBoxesEqual} fiber legs (identity words and reference
   * identity; nothing is entered, forced, or unwrapped; non-closure
   * carriers FAULT with the {@code REFUSED} needle). Only the exact
   * shapes admit: {@code aToWordzh} is {@code (BOXED) -> [WORD]}, {@code
   * reallyUnsafePtrEqualityUpToTag} is {@code (BOXED, BOXED) -> [INT]}
   * (each BOXED lane is exactly LIFTED or UNLIFTED, mirroring the
   * admitted {@code reallyUnsafePtrEquality#} gate), under unit {@code
   * ghc-internal}. Every other label/unit/arity/rep stays refused; in
   * particular ADDR, word, float, and vector lanes refuse (no arbitrary
   * pointer casts, per INV-HEAP-005).
   */
  static final String ATO_WORD_PRIMCALL_LABEL = "aToWordzh";
  static final String PTR_EQ_UPTOTAG_PRIMCALL_LABEL = "reallyUnsafePtrEqualityUpToTag";

  /**
   * Boot-closure rint rows: exact labels for the two pinned rounding
   * helpers ({@code libraries/ghc-internal/cbits/primFloat.c}: {@code
   * rintDouble}, {@code rintFloat}, unsafe ccall static). Pure at the
   * Haskell level, but STG threads the {@code realWorld#} state token as
   * the last arg (verified in exported JSTG). Lower to the synchronous
   * {@code PrimFloatEncodeOps.rintDouble} / {@code rintFloat} legs (raw
   * biased-exponent round-half-to-even; results convert to bit-words).
   * Only the exact 2-arg shapes admit: {@code (DOUBLE, VOID) ->
   * [DOUBLE]}, {@code (FLOAT, VOID) -> [FLOAT]}. Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String RINT_DOUBLE_LABEL = "rintDouble";
  static final String RINT_FLOAT_LABEL = "rintFloat";

  /**
   * HELLO-FFI overflow row: exact label for pinned {@code
   * reportStackOverflow} ({@code rts/RtsUtils.c:191}, unsafe ccall
   * static). Lowers to the synchronous {@code
   * StackOverflowReportOps.reportOverflow} leg (stderr size line, no
   * exit: the Haskell caller exits 2). Only the exact {@code
   * (UNLIFTED-ThreadId, VOID) -> []} shape admits; every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String REPORT_STACK_OVERFLOW_LABEL = "reportStackOverflow";

  /**
   * HELLO-FFI belch row: exact label for pinned {@code errorBelch2}
   * ({@code PrelIOUtils.c:12}, unsafe ccall static). Lowers to the
   * synchronous {@code ErrorBelchOps.errorBelch2} leg (stderr message
   * line, no exit). Only the exact {@code (ADDR, ADDR, VOID) -> []}
   * shape admits; every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String ERROR_BELCH_LABEL = "errorBelch2";

  /**
   * HELLO-FFI debug row: exact label for pinned {@code debugBelch2}
   * ({@code PrelIOUtils.c}, unsafe ccall static, the
   * {@code GHC.Internal.Debug.Trace.putTraceMsg} leg). Same contract as
   * {@link #ERROR_BELCH_LABEL}: lowers to the synchronous {@code
   * ErrorBelchOps.debugBelch2} leg (stderr message line, no exit). Only
   * the exact {@code (ADDR, ADDR, VOID) -> []} shape admits; every other
   * conv, safety, target, label, arity, or rep stays refused (fail-closed
   * per INV-FFI-001..003: a trace hook never widens the FFI surface).
   */
  static final String DEBUG_BELCH_LABEL = "debugBelch2";

  /**
   * HELLO-FFI heap row: exact label for pinned {@code reportHeapOverflow}
   * ({@code rts/RtsUtils.c:204}, unsafe ccall static). Lowers to the
   * synchronous {@code HeapOverflowReportOps.reportOverflow} leg (stderr
   * report, no exit: the Haskell caller exits 251). Only the exact
   * {@code (VOID) -> []} shape admits; every other conv/safety/target/
   * label/arity/rep stays refused.
   */
  static final String REPORT_HEAP_OVERFLOW_LABEL = "reportHeapOverflow";

  /**
   * HELLO-FFI exit row: exact label for pinned {@code
   * shutdownHaskellAndExit} ({@code rts/RtsStartup.c:845}, safe ccall
   * static). Lowers to {@code RuntimeExitOps.shutdownAndExit} (publishes
   * the non-catchable request, returns {@code EXIT_REQUEST}). Only the
   * exact {@code (INT32, INT32, VOID) -> []} shape admits; every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String SHUTDOWN_EXIT_LABEL = "shutdownHaskellAndExit";

  /**
   * HELLO-FFI signal row: exact label for pinned {@code
   * shutdownHaskellAndSignal} ({@code rts/RtsStartup.c:857}, safe ccall
   * static). Lowers to {@code RuntimeExitOps.shutdownAndSignal} (same
   * control with signal terminal kind). Only the exact {@code (INT32,
   * INT32, VOID) -> []} shape admits; every other conv/safety/target/
   * label/arity/rep stays refused.
   */
  static final String SHUTDOWN_SIGNAL_LABEL = "shutdownHaskellAndSignal";

  /**
   * HELLO-FFI stable row: exact label for pinned {@code
   * hs_free_stable_ptr} (Internal/Stable.hs:81, unsafe ccall static).
   * Lowers to the synchronous {@code StablePtrOps.free} leg (no
   * park: single table release, never a downcall). Only the exact
   * {@code (ADDR, VOID) -> []} shape admits; every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String HS_FREE_STABLE_PTR_LABEL = "hs_free_stable_ptr";

  /**
   * W276-s1d StaticPtr-table rows: the exact {@code foreign ccall unsafe
   * static} labels of {@code GHC.Internal.StaticPtr}
   * ({@code hs_spt_lookup(addr, void#) -> addr}, the key-pointer lookup
   * behind {@code unsafeLookupStaticPtr}/{@code deRefStaticPtr}: miss
   * answers the null addr the Haskell null check expects, hit the
   * identity addr {@code addrToAny#} inverts; and {@code
   * hs_spt_key_count(void#) -> word64}, the table-size read). Both lower
   * through the generic {@code MallocOps.invokeForeign} bridge, whose
   * pre-plan switch already intercepts exactly these labels (no native
   * downcall). {@code hs_spt_keys} admitted by the W298 row below. Every
   * other conv/safety/target/label/arity/rep stays refused.
   */
  static final String SPT_LOOKUP_LABEL = "hs_spt_lookup";
  static final String SPT_KEY_COUNT_LABEL = "hs_spt_key_count";

  /**
   * W281-s1a insert pin: {@code hs_spt_insert(key, data)} is the native
   * RTS-internal registration entry ({@code rts/StaticPtrTable.c}), not a
   * pinned Haskell foreign import of {@code GHC.Internal.StaticPtr}
   * (which declares lookup/key_count/keys only). No foreign {@code OpE}
   * admits this label — {@link Check#sptForeign} deliberately excludes
   * it, so a foreign-shaped insert refuses at link exactly like
   * {@code hs_spt_keys}. Registration resolves through the RTS leg
   * instead: {@code StableTable.sptInsert} (bridging {@code Con}
   * referents into {@code MallocOps.registerStaticPtr}, the table the
   * admitted lookup/key_count rows read). The constant is pinned here so
   * the refusal is named, never a silent fall-through to a downcall.
   */
  static final String SPT_INSERT_LABEL = "hs_spt_insert";

  /**
   * W298 rc=3 StaticPtr-keys row: exact {@code foreign ccall unsafe
   * static} function {@code hs_spt_keys(addr, int32, void#) -> int32}
   * ({@code GHC.Internal.StaticPtr} / {@code GcStaticPointers} /
   * {@code ListStaticPointers} census shape; the RTS
   * {@code MallocOps} pre-plan intercept already fills the key array).
   */
  static final String SPT_KEYS_LABEL = "hs_spt_keys";

  /**
   * W298 rc=3 rows (see predicates in {@link Check}): exact static
   * shapes whose RTS legs already exist — {@code hs_try_putmvar}
   * ({@code stm046}/{@code conc031} census; {@code MallocOps}
   * intercept), {@code openat} / {@code mkfifo} /
   * {@code _NSGetExecutablePath} (generic FFM downcall lane),
   * bare {@code write} ({@code PosixFdOps.write} leg), fixed-arg
   * {@code printf} (generic lane), and {@code sqrt}/{@code sqrtf}
   * (pure-JDK bytecode lowering in Codegen; no {@code NativeMath}
   * leg exists). Every other conv/safety/target/label/arity/rep
   * stays refused.
   */
  static final String TRY_PUTMVAR_LABEL = "hs_try_putmvar";
  static final String OPENAT_LABEL = "openat";
  static final String MKFIFO_LABEL = "mkfifo";
  static final String NS_GET_EXECUTABLE_PATH_LABEL = "_NSGetExecutablePath";
  static final String BARE_WRITE_LABEL = "write";
  static final String PRINTF_LABEL = "printf";
  static final String SQRT_LABEL = "sqrt";
  static final String SQRTF_LABEL = "sqrtf";

  /**
   * HELLO-FFI store rows: exact labels for the pinned RTS global
   * stores (Globals.c first-winner slots, Thread.hs:259 unsafe ccall
   * Ptr -&gt; IO Ptr). Lower to the synchronous {@code
   * EventManagerStore} legs over {@code RuntimeGlobalStore} (no
   * park: table get-or-set, never a downcall). Only the exact {@code
   * (ADDR, VOID) -&gt; [ADDR]} shape admits per label; every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String EVENT_MANAGER_STORE_LABEL = "getOrSetSystemEventThreadEventManagerStore";
  static final String TIMER_MANAGER_STORE_LABEL = "getOrSetSystemTimerThreadEventManagerStore";
  static final String SIGNAL_HANDLER_STORE_LABEL = "getOrSetGHCConcSignalSignalHandlerStore";

  /**
   * IO-manager-thread store rows: exact labels for the pinned RTS
   * IO-manager-thread globals (Globals.c IO-manager-thread stores,
   * Thread.hs timerManagerThreadVar/eventManagerThreadVar unsafe ccall
   * Ptr -&gt; IO Ptr). DISTINCT native keys from the event-manager
   * stores above. Lower to the synchronous {@code
   * IOManagerThreadStore} legs over the frozen {@code
   * RuntimeGlobalStore} IO slots (no park: table get-or-set, never a
   * downcall). Only the exact {@code (ADDR, VOID) -&gt; [ADDR]} shape
   * admits per label; every other conv/safety/target/label/arity/rep
   * stays refused.
   */
  static final String EVENT_IO_MANAGER_THREAD_STORE_LABEL = "getOrSetSystemEventThreadIOManagerThreadStore";
  static final String TIMER_IO_MANAGER_THREAD_STORE_LABEL = "getOrSetSystemTimerThreadIOManagerThreadStore";

  /**
   * HELLO-FFI termios rows: exact labels for the pinned {@code
   * c_lflag} field accessors and the {@code c_cc} address (HsBase
   * termios wrappers). Lower to the synchronous {@code PosixTermOps}
   * legs (memory only, errno untouched, no park). Only the exact
   * shapes admit per label; every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String TERMIOS_LFLAG_LABEL = "__hscore_lflag";
  static final String TERMIOS_POKE_LFLAG_LABEL = "__hscore_poke_lflag";
  static final String TERMIOS_PTR_C_CC_LABEL = "__hscore_ptr_c_cc";
  static final String TERMIOS_ICANON_LABEL = "__hscore_icanon";
  static final String TERMIOS_ECHO_LABEL = "__hscore_echo";
  static final String TERMIOS_VMIN_LABEL = "__hscore_vmin";
  static final String TERMIOS_VTIME_LABEL = "__hscore_vtime";
  static final String TERMIOS_TCSANOW_LABEL = "__hscore_tcsanow";
  static final String TERMIOS_SIGTTOU_LABEL = "__hscore_sigttou";
  static final String TERMIOS_SIG_BLOCK_LABEL = "__hscore_sig_block";
  static final String TERMIOS_SIG_SETMASK_LABEL = "__hscore_sig_setmask";
  static final String TERMIOS_SIZEOF_TERMIOS_LABEL = "__hscore_sizeof_termios";
  static final String TERMIOS_SIZEOF_STAT_LABEL = "__hscore_sizeof_stat";
  static final String TERMIOS_SIZEOF_SIGSET_LABEL = "__hscore_sizeof_sigset_t";
  static final String TERMIOS_BUFSIZ_LABEL = "__hscore_bufsiz";

  /**
   * HELLO-FFI tcgetattr row: exact {@code foreign capi unsafe
   * static} wrapper label {@code
   * ghczuwrapperZC10ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcgetattr}
   * with shape {@code (int32, addr, void#) -> int32} observed in
   * pinned Hello JSTG ({@code $wtcSetAttr(ww:int32, ...)}, {@code
   * p_tios: addr}; result cased as {@code I32#}). Lowers to the
   * synchronous {@code PosixTermOps.tcgetattr} leg (full pinned
   * termios fill, errno discipline as {@code fstat}, no park).
   * Every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String TCGETATTR_WRAPPER_LABEL =
      "ghczuwrapperZC10ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcgetattr";

  /**
   * HELLO-FFI sigemptyset row: exact {@code foreign capi unsafe
   * static} wrapper label {@code
   * ghczuwrapperZC13ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigemptyset}
   * with shape {@code (addr, void#) -> int32} observed in pinned
   * Hello JSTG ({@code p_sigset: addr} in {@code $wtcSetAttr}).
   * Lowers to the synchronous {@code PosixTermOps.sigemptyset}
   * leg (full pinned set clear through libc, errno discipline
   * as {@code fstat}, no park). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String SIGEMPTYSET_WRAPPER_LABEL =
      "ghczuwrapperZC13ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigemptyset";

  /**
   * HELLO-FFI sigaddset row: exact {@code foreign capi unsafe
   * static} wrapper label {@code
   * ghczuwrapperZC12ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigaddset}
   * with shape {@code (addr, int32, void#) -> int32} observed in
   * pinned Hello JSTG ({@code p_sigset: addr}, {@code ds10:
   * int32} case-alt binder in {@code $wtcSetAttr}). Lowers to
   * the synchronous {@code PosixTermOps.sigaddset} leg (libc
   * bit set, errno discipline as {@code fstat}, no park).
   * Every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String SIGADDSET_WRAPPER_LABEL =
      "ghczuwrapperZC12ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigaddset";

  /**
   * HELLO-FFI sigprocmask row: exact {@code foreign capi unsafe
   * static} wrapper label {@code
   * ghczuwrapperZC11ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigprocmask}
   * with shape {@code (int32, addr, addr, void#) -> int32}
   * observed in pinned Hello JSTG ({@code ds11: int32}
   * case-alt binder, {@code p_sigset/p_old_sigset: addr} in
   * {@code $wtcSetAttr}). Lowers to the synchronous {@code
   * PosixTermOps.sigprocmask} leg (one libc call, errno
   * discipline as {@code fstat}, no park). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String SIGPROCMASK_WRAPPER_LABEL =
      "ghczuwrapperZC11ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigprocmask";

  /**
   * HELLO-FFI tcsetattr row: exact {@code foreign capi unsafe
   * static} wrapper label {@code
   * ghczuwrapperZC9ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcsetattr}
   * with shape {@code (int32, int32, addr, void#) -> int32}
   * observed in pinned Hello JSTG ({@code ww: int32}, {@code
   * ds13: int32} case-alt binder, {@code p_tios: addr} in
   * {@code $wtcSetAttr}). Lowers to the synchronous {@code
   * PosixTermOps.tcsetattr} leg (one libc call, errno
   * discipline as {@code fstat}, no park). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String TCSETATTR_WRAPPER_LABEL =
      "ghczuwrapperZC9ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcsetattr";

  /**
   * HELLO-FFI saved-termios rows: exact {@code foreign ccall
   * unsafe static} labels {@code __hscore_get_saved_termios}
   * with shape {@code (int32, void#) -> addr} and {@code
   * __hscore_set_saved_termios} with shape {@code (int32, addr,
   * void#) -> []} observed in pinned Hello JSTG ({@code
   * $wtcSetAttr}). Lower to the synchronous {@link
   * ghcjvm.rts.SavedTermiosStore} legs (program-lifetime
   * 3-slot store; out-of-range reads NULL and writes ignore,
   * exactly like native {@code rts/posix/TTY.c}; no park, no
   * errno). Every other conv/safety/target/label/arity/rep
   * stays refused.
   */
  static final String SAVED_TERMIOS_GET_LABEL = "__hscore_get_saved_termios";
  static final String SAVED_TERMIOS_SET_LABEL = "__hscore_set_saved_termios";

  /**
   * HELLO-FFI malloc rows: exact {@code foreign ccall unsafe
   * static} labels {@code malloc} with shape {@code (word64,
   * void#) -> addr} and {@code free} with shape {@code (addr,
   * void#) -> []} observed in pinned Hello JSTG. Lower to the
   * synchronous {@link ghcjvm.rts.MallocOps} legs
   * (host-managed owner-rooted segments; no park, no errno).
   * Every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String MALLOC_LABEL = "malloc";
  static final String FREE_LABEL = "free";

  /**
   * W252-09 pinned alloc-family rows: exact {@code foreign ccall unsafe
   * static} labels {@code calloc} with shape {@code (word64|int64,
   * word64|int64, void#) -> addr}, {@code realloc} with shape {@code (addr,
   * word64|int64, void#) -> addr}, and {@code freeHaskellFunctionPtr} with
   * shape {@code (addr, void#) -> []} observed in pinned Pixel JSTG
   * ({@code GHC.Internal.Foreign.Marshal.Alloc.$wcalloc/$wrealloc} and
   * {@code GHC.Internal.Foreign.Ptr.freeHaskellFunPtr}). The size lanes
   * accept word64 or int64 (both ride the long lane; negative int64 sizes
   * refuse at runtime). Lower to the synchronous {@link
   * ghcjvm.rts.MallocOps} {@code calloc}/{@code realloc}/
   * {@code freeHaskellFunPtr} legs (host-managed owner-rooted segments, no
   * park, no errno). Every other conv/safety/target/label/arity/rep stays
   * refused. See Note [W252-09 Pinned alloc family] in MallocOps.
   */
  static final String CALLOC_LABEL = "calloc";
  static final String REALLOC_LABEL = "realloc";
  static final String FREE_HASKELL_FUN_PTR_LABEL = "freeHaskellFunctionPtr";

  /**
   * W252-09 {@code finalizerFree} row: the exact {@code &free} function
   * label ({@code foreign import ccall unsafe "&free" finalizerFree} in
   * {@code GHC.Internal.Foreign.Marshal.Alloc}, the {@code
   * mallocForeignPtr} finalizer). Lowers to {@link
   * ghcjvm.rts.MallocOps#finalizerFreeAddress} (the libc {@code free}
   * address the existing C-finalizer leg routes to {@code free}). Every
   * other function label stays refused. See Note [W252-09 Pinned alloc
   * family] in MallocOps.
   */
  static final String FINALIZER_FREE_LABEL = "free";

  /**
   * W261 {@code createAdjustor} row: the exact {@code foreign ccall unsafe
   * static} function shape {@code (addr, addr, addr, void#) -> addr}
   * observed in pinned JSTG ({@code GHC.Internal.Ptr} {@code mkFunPtr}
   * worker: {@code makeStablePtr#} carrier, wrapper function-label literal,
   * type-string {@code Addr#}, state token; no integer cconv argument in
   * the GHC 9.14 shape). Lowers to the synchronous {@link
   * ghcjvm.rts.MallocOps#createAdjustor} leg (FFM upcall stub over the
   * stable-pointer closure; the wrapper pointer is never materialized on
   * this target). Every other conv/safety/target/label/arity/rep stays
   * refused.
   */
  static final String CREATE_ADJUSTOR_LABEL = "createAdjustor";

  /**
   * UTF8-HANDLES memmove row: the exact {@code foreign ccall unsafe
   * static} function {@code memmove} with shape {@code (addr, addr,
   * word64, void#) -> addr} observed in the pinned UTF8 closure JSTG
   * ({@code GHC.Internal.IO.Handle.Internals.$wreadTextDevice'},
   * {@code GHC.Internal.IO.Buffer.slideContents1}, and {@code
   * GHC.Internal.Event.Array.removeAt} share the one C {@code
   * memmove(dst, src, n)} declaration, destination first). Lowers to
   * the synchronous {@code ghcjvm.rts.MemMoveOps.move} leg (leased
   * spans, oversized refusal, overlap semantics, original-dst
   * identity, no park, no errno). Every other conv, safety,
   * target, label, function flag, arity, or rep stays refused; in
   * particular {@code memcpy} is not admitted by this row.
   */
  static final String MEMMOVE_LABEL = "memmove";

  /**
   * EVENT-ARRAY memcpy row: the exact {@code foreign ccall unsafe
   * static} function {@code memcpy} with shape {@code (addr|unlifted,
   * addr|unlifted, intlen, void#) -> addr} observed in the pinned
   * boot-archive
   * closure JSTG ({@code GHC.Internal.Event.Array.$wunsafeCopyFromBuffer},
   * {@code $wensureCapacity'}, {@code $wcopy'}, {@code duplicate}, and
   * {@code GHC.Internal.IO.Handle.Text.memcpy} / {@code $wbufReadNBNonEmpty}
   * / {@code $wbufReadNonEmpty} / {@code hPutBuf2} share the one C {@code
   * memcpy(dst, src, n)} declaration, destination first). Lowers to the
   * synchronous {@code ghcjvm.rts.MemMoveOps.move} leg (leased spans,
   * oversized refusal, overlap-safe copy, original-dst identity, no park,
   * no errno): {@code memmove} semantics are a sound superset of the
   * non-overlapping {@code memcpy} precondition, so the same bounds and
   * lifetime checks apply unchanged. The length lane accepts either
   * {@code word64} or {@code int64} (both ride the long lane; negative
   * {@code int64} lengths refuse at runtime). Every other conv, safety,
   * target, label, function flag, arity, or rep stays refused.
   */
  static final String MEMCPY_LABEL = "memcpy";

  /**
   * W275-s1b System.Process rows: the exact {@code foreign ccall static}
   * functions {@code getProcessExitCode}, {@code waitForProcess}, and
   * {@code terminateProcess} of the pinned {@code process-1.6.26.1}
   * {@code System.Process} module (PHANDLE = CPid = Int32#; verified in
   * the pinned package interface: {@code terminateProcess :: Int32# ->
   * State# -> (#State#, Int32#)}, {@code getProcessExitCode :: Int32# ->
   * Addr# -> State# -> (#State#, Int32#)} with the exit code written
   * through the out-pointer, {@code -1} on error and {@code 0} while
   * still running; {@code waitForProcess} carries the same out-pointer
   * twin shape). Lowers to the synchronous {@code
   * ghcjvm.rts.DirectoryAndProcessOps} legs ({@code getProcessExitCode}
   * polls, {@code waitForProcess} blocks and caches, {@code
   * terminateProcess} destroys; the emitter maps their results onto the
   * native out-pointer protocol). The {@code waitForProcess} two-arg
   * direct-return shape is admitted alongside the out-pointer shape.
   * Every other label, conv, target, function flag, arity, or rep stays
   * refused. Safety admits {@code unsafe} (the pinned declarations) and
   * {@code safe}; W297 additionally admits {@code interruptible} for
   * {@code waitForProcess} only (the pinned process-1.6.26.1 declaration
   * is {@code ccall interruptible}, the blocking wait that must stay
   * killable by {@code throwTo}; it lowers to the same synchronous leg).
   */
  static final String PROCESS_GET_EXIT_LABEL = "getProcessExitCode";
  static final String PROCESS_WAIT_LABEL = "waitForProcess";
  static final String PROCESS_TERMINATE_LABEL = "terminateProcess";

  /**
   * W297 rc=3 process rows: the exact {@code foreign ccall unsafe
   * static} function {@code runInteractiveProcess} of pinned
   * {@code process-1.6.26.1} {@code System.Process.Posix}
   * ({@code c_runInteractiveProcess :: Ptr CString -> CString -> Ptr
   * CString -> FD -> FD -> FD -> Ptr FD -> Ptr FD -> Ptr FD -> Ptr
   * CGid -> Ptr CUid -> CInt -> Ptr CString -> IO PHANDLE}; FD/CInt/
   * PHANDLE ride int32, pointers ride addr, plus the void token:
   * 14 JSTG args, {@code [int32]} result). Every {@code createProcess}
   * spawn (including {@code runInteractiveProcess}/{@code spawnProcess})
   * funnels through this C helper, so its absence refused 13 Pixel
   * tests. Lowers through the generic user-foreign leg into the
   * {@code MallocOps} pre-plan intercept (argv/env C-string arrays,
   * pipe creation for {@code -1} fds, {@code /dev/null} for {@code -2},
   * child group/user refused fail-closed). Every other conv, safety,
   * target, label, arity, or rep stays refused.
   */
  static final String RUN_INTERACTIVE_PROCESS_LABEL = "runInteractiveProcess";

  /**
   * W297 rc=3 capability row: the exact {@code foreign ccall safe
   * static} function {@code setNumCapabilities} of
   * {@code GHC.Internal.Conc.Sync} ({@code CInt -> IO ()}; shape
   * {@code (word32, void#) -> []} from the pinned JSTG
   * {@code setNumCapabilities1_sat} word32-prim case). The RTS leg
   * already exists ({@code MallocOps} pre-plan intercept, advisory
   * no-op: the JVM scheduler owns capability count); only admission
   * was missing. Every other conv, safety, target, label, arity, or
   * rep stays refused.
   */
  static final String SET_NUM_CAPABILITIES_LABEL = "setNumCapabilities";

  /**
   * W297 rc=3 sleep row: the exact {@code foreign ccall safe static}
   * (interruptible twin admitted) function {@code sleep} of pinned
   * {@code unix-2.8} {@code System.Posix.Unistd}
   * ({@code c_sleep :: CUInt -> IO CUInt}; shape {@code (word32,
   * void#) -> [word32]}, seconds in, unslept seconds out). Lowers
   * through the generic user-foreign leg into {@code MallocOps}
   * ({@code Thread.sleep} with remaining-time answer). Every other
   * conv, target, label, arity, or rep stays refused.
   */
  static final String SLEEP_LABEL = "sleep";

  /**
   * W275-s1b ByteString ASCII rows: the exact {@code foreign ccall unsafe
   * static} functions {@code _hs_bytestring_int_dec} ({@code (int32,
   * addr, void#) -> [addr]}, signed decimal), {@code
   * _hs_bytestring_long_long_int_dec} ({@code (int64, addr, void#) ->
   * [addr]}), {@code _hs_bytestring_uint_dec} ({@code (word32, addr,
   * void#) -> [addr]}, unsigned decimal), {@code _hs_bytestring_uint_hex}
   * ({@code (word32, addr, void#) -> [addr]}, lowercase hex), {@code
   * _hs_bytestring_long_long_uint_dec} and {@code
   * _hs_bytestring_long_long_uint_hex} ({@code (word64, addr, void#) ->
   * [addr]}), {@code _hs_bytestring_int_dec_padded9} ({@code (int32,
   * addr, void#) -> []}, zero-padded to width 9, W276), and {@code
   * _hs_bytestring_long_long_int_dec_padded18} ({@code (int64, addr,
   * void#) -> []}, zero-padded to width 18), observed in the pinned
   * {@code bytestring-0.12.2.0} {@code Data.ByteString.Internal.Type}
   * interface ({@code c_int_dec} and twins; value lane first, buffer
   * second). Lowers to inline {@code java.lang.Long} decimal/hex
   * conversion plus {@code Addr.writeInt8Off} buffer writes in Codegen
   * (no RTS helper exists; {@code ByteStringOps} is package-private and
   * not Loader-allowlisted). Every other label, conv, safety, target,
   * function flag, arity, or rep stays refused.
   */
  static final String ASCII_INT_DEC_LABEL = "_hs_bytestring_int_dec";
  static final String ASCII_LL_INT_DEC_LABEL = "_hs_bytestring_long_long_int_dec";
  static final String ASCII_UINT_DEC_LABEL = "_hs_bytestring_uint_dec";
  static final String ASCII_UINT_HEX_LABEL = "_hs_bytestring_uint_hex";
  static final String ASCII_LL_UINT_DEC_LABEL = "_hs_bytestring_long_long_uint_dec";
  static final String ASCII_LL_UINT_HEX_LABEL = "_hs_bytestring_long_long_uint_hex";
  static final String ASCII_LL_INT_DEC_PADDED18_LABEL =
      "_hs_bytestring_long_long_int_dec_padded18";
  static final String ASCII_INT_DEC_PADDED9_LABEL =
      "_hs_bytestring_int_dec_padded9";
  static final Set<String> ASCII_LABELS = Set.of(
      ASCII_INT_DEC_LABEL, ASCII_LL_INT_DEC_LABEL, ASCII_UINT_DEC_LABEL,
      ASCII_UINT_HEX_LABEL, ASCII_LL_UINT_DEC_LABEL, ASCII_LL_UINT_HEX_LABEL,
      ASCII_LL_INT_DEC_PADDED18_LABEL, ASCII_INT_DEC_PADDED9_LABEL);

  /**
   * W276 text rows: the exact {@code foreign ccall unsafe static}
   * functions of pinned {@code text-2.1.3} — {@code _hs_text_is_ascii}
   * ({@code (addr, addr, void#) -> word64}, ASCII-prefix length over a
   * pointer pair), {@code _hs_text_is_ascii_offset} ({@code (unlifted,
   * word64, word64, void#) -> word64}), {@code _hs_text_measure_off}
   * ({@code (unlifted, word64, word64, word64, void#) -> int64}),
   * {@code _hs_text_memchr} ({@code (unlifted, word64, word64, word8,
   * void#) -> int64}), and {@code _hs_text_reverse} ({@code (unlifted,
   * unlifted, word64, word64, void#) -> []}) — as observed in the
   * closure JSTG ({@code Data.Text.Encoding}, {@code .Internal.IsAscii},
   * {@code .Internal.Measure}, {@code .Internal.ArrayUtils},
   * {@code .Internal.Reverse} and their inlinings). Lowers to
   * bounds-checked inline loops over {@code ByteArrayOps.indexWord8} /
   * {@code writeWord8} (and {@code Addr.eqPlusCarrier} /
   * {@code Addr.readInt8Off} for the pointer pair) in Codegen. Every
   * other {@code _hs_*} name (e.g. {@code _hs_text_encode_utf8},
   * {@code _hs_text_memcmp2}, {@code _hs_text_is_valid_utf8*}), conv,
   * safety, target, function flag, arity, or rep stays refused.
   */
  static final String TEXT_IS_ASCII_LABEL = "_hs_text_is_ascii";
  static final String TEXT_IS_ASCII_OFFSET_LABEL = "_hs_text_is_ascii_offset";
  static final String TEXT_MEASURE_OFF_LABEL = "_hs_text_measure_off";
  static final String TEXT_MEMCHR_LABEL = "_hs_text_memchr";
  static final String TEXT_REVERSE_LABEL = "_hs_text_reverse";
  static final Set<String> TEXT_LABELS = Set.of(
      TEXT_IS_ASCII_LABEL, TEXT_IS_ASCII_OFFSET_LABEL, TEXT_MEASURE_OFF_LABEL,
      TEXT_MEMCHR_LABEL, TEXT_REVERSE_LABEL);

  /** Whether {@code label} names one of the five W276 text rows. */
  static boolean isTextLabel(String label) {
    return label != null && TEXT_LABELS.contains(label);
  }

  /** Whether {@code label} names one of the two W275-s1b process/ASCII rows. */
  static boolean isProcessLabel(String label) {
    return PROCESS_GET_EXIT_LABEL.equals(label) || PROCESS_WAIT_LABEL.equals(label)
        || PROCESS_TERMINATE_LABEL.equals(label);
  }

  /** Whether {@code label} names one of the eight ASCII rows (W275-s1b + W276 padded9). */
  static boolean isAsciiLabel(String label) {
    return label != null && ASCII_LABELS.contains(label);
  }

  /**
   * ENVIRONMENT getenv row: the exact {@code foreign ccall unsafe
   * static} function {@code getenv} with shape {@code (addr, void#) ->
   * addr} observed in the pinned boot-archive closure JSTG ({@code
   * GHC.Internal.System.Environment.$wlvl}, called by {@code getEnv14}).
   * Lowers to the synchronous {@code ghcjvm.rts.EnvOps.getenv} leg
   * (strict-UTF-8 NUL-terminated name; {@code nullAddr#} when unset or
   * the name is empty; fresh owned NUL-terminated read-only C string
   * when present; no park, no errno, no native profile needed). Every
   * other conv, safety, target, label, function flag, arity, or rep
   * stays refused; {@code putenv} and {@code system} stay refused
   * outright (the write rows below admit only {@code setenv} /
   * {@code __hsbase_unsetenv}).
   */
  static final String GETENV_LABEL = "getenv";

  /**
   * W260 environment write rows (T5930): the exact {@code foreign ccall
   * unsafe static} functions {@code setenv(addr, addr, int32, void#)
   * -> int32} (POSIX {@code setenv(name, value, overwrite)}; the
   * overwrite lane is CInt, i.e. int32, never word64) and {@code
   * __hsbase_unsetenv(addr, void#) -> int32} (the HsBase {@code
   * unsetenv} twin; the plain {@code unsetenv} label stays refused).
   * Lowers to the synchronous {@code ghcjvm.rts.EnvOps} guest-overlay
   * legs ({@code 0} on success, {@code -1} on an empty or {@code '='}
   * name; see EnvOps). Every other conv, safety, target, label,
   * function flag, arity, or rep stays refused (in particular a
   * word64 overwrite lane, a void result, and pointer-to-struct
   * returns all stay refused).
   */
  static final String SETENV_LABEL = "setenv";
  static final String UNSETENV_LABEL = "__hsbase_unsetenv";

  /**
   * LIBM foreign rows: the exact {@code foreign ccall unsafe static}
   * functions for the 34 frozen {@code ghcjvm.rts.NativeMath} C symbols
   * ({@code exp}, {@code expf}, {@code expm1}, {@code expm1f}, {@code
   * log}, {@code logf}, {@code log1p}, {@code log1pf}, {@code pow},
   * {@code powf}, {@code sin}, {@code sinf}, {@code cos}, {@code cosf},
   * {@code tan}, {@code tanf}, {@code asin}, {@code asinf}, {@code acos},
   * {@code acosf}, {@code atan}, {@code atanf}, {@code sinh}, {@code
   * sinhf}, {@code cosh}, {@code coshf}, {@code tanh}, {@code tanhf},
   * {@code asinh}, {@code asinhf}, {@code acosh}, {@code acoshf}, {@code
   * atanh}, {@code atanhf}), as observed live in {@code testsuite-pixel}
   * ({@code cgrun035: foreign operation cos}). Unary shapes are {@code
   * (double, void#) -> double} / {@code (float, void#) -> float};
   * {@code pow}/{@code powf} are {@code (double, double, void#) ->
   * double} / {@code (float, float, void#) -> float} (state token last,
   * threaded by STG though the helpers are pure at the Haskell level).
   * Lowers to the synchronous {@code ghcjvm.rts.NativeMath} lane
   * adapters (raw bit-transparent {@code (long) -> long} /
   * {@code (long, long) -> long} edges, no conversion): the pure
   * profile refuses loudly in the RTS (no {@code Math}/{@code
   * StrictMath} fallback) while the native profile executes real
   * {@code libm}. Every other conv, safety, target, label, function
   * flag, arity, or rep stays refused. These are FOREIGN calls, not
   * primops: no {@code Primops.spec} registration.
   */
  static final Set<String> LIBM_DOUBLE_LABELS = Set.of(
      "exp", "expm1", "log", "log1p", "pow",
      "sin", "cos", "tan", "asin", "acos", "atan",
      "sinh", "cosh", "tanh", "asinh", "acosh", "atanh");
  static final Set<String> LIBM_FLOAT_LABELS = Set.of(
      "expf", "expm1f", "logf", "log1pf", "powf",
      "sinf", "cosf", "tanf", "asinf", "acosf", "atanf",
      "sinhf", "coshf", "tanhf", "asinhf", "acoshf", "atanhf");
  static final String LIBM_POW_LABEL = "pow";
  static final String LIBM_POWF_LABEL = "powf";

  /**
   * The frozen libm C symbol named by {@code label} under either carrier,
   * or {@code null} when the label names none. The bare carrier is the C
   * symbol itself ({@code ccall} rows); the capi carrier is GHC's
   * generated wrapper symbol ({@code ghczuwrapperZC<module tokens>ZC<stem>},
   * tokens joined by {@code ZC}), whose stem is the suffix after the last
   * {@code ZC}. Only an exact frozen stem resolves: unknown stems and
   * stem-prefix spellings stay refused. Package-visible for the Codegen
   * dispatcher and emitter.
   */
  /*
   * Note [unsafeCoerce# same-lane identity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@code unsafeCoerce# :: a_levpoly -> b_levpoly} (GADT/generics Rep
   * casts in indexed-types/gadt/generics should_run programs) has no
   * Primops.Spec row: its lanes are whatever the document declares, so
   * Admission/Codegen intercept it before the Spec lookup and lower it
   * as a lane identity. Only shapes whose canonical JVM lane image is
   * unchanged by the move admit: any ref->ref pair (LIFTED/UNLIFTED/
   * BOXED/ADDR all ride the reference bank), same-rep scalar pairs
   * (narrow int/word widths keep their canonicalisation), and crosses
   * among the 64-bit word lanes (INT/WORD/INT64/WORD64, all long bits).
   * Cross-bank (ref<->word), float<->non-float, narrow-width crosses,
   * VOID, and VEC shapes refuse closed: reinterpreting bits across
   * banks is not an identity on this heap and must never miscompile.
   * Package-visible for the Codegen backstop.
   */
  static boolean unsafeCoerceLane(Rep from, Rep to) {
    if (from == null || to == null || from.isVoid() || to.isVoid()
        || from.kind() == Rep.Kind.VEC || to.kind() == Rep.Kind.VEC) {
      return false;
    }
    if (from.isRef() || to.isRef()) {
      return from.isRef() && to.isRef();
    }
    if (from.equals(to)) {
      return true;
    }
    return isWideWordLane(from) && isWideWordLane(to);
  }

  private static boolean isWideWordLane(Rep r) {
    return switch (r.kind()) {
      case INT, WORD, INT64, WORD64 -> true;
      default -> false;
    };
  }

  static String libmStem(String label) {
    if (label == null) {
      return null;
    }
    if (LIBM_DOUBLE_LABELS.contains(label) || LIBM_FLOAT_LABELS.contains(label)) {
      return label;
    }
    if (label.startsWith("ghczuwrapperZC")) {
      String stem = label.substring(label.lastIndexOf("ZC") + 2);
      if (LIBM_DOUBLE_LABELS.contains(stem) || LIBM_FLOAT_LABELS.contains(stem)) {
        return stem;
      }
    }
    return null;
  }

  /**
   * Whether {@code label} names one of the frozen libm C symbols (either
   * carrier). Package-visible for the Codegen dispatcher and the
   * {@code $jvmDirect} dedicated-label gate.
   */
  static boolean isLibmLabel(String label) {
    return libmStem(label) != null;
  }

  /**
   * The {@code NativeMath} lane method for one frozen libm C symbol, or
   * {@code null} for any other label. The double lane binds {@code
   * <stem>Double} ({@code pow} binds the {@code powerDouble} facade);
   * the float lane binds {@code <stem>Float} ({@code powf} binds {@code
   * powerFloat}). Package-visible for the Codegen emitter.
   */
  static String libmMethod(String label) {
    String stem = libmStem(label);
    if (stem == null) {
      return null;
    }
    if (LIBM_POW_LABEL.equals(stem)) {
      return "powerDouble";
    }
    if (LIBM_POWF_LABEL.equals(stem)) {
      return "powerFloat";
    }
    if (LIBM_DOUBLE_LABELS.contains(stem)) {
      return stem + "Double";
    }
    return stem.substring(0, stem.length() - 1) + "Float";
  }

  /** W298 sqrt stem: bare {@code sqrt}/{@code sqrtf} or capi wrapper. */
  static String sqrtStem(String label) {
    if (SQRT_LABEL.equals(label) || SQRTF_LABEL.equals(label)) {
      return label;
    }
    if (label != null && label.startsWith("ghczuwrapperZC")) {
      String stem = label.substring(label.lastIndexOf("ZC") + 2);
      if (SQRT_LABEL.equals(stem) || SQRTF_LABEL.equals(stem)) {
        return stem;
      }
    }
    return null;
  }

  /**
   * CSTRING strlen row: the exact {@code foreign ccall unsafe static}
   * function {@code strlen} with shape {@code (addr, void#) -> int}
   * observed in the pinned O1 export of the cstring-length fixture
   * (the {@code INLINE[0]} unfolding of {@code
   * GHC.Internal.CString.cstringLength#} exposes the boot body's
   * {@code c_strlen} foreign call) and in the boot {@code
   * GHC.Internal.CString} {@code c_strlen} body itself. The one row
   * therefore covers O0 (normal call through the linked boot body)
   * and O1 (inlined foreign op). Lowers to the synchronous {@code
   * ghcjvm.rts.CStringOps.strlen} leg (bounded NUL scan, STATIC
   * virtual terminator, NATIVE in-span NUL required, no park, no
   * errno). This is a library-intrinsic foreign row, NOT a primop:
   * the pinned {@code primops.txt.pp} carries no cstringLength row,
   * so no {@code Primops.spec} registration exists for this lane.
   * Every other conv, safety, target, label, function flag, arity, or
   * rep stays refused; in particular {@code memcpy} is not admitted
   * by this row.
   */
  static final String STRLEN_LABEL = "strlen";

  /**
   * MEMCMP row: the exact {@code foreign ccall unsafe static} function
   * {@code memcmp} with shape {@code (addr, addr, word, void#) -> int32}
   * observed in the pinned {@code bytestring} closure JSTG ({@code
   * Data.ByteString.Internal.Type.memcmp1} compares the two {@code Addr#}
   * bases with a {@code Word64} length; the default optimizer inlines that
   * leaf into {@code eq} / {@code $fEqByteString_$c/=} and the ordering
   * methods, so without this row the optimized document refuses bindings
   * the unoptimized document admits). Lowers through {@link
   * MemchrIntrinsic#emitMemcmpIfApplicable} to the synchronous {@code
   * MallocOps.memcmpCrossSpace} leg (zero pinning, zero FFI downcall).
   * The result rep stays pinned to {@code int32}: {@code word32} would
   * change the sign convention the intrinsic documents. The length lane
   * accepts any single word rep, exactly like the intrinsic's word-lane
   * read; reference and zero-width lanes stay refused. Every other conv,
   * safety, target, label, function flag, arity, or rep stays refused.
   */
  static final String MEMCMP_LABEL = "memcmp";

  /**
   * MEMCHR row: the exact {@code foreign ccall unsafe static} function
   * {@code memchr} (plus the {@code c_memchr} wrapper alias and the
   * {@code bytestring}-shimmed {@code hs_bytestring_memchr} spelling, the
   * same covered set {@link MemchrIntrinsic} lowers) with shape {@code
   * (addr, word, word, void#) -> addr} observed in the pinned {@code
   * bytestring} closure JSTG ({@code
   * Data.ByteString.Internal.Type.memchr1}). Lowers through {@link
   * MemchrIntrinsic#emitIfApplicable} to {@code MallocOps.memchrOffset}
   * (owner-preserving, no pin, no FFI downcall; {@code len == 0} answers
   * null without dereferencing, matching POSIX). The base stays
   * reference-lane and both small lanes stay word-lane, mirroring the
   * intrinsic; every other conv, safety, target, label, function flag,
   * arity, or rep stays refused.
   */
  static final Set<String> MEMCHR_LABELS = Set.of("memchr", "c_memchr", "hs_bytestring_memchr");

  // B3: shared singleton rep lists. `List.of(x)` allocates one wrapper per
  // call; these sites run per primop argument, binder, and literal, so one
  // immutable instance per shape is shared instead (equals/hashCode are
  // identical, so every comparison and verdict is unchanged).
  private static final List<Rep> ONE_LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> ONE_UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> ONE_INT = List.of(Rep.INT);
  private static final List<Rep> ONE_INT8 = List.of(Rep.INT8);
  private static final List<Rep> ONE_INT32 = List.of(Rep.INT32);
  private static final List<Rep> ONE_INT64 = List.of(Rep.INT64);
  private static final List<Rep> ONE_WORD = List.of(Rep.WORD);
  private static final List<Rep> ONE_WORD8 = List.of(Rep.WORD8);
  private static final List<Rep> ONE_WORD16 = List.of(Rep.WORD16);
  private static final List<Rep> ONE_WORD32 = List.of(Rep.WORD32);
  private static final List<Rep> ONE_WORD64 = List.of(Rep.WORD64);
  private static final List<Rep> ONE_ADDR = List.of(Rep.ADDR);
  private static final List<Rep> ONE_FLOAT = List.of(Rep.FLOAT);
  private static final List<Rep> ONE_DOUBLE = List.of(Rep.DOUBLE);
  private static final List<Rep> ONE_VOID = List.of(Rep.VOID);
  private static final List<Rep> ARGS_ADDR_WORD64 = List.of(Rep.ADDR, Rep.WORD64);
  private static final List<Rep> ARGS_UNLIFTED_WORD_INT = List.of(Rep.UNLIFTED, Rep.WORD, Rep.INT);
  private static final List<Rep> ARGS_WORD_WORD = List.of(Rep.WORD, Rep.WORD);
  private static final List<Rep> ARGS_ADDR_ADDR = List.of(Rep.ADDR, Rep.ADDR);
  private static final List<Rep> ARGS_ADDR_WORD = List.of(Rep.ADDR, Rep.WORD);

  /** Singleton per scalar rep kind, for the `scalarNamed` (number-literal) path. */
  private static final Map<Rep.Kind, List<Rep>> SINGLETONS = singletons();

  private static Map<Rep.Kind, List<Rep>> singletons() {
    Map<Rep.Kind, List<Rep>> m = new EnumMap<>(Rep.Kind.class);
    m.put(Rep.Kind.LIFTED, ONE_LIFTED);
    m.put(Rep.Kind.UNLIFTED, ONE_UNLIFTED);
    m.put(Rep.Kind.BOXED, List.of(Rep.BOXED));
    m.put(Rep.Kind.INT, ONE_INT);
    m.put(Rep.Kind.INT8, ONE_INT8);
    m.put(Rep.Kind.INT16, List.of(Rep.INT16));
    m.put(Rep.Kind.INT32, ONE_INT32);
    m.put(Rep.Kind.INT64, ONE_INT64);
    m.put(Rep.Kind.WORD, ONE_WORD);
    m.put(Rep.Kind.WORD8, ONE_WORD8);
    m.put(Rep.Kind.WORD16, ONE_WORD16);
    m.put(Rep.Kind.WORD32, ONE_WORD32);
    m.put(Rep.Kind.WORD64, ONE_WORD64);
    m.put(Rep.Kind.ADDR, ONE_ADDR);
    m.put(Rep.Kind.FLOAT, ONE_FLOAT);
    m.put(Rep.Kind.DOUBLE, ONE_DOUBLE);
    m.put(Rep.Kind.VOID, ONE_VOID);
    return Map.copyOf(m);
  }

  /**
   * Shared singleton for one rep (the `scalarNamed` number-literal path, whose
   * kind is decided at runtime). Vec shapes keep a fresh list, exactly as before.
   */
  private static List<Rep> one(Rep r) {
    List<Rep> s = SINGLETONS.get(r.kind());
    return s != null ? s : List.of(r);
  }

  /**
   * B3: `List.of(want).equals(have)` without the wrapper (termios rows run
   * per foreign op). Null, size, and element checks match
   * `ImmutableCollections.List12.equals` exactly.
   */
  private static boolean isOne(List<Rep> have, Rep want) {
    return have != null && have.size() == 1 && want.equals(have.get(0));
  }

  /**
   * FLOAT/DOUBLE-CLASSIFICATION foreign rows: the ten exact {@code
   * foreign ccall unsafe static} classifier labels pinned by the
   * float/double-classification fixtures ({@code
   * tests/e2e/fixtures/float-classification/FloatClassify.hs} declares
   * the five {@code Float -> Int} imports; {@code
   * tests/e2e/fixtures/double-classification/DoubleClassify.hs} the
   * five {@code Double -> Int} imports). Each float row admits only
   * {@code (float, void#) -> int}; each double row only {@code
   * (double, void#) -> int}. Lower to the synchronous raw-bit {@code
   * ghcjvm.rts.FloatClassifyOps} / {@code
   * ghcjvm.rts.DoubleClassifyOps} legs ({@code (long) -> long},
   * low-32-bits for float, full-64 for double; no allocation, no
   * scheduler interaction). Every other conv, safety, target,
   * label, function flag, arity, or rep stays refused. These are
   * FOREIGN calls, not primops: no Primops.spec registration.
   */
  static final String FLOAT_NAN_LABEL = "isFloatNaN";
  static final String FLOAT_INFINITE_LABEL = "isFloatInfinite";
  static final String FLOAT_DENORMAL_LABEL = "isFloatDenormalized";
  static final String FLOAT_NEGZERO_LABEL = "isFloatNegativeZero";
  static final String FLOAT_FINITE_LABEL = "isFloatFinite";
  static final String DOUBLE_NAN_LABEL = "isDoubleNaN";
  static final String DOUBLE_INFINITE_LABEL = "isDoubleInfinite";
  static final String DOUBLE_DENORMAL_LABEL = "isDoubleDenormalized";
  static final String DOUBLE_NEGZERO_LABEL = "isDoubleNegativeZero";
  static final String DOUBLE_FINITE_LABEL = "isDoubleFinite";

  /**
   * HELLO-FFI fstat row: exact {@code foreign ccall unsafe
   * static} label {@code __hscore_fstat} with shape {@code
   * (int32, addr, void#) -> int32} observed in pinned Hello
   * JSTG ({@code $wfdStat}). Lowers to the synchronous {@code
   * PosixTermOps.fstat} leg (platform-exact native symbol,
   * errno discipline on {@code -1}, no park). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String FSTAT_LABEL = "__hscore_fstat";

  /**
   * HELLO-FFI stat-field rows: exact {@code foreign ccall unsafe
   * static} labels {@code __hscore_st_dev} with shape {@code
   * (addr, void#) -> int32}, {@code __hscore_st_ino} with
   * shape {@code (addr, void#) -> word64}, and {@code
   * __hscore_st_mode} with shape {@code (addr, void#) ->
   * word16}, and {@code __hscore_st_size} with shape {@code
   * (addr, void#) -> int64}, all observed in pinned Hello JSTG. The struct
   * actual admits {@code ADDR} (the wrapper functions) or
   * {@code UNLIFTED} (the inlined worker sites, whose unlifted
   * value is an {@code Addr#} at runtime); codegen narrows with
   * a {@code checkcast} backstop, as the primop families narrow
   * their {@code UNLIFTED} array actuals. Lower to the
   * synchronous {@link ghcjvm.rts.PosixStatFieldsOps} legs
   * (st_dev/st_ino) and the {@code PosixTermOps.statMode} leg
   * (memory only, errno untouched, no park). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String ST_DEV_LABEL = "__hscore_st_dev";
  static final String ST_INO_LABEL = "__hscore_st_ino";
  static final String ST_MODE_LABEL = "__hscore_st_mode";
  static final String ST_SIZE_LABEL = "__hscore_st_size";

  /**
   * HELLO-FFI mode-test rows: exact {@code foreign capi unsafe
   * static} wrapper labels for the six POSIX file-type macros,
   * each with shape {@code (word16, void#) -> int32} observed in
   * pinned Hello JSTG. Lower to the synchronous {@link
   * ghcjvm.rts.PosixStatFieldsOps} bit-test legs (pure, errno
   * untouched, no park). Every other
   * conv/safety/target/label/arity/rep stays refused.
   */
  static final String S_ISDIR_LABEL =
      "ghczuwrapperZC5ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISDIR";
  static final String S_ISREG_LABEL =
      "ghczuwrapperZC8ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISREG";
  static final String S_ISCHR_LABEL =
      "ghczuwrapperZC7ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISCHR";
  static final String S_ISBLK_LABEL =
      "ghczuwrapperZC6ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISBLK";
  static final String S_ISFIFO_LABEL =
      "ghczuwrapperZC4ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISFIFO";
  static final String S_ISSOCK_LABEL =
      "ghczuwrapperZC3ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISSOCK";

  /**
   * HELLO-FFI fd row: the exact {@code foreign ccall} {@code
   * static} function shape {@code fdReady(int32, word8, int64,
   * word8, void#) -> int32} observed in pinned Hello JSTG (4
   * unsafe sites under read/writeRawBufferPtr(NoBlock) and
   * cwriteNonBlocking, 1 safe site under $w$cready; pinned {@code
   * FD.hs:498-499} safe and {@code :689-690} unsafe imports of
   * identical signature). Unsafe lowers synchronously (retains
   * capability); safe parks with capability release. Every other
   * conv/target/label/arity/rep stays refused; safety selects
   * the leg, never silently substitutes.
   */
  static final String FD_READY_LABEL = "fdReady";

  /**
   * w264 Pixel rows: exact pinned {@code GHC.Internal.Event.Poll}
   * {@code c_poll} ({@code poll}), {@code GHC.Internal.Event.KQueue}
   * {@code c_kqueue} ({@code kqueue}) and {@code c_kevent}
   * ({@code kevent}) foreign shapes. {@code poll} is {@code (addr,
   * word32|int32 nfds, int32 timeout, void#) -> int32} (nfds_t is
   * word32/int32 across pinned profiles; both lanes admit, every
   * other lane refuses); {@code kqueue} is {@code (void#) -> int32}
   * (a 0-arg twin also admits); {@code kevent} is {@code (int32 kqfd,
   * addr changelist, word32|int32 nchanges, addr eventlist, addr
   * timespec, void#) -> int32}. Safety safe|unsafe selects only the
   * lowering leg (both synchronous into {@code FdWaitOps}); every
   * other conv/target/function-flag/arity/rep stays refused.
   */
  static final String POLL_LABEL = "poll";
  static final String KQUEUE_LABEL = "kqueue";
  static final String KEVENT_LABEL = "kevent";

  /**
   * W270 pipe row: exact {@code foreign ccall unsafe static} function
   * {@code pipe2} (the event-manager pipe creation verb,
   * {@code (addr, int32 flags, void#) -> int32}). Lowers to the
   * synchronous {@code PosixFdOps.pipe2} leg (lazily bound pipe2 with
   * pipe fallback; fd-pair output slice, mirror commit, kernel EINVAL
   * on unknown flag bits). Every other conv/safety/target/label/
   * arity/rep stays refused (in particular the interruptible/safe
   * shapes).
   */
  static final String PIPE2_LABEL = "pipe2";

  /**
   * W297 rc=3 bare-pipe row: exact {@code foreign ccall unsafe static}
   * function {@code pipe} of {@code GHC.Internal.System.Posix.Internals}
   * ({@code c_pipe :: Ptr CInt -> IO CInt}; shape {@code (addr, void#)
   * -> int32} from the pinned JSTG). Lowers to the synchronous
   * {@code PosixFdOps.pipe} leg ({@code pipe2} with no flags). Every
   * other conv/safety/target/label/arity/rep stays refused.
   */
  static final String PIPE_LABEL = "pipe";

  /**
   * ka7 stack-clone seam (contract review 0bc928b7): exact primcall bind
   * only, {@code (stg_cloneMyStackzh, ghc-internal, [VOID] -> [UNLIFTED]}.
   * Any other label, unit, arity, or lane stays a refusal; in particular a
   * same-label site from another unit (e.g. a home-module {@code foreign
   * import prim}) is not admitted by this arm.
   */
  static final String CLONE_STACK_LABEL = "stg_cloneMyStackzh";
  static final String CLONE_STACK_UNIT = "ghc-internal";

  /**
   * HELLO-FFI setMainThread row: exact {@code foreign ccall unsafe
   * static} function label {@code rts_setMainThread} with shape
   * {@code (unlifted, void#) -> []} observed in pinned Hello JSTG
   * ({@code ipv3: unlifted} raw {@code Weak#} + {@code void#} token in
   * {@code GHC.Internal.TopHandler.runMainIO1}; empty result reps).
   * Lowers to the synchronous {@code TopHandlerOps.installMainThread}
   * leg (Weak# ThreadId root via StableTable, free-then-root replace
   * semantics, no park). Every other conv/safety/target/label/arity/
   * rep stays refused.
   */
  static final String SET_MAIN_THREAD_LABEL = "rts_setMainThread";

  /**
   * Identity of the static {@code Addr#} for one expression-level string.
   * The same bytes in one module share one address. The hex is the document
   * payload (GHC modified UTF-8), not a re-encoding and not a NUL-terminated copy.
   */
  // B3: shared hex codec (HexFormat is immutable and thread-safe; `of()` allocated per call).
  private static final HexFormat HEX = HexFormat.of();

  static String exprLiteralKey(String unit, String module, byte[] bytes) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", module);
    id.put("name", "$lit" + HEX.formatHex(bytes));
    id.put("ns", "v");
    id.put("unit", unit);
    return Json.render(id);
  }

  /** The program: globally distinct module name to document; identities keep their units. */
  private final Map<String, Doc> program;
  /** Null for the public mutable-list API; otherwise first occurrences only. */
  private final Map<String, Map<String, Object>> topIndex;
  /** OPT-12: small overlay program shadowing {@link #program}; empty when none. */
  private final Map<String, Doc> overlayProgram;
  /** OPT-12: overlay top index shadowing {@link #topIndex}; null when base is null. */
  private final Map<String, Map<String, Object>> overlayTopIndex;
  /**
   * Track C closed-world static worker index: {@code unit + "\0" + module
   * + "\0" + symbol} to the callee module's own in-class {@code $sdirect}
   * forwarder (the same entry contract as the {@code --cp} index). Empty
   * when this compilation carries no closed-world index; lookups then
   * miss and callers keep the established fallback paths.
   */
  private final Map<String, Codegen.CrossJarWorkers.Entry> closedWorkers;
  /**
   * Link-lane modules whose class bytes this compilation emits (see Note
   * [Emitted-here callees skip the stored static index] in Codegen).
   * Null on every lane without a reachable-emission plan: the legacy
   * behavior then applies unchanged. Non-null carries exactly the
   * emitted module names, so the predicate below stays total.
   */
  private final Set<String> emittedModules;

  /**
   * Per-document FE-3 sets (see Note [B3 Compiler Front-Ops Throughput]).
   * Identity-keyed: a {@link Doc} hash would traverse the document.
   */
  private final Map<Doc, Fe3> fe3Cache = Collections.synchronizedMap(new IdentityHashMap<>());

  /** The FE-3 inputs for one document: declared requires plus known-but-unsupported names. */
  private record Fe3(Set<String> requires, Set<String> unsupported) {}

  /**
   * The FE-3 sets for {@code doc}, built once per document instance.
   * Null-tolerant exactly like the per-binding construction this memo
   * replaces ({@code Set.copyOf} would reject a null entry with an
   * unchecked throw instead of the established refusal).
   */
  private Fe3 fe3For(Doc doc) {
    Fe3 hit = fe3Cache.get(doc);
    if (hit != null) {
      return hit;
    }
    Fe3 fresh =
        new Fe3(
            Collections.unmodifiableSet(new HashSet<>(doc.requires())),
            Collections.unmodifiableSet(new HashSet<>(Features.unsupportedDeclared(doc.requires()))));
    fe3Cache.put(doc, fresh);
    return fresh;
  }

  public Admission(Map<String, Doc> program) {
    this(program, false);
  }

  /** Production only: Reader has frozen the document and binding-group lists. */
  static Admission forFrozenProgram(Map<String, Doc> program) {
    return new Admission(program, true);
  }

  /**
   * Build an Admission view extending this frozen Admission with {@code overlay}
   * documents in O(|overlay|) time without re-indexing the frozen base program.
   * Only the overlay documents are indexed; lookups check the small overlay
   * first and fall back to the immutable base program/topIndex.
   */
  Admission withOverlay(Map<String, Doc> overlay) {
    Map<String, Doc> extraDocs = new HashMap<>(overlay.size() * 2 + 1);
    extraDocs.putAll(this.overlayProgram);
    extraDocs.putAll(overlay);
    Map<String, Map<String, Object>> extraIndex = null;
    if (this.topIndex != null) {
      extraIndex = new HashMap<>(this.overlayTopIndex.size() + overlay.size() * 2 + 1);
      extraIndex.putAll(this.overlayTopIndex);
      for (Map.Entry<String, Doc> entry : overlay.entrySet()) {
        Map<String, Object> bindings = new HashMap<>();
        for (Item item : entry.getValue().bindings()) {
          if (item instanceof BindGroup group) {
            for (Bind bind : group.binds()) {
              bindings.putIfAbsent(bind.binder().id().key(), bind);
            }
          } else if (item instanceof StringItem string) {
            bindings.putIfAbsent(string.binder().id().key(), string);
          }
        }
        extraIndex.put(entry.getKey(), bindings);
      }
    }
    return new Admission(
        this.program,
        this.topIndex,
        java.util.Collections.unmodifiableMap(extraDocs),
        extraIndex == null ? null : java.util.Collections.unmodifiableMap(extraIndex),
        this.closedWorkers,
        this.emittedModules);
  }

  /**
   * Track C: attach a closed-world static worker index to this admission,
   * returning a new view that shares the program and overlay. The base
   * admission is never mutated, so one frozen program can serve indexed
   * and non-indexed compilations in the same JVM.
   */
  Admission withClosedWorld(Map<String, Codegen.CrossJarWorkers.Entry> index) {
    Map<String, Codegen.CrossJarWorkers.Entry> attached =
        index == null || index.isEmpty() ? Map.of() : Map.copyOf(index);
    return new Admission(
        this.program, this.topIndex, this.overlayProgram, this.overlayTopIndex, attached,
        this.emittedModules);
  }

  /**
   * Attach the link-lane emitted-module set to this admission, returning
   * a new view that shares the program, overlay, and closed-world index
   * (see Note [Emitted-here callees skip the stored static index] in
   * Codegen). Null keeps the legacy behavior: the predicate below
   * reports every module as not emitted here. The base admission is
   * never mutated.
   */
  Admission withEmittedModules(Set<String> emitted) {
    return new Admission(
        this.program, this.topIndex, this.overlayProgram, this.overlayTopIndex,
        this.closedWorkers, emitted == null ? null : Set.copyOf(emitted));
  }

  /**
   * Whether {@code module} has its class bytes emitted by this
   * compilation (see Note [Emitted-here callees skip the stored static
   * index] in Codegen). False for a null module and whenever this
   * admission carries no emitted-module set, so lanes without a
   * reachable-emission plan keep the established resolution paths
   * byte-identically.
   */
  boolean isEmitted(String module) {
    return module != null && emittedModules != null && emittedModules.contains(module);
  }

  /**
   * Track C: resolve one cross-module callee against the closed-world
   * index, or null when this compilation carries no index or the target
   * is outside the link closure (the caller keeps the established
   * fallback path).
   */
  Codegen.CrossJarWorkers.Entry closedWorker(String unit, String module, String name) {
    if (closedWorkers.isEmpty() || unit == null || module == null || name == null) {
      return null;
    }
    return closedWorkers.get(unit + "\0" + module + "\0" + name);
  }

  /**
   * Track C: whether the defining module of a cross-module reference is
   * in this compilation's link closure (overlay-aware, same module-keyed
   * granularity as the program itself). A null unit matches any unit,
   * mirroring manifests that predate unit-qualified keys.
   */
  boolean covers(String unit, String module) {
    if (module == null) {
      return false;
    }
    Doc d = programDoc(module);
    if (d == null) {
      return false;
    }
    return unit == null || unit.equals(d.unit());
  }

  private Admission(Map<String, Doc> program, Map<String, Map<String, Object>> topIndex) {
    this.program = program;
    this.topIndex = topIndex;
    this.overlayProgram = Map.of();
    this.overlayTopIndex = topIndex == null ? null : Map.of();
    this.closedWorkers = Map.of();
    this.emittedModules = null;
  }

  private Admission(
      Map<String, Doc> program,
      Map<String, Map<String, Object>> topIndex,
      Map<String, Doc> overlayProgram,
      Map<String, Map<String, Object>> overlayTopIndex) {
    this(program, topIndex, overlayProgram, overlayTopIndex, Map.of(), null);
  }

  private Admission(
      Map<String, Doc> program,
      Map<String, Map<String, Object>> topIndex,
      Map<String, Doc> overlayProgram,
      Map<String, Map<String, Object>> overlayTopIndex,
      Map<String, Codegen.CrossJarWorkers.Entry> closedWorkers) {
    this(program, topIndex, overlayProgram, overlayTopIndex, closedWorkers, null);
  }

  private Admission(
      Map<String, Doc> program,
      Map<String, Map<String, Object>> topIndex,
      Map<String, Doc> overlayProgram,
      Map<String, Map<String, Object>> overlayTopIndex,
      Map<String, Codegen.CrossJarWorkers.Entry> closedWorkers,
      Set<String> emittedModules) {
    this.program = program;
    this.topIndex = topIndex;
    this.overlayProgram = overlayProgram;
    this.overlayTopIndex = overlayTopIndex;
    this.closedWorkers = closedWorkers;
    this.emittedModules = emittedModules;
  }

  /**
   * Package seam for the raise-alias intrinsic (see Note [Prim.Exception
   * raise aliases] in ExceptionFamily): whether the named module is in
   * this program.
   */
  boolean hasModule(String module) {
    return programDoc(module) != null;
  }

  /**
   * W268: the descriptor for a constructor defined in a sibling
   * program module, resolved through that module's own document
   * (overlay-first, unit-checked), or null when no program document
   * describes it. Package seam for Codegen's allocate path, which
   * mirrors the Admission {@code con()} fallback for knot
   * constructors a workers-only document does not carry.
   */
  Constructor siblingConstructor(Ident id) {
    if (id == null || id.module() == null) {
      return null;
    }
    Doc owner = programDoc(id.module());
    if (owner == null || !owner.unit().equals(id.unit())) {
      return null;
    }
    return owner.constructors().get(id.key());
  }

  /**
   * W268: sibling-descriptor fallback by canonical identity key
   * (overlay-first), for Codegen's manifest emission, which iterates
   * constructor keys after emission. The key embeds unit and module,
   * so a hit in any program document is the owning descriptor.
   */
  Constructor siblingConstructorByKey(String key) {
    for (Doc d : overlayProgram.values()) {
      Constructor c = d.constructors().get(key);
      if (c != null) {
        return c;
      }
    }
    for (Doc d : program.values()) {
      Constructor c = d.constructors().get(key);
      if (c != null) {
        return c;
      }
    }
    return null;
  }

  /** OPT-12: overlay-first program lookup (overlay shadows base on same key). */
  private Doc programDoc(String module) {
    Doc d = overlayProgram.get(module);
    if (d != null) {
      return d;
    }
    // When the overlay defines the module key its doc shadows the base;
    // a null overlay miss falls back to the base program.
    if (overlayProgram.containsKey(module)) {
      return null;
    }
    return program.get(module);
  }

  private Admission(Map<String, Doc> program, boolean frozen) {
    this.program = Map.copyOf(program);
    this.closedWorkers = Map.of();
    this.emittedModules = null;
    if (!frozen) {
      topIndex = null;
      overlayProgram = Map.of();
      overlayTopIndex = null;
      return;
    }
    Map<String, Map<String, Object>> index = new HashMap<>();
    for (Map.Entry<String, Doc> entry : this.program.entrySet()) {
      Map<String, Object> bindings = new HashMap<>();
      for (Item item : entry.getValue().bindings()) {
        if (item instanceof BindGroup group) {
          for (Bind bind : group.binds()) {
            bindings.putIfAbsent(bind.binder().id().key(), bind);
          }
        } else if (item instanceof StringItem string) {
          bindings.putIfAbsent(string.binder().id().key(), string);
        }
      }
      // Use the supplied program key, which need not equal Doc.module().
      index.put(entry.getKey(), bindings);
    }
    topIndex = index;
    overlayProgram = Map.of();
    overlayTopIndex = Map.of();
  }

  /** A binding's verdict. {@code refusal} is null when admitted. */
  public record Verdict(Ident id, String refusal, Set<String> refs) {}

  /** What a top-level identity of the program is. */
  enum TopKind { FUNCTION, STATIC_CON, THUNK, ADDR, OTHER }

  record Top(TopKind kind, int arity, Doc doc, Bind bind) {}

  /** A top-level or let-bound thunk/CAF: empty args, updatable or single-entry. */
  static boolean isThunkShape(Closure c) {
    return c.args().isEmpty()
        && (c.update().equals("updatable") || c.update().equals("single-entry"));
  }

  /*
   * Note [Pure constructor knots]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A recursive {@code let} whose every right-hand side is a {@code ConRhs}
   * is a pure Haskell knot (infinite lists, cyclic data: {@code repeat x =
   * let xs = x : xs in xs}): constructor arguments are only literals and
   * variables, and every argument is still vetted member-by-member below
   * ({@code arg} rejects unbound locals, unknown program bindings, and
   * non-scheduler static labels; {@code lit} rejects labels outright
   * unless user FFI is enabled). The flag contributes no further
   * information about such a group, so the group admits without it.
   *
   * A recursive group that MIXES constructors with closures, thunks, or
   * function values keeps the legacy gate: those shapes can smuggle
   * arbitrary user-FFI payloads through captured environments, so they
   * still require {@code ghcjvm.allowUserFfi} (see the preserved refusal
   * below). Codegen lowers an admitted pure knot with a link-holder plus
   * a release-store publish (see {@code emitLetInline} in Codegen and
   * {@code Thunk.publish}), so publication is JMM-safe (INV-RTS-004) and
   * the Java stack never carries unique live Haskell state (INV-STACK):
   * readers observe the knot only through acquire reads.
   */
  /** True when every binding of the group is a constructor allocation. */
  static boolean pureConKnot(LetE let) {
    for (Bind b : let.binds()) {
      if (!(b.rhs() instanceof ConRhs)) {
        return false;
      }
    }
    return !let.binds().isEmpty();
  }

  /**
   * Classify an identity against one declaring document (Goal 0028
   * packaging): exact identity-key match over that doc's OWN bindings,
   * regardless of the identity's module field. GHC's root-main binder
   * ({@code :Main.main}) lives in the {@code Main} doc while its
   * identity module is {@code :Main}, so the program-wide lookup by
   * identity module misses it and misclassifies the root. The manifest
   * loop (own bindings only) uses this; cross-identity codegen paths
   * keep {@link #top}.
   */
  Top topIn(Doc doc, Ident id) {
    if (doc == null || id == null) {
      return null;
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().equals(id.key())) {
            return classify(doc, b);
          }
        }
      } else if (item instanceof StringItem s && s.binder().id().key().equals(id.key())) {
        return new Top(TopKind.ADDR, 0, doc, null);
      }
    }
    return null;
  }

  /** Look up a top-level binding of the program by identity. */
  Top top(Ident id) {
    if (id.module() == null) {
      return null;
    }
    // OPT-12: overlay shadows base on the same module key.
    if (!overlayProgram.isEmpty() && overlayProgram.containsKey(id.module())) {
      Doc od = overlayProgram.get(id.module());
      if (od == null || !od.unit().equals(id.unit())) {
        return null;
      }
      if (topIndex != null) {
        Map<String, Object> om = overlayTopIndex.get(id.module());
        Object first = om == null ? null : om.get(id.key());
        if (first instanceof Bind bind) {
          return classify(od, bind);
        }
        return first instanceof StringItem ? new Top(TopKind.ADDR, 0, od, null) : null;
      }
      for (Item item : od.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            if (b.binder().id().key().equals(id.key())) {
              return classify(od, b);
            }
          }
        } else if (item instanceof StringItem s && s.binder().id().key().equals(id.key())) {
          return new Top(TopKind.ADDR, 0, od, null);
        }
      }
      return null;
    }
    Doc d = programDoc(id.module());
    if (d == null || !d.unit().equals(id.unit())) {
      return null;
    }
    if (topIndex != null) {
      Map<String, Object> baseMap = topIndex.get(id.module());
      Object first = baseMap == null ? null : baseMap.get(id.key());
      if (first instanceof Bind bind) {
        return classify(d, bind);
      }
      return first instanceof StringItem ? new Top(TopKind.ADDR, 0, d, null) : null;
    }
    for (Item item : d.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().equals(id.key())) {
            return classify(d, b);
          }
        }
      } else if (item instanceof StringItem s && s.binder().id().key().equals(id.key())) {
        return new Top(TopKind.ADDR, 0, d, null);
      }
    }
    return null;
  }

  /** Preserve lookup-time classification, including malformed-RHS behavior. */
  static Top classify(Doc doc, Bind bind) {
    if (bind.rhs() instanceof Closure closure && isThunkShape(closure)) {
      return new Top(TopKind.THUNK, 0, doc, bind);
    }
    if (bind.rhs() instanceof Closure closure && closure.update().equals("reentrant") && !closure.args().isEmpty()) {
      return new Top(TopKind.FUNCTION, closure.args().size(), doc, bind);
    }
    if (bind.rhs() instanceof ConRhs) {
      return new Top(TopKind.STATIC_CON, 0, doc, bind);
    }
    return new Top(TopKind.OTHER, 0, doc, bind);
  }

  public Verdict admit(Doc doc, Item item) {
    if (item instanceof StringItem s) {
      List<Rep> reps = s.binder().reps();
      if (reps.size() != 1 || reps.get(0).kind() != Rep.Kind.ADDR) {
        return new Verdict(
            s.binder().id(),
            "top-level string literal must have representation addr",
            Set.of());
      }
      return new Verdict(s.binder().id(), null, Set.of());
    }
    throw new IllegalArgumentException("admit a BindGroup through admitBind");
  }

  /*
   * Note [B3 Compiler Front-Ops Throughput]
   *
   * <p>Admission runs once per binding over the whole program, so
   * per-binding fixed costs multiply by the binding count while
   * per-node costs multiply by the AST size. This slice removes the
   * repetition without touching any verdict, diagnostic, or refusal
   * order (no flag, no benchmark, symbol, or constant recognition;
   * every binding and every node takes the same path):
   *
   * <ul>
   *   <li>FE-3 sets ({@link Features#unsupportedDeclared} plus the
   *       declared-requires set {@link Check#needFeature} probes) depend
   *       only on the document, so they are built once per document
   *       instance ({@link #fe3For}) instead of once per binding. The
   *       cache is keyed by identity (never {@code equals}: hashing a
   *       {@link Doc} would traverse the whole document per lookup) and
   *       synchronized for the parallel module pipeline; entries are
   *       tiny (two small sets per document) and the owning
   *       {@link Admission} already retains every program document, so
   *       nothing new is retained. Copies stay null-tolerant exactly
   *       like the per-binding construction they replace.
   *   <li>The {@code ghcjvm.allowUserFfi} system property is read once
   *       per {@link Check} (per binding) instead of once per literal,
   *       static label, and recursive constructor group. Tests retune
   *       the property between compiles, and every binding re-reads it,
   *       so grant changes stay live; only mid-binding retunes (which
   *       no caller performs) could observe the snapshot.
   *   <li>Scope installs ({@code putScope}, {@code putLocalReps},
   *       {@code putJoinArity}) read the previous value with one
   *       {@code get} instead of {@code containsKey} plus {@code get}.
   *       Stored values are never null (a {@code Local} lane, a binder
   *       rep list, an autoboxed arity), and no other code probes these
   *       maps with {@code containsKey}, so the single lookup decides
   *       identically.
   *   <li>The primop and multi-case lanes hoist the repeated
   *       {@code op}/{@code name}/{@code resultReps}/{@code args} and
   *       {@code altType} reads out of the per-node checks, and resolve
   *       the primop {@code Spec} with one {@code specOrNull} instead
   *       of a {@code supported} probe plus a {@code spec} lookup (same
   *       membership, same refusal text; the unchecked throw the old
   *       second lookup could raise is unreachable once the probe
   *       passed).
   *   <li>Scope rollback logs are pre-sized from the bind counts they
   *       will hold, and the admitted {@code vec} message plus the hex
   *       literal diagnostic are outlined into cold helpers, so the
   *       success path pays one supported-set probe and no message
   *       formatting.
   * </ul>
   */
  public Verdict admitBind(Doc doc, Bind bind) {
    // W17-1: model-level re-check of the 2.3-draft optimization facts (the
    // reader already enforced the same contract on raw JSON; see
    // ImportDirectLowering.checkOptFacts). Malformed facts refuse the
    // binding instead of compiling it.
    String optRefusal = ImportDirectLowering.checkOptFacts(doc, bind);
    if (optRefusal != null) {
      // Same contract as check-time refusals (see Note [Refused bindings
      // keep observable body references] below): the binding is still
      // emitted as a stub the reachability walk traverses, so the verdict
      // keeps every observable body reference instead of pruning live
      // dependencies. This fires before checking collects anything, so
      // without the union its verdict would always be empty.
      return new Verdict(bind.binder().id(), optRefusal, refusedRefs(bind, Set.of()));
    }
    // FE-3: the per-document sets drive per-binding decisions via
    // needFeature (see Note [B3 Compiler Front-Ops Throughput]).
    Check c = new Check(doc, bind.binder().id(), fe3For(doc));
    try {
      c.reps(bind.binder().reps(), "binder");
      switch (bind.rhs()) {
        case Closure cl -> {
          if (isThunkShape(cl)) {
            c.ccs(cl.ccs());
            c.resultCapacity(cl.typeReps());
            c.known = LocalFunctions.of(cl.body());
            c.expr(cl.body(), new HashMap<>());
            c.heapThunkResult(cl);
            c.results(cl.body(), cl.typeReps());
            break;
          }
          if (!cl.update().equals("reentrant")) {
            c.refuse("top-level closure is " + cl.update() + " (a thunk or CAF)");
          }
          if (cl.args().isEmpty()) {
            // Re-entrant with empty args: a function value (N02), not a CAF.
            c.refuse("top-level closure has no arguments (a function value or CAF)");
          }
          c.ccs(cl.ccs());
          Map<String, Local> env = new HashMap<>();
          int words = 0;
          int refs = 0;
          for (Binder a : cl.args()) {
            c.reps(a.reps(), "argument");
            env.put(a.id().key(), Local.VALUE);
            c.localReps.put(a.id().key(), a.reps());
            for (Rep r : a.reps()) {
              if (r.isRef()) {
                refs++;
              } else {
                words++;
              }
            }
          }
          if (words > Abi.ADMITTED_LANE_CAPACITY || refs > Abi.ADMITTED_LANE_CAPACITY) {
            // See Note [Frozen admitted-lane capacity] in Abi.
            c.refuse("more arguments than registers (" + Abi.ADMITTED_LANE_CAPACITY + " per lane)");
          }
          c.resultCapacity(cl.typeReps());
          c.known = LocalFunctions.of(cl.body());
          c.expr(cl.body(), env);
          c.results(cl.body(), cl.typeReps());
        }
        case ConRhs con -> {
          c.ccs(con.ccs());
          if (!con.ticks().isEmpty()) {
            c.needFeature("ticks", "ticks");
          }
          Constructor constructor = c.con(con.con());
          for (Arg a : con.args()) {
            c.staticArg(a);
          }
          c.boxedConstructorArgs(constructor, con.args());
        }
      }
    } catch (Refusal r) {
      // See Note [Refused bindings keep observable body references] below.
      return new Verdict(bind.binder().id(), r.getMessage(), refusedRefs(bind, c.refs));
    }
    return new Verdict(bind.binder().id(), null, Set.copyOf(c.refs));
  }

  /**
   * Note [Refused verdicts share one defined-key universe]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A refused verdict keeps the binding's observable body references
   * that resolve to a program binder (see Note [Refused bindings keep
   * observable body references] below). The defined-key universe never
   * changes under a frozen Admission: the top indexes built by the
   * frozen constructor and {@link #withOverlay} already carry exactly
   * the binder keys the legacy whole-program scan collected (group
   * binds plus string items, deduplicated), so every verdict shares
   * one cached snapshot instead of rescanning all ~207 boot-closure
   * documents per refusal. The mutable-list API ({@code topIndex}
   * null) keeps the legacy scan verbatim. The snapshot is immutable
   * ({@code Set.copyOf}) and published once under a volatile read
   * with a synchronized fill, so verdicts computed on the parallel
   * module-emission pool observe one identical universe and verdicts
   * stay byte-identical to the rescan.
   */
  private volatile Set<String> definedKeysCache;

  /**
   * Every binder key the program defines. See Note [Refused verdicts
   * share one defined-key universe].
   */
  private Set<String> definedKeys() {
    Set<String> hit = definedKeysCache;
    if (hit != null) {
      return hit;
    }
    synchronized (this) {
      hit = definedKeysCache;
      if (hit == null) {
        hit = computeDefinedKeys();
        definedKeysCache = hit;
      }
      return hit;
    }
  }

  /**
   * The cached defined-key universe for frozen and overlay views.
   * Only consulted when {@code topIndex} is non-null; the
   * mutable-list API ({@code topIndex} null) rescans every verdict
   * exactly like the legacy code. See Note [Refused verdicts share
   * one defined-key universe].
   */
  private Set<String> computeDefinedKeys() {
    // Frozen and overlay paths: mirror the top-index universe, group
    // binds plus string items, exactly like the legacy scan below.
    Set<String> out = new LinkedHashSet<>();
    for (Map<String, Object> bindings : topIndex.values()) {
      out.addAll(bindings.keySet());
    }
    if (overlayTopIndex != null) {
      for (Map<String, Object> bindings : overlayTopIndex.values()) {
        out.addAll(bindings.keySet());
      }
    }
    return Set.copyOf(out);
  }

  /**
   * The legacy whole-program scan for the mutable-list API, unchanged:
   * every verdict rescans, never cached. See Note [Refused verdicts
   * share one defined-key universe].
   */
  private Set<String> legacyDefinedKeys() {
    Set<String> defined = new LinkedHashSet<>();
    // B3: two direct passes instead of a per-call List.of(program,
    // overlayProgram) wrapper (the wrapper allocated on every rescan).
    addDefinedKeys(defined, program);
    addDefinedKeys(defined, overlayProgram);
    return Set.copyOf(defined);
  }

  private static void addDefinedKeys(Set<String> defined, Map<String, Doc> docs) {
    for (Doc d : docs.values()) {
      if (d == null || d.bindings() == null) {
        continue;
      }
      for (Item item : d.bindings()) {
        // Mirror the top-index universe: group binds plus string
        // items both name program binders the walk can retain.
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            if (b.binder() != null && b.binder().id() != null) {
              defined.add(b.binder().id().key());
            }
          }
        } else if (item instanceof StringItem s) {
          if (s.binder() != null && s.binder().id() != null) {
            defined.add(s.binder().id().key());
          }
        }
      }
    }
  }

  /**
   * Note [Refused bindings keep observable body references]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A refused binding is still emitted (as a manifest-recorded stub the
   * main loop retries around; see Note [Refused bindings stay reachable]
   * in Main), so its verdict references must cover every body reference
   * the program can observe: the link-lane reachability walk retains
   * exactly the referenced binders, and a pruned document missing one
   * fails JstgVerify capture checking. Checking collects references as
   * it goes, so any refusal -- a missing module ("value/call X ... not
   * in the program"), a missing binding, a tick, an arity mismatch --
   * used to truncate the verdict to whatever was visited before the
   * throw. The walk then lost the unvisited edges and pruned live
   * dependencies (a top-level closure kept while its callee was dropped,
   * e.g. Main.main1 surviving without Main.main2, and the th/ splice
   * closures hanging off them).
   *
   * Generalizes Note [Tick refusals keep body references] (which keeps
   * checking through the tick body so a nested refusal refines the
   * message; that behavior is unchanged): on every check-time refusal
   * the verdict unions the checked references with the binding's
   * syntactic body references that resolve to a program binder. The
   * pre-check facts refusal above joins the same union (it fires before
   * checking collects anything, so its checked set is always empty).
   * Keys with no binder anywhere in the program stay out, so "program
   * binding X not found" still carries no refs and dangling input
   * never resolves to a silent edge. Admitted verdicts are untouched.
   */
  private Set<String> refusedRefs(Bind bind, Set<String> checked) {
    Set<String> out = new LinkedHashSet<>(checked);
    // See Note [Refused verdicts share one defined-key universe].
    Set<String> defined = topIndex != null ? definedKeys() : legacyDefinedKeys();
    for (String key : bodyKeys(bind.rhs())) {
      if (defined.contains(key)) {
        out.add(key);
      }
    }
    return Set.copyOf(out);
  }

  /**
   * Every non-local identity key the right-hand side can observe,
   * syntactically. Scope is ignored on purpose: callers intersect
   * with the binders the program actually defines, so the set can
   * only name real program edges, never more.
   */
  private static Set<String> bodyKeys(Rhs rhs) {
    Set<String> out = new LinkedHashSet<>();
    if (rhs instanceof Closure c) {
      for (Ident f : c.free()) {
        noteKey(out, f);
      }
      exprKeys(c.body(), out);
    } else if (rhs instanceof ConRhs cr) {
      argKeys(cr.args(), out);
    }
    return out;
  }

  private static void exprKeys(Expr e, Set<String> out) {
    if (e instanceof App a) {
      noteKey(out, a.fun());
      argKeys(a.args(), out);
    } else if (e instanceof ConE c) {
      argKeys(c.args(), out);
    } else if (e instanceof OpE o) {
      argKeys(o.args(), out);
    } else if (e instanceof LitE) {
      // No variable references.
    } else if (e instanceof CaseE c) {
      exprKeys(c.scrut(), out);
      for (Alt alt : c.alts()) {
        exprKeys(alt.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          for (Ident f : c.free()) {
            noteKey(out, f);
          }
          exprKeys(c.body(), out);
        } else if (b.rhs() instanceof ConRhs cr) {
          argKeys(cr.args(), out);
        }
      }
      exprKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      exprKeys(t.body(), out);
    }
  }

  private static void argKeys(List<Arg> args, Set<String> out) {
    for (Arg a : args) {
      if (a instanceof VarArg v) {
        noteKey(out, v.id());
      }
    }
  }

  private static void noteKey(Set<String> out, Ident id) {
    if (id != null && !id.isLocal()) {
      out.add(id.key());
    }
  }

  enum Local { VALUE, CON_VALUE, JOIN, FUNCTION, THUNK, FUN_VALUE }

  /** A let-bound re-entrant closure that escapes as a heap function/PAP. */
  static boolean isFunValueShape(Closure c) {
    return c.update().equals("reentrant") && !c.args().isEmpty();
  }

  /**
   * Documents that contradict each other: a known call passes arguments whose
   * representations differ from the callee's binders, or its callee returns
   * representations its continuation does not take, as a caller's document
   * built against an older version of the callee's module does (Goal 0022
   * finding F2; Goal 0005 review round A, finding 9); or a constructor of
   * another module of the program is described otherwise than that module
   * describes it (Goal 0005 governor finding G2). Not a binding's refusal: the
   * compiler refuses the program.
   */
  public static final class Inconsistent extends RuntimeException {
    @java.io.Serial private static final long serialVersionUID = 1L;

    Inconsistent(String message) {
      super(message, null, false, false);
    }
  }

  private static final class Refusal extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    Refusal(String message) {
      super(message, null, false, false);
    }
  }

  private final class Check {
    final Doc doc;
    /** The top-level binding being admitted. */
    final Ident binding;
    /**
     * Result of {@link Features#unsupportedDeclared(List)} for this document,
     * shared across the document's bindings (see Note
     * [B3 Compiler Front-Ops Throughput]).
     * FE-3: drives {@link #needFeature} so known-but-unsupported constructs
     * refuse per binding (ADR 0012 §8).
     */
    final Set<String> declaredUnsupported;
    final Set<String> requires;
    /** Per-binding snapshot of {@code ghcjvm.allowUserFfi} (see Note [B3 Compiler Front-Ops Throughput]). */
    final boolean allowUserFfi;
    final Set<String> refs = new LinkedHashSet<>();
    final Map<String, Integer> joinArity = new HashMap<>();
    final Map<String, List<Rep>> localReps = new HashMap<>();
    LocalFunctions known = LocalFunctions.NONE;

    /**
     * Rollback log entry for the mutable scope maps (avoids O(D^2) copies).
     * D-152: every per-scope map ({@code env}, {@code localReps},
     * {@code joinArity}) records its previous value here, so exiting an
     * inner scope restores the exact outer bindings, reps, and join arities
     * (removing keys that were absent in the outer scope).
     */
    private record ScopeUndo(Kind kind, String key, Local prevEnv, boolean hadEnv,
        List<Rep> prevReps, boolean hadReps, Integer prevArity, boolean hadArity) {
      enum Kind { ENV, REPS, ARITY }
    }

    private void putScope(Map<String, Local> env, List<ScopeUndo> log, String key, Local val) {
      // B3: one get instead of containsKey plus get (see Note
      // [B3 Compiler Front-Ops Throughput]); lanes are never null.
      Local prev = env.get(key);
      log.add(new ScopeUndo(ScopeUndo.Kind.ENV, key, prev, prev != null, null, false, null, false));
      env.put(key, val);
    }

    private void putLocalReps(List<ScopeUndo> log, String key, List<Rep> reps) {
      // B3: one get instead of containsKey plus get (see Note
      // [B3 Compiler Front-Ops Throughput]); no map probe besides this
      // install distinguishes a stored null from an absent key, so the
      // single lookup decides identically.
      List<Rep> prev = localReps.get(key);
      boolean had = prev != null || localReps.containsKey(key);
      log.add(new ScopeUndo(ScopeUndo.Kind.REPS, key, null, false, prev, had, null, false));
      localReps.put(key, reps);
    }

    private void putJoinArity(List<ScopeUndo> log, String key, int arity) {
      // B3: one get instead of containsKey plus get (see Note
      // [B3 Compiler Front-Ops Throughput]); arities are never null.
      Integer prev = joinArity.get(key);
      log.add(new ScopeUndo(ScopeUndo.Kind.ARITY, key, null, false, null, false, prev, prev != null));
      joinArity.put(key, arity);
    }

    private void rollbackScope(Map<String, Local> env, List<ScopeUndo> log, int mark) {
      for (int i = log.size() - 1; i >= mark; i--) {
        ScopeUndo u = log.remove(i);
        switch (u.kind()) {
          case ENV -> {
            if (u.hadEnv()) {
              env.put(u.key(), u.prevEnv());
            } else {
              env.remove(u.key());
            }
          }
          case REPS -> {
            if (u.hadReps()) {
              localReps.put(u.key(), u.prevReps());
            } else {
              localReps.remove(u.key());
            }
          }
          case ARITY -> {
            if (u.hadArity()) {
              joinArity.put(u.key(), u.prevArity());
            } else {
              joinArity.remove(u.key());
            }
          }
        }
      }
    }

    Check(Doc doc, Ident binding, Fe3 fe3) {
      this.doc = doc;
      this.binding = binding;
      this.declaredUnsupported = fe3.unsupported();
      this.requires = fe3.requires();
      this.allowUserFfi = Boolean.getBoolean("ghcjvm.allowUserFfi");
    }

    void refuse(String why) throws Refusal {
      throw new Refusal(why);
    }

    /**
     * FE-3 gate: allow the construct only when {@link Features#SUPPORTED}
     * contains the feature. The {@link #declaredUnsupported} set (from
     * {@link Features#unsupportedDeclared}) is the live FE-3 input for
     * features the document declared; undeclared use also refuses.
     */
    void needFeature(String feature, String why) throws Refusal {
      if (Features.isSupported(feature)) {
        return;
      }
      // B3: the per-document set replaces the per-call linear
      // doc.requires() scan (see Note [B3 Compiler Front-Ops Throughput]).
      if (declaredUnsupported.contains(feature) || !requires.contains(feature)) {
        refuse(why);
        return;
      }
      // In requires, not SUPPORTED, yet missing from unsupportedDeclared: table drift.
      refuse(why);
    }

    void ccs(String ccs) throws Refusal {
      if (ccs.equals("singleton")) {
        needFeature("profiling", "profiling cost-centre stack");
      }
    }

    void reps(List<Rep> reps, String what) throws Refusal {
      for (Rep r : reps) {
        switch (r.kind()) {
          case LIFTED, UNLIFTED, BOXED, INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64,
              FLOAT, DOUBLE, VOID, ADDR -> {}
          case VEC -> needVecFeature(what, r);
          default -> refuse(what + " representation " + r.diagnosticName() + " is not supported");
        }
      }
    }

    /**
     * B3: the admitted-vec fast path pays one supported-set probe and no
     * message formatting; the diagnostic is built only when the feature
     * is unsupported (see Note [B3 Compiler Front-Ops Throughput]).
     */
    private void needVecFeature(String what, Rep r) throws Refusal {
      if (Features.isSupported("vec")) {
        return;
      }
      needFeature("vec", what + " representation " + r.diagnosticName() + " is not supported");
    }

    Constructor con(Ident id) throws Refusal {
      Constructor c = doc.constructors().get(id.key());
      if (c == null) {
        // W268 rc=3 knot closure: a recursive constructor knot may name
        // a constructor defined in a sibling program module (repeat's
        // (:) lives in GHC.Internal.Types) whose descriptor this
        // workers-only document does not carry. Resolve it through the
        // owning program document (the mixed-knot classification
        // already does); agree() below still referees tag/fields/tycon
        // against the owner, and a descriptor found nowhere refuses.
        c = siblingConstructor(id);
      }
      if (c == null) {
        // W273 synthetic bottom in constructor position: the exact
        // absentSumFieldError identity (see ABSENT_SUM_MODULE) admits
        // with a synthetic zero-field descriptor instead of refusing
        // "has no descriptor" -- Codegen emits the
        // ErrorBelchOps.absentSumFieldError leg, and the zero field
        // count keeps any argument-carrying use refused below.
        if (isAbsentSumBottom(id)) {
          return new Constructor(id, id, 0, 0, List.of(), null);
        }
        refuse("constructor " + id + " has no descriptor");
      }
      agree(c);
      if ("sum".equals(c.unboxed())) {
        refuse("unboxed sum constructor " + id);
      }
      if ("tuple".equals(c.unboxed())) {
        // No tuple object exists at run time (ADR 0012 section 3), so there
        // is nothing for the linker to resolve.
        return c;
      }
      if (c.fieldReps() != null) {
        reps(c.fieldReps(), "field of " + id);
      }
      refs.add(id.key());
      return c;
    }

    /** V9.1 boxed physical fields; rep_arity is deliberately not a field count. */
    private List<Rep> boxedFields(Constructor c, int count) throws Refusal {
      if ("tuple".equals(c.unboxed())) {
        return null;
      }
      List<Rep> fields = c.fieldReps();
      if (fields == null) {
        refuse("boxed constructor " + c.id() + " has no field representations");
      }
      if (fields.size() != count) {
        refuse("boxed constructor " + c.id() + " has " + count
            + " fields at use, expected " + fields.size());
      }
      for (Rep field : fields) {
        if (field.isVoid()) {
          refuse("boxed constructor " + c.id() + " has a void physical field");
        }
      }
      return fields;
    }

    private void boxedConstructorArgs(Constructor c, List<Arg> args) throws Refusal {
      List<Rep> fields = boxedFields(c, args.size());
      if (fields == null) {
        return;
      }
      for (int i = 0; i < args.size(); i++) {
        List<Rep> have = constructorArgReps(args.get(i));
        // Missing metadata is not evidence of LIFTED; leave it to the emitted-value backstop.
        if (have != null) {
          boxedFieldLane(c, i, fields.get(i), have, "argument");
        }
      }
    }

    private void boxedConstructorBinders(Constructor c, List<Binder> binders) throws Refusal {
      List<Rep> fields = boxedFields(c, binders.size());
      if (fields == null) {
        return;
      }
      for (int i = 0; i < binders.size(); i++) {
        boxedFieldLane(c, i, fields.get(i), binders.get(i).reps(), "binder");
      }
    }

    private void boxedFieldLane(Constructor c, int i, Rep field, List<Rep> have,
        String what) throws Refusal {
      if (have == null || have.size() != 1 || have.get(0) == null || have.get(0).isVoid()) {
        refuse("boxed constructor " + c.id() + " " + what + " " + i
            + " must have exactly one non-void physical representation");
      }
      if (have.get(0).isRef() != field.isRef()) {
        refuse("boxed constructor " + c.id() + " " + what + " " + i
            + " has the wrong reference/word bank");
      }
    }

    /** Positive operand evidence only; unlike argReps, never guess LIFTED. */
    private List<Rep> constructorArgReps(Arg arg) {
      if (arg instanceof LitArg la) {
        Lit literal = la.lit();
        return switch (literal.kind()) {
          case "number" -> switch (literal.type()) {
            case "int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64" ->
                one(Rep.scalarNamed(literal.type()));
            default -> null;
          };
          case "char" -> ONE_WORD;
          case "float" -> ONE_FLOAT;
          case "double" -> ONE_DOUBLE;
          case "string", "null-addr", "label" -> ONE_ADDR;
          case "rubbish" -> literal.rubbishReps();
          default -> null;
        };
      }
      VarArg variable = (VarArg) arg;
      if (variable.id().isLocal()) {
        return localReps.get(variable.id().key());
      }
      External external = doc.externals().get(variable.id().key());
      if (external != null && external.reps() != null) {
        return external.reps();
      }
      Top target = top(variable.id());
      if (target == null) {
        return null;
      }
      return target.kind() == TopKind.ADDR ? ONE_ADDR : target.bind().binder().reps();
    }

    /**
     * Wired-in unboxed tuple constructor names: {@code "(#"}, {@code "#)"}
     * around commas only (no spaces), e.g. {@code "(#,#)"}.
     * GHC wires these in at every arity (T26537 needs arity 512) with no
     * runtime constructor object (ADR 0012 section 3), so
     * {@code GHC.Internal.Types} only lists arities up to 64 in its own
     * source and any wider name is absent from the owner document.
     */
    static boolean isWiredInUnboxedTupleName(String name) {
      if (name == null || name.length() < 4 || !name.startsWith("(#") || !name.endsWith("#)")) {
        return false;
      }
      for (int i = 2; i < name.length() - 2; i++) {
        if (name.charAt(i) != ',') {
          return false;
        }
      }
      return true;
    }

    /**
     * A constructor of another module of the program is described here as that
     * module's own document describes it. A caller's document built against an
     * older version of the module can name a constructor the module no longer
     * has, or give it another tag, other fields or other siblings; the program
     * would then build a value the module reads as something else.
     */
    void agree(Constructor c) {
      Ident id = c.id();
      Doc owner = id.module() == null ? null : programDoc(id.module());
      if (owner == null || id.module().equals(doc.module()) || !owner.unit().equals(id.unit())) {
        return;
      }
      Constructor own = owner.constructors().get(id.key());
      if (own == null) {
        // Wired-in unboxed tuples have no runtime constructor object and no
        // owner entry at wide arities; the shape is fully described by the
        // name, so there is nothing to agree on.
        if ("tuple".equals(c.unboxed()) && c.tag() == 1 && "ghc-internal".equals(id.unit())
            && "GHC.Internal.Types".equals(id.module()) && isWiredInUnboxedTupleName(id.name())) {
          return;
        }
        throw new Inconsistent(binding + ": constructor " + id + " is not a constructor of module " + id.module());
      }
      if (own.tag() != c.tag() || own.repArity() != c.repArity() || !Objects.equals(own.fieldReps(), c.fieldReps())) {
        throw new Inconsistent(binding + ": constructor " + id + " has tag " + c.tag() + " and field representations "
            + fieldNames(c) + " in this document, and tag " + own.tag() + " and field representations "
            + fieldNames(own) + " in module " + id.module());
      }
      TyConEntry mine = c.tycon() == null ? null : doc.tycons().get(c.tycon().key());
      TyConEntry theirs = own.tycon() == null ? null : owner.tycons().get(own.tycon().key());
      if (!Objects.equals(c.tycon(), own.tycon()) || !Objects.equals(mine, theirs)) {
        throw new Inconsistent(binding + ": constructor " + id + " belongs to " + c.tycon() + ", whose constructors are "
            + (mine == null ? "not listed" : mine.constructors()) + " in this document and "
            + (theirs == null ? "not listed" : theirs.constructors()) + " in module " + id.module());
      }
    }

    void lit(Lit l) throws Refusal {
      switch (l.kind()) {
        case "number" -> {
          switch (l.type()) {
            case "int", "int64" -> decimalLiteral(l.value(), "9223372036854775808", "9223372036854775807", l.type());
            case "int8" -> decimalLiteral(l.value(), "128", "127", l.type());
            case "int16" -> decimalLiteral(l.value(), "32768", "32767", l.type());
            case "int32" -> decimalLiteral(l.value(), "2147483648", "2147483647", l.type());
            case "word", "word64" -> decimalLiteral(l.value(), null, "18446744073709551615", l.type());
            case "word8" -> decimalLiteral(l.value(), null, "255", l.type());
            case "word16" -> decimalLiteral(l.value(), null, "65535", l.type());
            case "word32" -> decimalLiteral(l.value(), null, "4294967295", l.type());
            case "bignat" -> needFeature("bignat", "literal of type bignat is not supported");
            default -> refuse("literal of type " + l.type() + " is not supported");
          }
        }
        case "char" -> decimalLiteral(l.value(), null, "1114111", "char");
        case "float" -> hexLiteral(l, 8);
        case "double" -> hexLiteral(l, 16);
        // HELLO-NULLADDR: the nullAddr# pseudoop literal (primops.txt.pp:2390)
        // is an Addr# value in expression and argument positions. Static
        // constructors admit it through the exact {"null_addr":true}
        // marker (staticArg below flows here; Codegen emits the marker
        // and the Linker validates + materializes Addr.nullAddr()).
        case "null-addr" -> {}
        case "string" -> {
          if (l.bytes() == null) {
            refuse("literal string has no bytes");
          }
          refs.add(exprLiteralKey(doc.unit(), doc.module(), l.bytes()));
        }
        case "rubbish" -> {
          // Narrow supported row: rubbish is dead by construction (GHC
          // plants it only where the value is never inspected), so a
          // single word-lane rubbish lowers to the lane zero. Exactly
          // one rep of int/word width is admitted; lifted, unlifted,
          // and any other shape stay refused through the unchanged
          // feature gate (same message, same path).
          List<Rep> reps = l.rubbishReps();
          boolean wordLane =
              reps != null
                  && reps.size() == 1
                  && switch (reps.get(0).kind()) {
                    case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> true;
                    default -> false;
                  };
          if (!wordLane) {
            needFeature("rubbish", "literal rubbish is not supported");
          }
        }
        case "label" -> {
          // ADR 0015 v5: the two no-libdw finalizer function labels admit as
          // ADDR-valued literals (expression and static positions alike).
          // They lower to direct LibdwDisabled address calls (no static
          // slot, no ref edge, like null-addr). The enabled_capabilities
          // data label admits in EXPRESSION positions only (it lowers to
          // the calling fiber's scheduler cell, which needs a fiber in
          // scope; statics stay refused below). Every other label stays
          // refused.
          if ("function".equals(l.labelWhat())
              && (LIBDW_POOL_RELEASE_LABEL.equals(l.labelName())
                  || LIBDW_BACKTRACE_FREE_LABEL.equals(l.labelName())
                  || FINALIZER_FREE_LABEL.equals(l.labelName()))) {
            return;
          }
          if ("data".equals(l.labelWhat()) && ENABLED_CAPABILITIES_LABEL.equals(l.labelName())) {
            return;
          }
          // W275-s1c: the bytestring lower-hex table data label admits as a
          // read-only static Addr# (expression and static positions alike).
          if ("data".equals(l.labelWhat()) && HEX_TABLE_LABEL.equals(l.labelName())) {
            return;
          }
          if (allowUserFfi
              && l.labelName() != null
              && !l.labelName().isEmpty()
              && ("function".equals(l.labelWhat()) || "data".equals(l.labelWhat()))) {
            return;
          }
          needFeature("ffi", "literal label is not supported");
        }
        default -> refuse("literal " + l.kind() + " is not supported");
      }
    }

    /**
     * V7.2 fixed-width decimal literals. Bounds are decimal magnitudes, so
     * length and ASCII lexical comparison establish the range without parsing
     * or normalizing any input. Char uses the existing code-point bound,
     * including surrogate code points; a null negative bound means unsigned.
     */
    private void decimalLiteral(String value, String negativeBound, String positiveBound,
        String type) throws Refusal {
      if (value == null || value.isEmpty()) {
        refuse("literal " + type + " is not canonical ASCII decimal");
      }
      boolean negative = value.charAt(0) == '-';
      String bound = negative ? negativeBound : positiveBound;
      if (bound == null) {
        refuse("literal " + type + " is outside its unsigned range");
      }
      int start = negative ? 1 : 0;
      int digits = value.length() - start;
      // Bound work before scanning digits; no unbounded numeric parser runs.
      if (digits == 0 || digits > bound.length()) {
        refuse("literal " + type + " is outside its range");
      }
      if (value.charAt(start) == '0' && (negative || digits != 1)) {
        refuse("literal " + type + " is not canonical ASCII decimal");
      }
      for (int i = start; i < value.length(); i++) {
        char digit = value.charAt(i);
        if (digit < '0' || digit > '9') {
          refuse("literal " + type + " is not canonical ASCII decimal");
        }
      }
      if (digits == bound.length() && value.substring(start).compareTo(bound) > 0) {
        refuse("literal " + type + " is outside its range");
      }
    }

    /** Exact lowercase raw-bit encoding; never parse or canonicalize NaNs. */
    private void hexLiteral(Lit literal, int width) throws Refusal {
      String bits = literal.bits();
      if (bits == null || bits.length() != width) {
        refuseHexBits(literal, width);
      }
      for (int i = 0; i < width; i++) {
        char digit = bits.charAt(i);
        if (!((digit >= '0' && digit <= '9') || (digit >= 'a' && digit <= 'f'))) {
          refuseHexBits(literal, width);
        }
      }
    }

    /**
     * B3: cold hex-literal diagnostic, outlined so the success path builds
     * no message (see Note [B3 Compiler Front-Ops Throughput]).
     */
    private void refuseHexBits(Lit literal, int width) throws Refusal {
      refuse("literal " + literal.kind() + " bits must be exactly " + width
          + " lowercase hexadecimal digits");
    }

    /** A static constructor's field: a literal or another static value. */
    void staticArg(Arg a) throws Refusal {
      switch (a) {
        case LitArg la -> {
          // Static null-addr admits: Codegen emits the exact
          // {"null_addr":true} marker and the Linker validates the
          // singleton shape plus the exact addr field rep, then
          // materializes Addr.nullAddr() (PURE/token0). No Java null,
          // no word 0.
          if ("label".equals(la.lit().kind())
              && "data".equals(la.lit().labelWhat())
              && !HEX_TABLE_LABEL.equals(la.lit().labelName())
              && (ENABLED_CAPABILITIES_LABEL.equals(la.lit().labelName())
                  || !allowUserFfi)) {
            // Scheduler-relative data labels need a fiber in scope; no
            // scheduler exists at static materialization. Function labels
            // (global addresses) still flow to lit() below.
            refuse("literal data label in static position needs a scheduler-bound fiber");
          }
          lit(la.lit());
        }
        case VarArg va -> valueVar(va.id(), Map.of());
      }
    }

    /*
     * Note [Mixed pure constructor knots]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * A recursive {@code let} that mixes boxed constructor allocations
     * with pure closures (heap thunks, heap function values, local known
     * functions) is a pure Haskell knot exactly when its members form a
     * genuine cycle through a constructor AND every member is otherwise
     * clean: each constructor is boxed (no unboxed sum or tuple, which
     * have no heap object to knot-tie), each closure is a heap thunk, a
     * heap function value, or a local known function (exactly the shapes
     * the classifier below accepts without refusal), and every argument
     * and closure body is still vetted member-by-member below ({@code
     * arg} rejects unbound locals, unknown program bindings, and
     * non-scheduler static labels; {@code lit} rejects labels outright
     * unless user FFI is enabled; {@code heapThunkResult} rejects thunks
     * with known non-lifted results; {@code boxedConstructorArgs}
     * rejects wrong-bank fields). The flag contributes no further
     * information about such a group: no member can smuggle an arbitrary
     * user-FFI payload past its own vetting, so the group admits without
     * it. Acyclic mixed groups keep the legacy refusal (they float apart
     * without a knot, and every existing pin on them stays identical),
     * as do groups with any unboxed constructor or any other closure
     * shape. The cycle scan matches sibling references by identity key
     * (never by locality): a knot localized from a top-level recursive
     * group keeps module-bearing internal-top binder idents (stream
     * CAFs such as {@code Signal.$czerO#0}), whose references are
     * global-shaped and must still close the cycle, and a constructor
     * descriptor defined in a sibling program module resolves through
     * its owning document. Codegen lowers an admitted mixed knot with the same phased
     * allocation as a pure knot (see Note [Pure constructor knots]):
     * every slot is pre-registered, every thunk and Pap is allocated and
     * environment-filled before any constructor publishes, so sibling
     * references always name live slots or holders that the release
     * publish resolves to the tied constructors (INV-RTS-004), the Java
     * stack never carries unique live Haskell state (INV-STACK), and the
     * verifier only ever sees reference-typed field and environment
     * stores.
     */
    /**
     * True when {@code let} is an escaping recursive group mixing boxed
     * constructors with pure closures around a genuine constructor knot.
     */
    boolean mixedPureKnot(LetE let) {
      if (let.noEscape() || !let.rec() || let.binds().isEmpty()) {
        return false;
      }
      Map<String, Integer> index = new HashMap<>();
      List<Integer> conIndexes = new ArrayList<>();
      for (int i = 0; i < let.binds().size(); i++) {
        Bind b = let.binds().get(i);
        index.put(b.binder().id().key(), i);
        if (b.rhs() instanceof ConRhs cr) {
          Constructor c = doc.constructors().get(cr.con().key());
          if (c == null && cr.con().module() != null) {
            // A knot constructor defined in a sibling program module
            // (e.g. GHC.Internal.Types.: inside a GHC.Internal.List
            // group) resolves through its owning document; the
            // per-member con() vetting below still referees it.
            Doc owner = programDoc(cr.con().module());
            if (owner != null) {
              c = owner.constructors().get(cr.con().key());
            }
          }
          if (c == null || c.unboxed() != null) {
            return false;
          }
          conIndexes.add(i);
        } else if (b.rhs() instanceof Closure cl) {
          if (known.contains(b.binder().id()) || isThunkShape(cl) || isFunValueShape(cl)) {
            continue;
          }
          return false;
        } else {
          return false;
        }
      }
      if (conIndexes.isEmpty()) {
        return false;
      }
      int n = let.binds().size();
      List<Set<Integer>> edges = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        edges.add(new HashSet<>());
      }
      for (int i = 0; i < n; i++) {
        Set<String> refs = new HashSet<>();
        siblingRefs(let.binds().get(i).rhs(), refs);
        for (String key : refs) {
          Integer j = index.get(key);
          if (j != null) {
            edges.get(i).add(j);
          }
        }
      }
      for (int s : conIndexes) {
        List<Integer> stack = new ArrayList<>(edges.get(s));
        Set<Integer> seen = new HashSet<>();
        while (!stack.isEmpty()) {
          int cur = stack.remove(stack.size() - 1);
          if (cur == s) {
            return true;
          }
          if (seen.add(cur)) {
            stack.addAll(edges.get(cur));
          }
        }
      }
      return false;
    }

    /** Sibling-local keys a right-hand side mentions (shadowing-aware). */
    static void siblingRefs(Rhs rhs, Set<String> out) {
      if (rhs instanceof ConRhs cr) {
        for (Arg a : cr.args()) {
          siblingRefsArg(a, Set.of(), out);
        }
        return;
      }
      Closure cl = (Closure) rhs;
      Set<String> bound = new HashSet<>();
      for (Binder a : cl.args()) {
        bound.add(a.id().key());
      }
      siblingRefsExpr(cl.body(), bound, out);
    }

    static void siblingRefsArg(Arg a, Set<String> bound, Set<String> out) {
      // Match by key only, never by Ident.isLocal(): a knot localized
      // from a top-level recursive group (stream CAFs such as
      // Signal.$czerO#0, repeat-style workers floated by a pass) keeps
      // module-bearing internal-top binder idents, and a local-only
      // filter dropped every cycle edge through them. The caller's
      // group index decides membership; shadowing still excludes
      // bound keys.
      if (a instanceof VarArg va && !bound.contains(va.id().key())) {
        out.add(va.id().key());
      }
    }

    static void siblingRefsExpr(Expr e, Set<String> bound, Set<String> out) {
      switch (e) {
        case App app -> {
          // Key-matched like siblingRefsArg: a global-shaped internal
          // top used as the function still names a possible sibling.
          if (app.fun() != null && !bound.contains(app.fun().key())) {
            out.add(app.fun().key());
          }
          for (Arg a : app.args()) {
            siblingRefsArg(a, bound, out);
          }
        }
        case LitE ignored -> {}
        case ConE c -> {
          for (Arg a : c.args()) {
            siblingRefsArg(a, bound, out);
          }
        }
        case OpE op -> {
          for (Arg a : op.args()) {
            siblingRefsArg(a, bound, out);
          }
        }
        case TickE t -> siblingRefsExpr(t.body(), bound, out);
        case LetE l -> {
          // An inner recursive group's binders are in scope in its own
          // right-hand sides too; a non-recursive group's are not.
          Set<String> rhsBound = new HashSet<>(bound);
          if (l.rec()) {
            for (Bind b : l.binds()) {
              rhsBound.add(b.binder().id().key());
            }
          }
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof ConRhs cr) {
              for (Arg a : cr.args()) {
                siblingRefsArg(a, rhsBound, out);
              }
            } else if (b.rhs() instanceof Closure cl) {
              Set<String> inner = new HashSet<>(rhsBound);
              for (Binder a : cl.args()) {
                inner.add(a.id().key());
              }
              siblingRefsExpr(cl.body(), inner, out);
            }
          }
          Set<String> bodyBound = new HashSet<>(bound);
          for (Bind b : l.binds()) {
            bodyBound.add(b.binder().id().key());
          }
          siblingRefsExpr(l.body(), bodyBound, out);
        }
        case CaseE c -> {
          siblingRefsExpr(c.scrut(), bound, out);
          Set<String> inner = new HashSet<>(bound);
          inner.add(c.binder().id().key());
          for (Alt alt : c.alts()) {
            Set<String> altScope = new HashSet<>(inner);
            for (Binder bk : alt.binders()) {
              altScope.add(bk.id().key());
            }
            siblingRefsExpr(alt.rhs(), altScope, out);
          }
        }
      }
    }

    /** A variable used as a value (an argument, or an app with no arguments). */
    void valueVar(Ident id, Map<String, Local> env) throws Refusal {
      // Scope membership is by key, before locality: a knot localized
      // from a top-level recursive group keeps module-bearing
      // internal-top binder idents in scope here (Signal.$czerO#0), and
      // the global path would refuse them as unknown program bindings.
      // Keys are identity-unique, so a scoped key always names its binder.
      if (id.isLocal() || env.containsKey(id.key())) {
        Local k = env.get(id.key());
        if (k == null) {
          refuse("unbound local " + id);
        }
        if (k == Local.JOIN) {
          refuse("join point " + id + " used as a value");
        }
        if (k == Local.FUNCTION) {
          refuse("local function " + id + " used as a value");
        }
        // VALUE, CON_VALUE, THUNK, FUN_VALUE: OK
        return;
      }
      Doc owner = programDoc(id.module());
      if (owner == null || !owner.unit().equals(id.unit())) {
        if (externalValue(id)) {
          return;
        }
        // See Note [Prim.Exception raise aliases] in ExceptionFamily: the
        // three raise wrappers are stable ABI surface over implemented
        // primops. When the defining module is absent, admit the
        // reference without a manifest edge (Codegen emits the primop
        // shape inline, naming no binding) instead of refusing the throw
        // path into a stub. When the module is present, the normal path
        // below applies unchanged.
        if (owner == null
            && ExceptionFamily.isRaiseAlias(id.unit(), id.module(), id.name())) {
          return;
        }
        // W268 synthetic bottom: see ABSENT_SUM_MODULE.
        if (owner == null && isAbsentSumBottom(id)) {
          return;
        }
        refuse("value " + id + " from unit " + id.unit() + " is not in the program");
      }
      Top t = top(id);
      if (t == null) {
        // The module is in the program but binds nothing under this identity
        // (the empty Prim document never binds void#/realWorld#). Read the
        // identity the external way so the verdict does not depend on whether
        // that module happens to be in the program.
        if (externalValue(id)) {
          return;
        }
        // W268 synthetic bottom (module present, binding absent).
        if (isAbsentSumBottom(id)) {
          return;
        }
        refuse("program binding " + id + " not found");
      }
      External worker = doc.externals().get(id.key());
      if (worker != null && worker.details().equals("con-worker")) {
        Constructor c = doc.constructors().get(conKeyOfWorker(id));
        if (c != null) {
          con(c.id());
        }
      }
      refs.add(id.key());
      switch (t.kind()) {
        case STATIC_CON, THUNK, FUNCTION, ADDR -> {}
        case OTHER -> {} // refused on its own; reachability carries the refusal
      }
    }

    /**
     * A global value use read through the document's external declarations:
     * a zero-width token (no representations, e.g. {@code void#} or a State#
     * token such as {@code realWorld#}) carries no value, and a nullary
     * constructor worker names its constructor. Returns false when no external
     * entry handles the identity.
     */
    boolean externalValue(Ident id) throws Refusal {
      External e = doc.externals().get(id.key());
      if (e != null && e.details().equals("con-worker") && e.arity() == 0) {
        Constructor c = doc.constructors().get(conKeyOfWorker(id));
        if (c != null) {
          // Descriptor-only workers remain valid without a defining module.
          // When the exact owner is supplied, con also checks its agreement,
          // including unboxed tuples that carry no linkable heap value.
          con(c.id());
          return true;
        }
      }
      if (e != null && e.reps().isEmpty()) {
        // Zero-width token (e.g. realWorld#); not a linkable value.
        return true;
      }
      if (e != null && e.details().equals("con-worker") && e.arity() == 0) {
        String ck = conKeyOfWorker(id);
        Constructor c = doc.constructors().get(ck);
        // Unboxed tuples have no heap object (ADR 0012 §3); nothing to link.
        if (c != null && "tuple".equals(c.unboxed())) {
          return true;
        }
        refs.add(ck);
        return true;
      }
      return false;
    }

    /** Refuse dispatch-kind mismatches before visiting literal/constructor metadata. */
    private void caseAlternativeKinds(CaseE c) throws Refusal {
      String type = c.altType().t();
      for (Alt alt : c.alts()) {
        String kind = alt.c();
        boolean compatible = switch (type) {
          case "poly" -> "default".equals(kind);
          case "prim" -> "default".equals(kind) || "lit".equals(kind);
          case "alg", "multi" -> "default".equals(kind) || "data".equals(kind);
          // Keep the existing alternative-type check and its diagnostic below.
          default -> true;
        };
        if (!compatible) {
          refuse("case " + type + " cannot dispatch alternative " + kind);
        }
      }
    }

    // Note [Tick refusals keep body references]
    // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    // A refused binding is still emitted (as a manifest-recorded stub;
    // see Note [Refused bindings stay reachable] in Main), so its
    // verdict references must cover the whole body: the link-lane
    // reachability walk retains exactly the referenced binders, and a
    // pruned document missing one fails JstgVerify capture checking
    // (T14868: a -g tick refusal discarded the body edges, so the kept
    // closure's dependency was pruned away). The wrapped body is
    // therefore checked first -- collecting its references exactly as
    // admission would -- and the legacy tick refusal still throws
    // afterwards with its byte-identical diagnostic. A nested refusal
    // inside the body throws first (its collected references are kept
    // by the verdict catch in admitBind), which only refines an
    // already-refused binding's message.
    void expr(Expr e, Map<String, Local> env) throws Refusal {
      switch (e) {
        case App app -> app(app, env);
        case LitE l -> lit(l.lit());
        case ConE c -> {
          Constructor constructor = con(c.con());
          for (Arg a : c.args()) {
            arg(a, env);
          }
          boxedConstructorArgs(constructor, c.args());
        }
        case OpE op -> {
          switch (op.op().k()) {
            case "foreign" -> {
              // Allowlisted rows. ffi stays out of Features.SUPPORTED, so
              // every other foreign op still dies in needFeature (ADR 0015).
              // See Note [A8T-2 Spec anchor]: this arm must not call
              // Primops.spec (unchecked throw once ffi is supported).
              if (h1Write(op) || md5Foreign(op) || libdwDisabled(op) || ipeForeign(op) || iconvLocaleEncoding(op) || iconvOpen(op) || iconvClose(op) || iconvConvert(op) || fdGetErrno(op) || fdSetErrno(op) || timerManagerControlFd(op) || ioManagerWakeupFd(op) || ioManagerControlFd(op) || fdStrerror(op) || fdBoundThreads(op) || fdReadUnsafe(op) || fdWriteUnsafe(op) || fdReadSafe(op) || fdWriteSafe(op) || fdReady(op) || hsFreeStablePtr(op) || sptForeign(op) || eventManagerStore(op) || termiosField(op) || termiosConst(op) || termiosSize(op) || tcgetattrWrapper(op) || sigemptysetWrapper(op) || sigaddsetWrapper(op) || sigprocmaskWrapper(op) || tcsetattrWrapper(op) || savedTermios(op) || mallocFree(op) || callocForeign(op) || reallocForeign(op)
          || freeHaskellFunPtrForeign(op) || createAdjustorForeign(op) || memmoveCopy(op) || strlenCString(op) || floatNaN(op) || floatInfinite(op) || floatDenormal(op) || floatNegZero(op) || floatFinite(op) || doubleNaN(op) || doubleInfinite(op) || doubleDenormal(op) || doubleNegZero(op) || doubleFinite(op) || hscoreFstat(op) || statFields(op) || modeTests(op) || fdDup(op) || fdUnlock(op) || fdClose(op) || stdioPutchar(op) || fdIsatty(op) || fdLseek(op) || fdLseek64(op) || fdSeekConsts(op) || fdFtruncate(op) || fdDup2(op) || fcntlFlagConst(op) || fcntlRead(op) || fcntlWrite(op) || fcntlOfdLock(op) || fdOpen(op) || fdLock(op) || rtsIsThreaded(op) || setMainThread(op) || threadIdQueryForeign(op) || allocLimitForeign(op) || sigInstall(op) || reportStackOverflow(op) || errorBelch(op) || debugBelch(op) || reportHeapOverflow(op) || progArgv(op)
          || shutdownExit(op) || shutdownSignal(op) || primFloat(op)
      || clockMonotonicNsec(op) || ioManagerThreadStore(op) || s0ManagedSnapshotForeign(op) || performGcForeign(op) || rintForeign(op) || userForeign(op) || memcmpForeign(op) || memchrForeign(op) || memcpyCopy(op) || getenvForeign(op) || setenvForeign(op) || unsetenvForeign(op) || libmForeign(op) || openDirConst(op) || dirUnlink(op) || dirRealpath(op) || dirPathForeign(op) || debugErrLn(op) || debugLn(op) || getpidForeign(op) || pollFdWait(op) || kqueueFdWait(op) || keventFdWait(op) || pipe2Foreign(op) || pipeForeign(op) || processForeign(op) || runInteractiveProcessForeign(op) || setNumCapabilitiesForeign(op) || sleepForeign(op) || asciiForeign(op) || textForeign(op) || tryPutMvarForeign(op) || openatForeign(op) || mkfifoForeign(op) || nsGetExecutablePathForeign(op) || bareWriteForeign(op) || printfForeign(op) || sqrtForeign(op)) {
                boolean adjustor = createAdjustorForeign(op);
                for (int ai = 0; ai < op.args().size(); ai++) {
                  Arg a = op.args().get(ai);
                  // W261: createAdjustor arg 1 is the wrapper function-label
                  // literal; the JVM stub never materializes it, so it is
                  // admitted positionally here (any other label literal, in
                  // any other position or op, still refuses in arg()).
                  if (adjustor
                      && ai == 1
                      && a instanceof LitArg la
                      && "label".equals(la.lit().kind())
                      && "function".equals(la.lit().labelWhat())
                      && la.lit().labelName() != null
                      && !la.lit().labelName().isEmpty()) {
                    continue;
                  }
                  arg(a, env);
                }
                reps(op.resultReps(), "result");
              } else {
                needFeature("ffi", "foreign operation " + op.op().name());
              }
            }
            case "primcall" -> {
              // ka7 stack-clone seam + Hello StackDecode seam + heap-closure
              // pointer-view seam: exact bind only. prim-call stays out of
              // Features.SUPPORTED, so every other primcall still dies in
              // needFeature.
              if (cloneMyStack(op) || stackDecodePrimcall(op) || allocCounterPrimcall(op) || panicPrimcall(op)
                  || heapClosuresPrimcall(op)) {
                for (Arg a : op.args()) {
                  arg(a, env);
                }
                reps(op.resultReps(), "result");
              } else {
                needFeature("prim-call", "primcall operation " + op.op().name());
              }
            }
            case "primop" -> {
              // B3: one op/name/args/results read per node (see Note
              // [B3 Compiler Front-Ops Throughput]); every refusal below
              // keeps its exact text.
              String opName = op.op().name();
              List<Arg> opArgs = op.args();
              List<Rep> opResults = op.resultReps();
              if ("keepAlive#".equals(opName)) {
                keepAliveShape(op, env);
              }
              // Note [unsafeCoerce# same-lane identity]: no Spec row
              // exists, so the exact one-arg/one-result same-lane shape
              // is admitted here and lowered as an identity in Codegen;
              // every other shape refuses before the Spec lookup.
              if ("unsafeCoerce#".equals(opName)) {
                unsafeCoerceShape(op, env);
                return;
              }
              // A8T-2 / PR-3 / PR-7: Spec is the sole arity, result-count, and
              // lane source for primops only. foreign/primcall must not call
              // Primops.spec (unchecked throw once ffi/prim-call is supported).
              //
              // Note [A8T-2 Spec anchor]
              // ~~~~~~~~~~~~~~~~~~~~~~~
              // The primop arm resolves its Spec with one Primops.spec call:
              // a single map lookup, so the B3 single-probe budget is
              // unchanged (the old supported-probe plus re-lookup paid two),
              // and the IllegalArgumentException Primops.spec throws only
              // for unknown names converts to the exact historical refusal
              // below. The literal call also keeps the A8T-2 structural
              // guard in CompilerAbiCheck effective: with zero Spec calls in
              // the OpE arm its every-Spec-after-primop leg is vacuous, so a
              // future Spec lookup added to the foreign/primcall arms would
              // go undetected.
              Primops.Spec spec;
              try {
                spec = Primops.spec(opName);
              } catch (IllegalArgumentException unknown) {
                refuse("primop " + opName + " is not supported");
                throw unknown;
              }
              if (opArgs.size() != spec.arity()) {
                refuse("primop " + opName + " with " + opArgs.size()
                    + " arguments, arity " + spec.arity());
              }
              // Goal 0024: pinned BoxedRep narrowing runs on arity-valid
              // weak sites; the generic Spec/poly checks below accept every
              // boxed shape admitted here.
              weakBoxedShape(op);
              // W2-ATOMIC: swap's levpoly value/old narrow to exact
              // boxed (LIFTED/UNLIFTED); modify's a/c results narrow to
              // lifted. Both run before the generic poly acceptance.
              atomicSwapShape(op);
              casMutVarShape(op);
              atomicModifyShape(op);
              // HEAPADDR: addrToAny# a_levpoly result narrows to exact
              // boxed (LIFTED/UNLIFTED/BOXED). Runs before the generic
              // poly acceptance.
              addrToAnyShape(op);
              // W266-10: TVar levpoly payload positions narrow to boxed
              // (LIFTED/UNLIFTED/BOXED); word/addr lanes refuse here instead
              // of surfacing as a late Codegen lane failure/link refusal.
              tvarBoxedShape(op);
              // Frontend elides VOID State# from result_reps; Spec still counts them.
              // Compare non-void lanes only (PR-3 resultSlots ↔ document size).
              // D-119: control0# is bundle-aware (ContinuationFamily.emitControl):
              // [], [LIFTED], [INT, DOUBLE, LIFTED], etc. bypass the fixed-size gate.
              if ("control0#".equals(opName)) {
                reps(opResults, "result");
                for (Rep have : opResults) {
                  if (have.isVoid() || have.equals(Rep.BOXED)) {
                    refuse("primop control0# result expects concrete lanes, got " + have.name());
                  }
                }
              } else {
                // W275-s1c: a void-only spec also admits the unboxed void
                // tuple spelling (# #) — any all-VOID document result list
                // (the frontend elides to [], wrappers spell [VOID, VOID];
                // both carry zero non-void results). Codegen normalizes
                // the shape for the void-only handlers.
                boolean allVoidResults = true;
                for (Rep r : opResults) {
                  if (r == null || !r.isVoid()) {
                    allVoidResults = false;
                    break;
                  }
                }
                if (opResults.size() != spec.resultSlots()
                    && !(spec.resultSlots() == 0 && allVoidResults)) {
                  refuse("primop " + opName + " with " + opResults.size()
                      + " results, expected " + spec.resultSlots() + " non-void");
                }
                reps(opResults, "result");
                int docIx = 0;
                for (int i = 0; i < spec.results(); i++) {
                  Rep want = spec.resultReps().get(i);
                  if (want.isVoid()) {
                    continue;
                  }
                  Rep have = opResults.get(docIx++);
                  if (Primops.resultRepPoly(opName, i)) {
                    if (want.isVoid() != have.isVoid()) {
                      refuse("primop " + opName + " result " + i + " expects "
                          + (want.isVoid() ? "void (State#)" : "non-void")
                          + ", got " + have.name());
                    }
                  } else if (!sameWordLane(have, want)
                      && !carrierLaneOk(isCarrierResult(opName, i), have, want)) {
                    refuse("primop " + opName + " result " + i + " expects " + want.name()
                        + ", got " + have.name());
                  }
                }
              }
              for (int i = 0; i < opArgs.size(); i++) {
                Arg a = opArgs.get(i);
                arg(a, env);
                primopArgLane(opName, spec, i, a);
              }
            }
            default -> refuse(op.op().k() + " operation " + op.op().name());
          }
        }
        case CaseE c -> {
          if (c.alts().isEmpty()) {
            emptyAltsDeadEnd(c);
          }
          caseAlternativeKinds(c);
          expr(c.scrut(), env);
          reps(c.binder().reps(), "case binder");
          // B3: one alt-type read per node (see Note
          // [B3 Compiler Front-Ops Throughput]).
          String altT = c.altType().t();
          switch (altT) {
            case "prim" -> reps(one(c.altType().rep()), "case");
            case "alg", "multi", "poly" -> {}
            default -> refuse("alternative type " + altT);
          }
          // F-VEC-REF-001: a vector scrutinee is an opaque strict ref. prim
          // literal dispatch would word-load a REF slot and alg dispatch
          // would checkcast a VecCarrier to Con; refuse per binding instead
          // of miscompiling. The scrutinee shape is known through direct
          // OpE results, VEC-typed locals/callees, and tick/let/case
          // wrappers; unknown shapes stay admitted (no new false
          // positives). Narrow 0028-casevec exception: a prim case with
          // ONLY DEFAULT, exact vec consistency (alt rep, binder, and
          // scrutinee are one equal vec:N:E), and no default binders runs
          // the default without compareLiteral/word-load and stays
          // admitted. multi/poly only bind the value and stay admitted.
          if (altT.equals("alg")
              && (isSingleVec(c.binder().reps()) || knownVecScrutinee(c.scrut()))) {
            refuse("case alg alternatives over a vector scrutinee");
          }
          if (altT.equals("prim")
              && (isSingleVec(c.binder().reps()) || knownVecScrutinee(c.scrut()))
              && !isLegitPrimVecDefault(c)) {
            refuse("case prim alternatives over a vector scrutinee");
          }
          // B3: one specOrNull replaces the supported probe plus the
          // re-lookup below (see Note [B3 Compiler Front-Ops Throughput]).
          Primops.Spec multiSpec =
              c.scrut() instanceof OpE op && "multi".equals(altT)
                  ? Primops.specOrNull(op.op().name())
                  : null;
          if (multiSpec != null) {
            OpE op = (OpE) c.scrut();
            String opName = op.op().name();
            if ("control0#".equals(opName)) {
              // D-146: control0# is bundle-aware (D-119): the op carries its
              // own normalized non-void result lanes (the op-result arm above
              // refuses void/BOXED lanes, and ContinuationFamily lowers the
              // exact bundle), while the registered Spec is only a
              // representative shape (resultSlots 1). Compare the flattened
              // alt binder lanes against the op's actual result bundle,
              // exactly as ContinuationFamily.receiver(Scrut) derives them:
              // every binder rep counts, including singleton [VOID] (which
              // then mismatches the void-free bundle and refuses), while
              // []-rep State# binders contribute zero lanes and stay
              // admitted. Binder counts or lanes that mismatch the bundle
              // are still refused.
              List<Rep> wantReps = new ArrayList<>(op.resultReps().size());
              for (Rep lane : op.resultReps()) {
                if (!lane.isVoid()) {
                  wantReps.add(lane);
                }
              }
              // Mirror ContinuationFamily.receiver(Scrut): a non-empty multi
              // case derives its bundle from the last alternative, which
              // must be "data" (receiver throws "without a data alternative"
              // otherwise, e.g. on a default-only multi case). Empty-alts
              // cases never reach here: emptyAltsDeadEnd above already
              // refuses non-call scrutinees, and Codegen F3 lowers an empty
              // case's scrutinee in the outer continuation without building
              // a Scrut, so no valid empty-alts shape regresses.
              if (!c.alts().isEmpty() && !c.alts().getLast().c().equals("data")) {
                refuse("primop control0# multi case without a data alternative");
              }
              for (Alt alt : c.alts()) {
                List<Rep> haveReps = new ArrayList<>(alt.binders().size());
                for (Binder b : alt.binders()) {
                  haveReps.addAll(b.reps());
                }
                if (!haveReps.equals(wantReps)) {
                  refuse("primop control0# multi alternative has binder lanes " + repNames(haveReps)
                      + ", expected result bundle " + repNames(wantReps));
                }
              }
            } else {
              // PR-3: multi alt binder count must match non-void primop results.
              int want = multiSpec.resultSlots();
              for (Alt alt : c.alts()) {
                int have = 0;
                for (Binder b : alt.binders()) {
                  if (!isVoidBinder(b)) {
                    have++;
                  }
                }
                if (have != want) {
                  refuse("primop " + opName + " multi alternative has " + have
                      + " binders, expected " + want + " results");
                }
              }
            }
          }
          // B3: pre-sized from the binds below (see Note
          // [B3 Compiler Front-Ops Throughput]).
          List<ScopeUndo> caseLog = new ArrayList<>(2 + 2 * c.alts().size());
          putScope(env, caseLog, c.binder().id().key(), Local.VALUE);
          putLocalReps(caseLog, c.binder().id().key(), c.binder().reps());
          for (Alt alt : c.alts()) {
            int altMark = caseLog.size();
            if (alt.c().equals("data")) {
              Constructor constructor = con(alt.con());
              boxedConstructorBinders(constructor, alt.binders());
            } else if (alt.c().equals("lit")) {
              // A string alternative is not an Addr value. Expression literals
              // and literal arguments are the H1 path.
              if ("string".equals(alt.lit().kind())) {
                refuse("literal string is not supported");
              }
              lit(alt.lit());
            }
            for (Binder b : alt.binders()) {
              reps(b.reps(), "alternative binder");
              putScope(env, caseLog, b.id().key(), Local.VALUE);
              putLocalReps(caseLog, b.id().key(), b.reps());
            }
            expr(alt.rhs(), env);
            rollbackScope(env, caseLog, altMark);
          }
          rollbackScope(env, caseLog, 0);
        }
        case LetE let -> {
          // R-2: register every binder's reps before funValueCapacity, so a
          // mutual fun-value group is not refused solely because of bind order.
          // D-152: binder reps and join arities are scope state: log them so
          // exiting this let restores the exact outer reps and arities.
          // B3: pre-sized from the binds below (see Note
          // [B3 Compiler Front-Ops Throughput]).
          List<ScopeUndo> repLog = new ArrayList<>(2 * let.binds().size());
          for (Bind b : let.binds()) {
            reps(b.binder().reps(), "let binder");
            putLocalReps(repLog, b.binder().id().key(), b.binder().reps());
          }
          List<Local> kinds = new ArrayList<>(let.binds().size());
          // See Note [Pure constructor knots]: one scan per group, not one
          // per constructor binding.
          boolean pureKnot = pureConKnot(let);
          // See Note [Mixed pure constructor knots]: one scan per group,
          // evaluated only when the pure-knot scan missed on a recursive
          // group without user FFI.
          boolean mixedKnot =
              !pureKnot && let.rec() && !allowUserFfi && mixedPureKnot(let);
          for (Bind b : let.binds()) {
            if (let.noEscape() && b.rhs() instanceof Closure cl) {
              kinds.add(Local.JOIN);
              putJoinArity(repLog, b.binder().id().key(), cl.args().size());
            } else if (b.rhs() instanceof ConRhs) {
              // See Notes [Pure constructor knots] and [Mixed pure
              // constructor knots]: an all-constructor recursive group,
              // or a mixed constructor/pure-closure group tied through a
              // genuine constructor knot, is a pure Haskell knot whose
              // members are each vetted below, so it admits without user
              // FFI. Any other mixed recursive group keeps the legacy
              // gate.
              if (let.rec() && !allowUserFfi && !pureKnot && !mixedKnot) {
                refuse("recursive let-bound constructors");
              }
              kinds.add(Local.CON_VALUE);
            } else if (known.contains(b.binder().id())) {
              kinds.add(Local.FUNCTION);
            } else if (b.rhs() instanceof Closure cl && isThunkShape(cl)) {
              kinds.add(Local.THUNK);
            } else if (b.rhs() instanceof Closure cl && isFunValueShape(cl)) {
              kinds.add(Local.FUN_VALUE);
              funValueCapacity(b.binder().id(), cl);
            } else {
              Closure cl = (Closure) b.rhs();
              refuse("let-bound closure " + b.binder().id() + " is " + cl.update() + " (a thunk or function value)");
            }
          }
          if (let.rec() || let.noEscape()) {
            // B3: pre-sized from the binds below (see Note
            // [B3 Compiler Front-Ops Throughput]).
            List<ScopeUndo> letLog = new ArrayList<>(2 * let.binds().size());
            for (int i = 0; i < let.binds().size(); i++) {
              putScope(env, letLog, let.binds().get(i).binder().id().key(), kinds.get(i));
            }
            for (Bind b : let.binds()) {
              switch (b.rhs()) {
                case Closure cl -> {
                  ccs(cl.ccs());
                  int argMark = letLog.size();
                  for (Binder a : cl.args()) {
                    reps(a.reps(), let.noEscape() ? "join argument" : "local function argument");
                    putScope(env, letLog, a.id().key(), Local.VALUE);
                    putLocalReps(letLog, a.id().key(), a.reps());
                  }
                  if (!let.noEscape() && known.contains(b.binder().id())) {
                    capacity(b.binder().id(), cl.args());
                  }
                  expr(cl.body(), env);
                  rollbackScope(env, letLog, argMark);
                  if (!let.noEscape() && isThunkShape(cl)) {
                    heapThunkResult(cl);
                  }
                }
                case ConRhs con -> {
                  ccs(con.ccs());
                  if (!con.ticks().isEmpty()) {
                    needFeature("ticks", "ticks");
                  }
                  Constructor constructor = con(con.con());
                  for (Arg a : con.args()) {
                    arg(a, env);
                  }
                  boxedConstructorArgs(constructor, con.args());
                }
              }
            }
            expr(let.body(), env);
            rollbackScope(env, letLog, 0);
            rollbackScope(env, repLog, 0);
          } else {
            for (Bind b : let.binds()) {
              switch (b.rhs()) {
                case Closure cl -> {
                  ccs(cl.ccs());
                  // B3: pre-sized from the formals below (see Note
                  // [B3 Compiler Front-Ops Throughput]).
                  List<ScopeUndo> argLog = new ArrayList<>(2 * cl.args().size());
                  for (Binder a : cl.args()) {
                    reps(a.reps(), "local function argument");
                    putScope(env, argLog, a.id().key(), Local.VALUE);
                    putLocalReps(argLog, a.id().key(), a.reps());
                  }
                  if (known.contains(b.binder().id())) {
                    capacity(b.binder().id(), cl.args());
                  }
                  expr(cl.body(), env);
                  rollbackScope(env, argLog, 0);
                  if (isThunkShape(cl)) {
                    heapThunkResult(cl);
                  }
                }
                case ConRhs con -> {
                  ccs(con.ccs());
                  if (!con.ticks().isEmpty()) {
                    needFeature("ticks", "ticks");
                  }
                  Constructor constructor = con(con.con());
                  for (Arg a : con.args()) {
                    arg(a, env);
                  }
                  boxedConstructorArgs(constructor, con.args());
                }
              }
            }
            // B3: pre-sized from the binds below (see Note
            // [B3 Compiler Front-Ops Throughput]).
            List<ScopeUndo> bodyLog = new ArrayList<>(let.binds().size());
            for (int i = 0; i < let.binds().size(); i++) {
              putScope(env, bodyLog, let.binds().get(i).binder().id().key(), kinds.get(i));
            }
            expr(let.body(), env);
            rollbackScope(env, bodyLog, 0);
            rollbackScope(env, repLog, 0);
          }
        }
        case TickE t -> {
          // Slice 2 (-fprof-auto): a prof tick is an SCC attribution
          // scope whose centre is the enclosing top-level auto-SCC
          // (See Note [Profiling Attribution in Codegen] in Codegen).
          // With the compile-time gate armed it admits and checks the
          // wrapped body; disabled or non-prof ticks keep the legacy
          // refusal, byte-identical to before.
          // See Note [Tick refusals keep body references] below.
          // W297: "source" ticks (SourceNote debug annotations) and
          // "hpc" ticks (coverage counters) carry no program semantics;
          // admitting them checks the body and drops the annotation
          // (hpc .tix counters are not emitted — coverage output is the
          // only loss, never program values). Unknown ticks still refuse.
          if ((Codegen.profilingAttribution() && "prof".equals(t.tick()))
              || "source".equals(t.tick()) || "hpc".equals(t.tick())) {
            expr(t.body(), env);
          } else {
            expr(t.body(), env);
            needFeature("ticks", "tick " + t.tick());
          }
        }
      }
    }

    /**
     * Freeze §7.6 and N08: a local function's arguments and lifted free
     * variables are passed in registers, so together they fit each lane.
     */
    void capacity(Ident fn, List<Binder> args) throws Refusal {
      // B3: pre-sized from the lanes below (see Note
      // [B3 Compiler Front-Ops Throughput]).
      List<Rep> reps = new ArrayList<>(2 * args.size());
      for (Binder a : args) {
        reps.addAll(a.reps());
      }
      for (Ident v : known.lifted(fn)) {
        List<Rep> r = localReps.get(v.key());
        if (r == null) {
          refuse("lifted free variable " + v + " of local function " + fn + " is not bound");
        }
        reps.addAll(r);
      }
      long refs = countRefs(reps);
      if (refs > Abi.REGISTER_CAPACITY || reps.size() - refs > Abi.REGISTER_CAPACITY) {
        refuse("local function " + fn + " needs more than " + Abi.REGISTER_CAPACITY
            + " registers per lane for its arguments and lifted free variables");
      }
    }

    /** Free variables plus formals of an escaping let-bound function value. */
    void funValueCapacity(Ident fn, Closure cl) throws Refusal {
      // B3: pre-sized from the lanes below (see Note
      // [B3 Compiler Front-Ops Throughput]).
      List<Rep> reps = new ArrayList<>(2 * (cl.free().size() + cl.args().size()));
      for (Ident v : cl.free()) {
        List<Rep> r = localReps.get(v.key());
        if (r == null) {
          refuse("free variable " + v + " of function value " + fn + " is not bound");
        }
        reps.addAll(r);
      }
      for (Binder a : cl.args()) {
        reps.addAll(a.reps());
      }
      long refs = countRefs(reps);
      if (refs > Abi.REGISTER_CAPACITY || reps.size() - refs > Abi.REGISTER_CAPACITY) {
        refuse("function value " + fn + " needs more than " + Abi.REGISTER_CAPACITY
            + " registers per lane for its free variables and arguments");
      }
    }

    /**
     * Partial D-048 guard: inspect known returning tails of heap thunks,
     * independently of optional closure type_reps. Apps, BOXED levity and
     * multi-arm cases remain unproved. In particular, do not inspect unused
     * function/join bodies as if they returned from the enclosing thunk.
     */
    void heapThunkResult(Closure closure) throws Refusal {
      heapThunkTail(closure.body());
    }

    private void heapThunkTail(Expr e) throws Refusal {
      switch (e) {
        case LitE l -> heapThunkReps("rubbish".equals(l.lit().kind())
            ? l.lit().rubbishReps() : argReps(new LitArg(l.lit())));
        case OpE op -> {
          // JSTG V8.1's five non-returning raise primops, plus the selected
          // retry# handler. isControlEffect also includes returning actions.
          if ("primop".equals(op.op().k()) && (switch (op.op().name()) {
            case "raise#", "raiseIO#", "raiseUnderflow#", "raiseOverflow#",
                "raiseDivZero#", "retry#" -> true;
            default -> false;
          })) {
            return;
          }
          heapThunkReps(op.resultReps());
        }
        case ConE con -> {
          Constructor descriptor = doc.constructors().get(con.con().key());
          if (descriptor != null && descriptor.unboxed() != null) {
            refuse("heap thunk returns an unboxed constructor");
          }
        }
        case LetE let -> heapThunkTail(let.body());
        case TickE tick -> heapThunkTail(tick.body());
        case CaseE c -> {
          if (c.alts().size() == 1 && "default".equals(c.alts().get(0).c())) {
            heapThunkTail(c.alts().get(0).rhs());
          }
        }
        case App app -> {} // No new callee/metadata or reachability inference.
      }
    }

    private void heapThunkReps(List<Rep> reps) throws Refusal {
      if (reps == null) {
        return;
      }
      if (reps.size() == 1 && (reps.get(0).equals(Rep.LIFTED)
          || reps.get(0).equals(Rep.BOXED))) {
        return; // BOXED is unknown levity, not proof of a lifted result.
      }
      refuse("heap thunk has a known non-lifted result " + names(reps));
    }

    /**
     * Entry-gate result-bank bound (profile-selected): a binding's
     * results ride the same register banks as its arguments, so the
     * word and reference lanes each fit {@code Abi.REGISTER_CAPACITY}.
     * Zero-width void positions ride no lane. Mirrors the argument
     * gate in admitBind; fires before the body
     * (Spec/arity/result-count) checks.
     */
    void resultCapacity(List<Rep> typeReps) throws Refusal {
      if (typeReps == null) {
        return;
      }
      int words = 0;
      int refs = 0;
      for (Rep r : typeReps) {
        if (r.isVoid()) {
          continue;
        }
        if (r.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
      if (words > Abi.ADMITTED_LANE_CAPACITY || refs > Abi.ADMITTED_LANE_CAPACITY) {
        // See Note [Frozen admitted-lane capacity] in Abi.
        refuse("more results than registers (" + Abi.ADMITTED_LANE_CAPACITY + " per lane)");
      }
    }

    /**
     * ADR 0015 version 2: {@code capi unsafe} label {@link #H1_WRITE_LABEL},
     * arguments {@code int}, {@code addr}, {@code word}, {@code void#}, result {@code [int]}.
     */
    boolean h1Write(OpE op) {
      Op o = op.op();
      if (!H1_WRITE_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT.equals(op.resultReps())) {
        return false;
      }
      List<Rep> fd = argReps(op.args().get(0));
      List<Rep> addr = argReps(op.args().get(1));
      List<Rep> count = argReps(op.args().get(2));
      List<Rep> token = argReps(op.args().get(3));
      if (!ONE_INT.equals(fd) || !ONE_ADDR.equals(addr) || !ONE_WORD.equals(count)) {
        return false;
      }
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /** ADR 0015 v4 MD5 row: exact ccall-unsafe-static void shapes, lanes checked. */
    boolean md5Foreign(OpE op) {
      Op o = op.op();
      if (!MD5_INIT_LABEL.equals(o.name())
          && !MD5_UPDATE_LABEL.equals(o.name())
          && !MD5_FINAL_LABEL.equals(o.name())) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || !op.resultReps().isEmpty()) {
        return false;
      }
      int argc = MD5_INIT_LABEL.equals(o.name()) ? 2 : MD5_UPDATE_LABEL.equals(o.name()) ? 4 : 3;
      if (op.args().size() != argc) {
        return false;
      }
      for (int i = 0; i < argc - 1; i++) {
        List<Rep> want = (i == 2) ? ONE_INT32 : ONE_ADDR;
        if (!want.equals(argReps(op.args().get(i)))) {
          return false;
        }
      }
      List<Rep> token = argReps(op.args().get(argc - 1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * IPE-META-001 row: exact {@code foreign ccall safe static}
     * {@code lookupIPE} with two ADDR lanes plus the VOID token and a
     * WORD8 result. The only admitted IPE surface; primcall spellings,
     * other labels, arities, and reps stay refused.
     */
    boolean ipeForeign(OpE op) {
      Op o = op.op();
      if (!IPE_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"safe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_WORD8.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI iconv row: exact {@code foreign ccall unsafe static}
     * {@code localeEncoding} with the VOID token only and an ADDR
     * result. Any other label, conv, safety, target, function flag,
     * arity, or result rep stays refused.
     */
    boolean iconvLocaleEncoding(OpE op) {
      Op o = op.op();
      if (!ICONV_LOCALE_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI iconv rows: exact {@code foreign ccall unsafe static}
     * {@code hs_iconv_open} with two ADDR codesets plus the VOID token
     * and an INT64 result, and {@code hs_iconv_close} with the INT64
     * session id plus the VOID token and an INT32 result. Any other
     * label, conv, safety, target, function flag, arity, lane, or result
     * rep stays refused. The runtime validates NATIVE/open/NUL for open
     * and fails closed otherwise; no F-A2 state is involved in either.
     */
    boolean iconvOpen(OpE op) {
      Op o = op.op();
      if (!ICONV_OPEN_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      List<Rep> to = argReps(op.args().get(0));
      List<Rep> from = argReps(op.args().get(1));
      List<Rep> token = argReps(op.args().get(2));
      return to != null
          && ONE_ADDR.equals(to)
          && from != null
          && ONE_ADDR.equals(from)
          && token != null
          && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    boolean iconvClose(OpE op) {
      Op o = op.op();
      if (!ICONV_CLOSE_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      List<Rep> cd = argReps(op.args().get(0));
      List<Rep> token = argReps(op.args().get(1));
      return cd != null
          && ONE_INT64.equals(cd)
          && token != null
          && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI iconv row: exact {@code foreign ccall unsafe static}
     * {@code hs_iconv} with an INT64 session id, four ADDR cells
     * (inbuf, inleft, outbuf, outleft positionally) plus the VOID
     * token, and a WORD64 result. Any other label, conv, safety,
     * target, function flag, arity, or rep stays refused.
     */
    boolean iconvConvert(OpE op) {
      Op o = op.op();
      if (!ICONV_CONVERT_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 6
          || !ONE_WORD64.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT64.equals(argReps(op.args().get(0)))) {
        return false;
      }
      for (int i = 1; i <= 4; i++) {
        if (!ONE_ADDR.equals(argReps(op.args().get(i)))) {
          return false;
        }
      }
      List<Rep> token = argReps(op.args().get(5));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
     * {@code __hscore_get_errno} with the VOID token only and an INT32
     * result. Any other label, conv, safety, target, function flag,
     * arity, or result rep stays refused.
     */
    boolean fdGetErrno(OpE op) {
      Op o = op.op();
      if (!FD_ERRNO_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W254 timer/wakeup/errno rows: exact {@code foreign ccall unsafe
     * static} {@code (int32, void#) -> []} shapes under the three
     * pinned labels (see {@link #TIMER_MANAGER_CONTROL_FD_LABEL}).
     * The fd/value rides the int32 lane; the token is the VOID state
     * token; the result is empty ({@code IO ()}). The two fd setters
     * and the errno setter share one shape predicate each (the label
     * is the only difference); every other conv, safety, target,
     * label, function flag, arity, or rep stays refused (in
     * particular the safe/interruptible/capi twins and any
     * non-empty result).
     */
    boolean timerManagerControlFd(OpE op) {
      return voidInt32Foreign(op, TIMER_MANAGER_CONTROL_FD_LABEL);
    }

    /**
     * W254 I/O-manager wakeup-fd row (see {@link #timerManagerControlFd}).
     */
    boolean ioManagerWakeupFd(OpE op) {
      return voidInt32Foreign(op, IO_MANAGER_WAKEUP_FD_LABEL);
    }

    /**
     * W260 I/O-manager control-fd row (see {@link #timerManagerControlFd}
     * for the shared shape): exact {@code foreign ccall unsafe static}
     * {@code (int32, void#) -> []} under {@code setIOManagerControlFd}.
     */
    boolean ioManagerControlFd(OpE op) {
      return voidInt32Foreign(op, IO_MANAGER_CONTROL_FD_LABEL);
    }

    /**
     * W254 errno-setter row: the write twin of {@link #fdGetErrno}
     * (see {@link #timerManagerControlFd} for the shared shape).
     */
    boolean fdSetErrno(OpE op) {
      return voidInt32Foreign(op, FD_SET_ERRNO_LABEL);
    }

    /**
     * Shared W254 void-setter shape: exact {@code foreign ccall unsafe
     * static} {@code (int32, void#) -> []} under one pinned label.
     */
    boolean voidInt32Foreign(OpE op, String label) {
      Op o = op.op();
      if (!label.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !List.of().equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe static}
     * {@code rtsSupportsBoundThreads} with the VOID token only and
     * an INT result. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean fdBoundThreads(OpE op) {
      Op o = op.op();
      if (!FD_BOUND_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * ADR 0015 v6 clock row: exact {@code foreign ccall unsafe static}
     * {@code getMonotonicNSec} with the VOID token only and a WORD64
     * result. Any other label, conv, safety, target, function flag,
     * arity, or rep stays refused.
     */
    boolean clockMonotonicNsec(OpE op) {
      Op o = op.op();
      if (!CLOCK_MONOTONIC_NSEC_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_WORD64.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * Goal 0031 S0 managed-span rows: the exact {@code foreign ccall
     * unsafe static} function shapes {@code ghcjvm_s0_realm_v1(void#)
     * -> word}, {@code ghcjvm_s0_capture_v1(unlifted, int, int, void#)
     * -> word}, {@code ghcjvm_s0_writeback_v1(word, word, unlifted,
     * int, int, void#) -> int}, and {@code ghcjvm_s0_release_v1(word,
     * word, void#) -> int}. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean s0ManagedSnapshotForeign(OpE op) {
      Op o = op.op();
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      String label = o.name();
      if (S0_REALM_LABEL.equals(label)) {
        if (op.args().size() != 1 || !ONE_WORD.equals(op.resultReps())) {
          return false;
        }
        List<Rep> token = argReps(op.args().get(0));
        return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
      }
      if (S0_CAPTURE_LABEL.equals(label)) {
        if (op.args().size() != 4 || !ONE_WORD.equals(op.resultReps())) {
          return false;
        }
        if (!ONE_UNLIFTED.equals(argReps(op.args().get(0)))
            || !ONE_INT.equals(argReps(op.args().get(1)))
            || !ONE_INT.equals(argReps(op.args().get(2)))) {
          return false;
        }
        List<Rep> token = argReps(op.args().get(3));
        return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
      }
      if (S0_WRITEBACK_LABEL.equals(label)) {
        if (op.args().size() != 6 || !ONE_INT.equals(op.resultReps())) {
          return false;
        }
        if (!ONE_WORD.equals(argReps(op.args().get(0)))
            || !ONE_WORD.equals(argReps(op.args().get(1)))
            || !ONE_UNLIFTED.equals(argReps(op.args().get(2)))
            || !ONE_INT.equals(argReps(op.args().get(3)))
            || !ONE_INT.equals(argReps(op.args().get(4)))) {
          return false;
        }
        List<Rep> token = argReps(op.args().get(5));
        return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
      }
      if (S0_RELEASE_LABEL.equals(label)) {
        if (op.args().size() != 3 || !ONE_INT.equals(op.resultReps())) {
          return false;
        }
        if (!ONE_WORD.equals(argReps(op.args().get(0)))
            || !ONE_WORD.equals(argReps(op.args().get(1)))) {
          return false;
        }
        List<Rep> token = argReps(op.args().get(2));
        return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
      }
      return false;
    }

    /**
     * Goal 0027 {@code performGC} rows: the exact {@code foreign ccall
     * safe static} function shapes {@code performMajorGC(void#)},
     * {@code performBlockingMajorGC(void#)}, and {@code performGC(void#)},
     * each with no result. Any other label, conv, safety, target,
     * function flag, arity, token rep, or result rep stays refused.
     */
    boolean performGcForeign(OpE op) {
      Op o = op.op();
      String label = o.name();
      // W297: the performGC_ alias admits safe|unsafe; the Mem trio
      // stays safe-only (pinned declarations).
      boolean alias = PERFORM_GC_UNDERSCORE_LABEL.equals(label);
      if (!"ccall".equals(o.conv())
          || !("safe".equals(o.safety()) || (alias && "unsafe".equals(o.safety())))
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      if (!alias && !PERFORM_MAJOR_GC_LABEL.equals(label)
          && !PERFORM_BLOCKING_MAJOR_GC_LABEL.equals(label)
          && !PERFORM_GC_LABEL.equals(label)) {
        return false;
      }
      if (op.args().size() != 1 || !op.resultReps().isEmpty()) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign capi unsafe static}
     * wrapper23 {@code read} with INT32 fd, ADDR buf, WORD64 count,
     * the VOID token, and an INT64 result. Wrapper22 (safe),
     * non-function, and any other label/conv/safety/target/arity/
     * rep stays refused.
     */
    boolean fdReadUnsafe(OpE op) {
      Op o = op.op();
      if (!FD_READ_UNSAFE_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_WORD64.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign capi unsafe static}
     * wrapper21 {@code write} with INT32 fd, ADDR buf, WORD64 count,
     * the VOID token, and an INT64 result. Wrapper20 (safe),
     * non-function, and any other label/conv/safety/target/arity/
     * rep stays refused.
     */
    boolean fdWriteUnsafe(OpE op) {
      Op o = op.op();
      if (!FD_WRITE_UNSAFE_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_WORD64.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign capi safe static}
     * wrapper22 {@code read} with INT32 fd, ADDR buf, WORD64 count,
     * the VOID token, and an INT64 result. Wrapper23 (unsafe),
     * non-function, and any other label/conv/safety/target/arity/
     * rep stays refused.
     */
    boolean fdReadSafe(OpE op) {
      Op o = op.op();
      if (!FD_READ_SAFE_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"safe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_WORD64.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign capi safe static}
     * wrapper20 {@code write} with INT32 fd, ADDR buf, WORD64 count,
     * the VOID token, and an INT64 result. Wrapper21 (unsafe),
     * non-function, and any other label/conv/safety/target/arity/
     * rep stays refused.
     */
    boolean fdWriteSafe(OpE op) {
      Op o = op.op();
      if (!FD_WRITE_SAFE_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"safe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_WORD64.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI termios rows: exact {@code foreign ccall unsafe
     * static} field shapes: {@code __hscore_lflag} is {@code
     * (ADDR, VOID) -> [WORD64]}, {@code __hscore_poke_lflag} is
     * {@code (ADDR, WORD64, VOID) -> []}, {@code __hscore_ptr_c_cc}
     * is {@code (ADDR, VOID) -> [ADDR]}. Any other label, conv,
     * safety, target, function flag, arity, or rep stays refused.
     */
    boolean termiosField(OpE op) {
      Op o = op.op();
      String name = o.name();
      List<Rep> wantArgs;
      List<Rep> wantResults;
      if (TERMIOS_LFLAG_LABEL.equals(name)) {
        wantArgs = ONE_ADDR;
        wantResults = ONE_WORD64;
      } else if (TERMIOS_POKE_LFLAG_LABEL.equals(name)) {
        wantArgs = ARGS_ADDR_WORD64;
        wantResults = List.of();
      } else if (TERMIOS_PTR_C_CC_LABEL.equals(name)) {
        wantArgs = ONE_ADDR;
        wantResults = ONE_ADDR;
      } else {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != wantArgs.size() + 1
          || !wantResults.equals(op.resultReps())) {
        return false;
      }
      for (int i = 0; i < wantArgs.size(); i++) {
        if (!isOne(argReps(op.args().get(i)), wantArgs.get(i))) {
          return false;
        }
      }
      List<Rep> token = argReps(op.args().get(wantArgs.size()));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI termios rows: exact {@code foreign ccall unsafe
     * static} nullary {@code (VOID) -> [INT32]} constant shapes
     * for {@code __hscore_icanon}, {@code __hscore_echo}, {@code
     * __hscore_vmin}, {@code __hscore_vtime}, {@code
     * __hscore_tcsanow}, {@code __hscore_sigttou}, and {@code
     * __hscore_sig_block} and {@code __hscore_sig_setmask}
     * (HsBase termios/signal constants). Any other label, conv,
     * safety, target, function flag, arity, or rep stays refused.
     */
    boolean termiosConst(OpE op) {
      Op o = op.op();
      String name = o.name();
      if (!TERMIOS_ICANON_LABEL.equals(name)
          && !TERMIOS_ECHO_LABEL.equals(name)
          && !TERMIOS_VMIN_LABEL.equals(name)
          && !TERMIOS_VTIME_LABEL.equals(name)
          && !TERMIOS_TCSANOW_LABEL.equals(name)
          && !TERMIOS_SIGTTOU_LABEL.equals(name)
          && !TERMIOS_SIG_BLOCK_LABEL.equals(name)
          && !TERMIOS_SIG_SETMASK_LABEL.equals(name)) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI termios rows: exact {@code foreign ccall unsafe
     * static} nullary {@code (VOID) -> [INT]} size shapes for
     * {@code __hscore_sizeof_termios}, {@code __hscore_sizeof_stat},
     * {@code __hscore_sizeof_sigset_t}, and {@code __hscore_bufsiz}.
     * The SAFE {@code __hscore_sizeof_siginfo_t} word64 shape is
     * NOT admitted here (safe-call lowering decision owed). Any
     * other label, conv, safety, target, function flag, arity, or
     * rep stays refused.
     */
    boolean termiosSize(OpE op) {
      Op o = op.op();
      String name = o.name();
      if (!TERMIOS_SIZEOF_TERMIOS_LABEL.equals(name)
          && !TERMIOS_SIZEOF_STAT_LABEL.equals(name)
          && !TERMIOS_SIZEOF_SIGSET_LABEL.equals(name)
          && !TERMIOS_BUFSIZ_LABEL.equals(name)) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI tcgetattr row: exact {@code foreign capi unsafe
     * static} function {@code (int32, addr, void#) -> int32}
     * under the pinned ZC10 wrapper label. Any other label,
     * conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean tcgetattrWrapper(OpE op) {
      Op o = op.op();
      if (!TCGETATTR_WRAPPER_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI sigemptyset row: exact {@code foreign capi unsafe
     * static} function {@code (addr, void#) -> int32} under the
     * pinned ZC13 wrapper label. Any other label, conv, safety,
     * target, function flag, arity, or rep stays refused.
     */
    boolean sigemptysetWrapper(OpE op) {
      Op o = op.op();
      if (!SIGEMPTYSET_WRAPPER_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI sigaddset row: exact {@code foreign capi unsafe
     * static} function {@code (addr, int32, void#) -> int32}
     * under the pinned ZC12 wrapper label. Any other label,
     * conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean sigaddsetWrapper(OpE op) {
      Op o = op.op();
      if (!SIGADDSET_WRAPPER_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI sigprocmask row: exact {@code foreign capi unsafe
     * static} function {@code (int32, addr, addr, void#) ->
     * int32} under the pinned ZC11 wrapper label. Any other
     * label, conv, safety, target, function flag, arity, or rep
     * stays refused.
     */
    boolean sigprocmaskWrapper(OpE op) {
      Op o = op.op();
      if (!SIGPROCMASK_WRAPPER_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_ADDR.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI tcsetattr row: exact {@code foreign capi unsafe
     * static} function {@code (int32, int32, addr, void#) ->
     * int32} under the pinned ZC9 wrapper label. Any other
     * label, conv, safety, target, function flag, arity, or rep
     * stays refused.
     */
    boolean tcsetattrWrapper(OpE op) {
      Op o = op.op();
      if (!TCSETATTR_WRAPPER_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))
          || !ONE_ADDR.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI saved-termios rows: exact {@code foreign ccall
     * unsafe static} functions {@code (int32, void#) -> addr}
     * (get) and {@code (int32, addr, void#) -> []} (set) under
     * the pinned labels. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean savedTermios(OpE op) {
      Op o = op.op();
      String name = o.name();
      boolean get = SAVED_TERMIOS_GET_LABEL.equals(name);
      boolean set = SAVED_TERMIOS_SET_LABEL.equals(name);
      if (!get && !set) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != (get ? 2 : 3)
          || !(get ? ONE_ADDR : List.of()).equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))) {
        return false;
      }
      if (set && !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(get ? 1 : 2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI malloc rows: exact {@code foreign ccall unsafe
     * static} functions {@code (word64, void#) -> addr}
     * (malloc) and {@code (addr, void#) -> []} (free) under the
     * pinned labels. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean mallocFree(OpE op) {
      Op o = op.op();
      String name = o.name();
      boolean alloc = MALLOC_LABEL.equals(name);
      boolean release = FREE_LABEL.equals(name);
      if (!alloc && !release) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !(alloc ? ONE_ADDR : List.of()).equals(op.resultReps())) {
        return false;
      }
      Rep want = alloc ? Rep.WORD64 : Rep.ADDR;
      if (!isOne(argReps(op.args().get(0)), want)) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W252-09 pinned alloc rows: exact {@code foreign ccall unsafe static}
     * functions {@code (word64|int64, word64|int64, void#) -> addr}
     * (calloc), {@code (addr, word64|int64, void#) -> addr} (realloc), and
     * {@code (addr, void#) -> []} (freeHaskellFunctionPtr) under the pinned
     * labels. Size lanes accept word64 or int64 (both ride the long lane;
     * negative int64 sizes refuse at runtime in the leg). Any other label,
     * conv, safety, target, function flag, arity, or rep stays refused.
     * See Note [W252-09 Pinned alloc family] in MallocOps.
     */
    boolean callocForeign(OpE op) {
      Op o = op.op();
      if (!CALLOC_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!isWord64orInt64(argReps(op.args().get(0)))
          || !isWord64orInt64(argReps(op.args().get(1)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(2)));
    }

    boolean reallocForeign(OpE op) {
      Op o = op.op();
      if (!REALLOC_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !isWord64orInt64(argReps(op.args().get(1)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(2)));
    }

    boolean freeHaskellFunPtrForeign(OpE op) {
      Op o = op.op();
      if (!FREE_HASKELL_FUN_PTR_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !List.of().equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(1)));
    }

    /**
     * W261 {@code createAdjustor} row: exact {@code foreign ccall unsafe
     * static} function {@code (addr, addr, addr, void#) -> addr} under the
     * pinned label. Args 0/1/2 are the stable-pointer carrier, wrapper
     * pointer, and type-string lanes (all {@code addr}); arg 3 is the
     * state token. Any other label, conv, safety, target, function flag,
     * arity (including the hypothetical 5-arg cconv-prefixed shape), or
     * rep stays refused. See {@link #CREATE_ADJUSTOR_LABEL}.
     */
    boolean createAdjustorForeign(OpE op) {
      Op o = op.op();
      if (!CREATE_ADJUSTOR_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_ADDR.equals(argReps(op.args().get(2)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(3)));
    }

    /** Word64-or-Int64 size lane (both ride the long lane). */
    boolean isWord64orInt64(List<Rep> reps) {
      return ONE_WORD64.equals(reps) || ONE_INT64.equals(reps);
    }

    /**
     * UTF8-HANDLES memmove row: exact {@code foreign ccall unsafe
     * static} function {@code (addr, addr, word64, void#) -> addr}
     * under the pinned label. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean memmoveCopy(OpE op) {
      Op o = op.op();
      if (!MEMMOVE_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_WORD64.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * EVENT-ARRAY memcpy row: exact {@code foreign ccall unsafe
     * static} function {@code (addr, addr, intlen, void#) -> addr}
     * under the pinned label, where {@code intlen} is any single C
     * integer lane (see {@link #intSizeLane}): the pinned
     * boot-archive shapes pass {@code word64}/{@code int64}, while
     * base call sites passing C size types ({@code CSize} as {@code
     * word}, {@code CInt} as {@code int32}, plain {@code Int#} as
     * {@code int}) arrive on the narrower lanes the Pixel {@code
     * temurin-jar} sweep refuses (28 hits, all {@code memcpy}). The
     * bases stay reference-lane; every integer lane rides the long
     * lane at the call site and negative signed lengths refuse at
     * runtime in the leg. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused (in particular
     * float/double lanes, which do not ride the long lane, and any
     * non-addr result).
     */
    boolean memcpyCopy(OpE op) {
      Op o = op.op();
      if (!MEMCPY_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      // W275-s1b: Data.Array.Base passes MutableByteArray#/ByteArray#
      // (UNLIFTED carriers) instead of Addr# bases (pinned array-0.5.8.0
      // interface: memcpy :: MutableByteArray# s -> ByteArray# -> Word64#
      // -> Addr#). Both lanes are single reference carriers; Codegen
      // converts unlifted bases through the ByteArrayOps contents legs.
      if (!addrOrUnliftedLane(argReps(op.args().get(0)))
          || !addrOrUnliftedLane(argReps(op.args().get(1)))) {
        return false;
      }
      if (!intSizeLane(argReps(op.args().get(2)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(3)));
    }

    /** W275-s1b memcpy base lane: one Addr# or one unlifted array carrier. */
    boolean addrOrUnliftedLane(List<Rep> reps) {
      return ONE_ADDR.equals(reps) || ONE_UNLIFTED.equals(reps);
    }

    /**
     * W275-s1b process rows (see {@link #PROCESS_GET_EXIT_LABEL}): exact
     * {@code foreign ccall static} shapes under the three pinned labels.
     * The handle lane is Int32 (PHANDLE = CPid), the result is Int32, and
     * the exit-code out-pointer (where present) is Addr. Any other label,
     * conv, safety, target, function flag, arity, or rep stays refused.
     */
    boolean processForeign(OpE op) {
      Op o = op.op();
      String label = o.name();
      // W297: pinned waitForProcess is ccall interruptible (see the
      // PROCESS_WAIT_LABEL row above); unsafe|safe remain for all three.
      boolean waitInterruptible = PROCESS_WAIT_LABEL.equals(label)
          && "interruptible".equals(o.safety());
      if (!isProcessLabel(label)
          || !"ccall".equals(o.conv())
          || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()) || waitInterruptible)
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() < 2
          || op.args().size() > 3
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))) {
        return false;
      }
      if (PROCESS_TERMINATE_LABEL.equals(label)) {
        return op.args().size() == 2 && foreignToken(argReps(op.args().get(1)));
      }
      if (PROCESS_GET_EXIT_LABEL.equals(label)) {
        return op.args().size() == 3
            && ONE_ADDR.equals(argReps(op.args().get(1)))
            && foreignToken(argReps(op.args().get(2)));
      }
      // waitForProcess: out-pointer twin or direct-return shape.
      if (op.args().size() == 3) {
        return ONE_ADDR.equals(argReps(op.args().get(1)))
            && foreignToken(argReps(op.args().get(2)));
      }
      return op.args().size() == 2 && foreignToken(argReps(op.args().get(1)));
    }

    /**
     * W275-s1b ASCII rows (see {@link #ASCII_INT_DEC_LABEL}): exact
     * {@code foreign ccall unsafe static} shapes {@code (value, addr,
     * void#)} with the per-label value lane, returning {@code [addr]}
     * except the padded18 twin, which returns no result. Any other
     * label, conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean asciiForeign(OpE op) {
      Op o = op.op();
      String label = o.name();
      if (!isAsciiLabel(label)
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3) {
        return false;
      }
      List<Rep> wantLane;
      if (ASCII_INT_DEC_LABEL.equals(label)
          || ASCII_INT_DEC_PADDED9_LABEL.equals(label)) {
        wantLane = ONE_INT32;
      } else if (ASCII_UINT_DEC_LABEL.equals(label)
          || ASCII_UINT_HEX_LABEL.equals(label)) {
        wantLane = ONE_WORD32;
      } else if (ASCII_LL_UINT_DEC_LABEL.equals(label)
          || ASCII_LL_UINT_HEX_LABEL.equals(label)) {
        wantLane = ONE_WORD64;
      } else {
        wantLane = ONE_INT64;
      }
      boolean padded = ASCII_LL_INT_DEC_PADDED18_LABEL.equals(label)
          || ASCII_INT_DEC_PADDED9_LABEL.equals(label);
      if (padded ? !op.resultReps().isEmpty() : !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      return wantLane.equals(argReps(op.args().get(0)))
          && ONE_ADDR.equals(argReps(op.args().get(1)))
          && foreignToken(argReps(op.args().get(2)));
    }

    /**
     * W276 text rows (see {@link #TEXT_IS_ASCII_LABEL}): exact
     * {@code foreign ccall unsafe static} shapes with the pinned
     * {@code text-2.1.3} reps. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused, so every unknown
     * {@code _hs_*} name still dies in {@code needFeature}.
     */
    boolean textForeign(OpE op) {
      Op o = op.op();
      String label = o.name();
      if (!isTextLabel(label)
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      if (TEXT_IS_ASCII_LABEL.equals(label)) {
        return op.args().size() == 3
            && ONE_WORD64.equals(op.resultReps())
            && ONE_ADDR.equals(argReps(op.args().get(0)))
            && ONE_ADDR.equals(argReps(op.args().get(1)))
            && foreignToken(argReps(op.args().get(2)));
      }
      if (TEXT_IS_ASCII_OFFSET_LABEL.equals(label)) {
        return op.args().size() == 4
            && ONE_WORD64.equals(op.resultReps())
            && ONE_UNLIFTED.equals(argReps(op.args().get(0)))
            && ONE_WORD64.equals(argReps(op.args().get(1)))
            && ONE_WORD64.equals(argReps(op.args().get(2)))
            && foreignToken(argReps(op.args().get(3)));
      }
      if (TEXT_MEASURE_OFF_LABEL.equals(label)) {
        return op.args().size() == 5
            && ONE_INT64.equals(op.resultReps())
            && ONE_UNLIFTED.equals(argReps(op.args().get(0)))
            && ONE_WORD64.equals(argReps(op.args().get(1)))
            && ONE_WORD64.equals(argReps(op.args().get(2)))
            && ONE_WORD64.equals(argReps(op.args().get(3)))
            && foreignToken(argReps(op.args().get(4)));
      }
      if (TEXT_MEMCHR_LABEL.equals(label)) {
        return op.args().size() == 5
            && ONE_INT64.equals(op.resultReps())
            && ONE_UNLIFTED.equals(argReps(op.args().get(0)))
            && ONE_WORD64.equals(argReps(op.args().get(1)))
            && ONE_WORD64.equals(argReps(op.args().get(2)))
            && ONE_WORD8.equals(argReps(op.args().get(3)))
            && foreignToken(argReps(op.args().get(4)));
      }
      return TEXT_REVERSE_LABEL.equals(label)
          && op.args().size() == 5
          && op.resultReps().isEmpty()
          && ONE_UNLIFTED.equals(argReps(op.args().get(0)))
          && ONE_UNLIFTED.equals(argReps(op.args().get(1)))
          && ONE_WORD64.equals(argReps(op.args().get(2)))
          && ONE_WORD64.equals(argReps(op.args().get(3)))
          && foreignToken(argReps(op.args().get(4)));
    }

    /**
     * W254 memcpy length lane: any single C integer rep ({@code int},
     * {@code int8}, {@code int16}, {@code int32}, {@code int64},
     * {@code word}, {@code word8}, {@code word16}, {@code word32},
     * {@code word64}). All ride the long lane at the call site, so
     * the {@code (J)} length edge in {@link Codegen#emitMemcpyCopy}
     * needs no conversion; negative signed values refuse at runtime
     * in {@code MemMoveOps.move}/{@code AddrCopyOps}. Float, double,
     * vector, reference, and void lanes stay refused.
     */
    boolean intSizeLane(List<Rep> reps) {
      if (reps == null || reps.size() != 1) {
        return false;
      }
      return switch (reps.get(0).kind()) {
        case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> true;
        default -> false;
      };
    }

    /**
     * ENVIRONMENT getenv row: exact {@code foreign ccall unsafe
     * static} function {@code (addr, void#) -> addr} under the pinned
     * label. The name stays reference-lane; the result is an
     * {@code Addr#} (null when unset). Any other label, conv, safety,
     * target, function flag, arity, or rep stays refused.
     */
    boolean getenvForeign(OpE op) {
      Op o = op.op();
      if (!GETENV_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(1)));
    }

    /**
     * W260 environment write rows (T5930): exact {@code foreign ccall
     * unsafe static} {@code setenv(addr, addr, int32, void#) -> int32}
     * and {@code __hsbase_unsetenv(addr, void#) -> int32}. The
     * overwrite lane is int32 (CInt), never word64; the result is the
     * int32 C status, never void or addr. Any other label, conv,
     * safety, target, function flag, arity, or rep stays refused.
     */
    boolean setenvForeign(OpE op) {
      Op o = op.op();
      if (!SETENV_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_INT32.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /** W260 unsetenv row (see {@link #setenvForeign}). */
    boolean unsetenvForeign(OpE op) {
      Op o = op.op();
      if (!UNSETENV_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * LIBM rows (see {@link #LIBM_DOUBLE_LABELS} / {@link
     * #LIBM_FLOAT_LABELS}): exact {@code foreign ccall unsafe static}
     * function shapes {@code (double[, double], void#) -> double} /
     * {@code (float[, float], void#) -> float} under the pinned labels,
     * plus the identical {@code foreign capi unsafe static} shapes
     * under GHC's generated wrapper labels (see {@link #libmStem}):
     * boot rows ride bare {@code ccall} labels, user-module capi rows
     * (cgrun078) ride wrapper symbols for the same frozen stems.
     * Unary labels take one value lane plus the state token; {@code
     * pow}/{@code powf} take two value lanes plus the token. Any other
     * label, conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean libmForeign(OpE op) {
      Op o = op.op();
      String label = o.name();
      String stem = libmStem(label);
      boolean carrierOk = stem != null
          && (("ccall".equals(o.conv()) && stem.equals(label))
              || ("capi".equals(o.conv()) && !stem.equals(label)));
      if (!carrierOk
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      boolean binary;
      List<Rep> wantLane;
      if (LIBM_POW_LABEL.equals(stem)) {
        wantLane = ONE_DOUBLE;
        binary = true;
      } else if (LIBM_POWF_LABEL.equals(stem)) {
        wantLane = ONE_FLOAT;
        binary = true;
      } else if (LIBM_DOUBLE_LABELS.contains(stem)) {
        wantLane = ONE_DOUBLE;
        binary = false;
      } else {
        wantLane = ONE_FLOAT;
        binary = false;
      }
      int argc = binary ? 3 : 2;
      if (op.args().size() != argc || !wantLane.equals(op.resultReps())) {
        return false;
      }
      if (!wantLane.equals(argReps(op.args().get(0)))) {
        return false;
      }
      if (binary && !wantLane.equals(argReps(op.args().get(1)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(argc - 1)));
    }

    /**
     * CSTRING strlen row: exact {@code foreign ccall unsafe static}
     * function {@code (addr, void#) -> int} under the pinned label.
     * Any other label, conv, safety, target, function flag, arity, or
     * rep stays refused.
     */
    boolean strlenCString(OpE op) {
      Op o = op.op();
      // W298: boot c_strlen returns CSize (word64 on LP64); admit the
      // int/int64/word64 result lanes over the same CStringOps leg.
      boolean resultOk = ONE_INT.equals(op.resultReps())
          || ONE_INT64.equals(op.resultReps())
          || ONE_WORD64.equals(op.resultReps());
      if (!STRLEN_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !resultOk) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * MEMCMP row (see {@link #MEMCMP_LABEL}): exact {@code foreign ccall
     * unsafe static} function {@code memcmp} with shape {@code (addr,
     * addr, word, void#) -> int32}. The two bases stay reference-lane
     * and the length accepts any single word rep, mirroring {@code
     * MemchrIntrinsic} lane reads; the result stays {@code int32}.
     */
    boolean memcmpForeign(OpE op) {
      Op o = op.op();
      if (!MEMCMP_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !wordLane(argReps(op.args().get(2)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(3)));
    }

    /**
     * MEMCHR row (see {@link #MEMCHR_LABELS}): exact {@code foreign ccall
     * unsafe static} function {@code memchr} (plus the covered wrapper
     * spellings) with shape {@code (addr, word, word, void#) -> addr}.
     * The base stays reference-lane and the needle and length accept any
     * single word rep, mirroring {@code MemchrIntrinsic} lane reads.
     */
    boolean memchrForeign(OpE op) {
      Op o = op.op();
      if (!MEMCHR_LABELS.contains(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !wordLane(argReps(op.args().get(1)))
          || !wordLane(argReps(op.args().get(2)))) {
        return false;
      }
      return foreignToken(argReps(op.args().get(3)));
    }

    /**
     * One value lane that is neither a reference nor zero-width: the
     * admission mirror of the intrinsic word-lane read (a word local or
     * a word literal). Vector and lifted lanes stay refused.
     */
    boolean wordLane(List<Rep> reps) {
      return reps != null && reps.size() == 1 && !reps.get(0).isRef() && !reps.get(0).isVoid();
    }

    /**
     * The zero-width {@code State#} token: no reps (the {@code void#}
     * external declares none) or one explicit void rep.
     */
    boolean foreignToken(List<Rep> token) {
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * FLOAT/DOUBLE-CLASSIFICATION rows: one exact-shape predicate per
     * pinned classifier label. The float five admit only {@code
     * foreign ccall unsafe static} {@code (float, void#) -> int};
     * the double five only {@code (double, void#) -> int}. Any other
     * label, conv, safety, target, function flag, arity, or rep
     * stays refused; in particular a float label never admits a
     * double lane and vice versa.
     */
    boolean floatNaN(OpE op) {
      return classifyShape(op, FLOAT_NAN_LABEL, Rep.FLOAT);
    }

    boolean floatInfinite(OpE op) {
      return classifyShape(op, FLOAT_INFINITE_LABEL, Rep.FLOAT);
    }

    boolean floatDenormal(OpE op) {
      return classifyShape(op, FLOAT_DENORMAL_LABEL, Rep.FLOAT);
    }

    boolean floatNegZero(OpE op) {
      return classifyShape(op, FLOAT_NEGZERO_LABEL, Rep.FLOAT);
    }

    boolean floatFinite(OpE op) {
      return classifyShape(op, FLOAT_FINITE_LABEL, Rep.FLOAT);
    }

    boolean doubleNaN(OpE op) {
      return classifyShape(op, DOUBLE_NAN_LABEL, Rep.DOUBLE);
    }

    boolean doubleInfinite(OpE op) {
      return classifyShape(op, DOUBLE_INFINITE_LABEL, Rep.DOUBLE);
    }

    boolean doubleDenormal(OpE op) {
      return classifyShape(op, DOUBLE_DENORMAL_LABEL, Rep.DOUBLE);
    }

    boolean doubleNegZero(OpE op) {
      return classifyShape(op, DOUBLE_NEGZERO_LABEL, Rep.DOUBLE);
    }

    boolean doubleFinite(OpE op) {
      return classifyShape(op, DOUBLE_FINITE_LABEL, Rep.DOUBLE);
    }

    private boolean classifyShape(OpE op, String label, Rep lane) {
      Op o = op.op();
      if (!label.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT.equals(op.resultReps())) {
        return false;
      }
      if (!isOne(argReps(op.args().get(0)), lane)) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fstat row: exact {@code foreign ccall unsafe
     * static} function {@code (int32, addr, void#) -> int32}
     * under the pinned label. Any other label, conv, safety,
     * target, function flag, arity, or rep stays refused.
     */
    boolean hscoreFstat(OpE op) {
      Op o = op.op();
      if (!FSTAT_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI stat-field rows: exact {@code foreign ccall
     * unsafe static} functions {@code (addr, void#) -> int32}
     * (st_dev), {@code (addr, void#) -> word64} (st_ino),
     * {@code (addr, void#) -> word16} (st_mode), and {@code
     * (addr, void#) -> int64} (st_size) under the pinned labels,
     * with an {@code ADDR} or {@code UNLIFTED} struct actual (see
     * the label note). Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean statFields(OpE op) {
      Op o = op.op();
      String name = o.name();
      boolean dev = ST_DEV_LABEL.equals(name);
      boolean ino = ST_INO_LABEL.equals(name);
      boolean mode = ST_MODE_LABEL.equals(name);
      boolean size = ST_SIZE_LABEL.equals(name);
      if (!dev && !ino && !mode && !size) {
        return false;
      }
      List<Rep> wantResults =
          dev
              ? ONE_INT32
              : ino ? ONE_WORD64 : mode ? ONE_WORD16 : ONE_INT64;
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !wantResults.equals(op.resultReps())) {
        return false;
      }
      List<Rep> struct = argReps(op.args().get(0));
      if (!ONE_ADDR.equals(struct) && !ONE_UNLIFTED.equals(struct)) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI mode-test rows: exact {@code foreign capi unsafe
     * static} functions {@code (word16, void#) -> int32} under
     * the six pinned S_ISxxx wrapper labels. Any other label,
     * conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean modeTests(OpE op) {
      Op o = op.op();
      String name = o.name();
      if (!S_ISDIR_LABEL.equals(name)
          && !S_ISREG_LABEL.equals(name)
          && !S_ISCHR_LABEL.equals(name)
          && !S_ISBLK_LABEL.equals(name)
          && !S_ISFIFO_LABEL.equals(name)
          && !S_ISSOCK_LABEL.equals(name)) {
        return false;
      }
      if (!"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_WORD16.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe
     * static} function {@code dup(int32, void#) -> int32}. Any
     * other label, conv, safety, target, function flag, arity,
     * or rep stays refused.
     */
    boolean fdDup(OpE op) {
      Op o = op.op();
      if (!FD_DUP_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI signal row: exact {@code foreign ccall unsafe static}
     * function {@code stg_sig_install(int32, int32, addr, void#) ->
     * int32} with a null-addr mask literal (the NULL-mask path). Any
     * other label, conv, safety, target, function flag, arity, rep,
     * or non-null mask stays refused.
     */
    boolean sigInstall(OpE op) {
      Op o = op.op();
      if (!SIG_INSTALL_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))
          || !ONE_ADDR.equals(argReps(op.args().get(2)))) {
        return false;
      }
      if (!(op.args().get(2) instanceof LitArg la) || !"null-addr".equals(la.lit().kind())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe
     * static} function {@code unlockFile(word64, void#) ->
     * int32}. Any other label, conv, safety, target, function
     * flag, arity, or rep stays refused.
     */
    boolean fdUnlock(OpE op) {
      Op o = op.op();
      if (!FD_UNLOCK_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_WORD64.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe
     * static} function {@code close(int32, void#) -> int32}.
     * Any other label, conv, safety, target, function flag,
     * arity, or rep stays refused.
     */
    boolean fdClose(OpE op) {
      Op o = op.op();
      if (!FD_CLOSE_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * ADR 0015 v7 libc stdio row: exact {@code foreign ccall unsafe
     * static} function {@code putchar(int8, void#) -> int32}. The
     * lexical INT8 character rides the long lane; the C int result
     * returns the same way. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean stdioPutchar(OpE op) {
      Op o = op.op();
      if (!STDIO_PUTCHAR_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT8.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe
     * static} function {@code isatty(int32, void#) -> int32}.
     * Any other label, conv, safety, target, function flag,
     * arity, or rep stays refused.
     */
    boolean fdIsatty(OpE op) {
      Op o = op.op();
      if (!FD_ISATTY_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign capi unsafe
     * static} function {@code (int32, int64, int32, void#) ->
     * int64} under the pinned ZC19 wrapper label. Any other
     * label, conv, safety, target, function flag, arity, or rep
     * stays refused.
     */
    boolean fdLseek(OpE op) {
      Op o = op.op();
      if (!FD_LSEEK_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT64.equals(argReps(op.args().get(1)))
          || !ONE_INT32.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W269 lseek64 row: exact {@code foreign ccall unsafe static}
     * {@code lseek64(int32, int64, int32, void#) -> int64}. Any other
     * label, conv (in particular the {@code capi} lseek wrapper),
     * safety, target, function flag, arity, or rep stays refused.
     */
    boolean fdLseek64(OpE op) {
      Op o = op.op();
      if (!FD_LSEEK64_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT64.equals(argReps(op.args().get(1)))
          || !ONE_INT32.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd rows: exact {@code foreign capi unsafe
     * static} nullary {@code (void#) -> int32} shapes under the
     * three pinned SEEK wrapper labels. Any other label, conv,
     * safety, target, function flag, arity, or rep stays refused.
     */
    boolean fdSeekConsts(OpE op) {
      Op o = op.op();
      String name = o.name();
      if (!SEEK_SET_LABEL.equals(name)
          && !SEEK_CUR_LABEL.equals(name)
          && !SEEK_END_LABEL.equals(name)) {
        return false;
      }
      if (!"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe
     * static} function {@code __hscore_ftruncate(int32, int64,
     * void#) -> int32}. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean fdFtruncate(OpE op) {
      Op o = op.op();
      if (!FD_FTRUNCATE_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT64.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall unsafe
     * static} function {@code dup2(int32, int32, void#) ->
     * int32}. Any other label, conv, safety, target, function
     * flag, arity, or rep stays refused.
     */
    boolean fdDup2(OpE op) {
      Op o = op.op();
      if (!FD_DUP2_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W250 fcntl flag/command const rows: exact {@code foreign ccall
     * unsafe static} nullary {@code (void#) -> int32} functions under
     * the nine pinned labels ({@code __hscore_f_getfl}, {@code
     * __hscore_f_setfl}, and the seven {@code __hscore_o_*} open-flag
     * consts). Any other label, conv, safety, target, function flag,
     * arity, or rep stays refused.
     */
    boolean fcntlFlagConst(OpE op) {
      Op o = op.op();
      String name = o.name();
      if (!FCNTL_GETFL_LABEL.equals(name)
          && !FCNTL_GETFD_LABEL.equals(name)
          && !FCNTL_DUPFD_LABEL.equals(name)
          && !FCNTL_SETFL_LABEL.equals(name)
          && !O_NONBLOCK_LABEL.equals(name)
          && !O_RDONLY_LABEL.equals(name)
          && !O_WRONLY_LABEL.equals(name)
          && !O_RDWR_LABEL.equals(name)
          && !O_APPEND_LABEL.equals(name)
          && !O_CREAT_LABEL.equals(name)
          && !O_CLOEXEC_LABEL.equals(name)
          && !O_NOFOLLOW_LABEL.equals(name)
          && !O_DIRECTORY_LABEL.equals(name)
          && !O_NOCTTY_LABEL.equals(name)) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W257 open/dir const rows: the five remaining pinned {@code
     * foreign ccall unsafe static} nullary consts ({@link #O_EXCL_LABEL},
     * {@link #O_TRUNC_LABEL}, {@link #O_BINARY_LABEL}, {@link
     * #F_SETFD_LABEL} with {@code (void#) -> int32}, {@link
     * #FD_CLOEXEC_LABEL} with {@code (void#) -> int64}). The {@code
     * CLong} close-on-exec bit rides the 64-bit lane on every Unix
     * profile; every other label, conv, safety, target, function flag,
     * arity, or rep stays refused.
     */
    boolean openDirConst(OpE op) {
      Op o = op.op();
      String name = o.name();
      boolean cloexec = FD_CLOEXEC_LABEL.equals(name);
      if (!cloexec
          && !O_EXCL_LABEL.equals(name)
          && !O_TRUNC_LABEL.equals(name)
          && !O_BINARY_LABEL.equals(name)
          && !F_SETFD_LABEL.equals(name)) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !(cloexec ? ONE_INT64.equals(op.resultReps()) : ONE_INT32.equals(op.resultReps()))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W262-01 getpid row: the exact {@code foreign ccall unsafe static}
     * function {@code getpid} ({@code c_getpid :: IO CPid}) with shape
     * {@code (void#) -> int32}. Any other label, conv, safety (in
     * particular the {@code safe}/{@code interruptible} twins GHC base
     * never emits), target, function flag, arity (in particular a
     * 0-arg shape or a non-void token), or rep (in particular
     * int64/float/addr results) stays refused.
     */
    boolean getpidForeign(OpE op) {
      Op o = op.op();
      if (!GETPID_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      return foreignToken(argReps(op.args().get(0)));
    }

    /**
     * W257 dir-unlink row: the exact {@code foreign ccall unsafe
     * static} function {@code unlink} ({@code c_unlink :: CString ->
     * IO CInt}) with shape {@code (addr, void#) -> int32}. Any other
     * label, conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean dirUnlink(OpE op) {
      Op o = op.op();
      if (!DIR_UNLINK_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W257 dir-realpath row: the exact {@code foreign ccall unsafe
     * static} function {@code realpath} ({@code c_realpath :: CString
     * -> CString -> IO CString}) with shape {@code (addr, addr, void#)
     * -> addr} (path plus the caller {@code allocaBytes 1024} buffer).
     * Any other label, conv, safety, target, function flag, arity, or
     * rep stays refused.
     */
    boolean dirRealpath(OpE op) {
      Op o = op.op();
      if (!DIR_REALPATH_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W280-s1b residual dir-path rows (see {@link #DIR_RMDIR_LABEL}):
     * exact {@code foreign ccall unsafe static} shapes under the five
     * pinned labels. {@code rmdir} is {@code (addr, void#) -> int32};
     * {@code rename}/{@code symlink} are {@code (addr, addr, void#) ->
     * int32}; {@code getcwd} is {@code (addr, word64, void#) -> addr};
     * {@code readlink} is {@code (addr, addr, word64, void#) -> int32}.
     * Any other label, conv, safety, target, function flag, arity, or
     * rep stays refused.
     */
    boolean dirPathForeign(OpE op) {
      Op o = op.op();
      String label = o.name();
      boolean rmdir = DIR_RMDIR_LABEL.equals(label);
      boolean rename = DIR_RENAME_LABEL.equals(label);
      boolean symlink = DIR_SYMLINK_LABEL.equals(label);
      boolean getcwd = DIR_GETCWD_LABEL.equals(label);
      boolean readlink = DIR_READLINK_LABEL.equals(label);
      if ((!rmdir && !rename && !symlink && !getcwd && !readlink)
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      if (rmdir) {
        if (op.args().size() != 2 || !ONE_INT32.equals(op.resultReps())
            || !ONE_ADDR.equals(argReps(op.args().get(0)))) {
          return false;
        }
      } else if (rename || symlink) {
        if (op.args().size() != 3 || !ONE_INT32.equals(op.resultReps())
            || !ONE_ADDR.equals(argReps(op.args().get(0)))
            || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
          return false;
        }
      } else if (getcwd) {
        if (op.args().size() != 3 || !ONE_ADDR.equals(op.resultReps())
            || !ONE_ADDR.equals(argReps(op.args().get(0)))
            || !ONE_WORD64.equals(argReps(op.args().get(1)))) {
          return false;
        }
      } else {
        if (op.args().size() != 4 || !ONE_INT32.equals(op.resultReps())
            || !ONE_ADDR.equals(argReps(op.args().get(0)))
            || !ONE_ADDR.equals(argReps(op.args().get(1)))
            || !ONE_WORD64.equals(argReps(op.args().get(2)))) {
          return false;
        }
      }
      List<Rep> token = argReps(op.args().get(op.args().size() - 1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W257 RTS-diagnostic row: the exact {@code foreign ccall unsafe
     * static} function {@code debugErrLn} ({@code c_debugErrLn ::
     * MutableByteArray# RealWorld -> IO ()}) with shape {@code
     * (unlifted, void#) -> []} (the NUL-terminated message built by
     * {@code mkMBA}). Any other label, conv, safety, target, function
     * flag, arity, or rep stays refused (the stdout twin
     * {@code debugLn} is its own W269 row, {@link #debugLn}).
     */
    boolean debugErrLn(OpE op) {
      Op o = op.op();
      if (!DEBUG_ERR_LN_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_UNLIFTED.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W250 fcntl-read row: exact {@code foreign capi unsafe static}
     * wrapper label {@code
     * ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl}
     * with shape {@code (int32, int32, void#) -> int32}. Any other
     * label, conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean fcntlRead(OpE op) {
      Op o = op.op();
      if (!FCNTL_READ_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W250 fcntl-write row: exact {@code foreign capi unsafe static}
     * wrapper label {@code
     * ghczuwrapperZC16ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl}
     * with shape {@code (int32, int32, int64, void#) -> int32} (the
     * third lane is the CLong arg). Any other label, conv, safety,
     * target, function flag, arity, or rep stays refused.
     */
    boolean fcntlWrite(OpE op) {
      Op o = op.op();
      if (!FCNTL_WRITE_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))
          || !ONE_INT64.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W253 OFD-lock row: exact {@code foreign capi interruptible
     * static} wrapper label {@code
     * ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl}
     * with shape {@code (int32, int32, addr, void#) -> int32} (the fd,
     * the OFD command, and the Linux-layout {@code struct flock}
     * storage). The interruptible safety is exact (pinned
     * {@code LinuxOFD.hsc} imports it interruptible); unsafe, safe,
     * and every other label, conv, target, function flag, arity, or
     * rep stays refused.
     */
    boolean fcntlOfdLock(OpE op) {
      Op o = op.op();
      if (!FCNTL_OFD_LOCK_LABEL.equals(o.name())
          || !"capi".equals(o.conv())
          || !"interruptible".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))
          || !ONE_ADDR.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W250 open row: exact {@code foreign ccall safe}, {@code
     * unsafe}, or {@code interruptible static} function
     * {@code __hscore_open(addr, int32, word32, void#) -> int32}
     * (the path, flags, and mode lanes). W298 widens safety to the
     * pinned unsafe shape ({@code GHC.Internal.System.IO}) that the
     * rc=3 census refuses; all three lower to the existing
     * synchronous {@code PosixFdOps.open} leg. Any other label, conv,
     * target, function flag, arity, or rep stays refused.
     */
    boolean fdOpen(OpE op) {
      Op o = op.op();
      if (!FD_OPEN_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !("safe".equals(o.safety()) || "unsafe".equals(o.safety()) || "interruptible".equals(o.safety()))
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))
          || !ONE_WORD16.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W250 file-lock row: exact {@code foreign ccall unsafe static}
     * function {@code lockFile(word64, word64, word64, int32, void#)
     * -> int32} (the GHC single-writer/multiple-reader lock over
     * {@code (dev, ino)}). Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean fdLock(OpE op) {
      Op o = op.op();
      if (!FD_LOCK_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 5
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_WORD64.equals(argReps(op.args().get(0)))
          || !ONE_WORD64.equals(argReps(op.args().get(1)))
          || !ONE_WORD64.equals(argReps(op.args().get(2)))
          || !ONE_INT32.equals(argReps(op.args().get(3)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(4));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W250 threaded-RTS row: exact {@code foreign ccall unsafe static}
     * {@code rts_isThreaded} with the VOID token only and an INT
     * result. Any other label, conv, safety, target, function flag,
     * arity, or result rep stays refused.
     */
    boolean rtsIsThreaded(OpE op) {
      Op o = op.op();
      if (!RTS_ISTHREADED_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !ONE_INT.equals(op.resultReps())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W283 ThreadId-query rows: exact {@code foreign ccall unsafe static}
     * shapes of {@code rts_getThreadId} {@code (unlifted, void#) -> word64},
     * {@code eq_thread} {@code (unlifted, unlifted, void#) -> word8} and
     * {@code cmp_thread} {@code (unlifted, unlifted, void#) -> int32}. The
     * unlifted arguments are raw {@code ThreadId#} carriers (resolved to
     * holder/fiber by the RTS legs, which refuse anything else); every
     * other label, arity, or result rep stays refused.
     */
    boolean threadIdQueryForeign(OpE op) {
      Op o = op.op();
      if (!"ccall".equals(o.conv()) || !"unsafe".equals(o.safety())
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      String label = o.name();
      if (RTS_GET_THREAD_ID_LABEL.equals(label)) {
        return op.args().size() == 2 && ONE_UNLIFTED.equals(argReps(op.args().get(0)))
            && voidToken(op.args().get(1)) && ONE_WORD64.equals(op.resultReps());
      }
      if (EQ_THREAD_LABEL.equals(label) || CMP_THREAD_LABEL.equals(label)) {
        List<Rep> want = EQ_THREAD_LABEL.equals(label) ? ONE_WORD8 : ONE_INT32;
        return op.args().size() == 3 && ONE_UNLIFTED.equals(argReps(op.args().get(0)))
            && ONE_UNLIFTED.equals(argReps(op.args().get(1)))
            && voidToken(op.args().get(2)) && want.equals(op.resultReps());
      }
      return false;
    }

    /**
     * W283 allocation-limit rows: exact {@code foreign ccall unsafe static}
     * {@code rts_enableThreadAllocationLimit} /
     * {@code rts_disableThreadAllocationLimit} shapes
     * {@code (unlifted, void#) -> []}. The unlifted argument is the raw
     * {@code ThreadId#} carrier (resolved to its fiber by the RTS intercept,
     * which refuses unresolvable carriers loudly); the empty result list is
     * the observed state-only shape. Any other label or rep stays refused.
     */
    boolean allocLimitForeign(OpE op) {
      Op o = op.op();
      if (!RTS_ENABLE_ALLOC_LIMIT_LABEL.equals(o.name())
          && !RTS_DISABLE_ALLOC_LIMIT_LABEL.equals(o.name())) {
        return false;
      }
      if (!"ccall".equals(o.conv()) || !"unsafe".equals(o.safety())
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2 || !op.resultReps().isEmpty()) {
        return false;
      }
      return ONE_UNLIFTED.equals(argReps(op.args().get(0))) && voidToken(op.args().get(1));
    }

    /** Void State# token leg shared by the W283 rows (empty or VOID reps). */
    private boolean voidToken(Arg a) {
      List<Rep> token = argReps(a);
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI setMainThread row: exact {@code foreign ccall unsafe
     * static} function shape {@code (unlifted, void#) -> []}. The
     * unlifted argument is the raw {@code Weak#} value (shape-gated to
     * a {@code ThreadId} key at runtime by the leg); the empty result
     * list is the observed state-only shape. Any other label, conv,
     * safety, target, function flag, arity, or rep stays refused.
     */
    boolean setMainThread(OpE op) {
      Op o = op.op();
      if (!SET_MAIN_THREAD_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_UNLIFTED.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI overflow row: exact {@code foreign ccall unsafe
     * static} function {@code reportStackOverflow(threadid, void#) ->
     * []} (TopHandler StackOverflow branch, {@code
     * GHC.Internal.Conc.Sync:929}). The unlifted argument is the
     * {@code ThreadId#} (shape-gated to a {@code ThreadId} carrier at
     * runtime by the leg); the empty result list is the observed
     * report-only shape. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean reportStackOverflow(OpE op) {
      Op o = op.op();
      if (!REPORT_STACK_OVERFLOW_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_UNLIFTED.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI belch row: exact {@code foreign ccall unsafe static}
     * function {@code errorBelch2(fmt, msg, void#) -> []} (TopHandler
     * disaster/uncatch paths). Both string args are {@code ADDR} (CString
     * carriers, domain-gated at runtime by the leg); the empty result
     * list is the observed report-only shape. Any other label, conv,
     * safety, target, function flag, arity, or rep stays refused.
     */
    boolean errorBelch(OpE op) {
      Op o = op.op();
      if (!ERROR_BELCH_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI debug row: the exact {@code foreign ccall unsafe static}
     * function {@code debugBelch2(fmt, msg, void#) -> []} (the
     * {@code GHC.Internal.Debug.Trace} trace-message leg: same C
     * signature as {@link #errorBelch}). Both string args are {@code
     * ADDR} (CString carriers, domain-gated at runtime by the leg); the
     * empty result list is the observed report-only shape. Any other
     * label, conv, safety, target, function flag, arity, or rep stays
     * refused, exactly like {@link #errorBelch}.
     */
    boolean debugBelch(OpE op) {
      Op o = op.op();
      if (!DEBUG_BELCH_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W269 stdout debug row: exact {@code foreign ccall unsafe
     * static} {@code debugLn(unlifted, void#) -> []} (the stdout twin
     * of {@link #debugErrLn}). Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean debugLn(OpE op) {
      Op o = op.op();
      if (!DEBUG_LN_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_UNLIFTED.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI argv rows: exact {@code foreign ccall unsafe static}
     * function {@code getProgArgv(argcOut, argvOut, void#) -> []} and
     * the same shape for {@code getFullProgArgv} (System.Environment
     * getArgs/fullArgs paths). Both out-pointers are {@code ADDR}
     * (domain-gated at runtime by the leg, NULL outputs permitted);
     * the empty result list is the observed report-only shape. Any
     * other label, conv, safety, target, function flag, arity, or rep
     * stays refused.
     */
    boolean progArgv(OpE op) {
      Op o = op.op();
      if ((!GET_PROG_ARGV_LABEL.equals(o.name()) && !GET_FULL_PROG_ARGV_LABEL.equals(o.name()))
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * PrimFloat rows: the four exact {@code foreign ccall unsafe static}
     * helpers (state token last). Mantissa {@code WORD} for the {@code
     * __word_} pair, {@code INT} for the {@code __int_} pair; exponent
     * always {@code INT}; result {@code DOUBLE} or {@code FLOAT} by
     * label.
     */
    boolean primFloat(OpE op) {
      Op o = op.op();
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3) {
        return false;
      }
      String label = o.name();
      List<Rep> wantMantissa;
      List<Rep> wantResult;
      if (FLOAT_WORD_DOUBLE_LABEL.equals(label)) {
        wantMantissa = ONE_WORD;
        wantResult = ONE_DOUBLE;
      } else if (FLOAT_INT_DOUBLE_LABEL.equals(label)) {
        wantMantissa = ONE_INT;
        wantResult = ONE_DOUBLE;
      } else if (FLOAT_WORD_FLOAT_LABEL.equals(label)) {
        wantMantissa = ONE_WORD;
        wantResult = ONE_FLOAT;
      } else if (FLOAT_INT_FLOAT_LABEL.equals(label)) {
        wantMantissa = ONE_INT;
        wantResult = ONE_FLOAT;
      } else {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return wantResult.equals(op.resultReps())
          && wantMantissa.equals(argReps(op.args().get(0)))
          && ONE_INT.equals(argReps(op.args().get(1)))
          && token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * Boot-closure rint rows: the exact {@code foreign ccall unsafe
     * static} function shapes {@code rintDouble(double, void#) ->
     * double} and {@code rintFloat(float, void#) -> float} (state token
     * last, threaded by STG though the helpers are pure at the Haskell
     * level). Any other label, conv, safety, target, function flag,
     * arity, or rep stays refused.
     */
    boolean rintForeign(OpE op) {
      Op o = op.op();
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2) {
        return false;
      }
      String label = o.name();
      List<Rep> wantLane;
      if (RINT_DOUBLE_LABEL.equals(label)) {
        wantLane = ONE_DOUBLE;
      } else if (RINT_FLOAT_LABEL.equals(label)) {
        wantLane = ONE_FLOAT;
      } else {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return wantLane.equals(op.resultReps())
          && wantLane.equals(argReps(op.args().get(0)))
          && token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI heap row: exact {@code foreign ccall unsafe static}
     * function {@code reportHeapOverflow(void#) -> []} (TopHandler
     * HeapOverflow branch, {@code GHC.Internal.Conc.Sync:941}). The
     * empty result list is the observed report-only shape. Any other
     * label, conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean reportHeapOverflow(OpE op) {
      Op o = op.op();
      if (!REPORT_HEAP_OVERFLOW_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 1
          || !op.resultReps().isEmpty()) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI exit row: exact {@code foreign ccall safe static}
     * function {@code shutdownHaskellAndExit(code, fast, void#) -> []}
     * (TopHandler exitHelper). Both value args are {@code INT32}; the
     * empty result list is the observed terminal shape. Any other label,
     * conv, safety, target, function flag, arity, or rep stays refused.
     */
    boolean shutdownExit(OpE op) {
      Op o = op.op();
      if (!SHUTDOWN_EXIT_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"safe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI signal row: exact {@code foreign ccall safe static}
     * function {@code shutdownHaskellAndSignal(sig, fast, void#) -> []}
     * (TopHandler exitHelper). Same shape gate as {@link #shutdownExit};
     * the signal terminal kind is selected by the label.
     */
    boolean shutdownSignal(OpE op) {
      Op o = op.op();
      if (!SHUTDOWN_SIGNAL_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"safe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3
          || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI store rows: exact {@code foreign ccall unsafe static}
     * event/timer manager stores with an ADDR carrier, the VOID
     * token, and an ADDR result. Any other label, conv, safety,
     * target, function flag, arity, or rep stays refused.
     */
    boolean eventManagerStore(OpE op) {
      Op o = op.op();
      if ((!EVENT_MANAGER_STORE_LABEL.equals(o.name())
              && !TIMER_MANAGER_STORE_LABEL.equals(o.name())
              && !SIGNAL_HANDLER_STORE_LABEL.equals(o.name()))
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * IO-manager-thread store rows: exact {@code foreign ccall unsafe
     * static} event/timer IO-manager-thread stores with an ADDR
     * carrier, the VOID token, and an ADDR result. Any other label,
     * conv, safety, target, function flag, arity, or rep stays
     * refused.
     */
    boolean ioManagerThreadStore(OpE op) {
      Op o = op.op();
      if ((!EVENT_IO_MANAGER_THREAD_STORE_LABEL.equals(o.name())
              && !TIMER_IO_MANAGER_THREAD_STORE_LABEL.equals(o.name()))
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !ONE_ADDR.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * HELLO-FFI stable row: exact {@code foreign ccall unsafe static}
     * {@code hs_free_stable_ptr} with an ADDR carrier, the VOID
     * token, and no results. Any other label, conv, safety, target,
     * function flag, arity, or rep stays refused.
     */
    boolean hsFreeStablePtr(OpE op) {
      Op o = op.op();
      if (!HS_FREE_STABLE_PTR_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2
          || !List.of().equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * W276-s1d StaticPtr-table rows (see {@link #SPT_LOOKUP_LABEL}):
     * exact {@code foreign ccall unsafe static} function shapes
     * {@code hs_spt_lookup(addr, void#) -> addr} and {@code
     * hs_spt_key_count(void#) -> word64}. Any other label, conv,
     * safety, target, function flag, arity, or rep stays refused.
     * In particular {@link #SPT_INSERT_LABEL} shape-matches nothing
     * here: insert is the RTS-internal registration leg (W281-s1a,
     * {@code StableTable.sptInsert}), never a Haskell foreign op.
     */
    boolean sptForeign(OpE op) {
      Op o = op.op();
      // W297: key_count admits safe|unsafe (the rc=3 census shape);
      // lookup stays unsafe/addr exact; word64-only result stays pinned
      // (w276 neg_count_result: int64 result refuses).
      boolean keyCount = SPT_KEY_COUNT_LABEL.equals(o.name());
      if (!"ccall".equals(o.conv())
          || !("unsafe".equals(o.safety()) || (keyCount && "safe".equals(o.safety())))
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      if (SPT_LOOKUP_LABEL.equals(o.name())) {
        if (op.args().size() != 2 || !ONE_ADDR.equals(op.resultReps())) {
          return false;
        }
        if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
          return false;
        }
        return foreignToken(argReps(op.args().get(1)));
      }
      if (keyCount) {
        return op.args().size() == 1
            && ONE_WORD64.equals(op.resultReps())
            && foreignToken(argReps(op.args().get(0)));
      }
      // W298: hs_spt_keys(addr, int32, void#) -> int32 (GcStaticPointers
      // census shape); MallocOps pre-plan intercept fills the array.
      if (SPT_KEYS_LABEL.equals(o.name())) {
        return op.args().size() == 3
            && ONE_INT32.equals(op.resultReps())
            && ONE_ADDR.equals(argReps(op.args().get(0)))
            && ONE_INT32.equals(argReps(op.args().get(1)))
            && foreignToken(argReps(op.args().get(2)));
      }
      return false;
    }

    /** W298: exact {@code hs_try_putmvar(int32, addr, void#) -> []}. */
    boolean tryPutMvarForeign(OpE op) {
      Op o = op.op();
      return TRY_PUTMVAR_LABEL.equals(o.name())
          && "ccall".equals(o.conv()) && "unsafe".equals(o.safety())
          && "static".equals(o.target()) && Boolean.TRUE.equals(o.isFunction())
          && op.args().size() == 3 && op.resultReps().isEmpty()
          && ONE_INT32.equals(argReps(op.args().get(0)))
          && ONE_ADDR.equals(argReps(op.args().get(1)))
          && foreignToken(argReps(op.args().get(2)));
    }

    /** W298: exact {@code openat(int32, addr, int32, mode, void#) -> int32}. */
    boolean openatForeign(OpE op) {
      Op o = op.op();
      if (!OPENAT_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()))
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 5 || !ONE_INT32.equals(op.resultReps())
          || !ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !ONE_INT32.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> mode = argReps(op.args().get(3));
      return (ONE_WORD32.equals(mode) || ONE_WORD16.equals(mode))
          && foreignToken(argReps(op.args().get(4)));
    }

    /** W298: exact {@code mkfifo(addr, mode, void#) -> int32}. */
    boolean mkfifoForeign(OpE op) {
      Op o = op.op();
      if (!MKFIFO_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety()) || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction()) || op.args().size() != 3
          || !ONE_INT32.equals(op.resultReps())
          || !ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> mode = argReps(op.args().get(1));
      return (ONE_WORD32.equals(mode) || ONE_WORD16.equals(mode))
          && foreignToken(argReps(op.args().get(2)));
    }

    /** W298: exact {@code _NSGetExecutablePath(addr, addr, void#) -> int32}. */
    boolean nsGetExecutablePathForeign(OpE op) {
      Op o = op.op();
      return NS_GET_EXECUTABLE_PATH_LABEL.equals(o.name())
          && "ccall".equals(o.conv()) && "unsafe".equals(o.safety())
          && "static".equals(o.target()) && Boolean.TRUE.equals(o.isFunction())
          && op.args().size() == 3 && ONE_INT32.equals(op.resultReps())
          && ONE_ADDR.equals(argReps(op.args().get(0)))
          && ONE_ADDR.equals(argReps(op.args().get(1)))
          && foreignToken(argReps(op.args().get(2)));
    }

    /** W298: exact bare {@code write(int32, addr, word64, void#) -> int64}. */
    boolean bareWriteForeign(OpE op) {
      Op o = op.op();
      return BARE_WRITE_LABEL.equals(o.name())
          && "ccall".equals(o.conv()) && "unsafe".equals(o.safety())
          && "static".equals(o.target()) && Boolean.TRUE.equals(o.isFunction())
          && op.args().size() == 4 && ONE_INT64.equals(op.resultReps())
          && ONE_INT32.equals(argReps(op.args().get(0)))
          && ONE_ADDR.equals(argReps(op.args().get(1)))
          && ONE_WORD64.equals(argReps(op.args().get(2)))
          && foreignToken(argReps(op.args().get(3)));
    }

    /** W298: exact {@code printf(addr, value*, void#) -> int32}, 0..6 varargs. */
    boolean printfForeign(OpE op) {
      Op o = op.op();
      int n = op.args().size();
      if (!PRINTF_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety()) || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction()) || n < 2 || n > 8
          || !ONE_INT32.equals(op.resultReps())
          || !ONE_ADDR.equals(argReps(op.args().get(0)))
          || !foreignToken(argReps(op.args().get(n - 1)))) {
        return false;
      }
      for (int i = 1; i < n - 1; i++) {
        List<Rep> r = argReps(op.args().get(i));
        if (r == null || r.size() != 1 || userFfiRepName(r.get(0)) == null) {
          return false;
        }
      }
      return true;
    }

    /** W298: exact {@code sqrt/sqrtf(value, void#) -> value} shapes. */
    boolean sqrtForeign(OpE op) {
      Op o = op.op();
      String stem = sqrtStem(o.name());
      if (stem == null || !"unsafe".equals(o.safety())
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      boolean carrierOk = ("ccall".equals(o.conv()) && stem.equals(o.name()))
          || ("capi".equals(o.conv()) && !stem.equals(o.name()));
      List<Rep> lane = SQRT_LABEL.equals(stem) ? ONE_DOUBLE : ONE_FLOAT;
      return carrierOk && op.args().size() == 2
          && lane.equals(op.resultReps()) && lane.equals(argReps(op.args().get(0)))
          && foreignToken(argReps(op.args().get(1)));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall static} {@code
     * fdReady} with INT32 fd, WORD8 write, INT64 msecs, WORD8
     * isSock, the VOID token, and an INT32 result; safety unsafe
     * or safe selects the lowering leg. Any other label, conv,
     * target, function flag, arity, or rep stays refused.
     */
    boolean fdReady(OpE op) {
      Op o = op.op();
      if (!FD_READY_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()))
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 5
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_WORD8.equals(argReps(op.args().get(1)))
          || !ONE_INT64.equals(argReps(op.args().get(2)))
          || !ONE_WORD8.equals(argReps(op.args().get(3)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(4));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /** w264: exact pinned {@code poll} shape (see {@link #POLL_LABEL}). */
    boolean pollFdWait(OpE op) {
      Op o = op.op();
      if (!POLL_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()))
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4 || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !(ONE_WORD32.equals(argReps(op.args().get(1)))
              || ONE_INT32.equals(argReps(op.args().get(1))))
          || !ONE_INT32.equals(argReps(op.args().get(2)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /** w264: exact pinned {@code kqueue} shape (see {@link #KQUEUE_LABEL}). */
    boolean kqueueFdWait(OpE op) {
      Op o = op.op();
      if (!KQUEUE_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()))
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (op.args().isEmpty()) {
        return true;
      }
      if (op.args().size() != 1) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(0));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /** w264: exact pinned {@code kevent} shape (see {@link #KEVENT_LABEL}). */
    boolean keventFdWait(OpE op) {
      Op o = op.op();
      if (!KEVENT_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()))
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 6 || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))
          || !(ONE_WORD32.equals(argReps(op.args().get(2)))
              || ONE_INT32.equals(argReps(op.args().get(2))))
          || !ONE_ADDR.equals(argReps(op.args().get(3)))
          || !ONE_ADDR.equals(argReps(op.args().get(4)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(5));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /** W270: exact pinned {@code pipe2} shape (see {@link #PIPE2_LABEL}). */
    boolean pipe2Foreign(OpE op) {
      Op o = op.op();
      if (!PIPE2_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 3 || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))
          || !ONE_INT32.equals(argReps(op.args().get(1)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(2));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /** W297: exact pinned bare {@code pipe} shape (see {@link #PIPE_LABEL}). */
    boolean pipeForeign(OpE op) {
      Op o = op.op();
      if (!PIPE_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2 || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      return ONE_ADDR.equals(argReps(op.args().get(0)))
          && foreignToken(argReps(op.args().get(1)));
    }

    /** W297: exact pinned {@code setNumCapabilities} shape (see {@link #SET_NUM_CAPABILITIES_LABEL}). */
    boolean setNumCapabilitiesForeign(OpE op) {
      Op o = op.op();
      if (!SET_NUM_CAPABILITIES_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !"safe".equals(o.safety())
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2 || !op.resultReps().isEmpty()) {
        return false;
      }
      return ONE_WORD32.equals(argReps(op.args().get(0)))
          && foreignToken(argReps(op.args().get(1)));
    }

    /** W297: exact pinned {@code sleep} shape (see {@link #SLEEP_LABEL}). */
    boolean sleepForeign(OpE op) {
      Op o = op.op();
      if (!SLEEP_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !("safe".equals(o.safety()) || "interruptible".equals(o.safety()))
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 2 || !ONE_WORD32.equals(op.resultReps())) {
        return false;
      }
      return ONE_WORD32.equals(argReps(op.args().get(0)))
          && foreignToken(argReps(op.args().get(1)));
    }

    /** W297: exact pinned {@code runInteractiveProcess} shape (see {@link #RUN_INTERACTIVE_PROCESS_LABEL}). */
    boolean runInteractiveProcessForeign(OpE op) {
      Op o = op.op();
      if (!RUN_INTERACTIVE_PROCESS_LABEL.equals(o.name()) || !"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target()) || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 14 || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      // argv, cwd, env, fdin, fdout, fderr, pfdIn, pfdOut, pfdErr,
      // pChildGroup, pChildUser, flags, pFailedDoing, token.
      for (int i : new int[] {0, 1, 2, 6, 7, 8, 9, 10, 12}) {
        if (!ONE_ADDR.equals(argReps(op.args().get(i)))) {
          return false;
        }
      }
      for (int i : new int[] {3, 4, 5, 11}) {
        if (!ONE_INT32.equals(argReps(op.args().get(i)))) {
          return false;
        }
      }
      return foreignToken(argReps(op.args().get(13)));
    }

    /**
     * HELLO-FFI fd row: exact {@code foreign ccall safe static}
     * {@code base_strerror_r} with an INT32 errno, an ADDR buffer, the
     * observed word64 literal 512, and the VOID token only, with an
     * INT32 result. Any other label, conv, safety, target, function
     * flag, arity, rep, or literal stays refused.
     */
    boolean fdStrerror(OpE op) {
      Op o = op.op();
      if (!FD_STRERROR_LABEL.equals(o.name())
          || !"ccall".equals(o.conv())
          || !"safe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())
          || op.args().size() != 4
          || !ONE_INT32.equals(op.resultReps())) {
        return false;
      }
      if (!ONE_INT32.equals(argReps(op.args().get(0)))
          || !ONE_ADDR.equals(argReps(op.args().get(1)))) {
        return false;
      }
      if (!(op.args().get(2) instanceof LitArg la)
          || !"number".equals(la.lit().kind())
          || !"word64".equals(la.lit().type())
          || !"512".equals(la.lit().value())) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(3));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * ADR 0015 v5 no-libdw rows: exact ccall-unsafe-static function shapes,
     * lanes checked. Take/clear take the VOID token only; getBacktrace adds
     * one ADDR session; lookupLocation adds session, location buffer, and pc.
     * Results: take/backtrace ADDR, lookup INT32, clear void.
     */
    boolean libdwDisabled(OpE op) {
      Op o = op.op();
      boolean take = LIBDW_POOL_TAKE_LABEL.equals(o.name());
      boolean clear = LIBDW_POOL_CLEAR_LABEL.equals(o.name());
      boolean backtrace = LIBDW_GET_BACKTRACE_LABEL.equals(o.name());
      boolean lookup = LIBDW_LOOKUP_LOCATION_LABEL.equals(o.name());
      if (!take && !clear && !backtrace && !lookup) {
        return false;
      }
      if (!"ccall".equals(o.conv())
          || !"unsafe".equals(o.safety())
          || !"static".equals(o.target())
          || !Boolean.TRUE.equals(o.isFunction())) {
        return false;
      }
      int argc = take || clear ? 1 : backtrace ? 2 : 4;
      if (op.args().size() != argc) {
        return false;
      }
      List<Rep> wantResults;
      if (take || backtrace) {
        wantResults = ONE_ADDR;
      } else if (lookup) {
        wantResults = ONE_INT32;
      } else {
        wantResults = List.of();
      }
      if (!wantResults.equals(op.resultReps())) {
        return false;
      }
      for (int i = 0; i < argc - 1; i++) {
        if (!ONE_ADDR.equals(argReps(op.args().get(i)))) {
          return false;
        }
      }
      List<Rep> token = argReps(op.args().get(argc - 1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    boolean userForeign(OpE op) {
      if (!allowUserFfi) {
        return false;
      }
      Op o = op.op();
      boolean dynamic = "dynamic".equals(o.target());
      if (!("ccall".equals(o.conv()) || "capi".equals(o.conv()) || "stdcall".equals(o.conv()))
          || !("unsafe".equals(o.safety()) || "safe".equals(o.safety()) || "interruptible".equals(o.safety()))
          || !("static".equals(o.target()) || dynamic)
          || !(Boolean.TRUE.equals(o.isFunction()) || dynamic)
          || op.args().isEmpty()) {
        return false;
      }
      if (!dynamic && (o.name() == null || o.name().isEmpty())) {
        return false;
      }
      int n = op.args().size() - 1;
      if (dynamic && (n < 1 || !ONE_ADDR.equals(argReps(op.args().get(0))))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(n));
      if (token == null || !(token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()))) {
        return false;
      }
      if (op.resultReps().size() > 1) {
        return false;
      }
      if (op.resultReps().size() == 1) {
        Rep res = op.resultReps().get(0);
        if (res.kind() == Rep.Kind.UNLIFTED || userFfiRepName(res) == null) {
          return false;
        }
      }
      for (int i = 0; i < n; i++) {
        List<Rep> r = argReps(op.args().get(i));
        if (r == null || r.size() != 1 || userFfiRepName(r.get(0)) == null) {
          return false;
        }
      }
      return true;
    }

    /** ka7 stack-clone seam: exact label/unit, one VOID State# actual, one UNLIFTED result. */
    boolean cloneMyStack(OpE op) {
      Op o = op.op();
      if (!CLONE_STACK_LABEL.equals(o.name()) || !CLONE_STACK_UNIT.equals(o.unit())) {
        return false;
      }
      if (op.args().size() != 1 || !ONE_UNLIFTED.equals(op.resultReps())) {
        return false;
      }
      List<Rep> state = argReps(op.args().get(0));
      return state != null && (state.isEmpty() || (state.size() == 1 && state.get(0).isVoid()));
    }

    /**
     * Hello StackDecode seam: exact binds for the 13
     * GHC.Internal.Stack.Decode primcalls (Root binding review
     * f0035d50; pinned foreign import prim signatures). Every label is
     * k=primcall/unit=ghc-internal with exact actual counts, exact
     * actual reps (UNLIFTED snapshot, WORD offset), and exact ORDERED
     * result vectors (WORD != INT, WORD32 != WORD). aToWordzh is not
     * admitted here (stack snapshots carry no native-bits fiction); it
     * admits under the heap-closure row ({@link #heapClosuresPrimcall})
     * instead. The primcall spelling of
     * lookupIPE stays refused while the foreign ccall form admits via
     * ipeForeign (IPE-META-001, target-defined registry provenance).
     * The 4 absent BCO/RET_FUN getters admit here and lower
     * to explicit checked never-emit faults in Codegen (no aliasing).
     */
    boolean stackDecodePrimcall(OpE op) {
      Op o = op.op();
      if (!CLONE_STACK_UNIT.equals(o.unit())) {
        return false;
      }
      return switch (o.name()) {
        case "getStackFieldszh" -> decodeUnary(op, ONE_WORD32);
        case "getStackInfoTableAddrzh" -> decodeUnary(op, ONE_ADDR);
        case "getStackClosurezh" -> decodeBinary(op, ONE_LIFTED);
        case "getWordzh" -> decodeBinary(op, ONE_WORD);
        case "getUnderflowFrameNextChunkzh" -> decodeBinary(op, ONE_UNLIFTED);
        case "advanceStackFrameLocationzh" ->
          decodeBinary(op, ARGS_UNLIFTED_WORD_INT);
        case "getSmallBitmapzh", "getRetFunSmallBitmapzh" ->
          decodeBinary(op, ARGS_WORD_WORD);
        case "getInfoTableAddrszh" -> decodeBinary(op, ARGS_ADDR_ADDR);
        case "getLargeBitmapzh", "getBCOLargeBitmapzh", "getRetFunLargeBitmapzh" ->
          decodeBinary(op, ARGS_ADDR_WORD);
        case "isArgGenBigRetFunTypezh" -> decodeBinary(op, ONE_INT);
        default -> false;
      };
    }

    /** One UNLIFTED snapshot actual + exact ordered results. */
    boolean decodeUnary(OpE op, List<Rep> results) {
      if (op.args().size() != 1 || !results.equals(op.resultReps())) {
        return false;
      }
      return ONE_UNLIFTED.equals(argReps(op.args().get(0)));
    }

    /** UNLIFTED snapshot + WORD offset actuals + exact ordered results. */
    boolean decodeBinary(OpE op, List<Rep> results) {
      if (op.args().size() != 2 || !results.equals(op.resultReps())) {
        return false;
      }
      return ONE_UNLIFTED.equals(argReps(op.args().get(0)))
          && ONE_WORD.equals(argReps(op.args().get(1)));
    }

    /**
     * Allocation-counter getter primcalls: exact binds for the two
     * pinned {@code foreign import prim} getters (unit ghc-internal,
     * like the StackDecode seam). Current: 1 state-token arg, {@code
     * [INT64]} result. Other: UNLIFTED ThreadId# + state token, {@code
     * [INT64]} result. Unresolvable other-target FAULTs at runtime.
     */
    boolean allocCounterPrimcall(OpE op) {
      Op o = op.op();
      if (!CLONE_STACK_UNIT.equals(o.unit())
          || !ONE_INT64.equals(op.resultReps())) {
        return false;
      }
      if (ALLOC_CURRENT_LABEL.equals(o.name())) {
        if (op.args().size() != 1) {
          return false;
        }
        List<Rep> state = argReps(op.args().get(0));
        return state != null && (state.isEmpty() || (state.size() == 1 && state.get(0).isVoid()));
      }
      if (ALLOC_OTHER_LABEL.equals(o.name())) {
        if (op.args().size() != 2) {
          return false;
        }
        List<Rep> state = argReps(op.args().get(1));
        return ONE_UNLIFTED.equals(argReps(op.args().get(0)))
            && state != null && (state.isEmpty() || (state.size() == 1 && state.get(0).isVoid()));
      }
      return false;
    }

    /**
     * Boot-closure panic primcalls: exact binds for the two pinned {@code
     * foreign import prim} panics ({@code GHC.Internal.Prim.Panic}):
     * unit {@code ghc-internal}, 2 args ({@code ADDR} message plus the
     * void state token), empty result reps. A same-label site from
     * another unit stays refused.
     */
    boolean panicPrimcall(OpE op) {
      Op o = op.op();
      if (!CLONE_STACK_UNIT.equals(o.unit())) {
        return false;
      }
      if (!PANIC_PRIMCALL_LABEL.equals(o.name()) && !ABSENT_ERROR_PRIMCALL_LABEL.equals(o.name())) {
        return false;
      }
      if (op.args().size() != 2 || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!ONE_ADDR.equals(argReps(op.args().get(0)))) {
        return false;
      }
      List<Rep> token = argReps(op.args().get(1));
      return token != null && (token.isEmpty() || (token.size() == 1 && token.get(0).isVoid()));
    }

    /**
     * Heap-closure pointer-view primcalls: exact binds for the two pinned
     * {@code foreign import prim} pointer views behind {@code
     * GHC.Internal.Heap.Closures} (unit {@code ghc-internal}): {@code
     * aToWordzh} is {@code (BOXED) -> [WORD]}, {@code
     * reallyUnsafePtrEqualityUpToTag} is {@code (BOXED, BOXED) -> [INT]}.
     * Each BOXED actual is exactly one LIFTED or UNLIFTED lane (mirroring
     * the admitted {@code reallyUnsafePtrEquality#} gate): ADDR, word,
     * float, vector, void, and unknown lanes refuse, so no arbitrary
     * pointer cast admits (INV-HEAP-005). A same-label site from another
     * unit stays refused.
     */
    boolean heapClosuresPrimcall(OpE op) {
      Op o = op.op();
      if (!CLONE_STACK_UNIT.equals(o.unit())) {
        return false;
      }
      if (ATO_WORD_PRIMCALL_LABEL.equals(o.name())) {
        return op.args().size() == 1
            && ONE_WORD.equals(op.resultReps())
            && isBoxedRef(argReps(op.args().get(0)));
      }
      if (PTR_EQ_UPTOTAG_PRIMCALL_LABEL.equals(o.name())) {
        return op.args().size() == 2
            && ONE_INT.equals(op.resultReps())
            && isBoxedRef(argReps(op.args().get(0)))
            && isBoxedRef(argReps(op.args().get(1)));
      }
      return false;
    }

    /** One single-lane LIFTED or UNLIFTED (boxed) actual; null when unknown. */
    static boolean isBoxedRef(List<Rep> have) {
      return have != null
          && have.size() == 1
          && (have.get(0).kind() == Rep.Kind.LIFTED || have.get(0).kind() == Rep.Kind.UNLIFTED);
    }

    /** An argument's representations, where they are known: a literal's type, or a local binder's. */
    List<Rep> argReps(Arg a) {
      return switch (a) {
        case LitArg la -> switch (la.lit().kind()) {
          case "number" -> one(Rep.scalarNamed(la.lit().type()));
          case "double" -> ONE_DOUBLE;
          case "float" -> ONE_FLOAT;
          case "char" -> ONE_WORD;
          case "string" -> ONE_ADDR;
          case "null-addr" -> ONE_ADDR;
          // ADR 0015 v5: admitted labels are ADDR-valued (lit() gates which).
          case "label" -> ONE_ADDR;
          // D-080: rubbish carries its reps so the call check refuses a
          // word-lane rubbish actual against a reference formal.
          case "rubbish" -> la.lit().rubbishReps();
          default -> null;
        };
        case VarArg va -> {
          if (va.id().isLocal()) {
            yield localReps.get(va.id().key());
          }
          External e = doc.externals().get(va.id().key());
          if (e != null && e.reps().isEmpty()) {
            yield List.of(); // void State# token
          }
          if (e != null && e.reps().equals(ONE_UNLIFTED)) {
            yield ONE_UNLIFTED;
          }
          Top t = top(va.id());
          if (t != null && t.kind() == TopKind.ADDR) {
            yield ONE_ADDR;
          }
          if (t != null && t.bind() != null && t.bind().binder() != null
              && t.bind().binder().reps().equals(ONE_UNLIFTED)) {
            yield ONE_UNLIFTED;
          }
          yield ONE_LIFTED;
        }
      };
    }

    /**
     * Goal 0024 keepAlive# narrow admission: the full formal shape, checked
     * row-locally without a general {@link #argReps} rewrite. Runs before
     * the supported() gate, so malformed shapes refuse with shape
     * diagnostics while the row is still unregistered; once registered, the
     * generic Spec path re-checks consistently (this guard admits only
     * shapes the Spec path admits). Kept is LIFTED or UNLIFTED; State#
     * accepts the empty and singleton-VOID encodings; action and the single
     * result are LIFTED. Other primops never reach this method.
     */
    void keepAliveShape(OpE op, Map<String, Local> env) throws Refusal {
      if (op.args().size() != 3) {
        refuse("primop keepAlive# with " + op.args().size() + " arguments, arity 3");
      }
      reps(op.resultReps(), "result");
      if (op.resultReps().size() != 1) {
        refuse("primop keepAlive# with " + op.resultReps().size() + " results, expected 1 non-void");
      }
      Rep result = op.resultReps().get(0);
      if (result.kind() != Rep.Kind.LIFTED) {
        refuse("primop keepAlive# result 0 expects LIFTED, got " + result.name());
      }
      for (int i = 0; i < op.args().size(); i++) {
        Arg a = op.args().get(i);
        arg(a, env);
        keepAliveLane(i, a);
      }
    }

    /**
     * Authoritative representations for one keepAlive# operand: a literal's
     * type, a local binder's reps, an External entry's reps, or the defining
     * Top binding's binder reps (ADDR for a static string). Null when no
     * source knows the shape. An External entry that contradicts the defining
     * Top binding is an inconsistent program, refused like a stale
     * caller/callee pair — never defaulted to LIFTED.
     */
    List<Rep> keepAliveReps(Arg a) {
      if (a instanceof LitArg) {
        return argReps(a);
      }
      VarArg va = (VarArg) a;
      if (va.id().isLocal()) {
        return localReps.get(va.id().key());
      }
      External e = doc.externals().get(va.id().key());
      Top t = top(va.id());
      List<Rep> topReps = null;
      if (t != null) {
        topReps = t.kind() == TopKind.ADDR ? ONE_ADDR : t.bind().binder().reps();
      }
      if (e != null && topReps != null && !argumentRepsAgree(e.reps(), topReps)) {
        throw new Inconsistent(binding + ": keepAlive# operand " + va.id()
            + " has external representations " + names(e.reps())
            + ", and the defining binding has " + names(topReps));
      }
      if (e != null) {
        return e.reps();
      }
      return topReps;
    }

    /**
     * One keepAlive# operand against its goal-fixed lane. Unknown shapes
     * refuse (no silent LIFTED default); the State# position accepts empty
     * and singleton-VOID only.
     */
    void keepAliveLane(int i, Arg a) throws Refusal {
      List<Rep> have = keepAliveReps(a);
      if (have == null) {
        refuse("primop keepAlive# argument " + i + " has unknown representation");
      }
      if (i == 1) {
        if (!have.isEmpty() && !(have.size() == 1 && have.get(0).isVoid())) {
          refuse("primop keepAlive# argument 1 expects void (State#), got " + repNames(have));
        }
        return;
      }
      if (have.isEmpty()) {
        refuse("primop keepAlive# argument " + i + " is zero-width");
      }
      for (Rep r : have) {
        if (!Objects.equals(r, have.get(0))) {
          refuse("primop keepAlive# argument " + i + " mixes representations");
        }
      }
      if (i == 0) {
        Rep.Kind kind = have.get(0).kind();
        if (have.size() != 1 || (kind != Rep.Kind.LIFTED && kind != Rep.Kind.UNLIFTED)) {
          refuse("primop keepAlive# argument 0 expects a lifted or unlifted value, got "
              + repNames(have));
        }
        return;
      }
      if (have.size() != 1 || have.get(0).kind() != Rep.Kind.LIFTED) {
        refuse("primop keepAlive# argument 2 expects LIFTED, got " + repNames(have));
      }
    }

    /**
     * Goal 0024 weak BoxedRep narrowing (pinned {@code primops.txt.pp}
     * MkWeakOp/MkWeakNoFinalizerOp/DeRefWeakOp). Key/value levpoly positions
     * are {@code TYPE BoxedRep} (LiftedRep/UnliftedRep), never AddrRep or a
     * word/float lane; the same holds for the {@code deRefWeak#} value
     * result. The generic Spec/poly checks below stay as-is (they accept
     * every boxed shape admitted here); this narrowing only rejects
     * non-boxed or unknown shapes before helper emission. Unknown arg
     * shapes refuse (keepAliveLane precedent: no silent default).
     * Runs on arity-valid sites only.
     */
    void weakBoxedShape(OpE op) throws Refusal {
      String name = op.op().name();
      switch (name) {
        case "mkWeak#", "mkWeakNoFinalizer#" -> {
          weakBoxedArg(name, op.args().get(0), 0, "key");
          weakBoxedArg(name, op.args().get(1), 1, "value");
        }
        case "deRefWeak#" -> {
          // Doc result 1 is Spec result 2 (VOID State# elided). The generic
          // count check reports a wrong-sized list; only narrow a full one.
          if (op.resultReps().size() == 2) {
            Rep have = op.resultReps().get(1);
            if (have.kind() != Rep.Kind.LIFTED && have.kind() != Rep.Kind.UNLIFTED) {
              refuse("primop deRefWeak# result 2 expects a lifted or unlifted (boxed) value, got "
                  + have.name());
            }
          }
        }
        default -> {}
      }
    }

    /** One weak key/value operand must be a single boxed lane. */
    void weakBoxedArg(String name, Arg a, int i, String what) throws Refusal {
      List<Rep> have = argReps(a);
      if (have == null) {
        refuse("primop " + name + " argument " + i + " (" + what + ") has unknown representation");
      }
      Rep.Kind kind = have.size() == 1 ? have.get(0).kind() : null;
      if (have.size() != 1 || (kind != Rep.Kind.LIFTED && kind != Rep.Kind.UNLIFTED)) {
        refuse("primop " + name + " argument " + i + " (" + what
            + ") expects a lifted or unlifted (boxed) pointer, got " + repNames(have));
      }
    }

    /**
     * W2-ATOMIC: {@code atomicSwapMutVar#} value (arg 1) and old (doc
     * result 0) are pinned {@code a_levpoly} (BOXED levity): exactly
     * LIFTED or UNLIFTED. The emitter moves raw {@code Object}s, so
     * unboxed lanes refuse; ADDR is not BoxedRep and refuses too
     * (weakBoxedShape precedent). Only narrows full shapes; the
     * generic checks report wrong sizes.
     */
    void atomicSwapShape(OpE op) throws Refusal {
      if (!"atomicSwapMutVar#".equals(op.op().name())) {
        return;
      }
      List<Rep> have = argReps(op.args().get(1));
      if (have == null) {
        refuse("primop atomicSwapMutVar# argument 1 (value) has unknown representation");
      }
      if (have.size() != 1 || !isBoxed(have.get(0))) {
        refuse("primop atomicSwapMutVar# argument 1 (value) expects a lifted or unlifted (boxed)"
            + " value, got " + repNames(have));
      }
      if (op.resultReps().size() == 1) {
        Rep old = op.resultReps().get(0);
        if (!isBoxed(old)) {
          refuse("primop atomicSwapMutVar# result 0 (old) expects a lifted or unlifted (boxed)"
              + " value, got " + old.name());
        }
      }
    }

    /**
     * W267-02: {@code casMutVar#} old/new (args 1/2) and witness (doc
     * result 1) are pinned {@code a_levpoly} (BOXED levity): exactly
     * LIFTED, UNLIFTED, or BOXED. The generic poly acceptance admits any
     * non-void lane, so an INT/ADDR payload would otherwise reach the
     * reference-lane emitter far from the primop site (atomicSwapShape /
     * tvarBoxedShape precedent). Only narrows full shapes.
     */
    void casMutVarShape(OpE op) throws Refusal {
      if (!"casMutVar#".equals(op.op().name())) {
        return;
      }
      for (int i = 1; i <= 2 && i < op.args().size(); i++) {
        tvarBoxedArg("casMutVar#", op, i, i == 1 ? "old" : "new");
      }
      if (op.resultReps().size() == 2) {
        Rep r = op.resultReps().get(1);
        if (!isBoxedOrBoxedKind(r)) {
          refuse("primop casMutVar# result 1 (witness) expects a lifted or unlifted (boxed)"
              + " value, got " + r.name());
        }
      }
    }

    /**
     * W266-10: {@code newTVar#} initial (arg 0), {@code writeTVar#} value
     * (arg 1), and {@code readTVar#} / {@code readTVarIO#} results are
     * pinned {@code a_levpoly} (BOXED levity): exactly LIFTED, UNLIFTED, or
     * BOXED. The generic poly acceptance ({@link Primops#argRepPoly} /
     * {@link Primops#resultRepPoly}) admits any non-void lane, so an INT or
     * ADDR payload coercion would otherwise reach Codegen's lane check (or,
     * for ADDR, silently store) far from the primop site. Only narrows full
     * shapes; the generic checks report wrong sizes.
     */
    void tvarBoxedShape(OpE op) throws Refusal {
      String name = op.op().name();
      switch (name) {
        case "newTVar#" -> tvarBoxedArg(name, op, 0, "initial");
        case "writeTVar#" -> tvarBoxedArg(name, op, 1, "value");
        case "readTVar#", "readTVarIO#" -> {
          if (op.resultReps().size() == 1) {
            Rep r = op.resultReps().get(0);
            if (!isBoxedOrBoxedKind(r)) {
              refuse("primop " + name + " result 0 expects a lifted or unlifted (boxed)"
                  + " value, got " + r.name());
            }
          }
        }
        default -> {}
      }
    }

    /** One TVar payload operand must be a single boxed lane. */
    void tvarBoxedArg(String name, OpE op, int i, String what) throws Refusal {
      if (op.args().size() <= i) {
        return; // arity refusal reports the short shape generically
      }
      List<Rep> have = argReps(op.args().get(i));
      if (have == null) {
        return; // unknown shape: primopArgLane admits null (no false refusal)
      }
      if (have.size() != 1 || !isBoxedOrBoxedKind(have.get(0))) {
        refuse("primop " + name + " argument " + i + " (" + what
            + ") expects a lifted or unlifted (boxed) value, got " + repNames(have));
      }
    }

    /** BOXED levity incl. the abstract BOXED kind; never word/addr/vec lanes. */
    static boolean isBoxedOrBoxedKind(Rep rep) {
      return rep.kind() == Rep.Kind.LIFTED || rep.kind() == Rep.Kind.UNLIFTED
          || rep.kind() == Rep.Kind.BOXED;
    }

    /** BOXED levity: LIFTED or UNLIFTED, never AddrRep or a word/float lane. */
    static boolean isBoxed(Rep rep) {
      return rep.kind() == Rep.Kind.LIFTED || rep.kind() == Rep.Kind.UNLIFTED;
    }

    /*
     * Note [W277-s1c carrier pointer lanes]: the {@code StablePtr#} and
     * {@code Weak#} carrier types are unlifted pointer types, but the
     * frontend spells their binder/result lanes inconsistently: the
     * Spec representative for a {@code StablePtr#} carrier is ADDR while
     * a {@code Weak#} carrier is UNLIFTED, yet either carrier may arrive
     * documented in the other pointer lane (UnliftedStablePtr /
     * UnliftedWeakPtr pixel cluster, bad exit 3). Both lanes are
     * reference slots carrying the identical JVM carrier object, so
     * carrier positions admit the ADDR/UNLIFTED interchange; every
     * other lane (word, float, lifted, vec, void) still refuses at the
     * generic Spec checks. Payload positions are unaffected: they keep
     * their levpoly/boxed narrowing above.
     */
    /** True for the two pointer-carrier lanes (ADDR / UNLIFTED). */
    static boolean isCarrierLane(Rep rep) {
      return rep.kind() == Rep.Kind.ADDR || rep.kind() == Rep.Kind.UNLIFTED;
    }

    /** Carrier argument positions: deRef/eq stable-pointer and weak reads. */
    static boolean isCarrierArg(String name, int i) {
      return switch (name) {
        case "deRefStablePtr#", "deRefWeak#", "finalizeWeak#" -> i == 0;
        case "eqStablePtr#" -> i == 0 || i == 1;
        default -> false;
      };
    }

    /** Carrier result positions (Spec indices): make/mk results. */
    static boolean isCarrierResult(String name, int i) {
      return switch (name) {
        case "makeStablePtr#", "mkWeak#", "mkWeakNoFinalizer#" -> i == 1;
        default -> false;
      };
    }

    /** True when {@code have} rides either pointer lane at a carrier slot. */
    static boolean carrierLaneOk(boolean carrier, Rep have, Rep want) {
      return carrier && isCarrierLane(have) && isCarrierLane(want);
    }

    /**
     * HEAPADDR: {@code addrToAny#} result (doc position 0) is boxed
     * levity-only: exactly LIFTED, UNLIFTED, or BOXED. Addr, vector,
     * word/int/float/double lanes are refused even though every
     * admitted result rides the reference bank. The forward {@code
     * anyToAddr#} input is exactly LIFTED via its Spec row (no
     * argRepPoly arm), so no narrowing is needed there.
     */
    /*
     * Note [unsafeCoerce# same-lane identity]: {@code unsafeCoerce#}
     * admits only the exact 1-arg/1-result shape whose document lanes
     * satisfy {@link Admission#unsafeCoerceLane}; wrong arity, wrong
     * result count, unknown/zero-width argument lanes, and cross-bank
     * or float/narrow crosses refuse here, before any Spec lookup.
     */
    void unsafeCoerceShape(OpE op, Map<String, Local> env) throws Refusal {
      if (op.args().size() != 1) {
        refuse("primop unsafeCoerce# with " + op.args().size()
            + " arguments, arity 1");
      }
      if (op.resultReps().size() != 1) {
        refuse("primop unsafeCoerce# with " + op.resultReps().size()
            + " results, expected 1");
      }
      reps(op.resultReps(), "result");
      Arg a = op.args().get(0);
      arg(a, env);
      List<Rep> have = argReps(a);
      Rep to = op.resultReps().get(0);
      if (have == null || have.size() != 1 || !unsafeCoerceLane(have.get(0), to)) {
        refuse("primop unsafeCoerce# expects a same-lane coercion, got "
            + (have == null ? "unknown" : repNames(have)) + " -> " + to.name());
      }
    }

    void addrToAnyShape(OpE op) throws Refusal {
      if (!"addrToAny#".equals(op.op().name())) {
        return;
      }
      if (op.resultReps().size() == 1) {
        Rep r = op.resultReps().get(0);
        if (r.kind() != Rep.Kind.LIFTED
            && r.kind() != Rep.Kind.UNLIFTED
            && r.kind() != Rep.Kind.BOXED) {
          refuse("primop addrToAny# result 0 expects a boxed"
              + " (LIFTED/UNLIFTED/BOXED) value, got " + r.name());
        }
      }
    }

    /**
     * W2-ATOMIC: {@code atomicModifyMutVar2#} / {@code atomicModifyMutVar_#}
     * results (doc positions 0/1 = Spec results 1/2, the a/c witness) are
     * pinned lifted ({@code a}/{@code c :: Type}): exactly LIFTED. The
     * generic resultRepPoly acceptance below stays as-is (A1/generator
     * declaration bits); this narrowing rejects non-lifted physical
     * declarations first, since lowering stores references. Only narrows
     * full shapes; the generic checks report wrong sizes.
     */
    void atomicModifyShape(OpE op) throws Refusal {
      String name = op.op().name();
      if (!"atomicModifyMutVar2#".equals(name) && !"atomicModifyMutVar_#".equals(name)) {
        return;
      }
      if (op.resultReps().size() == 2) {
        for (int j = 0; j < 2; j++) {
          Rep have = op.resultReps().get(j);
          if (have.kind() != Rep.Kind.LIFTED) {
            refuse("primop " + name + " result " + (j + 1) + " expects a lifted value, got "
                + have.name());
          }
        }
      }
    }

    /**
     * PR-7: document representation must equal Spec for primop argument {@code i}.
     * Empty reps or {@link Rep#VOID} match a void Spec position ({@code State#}).
     * Levity/rep-polymorphic exception-family args (W1.10) accept any non-void
     * single lane when {@link Primops#argRepPoly(String, int)}.
     */
    void primopArgLane(String name, Primops.Spec spec, int i, Arg a) throws Refusal {
      List<Rep> have = argReps(a);
      Rep want = spec.argReps().get(i);
      if (want.isVoid()) {
        if (have != null && !have.isEmpty() && !(have.size() == 1 && have.get(0).isVoid())) {
          refuse("primop " + name + " argument " + i + " expects void (State#), got " + repNames(have));
        }
        return;
      }
      if (have == null) {
        return;
      }
      if (have.isEmpty()) {
        refuse("primop " + name + " argument " + i + " is zero-width");
        return;
      }
      for (Rep r : have) {
        if (!Objects.equals(r, have.get(0))) {
          refuse("primop " + name + " argument " + i + " mixes representations");
          return;
        }
      }
      if (Primops.argRepPoly(name, i)) {
        if (have.size() != 1 || have.get(0).isVoid()) {
          refuse("primop " + name + " argument " + i + " expects a non-void lane, got "
              + repNames(have));
        }
        return;
      }
      // W275-s1c: an INT/WORD primop lane also admits any sized integer
      // lane actual. Every integer lane rides the canonicalised long word
      // lane (sized lanes zero/sign-extended at their binder), and the
      // emitters load that lane directly, so bits are preserved exactly.
      // HOF specialization surfaces this shape (e.g. a WORD8 formal feeding
      // <# in $fBinaryChar2$hofspec10); reference/float lanes still refuse.
      if ((want.kind() == Rep.Kind.INT || want.kind() == Rep.Kind.WORD)
          && have.size() == 1 && integerLaneForCompare(have.get(0))) {
        return;
      }
      if (have.size() != 1 || !(sameWordLane(have.get(0), want)
          || carrierLaneOk(isCarrierArg(name, i), have.get(0), want))) {
        refuse("primop " + name + " argument " + i + " expects " + want.name()
            + ", got " + repNames(have));
      }
    }

    /** B3: reference-lane count without the Stream/filter/count pipeline. */
    private static long countRefs(List<Rep> reps) {
      long refs = 0;
      for (int i = 0; i < reps.size(); i++) {
        if (reps.get(i).isRef()) {
          refs++;
        }
      }
      return refs;
    }

    private static List<String> repNames(List<Rep> reps) {
      List<String> out = new ArrayList<>(reps.size());
      for (int i = 0; i < reps.size(); i++) {
        out.add(reps.get(i).name());
      }
      return out;
    }

    private static boolean isVoidBinder(Binder b) {
      if (b.reps().isEmpty()) {
        return true;
      }
      return b.reps().size() == 1 && b.reps().get(0).isVoid();
    }

    void arg(Arg a, Map<String, Local> env) throws Refusal {
      switch (a) {
        case LitArg la -> lit(la.lit());
        case VarArg va -> valueVar(va.id(), env);
      }
    }

    /**
     * SHOW-A1 V6.4'b (SDA-5): every empty-alts case, for every alt type
     * including {@code multi}, needs a saturated call to a resolved FUNCTION
     * callee that carries {@code dead_end} with present, concrete result
     * representations equal to the binder reps. A per-binding {@link Refusal},
     * never {@link Inconsistent}: an absent defining document refuses one
     * binding instead of aborting the program.
     */
    void emptyAltsDeadEnd(CaseE c) throws Refusal {
      if (!(c.scrut() instanceof App)) {
        refuse("case with no alternatives over a scrutinee that is not a call");
      }
      App app = (App) c.scrut();
      if (app.fun().isLocal()) {
        refuse("case with no alternatives calls a local identity");
      }
      Top t = top(app.fun());
      if (t == null) {
        refuse("case with no alternatives calls " + app.fun() + ", which is not in the program");
      }
      if (t.kind() != TopKind.FUNCTION) {
        refuse("case with no alternatives calls " + app.fun() + ", which is not a function");
      }
      if (app.args().size() != t.arity()) {
        refuse("case with no alternatives calls " + app.fun() + " with " + app.args().size()
            + " arguments, arity " + t.arity());
      }
      Closure callee = (Closure) t.bind().rhs();
      List<Rep> have = callee.typeReps();
      if (have == null || have.isEmpty() || have.contains(Rep.BOXED)) {
        refuse("case with no alternatives calls " + app.fun() + ", which has no concrete result representation");
      }
      if (!callee.deadEnd()) {
        refuse("case with no alternatives calls " + app.fun() + ", which carries no dead_end claim");
      }
      if (!c.binder().reps().equals(have)) {
        refuse("case with no alternatives binds representations " + names(c.binder().reps()) + ", and "
            + app.fun() + " returns " + names(have));
      }
    }

    /**
     * Check result representations below {@code e}, whose value returns where
     * {@code tail} is taken (null when {@code e} is not in tail position).
     */
    void results(Expr e, List<Rep> tail) {
      switch (e) {
        case App app -> callResult(app, tail, "its caller returns", true);
        case CaseE c -> {
          if (c.scrut() instanceof App app) {
            callResult(app, continuationReps(c), "its case continuation takes", false);
          } else {
            results(c.scrut(), null);
          }
          for (Alt alt : c.alts()) {
            results(alt.rhs(), tail);
          }
        }
        case LetE let -> {
          for (Bind b : let.binds()) {
            if (b.rhs() instanceof Closure cl) {
              results(cl.body(), let.noEscape() ? tail : cl.typeReps());
            }
          }
          results(let.body(), tail);
        }
        case TickE tick -> results(tick.body(), tail);
        default -> {}
      }
    }

    private static boolean isSingleVec(List<Rep> reps) {
      return reps != null && reps.size() == 1 && reps.get(0).kind() == Rep.Kind.VEC;
    }

    /**
     * 0028-casevec narrow exception: a prim case with ONLY DEFAULT over a
     * vector admits iff alt rep, binder, and scrutinee are one equal
     * vec:N:E and the default carries no binders. The default runs
     * without compareLiteral/word-load; any literal, binder, or rep
     * mismatch stays refused.
     */
    private boolean isLegitPrimVecDefault(CaseE c) {
      if (!c.altType().t().equals("prim")) {
        return false;
      }
      if (c.alts().size() != 1 || !c.alts().get(0).c().equals("default")
          || !c.alts().get(0).binders().isEmpty()) {
        return false;
      }
      Rep alt = c.altType().rep();
      List<Rep> breps = c.binder().reps();
      if (alt == null || alt.kind() != Rep.Kind.VEC || breps == null
          || breps.size() != 1 || !alt.equals(breps.get(0))) {
        return false;
      }
      Rep scrut = knownVecRep(c.scrut());
      return scrut != null && scrut.equals(alt);
    }

    /**
     * Exact vector rep of a known scrutinee, or null. Mirrors
     * knownVecScrutinee for direct results, locals, callees, and
     * tick/let wrappers; case-wrapped scrutinees stay null (the inner
     * binder does not prove the inner result), so they stay refused.
     */
    private Rep knownVecRep(Expr scrut) {
      return switch (scrut) {
        case OpE op -> isSingleVec(op.resultReps()) ? op.resultReps().get(0) : null;
        case App app -> {
          if (app.args().isEmpty() && app.fun().isLocal()) {
            List<Rep> r = localReps.get(app.fun().key());
            yield isSingleVec(r) ? r.get(0) : null;
          }
          if (app.fun().isLocal()) {
            yield null;
          }
          Top t = top(app.fun());
          if (t == null || t.kind() != TopKind.FUNCTION
              || app.args().size() != t.arity()
              || !(t.bind().rhs() instanceof Closure cl)) {
            yield null;
          }
          yield concrete(cl.typeReps()) && isSingleVec(cl.typeReps())
              ? cl.typeReps().get(0) : null;
        }
        case TickE tick -> knownVecRep(tick.body());
        case LetE let -> knownVecRep(let.body());
        default -> null;
      };
    }

    /**
     * F-VEC-REF-001: whether the scrutinee is known to be exactly one
     * vector value. Covers direct primop results, zero-arg uses of
     * VEC-typed locals, saturated calls of VEC-typed callees, and
     * tick/let/case wrappers around any of those. Anything else
     * (literals, constructors, unsaturated/unknown calls) is not a
     * known vector and stays admitted.
     */
    private boolean knownVecScrutinee(Expr scrut) {
      return switch (scrut) {
        case OpE op -> isSingleVec(op.resultReps());
        case App app -> {
          if (app.args().isEmpty() && app.fun().isLocal()) {
            yield isSingleVec(localReps.get(app.fun().key()));
          }
          if (app.fun().isLocal()) {
            yield false;
          }
          Top t = top(app.fun());
          if (t == null || t.kind() != TopKind.FUNCTION
              || app.args().size() != t.arity()
              || !(t.bind().rhs() instanceof Closure cl)) {
            yield false;
          }
          yield concrete(cl.typeReps()) && isSingleVec(cl.typeReps());
        }
        case TickE tick -> knownVecScrutinee(tick.body());
        case LetE let -> knownVecScrutinee(let.body());
        case CaseE inner -> isSingleVec(continuationReps(inner));
        default -> false;
      };
    }

    private List<Rep> continuationReps(CaseE c) {
      if (!c.altType().t().equals("multi")) {
        return c.binder().reps();
      }
      for (Alt alt : c.alts()) {
        if (alt.c().equals("data")) {
          List<Rep> reps = new ArrayList<>(alt.binders().size());
          for (Binder b : alt.binders()) {
            reps.addAll(b.reps());
          }
          return reps;
        }
      }
      return List.of();
    }

    private void callResult(App app, List<Rep> want, String what, boolean tailCall) {
      if (want == null || want.isEmpty() || app.fun().isLocal()) {
        return;
      }
      Top t = top(app.fun());
      if (t == null || t.kind() != TopKind.FUNCTION || app.args().size() != t.arity()) {
        return;
      }
      Closure callee = (Closure) t.bind().rhs();
      List<Rep> have = callee.typeReps();
      if (concrete(have) && !argumentRepsAgree(want, have)) {
        // Revision 3 tail-bottom (owner-resolved 2.2): a saturated tail
        // call to a resolved dead_end-marked callee with present concrete
        // reps on both sides never returns normally, so the mismatch
        // check is impossible geometry, not a real mismatch — omit ONLY
        // it. Scrutinee/non-tail positions, args, saturation, capacities,
        // and ordinary mismatches keep their refusal exactly.
        if (tailCall && callee.deadEnd() && concrete(want)) {
          return;
        }
        throw new Inconsistent(binding + ": call of " + app.fun() + " returns representations " + names(have)
            + ", and " + what + " " + names(want));
      }
    }

    void app(App app, Map<String, Local> env) throws Refusal {
      Ident f = app.fun();
      int n = app.args().size();
      for (Arg a : app.args()) {
        arg(a, env);
      }
      // Key-scoped callees first (see valueVar): global-shaped internal
      // tops bound by an enclosing let are local callees here.
      if (f.isLocal() || env.containsKey(f.key())) {
        Local k = env.get(f.key());
        if (k == null) {
          refuse("unbound local " + f);
        }
        if (k == Local.JOIN) {
          int arity = joinArity.get(f.key());
          if (n != arity) {
            refuse("jump to " + f + " with " + n + " arguments, arity " + arity);
          }
        } else if (k == Local.FUNCTION) {
          // Under-saturation builds a PAP; exact/oversat use known call + APPLY frames.
        } else if (n > 0) {
          // VALUE / FUN_VALUE / THUNK / CON_VALUE: generic apply (or refuse CON later in codegen).
          if (k == Local.CON_VALUE) {
            refuse("call of constructor value " + f);
          }
          // VALUE, FUN_VALUE, THUNK: admitted; codegen forces thunks then applies.
        }
        return;
      }
      if (n == 0) {
        // Global zero-argument apps are value uses, including constructor
        // workers whose caller descriptor must agree with a supplied owner.
        valueVar(f, env);
        return;
      }
      Doc owner = programDoc(f.module());
      if ((owner == null || !owner.unit().equals(f.unit()))
          && isApplicativeConditional(f)
          && n == 3
          && app.args().get(0) instanceof VarArg dictArg
          && app.args().get(1) instanceof VarArg
          && app.args().get(2) instanceof VarArg
          && applicativePureOf(top(dictArg.id())) != null
          && hasBoolConstructors(doc)) {
        // W273 applicative-conditional row (see APPLICATIVE_COND_MODULE):
        // Codegen lowers the defining case split inline; the args were
        // already checked and reference-collected above.
        return;
      }
      if (owner == null || !owner.unit().equals(f.unit())) {
        refuse("call of " + f + " from unit " + f.unit() + ", which is not in the program");
      }
      Top t = top(f);
      if (t == null) {
        refuse("program binding " + f + " not found");
      }
      refs.add(f.key());
      switch (t.kind()) {
        case FUNCTION -> {
          List<Binder> params = ((Closure) t.bind().rhs()).args();
          // Every supplied prefix is checked, including undersaturated calls
          // that build a PAP. Surplus arguments retain their APPLY path.
          for (int i = 0; i < Math.min(n, t.arity()); i++) {
            List<Rep> want = params.get(i).reps();
            List<Rep> have = argReps(app.args().get(i));
            if (have != null && !argumentRepsAgree(want, have)) {
              throw new Inconsistent(binding + ": call of " + f + " passes representations " + names(have)
                  + ", and the binding takes " + names(want));
            }
          }
        }
        case STATIC_CON -> {
          if (n > 0) {
            refuse("call of constructor value " + f);
          }
        }
        case THUNK -> {
          // CALL-OF-THUNK (AC15): a top-level thunk/CAF applied to arguments
          // is entered, then the value is applied (codegen routes it through
          // Apply, which enters Thunk targets behind an apply frame). All-real
          // applications are admitted, plus (HELLO-VOID-APPLY) exactly one
          // zero-width actual, lowered through the ADR 0018 void step
          // (Apply.applyVoid, S1 RTS-owned). Every other void shape keeps
          // refusing loudly. The predicate agrees exactly with codegen's
          // zeroWidthArg, which backstops anyway (owned refusal, F4).
          if (n > 0) {
            thunkCallArgs(app, f, t);
          }
        }
        case ADDR -> {
          if (n > 0) {
            refuse("call of static address " + f);
          }
        }
        case OTHER -> {
          if (n > 0) {
            refuse("call of " + f + ", which is not a function");
          }
        }
      }
    }

    /**
     * Refuse a top-level thunk/CAF call outside the lowered shape
     * (CALL-OF-THUNK narrowness). The target must be able to evaluate to a
     * function value: exactly one lifted (or levity-unknown {@code boxed})
     * representation — arrow types are always lifted, so any other binder
     * shape is ill-typed and stays refused (FC-4). Then either every actual
     * carries a runtime value, the call is exactly one zero-width actual
     * (HELLO-VOID-APPLY: lowered through {@code Apply.applyVoid}), or the
     * call is value actuals plus exactly one trailing zero-width actual
     * (S6 mirror: lowered through {@code genericApply}'s marker-only void
     * frame); every other void shape (three-or-more-void,
     * VOID-first/middle, all-void, local completion) still refuses.
     * Exactly-two-zero-width (VV, Goal 0024 revision 2026-10-19) admits
     * above through the shared V1-now/V2-marker shape.
     * The local rule mirrors {@code Method.bind} (an empty or single-void
     * binder takes no slot); the global rule mirrors {@code zeroWidthGlobal}
     * (an empty-reps external with no constructor descriptor — the {@code
     * (##)} worker keeps its constructor load — and no program binding
     * carries no value). Literals always carry a value; an unknown local
     * shape admits and lets codegen fail closed (F4).
     *
     * <p>CT-2 note: the local rule never fires on unarised GHC output —
     * unarisation globalises State# actuals to {@code void#} (the M-C
     * mutant, which disables this rule, survives the suite). It stays as
     * defense-in-depth: handcrafted JSTG with a local VOID-rep actual
     * still classifies correctly, and codegen backstops anyway.
     */
    void thunkCallArgs(App app, Ident f, Top t) throws Refusal {
      List<Rep> target = t.bind().binder().reps();
      if (target.size() != 1 || (target.get(0).kind() != Rep.Kind.LIFTED && target.get(0).kind() != Rep.Kind.BOXED)) {
        refuse("call of thunk " + f + ", whose value is not a function");
      }
      // HELLO-VOID-APPLY (CT-1): exactly one zero-width actual lowers
      // through Apply.applyVoid on the THUNK codegen path; every other
      // void shape still refuses below.
      if (app.args().size() == 1 && isZeroWidthActual(app.args().get(0))) {
        return;
      }
      // VV (Goal 0024 revision 2026-10-19): exactly two zero-width
      // actuals lower through the shared unknownApplyVV shape (V1 now,
      // V2 through one pushed marker-only void frame); three-or-more
      // all-void, mixed, and non-trailing shapes still refuse below.
      if (app.args().size() == 2 && isZeroWidthActual(app.args().get(0))
          && isZeroWidthActual(app.args().get(1))) {
        return;
      }
      // HELLO-VOID-APPLY trailing (S6 mirror, Hello205
      // setCloseOnExec3): one or more value-carrying actuals plus
      // exactly one trailing zero-width actual lowers through
      // genericApply's marker-only void frame (the $witerFrames
      // [W,R,V] precedent); VOID-first/middle, extra/lone VOID,
      // and all-void shapes still refuse below.
      if (app.args().size() >= 2
          && isZeroWidthActual(app.args().get(app.args().size() - 1))) {
        boolean leadingOk = true;
        for (int i = 0; i < app.args().size() - 1 && leadingOk; i++) {
          if (isZeroWidthActual(app.args().get(i))) {
            leadingOk = false;
          }
        }
        if (leadingOk) {
          return;
        }
      }
      for (Arg a : app.args()) {
        if (isZeroWidthActual(a)) {
          refuse("call of thunk " + f + " applies a zero-width argument (void arity, ADR 0018 pending)");
        }
      }
    }

    /**
     * Whether an actual carries no runtime value: a zero-width local (the
     * {@code Method.bind} mirror), or a zero-width global (the {@code
     * zeroWidthGlobal} mirror). Literals, program bindings, and unknown
     * local shapes are real (unknown locals admit; codegen fails closed).
     */
    boolean isZeroWidthActual(Arg a) {
      if (!(a instanceof VarArg va)) {
        return false;
      }
      if (va.id().isLocal()) {
        List<Rep> r = localReps.get(va.id().key());
        return r != null && (r.isEmpty() || (r.size() == 1 && r.get(0).isVoid()));
      }
      // A program binding is real (zeroWidthGlobal agrees via program()).
      if (top(va.id()) != null) {
        return false;
      }
      External e = doc.externals().get(va.id().key());
      return e != null && e.reps().isEmpty()
          && !doc.constructors().containsKey(conKeyOfWorker(va.id()));
    }
  }

  /**
   * A result with a fixed representation. A callee whose result type has no
   * representation ({@code type_reps} absent or empty) or an unfixed levity
   * ({@code boxed}) may be used at another representation, as GHC uses a
   * diverging call, so its caller's continuation shows nothing stale (Goal 0005
   * review round A2, findings 1 and 2).
   */
  private static boolean concrete(List<Rep> reps) {
    return reps != null && !reps.isEmpty() && !reps.contains(Rep.BOXED);
  }

  /** Any integer lane carried by the canonicalised long word lane. */
  static boolean integerLaneForCompare(Rep r) {
    return r != null && switch (r.kind()) {
      case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> true;
      default -> false;
    };
  }

  /**
   * W273-s2e: the 64-bit word lane carries both {@code Int#} and {@code Word#}
   * bit patterns identically on this target (one long slot, sign-blind lane
   * load/store), and GHC's unariser emits exactly that interchange for
   * unboxed-sum tags: the tag formal is {@code Word#} while the tag literal
   * and the tag case binder are {@code Int#} (unboxedsums3/6/9/11), and the
   * UnalignedAddrPrimOps offset/value lanes cross the same pair through
   * {@code word2Int#}-shaped conversions. Agreement is therefore exact
   * equality extended by the single {@code INT}/{@code WORD} swap; every
   * other rep pair (sized lanes, float/double, reference lanes) still
   * requires equality, so stale caller/callee tables keep refusing.
   */
  static boolean sameWordLane(Rep a, Rep b) {
    return Objects.equals(a, b)
        || (a.kind() == Rep.Kind.INT && b.kind() == Rep.Kind.WORD)
        || (a.kind() == Rep.Kind.WORD && b.kind() == Rep.Kind.INT);
  }

  /** Empty and singleton VOID are the two supported zero-width encodings. */
  private static boolean argumentRepsAgree(List<Rep> want, List<Rep> have) {
    boolean wantVoid = want.isEmpty() || want.equals(ONE_VOID);
    boolean haveVoid = have.isEmpty() || have.equals(ONE_VOID);
    if (wantVoid || haveVoid) {
      return wantVoid ? haveVoid : want.equals(have);
    }
    return want.size() == have.size()
        && java.util.stream.IntStream.range(0, want.size())
            .allMatch(i -> sameWordLane(want.get(i), have.get(i)));
  }

  private static List<String> fieldNames(Constructor c) {
    return c.fieldReps() == null ? List.of() : names(c.fieldReps());
  }

  private static List<String> names(List<Rep> reps) {
    List<String> out = new ArrayList<>(reps.size());
    for (int i = 0; i < reps.size(); i++) {
      Rep r = reps.get(i);
      out.add(r.kind() == Rep.Kind.VEC ? r.name() : r.diagnosticName());
    }
    return out;
  }

  /** The constructor identity of a constructor worker's binding identity. */
  static String conKeyOfWorker(Ident worker) {
    return ghcjvm.rts.Json.render(
        Map.of("entity", "constructor", "module", worker.module(), "name", worker.name(), "ns", "d", "unit", worker.unit()));
  }

  static String userFfiRepName(Rep r) {
    if (r == null) {
      return null;
    }
    return switch (r.kind()) {
      case INT -> "int";
      case INT64 -> "int64";
      case INT32 -> "int32";
      case INT16 -> "int16";
      case INT8 -> "int8";
      case WORD -> "word";
      case WORD64 -> "word64";
      case WORD32 -> "word32";
      case WORD16 -> "word16";
      case WORD8 -> "word8";
      case FLOAT -> "float";
      case DOUBLE -> "double";
      case ADDR -> "addr";
      case UNLIFTED -> "unlifted";
      default -> null;
    };
  }
}
