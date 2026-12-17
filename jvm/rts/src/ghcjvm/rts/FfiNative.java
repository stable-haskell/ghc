// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * FFM dynamic function-pointer calls ({@code foreign import ccall
 * "dynamic"}): signature-shape parsing and target-segment resolution for
 * the {@code "<dynamic>"} arm of {@code MallocOps.invokeForeign}
 * (INV-FFI-001/002).
 *
 * <p>Note [Dynamic FFI signature shapes]: a dynamic call reaches the RTS
 * in two signature spellings. The compiled legacy path spells the FunPtr
 * as lane 0 ({@code "addr,int32->int32"}, {@code args[0]} is the FunPtr,
 * the remaining lanes are the C arguments). The boxed plan/bootstrap
 * path ({@code invokeForeignPlan} with a {@code null} plan, linked by
 * {@code FfiDowncallBootstrap} for a {@code "<dynamic>"} site) spells
 * only the C arguments ({@code "int32->int32"}) and still passes the
 * FunPtr as {@code args[0]}. The spelling is recovered from the argument
 * count alone: {@code reps == args} with a pointer lane 0 is the first
 * shape; {@code reps == args - 1} is the second. Anything else refuses
 * fail-closed instead of pointing the FFM downcall at the wrong lane
 * (the pre-fix code skipped lane 0 unconditionally, silently calling
 * the target with the FunPtr address as its first C argument). The
 * normalized form always carries the FunPtr as lane 0, so downstream
 * adjustor dispatch and plan offsets are identical for both spellings.
 *
 * <p>The FunPtr carrier may be an {@code Addr} (label resolutions,
 * adjustor stubs), a raw address word (a {@code FunPtr} round-tripped
 * through {@code Word} lanes), or {@code null}. Junk carriers refuse
 * through {@code MallocOps.toNativeAddress}; a zero/null target refuses
 * in the caller, never reaching {@code downcallHandle}.
 */
final class FfiNative {
  private FfiNative() {}

  /** Normalized dynamic signature: {@code rawArgReps[0]} is the FunPtr lane. */
  record DynamicSig(String[] rawArgReps, String resRep) {}

  /**
   * Parse {@code sig} against the {@code argCount} boxed arguments
   * (FunPtr first) and return the normalized lane vector. Refuses
   * malformed signatures, a missing FunPtr argument, and any
   * signature/argument arity mismatch with {@code REFUSED} diagnostics.
   */
  static DynamicSig parseDynamicSig(String sig, int argCount) {
    int arrow = sig == null ? -1 : sig.indexOf("->");
    // W306: exactly one arrow separates lanes from the result rep; a
    // second one (e.g. "addr,int32->int32->int32") would otherwise be
    // absorbed into resRep and accepted here as a lane name.
    if (arrow < 0 || sig.indexOf("->", arrow + 2) >= 0) {
      throw new IllegalStateException("REFUSED: malformed FFI signature " + sig);
    }
    String resRep = sig.substring(arrow + 2).trim();
    if (resRep.isEmpty()) {
      throw new IllegalStateException("REFUSED: malformed FFI signature " + sig);
    }
    String argPart = sig.substring(0, arrow).trim();
    String[] reps = argPart.isEmpty() ? new String[0] : argPart.split(",", -1);
    for (int i = 0; i < reps.length; i++) {
      reps[i] = reps[i].trim();
      if (reps[i].isEmpty()) {
        throw new IllegalStateException("REFUSED: malformed FFI signature " + sig);
      }
    }
    if (argCount < 1) {
      throw new IllegalStateException("REFUSED: <dynamic> call needs a function-pointer argument");
    }
    if (reps.length == argCount
        && reps.length > 0
        && ("addr".equals(reps[0]) || "unlifted".equals(reps[0]))) {
      return new DynamicSig(reps, resRep);
    }
    if (reps.length == argCount - 1) {
      String[] normalized = new String[reps.length + 1];
      normalized[0] = "addr";
      System.arraycopy(reps, 0, normalized, 1, reps.length);
      return new DynamicSig(normalized, resRep);
    }
    throw new IllegalStateException(
        "REFUSED: <dynamic> signature/argument arity mismatch: sig "
            + sig
            + " takes "
            + reps.length
            + " C lane(s) but "
            + argCount
            + " argument(s) including the FunPtr were passed");
  }

  /**
   * The native target segment for a dynamic FunPtr carrier: a raw
   * address word resolves to its segment directly, every other carrier
   * goes through {@code MallocOps.toNativeAddress} unchanged.
   */
  static java.lang.foreign.MemorySegment targetSegment(Object funPtr) {
    if (funPtr == null) {
      return java.lang.foreign.MemorySegment.NULL;
    }
    if (funPtr instanceof Number n) {
      long address = n.longValue();
      return address == 0L
          ? java.lang.foreign.MemorySegment.NULL
          : java.lang.foreign.MemorySegment.ofAddress(address);
    }
    return MallocOps.toNativeAddress(funPtr);
  }
}
