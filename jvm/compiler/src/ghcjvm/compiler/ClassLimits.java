// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * JVM class/method/constant-pool structural limits (operator D6 / Goal 0024).
 *
 * <p>Pre-check happens on the emission path before an oversized classfile is
 * handed to the verifier or linker. Failures name the owning binding when
 * known (Brief C attribution). The sharding envelope below is normative in
 * {@code docs/operations/RESOURCE-BUDGETS.md} (Goal 0024, operator D6);
 * this class freezes the numbers the emitter enforces.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * every failure construction below is outlined off the hot check and
 * built with {@code .concat(...)} (never {@code +}), so the hot
 * require-paths carry zero {@code invokedynamic} string-concat.
 */
public final class ClassLimits {
  private ClassLimits() {}

  /** Blocks per {@code <init>} shard ({@code initInfos$k}); envelope: 1818 (CS1-2 option b). */
  public static final int SHARD_BLOCKS = 1818;

  /**
   * Blocks per {@code run} shard ({@code runRange$k}); envelope: 250 (OPT-01: under HotSpot
   * 8K HugeMethodLimit).
   *
   * <p>History (P2 slot3 perf-regression remediation): WO-NOFIB-O2-C2-BAILOUT cut this to 24
   * so every {@code runRange$k} worst case ({@code 24 * 10 + 64 = 304 B}) stayed under C2
   * {@code FreqInlineSize} (325 B) and the dispatch would inline and collapse. Measured
   * against the audit (Wave 39 {@code 1f13cecec} {@code ->} Wave 40 {@code 41f279802}:
   * {@code integer-divmod} warm {@code 1.89x -> 12.38x}, NoFib geomean {@code 7.10x -> 10.96x},
   * every tier-1 cell and every NoFib category regressed warm and cold) the collapse did not
   * materialize: 10x more shard boundaries mean 10x more {@code run -> runRange$k -> bN}
   * round-trips per block transition plus 10x more methods to load, verify, and JIT-compile,
   * while hot loops that fit in one 250-block shard now span many 24-block shards. Restored to
   * the last-known-good 250 (Wave 39: {@code integer-divmod} 1.89x, NoFib 7.10x); the two-level
   * {@code runMid$g} valve ({@link #RUN_SINGLE_LEVEL_SHARDS_MAX}, {@link #RUN_MID_FANOUT})
   * is retained for pathological modules past 6000 blocks, so no dispatch level can grow
   * without bound.
   */
  public static final int RUN_SHARD_BLOCKS = 250;

  /**
   * Worst-case {@code <init>} bytes per block: {@code dup}/{@code aload} (1) +
   * 9x{@code ldc} (3 each worst case {@code ldc_w}; FUNCTION blocks carry the
   * explicit formal arity, ADR 0018) + {@code aload_0} (1) +
   * {@code invokestatic} (3) + {@code aastore} (1) = 33. Covers both the
   * single-method shape ({@code dup}) and the shard helpers ({@code aload}).
   * Any change to the per-block sequence must update this bound (derived
   * from the shared emitter by {@code CompilerAbiCheck}, CS1-2).
   */
  public static final int INIT_BYTES_PER_BLOCK_MAX = 33;

  /**
   * Worst-case {@code <init>} bytes per THUNK block: {@code dup}/{@code aload}
   * (1) + 8x{@code ldc} (3 each worst case {@code ldc_w}; the THUNK path
   * carries the proof bit instead of the kind constant) + {@code aload_0}
   * (1) + {@code invokestatic} (3) + {@code aastore} (1) = 30. Any change to
   * the per-block sequence must update this bound (derived from the shared
   * emitter by {@code CompilerAbiCheck}, CS1-2, which measures the THUNK
   * delta at exactly 30 B).
   */
  public static final int INIT_BYTES_PER_THUNK_BLOCK_MAX = 30;

  /**
   * Worst-case per-CAF bytes: {@code aload} (1) + {@code ldc} index (3) +
   * {@code getstatic} (3) + {@code ldc} key (3) + {@code new} (3) + {@code dup}
   * (1) + {@code aload_0} (1) + {@code getfield} (3) + {@code ldc} label (3) +
   * {@code aaload} (1) + {@code invokespecial} (3) + {@code invokevirtual} (3) +
   * {@code aastore} (1) = 29.
   */
  public static final int CAF_BYTES_PER_ENTRY_MAX = 29;

  /**
   * Worst-case {@code run} bytes per block: tableswitch slot (4) + dispatch
   * ({@code aload_0}, {@code aload_2}, {@code invokevirtual}, {@code ireturn} =
   * 6) = 10.
   */
  public static final int RUN_BYTES_PER_BLOCK_MAX = 10;

  /**
   * Run shards per mid dispatcher ({@code runMid$g}); envelope: 16
   * (WO-NOFIB-O2-C2-BAILOUT). A full mid (16 shards) costs about
   * {@code 16 * 10 + 64 = 224 B}, far from the 512 B dispatcher cap the
   * sharding checks pin and under {@link HotMethodOutliner#FREQ_INLINE_SIZE}.
   */
  public static final int RUN_MID_FANOUT = 16;

  /**
   * Shards at or below which {@code run} dispatches single-level (P2
   * rb-tree-map remediation): one guarded quotient switch straight to the
   * owning {@code runRange$k}, with no {@code runMid$g} level in between.
   * A single-level {@code run} costs about {@code shards * 10 + 64} for the
   * switch and fault epilogue, plus the {@code iflt}/{@code idiv} guard
   * (about a dozen bytes): 24 shards land near 316 B, under
   * {@link HotMethodOutliner#FREQ_INLINE_SIZE}, while 25 shards would reach
   * past it. Past this many shards {@code run} switches to the two-level
   * dispatch ({@code run} over {@code runMid$g} over {@code runRange$k}) so
   * every dispatcher level stays small and inlinable no matter how large
   * the module gets: a single-level quotient switch over 84+ shards reached
   * 956 B and tripped the 512 B cap. General shape budget only; no
   * benchmark, module, or symbol enters this decision.
   */
  public static final int RUN_SINGLE_LEVEL_SHARDS_MAX = 24;

  /**
   * Backstop for shard helpers ({@code initInfos$k}/{@code fillCafs$k}):
   * {@code SHARD_BLOCKS} x {@code INIT_BYTES_PER_BLOCK_MAX} + 1 return byte
   * = 59995, under {@link #METHOD_CODE_MAX} in the worst case (provable
   * estimate ceiling 1983 blocks; the 1818 operating point keeps margin).
   */
  public static final int SHARD_CODE_MAX = 60000;

  /**
   * Inline dispatch weight budget for one switch (w271-s2d): a case whose
   * residual inline arms exceed this many AST nodes must outline further
   * arms (down to {@link #ARM_LIFT_FLOOR_WEIGHT}) until the dispatch that
   * stays in the entry method fits, instead of refusing at
   * {@link #METHOD_CODE_MAX} after emission. Shared with
   * {@code ColdArmOutlining.CASE_WEIGHT_BUDGET} so the two cannot drift.
   */
  public static final int INLINE_CASE_WEIGHT_MAX = 400;

  /**
   * Smallest arm the adaptive second tier may outline (w271-s2d): arms
   * below the {@code ColdArmOutlining} hot threshold (24) but at or above
   * this floor still lift when the residual dispatch would otherwise
   * exceed {@link #INLINE_CASE_WEIGHT_MAX}. Below the floor the call
   * overhead outweighs the dispatch saving, so the arm stays inline.
   */
  public static final int ARM_LIFT_FLOOR_WEIGHT = 6;

  /**
   * Constant-pool headroom reserved per hot-condy emission (w271-s2d): a
   * {@code CONSTANT_Dynamic} plus its name/type, bootstrap handle and
   * UTF-8 entries costs several pool slots, so the condy gate stops at
   * {@code POOL_SAFE - CONDY_POOL_HEADROOM} and the last emitted condy
   * can never push the class over the Stage-1 trigger by itself.
   */
  public static final int CONDY_POOL_HEADROOM = 16;

  /** Stage-2 trigger (ADR 0012 §1 shard classes): pool entries above this refuse. */
  public static final int POOL_SAFE = 60000;

  /** Stage-2 trigger (ADR 0012 §1 shard classes): methods above this refuse. */
  public static final int METHODS_SAFE = 60000;

  /**
   * Shard count for {@code blocks} entries at {@code shardBlocks} per shard:
   * {@code max(1, ceil(blocks / shardBlocks))}. The empty module keeps one
   * (trivial) shard so the no-shard fast path applies.
   */
  public static int shardCount(int blocks, int shardBlocks) {
    if (blocks <= 0 || shardBlocks <= 0) {
      return 1;
    }
    return Math.max(1, (blocks + shardBlocks - 1) / shardBlocks);
  }

  /** JVMS §4.7.3 / §4.9: {@code Code_attribute.code_length} max. */
  public static final int METHOD_CODE_MAX = 65535;

  /** JVMS §4.1: constant-pool count max (u2, excluding long/double width). */
  public static final int POOL_MAX = 65535;

  /** JVMS §4.1: methods_count max. */
  public static final int METHODS_COUNT_MAX = 65535;

  /**
   * Refuse when a method's code attribute would exceed {@link #METHOD_CODE_MAX}.
   *
   * @param ownerPretty binding pretty-name for the diagnostic, or {@code null}
   * @param codeBytes estimated or measured code length
   * @throws Codegen.Failure with an owner-attributed message
   */
  public static void requireMethodCode(String ownerPretty, int codeBytes) throws Codegen.Failure {
    if (codeBytes > METHOD_CODE_MAX) {
      throw methodCodeFailure(ownerPretty, codeBytes);
    }
  }

  /** B3: cold failure construction, outlined so the hot check stays inline-friendly. */
  private static Codegen.Failure methodCodeFailure(String ownerPretty, int codeBytes) {
    String who = ownerPretty == null ? "<module>" : ownerPretty;
    return new Codegen.Failure(
        who.concat(": method code length ").concat(String.valueOf(codeBytes))
            .concat(" exceeds METHOD_CODE_MAX=").concat(String.valueOf(METHOD_CODE_MAX)));
  }

  /**
   * Refuse when the class constant pool would exceed {@link #POOL_MAX}.
   *
   * @param ownerPretty binding pretty-name for the diagnostic, or {@code null}
   * @param poolEntries estimated or measured pool entry count
   */
  public static void requirePool(String ownerPretty, int poolEntries) throws Codegen.Failure {
    if (poolEntries > POOL_MAX) {
      throw poolFailure(ownerPretty, poolEntries);
    }
  }

  /** B3: cold failure construction, outlined so the hot check stays inline-friendly. */
  private static Codegen.Failure poolFailure(String ownerPretty, int poolEntries) {
    String who = ownerPretty == null ? "<module>" : ownerPretty;
    return new Codegen.Failure(
        who.concat(": constant pool size ").concat(String.valueOf(poolEntries))
            .concat(" exceeds POOL_MAX=").concat(String.valueOf(POOL_MAX)));
  }

  /**
   * Refuse when the class methods_count would exceed {@link #METHODS_COUNT_MAX}.
   *
   * @param methodCount number of methods about to be emitted (blocks + fixed)
   */
  public static void requireMethodCount(String ownerPretty, int methodCount) throws Codegen.Failure {
    if (methodCount > METHODS_COUNT_MAX) {
      throw methodCountFailure(ownerPretty, methodCount);
    }
  }

  /** B3: cold failure construction, outlined so the hot check stays inline-friendly. */
  private static Codegen.Failure methodCountFailure(String ownerPretty, int methodCount) {
    String who = ownerPretty == null ? "<module>" : ownerPretty;
    return new Codegen.Failure(
        who.concat(": method count ").concat(String.valueOf(methodCount))
            .concat(" exceeds METHODS_COUNT_MAX=").concat(String.valueOf(METHODS_COUNT_MAX)));
  }

  /**
   * Refuse when a shard's worst-case estimate would exceed {@link #METHOD_CODE_MAX}.
   * The estimate is {@code entries * bytesPerEntry + 64} (64 covers the method
   * prologue/epilogue and dispatch header with margin). Aggregate check: callers
   * pass a {@code null} owner so the diagnostic names {@code <module>} (never an
   * unrelated last binding) and the failure stays ownerless, i.e. not F4-retried.
   */
  public static void requireShardEstimate(String ownerPretty, String what, int entries, int bytesPerEntry)
      throws Codegen.Failure {
    long estimate = (long) entries * bytesPerEntry + 64;
    if (estimate > METHOD_CODE_MAX) {
      throw shardEstimateFailure(ownerPretty, what, entries, bytesPerEntry, estimate);
    }
  }

  /** B3: cold failure construction, outlined so the hot check stays inline-friendly. */
  private static Codegen.Failure shardEstimateFailure(
      String ownerPretty, String what, int entries, int bytesPerEntry, long estimate) {
    String who = ownerPretty == null ? "<module>" : ownerPretty;
    return new Codegen.Failure(who.concat(": ").concat(what).concat(" worst-case estimate ")
        .concat(String.valueOf(estimate)).concat(" bytes (").concat(String.valueOf(entries))
        .concat(" entries at ").concat(String.valueOf(bytesPerEntry))
        .concat(" B/entry) exceeds METHOD_CODE_MAX=").concat(String.valueOf(METHOD_CODE_MAX)));
  }

  /**
   * Refuse when a measured shard helper ({@code initInfos$k}/{@code fillCafs$k})
   * exceeds {@link #SHARD_CODE_MAX}. Backstop behind {@link #requireMethodCode}:
   * helpers must fit 60 KiB, not merely the JVMS cap, so emission drift fails
   * with an attributed diagnostic instead of a bare JDK throw.
   */
  public static void requireShardCode(String ownerPretty, String methodName, int codeBytes)
      throws Codegen.Failure {
    if (codeBytes > SHARD_CODE_MAX) {
      throw shardCodeFailure(ownerPretty, methodName, codeBytes);
    }
  }

  /** B3: cold failure construction, outlined so the hot check stays inline-friendly. */
  private static Codegen.Failure shardCodeFailure(String ownerPretty, String methodName, int codeBytes) {
    String who = ownerPretty == null ? "<module>" : ownerPretty;
    return new Codegen.Failure(who.concat(": shard method ").concat(methodName)
        .concat(" code length ").concat(String.valueOf(codeBytes))
        .concat(" exceeds SHARD_CODE_MAX=").concat(String.valueOf(SHARD_CODE_MAX)));
  }

  /**
   * Refuse when the class footprint crosses the Stage-2 trigger: pool entries
   * above {@link #POOL_SAFE} or methods above {@link #METHODS_SAFE} need
   * inter-class shard classes under ADR 0012 §1, which S1 does not emit. The
   * diagnostic names Stage 2 so the refusal is actionable.
   */
  public static void requireStage1Footprint(String ownerPretty, int poolEntries, int methodCount)
      throws Codegen.Failure {
    if (poolEntries > POOL_SAFE || methodCount > METHODS_SAFE) {
      throw stage1FootprintFailure(ownerPretty, poolEntries, methodCount);
    }
  }

  /** B3: cold failure construction, outlined so the hot check stays inline-friendly. */
  private static Codegen.Failure stage1FootprintFailure(String ownerPretty, int poolEntries, int methodCount) {
    String who = ownerPretty == null ? "<module>" : ownerPretty;
    if (poolEntries > POOL_SAFE) {
      return new Codegen.Failure(who.concat(": constant pool size ")
          .concat(String.valueOf(poolEntries)).concat(" exceeds POOL_SAFE=")
          .concat(String.valueOf(POOL_SAFE))
          .concat(" (Stage 2: shard classes under ADR 0012 section 1)"));
    }
    return new Codegen.Failure(who.concat(": method count ").concat(String.valueOf(methodCount))
        .concat(" exceeds METHODS_SAFE=").concat(String.valueOf(METHODS_SAFE))
        .concat(" (Stage 2: shard classes under ADR 0012 section 1)"));
  }
}
