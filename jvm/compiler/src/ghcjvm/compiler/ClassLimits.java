// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * JVM class/method/constant-pool structural limits (operator D6 / Goal 0024).
 *
 * <p>Pre-check happens on the emission path before an oversized classfile is
 * handed to the verifier or linker. Failures name the owning binding when
 * known (Brief C attribution). Numeric envelope for sharding remains OPEN in
 * {@code RESOURCE-BUDGETS.md}; this class freezes the hard JVMS caps only.
 */
public final class ClassLimits {
  private ClassLimits() {}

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
      String who = ownerPretty == null ? "<module>" : ownerPretty;
      throw new Codegen.Failure(
          who + ": method code length " + codeBytes + " exceeds METHOD_CODE_MAX=" + METHOD_CODE_MAX);
    }
  }

  /**
   * Refuse when the class constant pool would exceed {@link #POOL_MAX}.
   *
   * @param ownerPretty binding pretty-name for the diagnostic, or {@code null}
   * @param poolEntries estimated or measured pool entry count
   */
  public static void requirePool(String ownerPretty, int poolEntries) throws Codegen.Failure {
    if (poolEntries > POOL_MAX) {
      String who = ownerPretty == null ? "<module>" : ownerPretty;
      throw new Codegen.Failure(
          who + ": constant pool size " + poolEntries + " exceeds POOL_MAX=" + POOL_MAX);
    }
  }

  /**
   * Refuse when the class methods_count would exceed {@link #METHODS_COUNT_MAX}.
   *
   * @param methodCount number of methods about to be emitted (blocks + fixed)
   */
  public static void requireMethodCount(String ownerPretty, int methodCount) throws Codegen.Failure {
    if (methodCount > METHODS_COUNT_MAX) {
      String who = ownerPretty == null ? "<module>" : ownerPretty;
      throw new Codegen.Failure(
          who + ": method count " + methodCount + " exceeds METHODS_COUNT_MAX=" + METHODS_COUNT_MAX);
    }
  }
}
