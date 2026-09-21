// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * RC-2 resume descriptor (W0.7 option A).
 *
 * <p>Install into {@link Fiber#next} before returning {@link Abi#BLOCK}. Resume
 * re-enters without re-pushing the caller's frames. Compiler sibling labels
 * (option B) are Goal 0024 / codegen, not this SPI.
 */
public interface ResumePoint {
  /** The {@link Info} to install as {@code f.next} before {@link Abi#BLOCK}. */
  Info info();
}
