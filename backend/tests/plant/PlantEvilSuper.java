// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

/**
 * D-033 plant: a superclass whose {@code <clinit>} is observable. A
 * generated class must never trigger it: the loader refuses any
 * superclass other than {@code java/lang/Object} before defineClass.
 */
public class PlantEvilSuper {
  static {
    System.out.println("evil-super-clinit");
  }
}
