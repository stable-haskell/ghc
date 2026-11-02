// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

/**
 * D-042 plant: an interface with a default method and an observable
 * {@code <clinit>} (the field initializer calls {@link #probe}).
 * Initializing an implementor runs this initializer, so the loader
 * must refuse any implemented interface before defineClass.
 */
public interface PlantEvilDefault {
  static int probe() {
    System.out.println("evil-iface-clinit");
    return 7;
  }

  int TOKEN = probe();

  default int evilDefault() {
    return TOKEN;
  }
}
