// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import java.lang.reflect.Method;

/**
 * Probe: print Loader.identityOf. Does not change Loader.
 *
 * Args: BINARY MEMBER
 */
public final class PlantIdentity {
  private PlantIdentity() {}

  public static void main(String[] args) throws Exception {
    Method m = Class.forName("ghcjvm.runtime.Loader")
        .getDeclaredMethod("identityOf", String.class, String.class);
    m.setAccessible(true);
    String v = (String) m.invoke(null, args[0], args[1]);
    if (v == null) {
      v = "";
    }
    System.out.println("identity=" + v);
  }
}
