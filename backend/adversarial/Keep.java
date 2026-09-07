// SPDX-License-Identifier: Apache-2.0
package ghcjvm.adversarial;

import java.util.ArrayList;
import java.util.List;

/**
 * AC8 control. A parent-loader static registry. A generated method that
 * adds its loader here keeps that loader alive across GC.
 */
public final class Keep {
  public static final List<Object> HOLD = new ArrayList<>();

  private Keep() {}
}
