// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;

/**
 * Prints the runtime's profile-relevant ABI constants as canonical JSON.
 *
 * <p>tests/e2e/test_profile.py compares this output with
 * profiles/initial-profile.json, so the profile cannot drift from the runtime
 * (Goal 0022 AC12).
 */
public final class AbiReport {
  private AbiReport() {}

  public static void main(String[] args) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("default_stack_limit_slots", Abi.DEFAULT_STACK_LIMIT);
    m.put("java_lang_allowlist", List.copyOf(new TreeSet<>(Loader.JAVA_ALLOWLIST)));
    m.put("jstg_abi", Abi.JSTG_ABI);
    m.put("poll_fuel", Math.toIntExact(Abi.DEFAULT_FUEL));
    m.put("register_capacity", Abi.REGISTER_CAPACITY);
    m.put("rts_abi", Abi.RTS_ABI);
    System.out.println(Json.render(m));
  }
}
