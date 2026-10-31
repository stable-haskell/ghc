// SPDX-License-Identifier: Apache-2.0
import java.lang.management.ManagementFactory;
import java.util.UUID;

/**
 * Minimal entropy-seeding probe for the Hello startup attribution lane.
 *
 * <p>Records, with the established JDK APIs only, the elapsed cost of the two
 * calls {@code StartupTimings} itself makes before its phase clock starts: a
 * first {@code UUID.randomUUID} (includes SecureRandom seeding on first use)
 * and the {@code RuntimeMXBean.getUptime} probe, plus a second UUID as the
 * steady-state control. Emits exactly one JSON line on stdout; stderr stays
 * empty. No cryptography is optimized or replaced here.
 */
public final class EntropyProbe {
  private EntropyProbe() {}

  public static void main(String[] args) {
    long t0 = System.nanoTime();
    String first = UUID.randomUUID().toString();
    long t1 = System.nanoTime();
    long m0 = System.nanoTime();
    long uptimeMs = ManagementFactory.getRuntimeMXBean().getUptime();
    long m1 = System.nanoTime();
    long s0 = System.nanoTime();
    String second = UUID.randomUUID().toString();
    long s1 = System.nanoTime();
    System.out.print("{\"uuid_first_ns\":" + (t1 - t0)
        + ",\"mxbean_probe_ns\":" + (m1 - m0)
        + ",\"mxbean_uptime_ms\":" + uptimeMs
        + ",\"uuid_second_ns\":" + (s1 - s0)
        + ",\"uuid_chars\":" + (first.length() + second.length()) + "}\n");
  }
}
