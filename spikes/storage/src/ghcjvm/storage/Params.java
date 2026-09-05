// SPDX-License-Identifier: Apache-2.0
package ghcjvm.storage;

/**
 * Frozen experiment parameters. These are NOT chosen here and NOT calibrated
 * here. The Makefile extracts them from {@code oracle/0001/contract.json}
 * (thresholds.storage_iterations, thresholds.storage_wall_seconds_max,
 * seeds.storage_microbench) and passes them in together with the sha256 of the
 * contract file, so every number in results/ is attributable to a contract
 * revision.
 *
 * @param iterations  frozen inner-loop iteration count per timed rep
 * @param seed        frozen RNG seed for payloads and permutations
 * @param wallSeconds frozen wall-clock ceiling for the whole harness
 * @param contractPath   path the values came from
 * @param contractSha256 sha256 of that file at extraction time
 * @param fault          empty on the shipped path; a non-empty value is an
 *                       injected harness fault (R7), not a frozen parameter
 */
public record Params(
    int iterations,
    long seed,
    int wallSeconds,
    String contractPath,
    String contractSha256,
    String fault) {

  public boolean harnessFault() {
    return fault != null && !fault.isBlank();
  }

  public static Params fromArgs(String[] args, int from) {
    int iterations = -1;
    long seed = -1;
    int wall = -1;
    String path = "?";
    String sha = "?";
    String fault = "";
    for (int i = from; i < args.length; i++) {
      String a = args[i];
      int eq = a.indexOf('=');
      if (!a.startsWith("--") || eq < 0) {
        throw new IllegalArgumentException("expected --key=value, got: " + a);
      }
      String k = a.substring(2, eq);
      String v = a.substring(eq + 1);
      switch (k) {
        case "iterations" -> iterations = Integer.parseInt(v);
        case "seed" -> seed = Long.parseLong(v);
        case "wall-seconds" -> wall = Integer.parseInt(v);
        case "contract-path" -> path = v;
        case "contract-sha256" -> sha = v;
        case "fault" -> fault = v;
        default -> throw new IllegalArgumentException("unknown parameter: " + k);
      }
    }
    if (iterations <= 0 || seed < 0 || wall <= 0) {
      throw new IllegalArgumentException(
          "--iterations, --seed and --wall-seconds are mandatory; nothing is defaulted here");
    }
    return new Params(iterations, seed, wall, path, sha, fault);
  }

  @Override
  public String toString() {
    return "iterations=" + iterations
        + " seed=" + seed
        + " wall_seconds_max=" + wallSeconds
        + " contract=" + contractPath
        + " contract_sha256=" + contractSha256
        + (harnessFault() ? " fault=" + fault : "");
  }
}
