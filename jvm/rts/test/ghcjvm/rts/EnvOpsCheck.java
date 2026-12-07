// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * {@code EnvOps.getenv} live probes (Goal 0024 W182): the read-only
 * {@code getenv} foreign leg behind {@code
 * GHC.Internal.System.Environment.getEnv14}.
 *
 * <p>Frozen seam (asserted exactly): an unset variable answers the PURE
 * zero token ({@code nullAddr#}, the C {@code NULL}); a set variable
 * answers a fresh STATIC (GC-managed, read-only) NUL-terminated C
 * string whose strict-UTF-8 decode equals {@link System#getenv}; an
 * empty name, or a name that can never match (such as one containing
 * {@code '='}), answers {@code nullAddr#}; a NUL-embedded name reads
 * only up to the first NUL (C truncation, so no suffix ever reaches
 * the host lookup); a null {@code Addr} refuses loudly instead of
 * reaching the host lookup with no name at all. There is no write
 * path: no entry here mutates process state.
 *
 * <p>Hermetic by construction: the live round-trip probes read whatever
 * the host environment holds (never assuming {@code PATH} is set) and
 * compare the leg against the same-host {@link System#getenv} oracle,
 * so they pass identically with a full, empty, or minimal environment.
 *
 * <p>Self-contained gate entry with {@link #run} (for {@code
 * SelfCheck}) and {@link #main} (standalone). Nonzero on any failure.
 */
public final class EnvOpsCheck {
  private EnvOpsCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok getenv-leg: " + name);
    } else {
      System.out.println("FAIL getenv-leg: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Addr nameAddr(String name) {
    return Addr.staticBytes(name.getBytes(StandardCharsets.UTF_8));
  }

  static void unsetAnswersNullAddr() {
    String missing = "GHCJVM_W182_DEFINITELY_UNSET_VAR";
    if (System.getenv(missing) != null) {
      check("unset answers nullAddr", false, "host defines " + missing);
      return;
    }
    Addr got = EnvOps.getenv(nameAddr(missing));
    check(
        "unset answers nullAddr",
        got != null && got.profile() == Addr.Profile.PURE && got.token == 0L,
        "profile=" + (got == null ? "null" : got.profile() + "/" + got.token));
  }

  static void emptyNameAnswersNullAddr() {
    Addr got = EnvOps.getenv(nameAddr(""));
    check(
        "empty name answers nullAddr",
        got != null && got.profile() == Addr.Profile.PURE && got.token == 0L,
        "profile=" + (got == null ? "null" : got.profile() + "/" + got.token));
  }

  static void unmatchableNameAnswersNullAddr() {
    Addr got = EnvOps.getenv(nameAddr("GHCJVM_W182_NO_EQUALS=YES"));
    check(
        "unmatchable name answers nullAddr",
        got != null && got.profile() == Addr.Profile.PURE && got.token == 0L,
        "profile=" + (got == null ? "null" : got.profile() + "/" + got.token));
  }

  static void liveValueRoundTrips() {
    // Whatever the host holds for PATH (set or unset), the leg agrees
    // with the same-host System.getenv oracle byte-identically.
    String expected = System.getenv("PATH");
    Addr got = EnvOps.getenv(nameAddr("PATH"));
    if (expected == null) {
      check(
          "absent PATH answers nullAddr",
          got != null && got.profile() == Addr.Profile.PURE && got.token == 0L,
          "profile=" + (got == null ? "null" : got.profile() + "/" + got.token));
      return;
    }
    boolean shape =
        got != null && got.profile() == Addr.Profile.STATIC;
    String decoded = shape ? CStringOps.decodeCString(got) : null;
    check(
        "present PATH round-trips",
        shape && expected.equals(decoded),
        "shape=" + shape + " decoded=" + decoded);
  }

  static void emptyValueIsNotNull() {
    // A set-but-empty variable is a valid empty C string, not NULL.
    // The host rarely carries one, so probe only when it does.
    String probe = null;
    for (String key : System.getenv().keySet()) {
      if (System.getenv(key) != null && System.getenv(key).isEmpty()) {
        probe = key;
        break;
      }
    }
    if (probe == null) {
      System.out.println("ok getenv-leg: empty value probe skipped (no empty host var)");
      return;
    }
    Addr got = EnvOps.getenv(nameAddr(probe));
    boolean shape = got != null && got.profile() == Addr.Profile.STATIC;
    check(
        "empty value is an empty C string",
        shape && "".equals(CStringOps.decodeCString(got)),
        "profile=" + (got == null ? "null" : got.profile()));
  }

  static void nulNameTruncatesAtFirstNul() {
    // C truncation: bytes from the first NUL on never reach the host
    // lookup, so "PA\\0..." reads exactly "PA". Hermetic: whatever the
    // host holds for "PA" (set or unset), both forms must agree.
    byte[] raw = new byte[] {'P', 'A', 0, 'T', 'H', '_', 'X', 'Y', 'Z'};
    Addr truncated = EnvOps.getenv(Addr.staticBytes(raw));
    Addr plain = EnvOps.getenv(nameAddr("PA"));
    String expected = System.getenv("PA");
    boolean ok;
    if (expected == null) {
      ok = truncated != null
          && plain != null
          && truncated.profile() == Addr.Profile.PURE
          && plain.profile() == Addr.Profile.PURE;
    } else {
      ok = truncated != null
          && plain != null
          && truncated.profile() == Addr.Profile.STATIC
          && plain.profile() == Addr.Profile.STATIC
          && expected.equals(CStringOps.decodeCString(truncated))
          && expected.equals(CStringOps.decodeCString(plain));
    }
    check(
        "NUL-embedded name truncates at first NUL",
        ok,
        "truncated=" + (truncated == null ? "null" : truncated.profile())
            + " plain=" + (plain == null ? "null" : plain.profile()));
  }

  static void nullAddrRefuses() {
    boolean refused = false;
    try {
      EnvOps.getenv(null);
    } catch (IllegalStateException e) {
      refused = e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    check("null Addr refuses", refused, "no REFUSED refusal");
  }

  /** Runs the getenv-leg probes. Returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      unsetAnswersNullAddr();
    } catch (Exception e) {
      check("unset probe runs", false, String.valueOf(e));
    }
    try {
      emptyNameAnswersNullAddr();
    } catch (Exception e) {
      check("empty-name probe runs", false, String.valueOf(e));
    }
    try {
      unmatchableNameAnswersNullAddr();
    } catch (Exception e) {
      check("unmatchable-name probe runs", false, String.valueOf(e));
    }
    try {
      liveValueRoundTrips();
    } catch (Exception e) {
      check("live round-trip runs", false, String.valueOf(e));
    }
    try {
      emptyValueIsNotNull();
    } catch (Exception e) {
      check("empty-value probe runs", false, String.valueOf(e));
    }
    try {
      nulNameTruncatesAtFirstNul();
    } catch (Exception e) {
      check("nul-name probe runs", false, String.valueOf(e));
    }
    try {
      nullAddrRefuses();
    } catch (Exception e) {
      check("null-addr probe runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("EnvOpsCheck: all checks passed");
    } else {
      System.out.println("EnvOpsCheck: " + FAILURES.size() + " failures: " + FAILURES);
    }
    return FAILURES.size();
  }

  /** Standalone entry: exits nonzero on any failure. */
  public static void main(String[] args) {
    if (run() != 0) {
      System.exit(1);
    }
  }
}
