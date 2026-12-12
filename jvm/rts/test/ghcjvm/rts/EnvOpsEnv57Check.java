// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * Focused triad for the unix Env family legs (slot env57): the exact
 * {@code EnvOps.setenv(Addr, Addr, long)}, {@code EnvOps.unsetenv(Addr)}
 * and the new {@code EnvOps.nsGetEnviron()} {@code char***} indirection.
 *
 * <p>Regression: {@code _NSGetEnviron} had no correct-level leg — the
 * only {@code nsGetEnviron} in the RTS answered the {@code char**}
 * table itself, one level shallow for the pinned guest, which peeks
 * the slot once before walking the table.
 *
 * <p>Positive: isolated fake names round-trip through the guest
 * overlay and appear in the fresh {@code nsGetEnviron} table walk.
 *
 * <p>Negative: empty or {@code '='}-bearing names answer {@code -1}
 * from both writers, and an out-of-int32 overwrite lane refuses.
 * Fake variables are removed again before exit.
 */
public final class EnvOpsEnv57Check {
  private EnvOpsEnv57Check() {}

  private static int total = 0;
  private static int failed = 0;

  private static void check(String name, boolean cond, String detail) {
    total++;
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failed++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  private static Addr cstr(String s) {
    return Addr.staticBytes(s.getBytes(StandardCharsets.UTF_8));
  }

  private static boolean isNull(Addr a) {
    return a.token == 0L && a.owner == null;
  }

  /** Guest walk: peek the slot once, then entries until NULL. */
  private static List<String> walkNsGetEnviron() {
    Addr table = EnvOps.nsGetEnviron().readAddrOff(0);
    List<String> out = new ArrayList<>();
    for (long i = 0; ; i++) {
      Addr entry = table.readAddrOff(i);
      if (isNull(entry)) {
        return out;
      }
      out.add(CStringOps.decodeCString(entry));
      if (out.size() > EnvOps.MAX_ENV_ENTRIES) {
        throw new IllegalStateException("table walk did not terminate");
      }
    }
  }

  public static void main(String[] args) {
    String fake = "GHCJVM_ENV57_FAKE_A";
    String fake2 = "GHCJVM_ENV57_FAKE_B";
    try {
      // (+) setenv/unsetenv over the overlay with isolated fake names.
      check("setenv-new", EnvOps.setenv(cstr(fake), cstr("v1"), 1L) == 0, "rc != 0");
      check("getenv-after-setenv",
          "v1".equals(CStringOps.decodeCString(EnvOps.getenv(cstr(fake)))), "value mismatch");
      check("setenv-no-overwrite-keeps",
          EnvOps.setenv(cstr(fake), cstr("v2"), 0L) == 0
              && "v1".equals(CStringOps.decodeCString(EnvOps.getenv(cstr(fake)))),
          "zero overwrite replaced an existing variable");
      check("setenv-overwrite-replaces",
          EnvOps.setenv(cstr(fake), cstr("v2"), 1L) == 0
              && "v2".equals(CStringOps.decodeCString(EnvOps.getenv(cstr(fake)))),
          "nonzero overwrite did not replace");
      check("unsetenv-existing", EnvOps.unsetenv(cstr(fake)) == 0, "rc != 0");
      check("getenv-after-unsetenv", isNull(EnvOps.getenv(cstr(fake))), "still visible");

      // (+) regression: nsGetEnviron peeks one level to a live table
      // whose fresh snapshot carries the guest overlay writes.
      check("setenv-for-table", EnvOps.setenv(cstr(fake2), cstr("tv"), 1L) == 0, "rc != 0");
      List<String> entries = walkNsGetEnviron();
      check("nsgetenviron-table-carries-overlay",
          entries.contains(fake2 + "=tv"), "entries=" + entries);
      check("nsgetenviron-table-drops-tombstone",
          entries.stream().noneMatch(e -> e.startsWith(fake + "=")), "entries=" + entries);
      // The table itself is one level shallower: its first word is an
      // entry pointer, never the slot (guards the level distinction).
      Addr table = EnvOps.nsGetEnviron().readAddrOff(0);
      check("nsgetenviron-slot-holds-table",
          table.owner instanceof NativeSegment, "slot did not hold a native table");

      // (-) malformed names and out-of-lane overwrite fail closed.
      check("setenv-empty-name-refused", EnvOps.setenv(cstr(""), cstr("x"), 1L) == -1, "rc != -1");
      check("setenv-equals-name-refused",
          EnvOps.setenv(cstr(fake + "=x"), cstr("x"), 1L) == -1, "rc != -1");
      check("unsetenv-empty-name-refused", EnvOps.unsetenv(cstr("")) == -1, "rc != -1");
      check("unsetenv-equals-name-refused", EnvOps.unsetenv(cstr("=x")) == -1, "rc != -1");
      boolean refused = false;
      try {
        EnvOps.setenv(cstr(fake), cstr("x"), 4294967296L);
      } catch (IllegalStateException expected) {
        refused = true;
      }
      check("setenv-overflow-overwrite-refused", refused, "no refusal for 2^32 overwrite");
    } finally {
      EnvOps.unsetenv(cstr(fake));
      EnvOps.unsetenv(cstr(fake2));
    }
    System.out.println("EnvOpsEnv57Check: " + (total - failed) + "/" + total + " ok");
    if (failed > 0) {
      System.exit(1);
    }
  }
}
