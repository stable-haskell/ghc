// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Set;

/**
 * W305 slot-10 triad check: EnvOps overlay bounds, ErrorBelchOps null-%s and
 * format-injection safety, Json fail-closed edges, HsVarsStore first-winner,
 * StartupTimings untraced scopes. Regression pins are the legs that fail on
 * the pre-fix RTS: unbounded overlay/tombstone growth, NPE on null Json
 * input, negative Json depth bound accepted, render cycle StackOverflow,
 * and PURE-null %s refused instead of the libc "(null)".
 */
public final class EnvBelchW305Check {
  private EnvBelchW305Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void ck(String name, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static Addr s(String v) {
    return Addr.staticBytes(v.getBytes(StandardCharsets.UTF_8));
  }

  private static Addr s(byte[] v) {
    return Addr.staticBytes(v);
  }

  /** NUL-terminated STATIC carrier (ErrorBelchOps requires an observed NUL). */
  private static Addr sn(String v) {
    byte[] b = v.getBytes(StandardCharsets.UTF_8);
    return Addr.staticBytes(Arrays.copyOf(b, b.length + 1));
  }

  private static boolean refusedState(Runnable r) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    } catch (RuntimeException e) {
      return false;
    }
  }

  private static String envVal(String key) {
    Addr got = EnvOps.getenv(s(key));
    if (got == null || (got.profile() == Addr.Profile.PURE && got.token == 0L)) {
      return null;
    }
    return CStringOps.decodeCString(got);
  }

  @SuppressWarnings("unchecked")
  private static int tombstoneCount() throws Exception {
    Field f = EnvOps.class.getDeclaredField("TOMBSTONES");
    f.setAccessible(true);
    return ((Set<String>) f.get(null)).size();
  }

  private static void envLegs() throws Exception {
    ck("pos-env-empty-value-set", EnvOps.setenv(s("W305EMPTY"), s(""), 1) == 0
        && "".equals(envVal("W305EMPTY")));
    ck("pos-env-eq-name-getenv-null", envVal("W305EMPTY=X") == null);
    ck("neg-env-setenv-eq-name", EnvOps.setenv(s("W305=BAD"), s("v"), 1) == -1);
    ck("neg-env-unsetenv-eq-name", EnvOps.unsetenv(s("W305=BAD")) == -1);
    ck("neg-env-unsetenv-empty-name", EnvOps.unsetenv(s("")) == -1);
    ck("pos-env-overwrite0-keeps", EnvOps.setenv(s("W305OW"), s("first"), 1) == 0
        && EnvOps.setenv(s("W305OW"), s("second"), 0) == 0
        && "first".equals(envVal("W305OW")));
    ck("pos-env-unset-then-set-ow0", EnvOps.unsetenv(s("W305OW")) == 0
        && envVal("W305OW") == null
        && EnvOps.setenv(s("W305OW"), s("third"), 0) == 0
        && "third".equals(envVal("W305OW")));
    ck("pos-env-putenv-empty-value", EnvOps.putenv(s("W305PUT=")) == 0
        && "".equals(envVal("W305PUT")));
    ck("neg-env-putenv-no-eq", EnvOps.putenv(s("W305NOEQ")) == -1
        && EnvOps.putenv(s("=v")) == -1);
    ck("pos-env-nul-truncates-name",
        EnvOps.setenv(s("W305NUL"), s("xyz"), 1) == 0
            && "xyz".equals(envVal("W305NUL")));
    // NUL-embedded name reads only to the first NUL (C truncation).
    Addr nulName = s(new byte[] {'W', '3', '0', '5', 'N', 'U', 'L', 0, 'J', 'U', 'N', 'K'});
    Addr gotNul = EnvOps.getenv(nulName);
    ck("pos-env-nul-embedded-lookup", gotNul != null
        && "xyz".equals(CStringOps.decodeCString(gotNul)));
    // Tombstones only shadow host names: unsetting names the host never had
    // must not grow the tombstone set without bound.
    int before = tombstoneCount();
    for (int i = 0; i < 64; i++) {
      EnvOps.unsetenv(s("W305GHOST" + i));
    }
    ck("neg-env-tombstones-bounded", tombstoneCount() == before);
    ck("neg-env-null-addrs-refused", refusedState(() -> EnvOps.getenv(null))
        && refusedState(() -> EnvOps.setenv(null, s("v"), 1))
        && refusedState(() -> EnvOps.setenv(s("K"), null, 1))
        && refusedState(() -> EnvOps.unsetenv(null))
        && refusedState(() -> EnvOps.putenv(null)));
  }

  private static void envCapLeg() {
    // Last env leg: fills the overlay. Brand-new names past the cap fail
    // closed (-1) instead of growing process state without bound.
    int added;
    for (added = 0; EnvOps.setenv(s("W305CAP" + added), s("v"), 1) == 0; added++) {
      if (added > EnvOps.MAX_ENV_ENTRIES + 64) {
        break;
      }
    }
    // Earlier legs hold a few overlay entries, so the fill stops a few
    // short of the cap; it must still reach the cap region and then refuse.
    ck("pos-env-fill-to-cap", added >= EnvOps.MAX_ENV_ENTRIES - 16);
    ck("neg-env-brand-new-over-cap-refused",
        EnvOps.setenv(s("W305CAP_OVER"), s("v"), 1) == -1
            && EnvOps.putenv(s("W305CAP_OVER2=v")) == -1);
    ck("pos-env-replace-at-cap-ok", EnvOps.setenv(s("W305CAP0"), s("w"), 1) == 0
        && "w".equals(envVal("W305CAP0")));
  }

  private static byte[] expand(String fmt, Object msg) {
    return ErrorBelchOps.expandFormat(fmt.getBytes(StandardCharsets.UTF_8), msg);
  }

  private static boolean expands(String fmt, Object msg, String expect) {
    try {
      return Arrays.equals(expand(fmt, msg), expect.getBytes(StandardCharsets.UTF_8));
    } catch (RuntimeException e) {
      return false;
    }
  }

  private static void belchLegs() {
    ck("pos-belch-null-s-libc",
        expands("%s", Addr.nullAddr(), "(null)")
            && expands("%8s", Addr.nullAddr(), "  (null)")
            && expands("x%sz", Addr.nullAddr(), "x(null)z"));
    ck("pos-belch-msg-percent-literal",
        expands("%s", sn("%d%n%x%%"), "%d%n%x%%"));
    ck("pos-belch-plain-s", expands("%s\n", sn("hi"), "hi\n"));
    ck("neg-belch-pure-nonzero-s-refused",
        refusedState(() -> expand("%s", Addr.pure(3))));
    ck("neg-belch-java-null-s-refused", refusedState(() -> expand("%s", null)));
    ck("neg-belch-multi-conv-refused", refusedState(() -> expand("%s%s", s("m"))));
    ck("neg-belch-dangling-percent-refused", refusedState(() -> expand("%", s("m"))));
    ck("neg-belch-null-fmt-refused",
        refusedState(() -> ErrorBelchOps.expandFormat(null, s("m"))));
  }

  private static boolean jsonRefused(ThrowingParse p) {
    try {
      p.run();
      return false;
    } catch (Json.Refused e) {
      return true;
    } catch (Exception | Error e) {
      return false;
    }
  }

  private interface ThrowingParse {
    void run() throws Exception;
  }

  private static void jsonLegs() throws Exception {
    ck("neg-json-null-input-refused", jsonRefused(() -> Json.parse(null)));
    ck("neg-json-null-prefix-refused", jsonRefused(() -> Json.parsePrefix(null, 0)));
    ck("neg-json-negative-depth-refused",
        jsonRefused(() -> Json.parse("1".getBytes(StandardCharsets.UTF_8), -1))
            && jsonRefused(() -> Json.parse("[1]".getBytes(StandardCharsets.UTF_8), -1)));
    ck("pos-json-depth-bound",
        !jsonRefused(() -> Json.parse("[[1]]".getBytes(StandardCharsets.UTF_8), 2))
            && jsonRefused(() -> Json.parse("[[1]]".getBytes(StandardCharsets.UTF_8), 1)));
    ck("pos-json-roundtrip",
        "{\"a\":[1,true]}".equals(Json.render(
            Json.parse("{\"a\":[1,true]}".getBytes(StandardCharsets.UTF_8)))));
    List<Object> cyclic = new ArrayList<>();
    cyclic.add(cyclic);
    boolean cycleRefused = false;
    try {
      Json.render(cyclic);
    } catch (IllegalArgumentException e) {
      cycleRefused = e.getMessage() != null && e.getMessage().contains("too deep");
    } catch (StackOverflowError | RuntimeException e) {
      cycleRefused = false;
    }
    ck("neg-json-render-cycle-refused", cycleRefused);
    ck("neg-json-trailing-refused",
        jsonRefused(() -> Json.parse("1 ".getBytes(StandardCharsets.UTF_8))));
  }

  private static void hsVarsLegs() {
    RuntimeGlobalStore slot = RuntimeGlobalStore.libHSghcGlobalHasPprDebug();
    Object empty = HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug(null);
    ck("pos-hsvars-get-empty-nulladdr",
        empty instanceof Addr a && a.profile() == Addr.Profile.PURE && a.token == 0L);
    StableTable.StablePtr mine = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr other = StableTable.RUNTIME.mkPtr(new Object());
    Object winner = HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug(mine);
    Object again = HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug(other);
    ck("pos-hsvars-first-winner", winner == mine && again == mine);
    boolean refusedPure = refusedState(
        () -> HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug(Addr.pure(9)));
    boolean refusedStr = refusedState(
        () -> HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug("x"));
    ck("neg-hsvars-nonstable-refused", refusedPure && refusedStr);
    slot.closeQuiescent();
    StableTable.RUNTIME.free(other.id);
    ck("pos-hsvars-close-clears",
        HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug(null) instanceof Addr a
            && a.token == 0L);
  }

  private static void startupLegs() {
    StartupTimings.Scope scope = StartupTimings.begin("rts_init");
    boolean ok = scope != null;
    try {
      scope.close();
      scope.close();
    } catch (RuntimeException e) {
      ok = false;
    }
    ck("pos-startup-scope-noop-double-close", ok
        && StartupTimings.begin("no_such_phase") != null
        && StartupTimings.begin(null) != null);
  }

  public static void main(String[] args) throws Exception {
    envLegs();
    belchLegs();
    jsonLegs();
    hsVarsLegs();
    startupLegs();
    envCapLeg();
    if (!FAILURES.isEmpty()) {
      System.out.println("EnvBelchW305Check FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("EnvBelchW305Check PASS");
  }
}
