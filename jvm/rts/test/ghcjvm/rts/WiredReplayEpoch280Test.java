// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
/** annot280 epoch triad: WiredImage.REPLAY_EPOCH 2 (INV-COMP-008).
 * Regression: an epoch-1 image (which may lack the scoped renderer
 * extra) parses for the legacy path but verifyFastRows refuses it
 * before any fast replay. Positive (+): a fresh render stamps epoch 2
 * and round-trips rows/extras with formation otherwise unchanged.
 * Negative (-): malformed extras (negative label, empty name,
 * duplicate (module,name) kind/label twin, bogus kind) refuse at parse;
 * a future epoch refuses at the same gate. */
public final class WiredReplayEpoch280Test {
  private WiredReplayEpoch280Test() {}
  private static int passed, failed;
  private interface Case { void run() throws Throwable; }
  private static final String RNAME = "displayExceptionWithInfo";
  private static List<WiredImage.Row> rows() {
    return List.of(new WiredImage.Row("Main", "hs/main/Main", new byte[32], new byte[32],
        new int[0], new int[0], List.of(), List.of(), List.of()));
  }
  private static WiredImage.FastPlan plan(List<WiredImage.FastExtra> extras) {
    return new WiredImage.FastPlan("Main", "root-key", false, 1, List.of(),
        List.of("lifted"), 0, 0, "entry-key", -1, -1, new int[][] {{0}},
        List.of(new WiredImage.FastModule("hs/main/Main", List.of(), List.of(),
            List.of(), List.of(), List.of(), List.of(), List.of())),
        List.of(), List.of(), List.of(), extras, List.of());
  }
  private static byte[] render(List<WiredImage.FastExtra> extras) throws Throwable {
    return WiredImage.render(rows(), Map.of("Main", "hs/main/Main.link.json"),
        plan(extras), false);
  }
  private static void patchEpoch(byte[] bytes, int epoch) {
    bytes[10] = (byte) (epoch >>> 24);
    bytes[11] = (byte) (epoch >>> 16);
    bytes[12] = (byte) (epoch >>> 8);
    bytes[13] = (byte) epoch;
  }
  private static WiredImage.FastExtra renderer() {
    return new WiredImage.FastExtra(0, "renderer-key", 7, "function", RNAME);
  }
  private static String staleMessage(byte[] bytes) throws Throwable {
    WiredImage.Image img = WiredImage.parse(bytes);
    Map<String, byte[]> files = Map.of(WiredImage.ENTRY, bytes);
    Linker lk = new Linker(files);
    Method m = Linker.class.getDeclaredMethod("verifyFastRows",
        WiredImage.FastPlan.class);
    m.setAccessible(true);
    try {
      m.invoke(lk, img.fastPlan());
      return null;
    } catch (InvocationTargetException e) {
      return String.valueOf(e.getCause());
    }
  }
  private static boolean parseRefuses(List<WiredImage.FastExtra> extras)
      throws Throwable {
    try {
      WiredImage.parse(render(extras));
      return false;
    } catch (Linker.Refused r) {
      return r.getMessage().contains("bad fast extra");
    }
  }
  private static void regressionStaleEpoch1RefusedBeforeReplay() throws Throwable {
    req(WiredImage.REPLAY_EPOCH == 2, "REPLAY_EPOCH must be 2: "
        + WiredImage.REPLAY_EPOCH);
    byte[] stale = render(List.of(renderer()));
    patchEpoch(stale, 1);
    req(WiredImage.parse(stale).replayEpoch() == 1,
        "stale epoch not recorded for the legacy parse");
    String msg = staleMessage(stale);
    req(msg != null && msg.contains("stale replay epoch 1")
        && msg.contains("requires 2"),
        "epoch-1 image not refused before fast replay: " + msg);
  }
  private static void positiveFreshEpoch2RoundTrip() throws Throwable {
    byte[] bytes = render(List.of(renderer()));
    req(bytes[10] == 0 && bytes[11] == 0 && bytes[12] == 0 && bytes[13] == 2,
        "fresh image must stamp replay epoch 2 after the version");
    WiredImage.Image img = WiredImage.parse(bytes);
    req(img.replayEpoch() == WiredImage.REPLAY_EPOCH && img.hasFastPlan(),
        "fresh epoch/plan mismatch");
    req(img.modules().equals(List.of("Main")) && img.row("Main") != null
        && img.row("Main").className.equals("hs/main/Main")
        && img.linkJsonPath("Main").equals("hs/main/Main.link.json"),
        "row formation changed");
    req(img.fastPlan().extras.size() == 1, "extras formation changed");
    WiredImage.FastExtra e = img.fastPlan().extras.get(0);
    req(e.module == 0 && e.key.equals("renderer-key") && e.label == 7
        && e.kind.equals("function") && e.name.equals(RNAME),
        "extra fields changed: " + e.module + "/" + e.key + "/" + e.label
            + "/" + e.kind + "/" + e.name);
  }
  private static void negativeMalformedExtrasAndFutureEpoch() throws Throwable {
    req(parseRefuses(List.of(new WiredImage.FastExtra(0, "k", -1,
        "function", RNAME))), "negative-label extra passed parse");
    req(parseRefuses(List.of(new WiredImage.FastExtra(0, "k", 7,
        "function", ""))), "empty-name extra passed parse");
    req(parseRefuses(List.of(renderer(), new WiredImage.FastExtra(0, "k2", 9,
        "caf", RNAME))), "duplicate (module,name) twin passed parse");
    req(parseRefuses(List.of(new WiredImage.FastExtra(0, "k", 7,
        "bogus", RNAME))), "bogus-kind extra passed parse");
    byte[] future = render(List.of(renderer()));
    patchEpoch(future, 99);
    String msg = staleMessage(future);
    req(msg != null && msg.contains("stale replay epoch 99"),
        "future epoch not refused at the gate: " + msg);
  }
  private static void req(boolean c, String d) {
    if (!c) throw new AssertionError(d);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  public static void main(String[] args) {
    run("regression.stale-epoch1-refused-before-fast-replay",
        WiredReplayEpoch280Test::regressionStaleEpoch1RefusedBeforeReplay);
    run("positive.fresh-epoch2-roundtrip-preserves-formation",
        WiredReplayEpoch280Test::positiveFreshEpoch2RoundTrip);
    run("negative.malformed-extras-and-future-epoch-refused",
        WiredReplayEpoch280Test::negativeMalformedExtrasAndFutureEpoch);
    System.out.println("wiredreplayepoch280 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
}
