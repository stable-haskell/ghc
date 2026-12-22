// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Virgin length lane in {@link ByteArray#length()} (see Note [Virgin length
 * lane] there): when the owner has never installed a {@code Pin} ({@code
 * lengthOwner.pin == null}), {@code length()} returns {@code capacity}
 * directly -- no {@code synchronized (ensurePin())}, no epoch, no {@code
 * atomicSeq}, no content load -- even after an unrelated pin/shrink has
 * retired the global {@code SP_NO_PIN_OR_SHRINK} speculation. Sound because
 * every constructor sets {@code length == capacity} and every
 * post-publication length write ({@code shrink}/{@code resize} in place)
 * CAS-installs a permanent {@code Pin} via {@code ensurePin()} before it
 * can write; fresh replacement growth is a new object already at {@code
 * length == capacity}. There is deliberately no readInt64 lane: the real
 * profile found zero eligible reads, and the unfenced plain read was
 * blocked on JMM grounds.
 *
 * <p>Gate 1 (positive): virgin owner/alias lengths are exact (including
 * {@code wrapWords} slack, where the padded {@code words[]} span exceeds
 * the byte capacity) and install no {@code Pin}. Gate 2 (regression): the
 * same after an unrelated shrink kills the global speculation; on the
 * pre-lane code the first {@code length()} took the locked tail, installed
 * a {@code Pin}, and failed the {@code isPinnedPlain()} assertions. Gate 3
 * (concurrency): racing {@code length()} on owner and frozen alias against
 * the first shrink observes only the pre- or post-shrink length; the owner
 * is virgin (no store after the global death, hence no Pin) when the
 * readers start, every reader observes pre-shrink before the shrink and
 * post-shrink after it. Gate 4
 * (negative): pinned-at-birth, explicitly pinned, post-shrink, and
 * in-place-resized arrays never take the lane and stay exact; negative /
 * over-length shrink and negative resize refuse. Source-based pin
 * observations in other checks (reflective {@code pin} field reads in
 * Wave16/Wave20) only read the field, never set it, so they stay
 * compatible: this lane installs nothing.
 */
public final class ByteArrayVirginLengthCheck {
  private ByteArrayVirginLengthCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  // Prepared virgin while the global speculation lives (epoch store lanes
  // install no Pin); only length() may touch them after the kill in gate 2.
  private static ByteArray virginOwner;
  private static ByteArray virginFrozen;

  public static void main(String[] args) {
    try {
      gate1VirginPositive();
      ByteArray sacrificial = new ByteArray(16);
      sacrificial.shrink(8);
      check(!RtsSwitchPoints.isNoPinOrShrink(), "global dead after unrelated shrink");
      gate2VirginLengthAfterGlobalDeath();
      gate3FirstShrinkRace();
      gate4RefusalsAndNonVirgin();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "ByteArrayVirginLengthCheck: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void gate1VirginPositive() {
    ByteArray a = new ByteArray(16);
    a.writeInt64(0, 0x1122334455667788L);
    check(a.length() == 16, "virgin length exact");
    check(!a.isPinnedPlain(), "virgin length installs no Pin");
    check(a.freeze().length() == 16, "virgin frozen-alias length exact");
    check(!a.isPinnedPlain(), "virgin alias length installs no Pin");
    // wrapWords slack: backing span is 24 bytes, logical length is byteLen.
    ByteArray wrapped = ByteArray.wrapWords(new long[] {1L, 2L, 3L}, 16);
    check(wrapped.length() == 16, "wrapWords slack length is byteLen, not padded span");
    check(!wrapped.isPinnedPlain(), "wrapWords length installs no Pin");
    check(new ByteArray(0).length() == 0, "empty virgin length zero");

    virginOwner = new ByteArray(24);
    virginOwner.writeInt64(0, 0x0A0B0C0D0E0F1011L);
    virginFrozen = virginOwner.freeze();
  }

  private static void gate2VirginLengthAfterGlobalDeath() {
    // Regression: before the lane, the first call here installed a Pin via
    // synchronized(ensurePin()).
    for (int rep = 0; rep < 4; rep++) {
      check(virginOwner.length() == 24, "post-kill virgin length exact rep=" + rep);
      check(!virginOwner.isPinnedPlain(), "post-kill virgin length no Pin rep=" + rep);
      check(virginFrozen.length() == 24, "post-kill virgin alias length exact rep=" + rep);
    }
    check(!virginOwner.isPinnedPlain(), "post-kill virgin alias length installs no Pin");
  }

  private static void gate3FirstShrinkRace() throws Exception {
    // No writeInt64 here: the global speculation is already dead, so a
    // store would take the synchronized tail and install a Pin before
    // the race starts, and this would no longer be a first-shrink race.
    ByteArray owner = new ByteArray(32);
    ByteArray alias = owner.freeze();
    check(!owner.isPinnedPlain(), "race owner has no Pin/monitor before readers");
    check(!alias.isPinnedPlain(), "race alias has no Pin/monitor before readers");
    AtomicBoolean stop = new AtomicBoolean(false);
    AtomicBoolean bad = new AtomicBoolean(false);
    CountDownLatch started = new CountDownLatch(4);
    CountDownLatch firstObserved = new CountDownLatch(4);
    CountDownLatch postShrinkObserved = new CountDownLatch(4);
    Thread[] threads = new Thread[4];
    for (int t = 0; t < threads.length; t++) {
      final ByteArray view = (t & 1) == 0 ? owner : alias;
      threads[t] =
          new Thread(
              () -> {
                started.countDown();
                boolean first = true;
                boolean sawPostShrink = false;
                while (!stop.get()) {
                  int len = view.length();
                  if (len != 32 && len != 8) {
                    bad.set(true);
                  }
                  if (first) {
                    first = false;
                    firstObserved.countDown();
                  }
                  if (len == 8 && !sawPostShrink) {
                    sawPostShrink = true;
                    postShrinkObserved.countDown();
                  }
                }
              });
      threads[t].setDaemon(true);
      threads[t].start();
    }
    check(started.await(10, TimeUnit.SECONDS), "race readers started");
    check(
        firstObserved.await(10, TimeUnit.SECONDS),
        "each race reader observed a pre-shrink length before shrink");
    owner.shrink(8);
    check(
        postShrinkObserved.await(10, TimeUnit.SECONDS),
        "each race reader observed a post-shrink length on owner and alias");
    stop.set(true);
    for (Thread th : threads) {
      th.join(10_000);
      check(!th.isAlive(), "race reader joined");
    }
    check(!bad.get(), "race lengths only pre- (32) or post-shrink (8)");
    check(owner.length() == 8, "race owner post-shrink length exact");
    check(alias.length() == 8, "race alias post-shrink length exact");
    check(owner.isPinnedPlain(), "first shrink installs Pin (mutable sync unchanged)");
  }

  private static void gate4RefusalsAndNonVirgin() {
    // Pinned-at-birth: pin non-null from construction, lane never applies.
    ByteArray pinnedAtBirth = new ByteArray(16, true);
    pinnedAtBirth.writeInt64(0, 7L);
    pinnedAtBirth.shrink(8);
    check(pinnedAtBirth.length() == 8, "pinned-at-birth post-shrink length exact");

    // Explicitly pinned: lane off, values exact through locked paths.
    ByteArray pinned = new ByteArray(16);
    pinned.writeInt64(0, 0x0102030405060708L);
    pinned.pin();
    check(pinned.length() == 16, "explicitly pinned length exact");
    pinned.shrink(4);
    check(pinned.length() == 4, "explicitly pinned post-shrink length exact");

    // Own shrink after virgin length reads: lane off, alias follows owner.
    virginOwner.shrink(8);
    check(virginOwner.length() == 8, "post-shrink length is shrunk size, not capacity");
    check(virginFrozen.length() == 8, "post-shrink alias length follows owner");
    check(
        virginOwner.readInt64(0) == 0x0A0B0C0D0E0F1011L,
        "readInt64 exact via baseline path after virgin lane removal");

    // In-place resize within capacity installs a Pin and moves the length.
    ByteArray resized = new ByteArray(16);
    resized.resize(8);
    check(resized.length() == 8, "in-place resize shrink length exact");
    resized.resize(16);
    check(resized.length() == 16, "in-place resize regrow length exact");

    // Fresh replacement growth: new object, length == its capacity; the
    // source object is unchanged.
    ByteArray source = new ByteArray(16);
    ByteArray grown = source.resize(40);
    check(grown != source, "fresh growth returns new object");
    check(source.length() == 16, "fresh growth source length unchanged");
    check(grown.length() == 40, "fresh growth length equals new capacity");
    check(!grown.isPinnedPlain(), "fresh growth installs no Pin");

    // Refusals: negative and over-length sizes fail closed.
    check(refused(() -> new ByteArray(8).shrink(-1)), "shrink(-1) refuses");
    check(refused(() -> new ByteArray(8).shrink(9)), "shrink beyond length refuses");
    check(refused(() -> new ByteArray(8).resize(-1)), "resize(-1) refuses");
    boolean readRefused = false;
    try {
      virginOwner.readInt64(8);
    } catch (IndexOutOfBoundsException e) {
      readRefused = true;
    }
    check(readRefused, "post-shrink out-of-bounds readInt64 refuses");
  }

  private static boolean refused(Runnable r) {
    try {
      r.run();
      return false;
    } catch (IndexOutOfBoundsException e) {
      return true;
    }
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }
}
