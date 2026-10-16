// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Managed signal-handler store checks (Goal 0028 signal facility): {@link
 * SignalHandlerStore} record/prior semantics, DFL fill, per-signal
 * independence, boundary signi, and loud refusal of out-of-range signi and
 * non-SPI values.
 *
 * <p>Pure Java: no native access, no signals, no dispositions. Runs in its
 * own JVM (the store is program-wide and intentionally has no reset):
 * {@code java -cp <classes> ghcjvm.rts.SignalStoreCheck}. Exits nonzero on
 * any failure.
 */
public final class SignalStoreCheck {
  private SignalStoreCheck() {}

  private static int checks;

  public static void main(String[] args) {
    int nsig = SignalHandlerStore.nsig();
    check("nsig positive", nsig == 32 || nsig == 65);
    int hi = nsig - 1;

    // Fresh-table DFL fill (native more_handlers fill).
    check("fresh SIGINT slot is DFL", SignalHandlerStore.priorSpi(2) == SignalHandlerStore.STG_SIG_DFL);
    check("fresh slot 1 is DFL", SignalHandlerStore.priorSpi(1) == SignalHandlerStore.STG_SIG_DFL);
    check("fresh top slot is DFL",
        SignalHandlerStore.priorSpi(hi) == SignalHandlerStore.STG_SIG_DFL);

    // Record returns the prior; last write wins; signals are independent.
    check("record IGN on SIGINT returns DFL",
        SignalHandlerStore.record(2, SignalHandlerStore.STG_SIG_IGN)
            == SignalHandlerStore.STG_SIG_DFL);
    check("SIGINT now IGN",
        SignalHandlerStore.priorSpi(2) == SignalHandlerStore.STG_SIG_IGN);
    check("record DFL on SIGINT returns IGN",
        SignalHandlerStore.record(2, SignalHandlerStore.STG_SIG_DFL)
            == SignalHandlerStore.STG_SIG_IGN);
    check("SIGINT back to DFL",
        SignalHandlerStore.priorSpi(2) == SignalHandlerStore.STG_SIG_DFL);
    check("record HAN on slot 1 returns DFL",
        SignalHandlerStore.record(1, SignalHandlerStore.STG_SIG_HAN)
            == SignalHandlerStore.STG_SIG_DFL);
    check("record RST on top slot returns DFL",
        SignalHandlerStore.record(hi, SignalHandlerStore.STG_SIG_RST)
            == SignalHandlerStore.STG_SIG_DFL);
    check("slot 1 holds HAN",
        SignalHandlerStore.priorSpi(1) == SignalHandlerStore.STG_SIG_HAN);
    check("top slot holds RST",
        SignalHandlerStore.priorSpi(hi) == SignalHandlerStore.STG_SIG_RST);
    check("SIGINT undisturbed by other slots",
        SignalHandlerStore.priorSpi(2) == SignalHandlerStore.STG_SIG_DFL);
    check("record ERR value stores (table is SPI-neutral)",
        SignalHandlerStore.record(2, SignalHandlerStore.STG_SIG_ERR)
            == SignalHandlerStore.STG_SIG_DFL);
    check("SIGINT holds ERR",
        SignalHandlerStore.priorSpi(2) == SignalHandlerStore.STG_SIG_ERR);

    // Loud refusal: out-of-range signi, non-SPI values. The table is
    // unchanged by every refusal.
    refuses("record sig 0", () -> SignalHandlerStore.record(0, SignalHandlerStore.STG_SIG_DFL));
    refuses("record sig -1", () -> SignalHandlerStore.record(-1, SignalHandlerStore.STG_SIG_DFL));
    refuses("record sig nsig",
        () -> SignalHandlerStore.record(nsig, SignalHandlerStore.STG_SIG_DFL));
    refuses("record sig nsig+5",
        () -> SignalHandlerStore.record(nsig + 5, SignalHandlerStore.STG_SIG_DFL));
    refuses("record spi 0", () -> SignalHandlerStore.record(2, 0));
    refuses("record spi 42", () -> SignalHandlerStore.record(2, 42));
    refuses("record spi -6", () -> SignalHandlerStore.record(2, -6));
    refuses("priorSpi sig 0", () -> SignalHandlerStore.priorSpi(0));
    refuses("priorSpi sig nsig", () -> SignalHandlerStore.priorSpi(nsig));
    check("SIGINT still ERR after refusals",
        SignalHandlerStore.priorSpi(2) == SignalHandlerStore.STG_SIG_ERR);
    check("slot 1 still HAN after refusals",
        SignalHandlerStore.priorSpi(1) == SignalHandlerStore.STG_SIG_HAN);

    System.out.println("SignalStoreCheck: " + checks + " checks passed");
  }

  private static void refuses(String name, Runnable action) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      check(name + " (" + e.getMessage() + ")",
          String.valueOf(e.getMessage()).startsWith("REFUSED"));
      return;
    }
    throw new AssertionError(name + " did not refuse");
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
