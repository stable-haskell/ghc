// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W325 triad for the TopHandler IOError rendering restored from W303
 * (72edb19ac), IO legs only (no process-signal legs): regression = an
 * uncaught IOError rendered as the bare type name only, losing its
 * message (bad stdout); positive = pinned IOError Show shape
 * (filename/loc/type/description) and the materialized ErrorCall
 * message; negative = an unmaterialized IOError falls back to the
 * bare type name, never a guessed partial message.
 */
public final class TopHandlerIoW325Check {
  private TopHandlerIoW325Check() {}

  private static int passed, failed;

  private interface Case { void run() throws Throwable; }

  public static void main(String[] args) throws Throwable {
    run("regression.ioerror-show", TopHandlerIoW325Check::ioErrorShow);
    run("positive.ioerror-filename", TopHandlerIoW325Check::ioErrorFilename);
    run("positive.errorcall-materialized", TopHandlerIoW325Check::errorCall);
    run("negative.ioerror-unmaterialized-bare", TopHandlerIoW325Check::ioErrorBare);
    System.out.println("w325 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
    System.out.println("w325 PASS");
  }

  private static void run(String n, Case c) {
    try { c.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }

  private static void req(boolean c, String d) {
    if (!c) throw new AssertionError(d);
  }

  private static Info info(String name, int tag) {
    return Info.constructor(name, tag, new byte[0]);
  }

  private static Con nothing() {
    return new Con.C0(info("ghc-internal:GHC.Internal.Types.Maybe.Nothing", 0));
  }

  private static Con just(Object payload) {
    return new Con.R1(info("ghc-internal:GHC.Internal.Types.Maybe.Just", 1), payload);
  }

  private static Con ioError(Object iot, Object loc, Object desc, Object fn) {
    Info ioInfo = info("ghc-internal:GHC.Internal.IO.Exception.IOError", 1);
    return new Con.R6(ioInfo, nothing(), iot, loc, desc, nothing(), fn);
  }

  private static Con noSuchThing() {
    return new Con.C0(info("ghc-internal:GHC.Internal.IO.Exception.IOErrorType.NoSuchThing", 1));
  }

  private static void ioErrorShow() {
    Con e = ioError(noSuchThing(), "openFile", "detail-x", nothing());
    String got = TopHandler.report("prog", e);
    String want = "prog: Uncaught exception "
        + "ghc-internal:GHC.Internal.IO.Exception.IOError:\n\n"
        + "openFile: does not exist (detail-x)\n";
    req(want.equals(got), "got=<" + got + "> want=<" + want + ">");
  }

  private static void ioErrorFilename() {
    Con e = ioError(noSuchThing(), "", "", just("/no/such/file"));
    String got = TopHandler.report("prog", e);
    req(got.contains("\n\n/no/such/file: does not exist\n"), "got=<" + got + ">");
  }

  private static void errorCall() {
    Con e = new Con.R1(
        info("ghc-internal:GHC.Internal.Exception.ErrorCall", 1), "boom303");
    String got = TopHandler.report("prog", e);
    req(got.contains("ErrorCall:\n\nboom303\n"), "got=<" + got + ">");
  }

  private static void ioErrorBare() {
    // loc unmaterialized (a bare thunk object) -> prior bare-typename behavior.
    Con e = ioError(noSuchThing(), new Object(), "detail", nothing());
    String got = TopHandler.report("prog", e);
    req(got.equals("prog: Uncaught exception "
        + "ghc-internal:GHC.Internal.IO.Exception.IOError\n"), "got=<" + got + ">");
  }
}
