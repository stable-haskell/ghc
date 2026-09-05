// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

/**
 * Loads one class under {@code java -Xverify:all} and reports WHY it did not
 * load, not merely that it did not. The exit code is the classification:
 *
 * <pre>
 *   0  loaded         the JVM read the class and accepted it
 *   2  usage
 *   3  not-found      the JVM never saw a class file -- NOT a rejection
 *   4  format-error   ClassFormatError: the class PARSER refused the bytes
 *   5  verify-error   VerifyError: the BYTECODE VERIFIER refused the code
 *   6  linkage-error  some other LinkageError
 *   7  other          anything else (harness fault)
 * </pre>
 *
 * Only 4 and 5 mean "the JVM read this class and refused it". Collapsing 3
 * into them lets a missing file masquerade as a rejection, which is how
 * JVM-006 used to score an unwritten class as evidence that {@code
 * -Xverify:all} works.
 */
public final class LoadCheck {
  public static final int LOADED = 0;
  public static final int USAGE = 2;
  public static final int NOT_FOUND = 3;
  public static final int FORMAT_ERROR = 4;
  public static final int VERIFY_ERROR = 5;
  public static final int LINKAGE_ERROR = 6;
  public static final int OTHER = 7;

  private LoadCheck() {}

  public static void main(String[] args) {
    if (args.length != 1) {
      System.out.println("usage: LoadCheck binaryName");
      System.exit(USAGE);
      return;
    }
    try {
      Class.forName(args[0]);
      System.out.println("loaded " + args[0]);
      System.exit(LOADED);
    } catch (ClassNotFoundException | NoClassDefFoundError e) {
      report("not-found", e);
      System.exit(NOT_FOUND);
    } catch (ClassFormatError e) {
      report("format-error", e);
      System.exit(FORMAT_ERROR);
    } catch (VerifyError e) {
      report("verify-error", e);
      System.exit(VERIFY_ERROR);
    } catch (LinkageError e) {
      report("linkage-error", e);
      System.exit(LINKAGE_ERROR);
    } catch (Throwable t) {
      report("other", t);
      System.exit(OTHER);
    }
  }

  private static void report(String kind, Throwable t) {
    System.out.println(kind + " " + t.getClass().getName() + ": " + t.getMessage());
  }
}
