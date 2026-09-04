// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

/** Loads one class under {@code java -Xverify:all}. */
public final class LoadCheck {
  private LoadCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length != 1) {
      System.err.println("usage: LoadCheck binaryName");
      System.exit(2);
    }
    Class.forName(args[0]);
    System.out.println("loaded " + args[0]);
  }
}
