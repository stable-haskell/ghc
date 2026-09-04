// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Ordered intermediate representation. Only {@link ArrayList} sequences;
 * never a HashMap/HashSet. Names are relative binary names, never paths.
 */
public final class Ir {
  public enum Shape {
    STRAIGHT,
    SWITCH,
    POOL,
    NEST,
    MALFORMED
  }

  private final Shape shape;
  private final String binaryName;
  private final int straightPairs;
  private final int switchCases;
  private final List<String> symbols;
  private final int nestDepth;
  private final String malformation;

  private Ir(
      Shape shape,
      String binaryName,
      int straightPairs,
      int switchCases,
      List<String> symbols,
      int nestDepth,
      String malformation) {
    this.shape = shape;
    this.binaryName = binaryName;
    this.straightPairs = straightPairs;
    this.switchCases = switchCases;
    this.symbols = symbols;
    this.nestDepth = nestDepth;
    this.malformation = malformation;
  }

  public static Ir straight(String binaryName, int pairs) {
    return new Ir(Shape.STRAIGHT, binaryName, pairs, 0, List.of(), 0, null);
  }

  public static Ir sw(String binaryName, int cases) {
    return new Ir(Shape.SWITCH, binaryName, 0, cases, List.of(), 0, null);
  }

  public static Ir pool(String binaryName, List<String> symbols) {
    return new Ir(
        Shape.POOL, binaryName, 0, 0, Collections.unmodifiableList(new ArrayList<>(symbols)), 0, null);
  }

  public static Ir nest(String binaryName, int depth) {
    return new Ir(Shape.NEST, binaryName, 0, 0, List.of(), depth, null);
  }

  public static Ir malformed(String reason) {
    return new Ir(Shape.MALFORMED, "", 0, 0, List.of(), 0, reason);
  }

  public Shape shape() {
    return shape;
  }

  public String binaryName() {
    return binaryName;
  }

  public int straightPairs() {
    return straightPairs;
  }

  public int switchCases() {
    return switchCases;
  }

  public List<String> symbols() {
    return symbols;
  }

  public int nestDepth() {
    return nestDepth;
  }

  public String malformation() {
    return malformation;
  }
}
