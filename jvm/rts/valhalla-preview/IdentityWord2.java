// SPDX-License-Identifier: Apache-2.0
// W15-4 Project Valhalla carrier prototype (TODO line 38, item 3).
//
// Identity (reference-class) twin of ValueWord2: byte-identical API, plain
// `final class` so it compiles on every JDK 25.
public final class IdentityWord2 {
  public final long w0;
  public final long w1;

  public IdentityWord2(long w0, long w1) {
    this.w0 = w0;
    this.w1 = w1;
  }

  public static IdentityWord2 of(long w0, long w1) {
    return new IdentityWord2(w0, w1);
  }

  public IdentityWord2 add(long a, long b) {
    return new IdentityWord2(w0 + a, w1 + b);
  }

  public long fold() {
    return w0 * 31 + w1;
  }
}
