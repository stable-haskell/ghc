// SPDX-License-Identifier: Apache-2.0
// W15-4 Project Valhalla carrier prototype (TODO line 38, item 3).
//
// `value class` twin of IdentityWord2: a candidate carrier for unboxed
// multi-return tuples (`Word#`, `Word2#` lanes threaded through
// `runDirect*` trampolines without `Con` allocation). Compiles ONLY on a
// JEP-401-enabled JDK (Valhalla early-access, NOT standard JDK 25).
// Never part of the RTS build; compiled conditionally after a live probe.
public value class ValueWord2 {
  public final long w0;
  public final long w1;

  public ValueWord2(long w0, long w1) {
    this.w0 = w0;
    this.w1 = w1;
  }

  public static ValueWord2 of(long w0, long w1) {
    return new ValueWord2(w0, w1);
  }

  public ValueWord2 add(long a, long b) {
    return new ValueWord2(w0 + a, w1 + b);
  }

  public long fold() {
    return w0 * 31 + w1;
  }
}
