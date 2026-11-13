// SPDX-License-Identifier: Apache-2.0
// W15-4 Project Valhalla carrier prototype (TODO line 38, item 3).
//
// Identity (reference-class) twin of ValueAddr: byte-identical API, plain
// `final class` so it compiles on every JDK 25. The Wave 15 harness runs
// this unconditionally and runs ValueCarrierBench only when the live
// `javac --enable-preview` probe proves JEP 401 is present, so the same
// numbers compare scalarized value carriers against boxed carriers.
public final class IdentityAddr {
  public final Object owner;
  public final long offset;

  public IdentityAddr(Object owner, long offset) {
    this.owner = owner;
    this.offset = offset;
  }

  public static IdentityAddr box(Object owner, long offset) {
    return new IdentityAddr(owner, offset);
  }

  public long offset() {
    return offset;
  }

  public Object owner() {
    return owner;
  }

  public IdentityAddr bump(long delta) {
    return new IdentityAddr(owner, offset + delta);
  }
}
