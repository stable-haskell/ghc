// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;

/**
 * Same-loader lookup minter for {@link CasHiddenLoader} anchors (Slice 2,
 * ADR 0031).
 *
 * <p>A {@code MethodHandles.Lookup} minted in one loader and teleported with
 * {@code privateLookupIn} into a class from a <em>different</em> loader comes
 * back downgraded (package access: the two classes live in different unnamed
 * modules), and {@code defineHiddenClass} refuses such a lookup fail-closed
 * ("does not have full privilege access"). The anchor SCC class must live in
 * a short-lived child loader (so anchors never pin Metaspace), therefore the
 * defining lookup must be minted <em>inside</em> that same child loader.
 *
 * <p>{@code CasAnchor}'s own bytes are read from the RTS classpath and
 * defined once per anchor loader; {@link #lookup} then returns a
 * full-privilege lookup bound to the anchor loader's unnamed module. The
 * minter is RTS-owned, is never referenced from guest bytecode, and is dropped
 * together with its loader the moment the hidden class is defined — guest
 * code can never reach it to mint lookups ({@code INV-COMP-005}).
 */
public final class CasAnchor {
  private CasAnchor() {}

  /** A full-privilege lookup on this class (hence on this class's loader). */
  public static MethodHandles.Lookup lookup() {
    return MethodHandles.lookup();
  }
}
