// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.MethodTypeDesc;

/**
 * Compile-time descriptors for the RTS {@code BigNatOps} fast
 * arithmetic/show lanes emitted by {@link BigNatIntrinsic}.
 *
 * <p>w279-s1b: {@code <=4}-limb magnitudes (the {@code bignum:arith},
 * {@code bignum:show} and {@code pidigits} shapes) ride register-only RTS
 * lanes with no staging buffer allocation: {@code quotRemMag} packs the
 * <=4-limb-by-word quotient in pure registers, 3-4 limb {@code bigNatGcd}
 * rents depth-guarded scratch instead of two staging arrays, and decimal
 * show/length for 2-4 limbs divides in four limb locals with no work copy
 * or chunk vector (the length lane allocates nothing at all). This class
 * only names the emitted-call contract; limb counts are a runtime
 * property of the guest values, so no compile-time shape gate is implied.
 */
final class BigNatFastArithShow {
  private BigNatFastArithShow() {}

  /** Limb-count ceiling of the register-only RTS lanes named above. */
  static final int SMALL_LIMB_CAP = 4;

  /** {@code BigNatOps.integerShowLength(Object) -> long} emitted descriptor. */
  static final MethodTypeDesc MT_SHOWLEN = MethodTypeDesc.of(CD_long, CD_Object);
}
