// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/** Emitters for the 16-bit OffAddr operations and their byte-offset aliases. */
public final class OffAddr16Family implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ = MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE = MethodTypeDesc.of(CD_void, CD_long, CD_long);
  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  @Override
  public String id() {
    return "offaddr16";
  }

  /**
   * B3 hoisted empty registries: the no-handler / no-owned / no-effect
   * answers are single shared instances, so repeated registry queries
   * allocate nothing per call.
   */
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_NAMES = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_NAMES;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_NAMES;
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    addReads(out, "readInt16OffAddr#", "readInt16Off", false);
    addReads(out, "readWord16OffAddr#", "readInt16Off", true);
    addWrites(out, "writeInt16OffAddr#", "writeInt16Off");
    addWrites(out, "writeWord16OffAddr#", "writeInt16Off");
    addReads(out, "indexInt16OffAddr#", "readInt16Off", false);
    addReads(out, "indexWord16OffAddr#", "readInt16Off", true);

    addReads(out, "readWord8OffAddrAsInt16#", "readInt16OffAt", false);
    addReads(out, "readWord8OffAddrAsWord16#", "readInt16OffAt", true);
    addWrites(out, "writeWord8OffAddrAsInt16#", "writeInt16OffAt");
    addWrites(out, "writeWord8OffAddrAsWord16#", "writeInt16OffAt");
    addReads(out, "indexWord8OffAddrAsInt16#", "readInt16OffAt", false);
    addReads(out, "indexWord8OffAddrAsWord16#", "readInt16OffAt", true);
    return Map.copyOf(out);
  }

  private static void addReads(
      Map<String, Primops.Emitter> out, String name, String helper, boolean unsigned) {
    out.put(name, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, helper, MT_READ);
      if (unsigned) {
        cb.ldc(0xffffL);
        cb.land();
      }
      cb.lstore(r[0]);
    });
  }

  private static void addWrites(Map<String, Primops.Emitter> out, String name, String helper) {
    out.put(name, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.l2i();
      cb.i2s();
      cb.i2l();
      cb.invokevirtual(CD_ADDR, helper, MT_WRITE);
    });
  }
}
