// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Emit normalized STM event traces for the freeze-pinned seed scripts so the
 * Python reference model can agree (adversarial H10).
 */
public final class StmTraceDump {
  private StmTraceDump() {}

  public static void main(String[] args) {
    int seed = args.length > 0 ? Integer.parseInt(args[0]) : 0x0010001a;
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(seed, t);
    Stm.atomically(
        f,
        t,
        txn -> {
          int v = (Integer) txn.read(tv);
          txn.write(tv, v ^ 0x5a);
        });
    System.out.println("script=xor-seed seed=" + seed + " events=" + joinStm(t));
    // orElse right-commit script
    List<String> t2 = new ArrayList<>();
    Scheduler s2 = new Scheduler(1);
    Fiber g = s2.newFiber(0);
    TVar a = Stm.newTVar(0, t2);
    TVar b = Stm.newTVar(0, t2);
    Stm.orElse(
        g,
        t2,
        txn -> {
          txn.read(a);
          Stm.retry();
        },
        txn -> txn.write(b, 7));
    System.out.println("script=orelse-right events=" + joinStm(t2));
  }

  private static String joinStm(List<String> t) {
    StringBuilder sb = new StringBuilder();
    for (String e : t) {
      if (!e.startsWith("stm-")) {
        continue;
      }
      // Drop resume-armed noise for model comparison; model has no resume.
      if (e.equals("stm-resume-armed") || e.equals("stm-resume")) {
        continue;
      }
      if (sb.length() > 0) {
        sb.append(',');
      }
      sb.append(e);
    }
    return sb.toString();
  }
}
