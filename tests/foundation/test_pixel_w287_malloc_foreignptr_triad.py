#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-p02): sentinel/bounds edges in the malloc family.
Regression: free(interior) silently closed the whole owner; realloc(NULL,0)
minted a distinct empty segment while realloc(p,0) answered nullAddr; the
ForeignPtr drain fell through unknown resume labels into the entry drain.
Positive: zero-size malloc/calloc are legal freeable empties, null free is a
no-op, realloc copies min(old,new), chained install drains LIFO like singles.
Negative: negative/overflowing/over-cap sizes, interior/closed/non-native
pointers, and null-op cap queries refuse loudly, live segment intact."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"; SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W287Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  static String msg(Runnable r) { try { r.run(); return "NO-THROW"; } catch(Throwable t){ return t.getClass().getSimpleName()+":"+t.getMessage(); } }
  static boolean closed(Addr a){ return ((NativeSegment)a.owner).isClosed(); }
  static long size(Addr a){ return ((NativeSegment)a.owner).byteSize(); }
  public static void main(String[] x) {
    Addr p = MallocOps.malloc(16); p.writeInt8Off(0,(byte)0x41);
    String m = msg(() -> MallocOps.free(p.plus(4)));
    ck("reg-free-interior-refused", m.contains("interior") && p.readInt8Off(0)==0x41 && !closed(p));
    MallocOps.free(p);
    ck("pos-free-base-after-refusal", closed(p)); Addr q = MallocOps.malloc(8);
    ck("reg-realloc-zero-uniform-null", MallocOps.realloc(null,0)==Addr.nullAddr()
        && MallocOps.realloc(Addr.nullAddr(),0)==Addr.nullAddr()
        && MallocOps.realloc(q,0)==Addr.nullAddr() && closed(q));
    Addr z1=MallocOps.malloc(0), z2=MallocOps.calloc(0,9), z3=MallocOps.calloc(9,0);
    boolean zs = size(z1)==0 && size(z2)==0 && size(z3)==0;
    MallocOps.free(z1); MallocOps.free(z2); MallocOps.free(z3); MallocOps.free(null); MallocOps.free(Addr.nullAddr());
    ck("pos-zero-allocs-null-free", zs);
    Addr src = MallocOps.malloc(13);
    for(int i=0;i<13;i++) src.writeInt8Off(i,(byte)(0xA0+i));
    Addr grw = MallocOps.realloc(MallocOps.realloc(src,5),11);
    boolean cp = grw.readInt8Off(4)==(byte)0xA4 && grw.readInt8Off(10)==0 && closed(src);
    MallocOps.free(grw);
    Addr nul = MallocOps.realloc(null,6); nul.writeInt8Off(0,(byte)0x55);
    boolean nn = nul.readInt8Off(0)==0x55; MallocOps.free(nul);
    ck("pos-realloc-copy-shrink-grow", cp);
    ck("pos-realloc-null-positive", nn);
    Addr keep = MallocOps.malloc(8); keep.writeInt8Off(0,(byte)0x7e); Addr dead = MallocOps.malloc(8); MallocOps.free(dead);
    boolean neg = msg(()->MallocOps.malloc(-1)).contains("negative")
        && msg(()->MallocOps.calloc(-2,3)).contains("negative")
        && msg(()->MallocOps.calloc(Long.MAX_VALUE/2+1,4)).contains("overflow")
        && msg(()->MallocOps.realloc(keep,-5)).contains("negative")
        && msg(()->MemoryOps.requireMallocable(-9,"malloc")).contains("negative")
        && msg(()->MemoryOps.requireMallocable(Long.MAX_VALUE,null)).contains("allocation of")
        && msg(()->MallocOps.realloc(keep,Long.MAX_VALUE)).contains("exceeds max malloc cap")
        && msg(()->MallocOps.realloc(dead,8)).contains("closed")
        && msg(()->MallocOps.realloc(Addr.pure(5),8)).contains("non-native")
        && msg(()->MallocOps.free(Addr.pure(5))).contains("non-native")
        && keep.readInt8Off(0)==0x7e && !closed(keep);
    ck("neg-sentinel-bounds-refusals", neg);
    MallocOps.free(keep);
    ck("pos-memoryops-readings", MemoryOps.MAX_MALLOC_BYTES==Long.MAX_VALUE-3
        && MallocOps.maxMallocBytes()==MemoryOps.MAX_MALLOC_BYTES
        && MemoryOps.heapUsedBytes()>=-1 && MemoryOps.nonHeapUsedBytes()>=-1
        && MemoryOps.freshAllocationsZeroed() && !MemoryOps.freedMemoryZeroedOnGc());
    ck("pos-fp-chained-lifo-order", chainedOrder());
    ck("pos-fp-single-order", singleOrder());
    ck("reg-drain-bad-label-faults", drainBadLabel());
    ck("pos-drain-empty-unit", drainEmpty());
    System.out.println("failures="+failures); if(failures!=0) System.exit(1);
  }
  static final class Fx {
    Info plain=Info.constructor("PlainForeignPtr",1,new byte[]{Abi.REP_REF});
    Info mallocI=Info.constructor("MallocPtr",2,new byte[]{Abi.REP_REF,Abi.REP_REF});
    Info hask=Info.constructor("HaskellFinalizers",3,new byte[]{Abi.REP_REF});
    Info noFin=Info.constructor("NoFinalizers",4,new byte[0]);
    Info cFin=Info.constructor("CFinalizers",5,new byte[]{Abi.REP_REF});
    Info cons=Info.constructor(":",6,new byte[]{Abi.REP_REF,Abi.REP_REF}); Info fp=Info.constructor("ForeignPtr",7,new byte[]{Abi.REP_REF});
    Object nil=new Con.R2(cons,null,null);
    Object unit=new Con.R1(Info.constructor("()",0,new byte[0]),null);
    Object noFinStatic=new Con.R1(noFin,null);
    MutVar mv=new MutVar(new Con.R1(noFin,null));
    Con contents(){ return new Con.R1(plain,mv); }
    int addOne(Fiber f,Object fin){ return ForeignPtrOps.addConcFinalizer(f,contents(),fin,fp,plain,mallocI,hask,noFin,cFin,cons,nil,unit,noFinStatic); }
    int addChained(Fiber f,Object[] fins){ return ForeignPtrOps.addConcFinalizersChained(f,contents(),fins,fins.length,fp,plain,mallocI,hask,noFin,cFin,cons,nil,unit,noFinStatic); }
    java.util.List<Object> heads(){
      java.util.List<Object> out=new java.util.ArrayList<>();
      Object list = mv.read() instanceof Con.R1 c ? c.r0 : null;
      while(list instanceof Con.R2 cell && list!=nil){ out.add(cell.r0); list=cell.r1; }
      return out;
    }
    ForeignPtrOps.DrainEnv env(){ return new ForeignPtrOps.DrainEnv(hask,noFin,cFin,nil,unit,noFinStatic); }
  }
  static boolean chainedOrder(){
    try { Fx fx=new Fx(); Fiber f=new Fiber(100000,1024,false); Object a=new Object(),b=new Object(),c=new Object();
      fx.addChained(f,new Object[]{a,b,c}); java.util.List<Object> h=fx.heads();
      return h.size()==3 && h.get(0)==c && h.get(1)==b && h.get(2)==a;
    } catch(Throwable t){ System.out.println("  chained threw "+t); return false; }
  }
  static boolean singleOrder(){
    try { Fx fx=new Fx(); Fiber f=new Fiber(100000,1024,false); Object a=new Object(),b=new Object();
      fx.addOne(f,a); fx.addOne(f,b); java.util.List<Object> h=fx.heads();
      return h.size()==2 && h.get(0)==b && h.get(1)==a;
    } catch(Throwable t){ System.out.println("  single threw "+t); return false; }
  }
  static boolean drainBadLabel(){
    Fx fx=new Fx();
    fx.mv.write(new Con.R1(fx.hask,new Con.R2(fx.cons,new Object(),fx.nil)));
    Fiber f=new Fiber(100000,1024,false); f.r[0]=fx.env(); f.r[1]=fx.mv;
    Object before=fx.mv.read();
    int st=ForeignPtrOps.DrainCode.CODE.run(99,f);
    return st!=Abi.RETURN && st!=Abi.ENTER && fx.mv.read()==before;
  }
  static boolean drainEmpty(){
    Fx fx=new Fx(); fx.mv.write(fx.noFinStatic);
    Fiber f=new Fiber(100000,1024,false); f.r[0]=fx.env(); f.r[1]=fx.mv;
    int st=ForeignPtrOps.DrainCode.CODE.run(0,f);
    return st==Abi.RETURN && f.r[0]==fx.unit;
  }
}
"""
LEGS = ("reg-free-interior-refused", "reg-realloc-zero-uniform-null", "reg-drain-bad-label-faults", "pos-free-base-after-refusal", "pos-zero-allocs-null-free", "pos-realloc-copy-shrink-grow", "pos-realloc-null-positive", "pos-memoryops-readings", "pos-fp-chained-lifo-order", "pos-fp-single-order", "pos-drain-empty-unit", "neg-sentinel-bounds-refusals")
class W287MallocForeignPtrTriad(unittest.TestCase):
    def test_probe_legs(self):
        if not shutil.which("javac") or not RTS.is_dir(): raise unittest.SkipTest("needs javac and built rts")
        with tempfile.TemporaryDirectory(prefix="w287-", dir="/tmp") as td:
            src = Path(td) / "W287Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[RTS])
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W287Probe"], capture_output=True, text=True, timeout=180, env=env)
        self.assertEqual(out.returncode, 0, out.stdout[-1200:] + out.stderr[-400:])
        for leg in LEGS: self.assertIn(f"ok {leg}", out.stdout)
    def test_guards_present(self):
        m = (SRC / "MallocOps.java").read_text(encoding="utf-8"); mm = (SRC / "MemoryOps.java").read_text(encoding="utf-8"); fp = (SRC / "ForeignPtrOps.java").read_text(encoding="utf-8")
        for s in ("coldInteriorFree", "free of interior pointer"): self.assertIn(s, m)
        for s in ("refuseNegative", "opLabel", "usageField"): self.assertIn(s, mm)
        for s in ("coldBadDrainLabel", "bad resume label"): self.assertIn(s, fp)
if __name__ == "__main__": unittest.main()
