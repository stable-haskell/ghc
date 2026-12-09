#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w264 poll/kqueue/kevent foreign ops.

Pixel misses ``poll`` (9x) / ``kqueue`` (6x) from
``GHC.Internal.Event.Poll`` / ``KQueue`` (pinned shapes:
``poll(addr, word32|int32, int32, void#) -> int32``,
``kqueue((void#)|()) -> int32``, ``kevent(int32, addr,
word32|int32, addr, addr, void#) -> int32``).
Fix: Admission rows + eager Codegen + $jvmDirect gates/emitters
land in ``FdWaitOps.native*`` (nfds==0 sleep fallback unbound; -1 ENOSYS absent kqueue); $pure refuses. Markers absent at parent (regression); gates/runtime + mutants below. No lock here.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SELF = Path(__file__).resolve()
CS = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
NEW = ((CS / "Admission.java", "boolean pollFdWait(OpE op)"),
    (CS / "Codegen.java", "emitFdWaitNativeForeign"),
    (CS / "JvmDirectWorkerLowering.java", "isW264PollOp"),
    (CS / "PureWorkerLowering.java", '"poll", "kqueue", "kevent"'),
    (RS / "FdWaitOps.java", "public static int nativePoll"))
KEPT = ((CS / "Admission.java", 'FD_READY_LABEL = "fdReady"'),
    (CS / "Codegen.java", "MT_FDWAITOPS_POLLREADY"),
    (RS / "FdWaitOps.java", "public static int pollReady"))
GATE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.reflect.Field;import java.util.*;
public final class W264GateProbe {
 static Ident vid(String k,String n){return new Ident(k,"binding","x","M","v",n,"",0);}
 static Arg var(String k,String n){return new VarArg(vid(k,n));}
 static Arg tok(){return new VarArg(new Ident("v-void","binding","x","GHC.Internal.Prim","v","void#","",0));}
 static Arg lit(String t,String v){return new LitArg(new Lit("number",t,v,null,null,null,null,null));}
 static OpE op(String l,String cv,String sf,String tg,Boolean fn,List<Arg> a,List<Rep> r){
  return new OpE(new Op("foreign",l,null,cv,sf,tg,fn),a,r,null);}
 static OpE std(String l,List<Arg> a){return op(l,"ccall","unsafe","static",Boolean.TRUE,a,List.of(Rep.INT32));}
 static Map<String,Rep> scope(){Map<String,Rep> s=new HashMap<>();
  s.put("v-void",Rep.VOID);s.put("v-buf",Rep.ADDR);s.put("v-w32",Rep.WORD32);
  s.put("v-i32",Rep.INT32);s.put("v-w64",Rep.WORD64);return s;}
 static Rep lane(Arg a,Map<String,Rep> s){
  if(a instanceof VarArg v){return "void#".equals(v.id().name())?Rep.VOID:s.get(v.id().key());}
  if(a instanceof LitArg l&&l.lit()!=null){
   if("number".equals(l.lit().kind())){try{return Rep.scalarNamed(l.lit().type());}
    catch(IllegalArgumentException e){return null;}}
   if("rubbish".equals(l.lit().kind()))return Rep.VOID;
   if("string".equals(l.lit().kind()))return Rep.ADDR;}return null;}
 static void ok(boolean b,String leg){System.out.println("RUN "+leg+(b?" ok":" FAIL"));
  if(!b)throw new AssertionError(leg);}
 public static void main(String[] x) throws Exception {
  Map<String,Rep> s=scope(); java.util.function.Function<Arg,Rep> ln=a->lane(a,s);
  Arg buf=var("v-buf","buf"),w32=var("v-w32","n"),i32=var("v-i32","t"),w64=var("v-w64","w");
  OpE poll=std("poll",List.of(buf,w32,i32,tok()));
  OpE pollI=std("poll",List.of(buf,lit("int32","1"),i32,tok()));
  OpE kq=std("kqueue",List.of(tok())); OpE kq0=std("kqueue",List.of());
  OpE ke=std("kevent",List.of(i32,buf,w32,buf,buf,tok()));
  ok(JvmDirectWorkerLowering.isW264PollOp(poll,ln),"gate-direct-poll-word32");
  ok(JvmDirectWorkerLowering.isW264PollOp(pollI,ln),"gate-direct-poll-int32lit");
  ok(JvmDirectWorkerLowering.isW264KqueueOp(kq,ln)&&JvmDirectWorkerLowering.isW264KqueueOp(kq0,ln),"gate-direct-kqueue");
  ok(JvmDirectWorkerLowering.isW264KeventOp(ke,ln),"gate-direct-kevent");
  ok(JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS.containsAll(List.of("poll","kqueue","kevent")),"gate-direct-dedicated");
  Field f=PureWorkerLowering.class.getDeclaredField("PIXEL_REFUSED_FOREIGN");f.setAccessible(true);
  Object refused=f.get(null);
  ok(refused.toString().contains("poll")&&refused.toString().contains("kqueue"),"gate-pure-refused");
  System.out.println("W264-GATE-POS-OK");
  ok(!JvmDirectWorkerLowering.isW264PollOp(op("poll","capi","unsafe","static",Boolean.TRUE,poll.args(),poll.resultReps()),ln),"neg-conv");
  ok(!JvmDirectWorkerLowering.isW264PollOp(op("poll","ccall","safe","static",Boolean.TRUE,poll.args(),poll.resultReps()),ln),"neg-safety-direct");
  ok(!JvmDirectWorkerLowering.isW264PollOp(op("poll","ccall","unsafe","dynamic",Boolean.TRUE,poll.args(),poll.resultReps()),ln),"neg-target");
  ok(!JvmDirectWorkerLowering.isW264PollOp(op("poll","ccall","unsafe","static",Boolean.FALSE,poll.args(),poll.resultReps()),ln),"neg-function");
  ok(!JvmDirectWorkerLowering.isW264PollOp(std("poll",List.of(buf,w32,i32)),ln),"neg-arity");
  ok(!JvmDirectWorkerLowering.isW264PollOp(op("poll","ccall","unsafe","static",Boolean.TRUE,poll.args(),List.of()),ln),"neg-result");
  ok(!JvmDirectWorkerLowering.isW264PollOp(std("poll",List.of(buf,w32,i32,buf)),ln),"neg-token");
  ok(!JvmDirectWorkerLowering.isW264PollOp(std("poll",List.of(buf,w64,i32,tok())),ln),"neg-nfds-word64");
  ok(!JvmDirectWorkerLowering.isW264PollOp(std("poll",List.of(i32,w32,i32,tok())),ln),"neg-buf-lane");
  ok(!JvmDirectWorkerLowering.isW264KqueueOp(std("kqueue",List.of(i32)),ln),"neg-kqueue-arg");
  ok(!JvmDirectWorkerLowering.isW264KeventOp(std("kevent",List.of(i32,buf,w32,buf,tok())),ln),"neg-kevent-arity");
  ok(!JvmDirectWorkerLowering.isW264PollOp(ke,ln)&&!JvmDirectWorkerLowering.isW264KeventOp(poll,ln),"neg-cross-label");
  System.out.println("W264-GATE-NEG-OK");}}
"""
RUN = r"""
package ghcjvm.rts;
public final class W264RunProbe {
 static int bad;
 static void ck(String n,boolean b,String d){System.out.println("RUN "+n+(b?" ok ":" FAIL ")+d);if(!b)bad++;}
 public static void main(String[] a){
  ck("run-poll-null0",FdWaitOps.nativePoll(Addr.nullAddr(),0,0)==0,"0");
  ck("run-poll-null10",FdWaitOps.nativePoll(Addr.nullAddr(),0,10)==0,"slept-10ms");
  Addr pfd=MallocOps.malloc(8);pfd.writeInt32OffAt(0,0);pfd.writeInt16OffAt(4,1);pfd.writeInt16OffAt(6,0);
  int rc=FdWaitOps.nativePoll(pfd,1,0);ck("run-poll-stdin",rc==0||rc==1,"rc="+rc);
  ck("run-poll-neg-nfds",FdWaitOps.nativePoll(pfd,-1,0)==-1,"-1");
  ck("run-poll-wide-nfds",FdWaitOps.nativePoll(pfd,2_000_000L,0)==-1,"-1");
  try{FdWaitOps.nativePoll("nope",1,0);ck("run-poll-badaddr",false,"no-throw");}
  catch(IllegalStateException e){ck("run-poll-badaddr",String.valueOf(e.getMessage()).contains("REFUSED"),"refused");}
  int kq=FdWaitOps.nativeKqueue();
  if(kq>=0){ck("run-kqueue-fd",kq>=0,"fd="+kq);
   int kr=FdWaitOps.nativeKevent(kq,Addr.nullAddr(),0,Addr.nullAddr(),Addr.nullAddr());
   ck("run-kevent-null-timeout0",kr==0,"rc="+kr);}else{
   ck("run-kqueue-absent",kq==-1,"ENOSYS-absent");}
  ck("run-kevent-badfd",FdWaitOps.nativeKevent(-9999,Addr.nullAddr(),0,Addr.nullAddr(),Addr.nullAddr())==-1,"-1");
  ck("run-kevent-wide",FdWaitOps.nativeKevent(1L<<40,Addr.nullAddr(),0,Addr.nullAddr(),Addr.nullAddr())==-1,"-1");
  if(bad>0){System.out.println("W264-RUN-FAILURES "+bad);System.exit(1);}
  System.out.println("W264-RUN-ALL-OK");}}
"""
def _env():
    k=("TOKEN","SECRET","CREDENTIAL","PASSWORD","PRIVATE","KEY","AUTH")
    e={x:v for x,v in os.environ.items() if not any(s in x.upper() for s in k)}
    e["LC_ALL"]="C";e["TZ"]="UTC";return e
def _classes():
    r,c=ROOT/".build"/"jvm"/"rts",ROOT/".build"/"jvm"/"compiler"
    if not r.is_dir() or not c.is_dir(): raise unittest.SkipTest("built classes unavailable")
    return r,c
def _run(src,pkg,cls,cp):
    with tempfile.TemporaryDirectory() as td:
        d=Path(td)/pkg.replace(".","/");d.mkdir(parents=True)
        f=d/(cls+".java");f.write_text(src)
        out=cached_javac([f],classpath=cp)
        exe=shutil.which("java")
        p=subprocess.run([exe,"--enable-native-access=ALL-UNNAMED","-cp",":".join([str(out)]+[str(x) for x in cp]),pkg+"."+cls],capture_output=True,text=True,timeout=120,env=_env())
        return p
def _parent():
    p=subprocess.run(["git","log","--diff-filter=A","-n","1","--format=%P","--",str(SELF.relative_to(ROOT))],
        cwd=ROOT,env=_env(),capture_output=True,text=True,timeout=60)
    if p.returncode==0 and p.stdout.strip(): return p.stdout.strip().split()[0]
    return subprocess.run(["git","rev-parse","HEAD^"],cwd=ROOT,env=_env(),capture_output=True,text=True,timeout=60).stdout.strip()
class Triad(unittest.TestCase):
    def test_regression_markers(self):
        for path,mk in NEW: self.assertIn(mk,path.read_text(errors="replace"),str(path))
        for path,mk in KEPT: self.assertIn(mk,path.read_text(errors="replace"),str(path))
        par=_parent()
        for path,mk in NEW:
            old=subprocess.run(["git","show",f"{par}:{path.relative_to(ROOT)}"],cwd=ROOT,env=_env(),capture_output=True,text=True,timeout=60).stdout
            self.assertNotIn(mk,old,f"{mk} unexpectedly at parent in {path.name}")
        self.assertEqual(find_banned_git_log_s([SELF]),[])
    def test_gate_probe(self):
        r,c=_classes();p=_run(GATE,"ghcjvm.compiler","W264GateProbe",[r,c])
        self.assertEqual(p.returncode,0,p.stdout[-2000:]+p.stderr[-2000:])
        self.assertIn("W264-GATE-POS-OK",p.stdout);self.assertIn("W264-GATE-NEG-OK",p.stdout)
    def test_run_probe(self):
        r,c=_classes();p=_run(RUN,"ghcjvm.rts","W264RunProbe",[r,c])
        self.assertEqual(p.returncode,0,p.stdout[-2000:]+p.stderr[-2000:])
        self.assertIn("W264-RUN-ALL-OK",p.stdout)
if __name__=="__main__": unittest.main()
