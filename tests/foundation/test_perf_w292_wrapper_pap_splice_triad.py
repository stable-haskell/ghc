#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w292-e09): Graal-35B-sharpened wrapper/PAP heuristics.
Regression: >35B scrutinizing wrapper inlined per site; stale-free-list
wrapper inlined under a shadowing binder (FV capture); wide wrapper
collapsed as a chained hop; bounded local-callee PAP fan kept its staging.
Positive: straight-line/<=35B wrappers inline, tiny chains collapse, external
fans splice. Negative: oversize/shadowed/wide-chain and wide-stage/known-callee
fans fail closed, JstgVerify green on PAP docs."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
REPO = Path(__file__).resolve().parents[2]; BUILD = REPO / ".build" / "jvm"
PROBE = r"""
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import ghcjvm.rts.Json; import java.util.*;
public class W292Probe {
  static final List<Rep> INT = List.of(Rep.INT);
  static Ident top(String m,String n){Map<String,Object> x=new LinkedHashMap<>();x.put("entity","binding");x.put("module",m);x.put("name",n);x.put("ns","v");x.put("unit","main");return new Ident(Json.render(x),"binding","main",m,"v",n,null,-1);}
  static Ident loc(String n,int o){return new Ident("k:"+n,"binding",null,null,"v",n,null,o);}
  static Ident tk(String n){return new Ident("k:"+n,"binding","u","T","v",n,null,1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static VarArg va(Ident i){return new VarArg(i);}
  static Closure cl(String u,List<Ident> f,List<Binder> a,Expr b){return new Closure(u,"none",f,a,b,List.of(Rep.LIFTED),false);}
  static Op pop(){return new Op("primop","+#",null,null,null,null,null);}
  static Bind fn(String n,List<Binder> as,Expr b){return new Bind(bd(tk(n)),cl("reentrant",List.of(),as,b));}
  static Doc doc(List<Bind> bs,Ident con){var ctor=new Constructor(con,tk("Ty"),0,2,List.of(Rep.LIFTED,Rep.LIFTED),"boxed");
    return new Doc("u","T",List.of(),List.of(new BindGroup(false,bs)),Map.of(con.key(),ctor),Map.of(),Map.of(),new Interface("h",Map.of()));}
  static Expr bodyOf(Doc d,String n){for(var it:d.bindings())for(var b:((BindGroup)it).binds())if(b.binder().id().name().equals(n))return ((Closure)b.rhs()).body();throw new IllegalStateException(n);}
  static String kind(Expr e){return e==null?"null":e.getClass().getSimpleName();}
  static String appFun(Expr e){return e instanceof App a?a.fun().key():"-";}
  // ---- PAP docs (verify-shaped, after w287 fan) ----
  static AltType prim(){return new AltType("prim",0,null,Rep.INT);}
  static Doc papDoc(String mod,String kind2){
    var a1=loc("a1",1);var a2=loc("a2",2);var a3=loc("a3",3);var p=loc("p",10);var F=loc("F",50);
    Ident fun;List<Ident> stagedForms=new ArrayList<>();List<Arg> staged=new ArrayList<>();List<Ident> freeIds=new ArrayList<>();boolean known=kind2.equals("known");
    if(kind2.equals("localfan")){fun=F;stagedForms.addAll(List.of(F,a1,a2,a3));staged.add(va(a1));freeIds.addAll(List.of(F,a1));}
    else if(kind2.equals("widefan")){fun=F;stagedForms.add(F);for(int i=1;i<=9;i++){var s=loc("a"+i,i);stagedForms.add(s);staged.add(va(s));freeIds.add(s);}freeIds.add(F);}
    else if(known){fun=top(mod,"callee");stagedForms.addAll(List.of(a1,a2,a3));staged.add(va(a1));freeIds.add(a1);}
    else{fun=top("Ext"+mod,"extF");stagedForms.addAll(List.of(a1,a2,a3));staged.add(va(a1));freeIds.add(a1);}
    List<Ident> s1=known?List.of(a2,a3):List.of(a2);
    List<Arg> scrutArgs=new ArrayList<>();for(var s:s1)scrutArgs.add(va(s));
    Expr body=new CaseE(new App(p,scrutArgs),bd(loc("s1",300)),prim(),List.of(new Alt("default",null,null,List.of(),new App(p,List.<Arg>of(va(a2),va(a3))))));
    var staging=new Bind(bd(p),cl("updatable",freeIds,List.of(),new App(fun,staged)));
    List<Bind> tops=new ArrayList<>();
    if(known){var x1=loc("x1",21);var x2=loc("x2",22);var x3=loc("x3",23);
      tops.add(new Bind(new Binder(fun,INT,true),cl("reentrant",List.of(),List.of(bd(x1),bd(x2),bd(x3)),new OpE(pop(),List.of(va(x1),va(x2)),INT,null))));}
    tops.add(new Bind(new Binder(top(mod,"entry"),INT,true),cl("reentrant",List.of(),stagedForms.stream().map(W292Probe::bd).toList(),new LetE(false,false,List.of(staging),body))));
    var ext=known||kind2.equals("localfan")||kind2.equals("widefan")?Map.<String,External>of():Map.of(fun.key(),new External(fun,3,null,null,List.of(Rep.LIFTED,Rep.LIFTED,Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main",mod,List.of(),List.of(new BindGroup(false,tops)),Map.of(),Map.of(),ext,new Interface("a".repeat(32),Map.of()));
  }
  static Map<String,int[]> CNT=new HashMap<>();
  static void walk(Expr e){if(e==null)return;
    if(e instanceof App a){CNT.computeIfAbsent(a.fun().key(),k->new int[2])[0]++;CNT.get(a.fun().key())[1]=Math.max(CNT.get(a.fun().key())[1],a.args().size());}
    else if(e instanceof CaseE c){walk(c.scrut());for(Alt a:c.alts())walk(a.rhs());}
    else if(e instanceof LetE l){for(Bind b:l.binds())walk(b.rhs() instanceof Closure cl?cl.body():null);walk(l.body());}
    else if(e instanceof TickE t)walk(t.body());}
  static String runPap(String name,Doc pre,String funKey,String stagKey){
    JstgVerify.verify(pre);var ctx=new OptCtx(true,4);Doc post=new PapForwardSplicePass().apply(ctx,pre);
    String v="ok";try{JstgVerify.verify(post);}catch(Throwable t){v="FAIL:"+t.getClass().getSimpleName();}
    CNT.clear();for(Item it:post.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.rhs() instanceof Closure c)walk(c.body());
    var fc=CNT.getOrDefault(funKey,new int[2]);var sc=CNT.getOrDefault(stagKey,new int[2]);
    long rw=ctx.statsFor(PapForwardSplicePass.NAME).counters().getOrDefault("rewrote/"+PapForwardSplicePass.PAP_FORWARD_SPLICE,0L);
    return name+" rw="+rw+",fun="+fc[0]+"/"+fc[1]+",stag="+sc[0]+",verify="+v;}
  public static void main(String[] z){
    Ident C=tk("C"),x=loc("x",7),y=loc("y",8),p=loc("p",9),q=loc("q",11),s=loc("s",12),f=loc("f",13);
    var at=new AltType("data",2,tk("Ty"),Rep.LIFTED);
    var swi=new SmallWrapperInlinePass();
    // bigcase: 2-alt Case wrapper, nodes<=48 but >35B (scrut App + 2 ConE alts)
    var altR=new Alt("data",C,null,List.of(bd(loc("aa",20)),bd(loc("bb",21))),new ConE(C,List.of(va(loc("aa",20)),va(loc("bb",21))),List.of()));
    var bigCase=fn("bigcase",List.of(bd(x)),new CaseE(new App(tk("G"),List.of(va(x))),bd(s),at,List.of(altR,altR)));
    var bcMain=fn("bcmain",List.of(bd(p)),new App(tk("bigcase"),List.of(va(p))));
    var d1=swi.apply(new OptCtx(),doc(List.of(bigCase,bcMain),C));
    System.out.println("swi-bigcase "+kind(bodyOf(d1,"bcmain")));
    // smallcase: 1-alt Case wrapper fitting 35B inlines
    var smallCase=fn("smallcase",List.of(bd(x)),new CaseE(new App(tk("G"),List.of(va(x))),bd(s),at,List.of(altR)));
    var scMain=fn("scmain",List.of(bd(p)),new App(tk("smallcase"),List.of(va(p))));
    var d2=swi.apply(new OptCtx(),doc(List.of(smallCase,scMain),C));
    System.out.println("swi-smallcase "+kind(bodyOf(d2,"scmain")));
    // primop wrapper inlines; oversize tick nest kept
    var prim=fn("primw",List.of(bd(x),bd(y)),new OpE(pop(),List.of(va(x),va(y)),INT,null));
    var prMain=fn("prmain",List.of(bd(p),bd(q)),new App(tk("primw"),List.of(va(p),va(q))));
    var d3=swi.apply(new OptCtx(),doc(List.of(prim,prMain),C));
    System.out.println("swi-primop "+kind(bodyOf(d3,"prmain")));
    Expr big=new App(x,List.of());for(int i=0;i<60;i++)big=new TickE("t",big);
    var bigW=new Bind(bd(tk("bigw")),cl("reentrant",List.of(),List.of(bd(x)),big));
    var bgMain=fn("bgmain",List.of(bd(f)),new App(tk("bigw"),List.of(va(f))));
    var d4=swi.apply(new OptCtx(),doc(List.of(bigW,bgMain),C));
    System.out.println("swi-oversize "+kind(bodyOf(d4,"bgmain")));
    // FV capture: declared free G shadowed at site; and stale free list missing G
    var topG=tk("G");var shadowBind=new Bind(bd(loc("G",30)),new ConRhs("none",C,List.of(va(f)),List.of()));
    var fvDecl=new Bind(bd(tk("fvdecl")),cl("reentrant",List.of(topG),List.of(bd(x)),new OpE(pop(),List.of(va(x),va(topG)),INT,null)));
    var fvMain=fn("fvmain",List.of(bd(f)),new LetE(false,false,List.of(shadowBind),new App(tk("fvdecl"),List.of(va(f)))));
    var fvStale=new Bind(bd(tk("fvstale")),cl("reentrant",List.of(),List.of(bd(x)),new OpE(pop(),List.of(va(x),va(topG)),INT,null)));
    var fsMain=fn("fsmain",List.of(bd(f)),new LetE(false,false,List.of(shadowBind),new App(tk("fvstale"),List.of(va(f)))));
    var d5=swi.apply(new OptCtx(),doc(List.of(fvDecl,fvMain,fvStale,fsMain),C));
    System.out.println("swi-fvdecl "+kind(bodyOf(d5,"fvmain"))+" "+kind(bodyOf(d5,"fvmain") instanceof LetE le?le.body():null)); System.out.println("swi-fvstale "+kind(bodyOf(d5,"fsmain") instanceof LetE le?le.body():null));
    // chain: tiny inner collapses in one sweep; wide scrutiny-free inner kept at hop 2
    var inner=fn("inner",List.of(bd(x)),new OpE(pop(),List.of(va(x),va(loc("one",40))),INT,null));
    var outer=fn("outer",List.of(bd(x)),new App(tk("inner"),List.of(va(x))));
    var chMain=fn("chmain",List.of(bd(p)),new App(tk("outer"),List.of(va(p))));
    Expr wide=new App(tk("G"),List.of(va(loc("v3",43))));
    for(int i=3;i>=1;i--){var v=loc("v"+i,40+i);wide=new LetE(false,false,List.of(new Bind(bd(v),new ConRhs("none",C,List.of(va(i==1?x:v),va(x)),List.of()))),wide);}
    var innerWide=fn("innerwide",List.of(bd(x)),wide);
    var outerW=fn("outerw",List.of(bd(x)),new App(tk("innerwide"),List.of(va(x))));
    var cwMain=fn("cwmain",List.of(bd(p)),new App(tk("outerw"),List.of(va(p))));
    var d6=swi.apply(new OptCtx(),doc(List.of(inner,outer,chMain,innerWide,outerW,cwMain),C));
    System.out.println("swi-chain "+kind(bodyOf(d6,"chmain"))); System.out.println("swi-chainwide "+kind(bodyOf(d6,"cwmain"))+" fun="+appFun(bodyOf(d6,"cwmain")).equals(tk("innerwide").key()));
    // PAP legs
    var pKey=loc("p",10).key();
    System.out.println(runPap("pap-localfan",papDoc("PLocal","localfan"),loc("F",50).key(),pKey)); System.out.println(runPap("pap-widefan",papDoc("PWide","widefan"),loc("F",50).key(),pKey));
    System.out.println(runPap("pap-extfan",papDoc("PExt","ext"),top("ExtPExt","extF").key(),pKey)); System.out.println(runPap("pap-knownfan",papDoc("PKnown","known"),top("PKnown","callee").key(),pKey));
  }
}
"""
EXPECTED = {"swi-bigcase": "App", "swi-smallcase": "CaseE", "swi-primop": "OpE", "swi-oversize": "App",
    "swi-fvdecl": "LetE App", "swi-fvstale": "App", "swi-chain": "OpE", "swi-chainwide": "App fun=true",
    "pap-localfan": "rw=2,fun=2/3,stag=0,verify=ok", "pap-widefan": "rw=0,fun=1/9,stag=2,verify=ok",
    "pap-extfan": "rw=2,fun=2/3,stag=0,verify=ok", "pap-knownfan": "rw=0,fun=1/1,stag=2,verify=ok"}
class WrapperPapSpliceTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (BUILD / "compiler/ghcjvm/compiler/opt/SmallWrapperInlinePass.class").is_file():
            raise unittest.SkipTest("no built compiler classes; run make compiler-build-fast")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w292-", dir="/tmp") as td:
            src = Path(td) / "W292Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            java = shutil.which("java") or "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java"
            out = subprocess.run([java, "-cp", os.pathsep.join([str(classes), str(BUILD / "compiler"), str(BUILD / "rts")]), "W292Probe"], capture_output=True, text=True, timeout=300, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1500:] + "\n" + out.stdout[-1500:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run(); print("\n" + "\n".join(f"{k} {v}" for k, v in sorted(got.items())))
        for k, w in EXPECTED.items(): self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
