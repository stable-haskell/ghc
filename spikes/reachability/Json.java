// SPDX-License-Identifier: Apache-2.0
// Tiny reader for the model's machine-generated corpus. Not general JSON.
import java.util.*;
public final class Json {
  static int skipWs(String s, int i){ while(i<s.length() && Character.isWhitespace(s.charAt(i))) i++; return i; }
  static Object parse(String s, int[] p){
    int i = skipWs(s, p[0]);
    char c = s.charAt(i);
    if (c=='{'){ Map<String,Object> m=new LinkedHashMap<>(); i++;
      while(true){ i=skipWs(s,i); if(s.charAt(i)=='}'){i++;break;}
        if(s.charAt(i)==','){i++;continue;}
        p[0]=i; String k=(String)parse(s,p); i=skipWs(s,p[0]);
        i++; /* colon */ p[0]=i; Object v=parse(s,p); i=p[0]; m.put(k,v);} p[0]=i; return m; }
    if (c=='['){ List<Object> l=new ArrayList<>(); i++;
      while(true){ i=skipWs(s,i); if(s.charAt(i)==']'){i++;break;}
        if(s.charAt(i)==','){i++;continue;}
        p[0]=i; l.add(parse(s,p)); i=p[0];} p[0]=i; return l; }
    if (c=='"'){ StringBuilder b=new StringBuilder(); i++;
      while(s.charAt(i)!='"'){ if(s.charAt(i)=='\\'){i++;} b.append(s.charAt(i++)); }
      i++; p[0]=i; return b.toString(); }
    if (s.startsWith("null",i)){ p[0]=i+4; return null; }
    if (s.startsWith("true",i)){ p[0]=i+4; return Boolean.TRUE; }
    if (s.startsWith("false",i)){ p[0]=i+5; return Boolean.FALSE; }
    int j=i; while(j<s.length() && "-+.eE0123456789".indexOf(s.charAt(j))>=0) j++;
    p[0]=j; return Double.parseDouble(s.substring(i,j));
  }
  @SuppressWarnings("unchecked")
  static List<Map<String,Object>> graphs(String json){
    Map<String,Object> root=(Map<String,Object>)parse(json,new int[]{0});
    List<Map<String,Object>> out=new ArrayList<>();
    for(Object o:(List<Object>)root.get("graphs")) out.add((Map<String,Object>)o);
    return out;
  }
  /**
   * Full decision records for one (policy, mode), keyed by graph name.
   *
   * <p>2026-09-05. Was {@code decisions(json, policy)}, which projected each
   * record down to its {@code activated} set and discarded the other seven
   * SEMANTIC_DECISION_KEYS before the comparison could see them. The mode level
   * is new for the same reason: the tracer runs CHAOTIC_FORWARD and round
   * counts are mode-dependent, so a reader pinned to SYNCHRONOUS cannot compare
   * them.
   */
  @SuppressWarnings("unchecked")
  static Map<String,Map<String,Object>> records(String json, String policy, String mode){
    Map<String,Object> root=(Map<String,Object>)parse(json,new int[]{0});
    Map<String,Object> d=(Map<String,Object>)root.get("decisions");
    Object byMode=d.get(policy);
    if(byMode==null) throw new IllegalArgumentException("no policy "+policy+" in "+d.keySet());
    Map<String,Object> m=(Map<String,Object>)byMode;
    Object arr=m.get(mode);
    if(arr==null) throw new IllegalArgumentException("no mode "+mode+" in "+m.keySet());
    Map<String,Map<String,Object>> out=new LinkedHashMap<>();
    for(Object o:(List<Object>)arr){ Map<String,Object> e=(Map<String,Object>)o;
      out.put((String)e.get("graph"), e); }
    return out;
  }
  /** The modes present for {@code policy}, so a caller can check all of them. */
  @SuppressWarnings("unchecked")
  static Set<String> modes(String json, String policy){
    Map<String,Object> root=(Map<String,Object>)parse(json,new int[]{0});
    Map<String,Object> d=(Map<String,Object>)root.get("decisions");
    return new LinkedHashSet<>(((Map<String,Object>)d.get(policy)).keySet());
  }
  /** A JSON number read back as an int; the parser stores every number as a double. */
  static int asInt(Object o){ return (int) Math.round((Double) o); }
  @SuppressWarnings("unchecked")
  static List<String> strList(Object o){ List<String> r=new ArrayList<>();
    if(o instanceof List) for(Object x:(List<Object>)o) r.add((String)x); return r; }
  @SuppressWarnings("unchecked")
  static List<Map<String,Object>> mapList(Object o){ List<Map<String,Object>> r=new ArrayList<>();
    if(o instanceof List) for(Object x:(List<Object>)o) r.add((Map<String,Object>)x); return r; }
}
