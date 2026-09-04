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
  @SuppressWarnings("unchecked")
  static Map<String,Set<String>> decisions(String json, String policy){
    Map<String,Object> root=(Map<String,Object>)parse(json,new int[]{0});
    Map<String,Object> d=(Map<String,Object>)root.get("decisions");
    Map<String,Set<String>> out=new LinkedHashMap<>();
    Object arr=d.get(policy);
    if(arr==null) throw new IllegalArgumentException("no policy "+policy+" in "+d.keySet());
    for(Object o:(List<Object>)arr){ Map<String,Object> e=(Map<String,Object>)o;
      out.put((String)e.get("graph"), new TreeSet<>(strList(e.get("activated")))); }
    return out;
  }
  @SuppressWarnings("unchecked")
  static List<String> strList(Object o){ List<String> r=new ArrayList<>();
    if(o instanceof List) for(Object x:(List<Object>)o) r.add((String)x); return r; }
  @SuppressWarnings("unchecked")
  static List<Map<String,Object>> mapList(Object o){ List<Map<String,Object>> r=new ArrayList<>();
    if(o instanceof List) for(Object x:(List<Object>)o) r.add((Map<String,Object>)x); return r; }
}
