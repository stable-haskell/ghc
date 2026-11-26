#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Authoring-only construction of this owned corpus; check_oracle.py never writes."""
import copy
import hashlib
import json
from pathlib import Path
import sys
from check_oracle import classify
ROOT = Path(__file__).resolve().parents[4]
BASE = json.loads((ROOT/'jstg2/fixtures/pos.C1Prim-O1.json').read_text())
OUT = Path(__file__).resolve().parent
ROWS = []
def write(name, doc, want, rule=None, raw=None):
    data = raw.encode() if raw is not None else json.dumps(doc,ensure_ascii=False,separators=(',',':'),sort_keys=True).encode()
    got, counts = classify(data)
    assert got == want, (name,got,want,counts)
    if rule: assert rule+'=' in counts,(name,rule,counts)
    path = name+'.json';(OUT/path).write_bytes(data);ROWS.append((path,want,counts))
def changed(name, key, value, want='fail', rule=None):
    d=copy.deepcopy(BASE);d[key]=value;write(name,d,want,rule)
write('pos-baseline',BASE,'pass')
for key in sorted(BASE):
    d=copy.deepcopy(BASE);del d[key];write('neg-top-missing-'+key,d,'fail','V1.2')
for key in ['extra','x/~']:
    d=copy.deepcopy(BASE);d[key]=None;write('neg-top-extra-'+str(len(ROWS)),d,'fail','V1.2')
for value in [None,False,1,'JSTG',{},[]]:changed('neg-format-'+str(len(ROWS)),'format',value,rule='V1.2')
for version in ['2.0-draft','2.1-draft','2.2-draft']:
    d=copy.deepcopy(BASE);d['version']=version;d['profile']['jstg_abi']='jstg-'+version;write('pos-version-'+version,d,'pass')
for version in ['2.3-draft','2.2','',None,False,22]:changed('neg-version-'+str(len(ROWS)),'version',version,rule='V1.2')
for profile in [None,False,64,'jvm64',[]]:changed('neg-profile-object-'+str(len(ROWS)),'profile',profile,rule='V2.6')
for key in BASE['profile']:
    d=copy.deepcopy(BASE);del d['profile'][key];write('neg-profile-missing-'+key,d,'fail','V2.6')
    for wrong in [None,False,[],{}]:
        d=copy.deepcopy(BASE);d['profile'][key]=wrong;write('neg-profile-type-'+key+'-'+str(len(ROWS)),d,'fail','V2.6')
for key in ['extra','x/~']:
    d=copy.deepcopy(BASE);d['profile'][key]='x';write('neg-profile-extra-'+str(len(ROWS)),d,'fail','V2.6')
for key,values in [('jstg_abi',['','jstg-2.3-draft','jstg-2.9-draft']),('machine_model',['','native64','jvm32']),('word_bits',[0,32,65,-64,True,64.0,'64',2**128])]:
    for v in values:
        d=copy.deepcopy(BASE);d['profile'][key]=v;write('neg-profile-value-'+key+'-'+str(len(ROWS)),d,'fail','V2.6')
for key in ['profile_id','source_profile']:
    for v in ['', 'arbitrary-unrecognized-profile', 'λ\x00😀']:
        d=copy.deepcopy(BASE);d['profile'][key]=v;write('pos-open-profile-string-'+str(len(ROWS)),d,'pass')
# No producer/module semantic checks or body traversal in header functions.
for key,value in [('producer',None),('module',False),('opt',{}),('bindings',[{'kind':'unknown','rhs':{'e':'unknown'}}])]:
    changed('pos-outside-header-'+key,key,value,'pass')
for value in [None,False,[],{'hash':'0'*32},{'imports':[]},{'hash':'0'*32,'imports':[],'extra':0}]:
    changed('neg-interface-envelope-'+str(len(ROWS)),'interface',value,rule='V2.7')
for value in ['', '0'*31,'0'*33,'A'*32,'g'*32,None,0,False]:
    d=copy.deepcopy(BASE);d['interface']['hash']=value;write('neg-interface-hash-'+str(len(ROWS)),d,'fail','V2.7')
for value in ['0'*32,'f'*32,'0123456789abcdef'*2]:
    d=copy.deepcopy(BASE);d['interface']['hash']=value;d['interface']['imports']=[];write('pos-interface-hash-'+str(len(ROWS)),d,'pass')
for value in [None,False,'',{},1]:
    d=copy.deepcopy(BASE);d['interface']['imports']=value;write('neg-imports-array-'+str(len(ROWS)),d,'fail','V2.7')
def entries(names):return [dict(module=n,hash='f'*32) for n in names]
for names in [[],['A'],['A','AA','B'],['A','a'],['A','\ue000','𐀀','😀'],['\x00','A']]:
    d=copy.deepcopy(BASE);d['interface']['imports']=entries(names);write('pos-import-order-'+str(len(ROWS)),d,'pass')
for names in [['A','A'],['B','A'],['AA','A'],['𐀀','\ue000'],['b','a','b']]:
    d=copy.deepcopy(BASE);d['interface']['imports']=entries(names);write('neg-import-order-'+str(len(ROWS)),d,'fail','V2.7')
for value in [None,False,[],{}, {'hash':'0'*32},{'module':'A'},{'hash':'0'*32,'module':'A','extra':0}, {'hash':'0'*32,'module':''}, {'hash':'0'*32,'module':False}, {'hash':'BAD','module':'A'}]:
    d=copy.deepcopy(BASE);d['interface']['imports']=[value];write('neg-import-entry-'+str(len(ROWS)),d,'fail','V2.7')
# Wrong hash still contributes a valid name to the sorting check; bad name does not.
d=copy.deepcopy(BASE);d['interface']['imports']=[dict(module='B',hash='BAD'),dict(module='A',hash='f'*32)];write('neg-import-hash-plus-order',d,'fail','V2.7')
d=copy.deepcopy(BASE);d['interface']['imports']=[dict(module='B',hash='f'*32),dict(module='',hash='f'*32),dict(module='A',hash='f'*32)];write('neg-import-name-skips-order',d,'fail','V2.7')
for key,rule in [('opt_flags','V2.3'),('requires','V2.4')]:
    for values in [[],[''],['A','AA','Z'],['A','a'],['\ue000','𐀀']]:changed('pos-sorted-'+key+'-'+str(len(ROWS)),key,values,'pass')
    for values in [['x','x'],['z','a'],['b','a','b']]:changed('neg-order-'+key+'-'+str(len(ROWS)),key,values,rule=rule)
    for values in [None,{},'x',[False],['x',0]]:changed('unc-schema-shape-'+key+'-'+str(len(ROWS)),key,values,'uncovered')
# Phase ordering: top findings stop; profile/interface precede schema prerequisites.
d=copy.deepcopy(BASE);d['format']='bad';d['profile']=None;d['interface']=False;d['opt_flags']=False;write('neg-phase-top-first',d,'fail','V1.2')
d=copy.deepcopy(BASE);d['profile']=None;d['interface']=False;d['opt_flags']=False;write('neg-phase-owned-before-schema-prereq',d,'fail','V2.6')
d=copy.deepcopy(BASE);d['opt_flags']=['z','a'];d['requires']=['vec','ffi'];write('neg-both-sort-rules',d,'fail','V2.3')
# JVal object key order is not canonical-byte admission; both orders agree.
write('pos-reversed-object-keys',BASE,'pass',raw=json.dumps(dict(reversed(list(BASE.items()))),ensure_ascii=False))
for value in [None,[],False,0,'jstg']:write('unc-nonobject-'+str(len(ROWS)),value,'uncovered')
raw=json.dumps(BASE,separators=(',',':'))
write('unc-duplicate-root-key',None,'uncovered',raw=raw[:-1]+',"format":"jstg"}')
# Real pinned documents remain byte-identical.
provenance={}
for name in ['pos.F1Ffi-O1.json','pos.F2Lits-O1.json','pos.F4Vec-O1.json']:
    p=ROOT/'jstg2/fixtures'/name;data=p.read_bytes();assert classify(data)==('pass','-')
    target='real-'+name;(OUT/target).write_bytes(data);ROWS.append((target,'pass','-'));provenance[target]=dict(source=str(p.relative_to(ROOT)),sha256=hashlib.sha256(data).hexdigest())
(OUT/'oracle.tsv').write_text(''.join(f'{n}\t{w}\t{r}\n' for n,w,r in ROWS))
(OUT/'sources.json').write_text(json.dumps(provenance,sort_keys=True,indent=2)+'\n')
print(len(ROWS),{w:sum(r[1]==w for r in ROWS) for w in ['pass','fail','uncovered']})
