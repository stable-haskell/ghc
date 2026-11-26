#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Authoring-only reconstruction of this owned V7.2 corpus; no protected edits.
Use check_oracle.py for ordinary non-writing verification.
"""
import copy
import hashlib
import json
from pathlib import Path
import sys
ROOT = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(ROOT))
from jstg2 import canonical, header
from jstg2.validate import RANGES, _Structure, validate
OUT = Path(__file__).resolve().parent
BASE = json.loads((ROOT / 'jstg2/fixtures/pos.C1Prim-O1.json').read_text())
ID = dict(entity='binding', unit='main', module='LiteralCases', name='f', ns='v')
CON = dict(entity='constructor', unit='main', module='LiteralCases', name='C', ns='d')
ROWS = []
def number(ty, val): return dict(l='number', type=ty, value=str(val))
def lit(v=None): return dict(e='lit', lit=v if v is not None else number('int', 0))
def binder(n): return dict(id=dict(entity='binding', name=n, ns='v', ord=0), reps=['lifted'])
def closure(body=None): return dict(kind='closure', ccs='current', update='reentrant', args=[], free=[], body=body or lit())
def doc(body=None):
    d = copy.deepcopy(BASE)
    d.update(module=dict(unit='main', name='LiteralCases'), requires=[], externals=[], constructors=[], tycons=[],
             bindings=[dict(kind='bind', rec=False, binds=[dict(binder=dict(exported=True, id=ID, reps=['lifted']), rhs=closure(body))])])
    return d
def rhs(d): return d['bindings'][0]['binds'][0]['rhs']
def write(name, d, want, n=0):
    raw = canonical.rendering(d).encode(); findings = validate(raw)
    got = sum(f.rule == 'V7.2' for f in findings)
    if want == 'uncovered':
        assert findings, name; n = got
    else:
        shape = []; _Structure(shape).document(d)
        assert not shape, (name, shape)
        assert not header.top_level(d) + header.header(d), name
        assert got == n, (name, got, findings)
    path = name + '.json'; (OUT / path).write_bytes(raw); ROWS.append((path, want, n))
def valcase(name, value, want='pass', n=0, features=()):
    d = doc(lit(value)); d['requires'] = sorted(features); write(name, d, want, n)
# Every protected signedness/width, exact inclusive bounds and adjacent values.
for ty, (lo, hi) in RANGES.items():
    for label, val in [('min',lo),('max',hi),('zero',0)]: valcase('pos-' + ty + '-' + label, number(ty,val))
    for label, val in [('below',lo-1),('above',hi+1)]: valcase('neg-' + ty + '-' + label, number(ty,val), 'fail', 1)
# Length guards, including a negative sign excluded from the number count.
for name, val in [('positive20','9'*20),('negative20','-'+'9'*20),('positive21','9'*21),('negative21','-'+'9'*21),('long','9'*10000),('negative-long','-'+'9'*10000)]:
    valcase('neg-number-' + name, number('int',val), 'fail',1)
# Char is code-point bounded. Surrogates are deliberately admitted by reference.
for n in [0,1,0xd7ff,0xd800,0xdfff,0xe000,0x10ffff]: valcase('pos-char-' + str(n), dict(l='char',value=str(n)))
for n in [0x110000,9999999,10000000]: valcase('neg-char-' + str(n), dict(l='char',value=str(n)), 'fail',1)
valcase('neg-char-long',dict(l='char',value='9'*10000),'fail',1)
# V7.2 imposes no bignat sign/size limit and adds no rubbish/label features.
for name, value in [('zero','0'),('negative','-1'),('long','9'*10000),('negative-long','-'+'9'*10000)]:
    valcase('pos-bignat-' + name,number('bignat',value),features=['bignat'])
for value in [dict(l='string',bytes=''),dict(l='string',bytes='00ff'),dict(l='float',bits='7f800000'),dict(l='float',bits='7fc00001'),dict(l='double',bits='fff0000000000000'),dict(l='double',bits='7ff8000000000001'),dict(l='null-addr'),dict(l='rubbish',reps=[]),dict(l='label',name='',what='function'),dict(l='label',name='f',what='data')]:
    name=value['l']+'-'+str(len(ROWS)); fs=['rubbish'] if value['l']=='rubbish' else ['ffi'] if value['l']=='label' else []
    valcase('pos-other-'+name,value,features=fs)
# Every literal callsite, nested traversal and multiple findings.
bad=number('word8',256)
for context in ['app','con','op','con-rhs']:
    for good in [True,False]:
        arg=dict(lit=number('word8',255) if good else bad)
        if context=='app': body=dict(e='app',fun=ID,args=[arg])
        elif context=='con': body=dict(e='con',con=CON,args=[arg],arg_reps=[])
        else: body=dict(e='op',op=dict(k='primop',name='touch#'),args=[arg],result_reps=[])
        d=doc(body)
        if context=='con-rhs':d['bindings'][0]['binds'][0]['rhs']=dict(kind='con',ccs='current',con=CON,args=[arg])
        write(('pos-' if good else 'neg-')+'arg-'+context,d,'pass' if good else 'fail',0 if good else 1)
def case(): return dict(e='case',scrut=lit(),binder=binder('c'),alt_type=dict(t='prim',rep='int'),alts=[dict(con=dict(c='default'),binders=[],rhs=lit())])
for site in ['scrut','alt-literal','alt-rhs']:
    for good in [True,False]:
        body=case();v=number('int8',127 if good else 128)
        if site=='scrut':body['scrut']=lit(v)
        elif site=='alt-literal':body['alts'][0]['con']=dict(c='lit',lit=v)
        else:body['alts'][0]['rhs']=lit(v)
        write(('pos-' if good else 'neg-')+'case-'+site,doc(body),'pass' if good else 'fail',0 if good else 1)
for e in ['let','let-no-escape']:
    for rec in [False,True]:
        for site in ['rhs','body','con-rhs']:
            body=dict(e=e,rec=rec,binds=[dict(binder=binder('x'),rhs=closure())],body=lit())
            if site=='rhs':body['binds'][0]['rhs']['body']=lit(bad)
            elif site=='body':body['body']=lit(bad)
            else:body['binds'][0]['rhs']=dict(kind='con',ccs='current',con=CON,args=[dict(lit=bad)])
            write('neg-'+e+'-'+str(rec).lower()+'-'+site,doc(body),'fail',1)
write('neg-tick-body',doc(dict(e='tick',tick='source',body=lit(bad))),'fail',1)
# Positive controls reject an always-fail implementation for nested paths.
for e in ['let','let-no-escape']:
    for rec in [False,True]:
        for site in ['rhs','body','con-rhs']:
            body=dict(e=e,rec=rec,binds=[dict(binder=binder('x'),rhs=closure())],body=lit())
            good=number('word8',255)
            if site=='rhs':body['binds'][0]['rhs']['body']=lit(good)
            elif site=='body':body['body']=lit(good)
            else:body['binds'][0]['rhs']=dict(kind='con',ccs='current',con=CON,args=[dict(lit=good)])
            write('pos-'+e+'-'+str(rec).lower()+'-'+site,doc(body),'pass')
write('pos-tick-body',doc(dict(e='tick',tick='source',body=lit(number('word8',255)))),'pass')

body=case();body['scrut']=lit(bad);body['alts'][0].update(con=dict(c='lit',lit=bad),rhs=lit(bad));write('neg-three-sites',doc(body),'fail',3)
# Ordinary strings containing numbers/feature words must not be reinterpreted.
d=doc();d['bindings']=[dict(kind='string',binder=dict(exported=True,id=ID,reps=['addr']),bytes='3939393939393939393939393939393939393939393939')];write('pos-string-item-not-number',d,'pass')
# Schema/header prerequisites are explicit, not silently repaired.
for name, value in [('negative-zero',number('int','-0')),('leading-zero',number('int','01')),('plus',number('int','+1')),('empty',number('int','')),('double-minus',number('int','--1')),('space',number('int',' 1')),('unicode-digit',number('int','١')),('unknown-type',number('integer','1')),('nonstring',dict(l='number',type='int',value=1)),('char-negative',dict(l='char',value='-1')),('char-leading-zero',dict(l='char',value='01')),('unknown-literal',dict(l='unknown'))]:
    write('unc-'+name,doc(lit(value)),'uncovered')
d=doc();rhs(d)['body']=dict(e='unknown');write('unc-unknown-expr',d,'uncovered')
d=doc();rhs(d)['kind']='unknown';write('unc-unknown-rhs',d,'uncovered')
d=doc();rhs(d)['body']=case();rhs(d)['body']['alts'][0]['con']=dict(c='unknown');write('unc-unknown-alt',d,'uncovered')
d=doc();del d['bindings'];write('unc-missing-bindings',d,'uncovered')
provenance={}
for name in ['pos.F2Lits-O1.json','pos.F1Ffi-O1.json']:
    src=ROOT/'jstg2/fixtures'/name;raw=src.read_bytes();assert not validate(raw)
    target='real-'+name;(OUT/target).write_bytes(raw);ROWS.append((target,'pass',0));provenance[target]=dict(source=str(src.relative_to(ROOT)),sha256=hashlib.sha256(raw).hexdigest())
# Mutate one actual number/char occurrence of the real literal capture in place.
original=json.loads((ROOT/'jstg2/fixtures/pos.F2Lits-O1.json').read_bytes())
def replace_first(value,predicate,new):
    if isinstance(value,dict):
        if predicate(value):value.clear();value.update(new);return True
        for sub in value.values():
            if replace_first(sub,predicate,new):return True
    if isinstance(value,list):
        for sub in value:
            if replace_first(sub,predicate,new):return True
    return False
for name,new in [('int8-max',number('int8',127)),('int8-above',number('int8',128)),('word64-max',number('word64',2**64-1)),('word64-above',number('word64',2**64)),('char-max',dict(l='char',value=str(0x10ffff))),('char-above',dict(l='char',value=str(0x110000)))]:
    d=copy.deepcopy(original);assert replace_first(d,lambda o:o.get('l') in ['number','char'],new)
    fail=name.endswith('above');write(('neg-' if fail else 'pos-')+'real-F2-'+name,d,'fail' if fail else 'pass',1 if fail else 0)
(OUT/'oracle.tsv').write_text(''.join(f'{n}\t{w}\t{c}\n' for n,w,c in ROWS))
(OUT/'sources.json').write_text(json.dumps(provenance,sort_keys=True,indent=2)+'\n')
print(len(ROWS),{w:sum(r[1]==w for r in ROWS) for w in ['pass','fail','uncovered']})
