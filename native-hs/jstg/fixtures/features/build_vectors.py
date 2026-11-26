#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reconstruct only this slice's synthetic vectors, using the protected oracle.

This never changes the reference fixtures/oracle. Run check_oracle.py for the
non-writing check; this authoring tool is not used by normal qualification.
"""
import copy
import hashlib
import json
from pathlib import Path
import sys
ROOT = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(ROOT))
from jstg2 import canonical, header
from jstg2.validate import _Semantics, _Structure, validate
OUT = Path(__file__).resolve().parent
BASE = json.loads((ROOT / 'jstg2/fixtures/pos.C1Prim-O1.json').read_text())
ID = dict(entity='binding', unit='main', module='FeatureCases', name='f', ns='v')
CON = dict(entity='constructor', unit='main', module='FeatureCases', name='C', ns='d')
TY = dict(entity='tycon', unit='main', module='FeatureCases', name='T', ns='t')
FEATURES = ['bignat', 'ffi', 'prim-call', 'profiling', 'rubbish', 'ticks', 'vec']
ROWS = []
def binder(n, reps): return dict(id=dict(entity='binding', name=n, ns='v', ord=0), reps=reps)
def lit(v=None): return dict(e='lit', lit=v or dict(l='number', type='int', value='0'))
def closure(body=None): return dict(kind='closure', update='reentrant', ccs='current', free=[], args=[], body=body or lit())
def doc(body=None):
    d = copy.deepcopy(BASE)
    d.update(module=dict(unit='main', name='FeatureCases'), requires=[], externals=[], constructors=[], tycons=[],
             bindings=[dict(kind='bind', rec=False, binds=[dict(binder=dict(exported=True, id=ID, reps=['lifted']), rhs=closure(body))])])
    return d
def rhs(d): return d['bindings'][0]['binds'][0]['rhs']
def conexpr(): return dict(e='con', con=CON, args=[], arg_reps=[])
def op(): return dict(e='op', op=dict(k='primop', name='touch#'), args=[], result_reps=[])
def case(): return dict(e='case', scrut=lit(), binder=binder('c', ['int']), alt_type=dict(t='prim', rep='int'), alts=[dict(con=dict(c='default'), binders=[], rhs=lit())])
def write(name, d, want, n=0):
    raw = canonical.rendering(d).encode()
    fs = validate(raw)
    got = sum(f.rule == 'V2.5' for f in fs)
    if want == 'uncovered': n = got
    assert got == n, (name, got, fs)
    if want == 'uncovered': assert fs, name
    else:
        structural = []; _Structure(structural).document(d)
        assert not structural, (name, structural)
        assert not header.top_level(d) + header.header(d), name
    path = name + '.json'; (OUT / path).write_bytes(raw); ROWS.append((path, want, n))
def positive(name, d, features):
    d = copy.deepcopy(d); d['requires'] = sorted(features)
    sem = _Semantics(d, []); sem.run()
    assert sorted(sem.features) == sorted(features), (name, sem.features)
    write('pos-' + name, d, 'pass')
    for f in features:
        neg = copy.deepcopy(d); neg['requires'].remove(f)
        write('neg-' + name + '-missing-' + f, neg, 'fail', 1)
positive('empty', doc(), [])
for f in FEATURES:
    d = doc(); d['requires'] = [f]; write('neg-unused-' + f, d, 'fail', 1)
d = doc(); d['bindings'] = [dict(kind='string', binder=dict(exported=True, id=ID, reps=['vec:4:int32']), bytes='')]; positive('string-binder-reps', d, ['vec'])
d = doc(); d['bindings'][0]['binds'][0]['binder']['reps'] = ['vec:4:int32']; positive('top-binder-reps', d, ['vec'])
d = doc(); rhs(d)['type_reps'] = ['vec:4:int32']; positive('closure-type-reps', d, ['vec'])
d = doc(); rhs(d)['args'] = [binder('x', ['vec:4:int32'])]; positive('closure-arg-reps', d, ['vec'])
for ccs in ['singleton', 'current', 'dont-care', 'caf']:
    d = doc(); rhs(d)['ccs'] = ccs; positive('closure-ccs-' + ccs, d, ['profiling'] if ccs == 'singleton' else [])
d = doc(); d['bindings'][0]['binds'][0]['rhs'] = dict(kind='con', ccs='singleton', con=CON, args=[]); positive('con-rhs-ccs', d, ['profiling'])
for k in ['prof', 'hpc', 'breakpoint', 'source']:
    d = doc(); d['bindings'][0]['binds'][0]['rhs'] = dict(kind='con', ccs='current', con=CON, args=[], ticks=[k]); positive('con-rhs-ticks-' + k, d, ['ticks'])
    positive('tick-expr-' + k, doc(dict(e='tick', tick=k, body=lit())), ['ticks'])
positive('bignat-lit', doc(lit(dict(l='number', type='bignat', value='123456789012345678901234567890'))), ['bignat'])
positive('rubbish-lit', doc(lit(dict(l='rubbish', reps=['vec:4:int32']))), ['rubbish', 'vec'])
for what in ['function', 'data']:
    positive('label-' + what, doc(lit(dict(l='label', name='f', what=what))), ['ffi'])
for context in ['app', 'con', 'op', 'con-rhs']:
    label = dict(lit=dict(l='label', name='f', what='function'))
    body = dict(e='app', fun=ID, args=[]) if context == 'app' else conexpr() if context == 'con' else op()
    body['args'] = [label]; d = doc(body)
    if context == 'con-rhs': d['bindings'][0]['binds'][0]['rhs'] = dict(kind='con', ccs='current', con=CON, args=[label])
    positive('arg-lit-' + context, d, ['ffi'])
for target in ['static', 'dynamic']:
    body = op(); body['op'] = dict(k='foreign', target=target, conv='ccall', safety='safe')
    if target == 'static': body['op'].update(label='f', is_function=True)
    positive('foreign-' + target, doc(body), ['ffi'])
body = op(); body['op'] = dict(k='primcall', label='f', unit='u'); positive('primcall', doc(body), ['prim-call'])
body = op(); body['result_reps'] = ['vec:4:int32']; positive('op-result-reps', doc(body), ['vec'])
body = conexpr(); body['arg_reps'] = [['vec:4:int32']]; positive('con-arg-reps-even-V6.2-refused', doc(body), ['vec'])
body = case(); body['scrut'] = lit(dict(l='rubbish', reps=[])); positive('case-scrut', doc(body), ['rubbish'])
body = case(); body['binder']['reps'] = ['vec:4:int32']; positive('case-binder', doc(body), ['vec'])
body = case(); body['alt_type']['rep'] = 'vec:4:int32'; positive('case-alt-type', doc(body), ['vec'])
body = case(); body['alts'][0]['con'] = dict(c='lit', lit=dict(l='number', type='bignat', value='1')); positive('alt-literal', doc(body), ['bignat'])
body = case(); body['alts'][0].update(con=dict(c='data', con=CON), binders=[binder('a', ['vec:4:int32'])]); positive('alt-binder', doc(body), ['vec'])
body = case(); body['alts'][0]['rhs'] = dict(e='tick', tick='source', body=lit()); positive('alt-rhs', doc(body), ['ticks'])
for e in ['let', 'let-no-escape']:
    for rec in [False, True]:
        for site in ['binder', 'rhs', 'body']:
            body = dict(e=e, rec=rec, binds=[dict(binder=binder('l', ['lifted']), rhs=closure())], body=lit())
            if site == 'binder': body['binds'][0]['binder']['reps'] = ['vec:4:int32']; fs = ['vec']
            elif site == 'rhs': body['binds'][0]['rhs']['body'] = lit(dict(l='label', name='f', what='data')); fs = ['ffi']
            else: body['body'] = lit(dict(l='rubbish', reps=[])); fs = ['rubbish']
            positive(e + '-' + str(rec).lower() + '-' + site, doc(body), fs)
d = doc(); d['constructors'] = [dict(id=CON, rep_arity=1, tag=1, tycon=TY, field_reps=['vec:4:int32'])]; d['tycons'] = [dict(id=TY, constructors=[dict(id=CON, tag=1)])]; positive('constructor-field-reps', d, ['vec'])
d = doc(); d['externals'] = [dict(id=dict(ID, module='Other'), arity=0, lf='function', details='foreign', reps=['vec:0:double'])]; positive('external-reps', d, ['vec'])
d = doc(); d['externals'] = [dict(id=dict(ID, module='Other'), arity=0, lf='function', details='foreign')]; positive('external-details-foreign-not-ffi', d, [])
body = op(); body['op']['name'] = 'foreign_primcall_vec:4:int32'; positive('primop-name-not-feature', doc(body), [])
positive('string-bytes-not-feature', doc(lit(dict(l='string', bytes='7665633a343a696e743332'))), [])
for r in ['vec:0:int8', 'vec:1:float', 'vec:2147483648:double']:
    d = doc(); rhs(d)['type_reps'] = [r]; positive('rep-boundary-' + r.replace(':', '-'), d, ['vec'])
# All seven together, repeated occurrences, and scalar literal boundaries.
body = op(); body['op'] = dict(k='primcall', label='f', unit='u')
body['args'] = [dict(lit=dict(l='number', type='bignat', value='0')),
                dict(lit=dict(l='rubbish', reps=['vec:4:int32'])),
                dict(lit=dict(l='label', name='f', what='data'))]
d = doc(dict(e='tick', tick='prof', body=body)); rhs(d)['ccs'] = 'singleton'
positive('all-seven', d, FEATURES)
d = doc(dict(e='tick', tick='source', body=dict(e='tick', tick='prof', body=lit())))
positive('repeated-one-feature', d, ['ticks'])
for v in [dict(l='char', value='0'), dict(l='float', bits='00000000'),
          dict(l='double', bits='0000000000000000'), dict(l='null-addr')]:
    positive('scalar-literal-' + v['l'], doc(lit(v)), [])
provenance = {}
for name in ['pos.F1Ffi-O1.json', 'pos.F2Lits-O1.json', 'pos.F3PrimCall-O1.json', 'pos.F4Vec-O1.json']:
    path = ROOT / 'jstg2/fixtures' / name; raw = path.read_bytes(); d = json.loads(raw)
    assert not validate(raw)
    target = 'real-' + name; (OUT / target).write_bytes(raw); ROWS.append((target, 'pass', 0))
    provenance[target] = dict(source=str(path.relative_to(ROOT)), sha256=hashlib.sha256(raw).hexdigest(), requires=d['requires'])
    for f in d['requires']:
        neg = copy.deepcopy(d); neg['requires'].remove(f); write('neg-real-' + name[:-5] + '-missing-' + f, neg, 'fail', 1)
def malformed(name, d): write('unc-' + name, d, 'uncovered')
d = doc(); del d['bindings']; malformed('missing-bindings', d)
for key, val in [('body', {'e':'unknown'}), ('kind','unknown'), ('ccs','unknown')]:
    d = doc(); rhs(d)[key] = val; malformed('unknown-' + key, d)
malformed('unknown-literal', doc(lit(dict(l='unknown'))))
for name, operation in [('unknown-op', dict(k='unknown')), ('foreign-missing-shape', dict(k='foreign'))]:
    body = op(); body['op'] = operation; malformed(name, doc(body))
for name, reps in [('vec-leading-zero', ['vec:04:int32']), ('vec-unsupported-element', ['vec:4:addr']), ('rep-nonstring', [True]), ('reps-nonarray', {})]:
    d = doc(); rhs(d)['type_reps'] = reps; malformed(name, d)
for name, req in [('unknown', ['unknown']), ('duplicate', ['vec','vec']), ('unsorted', ['vec','ffi'])]:
    d = doc(); d['requires'] = req; malformed(name + '-requires', d)
body = case(); body['alt_type'] = dict(t='unknown'); malformed('unknown-alt-type', doc(body))
body = case(); body['alts'][0]['con'] = dict(c='unknown'); malformed('unknown-alt-con', doc(body))
malformed('unknown-tick-kind', doc(dict(e='tick', tick='unknown', body=lit())))
d = doc(); d['bindings'][0]['binds'][0]['rhs'] = dict(kind='con', ccs='current', con=CON, args=[], ticks=[]); malformed('empty-con-ticks', d)
(OUT / 'oracle.tsv').write_text(''.join(f'{n}\t{w}\t{c}\n' for n,w,c in ROWS))
(OUT / 'sources.json').write_text(json.dumps(provenance, sort_keys=True, indent=2) + '\n')
print(len(ROWS), {w:sum(r[1]==w for r in ROWS) for w in ['pass','fail','uncovered']})
