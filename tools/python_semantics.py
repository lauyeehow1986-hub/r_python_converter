"""Small Python programs whose results pyport and pyrt have to reproduce.

Each program defines f(), which returns a string. This script runs them with
CPython and stores the results that packages/pyport/tests/testthat/
test-semantics.R compares against. After changing PROGRAMS, run it from the
repository root:

    python -I tools/python_semantics.py

-I keeps the packages and settings of the user out: they can change `ssl`.
"""

import json
import os
import sys
import types
import zoneinfo
from pathlib import Path

PROGRAMS = {
    'late_closure_loop': '''\
def f():
    fs=[]
    for i in range(3):
        fs.append(lambda i=i: i)
    return repr([g() for g in fs])
''',
    'mutable_default': '''\
def g(x, acc=[]):
    acc.append(x)
    return acc
def f():
    g(1); g(2)
    return repr(g(3))
''',
    'default_eval_at_def': '''\
n=1
def g(x=n):
    return x
def f():
    global n
    n=5
    return repr(g())
''',
    'partial_match_error': '''\
def g(value=1):
    return value
def f():
    try:
        return repr(g(val=3))
    except TypeError:
        return 'TypeError'
''',
    'arg_eval_order': '''\
log=[]
def t(x):
    log.append(x)
    return x
def g(a,b):
    return b+a
def f():
    g(t(1),t(2))
    return repr(log)
''',
    'unused_arg_effect': '''\
log=[]
def t(x):
    log.append(x)
    return x
def g(a):
    return 0
def f():
    g(t(1))
    return repr(log)
''',
    'lazy_arg_mutation': '''\
def g(a, xs):
    xs.append(9)
    return a
def f():
    xs=[1]
    return repr(g(len(xs), xs))
''',
    'int_overflow': '''\
def f():
    return repr(2147483647+1) + repr(2**64) + repr(46341*46341)
''',
    'big_mul_mod': '''\
def f():
    h=1469598103934665603
    for c in 'hello':
        h=((h^ord(c))*1099511628211)%(2**64)
    return repr(h)
''',
    'int_str': '''\
def f():
    x=2
    return str(x)+str(4/2)+str(7//2)+str(2.0**3)
''',
    'float_repr': '''\
def f():
    return repr([0.1+0.2,1e16,1e22,1e-5,123456789.123,1/3])
''',
    'dict_order': '''\
def f():
    d={'b':1,'a':2}
    d['c']=3
    del d['b']
    d['b']=4
    return repr(d)
''',
    'dict_none': '''\
def f():
    d={'a':None}
    d['b']=None
    return repr((d, 'b' in d, d.get('b','x'), len(d)))
''',
    'list_none': '''\
def f():
    a=[None,1,None]
    a[1]=None
    a.append(None)
    return repr((a,len(a)))
''',
    'str_methods': '''\
def f():
    s=' Hello, World '
    return repr([s.strip().lower(), s.split(','), s.strip().partition(','), 'a-b-c'.rsplit('-',1), 'x'.zfill(4), 'abc'.center(9,'*'), 'Ab'.swapcase(), 'a b'.title(), s.strip().find('W')])
''',
    'str_format': '''\
def f():
    return '{:>8.2f}|{:<5}|{:,}|{:08b}|{!r}|{a}'.format(3.14159,'ab',1234567,37,'q',a=1)
''',
    'percent_fmt': '''\
def f():
    return '%s-%05d-%.3f-%x-%%' % ('a',42,2.5,255)
''',
    'fstr': '''\
def f():
    x=3.14159; n=10; w=8
    return f'{x:.2f} {n:>{w}} {n=} {x!r} {n:#x} {x:e}'
''',
    'slice_assign': '''\
def f():
    a=list(range(10))
    a[2:5]=[99]
    a[::3]=[0]*len(a[::3])
    del a[1:3]
    return repr(a)
''',
    'exc_chain': '''\
def f():
    out=[]
    try:
        try:
            int('x')
        except ValueError as e:
            raise KeyError('k') from e
        finally:
            out.append('fin')
    except KeyError as e:
        out.append(type(e.__cause__).__name__)
        out.append(str(e))
    return repr(out)
''',
    'finally_return': '''\
def g():
    for i in range(5):
        try:
            if i==2: return i
        finally:
            pass
    return -1
def f():
    return repr(g())
''',
    'continue_try': '''\
def f():
    out=[]
    for i in range(4):
        try:
            if i%2: continue
            out.append(i)
        except ValueError:
            break
    return repr(out)
''',
    'gen_send': '''\
def g():
    t=0
    while True:
        x=yield t
        if x is None: return
        t+=x
def f():
    c=g(); next(c)
    return repr([c.send(1),c.send(5)])
''',
    'gen_try_finally': '''\
def g(out):
    try:
        yield 1
        yield 2
    finally:
        out.append('closed')
def f():
    out=[]
    for x in g(out):
        out.append(x)
    return repr(out)
''',
    'gen_try_except': '''\
def g():
    for s in ['1','x','3']:
        try:
            v=int(s)
        except ValueError:
            yield -1
        else:
            yield v
def f():
    return repr(list(g()))
''',
    'gen_with': '''\
class C:
    def __enter__(self): return 7
    def __exit__(self,*a): return False
def g():
    with C() as c:
        yield c
def f():
    return repr(list(g()))
''',
    'class_features': '''\
class A:
    k=0
    def __init__(self,x): self.x=x; A.k+=1
    def __eq__(self,o): return self.x==o.x
    def __hash__(self): return hash(self.x)
    def __repr__(self): return f'A({self.x})'
    def __lt__(self,o): return self.x<o.x
def f():
    return repr((sorted([A(3),A(1)]), A(1)==A(1), len({A(1),A(1)}), A.k))
''',
    'slots_property': '''\
class A:
    def __init__(self): self._v=1
    @property
    def v(self): return self._v
    @v.setter
    def v(self,x): self._v=x*2
def f():
    a=A(); a.v=5
    return repr(a.v)
''',
    'getattr_dyn': '''\
class A:
    def __getattr__(self,n): return 'dyn_'+n
def f():
    return repr((A().foo, getattr(A(),'bar'), hasattr(3,'zzz')))
''',
    'isinstance_builtin': '''\
def f():
    return repr([isinstance(1,int),isinstance(True,int),isinstance('a',str),isinstance([],list),isinstance(1.0,(int,float)),type(1).__name__,type('a') is str])
''',
    'list_mul_alias': '''\
def f():
    a=[[0]*2]*2
    a[0][0]=1
    return repr(a)
''',
    'aug_alias': '''\
def f():
    a=[1]; b=a
    b+=[2]
    return repr(a)
''',
    'tuple_cmp': '''\
def f():
    return repr([(1,2)<(1,3), [1]<[1,0], max([(1,'b'),(1,'a')]), sorted(['b','B','a'])])
''',
    'bytes_ops': "def f():\n    b=b'abc'\n    return repr((b[0], b[1:], b+b'd', b.decode(), '\xe9'.encode('utf-8'), b.hex()))",
    'unicode': "def f():\n    s='h\xe9llo\U0001f600'\n    return repr((len(s), s[-1], s.upper(), ord(s[1]), s[::-1]))",
    'set_ops': '''\
def f():
    a={1,2,3}; b={2,3,4}
    return repr((sorted(a&b),sorted(a|b),sorted(a^b),sorted(a-b),a<=b))
''',
    'walrus_comp': '''\
def f():
    return repr([y for x in range(6) if (y:=x*x)>4])
''',
    'comp_scope': '''\
def f():
    x=10
    l=[x for x in range(3)]
    return repr((x,l))
''',
    'comp_lambda': '''\
def f():
    return repr([g() for g in [lambda: i for i in range(3)]])
''',
    'nested_comp': '''\
def f():
    m=[[1,2],[3,4]]
    return repr([[r[i] for r in m] for i in range(2)])
''',
    'global_state': '''\
cnt=0
def inc():
    global cnt
    cnt+=1
def f():
    inc(); inc()
    return repr(cnt)
''',
    'nonlocal': '''\
def f():
    c=0
    def inc():
        nonlocal c
        c+=1
        return c
    inc()
    return repr(inc())
''',
    'starargs': '''\
def g(a,*b,c=3,**d): return (a,b,c,d)
def f():
    return repr(g(1,2,3,c=4,z=5)) + repr(g(*[1,2],**{'q':1}))
''',
    'too_many_args': '''\
def g(a): return a
def f():
    try:
        g(1,2)
    except TypeError:
        return 'TypeError'
    return 'none'
''',
    'missing_arg': '''\
def g(a,b): return a
def f():
    try:
        g(1)
    except TypeError:
        return 'TypeError'
    return 'none'
''',
    'unbound_attr': '''\
def f():
    try:
        (1).foo
    except AttributeError:
        return 'AttributeError'
''',
    'undefined_name': '''\
def f():
    try:
        return zzz_undefined
    except NameError:
        return 'NameError'
''',
    'r_name_collision': '''\
def f():
    c=[1,2]; t=3; T=4; F=5; list_=6
    return repr((c,t,T,F))
''',
    'py_name_is_r_fn': '''\
def f():
    try:
        return repr(mean)
    except NameError:
        return 'NameError'
''',
    'match': '''\
def g(x):
    match x:
        case {'t':'a','v':v}: return v
        case [1,*r]: return r
        case int(): return 'int'
        case _: return 'other'
def f():
    return repr([g({'t':'a','v':2}),g([1,2,3]),g(5),g('s')])
''',
    're_named': "import re\ndef f():\n    m=re.match(r'(?P<y>\\d{4})-(?P<m>\\d\\d)','2024-05-01')\n    return repr((m.group('y'),m.groupdict(),m.span(),re.sub(r'(\\w)(\\w)',r'\\2\\1','abcd')))",
    're_sub_fn': "import re\ndef f():\n    return repr((re.sub(r'\\d+',lambda m:str(int(m.group())*2),'a1b22'),[m.start() for m in re.finditer('a','banana')],re.split(r'(,)','a,b')))",
    'json': 'import json\ndef f():\n    return json.dumps({\'b\':[1,2.5,None,True],\'a\':\'\xe9"\'},sort_keys=True)+repr(json.loads(\'{"x":[1,2,{"y":null}]}\'))',
    'json_indent': '''\
import json
def f():
    return json.dumps({'a':[1,2],'b':{}},indent=2)
''',
    'collections': '''\
from collections import Counter,defaultdict,OrderedDict,deque,namedtuple
def f():
    P=namedtuple('P','x y')
    d=defaultdict(list); d['a'].append(1)
    q=deque([1,2,3],maxlen=3); q.append(4)
    return repr((Counter('abca').most_common(1),dict(d),list(q),P(1,2),P(1,2)._replace(x=5)))
''',
    'itertools': '''\
import itertools as it
def f():
    return repr((list(it.combinations('abc',2)),list(it.accumulate([1,2,3])),[(k,list(g)) for k,g in it.groupby('aabb')],list(it.zip_longest([1],[2,3],fillvalue=0))))
''',
    'datetime': '''\
from datetime import datetime,timedelta
def f():
    d=datetime(2024,2,28,23,0)+timedelta(hours=26)
    return d.isoformat()+d.strftime('%Y/%m/%d %H:%M')+str(d.weekday())+str((d-datetime(2024,1,1)).days)
''',
    'dataclass': '''\
from dataclasses import dataclass,field
@dataclass(order=True)
class P:
    x:int
    y:list=field(default_factory=list)
def f():
    a=P(1);b=P(1);a.y.append(1)
    return repr((a,b,a==b,P(1)<P(2)))
''',
    'enum': '''\
from enum import Enum
class C(Enum):
    R=1
    G=2
def f():
    return repr((C.R.name,C(2).name,[c.value for c in C],C.R is C['R'],C.R))
''',
    'functools': '''\
import functools
@functools.lru_cache(maxsize=None)
def fib(n): return n if n<2 else fib(n-1)+fib(n-2)
def f():
    return repr((fib(60),functools.reduce(lambda a,b:a*b,[1,2,3,4])))
''',
    'random': '''\
import random
def f():
    r=random.Random(42)
    return repr((r.random(),r.randint(1,100),r.sample(range(50),3),r.gauss(0,1),r.choice('abc')))
''',
    'math': '''\
import math
def f():
    return repr((math.factorial(25),math.gcd(12,18),math.comb(50,25),math.isclose(.1+.2,.3),math.floor(-1.5)))
''',
    'round_bankers': '''\
def f():
    return repr([round(0.5),round(1.5),round(2.675,2),round(1234,-2),round(-2.5)])
''',
    'divmod_float': '''\
def f():
    return repr((divmod(-7,2),divmod(7.5,-2),-7%3,7%-3,-7.5//2))
''',
    'int_methods': "def f():\n    return repr(((255).bit_length(),(1024).to_bytes(2,'big'),int.from_bytes(b'\\x01\\x00','big'),(0.5).is_integer(),bin(10),hex(255)))",
    'sort_stable_key': '''\
def f():
    a=[('b',2),('a',2),('c',1)]
    a.sort(key=lambda t:t[1],reverse=True)
    return repr(a)
''',
    'string_iter_join': '''\
def f():
    return repr((''.join(reversed('abc')),','.join(map(str,[1,2,3])),list(zip('ab',[1,2])),list(enumerate('ab',1)),any([0,1]),all([])))
''',
    'chained_cmp_none': '''\
def f():
    a=None
    return repr((a is None, a==None, 1<2<3, not a, a or 5))
''',
    'del_var': '''\
def f():
    x=1
    del x
    try:
        return repr(x)
    except NameError:
        return 'NameError'
''',
    'assert_stmt': '''\
def f():
    try:
        assert 1==2,'bad'
    except AssertionError as e:
        return str(e)
''',
    'custom_exc': '''\
class E(ValueError):
    def __init__(self,m,c):
        super().__init__(m); self.c=c
def f():
    try: raise E('m',3)
    except ValueError as e: return repr((e.c,str(e),e.args))
''',
    'ctx_suppress': '''\
class C:
    def __enter__(self): return self
    def __exit__(self,t,v,tb): return t is KeyError
def f():
    with C():
        raise KeyError('x')
    return 'ok'
''',
    'os_path': '''\
import os
def f():
    return repr((os.path.splitext('a/b.txt'),os.path.basename('a/b.txt')))
''',
    'io_stringio': '''\
import io
def f():
    b=io.StringIO(); b.write('hi')
    return b.getvalue()
''',
    'numpy_free_matrix': '''\
def f():
    n=5
    m=[[ (i*j)%7 for j in range(n)] for i in range(n)]
    return repr(sum(m[i][j]*m[j][i] for i in range(n) for j in range(n)))
''',
    'try_assign': '''\
def f():
    x=1
    try:
        x=2
        y=int('z')
    except ValueError as e:
        x=x+10
        z=str(e)
    return repr((x,z))
''',
    'isinst': '''\
def f():
    return repr([isinstance(1,int),isinstance('a',(str,int)),isinstance([],list),isinstance(True,int),type(1) is int,type('a')==str,type(1.0).__name__])
''',
    'user_exc': '''\
class E(Exception):
    pass
class G(E):
    def __init__(self,m,c=3):
        super().__init__(m)
        self.c=c
def f():
    r=[]
    try:
        raise G('m',c=5)
    except E as e:
        r.append((str(e),e.c,type(e).__name__,e.args))
    try:
        raise ValueError('a',2)
    except (KeyError,ValueError) as e:
        r.append(e.args)
    return repr(r)
''',
    'obj_base': '''\
class A(object):
    list=5
    name='n'
    def g(self): return list((1,2))
    def h(self): return self.list
def f():
    a=A()
    return repr((a.g(),a.h(),A.name,A.__name__))
''',
    'aug_once': '''\
n=[0]
def k():
    n[0]+=1
    return 'a'
def f():
    d={'a':1}
    d[k()]+=5
    return repr((d,n))
''',
    'flow': '''\
def g(m,log):
    for i in range(5):
        try:
            if m=='r' and i==2: return ('ret',i)
            if m=='b' and i==3: break
            if i==1: continue
            log.append(i)
        finally:
            log.append('f')
    else:
        log.append('else')
    return 'end'
def f():
    o=[]
    for m in 'rbx':
        l=[]; o.append((g(m,l),l))
    return repr(o)
''',
    'fin_return': '''\
def g():
    try:
        return 1
    finally:
        return 2
def h():
    while True:
        try:
            raise ValueError('x')
        finally:
            break
    return 'swallowed'
def f(): return repr((g(),h()))
''',
    'with_flow': '''\
class C:
    def __init__(s,l): s.l=l
    def __enter__(s): s.l.append('in'); return 7
    def __exit__(s,t,v,b): s.l.append(None if t is None else t.__name__); return False
def g(l):
    for i in range(3):
        with C(l) as x:
            if i==0: continue
            return x+i
def f():
    l=[]; r=g(l)
    try:
        with C(l): raise KeyError('k')
    except KeyError as e: r=(r,repr(e))
    return repr((r,l))
''',
    'none_plus': '''\
def f():
    r=[]
    for g in (lambda: None+1, lambda: 'a'+1, lambda: [1]+(2,), lambda: 'a'<1, lambda: 1<None, lambda: -'a', lambda: len(5)):
        try: r.append(g())
        except TypeError as e: r.append(str(e))
    return repr(r)
''',
    'gen_flow': '''\
def g(l):
    for i in range(4):
        try:
            if i==1: continue
            x=yield i
            if x=='stop': return 'r'
        except KeyError as e:
            l.append('ke')
            yield 'handled'
        else:
            l.append('else')
        finally:
            l.append('fin%d'%i)
def h(l):
    r=yield from g(l)
    l.append(r)
def f():
    l=[]; a=h(l); o=[next(a)]
    o.append(a.throw(KeyError('q')))
    o.append(next(a))
    try: a.send('stop')
    except StopIteration: o.append('si')
    b=g(l); next(b); b.close()
    return repr((o,l))
''',
    'gen_match_with': '''\
class C:
    def __enter__(s): return 1
    def __exit__(s,*a): return a[0] is KeyError
def g(xs):
    for x in xs:
        match x:
            case [a,*r]: yield (a,r)
            case {'k':v,**o}: yield (v,o)
            case int(): yield 'int'
            case _:
                with C() as c:
                    yield c
                    raise KeyError('z')
    yield 'end'
def f(): return repr(list(g([[1,2,3],{'k':1,'j':2},5,'s'])))
''',
    'walrus': '''\
def f():
    xs=[1,5,3]
    a=any((m:=x)>4 for x in xs)
    y=[z:=q for q in xs]
    if (n:=len(xs))>2: n+=1
    return repr((a,m,z,n,y))
''',
    'shadow_helpers': '''\
def list(x): return ('mylist',x)
def c(*a): return a
def f(length=3):
    get=1; assign=2
    r=[i for i in range(length)]
    return repr((list(1),c(1,*r),[1,2],{'a':1},get,assign))
''',
    'callable_inst': '''\
class M:
    def __call__(self,x): return x*2
def ap(c,x): return c(x)
def f():
    m=M(); return repr((m(3),ap(m,4),ap(lambda v:v+1,1),{'a':m}['a'](5)))
''',
    'mangle': '''\
class A:
    def __init__(self): self.__x=1
    def a(self): return self.__x
class B(A):
    def __init__(self):
        super().__init__(); self.__x=2
    def b(self): return self.__x
def f():
    o=B(); return repr((o.a(),o.b()))
''',
    'nested_class': '''\
class A:
    X=1
    class B:
        Y=2
    Z=[i for i in range(3)]
    a,b=1,None
    if X: q='yes'
    @property
    def p(self): return self._p
    @p.setter
    def p(self,v): self._p=v+1
def f():
    o=A(); o.p=4
    return repr((A.B.Y,A.Z,A.a,A.b,A.q,o.p,hasattr(A,'X')))
''',
    'decor': '''\
def d(k):
    def w(fn):
        def i(*a,**kw): return (k,fn(*a,**kw))
        return i
    return w
@d('x')
@d('y')
def g(a,b=2,*c,z=1,**k): return (a,b,c,z,k)
def f(): return repr((g(1),g(1,3,4,z=5,q=6)))
''',
    'unicode_esc': "def f(): return 'caf\\u00e9 \\U0001f600 \\x1b[0m'.replace('\\x1b','E')",
    'star_import': '''\
from math import *
def f(): return repr((floor(2.5),sqrt(16.0)))
''',
    'in_sets': '''\
def f():
    a={1,2}; b=a; b|={3}
    d={'a':1}; e=d; e|={'b':2}
    t=(1,); u=t; u+=(2,)
    s=[1]; q=s; q*=2
    return repr((a,d,t,u,s))
''',
    'methods_unbound': "def f(): return repr((list(map(str.upper,['a','b'])),dict.fromkeys('ab',0),int.from_bytes(b'\\x01\\x00','big'),sorted(['B','a','C'],key=str.lower),max([3,1],default=None),max([],default=None)))",
    'bare_raise': '''\
def f():
    try:
        try: raise ValueError('a')
        except ValueError:
            try: int('q')
            except ValueError: pass
            raise
    except ValueError as e: return repr(e)
''',
    'kwdefault_eval': '''\
x=1
def g(a=x,*,b=[]):
    b.append(a); return b
x=2
def f(): g(); return repr(g())
''',
    'while_gen': '''\
def f():
    def g():
        i=0
        while True:
            i+=1
            if i%2: continue
            if i>6: break
            for j in range(3):
                if j==1: break
            yield i,j
    return repr(list(g()))
''',
    'fn_loop_deep': '''\
def f():
    t=0
    for i in range(300):
        try:
            if i%3==0: raise KeyError(i)
            if i%3==1: continue
            t+=i
        except KeyError as e: t+=1
    return str(t)
''',
    'big_ops': '''\
def f():
    a=4807526976
    b=2971215073
    d={a:1,b:2}
    return repr((a+b,a-b,a*b,a//b,a%b,a**2,-a,abs(-a),a&b,a|b,a^b,a>>3,a<<3,a<b,a==b,max(a,b),sum([a,b]),d[a],{a,b,a}=={a,b},str(a),float(a),a/b,divmod(a,b),bool(a),[a,b].index(b),sorted([a,b])))
''',
    'nt_more': '''\
from collections import namedtuple
P=namedtuple('P','x y',defaults=[3])
def f():
    p=P(1)
    x,y=p
    return repr((p,p.y,p._replace(x=5),p._asdict(),P._make([7,8]),p==(1,3),P._fields,x+y,p[0]))
''',
    'dc_more': '''\
from dataclasses import dataclass,field,asdict,replace
@dataclass
class A:
    x:int
    y:list=field(default_factory=list)
@dataclass(order=True)
class B(A):
    z:int=0
    def __post_init__(self): self.w=self.x+self.z
@dataclass(frozen=True)
class C:
    a:int=1
def f():
    b=B(1); b.y.append(2); c=B(1)
    out=[b,c,b==c,asdict(b),b.w,replace(b,x=9),c<b,hash(C())==hash(C())]
    try: C().a=3
    except AttributeError as e: out.append((type(e).__name__,str(e)))
    try: A()
    except TypeError as e: out.append(str(e))
    return repr(out)
''',
    'enum_more': '''\
from enum import Enum,IntEnum,auto
class Col(Enum):
    RED=1
    GREEN=auto()
    CRIMSON=1
    def low(self): return self.name.lower()
class L(IntEnum):
    A=1
    B=2
def f():
    out=[Col.RED,Col(2),Col['RED'],Col.CRIMSON is Col.RED,[c.name for c in Col],len(Col),Col.GREEN.low(),Col.RED==1,L.A<L.B,L.A+1,L.B==2,{Col.RED:1}[Col(1)],Col.RED in Col,isinstance(L.A,L)]
    try: Col(9)
    except ValueError as e: out.append(str(e))
    return repr(out)+str(Col.RED)
''',
    're_more': "import re\ndef f():\n    out=[re.split(r'(,)\\s*','a, b,c'),re.split(',','a,b,c',maxsplit=1),re.sub(r'(?P<w>\\w+)',r'<\\g<w>>','ab cd',count=1),re.findall(r'(\\w)(\\d)?','a1b'),re.sub('x*','-','abxd'),[m.span() for m in re.finditer('a*','baac')],re.compile('^b',re.M).findall('a\\nb'),re.subn('a','b','aaa'),re.escape('a.b-c'),bool(re.match('b','ab')),re.compile('b').match('ab',1).span()]\n    m=re.match(r'(a)(b)?(?P<n>c)','ac')\n    out+=[m.groups(),m.groups('z'),m.groupdict(),m.span(2),m['n'],m[0],m.lastgroup]\n    try: re.compile('(')\n    except re.error: out.append('err')\n    return repr(out)",
    'ctx_gen': '''\
from contextlib import contextmanager,suppress
log=[]
@contextmanager
def cm(x):
    log.append('in')
    try:
        yield x
    except KeyError:
        log.append('caught')
    finally:
        log.append('out')
def f():
    with cm(3) as v: log.append(v)
    with cm(4): raise KeyError('k')
    try:
        with cm(5): raise ValueError('v')
    except ValueError as e: log.append(str(e))
    with suppress(ZeroDivisionError): 1/0
    return repr(log)
''',
    'dt_more': '''\
from datetime import datetime,date,timedelta
def f():
    d=datetime(2024,2,29,13,5,9)
    return repr((d.strftime('%Y-%m-%d %I:%M %p %a %B %j %%'),datetime.strptime('2023-01-31 23:59','%Y-%m-%d %H:%M').isoformat(),f'{d:%d/%m/%y}',(d+timedelta(days=1)).strftime('%A'),date(2024,1,1).strftime('%b %d')))
''',
    'osp_more': '''\
import os
def f():
    p=os.path
    return repr((p.basename('a/b.txt'),p.dirname('a/b.txt'),p.splitext('a/b.tar.gz'),p.splitext('.bashrc'),p.split('/a/b')))
''',
    'counter_more': '''\
from collections import Counter,OrderedDict,defaultdict,deque
def f():
    c=Counter('abca'); c.update('ab'); c.subtract(['a'])
    d=deque([1,2,3],maxlen=3); d.append(4)
    return repr((c,c.most_common(1),sorted(c.elements()),c['zz'],list(d)))
''',
    'lru_kw': '''\
from functools import lru_cache,partial
n=[]
@lru_cache(None)
def g(a,b=1):
    n.append(a); return a*b
def h(a,b,c=0): return (a,b,c)
def f():
    r=[g(1,b=2),g(1,b=3),g(1,b=2),len(n),partial(h,1,c=5)(2),partial(h,1,c=5)(2,c=6)]
    try: g([1])
    except TypeError as e: r.append(str(e))
    return repr(r)
''',
    'coll_ops': '''\
from collections import Counter,defaultdict,deque
def f():
    a=Counter(a=3,b=1); b=Counter(a=1,b=2)
    d=defaultdict(int); d['x']+=1
    return repr((a+b,a-b,Counter(),d,deque([1,2]),deque([1],maxlen=2),a==Counter({'a':3,'b':1})))
''',
    'inst_key': '''\
class A: pass
def f():
    a=A(); b=A(); d={a:1,b:2}
    return repr((d[a],d[b],len({a,b,a})))
''',
    'none_kw': '''\
def g(a,b=None,*args,c=None,**kw): return (a,b,args,c,sorted(kw.items()))
def f():
    return repr((g(1),g(None,None),g(1,2,None,c=None,z=None),[None,1].count(None),{'a':None}.get('a',3)))
''',
    'typing_hints': '''\
from typing import Any, Dict, Generic, List, Optional, TypeVar, Union, cast
import typing as t
T = TypeVar('T')
Alias = Dict[str, List[int]]
class Stack(Generic[T]):
    def __init__(self) -> None:
        self.items: List[T] = []
    def push(self, x: T) -> 'Stack[T]':
        self.items.append(x)
        return self
def g(x: Optional[int] = None) -> Union[int, None]:
    return cast(int, x)
def f():
    s = Stack[int]()
    return repr((s.push(3).items, g(2), g(), t.TYPE_CHECKING))
''',
    'abc_abstract': '''\
from abc import ABC, abstractmethod
class A(ABC):
    @abstractmethod
    def g(self): ...
    @property
    @abstractmethod
    def h(self): ...
class B(A):
    def g(self):
        return 2
class C(B):
    h = 5
def f():
    out = []
    for k in (A, B):
        try:
            k()
        except TypeError as e:
            out.append(str(e))
    c = C()
    return repr((out, c.g(), c.h, isinstance(c, A)))
''',
    'abc_collections': '''\
from collections.abc import Iterable, Mapping, Sequence, Callable, Hashable
from numbers import Number, Integral
class It:
    def __iter__(self):
        return iter([1])
class Eq:
    def __eq__(self, other):
        return True
def f():
    vals = [1, 1.5, 'a', [1], (1,), {1: 2}, {1}, None, len, It(), Eq()]
    kinds = [Iterable, Mapping, Sequence, Callable, Hashable, Number, Integral]
    return repr([[isinstance(v, k) for k in kinds] for v in vals])
''',
    'simple_namespace': '''\
from types import SimpleNamespace
def f():
    n = SimpleNamespace(a=1, b='x')
    n.c = [1]
    return repr((n, n.a, n == SimpleNamespace(a=1, b='x', c=[1]), n == 3))
''',
    'namedtuple_class': '''\
from collections import namedtuple
from typing import NamedTuple
class P(NamedTuple):
    x: int
    y: int = 2
    def total(self):
        return self.x + self.y
    @property
    def neg(self):
        return -self.x
    @classmethod
    def make(cls, v):
        return cls(v, v)
class Q(namedtuple('Q', 'a b')):
    __slots__ = ()
    def s(self):
        return self.a * self.b
def f():
    p = P(1)
    a, b = p
    return repr((p, a, b, p.total(), p.neg, P.make(5), isinstance(p, P), isinstance(p, tuple), isinstance(p, Q), type(p) is P, type(p).__name__, Q(3, 4).s(), Q(3, 4)._replace(a=9).s(), p == (1, 2), P._fields))
''',
    'dataclass_eq_other': '''\
from dataclasses import dataclass
@dataclass
class A:
    x: int
def f():
    return repr((A(1) == A(1), A(1) == A(2), A(1) == 1, A(1) != None))
''',
    'typed_dict': '''\
from typing import TypedDict
class D(TypedDict, total=False):
    a: int
    b: str
def f():
    d = D(a=1)
    d['b'] = 'x'
    return repr(d)
''',
    'import_fallback': '''\
try:
    import surely_missing_module
except ImportError:
    surely_missing_module = None
try:
    from surely_missing_module2 import jit
except ImportError:
    def jit(fn):
        return fn
@jit
def g():
    return 4
def f():
    return repr((surely_missing_module is None, g()))
''',
    'big_int_sum': '''\
def f():
    a = 2**40
    b = 2**41 + 1
    return repr((a + b, a - b, a * b, a + 1.5, sum([a, b]), a < b, -a // 3, -a % 7))
''',
    'global_counter': '''\
count = 0
def bump():
    global count
    count += 1
    return count
def f():
    bump()
    bump()
    return repr(count)
''',
    'dataclass_kw_only': '''\
from dataclasses import dataclass, field, fields, KW_ONLY, replace
@dataclass
class A:
    x: int
    _: KW_ONLY
    y: int = 5
    z: int
@dataclass(kw_only=True)
class B:
    p: int = 1
    q: int
@dataclass
class C(B):
    r: int
    s: int = field(default=3, kw_only=True)
def attempt(fn):
    try:
        return repr(fn())
    except TypeError as e:
        return str(e)
def f():
    out = [attempt(lambda: A(1, z=2)), attempt(lambda: A(1)), attempt(lambda: B(q=4)),
           attempt(lambda: B()), attempt(lambda: C(7, q=8)), attempt(lambda: C(q=8)),
           attempt(lambda: replace(C(7, q=8), s=9))]
    return '; '.join(out) + repr([(g.name, g.kw_only) for g in fields(C)])
''',
    'enum_flag': '''\
from enum import Flag, IntFlag, auto
class Perm(Flag):
    R = auto()
    W = auto()
    X = auto()
    RW = R | W
class Bits(IntFlag):
    A = 1
    B = 2
    C = 8
def attempt(fn):
    try:
        return fn()
    except (ValueError, TypeError) as e:
        return type(e).__name__
def f():
    rx = Perm.R | Perm.X
    return repr([rx, str(rx), rx.value, rx.name, Perm.R in rx, Perm.W in rx, list(rx), len(rx), bool(rx & Perm.W),
                 rx & Perm.W, str(Perm(0)), ~rx, rx ^ Perm.R, Perm(3), Perm.RW, list(Perm), len(Perm), rx == Perm(5),
                 rx is Perm(5), attempt(lambda: Perm(8)), attempt(lambda: Perm.R | 1), [p.name for p in Perm if p in rx],
                 Bits.A | Bits.C, Bits.A | 2, Bits.A + 1, str(Bits.A), Bits(16), Bits.A | 4, ~Bits.A, Bits.B == 2,
                 isinstance(Bits.A, int), Bits(0), {Perm.R: 1}[Perm.R], Perm['W']])
''',
    'enum_mixins': '''\
from enum import Enum, IntEnum, StrEnum, auto
import json
class S(str, Enum):
    RED = 'red'
    BLUE = 'blue'
class T(StrEnum):
    ONE = auto()
    TWO = 'zwei'
class N(IntEnum):
    LOW = 1
    HIGH = 5
class P(Enum):
    EARTH = (3, 4)
    MARS = (1, 2)
    def __init__(self, mass, radius):
        self.mass = mass
        self.radius = radius
class V(Enum):
    A = 'x'
    def __new__(cls, code):
        obj = object.__new__(cls)
        obj._value_ = code * 2
        obj.code = code
        return obj
def f():
    return repr([S.RED, S.RED == 'red', str(S.RED), S.RED.upper(), 'a' + S.RED, isinstance(S.RED, str), S('blue'),
                 {'red': 1}[S.RED], T.ONE, str(T.TWO), f'{T.ONE}', T.TWO + '!', N.LOW, isinstance(N.LOW, int),
                 N.LOW < N.HIGH, N.HIGH + 1, str(N.LOW), f'{N.HIGH}', [10, 20][N.LOW], json.dumps([S.RED, N.HIGH]),
                 P.EARTH.mass, P.MARS.value, V.A.value, V.A.code, ', '.join(S), sorted(N, reverse=True)])
''',
    'subclass_list': '''\
import copy
class Stack(list):
    def push(self, x):
        self.append(x)
        return self
    def append(self, x):
        super().append(x * 10)
    def __getitem__(self, i):
        got = super().__getitem__(i)
        return got if isinstance(i, slice) else got + 1
class Plain(list):
    pass
class Named(list):
    def __init__(self, name, items=()):
        super().__init__(items)
        self.name = name
def f():
    s = Stack([1, 2])
    s.push(3).push(4)
    alias = s
    alias.extend([5])
    n = Named('n', (1, 2, 3))
    c = copy.copy(n)
    c.append(9)
    d = copy.deepcopy(Plain([[1]]))
    p = Plain('ab')
    p += ['c']
    p[0] = 'z'
    del p[1]
    return repr([s, len(s), s[0], s[1:3], [x for x in s], 30 in s, isinstance(s, list), type(s).__name__,
                 s == [1, 2, 30, 40, 5], s + [6], type(s + [6]).__name__, n.name, n, c, c.name, sum(n), sorted(n, reverse=True),
                 d, p, type(p).__name__, bool(Plain()), issubclass(Stack, list), max(n), n * 2, [0] + n, s.index(30),
                 Plain([1, 2]) < Plain([1, 3]), list(reversed(n)), n.count(1), n.pop(), len(n), list.__len__(n)])
''',
    'subclass_dict': '''\
import json
class Attr(dict):
    __getattr__ = dict.__getitem__
    __setattr__ = dict.__setitem__
class Default(dict):
    def __missing__(self, key):
        self[key] = value = key * 2
        return value
class Lower(dict):
    def __init__(self, *args, **kwargs):
        super().__init__()
        self.update(dict(*args, **kwargs))
    def __setitem__(self, k, v):
        super().__setitem__(k.lower(), v)
    def __getitem__(self, k):
        return super().__getitem__(k.lower())
    def __contains__(self, k):
        return super().__contains__(k.lower())
    def update(self, other):
        for k, v in other.items():
            self[k] = v
def f():
    a = Attr(x=1)
    a.y = 2
    d = Default()
    d['ab']
    low = Lower({'A': 1}, B=2)
    low['C'] = 3
    try:
        low['zz']
    except KeyError as e:
        err = repr(e)
    return repr([a, a.x, a['y'], d, d.get('q'), low, low['a'], 'B' in low, 'x' in low, err, len(low), list(low),
                 list(low.items()), isinstance(low, dict), json.dumps(low), {**low}, dict(low), low == {'a': 1, 'b': 2, 'c': 3},
                 low.pop('a'), low, type(low.copy()).__name__, {k: v for k, v in low.items()}, Attr.fromkeys('ab', 0),
                 type(Attr.fromkeys('ab')).__name__, a | {'z': 0}])
''',
    'subclass_scalars': '''\
class Metres(float):
    def __new__(cls, value, unit='m'):
        obj = super().__new__(cls, value)
        obj.unit = unit
        return obj
    def __repr__(self):
        return f'{float(self)}{self.unit}'
    def __add__(self, other):
        return Metres(float(self) + float(other), self.unit)
class Id(int):
    pass
class Path(str):
    def __truediv__(self, other):
        return Path(self + '/' + other)
    def shout(self):
        return self.upper() + '!'
class Pair(tuple):
    def __new__(cls, a, b):
        return super().__new__(cls, (a, b))
    @property
    def first(self):
        return self[0]
class Tags(set):
    pass
class Frozen(frozenset):
    pass
class Raw(bytes):
    pass
def f():
    m = Metres(2.5, 'km')
    i = Id(7)
    p = Path('a') / 'b'
    q = Pair(1, 2)
    t = Tags([1, 2])
    t.add(3)
    return repr([m, m + 1, m * 2, m > 2, i, i + 1, type(i + 1).__name__, i == 7, {7: 'x'}[i], f'{i:03d}', str(i), i // 2,
                 -i, 10 % i, [0] * Id(2), 'abcdefghi'[i], list(range(Id(3))), i.bit_length(), hash(i) == hash(7), p, type(p).__name__,
                 p.shout(), len(p), p[0], 'a/' in p, p == 'a/b', p + 'c', f'{p:>5}', '%s' % p, ','.join([p, p]), p.split('/'),
                 q, q.first, len(q), q == (1, 2), {q: 1}[(1, 2)], isinstance(q, tuple), [*q], t, 3 in t, t | {4}, len(t),
                 Frozen([1]), {Frozen([1]): 2}[frozenset([1])], Raw(b'ab'), Raw(b'ab') + b'c', isinstance(m, float), int(i),
                 abs(Id(-3)), round(Metres(2.567), 1), divmod(i, 2), bool(Id(0)), i & 3, 2 ** i, sorted([Id(3), Id(1)])])
''',
    'subclass_collections': '''\
from collections import OrderedDict, defaultdict, Counter, deque
class Log(deque):
    def last(self):
        return self[-1]
class Groups(defaultdict):
    pass
class Tally(Counter):
    def top(self):
        return self.most_common(1)[0][0]
class LRU(OrderedDict):
    def __init__(self, size):
        super().__init__()
        self.size = size
    def put(self, k, v):
        self[k] = v
        self.move_to_end(k)
        if len(self) > self.size:
            self.popitem(last=False)
def f():
    log = Log([1, 2, 3], maxlen=2)
    log.append(4)
    g = Groups(list)
    g['a'].append(1)
    t = Tally('abca')
    lru = LRU(2)
    for k in 'abac':
        lru.put(k, k)
    o = OrderedDict(a=1, b=2)
    return repr([log, log.last(), log.maxlen, g, g['zz'], len(g), t, t.top(), t['none'], lru, o, isinstance(o, OrderedDict),
                 isinstance(o, dict), isinstance({}, OrderedDict), isinstance(log, deque), isinstance(deque(), list),
                 isinstance(g, defaultdict), isinstance(Counter(), Counter), o == OrderedDict(b=2, a=1), o == {'b': 2, 'a': 1},
                 type(o).__name__, type(deque()).__name__, deque([1]) == [1], deque([1]) == deque([1])])
''',
    'metaclass_registry': '''\
class Registry(type):
    classes = {}
    def __new__(mcs, name, bases, namespace, **kwargs):
        namespace['tag'] = kwargs.get('tag', name.lower())
        cls = super().__new__(mcs, name, bases, namespace)
        if bases:
            mcs.classes[name] = cls
        return cls
    def __init__(cls, name, bases, namespace, **kwargs):
        super().__init__(name, bases, namespace)
        cls.initialised = True
    def __len__(cls):
        return len(cls.classes)
    def __iter__(cls):
        return iter(sorted(cls.classes))
    def __contains__(cls, name):
        return name in cls.classes
    def __getitem__(cls, name):
        return cls.classes[name]
    def __repr__(cls):
        return f'<{cls.__name__}>'
    def __eq__(cls, other):
        return cls is other
    def __hash__(cls):
        return id(cls)
    @property
    def shout(cls):
        return cls.__name__.upper()
    def describe(cls):
        return cls.tag + '?'
class Base(metaclass=Registry):
    pass
class One(Base):
    def go(self):
        return self.tag
class Two(Base, tag='second'):
    pass
def f():
    try:
        One().describe()
    except AttributeError as e:
        err = str(e)
    return repr([len(Base), list(Base), 'One' in Base, Base['Two'].tag, Base['One']().go(), One, str(Two), Base.shout,
                 One.describe(), One.initialised, type(One).__name__, isinstance(One, Registry), isinstance(One, type),
                 One == One, One == Two, err, type(One()) is One, {One: 1}[One]])
''',
    'metaclass_singleton': '''\
from abc import ABCMeta, abstractmethod
class Singleton(type):
    _instances = {}
    def __call__(cls, *args, **kwargs):
        if cls not in cls._instances:
            cls._instances[cls] = super().__call__(*args, **kwargs)
        return cls._instances[cls]
class Config(metaclass=Singleton):
    def __init__(self, value=0):
        self.value = value
class Other(Config):
    pass
class Meta(ABCMeta):
    def __new__(mcs, name, bases, ns):
        return super().__new__(mcs, name, bases, {k: v for k, v in ns.items() if k != 'drop'})
class Shape(metaclass=Meta):
    drop = 1
    keep = 2
    @abstractmethod
    def area(self): ...
class Sq(Shape):
    def area(self):
        return 4
class Checker(type):
    def __instancecheck__(cls, obj):
        return hasattr(obj, 'quack')
class Duck(metaclass=Checker):
    pass
class Mallard:
    quack = 1
def upper_attrs(name, bases, ns):
    return type(name, bases, {(k if k.startswith('__') else k.upper()): v for k, v in ns.items()})
class Up(metaclass=upper_attrs):
    size = 3
def f():
    a, b = Config(1), Config(2)
    try:
        Shape()
    except TypeError as e:
        err = str(e)
    Dyn = type('Dyn', (Config,), {'extra': 5})
    try:
        class Clash(metaclass=type('M1', (type,), {}), ): pass
        class Clash2(Clash, Config): pass
    except TypeError as e:
        clash = str(e)
    return repr([a is b, b.value, Other(5) is a, Other().value, err, hasattr(Shape, 'drop'), Shape.keep, Sq().area(),
                 isinstance(Mallard(), Duck), isinstance(3, Duck), Up.SIZE, hasattr(Up, 'size'), Dyn(9).value, Dyn.extra,
                 type(Dyn).__name__, clash])
''',
    'namedtuple_dunders': '''\
from collections import namedtuple
from typing import NamedTuple
class Vec(NamedTuple):
    x: int
    y: int = 0
    def __add__(self, other):
        return Vec(self.x + other.x, self.y + other.y)
    def __str__(self):
        return f'<{self.x},{self.y}>'
    def norm(self):
        return self.x + self.y
class Pt(namedtuple('Pt', 'a b')):
    __slots__ = ()
    def __new__(cls, a, b=2):
        return super().__new__(cls, a * 10, b)
    def __bool__(self):
        return self.a > 10
def f():
    v = Vec(1) + Vec(2, 3)
    p = Pt(1)
    x, y = v
    return repr([v, str(v), v.norm(), v == (3, 3), x, y, len(v), v[0], v._replace(x=9), v._asdict(), Vec._fields,
                 isinstance(v, tuple), isinstance(v, Vec), p, bool(p), bool(Pt(2)), p.b, {v: 1}[(3, 3)], Vec._make([4, 5])])
''',
    'kw_abbreviation': '''\
def g(alpha, beta=2, *rest, gamma=3, **kw):
    return (alpha, beta, rest, gamma, sorted(kw.items()))
class K:
    def __init__(self, name=None, **options):
        self.got = (name, options)
def f():
    return repr([g(1, al=5), g(1, 7, 8, be=5, gam=6), g(alpha=1, al=2, b=3), g(1, a=4, gamma=9), K(na=1).got, K('x', n=2).got])
''',
    'copy_instances': '''\
import copy
class Node:
    def __init__(self, v):
        self.v = v
        self.kids = []
class Hook:
    def __copy__(self):
        return 'copied'
    def __deepcopy__(self, memo):
        return 'deep'
def f():
    a = Node([1])
    a.kids.append(a)
    b = copy.copy(a)
    c = copy.deepcopy(a)
    a.v.append(2)
    b.w = 1
    return repr([b.v, c.v, c.kids[0] is c, b.kids is a.kids, hasattr(a, 'w'), copy.copy(Hook()), copy.deepcopy([Hook()])])
''',
    'dunder_access': '''\
class Eq:
    def __init__(self, v):
        self.v = v
    def __hash__(self):
        return hash(self.v)
class Sub(Eq):
    def __eq__(self, other):
        return True
def f():
    try:
        hash(Sub(1))
    except TypeError as e:
        err = str(e)
    return repr([hasattr([], '__iter__'), hasattr(3, '__iter__'), 'a'.__len__(), (5).__add__(3), [1, 2].__contains__(2),
                 dict.__getitem__({'a': 1}, 'a'), hasattr(f, '__call__'), hasattr('a', '__iter__'), err, list.__mro__[0].__name__,
                 str.__eq__('a', 'a'), hasattr({}, 'keys'), callable(int)])
''',
    'class_misc': '''\
class Base:
    registry = []
    def __class_getitem__(cls, item):
        return (cls.__name__, item)
class A(Base): pass
class B(Base): pass
def f():
    A.label = 'lab'
    return repr([[c.__name__ for c in Base.__subclasses__()], A['q'], A.__class__.__name__, A.label, A().label,
                 A.__mro__[1].__name__, [b.__name__ for b in B.__bases__]])
''',
    'percent_format': r'''\
def f():
    out = ['%(a)s-%(b)05.1f|%%' % {'a': 1, 'b': 2.25}, '%-6s|%6s|%.2s' % ('ab', 'cd', 'xyz'), '%+d % d %05d %x %#X %o' % (3, 4, -42, 255, 255, 8),
           '%*d|%-*d|' % (5, 42, 4, 7), '%.3e %g %G' % (12345.678, 1e-7, 1e20), '%r %s %c%c' % ('q', None, 'z', 65), '%s' % [1, 2],
           '%s' % ((1, 2),), '%d' % 3.99, '%i' % True, '%.3d' % 7, 'x' % {}, '%d' % 10**20, '%5.1f%%' % 99.55, '%.0f' % 2.5]
    for fmt, arg in [('%d', 'a'), ('%s %s', (1,)), ('%s', (1, 2)), ('%(a)s', 5), ('abc', 5), ('%x', 1.5), ('%f', 'a'), ('%(k)s', {})]:
        try:
            out.append(fmt % arg)
        except (TypeError, KeyError) as e:
            out.append((type(e).__name__, str(e)))
    return repr(out)
''',
    'comment_between_strings': r'''\
TEXT = ('one '  # first
        # second
        'two '
        f'{1 + 2}')
def f():
    return TEXT
''',
    'object_sentinel': r'''\
MISSING = object()
OTHER = object()
def get(d, k, default=MISSING):
    v = d.get(k, default)
    if v is MISSING:
        return 'missing'
    return v
def f():
    d = {MISSING: 1, OTHER: 2}
    return repr([get({}, 'a'), get({'a': None}, 'a'), MISSING == OTHER, MISSING != OTHER, MISSING == MISSING, len(d), d[OTHER], type(MISSING).__name__, bool(MISSING)])
''',
    'abc_mapping_mixins': r'''\
from collections.abc import Mapping, MutableMapping, Sized, Iterable
class Lower(MutableMapping):
    def __init__(self, *args, **kwargs):
        self._d = {}
        self.update(*args, **kwargs)
    def __getitem__(self, k): return self._d[k.lower()]
    def __setitem__(self, k, v): self._d[k.lower()] = v
    def __delitem__(self, k): del self._d[k.lower()]
    def __iter__(self): return iter(self._d)
    def __len__(self): return len(self._d)
class Partial(Mapping):
    def __len__(self): return 0
def f():
    m = Lower({'A': 1}, B=2)
    m.update([('C', 3)])
    out = ['a' in m, 'zz' in m, m.get('zz'), m.get('zz', 9), list(m.keys()), list(m.values()), list(m.items()),
           m == {'a': 1, 'b': 2, 'c': 3}, m != {'a': 1}, m.setdefault('D', 4), m.setdefault('A', 7), m.pop('d'), m.pop('q', None), m.popitem(), len(m),
           isinstance(m, Mapping), isinstance(m, Sized), isinstance(m, Iterable), issubclass(Lower, Mapping), dict(m), dict(**m), bool(m)]
    m.clear()
    out.append(len(m)); out.append(bool(m))
    for g in (lambda: m['x'], lambda: m.pop('x'), lambda: m.popitem(), lambda: Partial()):
        try:
            g()
        except (KeyError, TypeError) as e:
            out.append(type(e).__name__)
    return repr(out)
''',
    'abc_sequence_mixins': r'''\
from collections.abc import Sequence, MutableSequence
class Ro(Sequence):
    def __init__(self, *xs): self.xs = xs
    def __getitem__(self, i): return self.xs[i]
    def __len__(self): return len(self.xs)
class Rw(MutableSequence):
    def __init__(self, xs): self.xs = list(xs)
    def __getitem__(self, i): return self.xs[i]
    def __setitem__(self, i, v): self.xs[i] = v
    def __delitem__(self, i): del self.xs[i]
    def __len__(self): return len(self.xs)
    def insert(self, i, v): self.xs.insert(i, v)
def f():
    r = Ro(3, 1, 3, 2)
    out = [list(r), 3 in r, 9 in r, r.index(3), r.index(3, 1), r.count(3), list(reversed(r)), sorted(r), isinstance(r, Sequence), isinstance(r, MutableSequence)]
    w = Rw([1, 2, 3])
    w.append(4); w.extend([5, 6]); w += [7]; w.reverse(); w.remove(5)
    out += [w.xs, w.pop(), w.pop(0), w.xs]
    try:
        r.index(99)
    except ValueError:
        out.append('ValueError')
    w.clear()
    out.append(w.xs)
    return repr(out)
''',
    'abc_set_mixins': r'''\
from collections.abc import Set, MutableSet
class S(MutableSet):
    def __init__(self, it=()): self.xs = []; [self.add(x) for x in it]
    def __contains__(self, x): return x in self.xs
    def __iter__(self): return iter(self.xs)
    def __len__(self): return len(self.xs)
    def add(self, x):
        if x not in self.xs: self.xs.append(x)
    def discard(self, x):
        if x in self.xs: self.xs.remove(x)
def f():
    a, b = S([1, 2, 3]), S([3, 4])
    out = [sorted(a & b), sorted(a | b), sorted(a - b), sorted(a ^ b), type(a & b).__name__, a == S([3, 2, 1]), a == {1, 2, 3}, a != b, S([1]) < a, S([1]) <= a, a > b, a >= S([2]),
           a.isdisjoint(b), a.isdisjoint([9]), isinstance(a, Set)]
    a |= b; out.append(sorted(a)); a -= S([1]); out.append(sorted(a)); a &= S([2, 3]); out.append(sorted(a)); a ^= S([3, 8]); out.append(sorted(a))
    a.remove(2)
    try:
        a.remove(2)
    except KeyError as e:
        out.append(repr(e))
    out.append(a.pop()); out.append(len(a))
    return repr(out)
''',
    'user_collections': r'''\
from collections import UserDict, UserList, ChainMap
class D(UserDict):
    def __setitem__(self, k, v): super().__setitem__(str(k), v)
    def __missing__(self, k): return 'no ' + str(k)
class L(UserList):
    def total(self): return sum(self.data)
def f():
    d = D({1: 'a'}, b=2)
    d[3] = 4
    c = d.copy()
    out = [d, d.data, d['1'], d['zz'], d.get('zz'), 'b' in d, len(d), sorted(d), type(c).__name__, c == d]
    del d['b']
    out.append(list(d.items()))
    x = L([3, 1, 2])
    x.append(5); x.sort()
    out += [x, x.total(), x[1:3], type(x[1:3]).__name__, (x + [9]), x * 2, x == [1, 2, 3, 5], x < L([2]), len(x), list(reversed(x)), x.index(3), x.pop(), x.count(1)]
    cm = ChainMap({'a': 1}, {'a': 2, 'b': 3})
    kid = cm.new_child({'c': 4})
    kid['b'] = 10
    out += [cm['a'], cm['b'], list(cm), len(cm), cm.get('q', 0), cm.maps[1], cm.parents['a'], dict(kid), kid.maps[0], 'b' in cm, cm, bool(ChainMap())]
    for g in (lambda: cm['zz'], lambda: cm.pop('b')):
        try:
            g()
        except KeyError as e:
            out.append(str(e))
    return repr(out)
''',
    'types_and_cached': r'''\
import types
from functools import cached_property
class A:
    calls = 0
    @cached_property
    def v(self):
        A.calls += 1
        return A.calls * 10
class G:
    __class_getitem__ = classmethod(types.GenericAlias)
def f():
    p = types.MappingProxyType({'a': 1, 'b': 2})
    out = [p, p['a'], 'b' in p, len(p), list(p), p.get('z', 0), dict(p), p == {'a': 1, 'b': 2}, sorted(p.items())]
    try:
        p['c'] = 1
    except TypeError as e:
        out.append(str(e))
    a, b = A(), A()
    out += [a.v, a.v, b.v, a.v, A.calls, 'v' in a.__dict__]
    out += [isinstance(None, types.NoneType), isinstance(f, types.FunctionType), isinstance(len, types.NoneType), isinstance((x for x in ()), types.GeneratorType)]
    g = G[int]
    out += [g.__origin__ is G, g.__args__, isinstance(g(), G), isinstance(b'a', (bytes, bytearray)), isinstance(3, bytearray)]
    return repr(out)
''',
    'bytes_io': r'''\
import io
def f():
    b = io.BytesIO(b'ab\ncd\nef')
    out = [b.read(1), b.readline(), b.tell(), b.read(), b.read(), b.seek(0), list(b), b.seek(-2, 2), b.write(b'XYZ'), b.getvalue(), b.seek(12), b.write(b'!'), b.getvalue(), b.truncate(3), b.getvalue(), b.closed]
    with io.BytesIO() as w:
        w.writelines([b'1', b'2'])
        out.append(w.getvalue())
    out.append(w.closed)
    for g in (lambda: w.read(), lambda: b.write('s')):
        try:
            g()
        except (ValueError, TypeError) as e:
            out.append(str(e))
    return repr(out)
''',
    'logging_basic': r'''\
import io, logging
def f():
    s = io.StringIO()
    log = logging.getLogger('app.db')
    top = logging.getLogger('app')
    h = logging.StreamHandler(s)
    h.setFormatter(logging.Formatter('%(levelname)-8s|%(name)s|%(message)s'))
    top.addHandler(h); top.addHandler(logging.NullHandler())
    log.warning('w %s', 1); log.info('hidden')
    top.setLevel(logging.INFO)
    log.info('%s-%d', 'x', 5); log.debug('no'); log.error('e %(k)s', {'k': 'v'}); log.log(logging.CRITICAL, 'c'); log.warning('100%')
    out = [log.getEffectiveLevel(), log.isEnabledFor(10), log.parent is top, logging.getLogger('app.db') is log, top.getChild('db') is log, logging.getLevelName(30), log.name, log.hasHandlers()]
    h.setLevel('ERROR'); log.warning('skipped'); log.propagate = False; log.addHandler(logging.NullHandler()); log.error('skipped')
    log.disabled = True
    class Keep(logging.Handler):
        def __init__(self):
            super().__init__()
            self.seen = []
        def emit(self, record): self.seen.append((record.levelno, record.getMessage(), record.args))
    k = Keep(); top.addHandler(k); top.error('x %s %s', 1, 2); top.removeHandler(k); top.error('gone')
    return repr(out) + s.getvalue() + repr(k.seen)
''',
    'locks_and_codecs': r'''\
import threading, base64, binascii, textwrap, os, sys, time
def f():
    l, r = threading.Lock(), threading.RLock()
    out = [l.acquire(), l.locked(), l.acquire(False), l.release(), l.locked()]
    with l:
        out.append(l.locked())
    with r:
        with r:
            out.append('nested')
    try:
        l.release()
    except RuntimeError as e:
        out.append(str(e))
    out += [base64.b64encode(x) for x in (b'', b'a', b'ab', b'abc', bytes(range(250, 256)))]
    out += [base64.b64decode('YWI='), base64.b64decode(b'YW\nJj'), base64.urlsafe_b64encode(b'\xfb\xff\xfe'), base64.urlsafe_b64decode('-__-'), base64.b16encode(b'\x01\xab'), base64.b16decode('01AB')]
    out += [binascii.hexlify(b'\x00\xff'), binascii.unhexlify('00fF'), binascii.b2a_base64(b'hi'), binascii.a2b_base64('aGk=')]
    for g in (lambda: base64.b64decode('YWI'), lambda: base64.b64decode('YWJjZ'), lambda: binascii.unhexlify('abc'), lambda: binascii.unhexlify('zz')):
        try:
            g()
        except binascii.Error as e:
            out.append((str(e), isinstance(e, ValueError)))
    out += [textwrap.dedent('  a\n    b\n\n  c\n'), textwrap.dedent('\ta\n  b'), textwrap.dedent('   \n x'), textwrap.indent('a\n\n b\n', '> '), textwrap.indent('a\n\nb', '+', lambda s: True)]
    return repr(out)
''',
    'os_environ': r'''\
import os, sys
def f():
    os.environ['PYPORT_TEST_A'] = 'x'
    out = [os.environ['PYPORT_TEST_A'], os.environ.get('PYPORT_TEST_B'), os.environ.get('PYPORT_TEST_B', 'd'), 'PYPORT_TEST_A' in os.environ, os.getenv('PYPORT_TEST_A'), 'PYPORT_TEST_A' in list(os.environ)]
    del os.environ['PYPORT_TEST_A']
    out += [os.environ.pop('PYPORT_TEST_A', None), 'PYPORT_TEST_A' in os.environ]
    for g in (lambda: os.environ['PYPORT_TEST_B'], lambda: os.environ.__setitem__('PYPORT_TEST_B', 1), lambda: os.fspath(3), lambda: os.remove('no-such-file-here/x')):
        try:
            g()
        except (KeyError, TypeError, FileNotFoundError) as e:
            out.append(type(e).__name__)
    class P:
        def __fspath__(self): return 'a/b'
    out += [os.fspath(P()), os.fspath('q'), isinstance(P(), os.PathLike), isinstance('s', os.PathLike), os.fsencode('ab'), os.fsdecode(b'ab')]
    out += [sys.version_info >= (3, 8), sys.version_info.major, sys.version_info[:1], sys.maxunicode, sys.float_info.max, sys.float_info.epsilon, sys.exc_info()]
    try:
        raise ValueError('v')
    except ValueError as e:
        out += [sys.exc_info()[0].__name__, sys.exc_info()[1] is e]
    return repr(out)
''',
    'unpack_mapping': r'''\
from collections import UserDict
import io, operator
def g(a, *rest, k=0, **kw):
    return (a, rest, k, kw)
def f():
    d = UserDict(a=1, k=2, z=3)
    out = [g(**d), g(5, 6, **{'k': 7}), g(**{'a': None}, **{'q': None}), operator.add.__name__, operator.floordiv.__name__]
    for bad in (lambda: g(1, **{1: 2}), lambda: g(1, **5), lambda: object(1)):
        try:
            bad()
        except TypeError:
            out.append('TypeError')
    out.append([line for line in io.StringIO('a\nb')])
    return repr(out)
''',
    'str_format_fields': r'''\
class P:
    x = 5
    def __format__(self, spec): return 'P<' + spec + '>'
def f():
    out = ['{}'.format('x'), '{}{}{}'.format('a', 'b', ''), '{0}{1}{0}'.format(1, 2), '{:>3}|{!r}|{!s:>4}'.format(1, 'a', 'b'), '{{}}{}'.format(1), '{a}{b[0]}{c.x}{d[k]}'.format(a=1, b=[7], c=P(), d={'k': 'v'}),
           '{:{w}.{p}f}|{:{}}'.format(3.14159, 'ab', 5, w=8, p=2), '{:%}{:,}'.format(0.5, 1234567), '{}'.format(P()), '{:abc}'.format(P()), '{0:}'.format(3), '{}'.format(None), 'plain'.format()]
    for t, a in [('{', ()), ('}', ()), ('{}', ()), ('{a}', ()), ('{}{0}', (1, 2)), ('{0}{}', (1, 2)), ('{!z}', (1,)), ('{0', (1,))]:
        try:
            out.append(t.format(*a))
        except (ValueError, IndexError, KeyError) as e:
            out.append((type(e).__name__, str(e)))
    return repr(out)
''',
    'r_syntax_names': r'''\
from itertools import repeat, count
def quote(x): return x
def eval(x): return x
def local(x): return x
def apply(function, x, next=None):
    out = []
    for i in range(4):
        if i % 2:
            continue
        out.append(function(x) if next is None else next(i))
    h = lambda y, function=function: function(y)
    return out, h('ab'), [function(q) for q in ('a', 'bc')]
def deco(function):
    def wrapper(*args, **kwargs):
        return function(*args, **kwargs)
    return wrapper
@deco
def add(a, b=2): return a + b
def gen(function):
    for next in range(3):
        yield function(next)
def capture(**kw): return kw
def rebinding():
    function = len
    function = [function('abc')]
    def inner():
        nonlocal function
        function = function + [1]
    inner()
    return function
def f():
    return repr([apply(len, 'xyz'), apply(function=len, x='x', next=str), add(1), add(1, b=5), list(gen(str)), capture(function=1, next=2), rebinding(), list(repeat(1, 3)), quote(2), eval(3)])
''',
    'bytes_methods': r'''\
def f():
    out = [ord(b'a'), b'abcb'.translate(None, b'b'), b'ab'.translate(bytes(range(1, 256)) + b'\0'), b' ' <= b'a' <= b'~', b'a' in b'abc', 97 in b'abc', b' a  b '.split(), b''.split(), b'a,b,c'.split(b',', 1),
           b' a '.strip(), b'xxaxx'.lstrip(b'x'), b'xxaxx'.rstrip(b'x'), b'   '.strip(), b'aXbX'.replace(b'X', b'--'), b'aXbX'.replace(b'X', b'', 1), b'ab'.isalpha(), b'a1'.isalpha(), b'12'.isdigit(), b''.isdigit(), b' \n'.isspace(), b'a1'.isalnum(),
           b'abc'.index(b'c'), b'abc'.startswith((b'x', b'ab')), b'abc'.endswith(b'bc')]
    try:
        b'abc'.index(b'z')
    except ValueError as e:
        out.append(str(e))
    return repr(out)
''',
    'iterators_math_dir': r'''\
import re, math, gettext
class Base:
    base = 1
class A(Base):
    def __init__(self): self.own = 2
    def get(self): return 3
class D:
    def __dir__(self): return ['b', 'a']
def f():
    it = iter([1, 2])
    step = it.__next__
    out = [step(), step.__self__ is it, it.__iter__() is it, step()]
    try:
        step()
    except StopIteration:
        out.append('stop')
    out += [re.sub('([&~|])', r'\\\1', 'b'), re.compile('([&~|])').sub(r'\\\1', 'b&c'), re.sub('x*', '-', 'ab'), re.findall('z', 'ab')]
    out += [math.fsum([0.1] * 10), math.fsum([1e100, 1.0, -1e100]), math.fsum([]), math.fsum([1e16, 1.0, 1e-16]), math.erf(0.0), round(math.erf(0.5), 12), round(math.erfc(2.0), 12), round(math.erf(-1), 12)]
    out += [gettext.gettext('hi'), gettext.ngettext('one', 'many', 1), gettext.ngettext('one', 'many', 2)]
    out += [[n for n in dir(A()) if not n.startswith('_')], [n for n in dir(A) if not n.startswith('_')], dir(D()), 'pi' in dir(math), type(1).__module__, type([]).__module__]
    return repr(out)
''',
    'none_fields_and_disjoint': r'''\
from collections import namedtuple
from typing import NamedTuple
R = namedtuple('R', ['req', 'parent'])
class S(NamedTuple):
    a: int
    b: object = None
def f():
    r = R(1, None)
    out = [r.parent, r.req, getattr(r, 'parent', 5), getattr(r, 'zz', 5), S(1).b, S(1), r._replace(parent=2).parent, r._asdict(), (lambda **k: k)(**r._asdict())]
    try:
        r.zz
    except AttributeError as e:
        out.append(str(e))
    out += [{1, 2}.isdisjoint([3]), {1, 2}.isdisjoint({2}), frozenset('ab').isdisjoint('b'), frozenset().isdisjoint(())]
    return repr(out)
''',
    'escaped_backslash_at_line_end': r'''\
def f():
    return repr(['''+"'''"+r'''a \\
b\
 c\\\
d\\\\
e'''+"'''"+r'''])
''',
    'timedelta_arithmetic': r'''\
from datetime import timedelta as T
def f():
    a = T(days=1, hours=2, microseconds=3)
    out = [a, str(a), str(T(days=-1, seconds=5)), str(T(2)), T(), str(T()), -a, abs(-a), a * 2, 3 * a, a * 0.5, a / 2, a / T(hours=1), a // T(hours=1), a // 7, a % T(hours=1), divmod(a, T(hours=5)), T(1) * 1.1, T(microseconds=5) / 2, T(microseconds=3) / 2,
           a.total_seconds(), T(days=100000, microseconds=1).total_seconds(), T(0.1), T(hours=1.5), T(milliseconds=1.0015), T(weeks=1, minutes=-1), bool(T()), bool(a), a == T(days=1, seconds=7200, microseconds=3), a > T(1), a <= T(1), a != 5, a == 5,
           hash(T(1)) == hash(T(hours=24)), {T(1): 'x'}[T(hours=24)], a.days, a.seconds, a.microseconds, sum([T(1), T(2)], T()), sorted([T(2), T(1)]), max(T(2), T(1)), T.max, T.min, T.resolution, f'{a}', T(1) + T(1) - T(2)]
    for g in (lambda: T(1) / 0, lambda: T(1) // T(0), lambda: T(1) + 1, lambda: T('a'), lambda: T(1) < 5):
        try:
            out.append(g())
        except (ZeroDivisionError, TypeError) as e:
            out.append(type(e).__name__)
    return '\n'.join(repr(x) for x in out)
''',
    'datetime_values': r'''\
import datetime
from datetime import date, datetime as DT, time, timedelta as T
class My(DT):
    def next(self): return self + T(1)
def f():
    d = DT(2024, 2, 28, 23, 59, 59, 999999)
    out = [d, str(d), d + T(microseconds=1), T(1) + d, d - T(400), d - DT(2023, 2, 28), DT(2024, 1, 1, 0, 0, 0, 1) == DT(2024, 1, 1), DT(2024, 1, 1, 0, 0, 0, 1) > DT(2024, 1, 1), DT(2024, 1, 1), DT(2024, 1, 1, 1, 2, 3), d.date(), d.time(), d.replace(year=2023, microsecond=0),
           date(2024, 2, 29), date(2024, 2, 29) + T(1), T(1) + date(2024, 2, 29), date(2024, 2, 29) - T(31), date(2024, 3, 1) - date(2023, 3, 1), date(2024, 2, 29).isocalendar(), date(2021, 1, 1).isocalendar()[1], date(2024, 2, 29).ctime(), d.ctime(), date(2024, 1, 1) == DT(2024, 1, 1), DT(2024, 1, 1) == DT(2024, 1, 1),
           date.fromisoformat('2024-02-29'), date.fromisoformat('20240229'), DT.fromisoformat('2024-02-29'), DT.fromisoformat('2024-02-29 12:30'), DT.fromisoformat('20240229T123001'), DT.fromisoformat('2024-02-29T12:30:01.5'), time.fromisoformat('04:05:06.000007'),
           d.isoformat(' ', 'minutes'), d.isoformat(timespec='milliseconds'), time(1, 2).isoformat(), time(1), time(1, 2, 3), time(1, 2, 3, 4), str(time(1, 2, 3, 4)), time(1) < time(2), DT.combine(date(2024, 1, 2), time(3, 4)), DT.strptime('Mon 1 Jan 2024', '%a %d %b %Y'),
           d.strftime('%c|%x|%X|%G-W%V-%u|%C'), date.min, date.max, DT.max, time.max, date.resolution, My(2024, 1, 1).next(), type(My(2024, 1, 1).next()).__name__, date.fromordinal(1), date.max.toordinal(), {date(2024, 1, 1): 1}[date(2024, 1, 1)], len({DT(2024, 1, 1), DT(2024, 1, 1)}), datetime.MINYEAR,
           isinstance(d, date), sorted([date(2024, 1, 2), date(2024, 1, 1)]), f'{d:%H:%M}', f'{time(5):%H}', DT.now() >= DT.now() - T(1), date.today() == DT.now().date(), abs(DT.fromtimestamp(DT(2024, 7, 1, 12).timestamp()) - DT(2024, 7, 1, 12))]
    for g in (lambda: date(0, 1, 1), lambda: date(2024, 13, 1), lambda: date(2024, 4, 31), lambda: DT(2024, 1, 1, 25), lambda: time(1, 60), lambda: time(1, 1, 60), lambda: time(1, 1, 1, 1000000), lambda: date.fromisoformat('x'), lambda: DT.fromisoformat('2024-01-01T'), lambda: time.fromisoformat('x'), lambda: date(9999, 12, 31) + T(1), lambda: date.fromordinal(0),
              lambda: DT.strptime('2024-02-30', '%Y-%m-%d'), lambda: DT.strptime('a b', '%Y'), lambda: DT.strptime('2024x', '%Y'), lambda: d.isoformat(timespec='z')):
        try:
            out.append(g())
        except (ValueError, OverflowError) as e:
            out.append((type(e).__name__, str(e)))
    for g in (lambda: date(2024, 1, 1) + 1, lambda: date(2024, 1, 1) - d, lambda: d < date(2024, 1, 1), lambda: date(2024, 1, 1) < 5, lambda: d - 5):
        try:
            out.append(g())
        except TypeError as e:
            out.append('TypeError')
    return '\n'.join(repr(x) for x in out)
''',
    'datetime_timezones': r'''\
from datetime import datetime as DT, time, timezone, timedelta as T, tzinfo, UTC
class Fixed(tzinfo):
    def utcoffset(self, dt): return T(hours=2)
    def dst(self, dt): return T(hours=1)
    def tzname(self, dt): return 'FX'
def f():
    sg = timezone(T(hours=8))
    named = timezone(T(hours=-3, minutes=-30), 'NST')
    a = DT(2024, 1, 1, 0, 30, tzinfo=timezone.utc)
    out = [timezone.utc, str(timezone.utc), sg, str(sg), named, str(named), timezone.utc == timezone(T(0)), sg == timezone(T(hours=8), 'x'), UTC is timezone.utc, a, str(a), a.astimezone(sg), a.astimezone(named).isoformat(), a.astimezone(Fixed()).isoformat(), a.astimezone(sg) == a, a.astimezone(sg) - a, hash(a.astimezone(sg)) == hash(a),
           a.timestamp(), DT.fromtimestamp(0, timezone.utc), DT.fromtimestamp(1.25, sg), a.utcoffset(), a.tzname(), a.dst(), DT(2024, 1, 1).utcoffset(), DT(2024, 1, 1).tzinfo, a.replace(tzinfo=None), a.timetz(), a.time(), a.strftime('%z %Z'), a.astimezone(named).strftime('%z|%Z'), DT(2024, 1, 1).strftime('[%z%Z]'),
           DT.fromisoformat('1979-05-27T07:32:00Z'), DT.fromisoformat('1979-05-27T07:32:00-07:00'), DT.fromisoformat('1979-05-27T07:32:00.123456+0530'), DT.strptime('2024-01-01 +0800', '%Y-%m-%d %z'), DT(2024, 1, 1) == a, a < DT(2024, 1, 1, 9, tzinfo=sg), DT.now(timezone.utc) - DT.now().astimezone() < T(seconds=60), DT.now(timezone.utc).tzinfo, abs(DT.now(UTC).timestamp() - DT.now().timestamp()) < 60,
           time(5, tzinfo=timezone.utc), time(5, tzinfo=timezone.utc) == time(13, tzinfo=sg), time(5, tzinfo=sg).isoformat(), DT.combine(a, time(1), sg), a + T(hours=1)]
    for g in (lambda: DT(2024, 1, 1) < a, lambda: DT(2024, 1, 1) - a, lambda: timezone(5), lambda: timezone(T(1)), lambda: DT(2024, 1, 1, tzinfo=5), lambda: time(1) < time(1, tzinfo=UTC), lambda: tzinfo().utcoffset(None)):
        try:
            out.append(g())
        except (ValueError, TypeError, NotImplementedError) as e:
            out.append((type(e).__name__, str(e)))
    return '\n'.join(repr(x) for x in out)
''',
    'ntpath_and_posixpath': r'''\
import ntpath, posixpath
def f():
    paths = ['', '.', 'a', 'a/b', '/a/b', '//a/b', '///a//b/', 'a/../b', '../a', '/..', '/../a', 'a/./b/', 'C:', 'C:a', 'C:/a', 'C:\\a\\..\\b', 'c:\\', '\\a', '\\\\srv\\share\\x\\..\\y', '\\\\srv\\share', '\\\\srv', '\\\\?\\UNC\\s\\h\\p', 'a\\b.txt', 'a/b.tar.gz', '.rc', '..rc', 'a.b/c', 'a/..b.c', 'a.', '/', '//', 'a//b//', 'é/ü.x']
    out = []
    for m in (ntpath, posixpath):
        for p in paths:
            out.append((p, m.split(p), m.basename(p), m.dirname(p), m.splitext(p), m.splitdrive(p), m.splitroot(p), m.isabs(p), m.normpath(p), m.normcase(p)))
        for a in ('', 'a', 'a/', '/a', 'C:', 'C:a', 'C:\\a', 'c:/a', '\\\\s\\h', 'D:\\'):
            for b in ('', 'b', '/b', '\\b', 'C:b', 'c:b', 'D:/b', '\\\\t\\i\\b'):
                out.append((a, b, m.join(a, b), m.join(a, b, 'z')))
        out += [m.join('a'), m.sep, m.altsep, m.pathsep, m.relpath('a/b/c', 'a/d'), m.relpath('a', 'a'), m.relpath('a', 'a/b/c'), m.relpath('../x'), m.commonprefix(['/usr/lib', '/usr/local']), m.commonprefix([]), m.commonprefix(['a', 'b'])]
        for g in (lambda: m.relpath(''), lambda: m.join('a', 1), lambda: m.basename(None)):
            try:
                g()
            except (ValueError, TypeError) as e:
                out.append(type(e).__name__)
    return '\n'.join(repr(x) for x in out)
''',
    'os_path_platform': '''\
import os, ntpath, posixpath
def f():
    p = os.path
    out = [p is (ntpath if os.name == 'nt' else posixpath), os.sep == p.sep, os.sep.join(['a', 'b']) == p.join('a', 'b'), p.isabs(os.getcwd()), p.abspath('q') == p.join(os.getcwd(), 'q'), p.abspath(p.abspath('q')) == p.abspath('q'), p.expanduser('a~'), p.expanduser('~') != '~', p.expanduser('~/x') == p.expanduser('~') + '/x', p.exists('no-such-file'), p.isdir(os.getcwd())]
    if os.name == 'nt':
        out.append(p.expanduser('~') == os.environ['USERPROFILE'])
    else:
        out.append(p.expanduser('~') == os.environ['HOME'].rstrip('/'))
    return repr(out)
''',
    'struct_module': r'''\
import struct
def f():
    out = [struct.pack('>bBhHiIqQ', -1, 255, -2, 65535, -3, 4294967295, -4, 18446744073709551615), struct.pack('<bhiq', -1, -2, -3, 2**62 + 1), struct.pack('<IQ', 1, 2**63), struct.pack('>fd', 1.5, -0.1), struct.pack('=3s2x?c', b'ab', 1, b'z'), struct.pack('5p', b'abcdefg'), struct.pack('>2h', 1, 2), struct.pack('>i', True), struct.pack('>f', 3), struct.pack('>'),
           struct.unpack('>bBhHiIqQ', b'\xff\xff\xff\xfe\xff\xff\xff\xff\xff\xfd\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xfc\xff\xff\xff\xff\xff\xff\xff\xff'), struct.unpack('<q', b'\x01\x00\x00\x00\x00\x00\x00\x40'), struct.unpack('>fd', struct.pack('>fd', 1.1, 1.1)), struct.unpack('5p', b'\x03abcd'), struct.unpack('3s?c', b'abc\x01z'), struct.unpack('>d', b'\x7f\xf0\0\0\0\0\0\0'),
           struct.calcsize('bi'), struct.calcsize('ib0i'), struct.calcsize('=bi'), struct.calcsize('>i 2h'), struct.calcsize('P') == struct.calcsize('n'), struct.unpack_from('>H', b'abcd', 1), struct.unpack_from('>H', b'abcd', -2), list(struct.iter_unpack('>H', b'abcd'))]
    s = struct.Struct('>Hb')
    out += [s.size, s.format, s.pack(1, 2), s.unpack(b'\x00\x01\x02'), s.unpack_from(b'\x00\x00\x01\x02', offset=1)]
    for g in (lambda: struct.pack('b', 200), lambda: struct.pack('>B', -1), lambda: struct.pack('>q', 2**70), lambda: struct.pack('>Q', -1), lambda: struct.pack('I', 2**32), lambda: struct.pack('>i', 'a'), lambda: struct.pack('>i', 1.5), lambda: struct.pack('>f', 'a'), lambda: struct.pack('>f', 1e300), lambda: struct.pack('4s', 'ab'), lambda: struct.pack('c', b'ab'), lambda: struct.pack('z', 1), lambda: struct.pack('3', 1), lambda: struct.pack('ii', 1),
              lambda: struct.unpack('i', b'ab'), lambda: struct.unpack_from('i', b'abcde', 3), lambda: struct.unpack_from('i', b'abcde', -9), lambda: struct.unpack_from('i', b'abcde', -2), lambda: struct.calcsize('>nn'), lambda: list(struct.iter_unpack('>H', b'abc')), lambda: struct.calcsize('2 h'), lambda: list(struct.iter_unpack('>', b'abc'))):
        try:
            out.append(g())
        except (struct.error, OverflowError) as e:
            out.append((type(e).__name__, str(e)))
    return '\n'.join(repr(x) for x in out)
''',
    'isinstance_decimal': '''\
from decimal import Decimal
from fractions import Fraction
def f():
    return repr([isinstance(x, (Decimal, Fraction)) for x in (1, 1.5, 'a', None, [1])] + [isinstance(1, (int, Decimal)), isinstance(1.5, Decimal)])
''',
    'bytearray_basic': r'''
def f():
    b = bytearray(b'abc')
    alias = b
    b.append(100); b.extend(b'ef'); b.extend([0, 255]); b.insert(0, 1); b.insert(-1, 2)
    b += b'xy'
    out = [b, alias is b, len(b), b[0], b[-1], b[1:4], b[::-2], b.pop(), b.pop(0), b.copy() is b, b.copy() == b]
    b[0] = 65; b[1:3] = b'ZZZZ'; b[-2:] = []; out.append(bytes(b))
    b[::2] = bytes(len(b[::2])); out.append(bytes(b))
    del b[0]; del b[1:3]; out.append(bytes(b))
    b.reverse(); b.remove(0); out.append(bytes(b))
    b *= 2; out.append(bytes(b)); b.clear(); out += [bytes(b), bool(b), bool(bytearray(1))]
    out += [bytearray(), bytearray(3), bytearray('h\u00e9', 'utf-8'), bytearray([1, 2]), bytearray(range(3)), bytearray(bytearray(b'q')), bytearray(b"it's"), str(bytearray(b'a"\n'))]
    out += [list(bytearray(b'ab')), 97 in bytearray(b'ab'), b'ab' in bytearray(b'xab'), bytearray(b'ab') in b'xab', [x + 1 for x in bytearray(b'ab')], bytes(bytearray(b'ab')), tuple(reversed(bytearray(b'ab'))), sorted(bytearray(b'ba')), sum(bytearray(b'ab'))]
    return '\n'.join(repr(x) for x in out)
''',
    'bytearray_compare': r'''
def f():
    a = bytearray(b'ab')
    out = [a == b'ab', b'ab' == a, a == bytearray(b'ab'), a != b'ab', a == 'ab', a == [97, 98], a < b'b', b'a' < a, a >= bytearray(b'ab'), a is bytearray(b'ab')]
    out += [a + b'c', b'c' + a, a + a, a * 2, 2 * a, b'ab' * 2, type(a), type(a) is bytearray, type(b'c' + a), type(a + b'c'), isinstance(a, bytearray), isinstance(a, bytes), isinstance(b'', bytearray), isinstance(a, (bytes, bytearray)), bytearray.__name__, issubclass(bytearray, bytes)]
    out += [int.from_bytes(a, 'big'), b''.join([a, b'c']), type(b''.join([a])), bytearray(b',').join([b'a', a]), a.join([]), max(a), str(a, 'ascii'), str(b'\xc3\xa9', 'utf-8')]
    out += [bytearray.fromhex('0aFF'), bytes.fromhex('0a ff'), type(bytearray.fromhex('')), bytearray.maketrans(b'a', b'b') == bytes.maketrans(b'a', b'b'), a.translate(bytes.maketrans(b'a', b'z')), b'abc'.translate(None, a)]
    return '\n'.join(repr(x) for x in out)
''',
    'bytearray_errors': r'''
def f():
    b = bytearray(b'abc')
    def set_item(k, v):
        b[k] = v
    def add(x):
        c = b + x
    out = []
    for g in (lambda: b.append(256), lambda: b.append(-1), lambda: b.append('a'), lambda: b.append(1.5), lambda: b.extend('ab'), lambda: b.extend([300]), lambda: b.extend(5), lambda: b.pop(9), lambda: bytearray().pop(), lambda: b.remove(1), lambda: b[9], lambda: b['a'], lambda: set_item(9, 1), lambda: set_item(0, 256), lambda: set_item(0, 'a'), lambda: set_item(slice(0, 2), 'ab'), lambda: set_item(slice(0, 3, 2), b'a'),
              lambda: hash(b), lambda: {b}.pop() if False else hash(b), lambda: add('a'), lambda: add([1]), lambda: b < 'a', lambda: bytearray('a'), lambda: bytearray(-1), lambda: bytearray([256]), lambda: bytearray(1.5), lambda: bytearray(['a']), lambda: b.index(b'z'), lambda: b.nothing, lambda: b.find('a'), lambda: b.startswith('a'), lambda: b.split(b''), lambda: bytes([256]), lambda: bytes(-1), lambda: bytes(1.5), lambda: b'a'.index(b'z'), lambda: b.join(['a']), lambda: b'a'[5], lambda: bytes([1, 'a']),
              lambda: 'a' in b, lambda: 300 in b, lambda: b.count('a')):
        try:
            out.append(g())
        except Exception as e:
            out.append((type(e).__name__, str(e)))
    out.append(b)
    return '\n'.join(repr(x) for x in out)
''',
    'bytes_all_methods': r'''
def f():
    out = []
    for t in (bytes, bytearray):
        s = t(b'  Hello, World-hello\t')
        out += [s.strip(), s.lstrip(), s.rstrip(), s.strip(b' \tH'), s.upper(), s.lower(), s.swapcase(), s.title(), s.strip().capitalize(), s.find(b'l'), s.find(b'l', 5), s.find(b'l', 5, 7), s.rfind(b'l'), s.rfind(b'z'), s.find(108), s.index(b'o'), s.rindex(b'o'), s.count(b'l'), s.count(b'l', 6), s.count(b''), s.count(108)]
        out += [s.split(), s.split(None, 1), s.split(b','), s.split(b'l', 2), s.rsplit(b'l', 1), s.rsplit(), s.partition(b','), s.rpartition(b'l'), s.partition(b'zz'), s.rpartition(b'zz'), t(b'a\nb\r\nc\rd\x0be').splitlines(), t(b'a\nb').splitlines(True), s.replace(b'l', b'LL'), s.replace(b'l', b'', 1), t(b'ab').replace(b'', b'-')]
        w = t(b'ab')
        out += [w.center(5), w.ljust(4, b'.'), w.rjust(4), t(b'-7').zfill(5), t(b'a\tb').expandtabs(4), w.removeprefix(b'a'), w.removesuffix(b'b'), w.removesuffix(b'x'), w.startswith(b'a'), w.startswith((b'x', b'ab')), w.startswith(b'b', 1), w.endswith(b'b'), w.endswith(b'a', 0, 1), w.isalpha(), w.isalnum(), w.isdigit(), w.islower(), w.isupper(), w.isspace(), w.isascii(), t(b'\x80').isascii(), t(b'\xe9').isalpha(), t(b'\xe9').upper(), t(b'Ab Cd').istitle(), t(b' \x0b\x0c').isspace(), t(b'\x1c').isspace(), w.hex(), t(b'abcde').hex('-'), t(b'abcde').hex(':', 2), t(b'\xc3\xa9').decode(), t(b'\x00a\xff').split(b'a'), t(b'\xa0a\x85').strip(), t(b'\x00\x00').rstrip(b'\x00')] if t is bytes else [w.center(5), w.ljust(4, b'.'), t(b'\x00a\xff').split(b'a'), w.hex(), t(b'abc').decode('ascii')]
    return '\n'.join(repr(x) for x in out)
''',
    'bytearray_modules': r'''
import base64, binascii, copy, io, json, struct
from collections.abc import MutableSequence, Sequence, Hashable, Iterable
def f():
    b = bytearray(b'\x01\x02\x03\x04')
    out = [struct.unpack('>I', b), struct.unpack_from('>H', b, 1), struct.pack('2s', bytearray(b'zz')), base64.b64encode(b), binascii.hexlify(b), json.loads(bytearray(b'[1]')), io.BytesIO(b).read(2)]
    struct.pack_into('>H', b, 1, 0xfffe); out.append(bytes(b))
    s = io.BytesIO(); s.write(b); out.append(s.getvalue())
    c = bytearray(3); r = io.BytesIO(b'xyzw'); out += [r.readinto(c), c, r.readinto(c), c, r.readinto(c)]
    d = {'k': b}; e = copy.deepcopy(d); g = copy.copy(b); b.append(9); out += [len(e['k']), len(g), len(d['k'])]
    out += [isinstance(b, MutableSequence), isinstance(b, Sequence), isinstance(b, Hashable), isinstance(b, Iterable), isinstance(b'', MutableSequence)]
    for h in (lambda: struct.pack_into('>H', b, 9, 1), lambda: struct.pack_into('>H', b'abc', 0, 1), lambda: json.dumps(b)):
        try:
            out.append(h())
        except (struct.error, TypeError) as x:
            out.append((type(x).__name__, str(x)))
    match b:
        case bytearray(): out.append('matched')
    first, *rest = bytearray(b'abc'); out += [first, rest]
    return '\n'.join(repr(x) for x in out)
''',
    'bytearray_subclass': r'''
class Buf(bytearray):
    def add_twice(self, x):
        self.append(x); self.append(x)
        return self
def f():
    b = Buf(b'a')
    b.add_twice(98)
    b[0] = 99; b += b'z'
    return repr([bytes(b), len(b), b == b'cbbz', isinstance(b, bytearray), isinstance(b, Buf), b[1], b[1:], list(b), b.find(b'z'), b.upper(), type(b).__name__, b'' + b, 99 in b])
''',
    'memoryview_basic': r'''
def f():
    b = bytearray(b'abcdef')
    m = memoryview(b)
    out = [len(m), m.itemsize, m.nbytes, m.format, m.readonly, memoryview(b'a').readonly, m[0], m[-1], bytes(m[1:3]), m[1:4].tobytes(), m.tolist(), m == b'abcdef', b'ab' == m[:2], m[::2].tobytes(), m.hex(), m.obj is b, list(m[:2]), isinstance(m, memoryview), isinstance(b, memoryview), type(m).__name__]
    m[0] = 90; m[1:3] = b'YY'; out.append(bytes(b))
    m[2:][1] = 33; out.append(bytes(b))
    c = bytearray(); c.extend(m[:2]); c += m[2:3]; out += [c, b''.join([m[:1], b'-']), bytearray(m[4:]), int.from_bytes(m[:2], 'big'), 90 in m]
    with memoryview(b'xy') as v:
        out.append(v.tobytes())
    def put(k, x, t=m):
        t[k] = x
    for g in (lambda: put(0, 1, memoryview(b'a')), lambda: put(slice(0, 2), b'a'), lambda: m[10], lambda: memoryview('a'), lambda: put(0, 300), lambda: memoryview(5)):
        try:
            out.append(g())
        except Exception as e:
            out.append((type(e).__name__, str(e)))
    return '\n'.join(repr(x) for x in out)
''',
    'open_text': r'''
import os
def f():
    out = []
    with open('t.txt', 'w', encoding='utf-8') as fh:
        out += [fh.write('one\ntwo\u00e9\n'), fh.writable(), fh.readable(), fh.mode, fh.name, fh.closed]
        fh.writelines(['x\n', 'y'])
        print('p', 1, file=fh)
    out.append(fh.closed)
    with open('t.txt', 'rb') as fh:
        out.append(fh.read().replace(os.linesep.encode(), b'\n'))
    with open('t.txt', encoding='utf-8') as fh:
        out += [fh.read(), fh.read(), fh.seek(0), fh.readline(), fh.read(2), fh.read(3), fh.readline(), list(fh), fh.readline()]
    with open('t.txt', encoding='utf-8') as fh:
        out.append([line.rstrip('\n') for line in fh])
    with open('t.txt', encoding='utf-8') as fh:
        out += [next(fh), fh.readlines(), fh.readlines()]
    with open('t.txt', 'a', encoding='utf-8') as fh:
        fh.write('end'); out.append(fh.tell() == os.path.getsize('t.txt') or fh.flush())
    with open('t.txt', 'r', encoding='utf-8') as fh:
        first = fh.readline(); p = fh.tell(); second = fh.readline(); fh.seek(p); out += [second == fh.readline(), fh.readline(3), fh.read()]
    open('t.txt', 'w').write('unclosed')
    out.append(open('t.txt').read())
    with open('t.txt', 'x' if not os.path.exists('t.txt') else 'w+', encoding='utf-8') as fh:
        fh.write('abc\ndef\n'); fh.seek(0); out += [fh.read(), fh.seek(0), fh.write('X'), fh.seek(0), fh.readline(), fh.seek(0, 2) > 0, fh.write('q')]
    out.append(open('t.txt', encoding='utf-8').read())
    os.remove('t.txt')
    return '\n'.join(repr(x) for x in out)
''',
    'open_newlines': r'''
import os
def f():
    out = []
    with open('n.txt', 'wb') as fh:
        fh.write(b'a\r\nb\rc\nd\r\n\r\ne')
    for nl in (None, '', '\n', '\r', '\r\n'):
        with open('n.txt', newline=nl) as fh:
            out.append(fh.readlines())
        with open('n.txt', newline=nl) as fh:
            out.append([fh.read(2), fh.read(1), fh.read()])
        with open('m.txt', 'w', newline=nl) as fh:
            fh.write('a\nb\r\nc\r')
        with open('m.txt', 'rb') as fh:
            data = fh.read()
            out.append(data if nl is not None else data == 'a\nb\r\nc\r'.replace('\n', os.linesep).encode())
    os.remove('n.txt'); os.remove('m.txt')
    return '\n'.join(repr(x) for x in out)
''',
    'open_binary': r'''
import os
def f():
    out = []
    with open('b.bin', 'wb') as fh:
        out += [fh.write(b'0123456789'), fh.tell(), fh.seek(2), fh.write(bytearray(b'XY')), fh.tell(), fh.seek(0, 2), fh.write(b'\n\x00\xff'), fh.mode, fh.name]
    with open('b.bin', 'rb') as fh:
        out += [fh.read(3), fh.tell(), fh.read(0), fh.read(), fh.read(), fh.seek(-3, 2), fh.read(), fh.seek(1), fh.seek(2, 1), fh.read(1), fh.seek(0), fh.readline(), fh.readline(), fh.readable(), fh.writable(), fh.seekable()]
        fh.seek(0); c = bytearray(4); out += [fh.readinto(c), c, fh.peek(1)[:1], fh.read(1), fh.read1(2)]
        fh.seek(100); out += [fh.read(), fh.tell()]
    with open('b.bin', 'r+b') as fh:
        out += [fh.read(2), fh.write(b'--'), fh.read(2), fh.seek(0), fh.read(), fh.truncate(5), fh.seek(0), fh.read(), fh.seek(7), fh.write(b'Z')]
    out.append(open('b.bin', 'rb').read())
    with open('b.bin', 'ab+') as fh:
        out += [fh.tell(), fh.seek(0), fh.read(3), fh.write(b'end'), fh.flush(), fh.seek(0, 2), fh.seek(0), fh.read()]
    with open('b.bin', 'ab') as fh:
        fh.write(b'1'); fh.flush(); out.append(os.path.getsize('b.bin')); fh.write(b'2')
    with open('b.bin', 'rb') as fh:
        out.append(list(fh)); out.append(fh.readlines())
    with open('b.bin', 'wb') as fh:
        fh.writelines([b'a\n', b'b\n', b'c'])
    with open('b.bin', 'rb') as fh:
        out += [[x for x in fh]]; fh.seek(0); out += [fh.readlines(1), next(fh), fh.readline(5)]
    os.remove('b.bin')
    return '\n'.join(repr(x) for x in out)
''',
    'open_errors': r'''
import io, os
def f():
    out = []
    with open('e.txt', 'w') as fh:
        fh.write('abc')
    with open('e.bin', 'wb') as fh:
        fh.write(b'\xff\xfeabc')
    done = open('e.txt'); done.close(); done.close()
    r = open('e.txt'); w = open('e2.txt', 'w'); rb = open('e.txt', 'rb'); wb = open('e3.txt', 'wb')
    for g in (lambda: open('missing.txt'), lambda: open('no-dir/x', 'w'), lambda: open('e.txt', 'x'), lambda: open('e.txt', 'q'), lambda: open('e.txt', 'rw'), lambda: open('e.txt', ''), lambda: open('e.txt', 'b'), lambda: open('e.txt', 'rbt'), lambda: open('e.txt', 'rr'), lambda: open('e.txt', 'rb', encoding='utf-8'), lambda: open('e.txt', 'rb', errors='strict'), lambda: open('e.txt', 'rb', newline=''), lambda: open('e.txt', newline='x'), lambda: open('e.txt', encoding='nope'), lambda: open([1]), lambda: open('e.txt', 5), lambda: open('e.txt', buffering=0),
              lambda: done.read(), lambda: done.readline(), lambda: list(done), lambda: done.__enter__(), lambda: r.write('a'), lambda: w.read(), lambda: rb.write(b'a'), lambda: wb.read(), lambda: w.write(b'a'), lambda: w.write(None), lambda: wb.write('a'), lambda: r.seek(1, 1), lambda: r.seek(-1), lambda: rb.seek(-1), lambda: r.nothing):
        try:
            out.append(g())
        except Exception as e:
            out.append((type(e).__name__, str(e), isinstance(e, OSError), isinstance(e, ValueError)))
    try:
        open('missing.txt')
    except OSError as e:
        out.append([type(e) is FileNotFoundError, e.errno, e.strerror, e.filename, e.args])
    try:
        w.read()
    except io.UnsupportedOperation:
        out.append('unsupported')
    try:
        os.remove('missing.txt')
    except FileNotFoundError as e:
        out.append(e.errno)
    for mode in ('strict', 'replace', 'ignore'):
        try:
            with open('e.bin', encoding='utf-8', errors=mode) as fh:
                out.append(fh.read())
        except UnicodeDecodeError as e:
            out.append(type(e).__name__)
    with open('e.bin', encoding='latin-1') as fh:
        out.append(fh.read())
    for x in (r, w, rb, wb):
        x.close()
    out.append([x.closed for x in (r, w, rb, wb)])
    for p in ('e.txt', 'e.bin', 'e2.txt', 'e3.txt'):
        os.remove(p)
    return '\n'.join(repr(x) for x in out)
''',
    'open_misc': r'''
import io, json, os
class P:
    def __fspath__(self):
        return 'j.json'
def g(path):
    with open(path) as fh:
        return fh.readline()
def f():
    out = [open is io.open, callable(open)]
    with open(P(), 'w', encoding='utf-8') as fh:
        json.dump({'a': [1, 2]}, fh)
        out += [isinstance(fh, io.TextIOWrapper), isinstance(fh, io.IOBase), isinstance(fh, io.TextIOBase), fh.encoding, type(fh).__name__]
    with open('j.json', 'rb') as fh:
        out += [json.load(fh), isinstance(fh, io.BufferedReader), isinstance(fh, io.TextIOBase), isinstance(fh, io.BufferedIOBase), type(fh).__name__, repr(fh)]
    out += [g('j.json'), g(b'j.json'), isinstance(io.StringIO(), io.TextIOBase), isinstance(io.BytesIO(), io.IOBase), isinstance('a', io.IOBase)]
    with open('j.json', 'w', encoding='utf-8-sig') as fh:
        fh.write('\u00e9\n'); fh.write('b')
    with open('j.json', encoding='utf-8-sig') as fh:
        out.append(fh.read())
    with open('j.json', encoding='utf-8') as fh:
        out.append(fh.read(1))
    with open('j.json', 'w', encoding='utf-16-le', newline='') as fh:
        fh.write('a\nb\u20ac')
    with open('j.json', 'rb') as fh:
        out.append(fh.read())
    with open('j.json', encoding='utf-16-le') as fh:
        out += [fh.readline(), fh.tell(), fh.read()]
    try:
        with open('j.json') as fh:
            raise KeyError('k')
    except KeyError:
        out.append(fh.closed)
    fh = open('j.json', 'w'); fh.write('zz'); fh.flush(); out.append(os.path.getsize('j.json')); fh.close()
    fh = io.open('j.json', 'a+'); fh.write('yy'); fh.seek(0); out.append(fh.read()); fh.close()
    try:
        with open('j.json') as fh:
            for line in fh:
                fh.tell()
    except OSError as e:
        out.append(str(e))
    os.remove('j.json')
    return '\n'.join(repr(x) for x in out)
''',
    'io_classes': r'''
import io, os
class Upper(io.StringIO):
    def write(self, s):
        return super().write(s.upper())
class Rot(io.RawIOBase):
    def __init__(self, data):
        self.data = data
    def readable(self):
        return True
    def readinto(self, b):
        n = min(len(b), len(self.data))
        b[:n] = self.data[:n]
        self.data = self.data[n:]
        return n
def f():
    out = []
    u = Upper('start'); out += [u.write('abc'), u.getvalue(), type(u).__name__, isinstance(u, io.StringIO), isinstance(u, io.TextIOBase)]
    r = Rot(b'ab\ncd'); out += [r.read(1), r.readline(), r.read(), r.read(), r.closed, r.writable()]
    r.close(); out.append(r.closed)
    b = io.BytesIO(b'one\ntwo\nthree'); c = bytearray(5)
    out += [b.readinto(c), c, b.read1(2), b.readline(), b.tell(), b.seek(-2, 2), b.read(), b.seek(0), b.readlines(5), next(b), b.getbuffer()[0], list(b), b.closed]
    b.seek(20); out += [b.read(), b.write(b'!'), b.getvalue(), b.truncate(4), b.getvalue(), b.tell()]
    with io.BytesIO() as b2:
        b2.writelines([b'x', bytearray(b'y')]); out.append(b2.getvalue())
    t = io.TextIOWrapper(io.BytesIO(b'a\r\nb\xc3\xa9\n'), encoding='utf-8')
    out += [t.readline(), t.read(1), t.read(), t.encoding, type(t.buffer).__name__]
    inner = io.BytesIO(); w = io.TextIOWrapper(inner, encoding='latin-1', newline='\r\n')
    w.write('\u00e9\nz'); w.flush(); out += [inner.getvalue(), w.detach() is inner]
    s = io.StringIO('a\nb\r\nc'); out += [s.readline(), s.readline(), s.read(1), s.tell(), s.seek(0), s.readlines(), s.readline()]
    s = io.StringIO('a\r\nb\rc', newline=None); out += [s.getvalue(), s.write('Q\r\n'), s.getvalue()]
    s = io.StringIO('a\r\nb\rc', newline=''); out += [s.readlines(), s.getvalue()]
    s = io.StringIO(); s.write('abc'); s.seek(1); s.write('X'); out += [s.getvalue(), s.truncate(1), s.getvalue(), s.readable(), s.isatty()]
    s.close()
    for g in (lambda: s.read(), lambda: s.write('a'), lambda: io.StringIO(5), lambda: io.StringIO().write(b'a'), lambda: io.BytesIO('a'), lambda: io.BytesIO().write('a'), lambda: io.BytesIO().seek(-1), lambda: io.StringIO().seek(-1), lambda: io.StringIO().seek(1, 1), lambda: io.BytesIO().fileno(), lambda: io.StringIO().nothing, lambda: io.IOBase().read, lambda: io.RawIOBase().write(b'a'), lambda: r.readline(), lambda: b2.read(), lambda: b2.getvalue(), lambda: w.read()):
        try:
            out.append(g())
        except Exception as e:
            out.append((type(e).__name__, str(e)))
    out += [issubclass(io.UnsupportedOperation, OSError), issubclass(io.BytesIO, io.BufferedIOBase), io.DEFAULT_BUFFER_SIZE > 0, io.StringIO.__name__]
    return '\n'.join(repr(x) for x in out)
''',
    'input_builtin': r'''
import io, sys
def f():
    out = []
    old = sys.stdin
    sys.stdin = io.StringIO('first\n second \n\nlast')
    try:
        out += [input(), input(), input(), input()]
        try:
            input()
        except EOFError as e:
            out.append(str(e))
        sys.stdin = io.StringIO('x\ny\nz')
        out += [sys.stdin.readline(), [line for line in sys.stdin]]
    finally:
        sys.stdin = old
    out.append(callable(input))
    return '\n'.join(repr(x) for x in out)
''',
    'fraction_basic': r'''
from fractions import Fraction as F
import math, numbers, operator, copy
def f():
    a = F(3, 4); b = F('-5/6'); out = []
    out += [a, b, str(a), str(F(6, 3)), F(), F(5), F(True), F('1.25'), F(' 7e-2 '), F('+3'), F('1_000/3'), F('.5'), F('2.'), F(0.1), F(1.5), F(F(2, 4), F(3)), F(6, -4), F(numerator=2, denominator=6)]
    for op in (operator.add, operator.sub, operator.mul, operator.truediv, operator.floordiv, operator.mod, divmod):
        out += [op(a, b), op(a, 2), op(2, a), op(a, 0.5), op(0.5, a)]
    out += [a ** 2, a ** -2, b ** 3, b ** -1, a ** 0, a ** 0.5, 2 ** a, 2 ** F(3), a ** F(2), a ** F(1, 2), F(4, 9) ** F(1, 2), 2.0 ** a]
    out += [-a, +a, abs(b), int(b), float(a), bool(F(0)), bool(a), math.floor(b), math.ceil(b), math.trunc(b), round(b), round(F(5, 2)), round(F(7, 2)), round(F(1234, 1000), 2), round(F(1250), -2), complex(a)]
    out += [a == 0.75, a == F(3, 4), a == 1, F(2) == 2, 2 == F(2), a != b, a < 1, a > b, a <= 0.75, 1 > a, 0.5 < a, a == 'x', a < float('inf'), sorted([a, b, 0, 0.1])]
    out += [a.numerator, b.denominator, a.as_integer_ratio(), a.is_integer(), F(4, 2).is_integer(), F('3.1415926535897932').limit_denominator(1000), F(math.pi).limit_denominator(10), F.from_float(0.25), a.conjugate(), a.real, a.imag]
    out += [hash(F(2)) == hash(2), hash(F(1, 2)) == hash(0.5), {F(1, 2): 'h'}[0.5], len({F(1), 1, 1.0}), hash(F(1, 3)), hash(F(-1, 3))]
    out += [isinstance(a, numbers.Rational), isinstance(a, numbers.Number), isinstance(a, numbers.Integral), copy.copy(a) == a, copy.deepcopy(a) == a]
    out += [sum([F(1, 10)] * 10), sum([0.5, F(1, 2)]), min(a, b), max(a, b, 2), F(2 ** 80, 3 ** 40), F(10 ** 30, 7) + 1, math.fsum([a, b]), F(1, 3) + 1j, math.sqrt(F(1, 4)), math.prod([a, b])]
    c = a; c += 1; out += [c, a]
    class G(F):
        pass
    out += [G(1, 2) + 1, type(G(1, 2)).__name__, repr(G(1, 2)), '%s' % a, '%.3f' % a, f'{a!s:>6}|']
    return '\n'.join(repr(x) for x in out)
''',
    'fraction_format': r'''
from fractions import Fraction as F
def f():
    out = []
    for x in (F(1, 3), F(-22, 7), F(0), F(1, 2), F(5, 2), F(123456789, 1000), F(1, 1000000), F(10)):
        for spec in ('', '.2f', '.0f', '+.3f', '08.2f', ',.1f', '.3e', '.2E', '.3g', 'g', '.1%', '>12', '<10|'[:3], '^9.1f', '#.0f', 'f', 'e', '_.2f', '*^12.2f', ' .1f', 'z.0f', '+', '#', ',', '=+12.3f'):
            out.append(format(x, spec))
    return '\n'.join(out)
''',
    'fraction_errors': r'''
from fractions import Fraction as F
import math
def f():
    out = []
    a = F(3, 4)
    for g in (lambda: F(1, 0), lambda: F('a'), lambda: F('1/0'), lambda: F('1/2/3'), lambda: F(''), lambda: F(1.5, 2), lambda: F('1', 2), lambda: F(float('nan')), lambda: F(float('inf')), lambda: a / 0, lambda: a // F(0), lambda: a % 0, lambda: a + 'x', lambda: a < 'x', lambda: F(0) ** -1, lambda: a.limit_denominator(0), lambda: a.nothing, lambda: F.from_float('a'), lambda: format(a, 'd'), lambda: a < 1j, lambda: 1 / F(0)):
        try:
            out.append(g())
        except Exception as e:
            out.append((type(e).__name__, str(e)))
    try:
        a.numerator = 5
    except AttributeError as e:
        out.append('read-only')
    return '\n'.join(repr(x) for x in out)
''',
    'repr_nonprintable': r'''
def f():
    return '\n'.join(repr(x) for x in ['\x01\x1f\x7f\x85\xa0\xad', '\u200b\u2028\ufeff', '\ue000\U000e0001\U00100000', '\u00e9\u4e2d\U0001f600', '\x1b[0m', ['\x07'], (0.5).as_integer_ratio(), (3).as_integer_ratio(), hash(0.5), hash(-2.75), hash(1e300)])
''',
    'float_exact': r'''
import math
def f():
    out = [int(1e23), int(1e300), int(-1.7976931348623157e308), math.floor(1e25), math.ceil(-3e40), round(1e23), 1e23 // 1, divmod(1e23, 7), hash(1e200), 10**23 == 1e23, {10**22: 'x'}.get(1e22), 2**100 == 2.0**100]
    out += [1 % 0.1, 5.3 % 0.1, -1 % 0.1, 1 // 0.1, divmod(-7.5, 2), divmod(7.5, -2.0), 1e300 % 7, 5.0 % float('inf'), -5.0 % float('inf'), -5.0 // float('inf'), -0.0 % 3, 6.0 % -3, 0.3 // 0.1, divmod(1e-320, 3e-323), 5e-324, 2.5e-320, -1e-323]
    out += [2**53 + 1 == 2.0**53, 2**53 + 1 > 2.0**53, 2.0**53 < 2**53 + 1, 10**400 > 1e308, 10**400 < float('inf'), -10**400 < 0.5, sorted([2**53 + 1, 2.0**53, 2**53 - 1])]
    for x in (1e23, 1.5e300, 0.1, 1/3, 5e-324, 123456.789, 2.0**70, 0.5):
        out += [f'{x:.0f}'[:60], f'{x:.25f}'[-40:], '%.30e' % x, f'{x:.20g}', f'{x:,.1f}'[:50], '%.22f' % x if x < 1 else '']
    return '\n'.join(repr(x) for x in out)
''',
    'float_text': r'''
import ast
import json
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    out = [93.617089 == 93617089 / 1000000, 86521690927e15.as_integer_ratio(), 3941878152387e-9.as_integer_ratio(), 0.9236205677220981.as_integer_ratio(), 1e28.as_integer_ratio(), 1e-300, 1.7976931348623157e308, 2.2250738585072014e-308, 5e-324, 1e999]
    texts = ['93.617089', '86521690927e15', '0.9236205677220981', '1e300', '-1.7976931348623157e308', '5e-324', '9007199254740993', '1_0.5_0', ' 1.5 ', '.5', '5.', '1e5', 'nan', '-inf', '1__0', '_1', '1_', '1_.5', '0x10', '1L', '1d5', '1e', '.', '', 'NA', '1 2']
    out += [attempt(lambda: float(t)) for t in texts]
    out += [json.loads('[93.617089, 1e300, 0.9236205677220981]'), ast.literal_eval('[93.617089, 1e300]'), round(93.6170890001, 6), complex('1e300+93.617089j'), complex('5e-324j'), complex('2')]
    out += [attempt(lambda: complex(t)) for t in ('j', '-j', '1+j', '(1-2.5e-3j)', ' 1e+5j ', '3-1e-7j', '2+', '1+-2j', '', '1 + 2j')]
    out += [float(2**54 + 3), float(-2**54 - 3), 2**54 + 3 + 0.0, (2**54 + 3) * 1.0, (2**54 + 3) / 1, 1e300 * 93.617089]
    return '\n'.join(repr(x) for x in out)
''',
    'shlex_module': r'''
import io
import shlex

class Upper(shlex.shlex):
    def get_token(self):
        token = super().get_token()
        return token.upper() if token else token

def attempt(call):
    try:
        return call()
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)

def f():
    out = []
    for s in ['a b  c', "a 'b c' d", 'a "b \\" c" d', "x\\ y z", "'' a", 'a#b #c', "it''s", 'k="v w" ; q', 'a "b', 'a\\', 'caf\u00e9 x', '"a\\n$b"', 'a\nb\tc', '', '--opt=1 a/b.c']:
        out.append(attempt(lambda: shlex.split(s)))
        out.append(attempt(lambda: shlex.split(s, comments=True)))
        out.append(attempt(lambda: shlex.split(s, posix=False)))
        out.append(attempt(lambda: list(shlex.shlex(s))))
        out.append(attempt(lambda: list(shlex.shlex(s, posix=True))))
        out.append(attempt(lambda: list(shlex.shlex(s, punctuation_chars=True))))
    out.append(attempt(lambda: shlex.split(None)))
    out += [shlex.quote(s) for s in ['', 'a', 'a b', "it's", 'a/b-c_d.e@f%+=:,', '\u00e9', '$x']]
    out.append(shlex.join(['a b', "c'd", 'e']))
    lexer = shlex.shlex(io.StringIO('NAME="Ubuntu"\n# note\nID=ubuntu\nV="22.04 LTS"\n'), posix=True)
    lexer.whitespace_split = True
    out += [lexer.posix, lexer.eof, lexer.whitespace, lexer.quotes, lexer.commenters, lexer.punctuation_chars, len(lexer.wordchars)]
    out += [list(lexer), lexer.lineno, lexer.get_token(), lexer.token, lexer.state]
    lexer = shlex.shlex('a && b||c >out (d;e) f~g', punctuation_chars=True)
    out += [list(lexer), '~' in lexer.wordchars, lexer.punctuation_chars, lexer.eof]
    lexer = shlex.shlex('one two', infile='in.txt')
    first = lexer.get_token()
    lexer.push_token(first)
    lexer.push_token('zero')
    out += [list(lexer), lexer.error_leader(), lexer.error_leader('g', 7), lexer.infile]
    lexer = shlex.shlex('b c')
    lexer.push_source('a', 'sub')
    out += [lexer.infile, list(lexer), lexer.infile]
    lexer = shlex.shlex('a|b,c', punctuation_chars='|')
    lexer.whitespace += ','
    lexer.whitespace_split = True
    out += [list(lexer), list(Upper('ab cd')), next(iter(shlex.shlex('q r')))]
    return '\\n'.join(repr(x) for x in out)
''',
    'random_seed_types': r'''
import random
def f():
    out = []
    for seed in [b'ab', bytearray(b'ab'), 1.5, -2.25, 2.0, 1e300, True, 'x', -7]:
        random.seed(seed)
        out.append(random.random())
    try:
        random.seed([1])
    except TypeError as e:
        out.append(str(e).replace('\\n', ' '))
    return repr(out)
''',
    'colorize_module': r'''
import os
from _colorize import can_colorize, decolor, get_theme, get_colors, ANSIColors
def f():
    out = []
    saved = {k: os.environ.pop(k, None) for k in ('NO_COLOR', 'FORCE_COLOR', 'PYTHON_COLORS', 'TERM')}
    try:
        os.environ['FORCE_COLOR'] = '1'
        out.append(can_colorize())
        os.environ['NO_COLOR'] = '1'
        out.append(can_colorize())
        os.environ['PYTHON_COLORS'] = '0'
        out.append(can_colorize())
        theme = get_theme(force_color=True).argparse
        plain = get_theme(force_no_color=True).argparse
        text = theme.usage + 'usage: ' + theme.prog + 'x' + theme.reset
        out += [text, decolor(text), plain.usage, plain.reset, get_theme().argparse.heading]
        out += [theme.long_option, theme['label'], sorted(theme), len(theme)]
        out += [get_colors(colorize=True).RED, get_colors().RED, ANSIColors.BOLD_CYAN]
    finally:
        for k in ('NO_COLOR', 'PYTHON_COLORS', 'FORCE_COLOR'):
            os.environ.pop(k, None)
        for k, v in saved.items():
            if v is not None:
                os.environ[k] = v
    return repr(out)
''',
    'instance_dict_live': '''\
import copy
class A:
    k = 9
    def __init__(self, **kw):
        self.zeta = 1
        self.alpha = 2
        self.__dict__.update(kw)
    @property
    def p(self):
        return 'prop'
class E(Exception):
    pass
def f():
    a = A(mid=3, beta=4)
    d = a.__dict__
    out = [vars(a), list(d), a.mid]
    a.new = 5
    out += [d['new'], len(d), 'new' in d, 'k' in d, d.get('k'), d is not None]
    d['via'] = 6
    out += [a.via, d.pop('zeta'), hasattr(a, 'zeta'), d.setdefault('alpha', 0), d.setdefault('omega', 7), a.omega]
    del a.alpha
    del d['mid']
    out += [dict(d), sorted(d.items()), d == {'beta': 4, 'new': 5, 'via': 6, 'omega': 7}, repr(d)]
    d['p'] = 1
    out += [a.p, d['p'], d.popitem(), list(d.values())]
    a.beta = 8
    out.append(list(d.items()))
    a.alpha = 'again'
    out.append(vars(a))
    snapshot = d.copy()
    a.extra = 1
    out += ['extra' in snapshot, {**d}]
    b = copy.copy(a)
    b.extra = 2
    out += [a.extra, list(vars(b))]
    a.__dict__ = {'q': 1, 'b': 2}
    out += [a.q, vars(a), hasattr(a, 'extra')]
    vars(a).clear()
    out += [vars(a), hasattr(a, 'q')]
    try:
        vars(a)['nope']
    except KeyError as e:
        out.append(repr(e))
    e = E(1, 2)
    out.append(vars(e))
    e.tag = 1
    out.append(vars(e))
    return '\\n'.join(repr(x) for x in out)
''',
    'textwrap_all': '''\
import textwrap
def attempt(g):
    try:
        return g()
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    t = "Hello there -- you goof-ball, use the -b option! It's a (well-known) 'fact',  that\\tlong words like supercalifragilisticexpialidocious break."
    out = []
    for w in (1, 5, 12, 20, 40, 200):
        out.append(attempt(lambda: textwrap.wrap(t, w)))
        out.append(textwrap.fill(t, w, initial_indent='* ' if w > 5 else '', subsequent_indent='  ' if w > 5 else ''))
    out.append(textwrap.wrap(t, 20, break_long_words=False))
    out.append(textwrap.wrap(t, 20, break_on_hyphens=False))
    out.append(textwrap.wrap(t, 20, drop_whitespace=False))
    out.append(textwrap.wrap('a\\nb  c\\n\\nd. E f.  G', 6, replace_whitespace=False))
    out.append(textwrap.wrap('End one. Start two! Really?  Yes "ok." Go', 60, fix_sentence_endings=True))
    out.append(textwrap.wrap(t, 20, max_lines=2))
    out.append(textwrap.wrap(t, 14, max_lines=1, placeholder='...'))
    out.append(attempt(lambda: textwrap.wrap(t, 3, max_lines=1)))
    out.append(attempt(lambda: textwrap.wrap(t, 0)))
    out += [textwrap.wrap('', 5), textwrap.wrap('   ', 5), textwrap.fill('', 5)]
    out += [textwrap.shorten('Hello  world!', width=12), textwrap.shorten('Hello  world!', width=11)]
    out.append(textwrap.shorten('Hello world', width=10, placeholder='...'))
    w = textwrap.TextWrapper(width=10, tabsize=4)
    out += [w.wrap('a\\tb c d e f g'), w.width, w.tabsize]
    w.width = 5
    out += [w.fill('a\\tb c d e f g'), textwrap.wrap('caf\\u00e9 na\\u00efve co-op\\u2014x y', 5)]
    out += [textwrap.indent('a\\n\\n b\\n', '> '), textwrap.dedent('  a\\n    b\\n')]
    return '\\n'.join(repr(x) for x in out)
''',
    'unicodedata_module': '''\
import unicodedata as u
def attempt(g):
    try:
        return g()
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    out = [u.unidata_version]
    chars = 'aZ5 \\u00e9\\u0301\\u05d0\\u0661\\u00bd\\u2167\\u4e2d\\uac01\\u3042\\uff21(\\u20ac\\u200d\\U0001f600\\u0378\\U00020001\\U00017001\\ufb01\\u0f43\\u212b'
    for c in chars:
        out.append([u.name(c, None), u.category(c), u.bidirectional(c), u.combining(c), u.mirrored(c),
                    u.east_asian_width(c), u.decomposition(c), u.numeric(c, None), u.decimal(c, None), u.digit(c, None)])
    out += [attempt(lambda: u.name('\\n')), u.name('\\n', ''), attempt(lambda: u.numeric('a')),
            attempt(lambda: u.decimal('a')), attempt(lambda: u.digit('a')), attempt(lambda: u.category('ab'))]
    out += [u.lookup('GREEK SMALL LETTER ALPHA'), u.lookup('greek small letter beta'), attempt(lambda: u.lookup('NO SUCH')),
            u.lookup('CJK UNIFIED IDEOGRAPH-4E2D'), u.lookup('HANGUL SYLLABLE GAG')]
    texts = ['', 'plain', 'e\\u0301', '\\u00e9', '\\u212b', '\\ufb01x', '\\u1e9b\\u0323', 'q\\u0307\\u0323', '\\uac01', '\\u1100\\u1161\\u11a8',
             '\\u0f43', '\\u2126 \\u00bd', '\\u0958', 'a\\u0315\\u0300\\u05ae\\u0300b', '\\u0344', '\\uff76\\uff9e', '\\ufdfa']
    for form in ('NFC', 'NFD', 'NFKC', 'NFKD'):
        out.append([ascii(u.normalize(form, t)) for t in texts])
        out.append([u.is_normalized(form, t) for t in texts])
    out.append(attempt(lambda: u.normalize('NFX', 'a')))
    return '\\n'.join(ascii(x) for x in out)
''',
    'codecs_classes': '''\
import codecs, io
def attempt(g):
    try:
        return g()
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
class Up(codecs.Codec):
    def encode(self, data, errors='strict'):
        return data.upper().encode('ascii'), len(data)
    def decode(self, data, errors='strict'):
        return bytes(data).decode('ascii').lower(), len(data)
class UpInc(codecs.BufferedIncrementalEncoder):
    def _buffer_encode(self, data, errors, final):
        n = len(data) if final else len(data) - len(data) % 3
        return data[:n].upper().encode('ascii'), n
class UpDec(codecs.BufferedIncrementalDecoder):
    def _buffer_decode(self, data, errors, final):
        n = len(data) if final else len(data) - len(data) % 2
        return data[:n].decode('ascii').lower(), n
class UpWriter(Up, codecs.StreamWriter):
    pass
class UpReader(Up, codecs.StreamReader):
    pass
seen = []
def search(name):
    seen.append(name)
    if name != 'up_case':
        return None
    return codecs.CodecInfo(name='upcase', encode=Up().encode, decode=Up().decode, incrementalencoder=UpInc,
                            incrementaldecoder=UpDec, streamwriter=UpWriter, streamreader=UpReader)
codecs.register(search)
def f():
    out = ['aBc'.encode('up-case'), b'ABC'.decode('Up_Case'), codecs.encode('x', 'up_case'), codecs.decode(b'X', 'up_case'), seen[:1]]
    info = codecs.lookup('up-case')
    out += [info.name, len(info), info[0]('q'), isinstance(info, tuple), info.streamreader is UpReader]
    out.append(attempt(lambda: 'a'.encode('nope_at_all')))
    e = info.incrementalencoder()
    out += [e.encode('abcd'), e.getstate(), e.encode('e'), e.encode('', True), e.getstate(), e.errors]
    d = codecs.getincrementaldecoder('up_case')('ignore')
    out += [d.decode(b'ABC'), d.getstate(), d.decode(b'', final=True), d.errors]
    d.decode(b'X'); d.reset(); out.append(d.getstate())
    raw = io.BytesIO()
    w = info.streamwriter(raw)
    w.write('one\\ntwo\\n'); w.writelines(['th', 'ree'])
    out.append(raw.getvalue())
    raw.seek(0)
    r = info.streamreader(raw)
    out += [r.readline(), r.read(2), r.read(), r.read()]
    raw.seek(0)
    out += [list(info.streamreader(raw)), info.streamreader(io.BytesIO(b'A\\nB')).readlines()]
    out += [attempt(lambda: codecs.Codec().encode('a')), attempt(lambda: codecs.lookup('nope'))]
    u8 = codecs.lookup('UTF8')
    out += [u8.name, codecs.lookup('latin1').name, codecs.lookup('ascii').name, u8.encode('\\u00e9'), u8.decode(b'\\xc3\\xa9')]
    d = codecs.getincrementaldecoder('utf-8')('replace')
    out += [d.decode(b'a\\xe2\\x82'), d.getstate(), d.decode(b'\\xac!'), d.decode(b'\\xe2', True)]
    d = codecs.getincrementaldecoder('utf-8')()
    out.append(attempt(lambda: d.decode(b'\\xff')))
    out += [codecs.getencoder('ascii')('ab'), codecs.getdecoder('utf-8')(b'ab'), codecs.getreader('utf-8')(io.BytesIO(b'\\xc3\\xa9\\nz')).readline()]
    w = codecs.getwriter('utf-8')(raw); raw.truncate(0); raw.seek(0); w.write('\\u20ac'); out.append(raw.getvalue())
    out += [codecs.BOM_UTF8, codecs.BOM_UTF16_LE, codecs.BOM_UTF16_BE, codecs.encode('a\\u00e9'), codecs.decode(b'a')]
    words = ['', 'abc', 'b\\u00fccher', '\\u4e2d\\u6587', 'a-\\u00fc-b', '\\U0001f600x', '\\u00fc\\u00fc\\u00e4']
    enc = [x.encode('punycode') for x in words]
    out += [enc, [x.decode('punycode') == y for x, y in zip(enc, words)]]
    out += [attempt(lambda: b'bcher-kv'.decode('punycode')), attempt(lambda: b'a-!!'.decode('punycode')), attempt(lambda: b'\\xff-a'.decode('punycode'))]
    codecs.unregister(search)
    out.append(attempt(lambda: 'a'.encode('up_case')))
    return '\\n'.join(ascii(x) for x in out)
''',
    'array_module': '''\
from array import array
import bisect, copy
def attempt(g):
    try:
        return g()
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    a = array('I', (3, 1, 4, 1, 5))
    out = [a, a.typecode, a.itemsize, len(a), a[0], a[-1], a[1:3], list(a), 4 in a, a.index(4), a.count(1)]
    a.append(9); a.extend([2, 6]); a.extend(array('I', [7])); a.insert(1, 8); a.remove(1)
    out += [a, a.pop(), a.pop(0), a, a.tolist(), bisect.bisect_right(array('I', [1, 3, 5, 4000000000]), 3)]
    a.reverse(); a[0] = 10; del a[1]; a[1:2] = array('I', [20, 21])
    out += [a, a + array('I', [1]), a * 2, a == array('I', a), a == a.tolist(), a < array('I', [11])]
    b = copy.copy(a); b += array('I', [5]); out += [len(a), len(b), array('d'), array('d', [1, 2.5]), array('f', [0.1])[0]]
    out += [array('h', [1, -2]).tobytes(), array('H', b'\\x01\\x00\\x02\\x00'), array('q', [2**40, -1]), array('Q', [2**64 - 1])]
    c = array('i'); c.frombytes(b'\\x01\\x00\\x00\\x00\\xff\\xff\\xff\\xff'); c.fromlist([7]); out.append(c)
    for g in (lambda: array('b', [300]), lambda: array('B', [-1]), lambda: array('h', [1.5]), lambda: array('I', [-1]),
              lambda: array('Q', [-1]), lambda: array('q', [2**70]), lambda: array('z'), lambda: a[99], lambda: array('i').pop(),
              lambda: a.remove(12345), lambda: a.index(12345), lambda: array('d', ['x']), lambda: a.extend(array('d')),
              lambda: a + [1], lambda: array('H', b'abc'), lambda: a.append('q')):
        out.append(attempt(g))
    out += [isinstance(a, array), bool(array('i')), sorted(a), max(a), [x * 2 for x in a], type(a).__name__]
    return '\\n'.join(repr(x) for x in out)
''',
    'keyword_and_literal_eval': '''\
import keyword, ast
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__
def f():
    out = [keyword.iskeyword('class'), keyword.iskeyword('match'), keyword.issoftkeyword('match'), keyword.iskeyword('True'), len(keyword.kwlist), keyword.softkwlist]
    good = ["1", " 12_000 ", "0xFF", "0o17", "0b101", "-3", "+4", "1.5e3", ".5", "5.", "1_0.0_1", "'a'", '"b\\\\n"', "r'\\\\n'", "b'x\\\\x00\\\\xff'", "'a' 'b'",
            "[1, 2, [3]]", "(1,)", "()", "(1)", "1, 2", "{}", "{'a': 1, 'b': (2, None)}", "{1, 2}", "set()", "True", "None", "'\\\\u00e9\\\\N{BULLET}\\\\x41\\\\101'",
            "\\'\\'\\'tri\\nple\\'\\'\\'", "[1,\\n 2, # note\\n 3]", "'\\\\\\nx'", "123456789012345678901234567890", "u'x'", "[]", "[1,]", "{'a': [1.0, -2]}", "'\\\\q'"]
    bad = ["", "a", "1 +", "[1", "1 2", "f(1)", "'abc", "__import__('os')", "{1: }", "[,]", "1 + 1", "not True", "{1, 2: 3}", "01", "b'é'", "f'x'", "a.b", "1__0", ")", "'a' b'b'", "...x", "--", "\\t"]
    for s in good + bad:
        out.append(s + ' -> ' + attempt(lambda: ast.literal_eval(s)))
    return '\\n'.join(str(x) for x in out)
''',
    'urllib_parse': '''\
import urllib.parse as up
from urllib.parse import urlparse, urlsplit, quote
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    out = []
    urls = ['https://user:pw@Example.com:8080/a/b;p=1?q=1&r=2#frag', '//host/path', 'mailto:a@b.c', '/just/path?x', '', 'http://[::1]:80/x',
            'file:///etc/x', 'HTTP://X', 'a:b:c', 'http://h?q#f', 'http://h:99999/', 'http://h:ab/', 'svn+ssh://git@h/r', ' http://h/a\\tb', '1http://x', 'http://h;x/y;z', 'http://a@b@c/', 'path;param']
    for u in urls:
        s = urlsplit(u); p = urlparse(u)
        out += [repr(s), repr(p), s.geturl(), p.geturl(), repr((s.username, s.password, s.hostname, attempt(lambda: s.port)))]
    out.append(attempt(lambda: urlsplit('http://[::1/x')))
    for b, r in [('http://a/b/c/d;p?q', x) for x in ('g', './g', 'g/', '/g', '//g', '?y', 'g?y', '#s', 'g#s', ';x', '', '.', '..', '../g', '../../g', '../../../g', 'g:h', 'http://x/y', './../g', 'g/../h', '/./g')] + [('', 'x'), ('x', ''), ('mailto:a', 'b'), ('http://h', 'x')]:
        out.append(r + ' = ' + up.urljoin(b, r))
    out += [quote('a b/é~?'), quote('a/b', safe=''), up.quote_plus('a b+c/'), up.unquote('a%20b%C3%A9+%zz%4'), up.unquote_plus('a+b%2B'), up.quote(b'\\x00\\xff'),
            up.unquote_to_bytes('%41b%ff'), up.urlencode({'a': 1, 'b': 'x y', 'c': [1, 2]}), up.urlencode([('k', ['a', 'b']), ('z', 'é')], doseq=True),
            up.parse_qs('a=1&a=2&b=&c=x%20y+z'), up.parse_qsl('a=1&b=&c', keep_blank_values=True), up.urldefrag('http://x/y#z'), up.urldefrag('http://x/y').url,
            up.unquote('%FF'), up.quote_from_bytes(b'a b'), up.quote('é', encoding='latin-1')]
    s = urlsplit('http://h/p?q#f'); t = s._replace(scheme='https', netloc='z', query='')
    out += [t, t.geturl(), s[1], tuple(s), s == ('http', 'h', '/p', 'q', 'f'), up.urlunsplit(('http', 'h', 'p', '', 'f')), up.urlunparse(['', '', '/p', 'x', 'y', '']), isinstance(s, tuple), s.fragment, urlsplit('x/y', scheme='http'), urlsplit('http://h/p#f', allow_fragments=False)]
    out += [attempt(lambda: up.parse_qsl('a', strict_parsing=True)), up.urlunsplit(('', '', '//x', '', ''))]
    return '\\n'.join(x if isinstance(x, str) else repr(x) for x in out)
''',
    'pathlib_pure': '''\
import pathlib
from pathlib import PurePosixPath as P, PureWindowsPath as W, PurePath
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    out = []
    for c in (P, W):
        for s in ('a/b.tar.gz', '/a/../b/', '', '.', '//x/y', '///x', 'c:/a\\\\b', 'c:a', '\\\\\\\\srv\\\\share\\\\d', '/', 'a//b/./c', '.hidden', 'a.', 'C:', 'b.TXT', '..'):
            p = c(s)
            out.append((s, str(p), repr(p), p.parts, p.drive, p.root, p.anchor, p.name, p.stem, p.suffix, p.suffixes, str(p.parent), [str(x) for x in p.parents], p.is_absolute(), p.as_posix()))
    p = P('/usr/lib/x.py')
    out += [p / 'y', 'z' / P('q'), p.with_suffix('.txt'), p.with_name('n'), p.with_stem('s'), p.relative_to('/usr'), p.is_relative_to('/etc'), p.joinpath('a', 'b'), p.match('*.py'), p.match('lib/*'), p == P('/usr/lib/x.py'), P('a') < P('b'), hash(p) == hash(P('/usr//lib/x.py')), W('A/b') == W('a/B'), P('A') == P('a'), P('a') == W('a')]
    out += [W('c:/a') / '/b', W('c:/a') / 'd:/x', W('c:/a') / 'd:x', W('c:/a') / 'c:x', P('a', 'b', '/c'), P('a', P('b')), p.parents[1], len(p.parents), bytes(P('a/b')), p.relative_to('/usr/lib/a', walk_up=True), W('C:/A/b').relative_to('c:/a'), P('/a b').as_uri(), W('c:/a b').as_uri()]
    out += [attempt(lambda: p.relative_to('/etc')), attempt(lambda: P('').with_name('x')), attempt(lambda: p.with_name('a/b')), attempt(lambda: p.with_suffix('txt')), attempt(lambda: P(1)), attempt(lambda: P('a').as_uri()), attempt(lambda: P('a') < W('b')), attempt(lambda: P('a') + 'b')]
    out += [isinstance(p, PurePath), sorted([P('b'), P('a/c'), P('a')]), {P('x'): 1}[P('./x')], P('a/b/c.py').full_match('a/**/*.py'), W('X.PY').match('*.py'), P('a').with_segments('q', 'r')]
    return '\\n'.join(repr(x) for x in out)
''',
    'email_messages': '''\
import email.message, email.parser, email.policy, email.header, email.errors
from email.header import decode_header, make_header, Header
from email.message import EmailMessage, Message
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
class Wide(email.policy.EmailPolicy):
    utf8 = True
    mangle_from_ = False
    max_line_length = 0
    def header_store_parse(self, name, value):
        return (name, value.replace('\\n', '\\n' + ' ' * (len(name) + 2)))
class Doc(EmailMessage):
    def __init__(self):
        super().__init__(policy=Wide())
    def as_bytes(self, unixfrom=False, policy=None):
        return self.as_string(unixfrom, policy=policy).encode('utf-8')
def f():
    out = []
    text = 'Name: x\\nVersion: 1\\nClassifier: A\\nclassifier: B\\nSummary: caf\\u00e9\\nLong: one\\n  two\\n\\tthree \\n\\nBody\\n\\nFrom here\\n'
    m = email.parser.Parser(policy=email.policy.compat32).parsestr(text)
    out += [m.keys(), m.items(), m.values(), m['NAME'], m['none'], m.get('none', 3), m.get_all('Classifier'), m.get_all('q'), m.get_payload(), 'name' in m, len(m), m.is_multipart(), m.get_content_type(), m.defects, list(m), m.get_payload(decode=True)]
    raw = 'Name: x\\nSummary: caf\\u00e9 b\\nAuthor: z\\n\\nB\\u00f6dy\\n'.encode('utf-8') + b'\\xff'
    b = email.parser.BytesParser(policy=email.policy.compat32).parsebytes(raw)
    s = b['summary']
    out += [type(s).__name__, isinstance(s, Header), str(s), decode_header(s), b['name'], b.get_payload(decode=True), b.get_payload(), b.get_all('author')]
    out.append(str(make_header([(x, 'utf8') for x, _ in decode_header(s)])))
    out.append(str(make_header([(b'caf\\xc3\\xa9', 'latin1'), (b'q', None), (b'\\xc3\\xa9', 'utf8'), (b'z', 'utf8')])))
    out += [decode_header('plain'), decode_header('=?utf-8?q?a_=C3=A9?= b =?iso-8859-1?B?6Q==?='), decode_header('=?utf-8?q?a?= =?utf-8?q?b?='), str(Header('abc')), Header('abc') == 'abc', attempt(lambda: decode_header('=?utf-8?b?a?='))]
    for t in ('', '\\n', 'no header', 'A: 1', 'A: 1\\nbad line\\nB: 2\\n', ' lead\\nA: 1\\n\\n', ':x\\nA: 1\\n', 'A:\\n\\n\\nq', 'A: 1\\r\\nB: 2\\r\\n\\r\\nx\\r\\ny', 'From me now\\nA: 1\\n\\nz', 'A : 1\\n\\nz'):
        m = email.message_from_string(t)
        out.append((m.items(), m.get_payload(), [type(d).__name__ for d in m.defects], m.get_unixfrom(), m.as_string()))
    d = Doc()
    d['Name'] = 'x'
    d['Keywords'] = 'a,b'
    d['License'] = 'l1\\nl2 \\u00e9\\nl3'
    d['Empty'] = ''
    d['Empty'] = 'w ' * 60
    d.set_payload('Hello\\r\\n\\u00e9\\n\\nend')
    out += [d.as_string(), str(d), bytes(d), d.as_bytes(), d['license'], d.keys(), d.get_payload(), d.policy.utf8, d.policy.linesep]
    d['X'] = 'a\\n\\nb'
    d['Y'] = 'fine'
    bad = Doc()
    bad['Name'] = 'a\\rb'
    out += [attempt(lambda: d.as_string()), attempt(lambda: bad.as_string())]
    for v in ('foo', '', 'text/plain', 'text/plain;', 'text/plain; charset=utf-8', 'TEXT/Plain; Charset="UTF-8"', 'text/markdown; charset=UTF-8; variant=GFM', 'text/plain; a="b;c d"', 'text/plain; charset=UTF-8 ; x=y', 'Invalid type', 'text', 'text/x-rst', 'text/plain; charset= UTF-8'):
        e = EmailMessage()
        e['content-type'] = v
        h = e['content-type']
        out.append((v, str(h), e.get_content_type(), e.get_content_maintype(), h.content_type, dict(h.params), h.params.get('charset', '?'), h.name, h.max_count, e.as_string()))
    e = EmailMessage()
    e['Subject'] = 'a  b'
    e['X-Foo'] = ' lead'
    e['MIME-Version'] = '1.0'
    e['Content-Transfer-Encoding'] = '8Bit'
    out += [e.items(), e.as_string(), e['subject'].name, e['Content-Transfer-Encoding'].cte, isinstance(e['subject'], str)]
    def again():
        e['Subject'] = 'c'
    def newline():
        e['Z'] = 'a\\nb'
    def badname():
        e['a b'] = 'c'
    out += [attempt(again), attempt(newline), attempt(badname)]
    e.replace_header('subject', 'new')
    del e['x-foo']
    out += [e.keys(), str(e['subject']), attempt(lambda: e.replace_header('q', '1'))]
    m = Message()
    m['A'] = 'x'
    m['Content-Type'] = 'text/plain; charset="utf-8"; b=c'
    m['Content-Transfer-Encoding'] = 'base64'
    m.set_payload('aGVs\\nbG8=\\n')
    m.add_header('Content-Disposition', 'attachment', filename='f x.txt', some_flag=None)
    out += [m.as_string(), m.get_payload(decode=True), m.get_params(), m.get_param('CHARSET'), m.get_param('no', 'd'), m.get_content_charset(), m['content-disposition'], m.get_content_disposition(), m.get_filename()]
    q = Message()
    q['Content-Transfer-Encoding'] = 'quoted-printable'
    q.set_payload('a=20b=\\nc=3D\\n')
    out += [q.get_payload(decode=True), q.as_bytes(), Message().get_payload(), Message().as_string(), Message().policy is email.policy.compat32]
    p = email.policy.default.clone(linesep='\\r\\n', max_line_length=99)
    out += [p.linesep, p.max_line_length, p.utf8, email.policy.default.max_line_length, email.policy.strict.raise_on_defect, email.policy.compat32, isinstance(p, email.policy.Policy), (email.policy.compat32 + email.policy.strict).raise_on_defect]
    def assign():
        p.linesep = 'x'
    out += [attempt(assign), attempt(lambda: p.clone(foo=1)), attempt(lambda: email.policy.EmailPolicy(foo=1)), issubclass(email.errors.HeaderParseError, email.errors.MessageError)]
    out.append(attempt(lambda: email.message_from_string('bad', policy=email.policy.strict)))
    return '\\n'.join(repr(x) for x in out)
''',
    'exception_groups': '''\
from builtins import ExceptionGroup as EG
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
class Mine(ExceptionGroup):
    def derive(self, excs):
        return Mine(self.message, excs)
class Bad(ValueError):
    pass
def f():
    out = []
    e = ExceptionGroup('m', [ValueError('a'), TypeError(1), Bad('b')])
    out += [str(e), e, e.args, e.exceptions, e.message, type(e).__name__, isinstance(e, Exception), isinstance(e, BaseExceptionGroup), EG is ExceptionGroup, issubclass(ExceptionGroup, ValueError)]
    out += [e.subgroup(ValueError), e.split(ValueError), e.subgroup(KeyError), e.split((KeyError, TypeError)), e.subgroup(lambda x: isinstance(x, TypeError)), e.split(OSError)]
    n = ExceptionGroup('x', (e, KeyError('k')))
    out += [n, str(n), n.split(TypeError), n.subgroup(KeyError), n.subgroup(ExceptionGroup) is n]
    for a in [('m', []), ('m', [1]), ('m',), (1, [ValueError()]), ('m', 3), ('m', [KeyboardInterrupt()])]:
        out.append(attempt(lambda: ExceptionGroup(*a)))
    out += [BaseExceptionGroup('m', [ValueError()]), BaseExceptionGroup('m', [KeyboardInterrupt()])]
    m = Mine('q', [ValueError(1), KeyError(2)])
    out += [type(m).__name__, type(m.subgroup(KeyError)).__name__, m.exceptions]
    try:
        raise ExceptionGroup('two errors', [ValueError('v'), KeyError('k')])
    except ExceptionGroup as g:
        out.append([type(x).__name__ for x in g.exceptions])
    try:
        raise Mine('q', [ValueError(1)]) from ValueError('c')
    except EG as g:
        out += [str(g), g.__cause__]
    return '\\n'.join(repr(x) for x in out)
''',
    'compile_expression': '''\
def ok(s):
    try:
        compile(s, '', 'eval')
        return True
    except SyntaxError:
        return False
def f():
    return repr([ok(s) for s in ('False', 'False or False', 'False False', '( False and False ) or False', 'False or', 'or', '', '( False', 'False )', 'not a', 'a not', 'a not b', 'a and not b', '()', 'a and ()', 'not', '( )  )', 'a or or b', '((a) or b)')])
''',
    'format_map_and_factories': '''\
import dataclasses
@dataclasses.dataclass
class P:
    x: int
    y: object = None
class D(dict):
    def __missing__(self, key):
        return '<' + key + '>'
def upper(pairs):
    return {k.upper(): v for k, v in pairs if v is not None}
def f():
    out = ['{a}-{b!r:>5}'.format_map({'a': 1, 'b': 'x'}), '{a} {zz}'.format_map(D(a=1)), '{{}}'.format_map({})]
    for s, m in [('{q}', {}), ('{}', {}), ('{0}', {})]:
        try:
            out.append(s.format_map(m))
        except Exception as e:
            out.append(type(e).__name__ + str(e))
    p = P(1, [P(2), {'k': P(3, (P(4),))}])
    out += [dataclasses.asdict(p), dataclasses.asdict(p, dict_factory=upper), dataclasses.astuple(p), dataclasses.astuple(p, tuple_factory=list), dataclasses.asdict(p, dict_factory=list)]
    return '\\n'.join(repr(x) for x in out)
''',
    'decimal_arithmetic': '''\
from decimal import *
def attempt(g):
    try:
        return str(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    out = []
    texts = ['0', '-0', '1', '-1.50', '0.1', '3', '7E+5', '1E-7', '123456789.123456789', '-2.5', '1E+30', '9999999999999999999999999999', '0.000', 'Infinity', '-Infinity', 'NaN']
    values = [Decimal(t) for t in texts]
    ops = [lambda a, b: a + b, lambda a, b: a - b, lambda a, b: a * b, lambda a, b: a / b, lambda a, b: a // b, lambda a, b: a % b, lambda a, b: a.compare(b), lambda a, b: a < b, lambda a, b: a == b, lambda a, b: a.max(b), lambda a, b: a.min(b)]
    for a in values:
        for b in values[1:12:2] + values[13:]:
            out.append(' '.join(attempt(lambda: op(a, b)) for op in ops))
    for a in values:
        out.append(' | '.join(attempt(g) for g in [lambda: -a, lambda: +a, lambda: abs(a), lambda: a.sqrt(), lambda: a.normalize(), lambda: a ** 2, lambda: a ** 3, lambda: a ** -1, lambda: a ** 0, lambda: int(a), lambda: round(a), lambda: round(a, 2), lambda: a.as_tuple(), lambda: a.as_integer_ratio(), lambda: a.to_integral_value(), lambda: a.next_plus(), lambda: a.next_minus(), lambda: a.adjusted(), lambda: a.to_eng_string(), lambda: float(a), lambda: bool(a), lambda: a.is_signed()]))
    out += [attempt(lambda: divmod(Decimal(-7), 2)), attempt(lambda: 1 + Decimal('1.5')), attempt(lambda: 2 ** Decimal(5)), attempt(lambda: Decimal(1) + 1.5), attempt(lambda: 10 // Decimal(3)), attempt(lambda: 7 / Decimal(2)), attempt(lambda: 10 % Decimal(4)), attempt(lambda: 1 - Decimal('.5')), str(sum([Decimal('0.1')] * 3)), str(Decimal(7) ** 50), str(Decimal('1.1') ** 40), str(Decimal(3) ** -5)]
    return '\\n'.join(out)
''',
    'decimal_values': '''\
import math
import numbers
import decimal
from decimal import Decimal
from fractions import Fraction
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def f():
    out = []
    for x in [' 1.20 ', '1_000.5', '+.5', '5.', 'inf', '-INFINITY', 'nan12', 'sNaN', '1e5', '12E-3', '0E+3', '', 'abc', '1.2.3', '--1', 5, True, -10**30, 0.1, -0.0, 1e22, 2.5, float('inf'), (1, (1, 2, 3), -2), (0, (0,), 0), None, [1], Decimal('1.10')]:
        out.append(attempt(lambda: Decimal(x)))
    out.append(repr(Decimal()))
    out += [str(Decimal(s)) for s in ('0.000001', '0.0000001', '1E+3', '12345E-2', '0E-8', '-0.0', '123E+10')]
    d = Decimal('1234.5678')
    for spec in ['', '.2f', '10.1f', '<10.1f', '+.3e', ',.2f', '010.1f', '%', '.1%', 'g', '.3g', '.6g', 'E', '*^20', '_.1f', '.0f', 'f', ' .1f', '=+12.2f', 'z.1f', 'q']:
        out.append(spec + ' ' + attempt(lambda: format(d, spec)))
    out += [format(Decimal('0.00001234'), s) for s in ('', 'f', 'e', 'g', '.2f', '.2g')]
    out += [format(Decimal('-0.001'), 'z.1f'), format(Decimal('-0.001'), '.1f'), format(Decimal('NaN'), '8'), format(Decimal('-inf'), '10'), format(Decimal('1E+5'), 'f'), format(Decimal('0'), '.3e'), '{:.1f}'.format(Decimal('0.25')), f"{Decimal('0.35'):.1f}"]
    for q in [('2.675', '0.01'), ('2.5', '1'), ('-2.5', '1'), ('3.14159', '0.001'), ('12345', '1E+2'), ('1', '1E-30'), ('inf', '1'), ('inf', 'inf')]:
        out.append(attempt(lambda: Decimal(q[0]).quantize(Decimal(q[1]))))
    for mode in [decimal.ROUND_UP, decimal.ROUND_DOWN, decimal.ROUND_CEILING, decimal.ROUND_FLOOR, decimal.ROUND_HALF_UP, decimal.ROUND_HALF_DOWN, decimal.ROUND_HALF_EVEN, decimal.ROUND_05UP]:
        out.append(mode + ' ' + ' '.join(str(Decimal(v).quantize(Decimal('1'), rounding=mode)) for v in ('2.5', '-2.5', '1.1', '-1.1', '1.9', '5.01', '3.5')))
    out += [Decimal('2.50') == 2.5, Decimal('0.1') == 0.1, Decimal('0.1') < 0.1, Decimal(2) == 2, Decimal('0.5') == Fraction(1, 2), Decimal(3) > Fraction(5, 2), 3 < Decimal(4), Decimal('nan') == Decimal('nan'), Decimal('nan') != 1]
    out += [{Decimal('2.0'): 'a'}[2], {2.5: 'b'}[Decimal('2.5')], len({Decimal(1), 1, Decimal('1.00')}), hash(Decimal('2.0')) == hash(2), hash(Decimal('0.5')) == hash(0.5), hash(Decimal('1.1')), hash(Decimal('-1E+20'))]
    out += [isinstance(Decimal(1), numbers.Number), isinstance(Decimal(1), numbers.Real), math.floor(Decimal('-1.5')), math.ceil(Decimal('1.2')), math.trunc(Decimal('-1.9')), math.sqrt(Decimal(4)), Fraction(Decimal('0.125')), Fraction.from_decimal(Decimal('1.5')), float(Decimal('0.1')), int(Decimal('1E3')), Decimal.from_float(0.5), complex(Decimal(2))]
    out += [sorted([Decimal('2'), Decimal('-1'), 0, Decimal('1.5')]), max(Decimal(1), Decimal(3)), Decimal('1.10').as_tuple(), Decimal('1.10').as_tuple().exponent, Decimal('-inf').as_tuple()]
    e = Decimal('-1.20')
    out += [e.copy_abs(), e.copy_negate(), e.copy_sign(Decimal(1)), e.is_zero(), e.is_nan(), e.is_infinite(), e.is_finite(), e.is_normal(), e.same_quantum(Decimal('5.55')), e.scaleb(3), e.fma(2, 3), e.logb(), e.compare_total(Decimal('-1.2')), e.number_class(), e.canonical(), e.remainder_near(Decimal('0.7')), e.to_integral(rounding=decimal.ROUND_UP), e.real, e.imag, e.conjugate()]
    out += [attempt(lambda: Decimal(1) < 'a'), attempt(lambda: Decimal(1) < Decimal('nan')), attempt(lambda: Decimal(1) + 'a'), attempt(lambda: hash(Decimal('snan'))), attempt(lambda: int(Decimal('inf'))), attempt(lambda: int(Decimal('nan')))]
    class Money(Decimal):
        def cents(self):
            return int(self * 100)
    m = Money('1.25')
    out += [m.cents(), type(m).__name__, type(m + 1).__name__, repr(m), m == Decimal('1.25')]
    return '\\n'.join(x if isinstance(x, str) else repr(x) for x in out)
''',
    'decimal_contexts': '''\
import decimal
from decimal import *
def attempt(g):
    try:
        return repr(g())
    except Exception as e:
        return type(e).__name__ + ': ' + str(e) + ' ' + str([c.__name__ for c in type(e).__mro__])
def f():
    out = []
    c = getcontext()
    c.clear_flags()
    out += [c, c.prec, c.rounding, DefaultContext, BasicContext, ExtendedContext]
    with localcontext() as ctx:
        ctx.prec = 5
        out += [Decimal(1) / 3, Decimal('123456789') + 0, +Decimal('1.234567'), Decimal(2).sqrt(), ctx.flags[Inexact], ctx.flags[DivisionByZero], getcontext().prec]
        ctx.clear_flags()
        out += [ctx.flags[Inexact], repr(ctx)]
        ctx.rounding = ROUND_UP
        out.append(Decimal(1) / 3)
        ctx.traps[Inexact] = True
        out.append(attempt(lambda: Decimal(1) / 3))
        ctx.traps[DivisionByZero] = False
        out.append(Decimal(-1) / 0)
        ctx.traps[InvalidOperation] = False
        out += [Decimal(0) / 0, Decimal('x'), Decimal(-1).sqrt(), Decimal('nan') < 1]
    out += [getcontext().prec, Decimal(1) / 3]
    with localcontext(prec=3) as ctx:
        out.append(Decimal(2) / 3)
    with localcontext(Context(prec=4, rounding=ROUND_DOWN)) as ctx:
        out.append(Decimal(2) / 3)
    k = Context(prec=6, rounding=ROUND_HALF_UP)
    out += [k.create_decimal('1.23456789'), k.divide(Decimal(1), Decimal(7)), k.sqrt(Decimal(2)), k.add(1, 2), k.quantize(Decimal('1.25'), Decimal('.1')), Decimal(2).sqrt(k), k.power(Decimal(2), 100), k.Etiny(), k.Etop(), k.multiply(3, 4), k.subtract(3, 4), k.remainder(7, 4), k.divide_int(7, 4), k.plus(Decimal('1.2345678')), k.to_sci_string(Decimal('1E+3')), k.copy().prec]
    small = Context(prec=3, Emin=-5, Emax=5, traps=[])
    out += [small.create_decimal('123456789'), small.create_decimal('1E-9'), small.create_decimal('1.234E-6'), small.multiply(Decimal('9.99E5'), 10), small]
    for g in [lambda: Decimal(1) / 0, lambda: Decimal(0) / 0, lambda: Decimal('x'), lambda: Decimal(1) // 0, lambda: Decimal(1) % 0, lambda: Decimal('1E+40') // 3, lambda: Decimal('1E+999999') * 10, lambda: Decimal(-1).sqrt(), lambda: Decimal('inf') - Decimal('inf')]:
        out.append(attempt(g))
    out += [attempt(lambda: setattr(c, 'prec', 0)), attempt(lambda: setattr(c, 'rounding', 'x')), attempt(lambda: Context(prec='a'))]
    try:
        Decimal(1) / Decimal(0)
    except ZeroDivisionError as e:
        out.append(isinstance(e, DivisionByZero))
    try:
        Decimal('zz')
    except ArithmeticError as e:
        out.append(type(e) is decimal.InvalidOperation)
    old = getcontext()
    setcontext(Context(prec=2))
    out.append(Decimal(10) / 3)
    setcontext(old)
    out.append(Decimal(10) / 3)
    return '\\n'.join(x if isinstance(x, str) else repr(x) for x in out)
''',
    'function_attributes': '''\
def g(x):
    "doc g"
    return x + 1
g.calls = 0
g.__doc__ = 'new doc'
def deco(fn, name):
    fn.__name__ = name
    fn.marked = True
    return fn
h = deco(g, 'renamed')
def f():
    def k(a, b=2):
        return a * b
    k.__name__ = 'kk'
    k.__qualname__ = 'Q.kk'
    k.tags = ['x']
    k.tags.append('y')
    k.count = 1
    k.count += 4
    out = [g.calls, g.__doc__, h.__name__, h.marked, h(1), k.__name__, k.__qualname__, k.tags, k.count, k(3)]
    out += [hasattr(k, 'nope'), getattr(k, 'tags')[0], k.__doc__]
    try:
        k.nope
    except AttributeError as e:
        out.append(str(e))
    return repr(out)
''',
    'descriptor_subclasses': '''\
class myprop(property):
    kind = 'p'
    def __get__(self, obj, owner=None):
        if obj is None:
            return self
        return ('got', super().__get__(obj, owner))
class plainprop(property):
    """doc"""
class mystatic(staticmethod):
    flag = True
    def __init__(self, fn):
        fn.seen = 1
        super().__init__(fn)
class myclassm(classmethod):
    pass
class A:
    def __init__(self):
        self._v = 1
    @myprop
    def v(self):
        return self._v
    @plainprop
    def w(self):
        return self._v * 10
    @w.setter
    def w(self, x):
        self._v = x
    @mystatic
    def s(a, b=2):
        return a + b
    @myclassm
    def c(cls, x):
        return (cls.__name__, x)
class B(A):
    pass
def f():
    a = A()
    out = [a.v, a.w, a.s(1), A.s(1, 5), a.c(3), B.c(4), B().c(5), type(A.v).__name__, A.v.kind, isinstance(A.w, property)]
    a.w = 7
    out += [a.v, a.w, A.w.fget(a), isinstance(A.__dict__['s'], staticmethod), A.__dict__['s'].flag]
    try:
        a.v = 3
    except AttributeError as e:
        out.append(type(e).__name__)
    out += [isinstance(property(), property), isinstance(3, property), issubclass(myprop, property)]
    p = property(lambda self: 5)
    out += [type(p).__name__, p.fset, p.fget(None)]
    return repr(out)
''',
    'abc_deprecated_decorators': '''\
from abc import ABC, abstractmethod, abstractproperty, abstractclassmethod, abstractstaticmethod, get_cache_token, update_abstractmethods, ABCMeta
class A(ABC):
    @abstractproperty
    def p(self): ...
    @abstractclassmethod
    def c(cls): ...
    @abstractstaticmethod
    def s(): ...
    @abstractmethod
    def m(self): ...
class B(A):
    p = 1
    @classmethod
    def c(cls):
        return 'c'
    @staticmethod
    def s():
        return 's'
    def m(self):
        return 'm'
def f():
    out = [sorted(A.__abstractmethods__), sorted(B.__abstractmethods__), B().c(), B().s(), B().m(), B().p]
    try:
        A()
    except TypeError as e:
        out.append(str(e))
    out.append(isinstance(get_cache_token(), int))
    class C(metaclass=ABCMeta):
        pass
    C.register(int)
    out += [isinstance(3, C), issubclass(bool, C), isinstance('x', C), update_abstractmethods(B) is B]
    return repr(out)
''',
    'global_enum': '''\
__name__ = 'm'
import enum
from enum import IntEnum, Enum, IntFlag, global_enum
@global_enum
class Month(IntEnum):
    JAN = 1
    FEB = 2
@global_enum
class Kind(Enum):
    ONE = 'a'
    TWO = 'b'
    @property
    def low(self):
        return self.value * 2
@enum.global_enum
class Bits(IntFlag):
    R = 4
    W = 2
def g():
    return JAN + FEB
def f():
    out = [repr(JAN), str(JAN), FEB, Month.JAN is JAN, g(), Month(2), list(Month), f'{FEB}', JAN < FEB]
    out += [repr(ONE), str(TWO), ONE.low, Kind['TWO'], repr(R), repr(R | W), str(R), repr(Bits(0))]
    return repr(out)
''',
    'types_module': '''\
import types
from types import FunctionType, MethodType, BuiltinFunctionType, NoneType, ModuleType, CodeType, TracebackType, UnionType
import collections
class A:
    def m(self): return self.x
    x = 3
def fn(): return 1
def gen(): yield 1
def f():
    out = [isinstance(fn, FunctionType), isinstance(len, FunctionType), isinstance(len, BuiltinFunctionType), type(fn) is FunctionType, type(len) is BuiltinFunctionType]
    out += [isinstance(A().m, MethodType), isinstance(A.m, MethodType), isinstance(A().m, FunctionType), isinstance(collections, ModuleType), type(None) is NoneType, isinstance(gen(), types.GeneratorType)]
    a = A()
    b = A(); b.x = 9
    bound = MethodType(A.m, b)
    out += [bound(), bound.__self__ is b, a.m.__self__ is a, a.m.__func__ is A.m, a.m.__name__]
    out += [types.BuiltinFunctionType is types.BuiltinMethodType, types.LambdaType is FunctionType]
    m = ModuleType('mm', 'doc')
    m.z = 4
    out += [m.__name__, m.z, m.__doc__]
    K = types.new_class('K', (A,), {}, lambda ns: ns.update(y=5))
    out += [K.__name__, K().y, K().x, K.__mro__[1] is A]
    K2 = types.new_class('K2')
    out += [K2.__name__, types.resolve_bases((A,)) == (A,)]
    out += [isinstance(int | str, UnionType), type(NotImplemented) is types.NotImplementedType, type(...) is types.EllipsisType]
    ns = types.SimpleNamespace(a=1); ns.b = 2
    out.append(repr(ns))
    return repr(out)
''',
    'user_string': '''\
from collections import UserString
class Up(UserString):
    def shout(self):
        return self.upper() + '!'
def f():
    s = UserString('Hello world')
    out = [s, str(s), len(s), s[0], s[1:4], s + '!', 'x' + s, s * 2, s == 'Hello world', s == UserString('Hello world'), s < 'a', 'wor' in s, UserString('lo') in s]
    out += [s.upper(), s.split(), s.find('o'), s.replace('o', '0'), s.startswith('He'), s.encode(), s.join(['a', 'b']), s.count('l'), s.center(15, '*')]
    out += [type(s.upper()).__name__, type(s.split()[0]).__name__, hash(s) == hash('Hello world'), Up('ab').shout(), repr(Up('q').shout()), isinstance(Up('q').shout(), Up)]
    out += [UserString(12), int(UserString('42')), float(UserString('1.5')), UserString('%s-%d') % ('a', 3), s.data, s.isalpha(), s.partition(' '), s.title(), s.format(1), s.rjust(13)]
    out += [[c for c in UserString('ab')], {s: 1}['Hello world'], s.casefold(), s.islower(), s.swapcase(), s.index('w'), s.rfind('o'), s.strip('Hd')]
    return repr(out)
''',
    'csv_module': '''\
import csv, io
from csv import reader, writer, DictReader, DictWriter, Sniffer, QUOTE_ALL, QUOTE_NONNUMERIC, QUOTE_NONE
def attempt(g):
    try:
        return g()
    except Exception as e:
        return type(e).__name__ + ': ' + str(e)
def w(rows, **kw):
    s = io.StringIO()
    k = csv.writer(s, **kw)
    k.writerows(rows)
    return s.getvalue()
class semi(csv.excel):
    delimiter = ';'
def f():
    rd = lambda text, **kw: list(reader(io.StringIO(text, newline=''), **kw))
    out = [rd('a,b,c\\r\\n1,"x, y",3\\r\\n'), rd('a,"q ""z"" w",\\n\\n,,\\n'), rd('a;b\\n', delimiter=';'), rd("a|'b|c'|d", delimiter='|', quotechar="'")]
    out += [rd('"multi\\nline",2\\n3,4'), rd('a, b,  "c"', skipinitialspace=True), rd('1,"2",3.5', quoting=QUOTE_NONNUMERIC), rd('a\\\\,b,c', escapechar='\\\\'), rd('"a",b"c,d', quoting=QUOTE_NONE)]
    out += [list(reader(['x,y', 'z,"w'])), list(reader(['a,"b"c,d'])), attempt(lambda: list(reader(['a,"b"c,d'], strict=True))), attempt(lambda: list(reader(['"abc'], strict=True))), attempt(lambda: list(reader([b'a'])))]
    r = reader(['a,"b', 'c",d', 'e'])
    out += [next(r), r.line_num, next(r), r.line_num, r.dialect.delimiter]
    out += [w([['a', 1, 2.5, None, True], ['x,y', 'q"r', 'l\\nm', '']]), w([[1, 'a', 2.0]], quoting=QUOTE_ALL), w([[1, 'a', None]], quoting=QUOTE_NONNUMERIC), w([['a,b', 'c']], quoting=QUOTE_NONE, escapechar='\\\\')]
    out += [w([['a', 'b c']], delimiter=' ', lineterminator='\\n'), w([['a"b']], doublequote=False, escapechar='\\\\'), w([['']]), w([[]]), w([['a']], dialect='excel-tab'), w([['a', 'b']], dialect=semi), w([['a', 1]], dialect='unix')]
    out += [w([['x', None, 1]], quoting=csv.QUOTE_STRINGS), w([['x', None, 1]], quoting=csv.QUOTE_NOTNULL)]
    out += [attempt(lambda: w([['a,b']], quoting=QUOTE_NONE)), attempt(lambda: w([1])), attempt(lambda: reader([''], delimiter='ab')), attempt(lambda: reader([''], quoting=9)), attempt(lambda: reader([''], dialect='nope')), attempt(lambda: reader([''], bad=1))]
    d = list(DictReader(io.StringIO('a,b\\n1,2\\n3\\n4,5,6\\n')))
    out += [d, list(DictReader(['1,2'], fieldnames=['x', 'y']))]
    s = io.StringIO()
    dw = DictWriter(s, ['a', 'b'], restval='-', extrasaction='ignore')
    dw.writeheader(); dw.writerow({'a': 1, 'b': 2}); dw.writerow({'a': 3, 'z': 1})
    out += [s.getvalue(), attempt(lambda: DictWriter(s, ['a']).writerow({'q': 1}))]
    csv.register_dialect('pipes', delimiter='|', quoting=QUOTE_ALL)
    out += [w([['a', 'b']], dialect='pipes'), sorted(csv.list_dialects()), csv.get_dialect('pipes').delimiter, csv.get_dialect('excel').lineterminator]
    csv.unregister_dialect('pipes')
    out += [sorted(csv.list_dialects()), attempt(lambda: csv.unregister_dialect('pipes')), csv.field_size_limit(), csv.field_size_limit(5), attempt(lambda: list(reader(['abcdefghi'])))]
    csv.field_size_limit(131072)
    dl = Sniffer().sniff('a;b;c\\n1;2;3\\n4;5;6\\n')
    out += [dl.delimiter, dl.quotechar, Sniffer().has_header('name,age\\nbob,3\\namy,5\\n')]
    return '\\n'.join(map(repr, out))
''',
    'dict_views': '''
from collections import OrderedDict
from collections.abc import KeysView, ItemsView, ValuesView, MappingView, Set, Mapping, Collection, Iterable
class M(Mapping):
    def __init__(self, d): self.d = d
    def __getitem__(self, k): return self.d[k]
    def __iter__(self): return iter(self.d)
    def __len__(self): return len(self.d)
    def __repr__(self): return 'M()'
def e(f):
    try: return f()
    except Exception as x: return f'{type(x).__name__}: {x}'
def f():
    d = {'a': 1, 'b': 2}
    k, v, i = d.keys(), d.values(), d.items()
    out = [repr(k), repr(v), repr(i), type(k).__name__, type(i).__name__, type(v).__name__]
    d['c'] = 3
    out += [list(k), len(v), 'c' in k, ('c', 3) in i, ('c', 4) in i, 3 in v, list(reversed(k))]
    out += [sorted(k - ['a']), sorted(k & {'a', 'z'}), sorted(k | ['z']), sorted(k ^ {'a', 'z'}), sorted({'a', 'q'} - k)]
    out += [sorted(i - {('a', 1)}), k == {'a', 'b', 'c'}, k == ['a', 'b', 'c'], k == {'a': 0, 'b': 0, 'c': 0}.keys(), k <= {'a', 'b', 'c', 'd'}, k > {'a'}, k.isdisjoint(['x'])]
    out += [v == d.values(), isinstance(k, list), isinstance(k, KeysView), isinstance(k, Set), isinstance(v, Set), isinstance(v, ValuesView), isinstance(i, ItemsView), isinstance(k, MappingView)]
    out += [e(lambda: k[0]), e(lambda: k.append(1)), e(lambda: v - [1]), bool({}.keys()), repr(OrderedDict(a=1).keys()), isinstance(k, Collection), isinstance(v, Iterable)]
    m = M({'x': 1, 'y': 2})
    out += [repr(m.keys()), sorted(m.keys() & {'x'}), list(m.items()), list(m.values()), ('x', 1) in m.items(), isinstance(m.keys(), KeysView), type(m.items()).__name__, m.keys() == {'x', 'y'}, len(m.values()), repr(KeysView(m))]
    a, *b = d.items()
    out += [a, b, max(d.values()), sum(d.values()), dict(d.items()), tuple(d.keys()), set(d.keys()) == {'a', 'b', 'c'}]
    return '\\n'.join(map(str, out))
''',
    're_bytes': '''
import re
def e(f):
    try: return f()
    except Exception as x: return f'{type(x).__name__}: {x}'
def f():
    p = re.compile(rb'(?P<k>\\w+)=(\\d*)?')
    m = p.search(b'\\xff a=12;b=', 1)
    out = [m.group(), m.group('k', 2), m.groups(), m.groupdict(), m.span(2), m.string, p.pattern, p.groups, p.groupindex, m.expand(rb'\\2-\\g<k>')]
    out += [p.findall(b'a=1 b=2'), p.sub(rb'\\2', b'a=1 b=2'), p.sub(lambda m: m.group(1).upper(), b'a=1 b=2'), p.subn(b'', b'a=1')]
    out += [re.split(rb'\\s*,\\s*', b'a , b,c'), [x.start() for x in re.finditer(b'a', b'banana')], re.match(b'x', b'y')]
    out += [re.findall(rb'[\\x00-\\x1f]', b'a\\x00b\\x1f\\n'), re.findall(b'[^\\x00-\\x7f]', b'\\x00\\x80\\xffa'), re.sub(rb'\\x00', b'0', b'a\\x00'), re.findall(rb'\\w', b'\\xe9a')]
    out += [re.escape(b'a.b*\\x00'), re.escape('a.b'), re.compile(b'(a)|b').match(b'b').groups(), re.fullmatch(b'a+', bytearray(b'aa')).end(), re.search(b'A', b'a', re.I).group()]
    out += [e(lambda: re.match(b'a', 'a')), e(lambda: re.match('a', b'a')), e(lambda: re.compile(5))]
    q = re.compile('a.')
    out += [q.findall('abacad', 2), [m.span() for m in q.finditer('abacad', 1, 5)], isinstance(q, re.Pattern), isinstance(q.match('ab'), re.Match), type(q).__name__, re.compile('b*').findall('abc', 1)]
    return '\\n'.join(map(repr, out))
''',
    'weakref_module': '''import weakref, gc
class A:
    def __init__(self, n):
        self.n = n
    def hi(self):
        return "hi %d" % self.n
def f():
    out = []
    a = A(1)
    r = weakref.ref(a)
    out.append(str(r() is a) + " " + str(weakref.ref(a) is r) + " " + str(weakref.getweakrefcount(a)))
    out.append(str(r == weakref.ref(a)) + " " + str(hash(r) == hash(a)) + " " + type(r).__name__)
    out.append(str(isinstance(r, weakref.ref)) + " " + str(r.__callback__))
    seen = []
    b = A(2)
    rb = weakref.ref(b, lambda x: seen.append(x is rb))
    del b
    gc.collect()
    out.append(str(rb()) + " " + str(seen) + " " + str(rb == r) + " " + str(rb == rb))
    for bad in (1, "s", [1], {}, (1,), None):
        try:
            weakref.ref(bad)
        except TypeError as e:
            out.append(str(e))
    d = weakref.WeakValueDictionary()
    d["a"] = a
    c = A(3)
    d["c"] = c
    out.append(str(sorted(d.keys())) + " " + str(len(d)) + " " + str(d["c"].n))
    del c
    gc.collect()
    out.append(str(sorted(d.keys())) + " " + str("c" in d) + " " + str(d.get("c", 5)))
    k = weakref.WeakKeyDictionary()
    k[a] = 10
    c = A(4)
    k[c] = 11
    out.append(str(len(k)) + " " + str(k[a]) + " " + str(c in k))
    del c
    gc.collect()
    out.append(str(len(k)) + " " + str([x.n for x in k]))
    s = weakref.WeakSet([a])
    c = A(5)
    s.add(c)
    out.append(str(len(s)) + " " + str(a in s))
    del c
    gc.collect()
    out.append(str(len(s)))
    m = weakref.WeakMethod(a.hi)
    r = weakref.ref(a.hi)
    gc.collect()
    out.append(m()() + " " + str(r()))
    fin = weakref.finalize(a, out.append, "finalized")
    out.append(str(fin.alive))
    fin()
    out.append(str(fin.alive))
    w = weakref.ref(A)
    out.append(str(w() is A))
    return "\\n".join(out)
''',
    'hashlib_module': '''import hashlib, hmac, zlib
def f():
    out = []
    for name in ("md5", "sha1", "sha224", "sha256", "sha384", "sha512"):
        for n in (0, 1, 55, 56, 63, 64, 111, 112, 119, 120, 127, 128, 200):
            h = hashlib.new(name, b"a" * n)
            out.append(name + " " + str(n) + " " + h.hexdigest())
        h = getattr(hashlib, name)()
        h.update(b"ab")
        g = h.copy()
        g.update(bytearray(b"c"))
        out.append(h.hexdigest() + " " + g.digest().hex() + " " + g.name + " " + str(g.digest_size) + " " + str(g.block_size))
    out.append(hashlib.md5(b"x", usedforsecurity=False).hexdigest())
    try:
        hashlib.md5("x")
    except TypeError as e:
        out.append(str(e))
    try:
        hashlib.new("nope")
    except ValueError as e:
        out.append(str(e))
    out.append(hmac.new(b"key", b"msg", "sha256").hexdigest())
    out.append(hmac.new(b"key" * 50, b"msg", hashlib.md5).hexdigest())
    out.append(str(hmac.compare_digest(b"ab", b"ab")) + str(hmac.compare_digest("ab", "ac")))
    out.append(str("sha1" in hashlib.algorithms_available))
    return "\\n".join(out)
''',
    'zlib_module': '''import zlib, binascii, gzip, io
def f():
    out = []
    data = b"hello hello hello hello " * 50
    out.append(str(zlib.crc32(data)) + " " + str(zlib.adler32(data)) + " " + str(zlib.crc32(b"lo", zlib.crc32(b"hel"))) + " " + str(binascii.crc32(b"abc")))
    z = zlib.compress(data)
    out.append(str(zlib.decompress(z) == data) + " " + str(len(z) < len(data)))
    out.append(str(zlib.decompress(zlib.compress(data, 9, -15), -15) == data))
    out.append(str(zlib.decompress(zlib.compress(b"", 0))))
    c = zlib.compressobj(6, zlib.DEFLATED, 31)
    g = c.compress(data[:100]) + c.flush(zlib.Z_SYNC_FLUSH) + c.compress(data[100:]) + c.flush()
    out.append(str(gzip.decompress(g) == data))
    d = zlib.decompressobj(47)
    got = d.decompress(g[:20])
    got += d.decompress(g[20:] + b"extra")
    out.append(str(got == data) + " " + str(d.unused_data) + " " + str(d.eof))
    d = zlib.decompressobj()
    one = d.decompress(z, 10)
    out.append(str(one) + " " + str(len(d.unconsumed_tail) > 0) + " " + str(d.eof))
    rest = d.decompress(d.unconsumed_tail) + d.flush()
    out.append(str(one + rest == data))
    for bad in (b"not zlib data", z[:10], b""):
        try:
            zlib.decompress(bad)
        except zlib.error as e:
            out.append(str(e))
    try:
        zlib.decompress("text")
    except TypeError as e:
        out.append(str(e))
    c = zlib.compressobj(zdict=b"hello")
    z = c.compress(b"hello hello") + c.flush()
    out.append(str(zlib.decompressobj(zdict=b"hello").decompress(z)))
    b = io.BytesIO()
    with gzip.GzipFile(fileobj=b, mode="wb", mtime=0) as w:
        w.write(b"line 1\\nline 2\\n")
    b.seek(0)
    with gzip.GzipFile(fileobj=b) as r:
        out.append(str(r.readline()) + str(r.read()))
    out.append(str(gzip.decompress(gzip.compress(data) + gzip.compress(b"more"))[-6:]))
    try:
        gzip.decompress(b"nonsense")
    except gzip.BadGzipFile as e:
        out.append(str(e))
    return "\\n".join(out)
''',
    'copy_reduce': '''import copy, copyreg
from collections import OrderedDict, defaultdict, deque
class P:
    def __init__(self, x, y):
        self.x = x
        self.y = y
class S:
    def __init__(self, a):
        self.a = a
    def __getstate__(self):
        return {"a": self.a + 1}
    def __setstate__(self, state):
        self.b = state["a"]
class R:
    def __init__(self, a):
        self.a = a
    def __reduce__(self):
        return (R, (self.a * 2,))
class L(list):
    pass
class T:
    def __init__(self, a, b=0):
        self.a = a
        self.b = b
    def __replace__(self, **changes):
        return T(changes.get("a", self.a), changes.get("b", self.b))
def f():
    out = []
    p = P(1, [2])
    r = p.__reduce_ex__(4)
    out.append(str(r[0] is copyreg.__newobj__) + " " + str(r[1] == (P,)) + " " + str(r[2]) + " " + str(r[3:]))
    out.append(str(p.__getstate__()) + " " + str(object().__getstate__()))
    q = copy.copy(p)
    d = copy.deepcopy(p)
    out.append(str(q.y is p.y) + " " + str(d.y is p.y) + " " + str(d.y))
    s = copy.copy(S(1))
    out.append(str(s.b) + " " + str(hasattr(s, "a")))
    out.append(str(copy.copy(R(2)).a) + " " + str(copy.deepcopy(R(3)).a))
    l = L([1, [2]])
    l.tag = "t"
    m = copy.deepcopy(l)
    out.append(str(m) + " " + type(m).__name__ + " " + m.tag + " " + str(m[1] is l[1]))
    out.append(str(copy.copy(OrderedDict(a=1))) + str(copy.deepcopy(defaultdict(list, {"a": [1]}))) + str(copy.copy(deque([1, 2], 3))))
    t = copy.replace(T(1, 2), b=5)
    out.append(str((t.a, t.b)))
    try:
        copy.replace(p, x=1)
    except TypeError as e:
        out.append(str(e))
    out.append(str(copy.Error is copy.error) + " " + str(issubclass(copy.Error, Exception)))
    a = [1]
    a.append(a)
    b = copy.deepcopy(a)
    out.append(str(b[1] is b) + " " + str(b))
    memo = {}
    x = [1, 2]
    y = copy.deepcopy(x, memo)
    out.append(str(memo[id(x)] is y))
    return "\\n".join(out)
''',
    'simple_enum': '''import enum
from enum import IntEnum, StrEnum, _simple_enum
@_simple_enum(IntEnum)
class Status:
    def __new__(cls, value, phrase, description=""):
        obj = int.__new__(cls, value)
        obj._value_ = value
        obj.phrase = phrase
        obj.description = description
        return obj
    @property
    def ok(self):
        return 200 <= self <= 299
    OK = 200, "OK", "fine"
    MISSING = 404, "Not Found"
@_simple_enum(StrEnum)
class Method:
    def __new__(cls, value, description):
        obj = str.__new__(cls, value)
        obj._value_ = value
        obj.description = description
        return obj
    def __repr__(self):
        return "<%s.%s>" % (self.__class__.__name__, self._name_)
    GET = "GET", "Retrieve"
    PUT = "PUT", "Replace"
def f():
    out = [repr(Status.OK), str(Status.OK), Status(404).phrase, str(Status.OK.ok), Status["OK"].description]
    out.append(str([s.name for s in Status]) + str(Status.OK == 200) + str(len(Status)))
    out += [repr(Method.GET), str(Method.PUT), Method.PUT.description, str(Method.GET == "GET")]
    try:
        Status(999)
    except ValueError as e:
        out.append(str(e))
    return "\\n".join(out)
''',
    'c_functions_in_classes': '''import bisect, math, operator, select, struct, time
def g(*args):
    return len(args)
class A:
    size = len
    down = math.floor
    times = operator.mul
    wait = select.select
    find = bisect.bisect_left
    pack = struct.pack
    clock = time.monotonic
    method = g
class B(A):
    def size2(self, x):
        return self.size(x) + super().size(x)
def f():
    a = A()
    out = [a.size([1, 2]), a.down(2.5), a.times(3, 4), a.find([1, 2, 3], 2), a.pack("B", 7), a.clock() > 0]
    out += [a.method(1), A.method(1), A.size("abc"), B().size2("abc"), a.size is len, a.down is math.floor]
    a.own = g
    out.append(a.own(1))
    A.late = operator.neg
    out.append(a.late(5))
    try:
        a.wait([], [], [], -1)
    except ValueError as e:
        out.append(str(e))
    return repr(out)
''',
    'builtin_function_names': '''import operator, math
def f():
    out = [len.__name__, divmod.__name__, operator.add.__name__, math.floor.__name__, print.__name__, repr.__name__]
    out.append(isinstance.__qualname__)
    out.append(str(object.__ne__(1, 1)) + str(object.__eq__(object, object)))
    return "\\n".join(out)
''',
    "recursive_repr": '''
from collections import OrderedDict, deque, defaultdict
def f():
    out = []
    a = [1]
    a.append(a)
    out.append(str(a))
    d = {"k": a}
    d["self"] = d
    out.append(repr(d))
    t = ([],)
    t[0].append(t)
    out.append(repr(t))
    q = deque([1])
    q.append(q)
    out.append(repr(q))
    o = OrderedDict(a=1)
    o["o"] = o
    out.append(repr(o))
    dd = defaultdict(int)
    dd["x"] = dd
    out.append(repr(dd))
    b = [2]
    out.append(repr([b, b]))
    return "\\n".join(out)
''',
    "os_error_kinds": '''
import errno, os
def f():
    out = []
    for name in ["ENOENT", "EACCES", "EPERM", "EEXIST", "ENOTDIR", "EISDIR", "EPIPE", "ECONNREFUSED", "ECONNRESET",
                 "ECONNABORTED", "EAGAIN", "EINPROGRESS", "ESRCH", "ECHILD", "EINTR", "ETIMEDOUT", "EINVAL"]:
        e = OSError(getattr(errno, name), "text")
        out.append(name + " " + type(e).__name__ + " " + errno.errorcode[e.errno].replace("WSA", "") + " " + str(isinstance(e, ConnectionError)))
    e = OSError(errno.ENOENT, "gone", "a.txt")
    out.append(str(type(e)) + " " + str(e.filename) + " " + e.strerror + " " + str(e) + " " + repr(e))
    out.append(repr(OSError("only text")) + str(OSError("only text").errno))
    out.append(repr(ConnectionError(errno.ECONNRESET, "x")).replace(str(errno.ECONNRESET), "N"))
    out.append(str(IOError is OSError) + str(EnvironmentError is OSError) + str(os.error is OSError))
    out.append(str([c.__name__ for c in ConnectionResetError.__mro__]))
    out.append(str([issubclass(c, Warning) for c in (ResourceWarning, ImportWarning, BytesWarning, UnicodeWarning, EncodingWarning)]))
    try:
        raise BrokenPipeError(errno.EPIPE, "pipe")
    except ConnectionError as err:
        out.append(type(err).__name__ + str(err.errno == errno.EPIPE))
    class Mine(OSError):
        pass
    out.append(type(Mine(errno.ENOENT, "x")).__name__)
    return "\\n".join(out)
''',
    "file_descriptors": '''
import os, tempfile, shutil, stat, errno
def f():
    out = []
    base = tempfile.mkdtemp(prefix="pre", suffix="suf")
    out.append(str(os.path.basename(base).startswith("pre")) + str(base.endswith("suf")) + str(os.path.isdir(base)))
    p = os.path.join(base, "a.bin")
    fd = os.open(p, os.O_CREAT | os.O_RDWR | getattr(os, "O_BINARY", 0), 0o600)
    out.append(str(type(fd)) + str(fd > 2))
    out.append(str(os.write(fd, b"hello world")))
    out.append(str(os.lseek(fd, 0, os.SEEK_SET)) + str(os.read(fd, 5)) + str(os.read(fd, 100)) + str(os.read(fd, 1)))
    out.append(str(os.fstat(fd).st_size))
    os.close(fd)
    for action in (lambda: os.close(fd), lambda: os.read(fd, 1)):
        try:
            action()
        except OSError as e:
            out.append(type(e).__name__ + str(e.errno == errno.EBADF) + str(e))
    try:
        os.open(p, os.O_CREAT | os.O_EXCL | os.O_WRONLY)
    except FileExistsError as e:
        out.append(e.strerror + str(e.filename == p))
    try:
        os.open(os.path.join(base, "none"), os.O_RDONLY)
    except FileNotFoundError as e:
        out.append(e.strerror)
    fd = os.open(p, os.O_WRONLY | os.O_TRUNC)
    with os.fdopen(fd, "wb") as g:
        g.write(b"xyz")
        out.append(str(g.fileno() == fd))
    with open(p, "rb") as g:
        out.append(str(g.read()) + str(os.fstat(g.fileno()).st_size))
    fd = os.open(p, os.O_RDONLY)
    with open(fd, "r", closefd=False) as g:
        out.append(g.read())
    os.close(fd)
    def opener(path, flags):
        out.append("opener " + str(os.path.basename(path)))
        return os.open(path, flags)
    with open(p, "r", opener=opener) as g:
        out.append(g.read())
    st = os.stat(p)
    out.append(str(st.st_size) + str(stat.S_ISREG(st.st_mode)) + str(st.st_size == st[6]) + str(int(st.st_mtime) == st[8]) + str(len(st)))
    out.append(str(stat.S_ISDIR(os.stat(base).st_mode)) + str(os.path.samefile(p, p)) + str(os.path.samefile(p, base)))
    os.utime(p, (1000000000, 1000000000))
    out.append(str(os.stat(p).st_mtime) + str(os.path.getmtime(p)) + str(os.stat(p).st_mtime_ns))
    os.rename(p, p + "2")
    out.append(str(os.listdir(base)))
    with open(p, "w") as g:
        g.write("new")
    os.replace(p, p + "2")
    out.append(str(os.listdir(base)) + open(p + "2").read())
    os.mkdir(os.path.join(base, "sub"))
    os.makedirs(os.path.join(base, "x", "y"))
    open(os.path.join(base, "x", "y", "f"), "w").close()
    for root, dirs, files in os.walk(base):
        dirs.sort()
        out.append(os.path.relpath(root, base).replace(os.sep, "/") + str(dirs) + str(sorted(files)))
    for root, dirs, files in os.walk(base, topdown=False):
        out.append(os.path.basename(root) if root != base else ".")
    with os.scandir(base) as it:
        out.append(str(sorted((e.name, e.is_file(), e.is_dir(), e.is_symlink(), e.path == os.path.join(base, e.name)) for e in it)))
    here = os.getcwd()
    os.chdir(base)
    out.append(str(os.path.exists("sub")) + str(os.path.lexists("nope")) + str(os.path.islink("sub")))
    os.chdir(here)
    shutil.copyfile(p + "2", p)
    shutil.copy(p, os.path.join(base, "sub"))
    shutil.copytree(os.path.join(base, "x"), os.path.join(base, "z"))
    shutil.move(p, os.path.join(base, "moved"))
    out.append(str(sorted(os.listdir(base))) + str(os.listdir(os.path.join(base, "sub"))) + str(os.listdir(os.path.join(base, "z", "y"))))
    try:
        shutil.rmtree(os.path.join(base, "missing"))
    except FileNotFoundError as e:
        out.append("missing")
    shutil.rmtree(base)
    out.append(str(os.path.exists(base)))
    out.append(str(len(os.urandom(8))) + str(type(os.urandom(2))))
    return "\\n".join(out)
''',
    "temporary_files": '''
import os, tempfile, io
def f():
    out = []
    out.append(str(os.path.isdir(tempfile.gettempdir())))
    fd, name = tempfile.mkstemp(suffix=".txt", prefix="ab", text=True)
    os.write(fd, b"data")
    os.close(fd)
    out.append(str(os.path.basename(name)[:2]) + name[-4:] + open(name).read())
    os.unlink(name)
    with tempfile.NamedTemporaryFile("w+", suffix=".x") as t:
        t.write("line one\\nline two\\n")
        t.flush()
        t.seek(0)
        out.append(str(t.readlines()) + str(os.path.exists(t.name)) + str(t.closed))
        n = t.name
    out.append(str(os.path.exists(n)) + str(t.closed))
    t = tempfile.NamedTemporaryFile(delete=False)
    t.write(b"keep")
    t.close()
    out.append(str(os.path.exists(t.name)) + str(open(t.name, "rb").read()))
    os.remove(t.name)
    with tempfile.TemporaryDirectory() as d:
        open(os.path.join(d, "a"), "w").close()
        out.append(str(os.listdir(d)))
    out.append(str(os.path.exists(d)))
    with tempfile.TemporaryFile() as t:
        t.write(b"abc")
        t.seek(1)
        out.append(str(t.read()))
    with tempfile.SpooledTemporaryFile(max_size=10) as s:
        s.write(b"12345")
        out.append(str(s._rolled))
        s.write(b"1234567890")
        s.seek(3)
        out.append(str(s._rolled) + str(s.read()))
    return "\\n".join(out)
''',
    "time_structures": '''
import time, calendar
def f():
    out = []
    t = time.gmtime(1000000000)
    out.append(repr(t))
    out.append(str(t[0:3]) + str(t.tm_year) + str(len(t)) + str(t.tm_zone) + str(t.tm_gmtoff) + str(tuple(t)))
    out.append(time.strftime("%Y-%m-%d %H:%M:%S %a %A %b %B %j %y %p %I %%", t))
    out.append(time.asctime(t) + "|" + time.asctime((2024, 2, 9, 1, 2, 3, 4, 40, 0)))
    p = time.strptime("30 Nov 00 12:45:10", "%d %b %y %H:%M:%S")
    out.append(repr(p))
    out.append(str(calendar.timegm(p)) + str(calendar.timegm(t)))
    out.append(str(time.mktime(time.localtime(1234567890))))
    out.append(str(time.localtime(0)[:1] in ((1970,), (1969,))) + str(time.ctime(0) == time.asctime(time.localtime(0))))
    for bad in [("x", "%Y"), ("2020 1", "%Y")]:
        try:
            time.strptime(*bad)
        except ValueError as e:
            out.append(str(e))
    out.append(str(isinstance(t, tuple)) + str(isinstance(t, time.struct_time)) + str(t == tuple(t)) + str(t > (2000,)))
    out.append(str(time.struct_time((1, 2, 3, 4, 5, 6, 7, 8, 9)).tm_isdst))
    try:
        time.struct_time((1, 2))
    except TypeError as e:
        out.append(str(e))
    out.append(str(len(time.tzname)) + str(type(time.timezone).__name__) + str(time.gmtime(0).tm_yday))
    return "\\n".join(out)
''',
    "locale_module": '''
import locale
def f():
    out = [locale.setlocale(locale.LC_TIME, "C"), locale.setlocale(locale.LC_TIME)]
    out.append(str(locale.setlocale(locale.LC_ALL, "C")))
    conv = locale.localeconv()
    out.append(conv["decimal_point"] + "|" + conv["thousands_sep"])
    out.append(str(locale.atof("1.5")) + locale.str(2.5) + str(locale.atoi("12")) + locale.format_string("%d", 12345, grouping=True))
    out.append(str(sorted(["b", "a", "C"], key=locale.strxfrm)) + str(locale.strcoll("a", "b")))
    try:
        locale.setlocale(locale.LC_TIME, "no_SUCH.locale")
    except locale.Error as e:
        out.append(str(e))
    return "\\n".join(out)
''',
    "base64_all": '''
import base64
def f():
    out = []
    data = bytes(range(0, 256, 7))
    for enc, dec in [(base64.b64encode, base64.b64decode), (base64.b32encode, base64.b32decode), (base64.b16encode, base64.b16decode),
                     (base64.b85encode, base64.b85decode), (base64.a85encode, base64.a85decode), (base64.b32hexencode, base64.b32hexdecode),
                     (base64.urlsafe_b64encode, base64.urlsafe_b64decode), (base64.encodebytes, base64.decodebytes), (base64.z85encode, base64.z85decode)]:
        d = data[:36]
        text = enc(d)
        out.append(str(text) + str(dec(text) == d))
    out.append(str(base64.b64decode("YWJj!!", validate=False)))
    for bad in [lambda: base64.b64decode("YWJ"), lambda: base64.b32decode("1"), lambda: base64.b16decode("ab"), lambda: base64.encodebytes("x"), lambda: base64.b85decode("~~~~~")]:
        try:
            out.append(str(bad()))
        except Exception as e:
            out.append(type(e).__name__ + ": " + str(e))
    return "\\n".join(out)
''',
    "gzip_files": '''
import gzip, io, os, tempfile
def f():
    out = []
    raw = b"some text\\nmore text\\n" * 50
    packed = gzip.compress(raw, mtime=0)
    out.append(str(gzip.decompress(packed) == raw) + str(packed[:4]))
    with gzip.GzipFile(fileobj=io.BytesIO(packed)) as g:
        out.append(str(g.readline()) + str(g.read(4)) + str(g.tell()) + str(len(g.read())))
    buf = io.BytesIO()
    with gzip.GzipFile(filename="n", mode="wb", fileobj=buf, mtime=1) as g:
        g.write(raw)
    out.append(str(gzip.decompress(buf.getvalue()) == raw))
    d = tempfile.mkdtemp()
    p = os.path.join(d, "a.gz")
    with gzip.open(p, "wt", encoding="utf-8") as g:
        g.write("h\\u00e9llo\\nworld\\n")
    with gzip.open(p, "rt", encoding="utf-8") as g:
        out.append(str(list(g)))
    for bad in [b"xx", packed[:-3], b""]:
        try:
            out.append(str(gzip.decompress(bad)))
        except Exception as e:
            out.append(type(e).__name__ + ": " + str(e))
    os.remove(p)
    os.rmdir(d)
    return "\\n".join(out)
''',
    "callable_attributes": '''
import weakref
class Add:
    def __init__(self, n): self.n = n
    def __call__(self, x): return x + self.n
class Holder:
    shared = Add(100)
    def __init__(self): self.f = Add(1)
    def go(self): return self.f(1) + self.shared(1)
    @property
    def bad(self): return self.missing
class Fallback:
    def __getattr__(self, name): raise AttributeError(name)
holder = Holder()
@holder.f.__class__
def decorated(): pass
def f():
    h = Holder()
    out = [h.f(2), h.go(), Holder.shared(3), {"a": Add(5)}["a"](4), [Add(6)][0](5), h.f(*[1]), type(decorated).__name__]
    out += [getattr(h, "bad", "default"), hasattr(h, "bad"), getattr(Fallback(), "x", None), hasattr(Fallback(), "x")]
    try:
        h.f.n(1)
    except TypeError as e:
        out.append(str(e))
    return str(out)
''',
    "path_functions": '''
import ntpath, posixpath, os
def e(f):
    try: return f()
    except Exception as x: return type(x).__name__ + ": " + str(x)
def f():
    os.environ["PYRT_ONE"] = "first"
    os.environ.pop("PYRT_NONE", None)
    out = []
    for m in (ntpath, posixpath):
        out += [m.expandvars(s) for s in ["", "no", "$PYRT_ONE/x", "${PYRT_ONE}y", "$PYRT_NONE a ${PYRT_NONE}", "$PYRT_ONE$PYRT_ONE", "a$", "${x", "$$PYRT_ONE", "%PYRT_ONE%-%PYRT_NONE%-%%", "100%", "$-x"]]
        out += [e(lambda: m.commonpath([])), m.commonpath(["/a/b/c", "/a/b/d"]), m.commonpath(["a/b", "a/b/c", "a"]), m.commonpath(["/a/./b", "/a//b/c"]), m.commonpath(["x", "y"])]
        out += [e(lambda: m.commonpath(["/a", "b"])), m.defpath, m.commonprefix(["abc", "abd"])]
    out += [ntpath.commonpath(["C:/Foo/Bar", "c:\\\\\\\\foo\\\\\\\\baz"]), e(lambda: ntpath.commonpath(["C:/a", "D:/a"])), e(lambda: ntpath.commonpath(["C:/a", "C:a"]))]
    out += [ntpath.splitdrive("C:/x"), ntpath.isreserved("nul.txt"), ntpath.isreserved("a.txt"), ntpath.isabs("C:/a")]
    out += [os.path.ismount("/"), os.path.ismount("nowhere"), os.path.isjunction("nowhere"), os.path.lexists("nowhere"), os.path.samestat(os.stat("."), os.stat(".")), os.path.getctime(".") > 0, os.path.getatime(".") > 0]
    return "\\n".join(map(str, out))
''',
    "enum_members_mapping": '''
import enum
class C(enum.IntEnum):
    A = 1
    B = 2
    ALIAS = 1
def f():
    m = C.__members__
    out = [list(m.items()), type(m).__name__, len(m), m["ALIAS"], C._member_names_, C._value2member_map_[2]]
    g = {}
    g.update(C.__members__)
    out.append(g)
    try:
        m["X"] = 1
    except TypeError as e:
        out.append(str(e))
    return "\\n".join(map(str, out))
''',
    "namedtuple_type_attributes": '''
from collections import namedtuple
P = namedtuple("P", "x y")
P.__doc__ = "A point."
P.origin = (0, 0)
def f():
    p = P(1, 2)
    return "\\n".join(map(str, [P.__doc__, P.origin, p.origin, p, P._fields]))
''',
    "function_module": '''
import functools
class A:
    def m(self): return 1
def g(): return 1
def f():
    @functools.wraps(A().m)
    def h(): return 2
    @functools.wraps(len)
    def k(x): return x
    return "\\n".join(map(str, [g.__module__ == A.__module__, A().m.__module__ == g.__module__, len.__module__,
        h.__name__, h.__module__ == g.__module__, k.__name__, k(3), h()]))
''',
    'warnings_filters': '''\
import warnings
def names(log):
    return [(w.category.__name__, str(w.message)) for w in log]
def f():
    out = []
    class Mine(UserWarning): pass
    with warnings.catch_warnings(record=True) as log:
        warnings.simplefilter("always")
        warnings.warn("plain")
        warnings.warn("old", DeprecationWarning, stacklevel=2)
        warnings.warn(Mine("own"))
        out.append(names(log))
        warnings.filterwarnings("ignore", message="pl.in", category=UserWarning)
        warnings.warn("PLAIN one")
        warnings.warn("another")
        out.append(names(log)[3:])
        warnings.simplefilter("ignore", UserWarning)
        warnings.warn("hidden", Mine)
        warnings.warn("rt", RuntimeWarning)
        out.append(names(log)[4:])
        warnings.simplefilter("error", RuntimeWarning, append=False)
        try:
            warnings.warn("boom", RuntimeWarning)
        except RuntimeWarning as e:
            out.append(["raised", str(e)])
        warnings.resetwarnings()
        warnings.simplefilter("always")
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            warnings.warn("inner")
        warnings.warn("outer")
        out.append(names(log)[5:])
    for bad in [lambda: warnings.warn("x", int), lambda: warnings.simplefilter("nope"),
                lambda: warnings.warn("x", "y")]:
        try:
            bad()
        except (TypeError, ValueError) as e:
            out.append(type(e).__name__)
    with warnings.catch_warnings(record=True) as log:
        warnings.simplefilter("always")
        warnings._deprecated("thing", remove=(3, 99))
        out.append(names(log))
    return "\\\\n".join(map(repr, out))
''',
    'functools_singledispatch': '''\
import functools
from collections.abc import Sequence, Mapping
def f():
    out = []
    @functools.singledispatch
    def show(x, *rest):
        "Shows."
        return "object " + repr(x) + repr(rest)
    @show.register(int)
    def _(x): return "int " + str(x)
    @show.register(Sequence)
    def seq(x): return "seq " + str(len(x))
    show.register(type(None), lambda x: "none")
    class A: pass
    class B(A): pass
    @show.register(A)
    def _(x): return "A " + type(x).__name__
    out += [show(1), show(True), show([1, 2]), show("abc"), show(None), show(1.5, 2), show(B()), show({})]
    out += [show.__name__, show.__doc__, show.dispatch(B) is show.dispatch(A), show.dispatch(tuple) is seq,
            len(show.registry), int in show.registry]
    class C:
        @functools.singledispatchmethod
        def neg(self, arg): return "any"
        @neg.register(int)
        def _(self, arg): return -arg
        @neg.register(bool)
        def _(self, arg): return not arg
    out += [C().neg(5), C().neg(True), C().neg("x")]
    try:
        show()
    except TypeError as e:
        out.append(str(e))
    try:
        show.register(5, len)
    except TypeError as e:
        out.append(str(e))
    return "\\\\n".join(map(str, out))
''',
    'dynamic_import': '''\
import importlib
import sys
def f():
    out = [__import__("math").floor(2.5), importlib.import_module("os.path").basename("a/b"),
           __import__("os.path").__name__, __import__("urllib.parse", None, None, ["parse"]).quote("a b")]
    for name in ["no_such_module", "no_such.sub"]:
        for load in [__import__, importlib.import_module]:
            try:
                load(name)
            except ImportError as e:
                out.append((type(e).__name__, str(e)))
    load = staticmethod(__import__)
    out.append(load.__func__("json").dumps([1]))
    import textwrap
    out.append("textwrap" in sys.modules)
    out.append(sys.modules["textwrap"] is textwrap)
    try:
        __import__("")
    except ValueError as e:
        out.append(str(e))
    return "\\\\n".join(map(str, out))
''',
    'traceback_text': '''\
import io, sys, traceback
class Odd(Exception): pass
def f():
    out = []
    try:
        raise ValueError("bad value")
    except ValueError as e:
        out += traceback.format_exception_only(e)
        out += traceback.format_exception_only(type(e), e)
        lines = traceback.format_exc().splitlines()
        out += [lines[0], lines[-1]]
        to = io.StringIO()
        traceback.print_exc(file=to)
        out.append(to.getvalue().splitlines()[-1])
    try:
        try:
            {}["k"]
        except KeyError as e:
            raise Odd() from e
    except Odd:
        text = traceback.format_exc()
        out += [text.splitlines()[-1].endswith("Odd"), "direct cause" in text, "KeyError: 'k'" in text]
    try:
        try:
            {}["k"]
        except KeyError as e:
            raise TypeError("t")
    except TypeError:
        out.append("During handling of the above exception, another exception occurred:" in traceback.format_exc())
        out.append("During" in traceback.format_exc(chain=False))
    out += traceback.format_exception_only(OSError(2, "No"))
    e = ValueError("x")
    e.add_note("a note")
    out += traceback.format_exception_only(e)
    return "".join(x if isinstance(x, str) else repr(x) for x in out)
''',
    'urlparse_split_functions': '''\
import urllib.parse as p
def f():
    out = [p.unwrap("<URL:http://a/b>"), p._splittype("http://h/x"), p._splittype("nope"), p._splithost("//h:80/p?q"),
        p._splithost("//h?x"), p._splithost("/p"), p._splituser("u:p@h"), p._splituser("h"), p._splitpasswd("u:p"),
        p._splitport("h:80"), p._splitport("h:"), p._splitport("h"), p._splitnport("h:x"), p._splitquery("/p?a?b"),
        p._splittag("/p#t"), p._splitattr("/p;a=1;b"), p._splitvalue("a=1"), p._splitvalue("a"), p._to_bytes("abc")]
    try:
        p._to_bytes("\\u00e9")
    except UnicodeError as e:
        out.append(type(e).__name__)
    return "\\\\n".join(map(repr, out))
''',
    'email_utils': '''\
import email.utils as u
def f():
    out = [u.parsedate_tz("Sun, 06 Nov 1994 08:49:37 GMT"), u.parsedate("Sunday, 06-Nov-94 08:49:37 GMT"),
        u.parsedate_tz("nonsense"), u.parsedate_tz("Thu, 1 Dec 2022 10:00:00 +0530"),
        u.mktime_tz(u.parsedate_tz("Thu, 1 Dec 2022 10:00:00 +0530")), u.formatdate(0), u.formatdate(1e9, usegmt=True),
        u.parseaddr("Ann B <ann@example.com>"), u.formataddr(("Ann, B", "ann@example.com")),
        u.getaddresses(["a@example.com, B <b@example.com>"]), u.encode_rfc2231("a b", "utf-8"), u.quote('a"b'),
        u.unquote('"x"'), u.parsedate_to_datetime("Sun, 06 Nov 1994 08:49:37 +0000"),
        u.formataddr(("J\\u00fcrgen", "j@example.com"))]
    return "\\\\n".join(map(repr, out))
''',
    'chr_zero_in_sets': '''\
def f():
    control = frozenset(chr(i) for i in range(32)) | frozenset(chr(127))
    allowed = control - frozenset("\\\\t")
    return repr([len(control), len(allowed), "a" in allowed, "\\\\x01" in allowed, "\\\\t" in allowed, "a" == chr(0)])
''',
    'codecs_open': '''\
def f():
    import codecs, os, tempfile
    out = []
    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, "a.txt")
        with codecs.open(path, "w", encoding="utf-8") as h:
            h.write("caf\\u00e9\\n")
            h.write("b\\r\\n")
        with open(path, "rb") as h:
            out.append(h.read())
        with codecs.open(path, "r", encoding="utf-8") as h:
            out.append(h.read())
        with codecs.open(path, "r", encoding="utf-8") as h:
            out.append(list(h))
        with codecs.open(path, "rb") as h:
            out.append(h.read(3))
    return repr(out)
''',
    'socket_loopback': '''\
def f():
    import socket, select, io
    out = []
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    out.append((srv.family, srv.type, srv.proto, srv.gettimeout(), srv.getblocking()))
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 0)
    srv.bind(("127.0.0.1", 0))
    srv.listen(5)
    host, port = srv.getsockname()
    out.append((host, port > 0))
    c = socket.create_connection((host, port), timeout=5)
    out.append((c.gettimeout(), c.getpeername() == (host, port)))
    s, addr = srv.accept()
    out.append((addr == c.getsockname(), s.fileno() > 0, type(s) is socket.socket))
    out.append([len(x) for x in select.select([s], [s], [], 0)])
    out.append(c.send(b"hello"))
    c.sendall(bytearray(b" world\\nsecond\\n"))
    r, w, x = select.select([s, srv], [], [], 5)
    out.append((r == [s], w, x))
    out.append((s.recv(2), s.recv(3, socket.MSG_PEEK), s.recv(3)))
    fh = s.makefile("rb")
    out.append((fh.readline(), fh.readline()))
    buf = bytearray(4)
    c.sendall(b"abc")
    out.append((s.recv_into(buf), bytes(buf)))
    s.settimeout(0.05)
    try:
        s.recv(1)
    except socket.timeout as e:
        out.append((type(e).__name__, str(e), e.errno))
    s.setblocking(False)
    out.append((s.gettimeout(), s.getblocking()))
    try:
        s.recv(1)
    except BlockingIOError as e:
        out.append(type(e).__name__)
    s.setblocking(True)
    with s.makefile("w", encoding="utf-8", newline="\\n") as tw:
        tw.write("caf\\u00e9\\n")
    with c.makefile("r", encoding="utf-8") as tr:
        s.shutdown(socket.SHUT_WR)
        out.append(tr.read())
    out.append(c.recv(10))
    fh.close()
    s.close()
    out.append((s.fileno(), "closed" in repr(s)))
    try:
        s.recv(1)
    except OSError as e:
        out.append(type(e).__name__)
    c.close()
    srv.close()
    return repr(out)
''',
    'socket_functions': '''\
def f():
    import socket
    out = []
    out.append((socket.inet_aton("127.0.0.1"), socket.inet_ntoa(b"\\x01\\x02\\x03\\x04")))
    out.append((socket.inet_pton(socket.AF_INET6, "::1"), socket.inet_ntop(socket.AF_INET, b"\\x7f\\0\\0\\1")))
    out.append((socket.htons(1), socket.ntohl(1), socket.htonl(0x01020304)))
    out.append(socket.gethostbyname("127.0.0.1"))
    out.append(socket.getaddrinfo("127.0.0.1", 80, socket.AF_INET, socket.SOCK_STREAM, 6))
    out.append((repr(socket.AF_INET), str(socket.SOCK_STREAM.name), isinstance(socket.AF_INET, int)))
    out.append((socket.gaierror.__mro__[1].__name__, socket.timeout is TimeoutError, socket.error is OSError))
    out.append(socket.getdefaulttimeout())
    socket.setdefaulttimeout(3)
    with socket.socket() as s:
        out.append((s.gettimeout(), socket.getdefaulttimeout()))
    socket.setdefaulttimeout(None)
    for bad in ("300.1.1.1", "x"):
        try:
            socket.inet_aton(bad)
        except OSError as e:
            out.append(str(e))
    try:
        socket.getaddrinfo("name.invalid", 80)
    except socket.gaierror as e:
        out.append(type(e).__name__)
    s = socket.socket()
    s.bind(("127.0.0.1", 0))
    port = s.getsockname()[1]
    s.close()
    try:
        socket.create_connection(("127.0.0.1", port), timeout=10)
    except ConnectionRefusedError as e:
        out.append(type(e).__name__)
    try:
        socket.socket().settimeout(-1)
    except ValueError as e:
        out.append(str(e))
    try:
        socket.socket().connect("x")
    except TypeError as e:
        out.append("TypeError")
    a, b = socket.socketpair()
    a.sendall(b"pair")
    out.append(b.recv(9))
    a.close(); b.close()
    return repr(out)
''',
    'http_client_loopback': '''\
def f():
    import http.client, socket, json
    srv = socket.create_server(("127.0.0.1", 0))
    port = srv.getsockname()[1]
    out = []
    def reply(conn, data, more=b""):
        s, _ = srv.accept()
        got = s.recv(65536)
        s.sendall(data)
        s.close()
        return got.replace(str(port).encode(), b"PORT")
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    c.request("GET", "/a?b=1", headers={"X-Test": "yes"})
    out.append(reply(c, b"HTTP/1.1 200 OK\\r\\nContent-Type: text/plain\\r\\nContent-Length: 5\\r\\nX-A: 1\\r\\nX-A: 2\\r\\n\\r\\nhello"))
    r = c.getresponse()
    out.append((r.status, r.reason, r.version, r.getheader("x-a"), r.getheaders(), r.read(2), r.read(), r.isclosed()))
    c.close()
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    c.request("POST", "/p", body=json.dumps({"a": 1}), headers={"Content-Type": "application/json"})
    out.append(reply(c, b"HTTP/1.1 404 Not Found\\r\\nTransfer-Encoding: chunked\\r\\n\\r\\n3\\r\\nabc\\r\\n4\\r\\ndefg\\r\\n0\\r\\n\\r\\n"))
    r = c.getresponse()
    out.append((r.status, r.reason, r.chunked, r.read()))
    c.close()
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    c.request("GET", "/")
    reply(c, b"HTTP/1.1 200 OK\\r\\nContent-Length: 10\\r\\n\\r\\nabc")
    try:
        c.getresponse().read()
    except http.client.IncompleteRead as e:
        out.append((str(e), e.partial, e.expected))
    c.close()
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    c.request("GET", "/")
    reply(c, b"nonsense\\r\\n\\r\\n")
    try:
        c.getresponse()
    except http.client.BadStatusLine as e:
        out.append((type(e).__name__, str(e)))
    c.close()
    srv.close()
    return repr(out)
''',
    'urllib_request_loopback': '''\
def f():
    import http.client, http.cookiejar, socket, urllib.request, urllib.error
    srv = socket.create_server(("127.0.0.1", 0))
    port = srv.getsockname()[1]
    replies = []
    sent = []
    class Conn(http.client.HTTPConnection):
        # One thread plays both parts: the reply waits in the socket.
        def connect(self):
            super().connect()
            self.peer, _ = srv.accept()
            self.peer.sendall(replies.pop(0))
            self.peer.shutdown(socket.SHUT_WR)
        def close(self):
            super().close()
    class Handler(urllib.request.HTTPHandler):
        def http_open(self, req):
            return self.do_open(Conn, req)
    jar = http.cookiejar.CookieJar()
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}), Handler, urllib.request.HTTPCookieProcessor(jar))
    base = "http://127.0.0.1:%d" % port
    out = []
    replies.append(b"HTTP/1.1 200 OK\\r\\nSet-Cookie: k=v; Path=/\\r\\nContent-Length: 3\\r\\n\\r\\nabc")
    with opener.open(base + "/x", timeout=5) as r:
        out.append((r.status, r.read(), r.headers["content-length"], r.geturl() == base + "/x"))
    out.append([(c.name, c.value, c.path) for c in jar])
    replies.append(b"HTTP/1.1 302 Found\\r\\nLocation: /y\\r\\nContent-Length: 0\\r\\n\\r\\n")
    replies.append(b"HTTP/1.1 200 OK\\r\\nContent-Length: 2\\r\\n\\r\\nyy")
    with opener.open(base + "/x", timeout=5) as r:
        out.append((r.read(), r.url == base + "/y"))
    replies.append(b"HTTP/1.1 500 Oops\\r\\nContent-Length: 4\\r\\n\\r\\nfail")
    try:
        opener.open(base + "/z", timeout=5)
    except urllib.error.HTTPError as e:
        out.append((e.code, e.reason, e.read(), str(e)))
    srv.close()
    try:
        opener.open("nothing://x")
    except urllib.error.URLError as e:
        out.append(str(e))
    return repr(out)
''',
    'ssl_contexts': '''\
def f():
    import ssl
    out = []
    c = ssl.create_default_context()
    out.append((c.verify_mode, c.check_hostname, c.protocol))
    try:
        c.verify_mode = ssl.CERT_NONE
    except ValueError as e:
        out.append(str(e))
    c.check_hostname = False
    c.verify_mode = ssl.CERT_NONE
    out.append((repr(c.verify_mode), c.verify_mode == 0))
    d = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
    out.append((d.verify_mode.name, d.check_hostname, d.cert_store_stats()))
    d.minimum_version = ssl.TLSVersion.TLSv1_2
    out.append(d.minimum_version.name)
    d.set_alpn_protocols(["http/1.1"])
    out.append([issubclass(ssl.SSLError, OSError), issubclass(ssl.SSLCertVerificationError, ValueError), ssl.CertificateError is ssl.SSLCertVerificationError])
    out.append((ssl.HAS_SNI, ssl.HAS_ALPN, ssl.HAS_TLSv1_3))
    pem = ssl.DER_cert_to_PEM_cert(b"abc" * 20)
    out.append((pem, ssl.PEM_cert_to_DER_cert(pem) == b"abc" * 20))
    out.append((ssl.Purpose.SERVER_AUTH.shortname, ssl.Purpose.SERVER_AUTH.oid))
    try:
        d.load_verify_locations("no-such-file.pem")
    except FileNotFoundError as e:
        out.append(type(e).__name__)
    try:
        d.load_verify_locations()
    except TypeError as e:
        out.append(str(e))
    import socket
    s = socket.socket()
    try:
        d.wrap_socket(s)
    except ValueError as e:
        out.append(str(e))
    s.close()
    return repr(out)
''',
    'ssl_memory_handshake': '''\
# Throwaway keys and certificates, made for this test only.
CA = """-----BEGIN CERTIFICATE-----
MIIBizCCATGgAwIBAgIUDP/rYR4d2Z/pPsIaJ4u6QQUQbPkwCgYIKoZIzj0EAwIw
EjEQMA4GA1UEAwwHVGVzdCBjYTAgFw0yNjEyMjQxMzUwNDNaGA8yMTI2MTEzMDEz
NTA0M1owEjEQMA4GA1UEAwwHVGVzdCBjYTBZMBMGByqGSM49AgEGCCqGSM49AwEH
A0IABL45DJ5uPylRIbYKtJ/rpYswo8UUvmayYRTAi+xp3xyDcqS2pfvheFqMWYr5
KGcdZnd2rssrhD0etJU4XzT/kVejYzBhMB0GA1UdDgQWBBS9IxpB4D08La8PgRBg
ilUWGtf2aDAfBgNVHSMEGDAWgBS9IxpB4D08La8PgRBgilUWGtf2aDAPBgNVHRMB
Af8EBTADAQH/MA4GA1UdDwEB/wQEAwIBBjAKBggqhkjOPQQDAgNIADBFAiBNRJPP
qtqGi50j5C9xqTKXujOBZoo3P71hNtFKO8nCCQIhAO13TFb7Ss3BGlx8/33hcMXB
k0Ww74kQnLBnTbVEybZF
-----END CERTIFICATE-----
"""
OTHER = """-----BEGIN CERTIFICATE-----
MIIBkjCCATegAwIBAgIUfN9mnQ3vkuEDKfxlVxomsAOuPacwCgYIKoZIzj0EAwIw
FTETMBEGA1UEAwwKVGVzdCBvdGhlcjAgFw0yNjEyMjQxMzUwNDNaGA8yMTI2MTEz
MDEzNTA0M1owFTETMBEGA1UEAwwKVGVzdCBvdGhlcjBZMBMGByqGSM49AgEGCCqG
SM49AwEHA0IABC35yzZRvw6KgNvdDdJ8Pmm+1rAmbIe+1sa4XaaKsR+YnCKnd6V0
Y89G7sVs6uQlJYUIy5t1OhRlq+WO01gsCbKjYzBhMB0GA1UdDgQWBBT6X+oGjIZy
EBjTb+9lgDXsBR8DpzAfBgNVHSMEGDAWgBT6X+oGjIZyEBjTb+9lgDXsBR8DpzAP
BgNVHRMBAf8EBTADAQH/MA4GA1UdDwEB/wQEAwIBBjAKBggqhkjOPQQDAgNJADBG
AiEApDc5ZXQtzoPz11axuB+DRqzBi03eSLJgCBXvcpDe2KQCIQD+1SFkxiURE7zV
7V6yavulk85i8W1QBVnpLxXCMP4t5g==
-----END CERTIFICATE-----
"""
CERT = """-----BEGIN CERTIFICATE-----
MIIB6TCCAY6gAwIBAgIUCRSJBe8lKMFsBiMKtN1FNOeUvMAwCgYIKoZIzj0EAwIw
EjEQMA4GA1UEAwwHVGVzdCBjYTAgFw0yNjEyMjQxMzUwNDRaGA8yMTI2MTEzMDEz
NTA0NFowMDELMAkGA1UEBhMCU0cxDTALBgNVBAoMBFRlc3QxEjAQBgNVBAMMCWxv
Y2FsaG9zdDBZMBMGByqGSM49AgEGCCqGSM49AwEHA0IABF9383lqy0j0WQU55AEq
wEM5Wtxl9KG4Kg5NQXflUSydBUWeHVTSafmr25xaMquzpSKzjkeoYTVYuFOVdp9a
f4WjgaEwgZ4wKQYDVR0RBCIwIIIJbG9jYWxob3N0gg0qLmV4YW1wbGUub3JnhwR/
AAABMAwGA1UdEwEB/wQCMAAwDgYDVR0PAQH/BAQDAgeAMBMGA1UdJQQMMAoGCCsG
AQUFBwMBMB0GA1UdDgQWBBT+BKOJJp7P6r0O66pu877Me6Jz0DAfBgNVHSMEGDAW
gBS9IxpB4D08La8PgRBgilUWGtf2aDAKBggqhkjOPQQDAgNJADBGAiEAj2PJIl6M
tiWbSkbivEmzsHavgG3YYJyqCPGEVgt4phICIQDrJMlv72DizG2j6ff4Hvf5FcOu
sgtJWL9ZZ918xUJm6g==
-----END CERTIFICATE-----
"""
KEY = "-----BEGIN " + "PRIVATE KEY-----\\n" + """MIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQg6O7RwB9hX8UdwFPQ
+08QnWoQoPlfT/xPLT2N7huR+T+hRANCAARfd/N5astI9FkFOeQBKsBDOVrcZfSh
uCoOTUF35VEsnQVFnh1U0mn5q9ucWjKrs6Uis45HqGE1WLhTlXafWn+F
""" + "-----END " + "PRIVATE KEY-----\\n"

def pair(client, server, host):
    import ssl
    a, b = ssl.MemoryBIO(), ssl.MemoryBIO()
    return client.wrap_bio(a, b, server_hostname=host), server.wrap_bio(b, a, server_side=True)

def shake(c, s):
    import ssl
    todo = [c, s]
    for _ in range(10):
        for one in list(todo):
            try:
                one.do_handshake()
                todo.remove(one)
            except ssl.SSLWantReadError:
                pass
        if not todo:
            return True
    return False

def f():
    import os, ssl, tempfile
    out = []
    fd, path = tempfile.mkstemp()
    os.write(fd, (CERT + KEY).encode())
    os.close(fd)
    server = ssl.create_default_context(ssl.Purpose.CLIENT_AUTH)
    server.load_cert_chain(path)
    os.unlink(path)
    server.set_alpn_protocols(["h2", "http/1.1"])
    client = ssl.create_default_context(cadata=CA)
    client.set_alpn_protocols(["http/1.1"])
    out.append((client.cert_store_stats(), len(client.get_ca_certs()), client.get_ca_certs()[0]["subject"]))
    for host in ["localhost", "a.example.org", "127.0.0.1", "a.b.example.org", "example.com", "10.0.0.1"]:
        c, s = pair(client, server, host)
        try:
            out.append((host, shake(c, s), c.version(), c.cipher()[2], c.selected_alpn_protocol(), s.selected_alpn_protocol()))
        except ssl.SSLCertVerificationError as e:
            out.append((host, e.reason, e.library, e.verify_code, e.verify_message, e.args[0], str(e).split(" (_ssl")[0]))
    c, s = pair(client, server, "localhost")
    try:
        c.getpeercert()
    except ValueError as e:
        out.append(str(e))
    try:
        c.read()
    except ssl.SSLWantReadError as e:
        out.append((e.errno, str(e).split(" (_ssl")[0]))
    out.append((c.version(), c.cipher(), shake(c, s)))
    cert = c.getpeercert()
    out.append(sorted(cert))
    out.append((cert["subject"], cert["issuer"], cert["subjectAltName"], cert["version"], cert["notBefore"], cert["notAfter"], cert["serialNumber"]))
    out.append((ssl.DER_cert_to_PEM_cert(c.getpeercert(True)) == CERT, len(c.get_verified_chain()), len(c.get_unverified_chain()), s.getpeercert()))
    data = bytes(range(256)) * 300
    sent, got = 0, b""
    while len(got) < len(data):
        if sent < len(data):
            sent += c.write(data[sent:])
        try:
            while True:
                got += s.read(5000)
        except ssl.SSLWantReadError:
            pass
    out.append((sent, got == data))
    buf = bytearray(4)
    s.write(b"abcdef")
    out.append((c.read(4, buf), bytes(buf), c.pending(), c.read(10)))
    for one in (c, s, c):
        try:
            out.append(one.unwrap())
        except ssl.SSLWantReadError:
            out.append("want read")
    # A server that nobody vouches for.
    strict = ssl.create_default_context(cadata=OTHER)
    c, s = pair(strict, server, "localhost")
    try:
        shake(c, s)
    except ssl.SSLError as e:
        out.append((type(e).__name__, e.verify_code, isinstance(e, ValueError), str(e).split(" (_ssl")[0]))
    try:
        s.do_handshake()
    except ssl.SSLError as e:
        out.append((e.reason, str(e).split(" (_ssl")[0]))
    # The certificate is checked, and the name is not.
    strict = ssl.create_default_context(cadata=CA)
    strict.check_hostname = False
    c, s = pair(strict, server, "example.com")
    out.append(shake(c, s))
    strict = ssl.create_default_context(cadata=OTHER)
    strict.check_hostname = False
    c, s = pair(strict, server, "localhost")
    try:
        shake(c, s)
    except ssl.SSLCertVerificationError as e:
        out.append(e.verify_code)
    # Nothing is checked.
    lax = ssl._create_unverified_context()
    c, s = pair(lax, server, "example.com")
    out.append((shake(c, s), c.getpeercert(), len(c.getpeercert(True)) > 100))
    lax.maximum_version = ssl.TLSVersion.TLSv1_2
    c, s = pair(lax, server, None)
    out.append((shake(c, s), c.version(), s.version()))
    # The connection ends in the middle.
    a, b = ssl.MemoryBIO(), ssl.MemoryBIO()
    c = client.wrap_bio(a, b, server_hostname="localhost")
    a.write_eof()
    try:
        c.do_handshake()
    except ssl.SSLError as e:
        out.append((type(e).__name__, e.errno))
    a = ssl.MemoryBIO()
    b = ssl.MemoryBIO()
    a.write(b"HTTP/1.1 400 Bad Request\\r\\n\\r\\n")
    try:
        client.wrap_bio(a, b, server_hostname="localhost").do_handshake()
    except ssl.SSLError as e:
        # The words depend on the version of OpenSSL.
        out.append((type(e).__name__, e.errno, e.library))
    out.append((a.write(b"xyz"), a.eof, a.write_eof(), a.eof))
    try:
        client.load_verify_locations(cadata="nothing")
    except ssl.SSLError as e:
        out.append(str(e).split(" (_ssl")[0])
    for bad in [lambda: ssl.SSLContext(99), lambda: client.wrap_bio(a, b, server_side=True),
                lambda: client.set_ciphers("nope"), lambda: ssl.SSLObject(), lambda: "a..b".encode("idna")]:
        try:
            bad()
            out.append("no error")
        except (ssl.SSLError, ValueError, TypeError) as e:
            out.append((type(e).__name__, str(e).split(" (_ssl")[0] if not isinstance(e, UnicodeError) else ""))
    return "\\n".join(repr(x) for x in out)
''',
    'int_of_bytes': '''\
def f():
    out = [int(b"12"), int(b"ff", 16), int(bytearray(b" 7 "))]
    for x in [b"x", b""]:
        try:
            int(x)
        except ValueError as e:
            out.append(str(e))
    return repr(out)
''',
    'class_body_methods_under_if': '''\
class A:
    def __init__(self):
        self.v = 1

    @property
    def p(self):
        return self.v

    @p.setter
    def p(self, v):
        self.v = v

    def m(self, x=1):
        return "A" + str(x)

    @classmethod
    def c(cls):
        return cls.__name__

class B(A):
    if hasattr(A, "p"):
        @property
        def p(self):
            return super().p + 10

        @p.setter
        def p(self, v):
            super(B, B).p.__set__(self, v * 2)

        def m(self, x=2):
            return "B" + super().m(x)

        @classmethod
        def c(cls):
            return super().c() + "!"
    else:
        def m(self):
            return "never"
    try:
        def q(self):
            return super().m()
    except NameError:
        pass

class E(OSError):
    pass

class F(E, ValueError):
    def __str__(self):
        return "F:" + str(self.strerror)

def f():
    b = B()
    out = [b.p, b.m(), b.m(5), b.q(), B.c()]
    b.p = 4
    out.append((b.p, b.v))
    e = F(3, "text")
    out.append((e.errno, e.strerror, e.args, str(e), e.filename))
    e = E(2, "text", "name")
    out.append((e.errno, str(e), e.filename))
    e.strerror = "new"
    e.errno = 7
    out.append((e.errno, e.strerror, str(e)))
    e = E("one")
    out.append((e.errno, e.strerror, str(e)))
    return repr(out)
''',
    'module_names_of_builtins': '''\
ConnectionError = ConnectionError
str = str
if len([1]) == 2:
    len = None
    sorted = None
def abs(x):
    return ('mine', x)
class A:
    str = 'inner'
    def m(self, str=None):
        return (str, len([1]), [str for str in 'ab'])
    k = str
def g(x, max=None):
    def h():
        return max
    return str(x) + repr(len([1, 2])) + repr(h())
def f():
    out = [ConnectionError.__name__, g(3), str(5), abs(-1), sorted([2, 1]), A().m(4), A.k]
    out.append([str(x) for x in range(2)])
    out.append(isinstance('a', str))
    out.append((lambda str: str)(3))
    return repr(out)
''',
    'exit_stack': '''\
from contextlib import ExitStack
class C:
    def __init__(self, n, log, swallow=False):
        self.n, self.log, self.swallow = n, log, swallow
    def __enter__(self):
        self.log.append(('in', self.n))
        return self.n
    def __exit__(self, t, e, tb):
        self.log.append(('out', self.n, t and t.__name__))
        return self.swallow
def f():
    log = []
    with ExitStack() as s:
        log.append(s.enter_context(C(1, log)))
        s.callback(log.append, 'cb')
        s.push(C(2, log))
        s.push(lambda t, e, tb: log.append(('fn', t)))
    with ExitStack() as s:
        s.enter_context(C(3, log, True))
        s.enter_context(C(4, log))
        raise ValueError('x')
    with ExitStack() as s:
        s.enter_context(C(5, log))
        kept = s.pop_all()
    log.append('left')
    kept.close()
    try:
        with ExitStack() as s:
            s.enter_context(C(6, log))
            raise KeyError('k')
    except KeyError as e:
        log.append(repr(e))
    try:
        ExitStack().enter_context(3)
    except TypeError as e:
        log.append(str(e))
    def bad():
        raise OSError('late')
    try:
        with ExitStack() as s:
            s.enter_context(C(7, log))
            s.callback(bad)
            raise KeyError('first')
    except OSError as e:
        log.append((str(e), repr(e.__context__)))
    return repr(log)
''',
    'selectors_module': '''\
import selectors
import socket
def f():
    out = []
    a, b = socket.socketpair()
    with selectors.DefaultSelector() as sel:
        key = sel.register(a, selectors.EVENT_READ, 'data')
        out.append((key.fileobj is a, key.events, key.data, sel.select(0)))
        b.sendall(b'hi')
        out.append([(k.data, ev) for k, ev in sel.select(5)])
        sel.modify(a, selectors.EVENT_READ | selectors.EVENT_WRITE, 'both')
        out.append([(k.data, ev) for k, ev in sel.select(5)])
        try:
            sel.register(a, selectors.EVENT_READ)
        except KeyError as e:
            out.append('already registered' in str(e))
        try:
            sel.register(b, 0)
        except ValueError as e:
            out.append(str(e))
        out.append(len(sel.get_map()))
        sel.unregister(a)
        out.append(len(sel.get_map()))
    a.close()
    b.close()
    return repr(out)
''',
    'private_names': '''\
def f():
    out = [type(5).__qualname__, int.__qualname__, type(5).__module__, type("").__qualname__, type(None).__qualname__, type([]).__qualname__]
    class A:
        def set(self, __c: str, *__a, __k=3, **__kw) -> str:
            __z = __c + "!"
            g = lambda __q: __q + __c
            def __h(__r):
                return __r * 2
            return __c, __z, __a, __k, sorted(__kw), g("q"), [__i for __i in __c], __h("w")
        def __hid(self):
            return 1
        def names(self):
            return self.__hid.__name__, self._A__hid()
    out.append(A().set("ab", 1, 2, _A__k=5, u=1))
    out.append(A().set(_A__c="ab"))
    out.append(A().names())
    return repr(out)
''',
    'active_exception': '''\
import sys
import contextlib
for name in ('one', 'two'):
    locals()[name] = name * 2
def f():
    log = [one, two, sys.exception()]
    class C:
        def __enter__(self):
            return self
        def __exit__(self, *exc):
            log.append(('exit', repr(sys.exception()), sys.exception() is exc[1]))
            return True
    with C():
        raise ValueError(1)
    with C():
        pass
    try:
        try:
            raise KeyError(2)
        finally:
            log.append(('finally', repr(sys.exception())))
            try:
                raise OSError(3)
            except OSError as e:
                log.append((repr(e.__context__), repr(sys.exception())))
            log.append(repr(sys.exception()))
    except KeyError as e:
        log.append(repr(e.__context__))
    log.append(sys.exception())
    return repr(log)
''',
    'protocols': '''\
from typing import Protocol, runtime_checkable, Any, TypeVar, Generic, Iterable
T = TypeVar("T", covariant=True)
@runtime_checkable
class HasItems(Protocol[T]):
    def items(self) -> Iterable[T]: ...
@runtime_checkable
class Sized2(Protocol):
    name: str
    def __len__(self) -> int: ...
@runtime_checkable
class Both(HasItems[T], Sized2, Protocol): ...
class Plain(Protocol):
    def run(self): ...
class Impl(Plain):
    def run(self): return "ran"
class HasName:
    name = "n"
    def __len__(self): return 0
class Late:
    def __init__(self): self.items = lambda: 1
class NoneItems:
    items = None
class Dyn:
    def __getattr__(self, n): return lambda: n
def f():
    out = [isinstance(x, HasItems) for x in ({}, [], "a", 5, Late(), NoneItems(), None, HasName(), Dyn())]
    out += [isinstance(x, Sized2) for x in ({}, HasName(), 3)]
    out += [isinstance(x, Both) for x in ({}, HasName())]
    out += [issubclass(dict, HasItems), issubclass(list, HasItems), issubclass(Late, HasItems), Impl().run()]
    for fn in (lambda: isinstance({}, Plain), lambda: Plain(), lambda: issubclass(HasName, Sized2), lambda: HasItems()):
        try:
            out.append(fn())
        except TypeError as e:
            out.append(str(e))
    out += [isinstance({}, (HasItems, int)), isinstance(5, (HasItems, int))]
    try:
        runtime_checkable(HasName)
    except TypeError as e:
        out.append(str(e).split(',')[0])
    return repr(out)
''',
    'json_errors': '''\
import json
class E1(ValueError):
    pass
class Bad(json.JSONDecodeError, E1):
    def __init__(self, *args, **kw):
        json.JSONDecodeError.__init__(self, *args)
        E1.__init__(self, *self.args)
class Proxy:
    @property
    def __class__(self):
        return dict
def f():
    out = []
    try:
        json.loads('{"a": 1,\\n x}')
    except json.JSONDecodeError as e:
        out.append((e.msg, e.doc, e.pos, e.lineno, e.colno, str(e), e.args, repr(e), type(e).__name__, isinstance(e, ValueError)))
        b = Bad(e.msg, e.doc, e.pos)
        out.append((str(b), b.msg, b.pos, b.args, b.__traceback__ is None, repr(b)))
    try:
        raise E1(3)
    except E1 as e:
        out.append((hasattr(e, '__traceback__'), e.with_traceback(None) is e, e.args))
    d = json.JSONDecodeError("m", "a\\nbcd", 3)
    out.append((str(d), d.lineno, d.colno, d.args))
    e = OSError(1, "x"); out.append(e.__traceback__)
    p = Proxy()
    out.append((isinstance(p, dict), isinstance(p, Proxy), isinstance(p, list), p.__class__ is dict, type(p) is Proxy))
    for s in ('', '[1,', '{"a"', '"abc', '[1 2]', 'nul', '{1:2}', '1 2', '"\\\\x"', '[1,]', '{"a":1,}', '"a\\nb"', 'nullx', '{"a":1 "b"}', '[NaN]', '-', '{"a": 1, "a": 2}'):
        try:
            out.append(json.loads(s))
        except ValueError as e:
            out.append(str(e))
    text = '{"a": 1.50, "b": [2, -Infinity], "a": {"c": 3e1}}'
    out.append(json.loads(text, object_pairs_hook=lambda pairs: [tuple(p) for p in pairs]))
    out.append(json.loads(text, parse_float=str, parse_int=lambda t: t + '!', parse_constant=lambda t: t))
    out.append(json.loads('"a\\tb"', strict=False))
    return repr(out)
''',
    'code_pages': '''\
import io
import os.path
import sys
def f():
    out = []
    every = bytes(range(1, 256))
    out.append(every.decode("cp437"))
    out.append(every.decode("CP437").encode("ibm437") == every)
    out.append(bytes(b for b in every if b not in (0x81, 0x8d, 0x8f, 0x90, 0x9d)).decode("windows-1252"))
    out.append("\\u20ac \\u201cq\\u201d \\u00e9".encode("cp1252"))
    for name, errors in (("cp1252", "strict"), ("cp1252", "replace"), ("cp1252", "ignore"), ("cp1252", "backslashreplace"), ("cp437", "xmlcharrefreplace"), ("cp437", "strict")):
        try:
            out.append("a\\u0100\\u0101b\\u20ac".encode(name, errors))
        except UnicodeEncodeError as e:
            out.append(str(e))
        try:
            out.append(b"a\\x81\\x82".decode(name, errors))
        except (UnicodeDecodeError, TypeError) as e:
            out.append(str(e))
    out.append(io.TextIOWrapper(io.BytesIO(b"\\x82\\n\\x80"), encoding="cp437").read())
    out.append(sys.modules["os.path"] is os.path)
    return repr(out)
''',
    'tar_files': '''\
import tarfile, os, tempfile, shutil, gzip
def f():
    out = []
    d = tempfile.mkdtemp()
    os.makedirs(os.path.join(d, "ar", "x"))
    with open(os.path.join(d, "ar", "x", "1.txt"), "wb") as fp:
        fp.write(b"one")
    for mode in ("w", "w:gz"):
        p = os.path.join(d, "t" + mode[2:])
        with tarfile.open(p, mode) as t:
            t.add(os.path.join(d, "ar"), arcname="q")
        with open(p, "rb") as fp:
            raw = fp.read()
        raw = gzip.decompress(raw) if mode != "w" else raw
        out.append((len(raw), raw[:3], raw[257:262]))
        with tarfile.open(p, "r" + mode[1:]) as t:
            out.append(t.getnames())
            out.append(t.extractfile("q/x/1.txt").read())
            t.extractall(os.path.join(d, "o"), filter="data")
        with tarfile.open(p) as t:
            out.append(sorted(m.name for m in t))
    shutil.rmtree(d)
    return repr(out)
''',
    'nul_patterns': '''\
import difflib
import http.client
import os
import re
def f():
    out = []
    out.append([re.sub("[\\x00-\\x20\\x7f]", "_", "a b\\tc\\x7f"), re.compile("[^\\0-\\x7f]").findall("a\\u00e9b"), re.search(r"\\0", "abc")])
    out.append([repr(os.path.ALLOW_MISSING), bool(os.path.ALLOW_MISSING)])
    d = os.path.realpath(os.curdir)
    out.append(os.path.realpath(os.path.join(d, "no", "..", "nope", "a"), strict=os.path.ALLOW_MISSING) == os.path.join(d, "nope", "a"))
    try:
        http.client.HTTPConnection("x.org").putrequest("GET", "/a b")
    except http.client.InvalidURL as e:
        out.append(str(e))
    h = difflib.HtmlDiff(wrapcolumn=12)
    out.append(h.make_table(["one two\\n", "three\\n", "four five six seven\\n"], ["one twp\\n", "three\\n", "four  five six\\n", "x\\n"], context=True, numlines=1))
    return repr(out)
''',
    'copy_parts': '''\
from copy import copy, deepcopy
from collections import defaultdict, deque, OrderedDict, Counter, namedtuple
from datetime import date, timedelta, datetime, timezone
from decimal import Decimal
from fractions import Fraction
from pathlib import PurePosixPath
from enum import IntEnum
import csv
P = namedtuple('P', 'x y')
class S(set):
    pass
class L(list):
    pass
class D(dict):
    pass
class E(Exception):
    pass
class St(str):
    pass
def items():
    s = S([1]); s.k = [2]
    l = L([1, [2]]); l.k = 1
    d = D(a=[1]); d.k = 1
    t = St('q'); t.k = 5
    e = E('m', 2); e.k = 1
    dd = defaultdict(list); dd['a'].append(1)
    return [s, l, d, t, e, dd, {3}, frozenset([1]), bytearray(b'ab'), range(1, 9, 2), slice(1, 2), 3+4j, deque([1, [2]], 5), OrderedDict(b=1, a=[2]),
        Counter('aab'), P(1, [2]), date(2024, 1, 2), timedelta(1, 2), datetime(2024, 1, 2, tzinfo=timezone.utc), Decimal('1.50'), Fraction(1, 3), PurePosixPath('a/b')]
def show(x):
    return (type(x).__name__, repr(x), getattr(x, 'k', None))
class M(IntEnum):
    A = 2
def built(x):
    parts = x.__reduce_ex__(4)
    make, args, state, items, pairs = (tuple(parts) + (None, None, None))[:5]
    y = make(*args)
    if state:
        y.__setstate__(state) if hasattr(y, '__setstate__') else vars(y).update(state)
    for item in items or ():
        y.append(item)
    for key, value in pairs or ():
        y[key] = value
    return y
def f():
    out = []
    for x in items():
        for how in (copy, deepcopy, built):
            if how is built and isinstance(x, (range, date, timedelta, Decimal, Fraction, Counter, complex)):
                continue
            y = how(x)
            out.append(show(y) if show(y) == show(x) and type(y) is type(x) else ('differs', how.__name__, show(y)))
    s = 'a,b'
    out.append([s.count(chr(0)), s.find(chr(0)), s.rfind(chr(0)), chr(0) in s, date(2024, M.A, M.A).isoformat()])
    return repr(out)
''',
    'slices': '''\
import sys
def h():
    a = slice(1, 2)
    d = {3: 1}
    class K:
        def __getitem__(self, k):
            return k
    return [a, str(a), f'{a}', a == slice(1, 2), a == slice(1, 3), slice(None), slice(1, 2) != slice(1, 2, 1), K()[1:2], K()[::2, 1], type(a).__name__, slice(5).indices(3), slice(None, None, -2**80).indices(5), slice('a', 'b')]
def f():
    x = [1, 2, 3]
    out = []
    for g in (lambda: x[:2**40], lambda: 'abc'[1:sys.maxsize], lambda: x[-2**70:2], lambda: x['a':], lambda: 'abc'[1.5:], lambda: (1, 2)[:'b'], lambda: b'abc'[None:'x']):
        try:
            out.append(g())
        except Exception as e:
            out.append(type(e).__name__ + str(e))
    return repr([h(), out])
''',
    'recursion_900': '''\
def depth(n):
    if n == 0:
        return 0
    return 1 + depth(n - 1)
def f():
    return repr(depth(900))
''',
    'arith_ints': '''\
import operator as o
OPS = [o.add, o.sub, o.mul, o.truediv, o.floordiv, o.mod, o.and_, o.or_, o.xor, o.eq, o.ne, o.lt, o.le, o.gt, o.ge]
def run(op, *args):
    try:
        return repr(op(*args))
    except Exception as e:
        return type(e).__name__ + ':' + str(e)
def f():
    xs = [0, 1, -1, 2, -3, 7, 46341, 2147483647, -2147483647, 2147483646, -2147483648, 2147483648, 2 ** 53 + 1, True, False]
    out = []
    for op in OPS:
        out.append(','.join(run(op, x, y) for x in xs for y in xs))
    out.append(','.join(run(op, x, y) for op in (o.lshift, o.rshift, o.pow) for x in xs for y in (0, 1, 2, 5, 30, 31, 32, 33, True, -1)))
    out.append(','.join(run(op, x) for op in (o.neg, o.pos, o.invert, abs, bool, o.not_) for x in xs))
    return '|'.join(out)
''',
    'int_ratio': '''\
def f():
    out = []
    xs = [1, 3, 7, 10 ** 17 + 1, 2 ** 53 + 1, 2 ** 54 + 2, 2 ** 100 - 1, 3 ** 200, 10 ** 308, 2 ** 1024 - 1, 2 ** 1024, 10 ** 400, 0]
    for x in xs:
        for y in (1, -3, 7, 2 ** 53 + 1, 3 ** 100, 10 ** 308, 2 ** 1074, 2 ** 1075, 10 ** 400 + 1, True):
            for a, b in ((x, y), (-x, y)):
                try:
                    out.append(a / b)
                except OverflowError as e:
                    out.append(str(e))
    return repr(out)
''',
    'arith_floats': '''\
import operator as o
OPS = [o.add, o.sub, o.mul, o.truediv, o.floordiv, o.mod, o.eq, o.ne, o.lt, o.le, o.gt, o.ge]
def run(op, *args):
    try:
        return repr(op(*args))
    except Exception as e:
        return type(e).__name__ + ':' + str(e)
def f():
    inf = float('inf')
    xs = [0.0, -0.0, 0.1, -2.5, 3.0, 1e308, 5e-324, inf, -inf, float('nan'), 2.0 ** 53, 1e22]
    ys = xs + [0, 1, -3, 2147483647, 2 ** 53 + 1, True, False]
    out = []
    for op in OPS:
        out.append(','.join(run(op, x, y) + ' ' + run(op, y, x) for x in xs for y in ys))
    out.append(','.join(run(op, x) for op in (o.neg, o.pos, abs, bool, o.not_, o.and_, o.invert) for x in xs if op is not o.and_))
    out.append(','.join(run(op, 1.5, 1) for op in (o.and_, o.or_, o.xor, o.lshift, o.rshift)))
    return '|'.join(out)
''',
    'arith_strings': '''\
import operator as o
def run(op, *args):
    try:
        return repr(op(*args))
    except Exception as e:
        return type(e).__name__ + ':' + str(e)
def f():
    xs = ['', 'a', 'B', 'ab', '10', '\\u00e9', '\\u65e5', '\\U0001f600', 'z', '9']
    out = [','.join(run(op, x, y) for x in xs for y in xs) for op in (o.add, o.eq, o.ne, o.lt, o.le, o.gt, o.ge)]
    others = [1, 1.5, True, None, b'a', [1], (1,)]
    out += [','.join(run(op, x, y) + ' ' + run(op, y, x) for x in ('a', '1') for y in others) for op in (o.add, o.sub, o.eq, o.ne, o.lt, o.ge)]
    out.append(','.join(run(o.mul, x, n) for x in ('ab', '') for n in (0, 1, 3, -1, True)))
    return '|'.join(out)
''',
    'dict_many_keys': '''\
def f():
    d = {}
    for i in range(300):
        d[i * 7 % 211] = i
        d['k%d' % (i % 97)] = i
        d[(i % 13, i % 3)] = i
        d[i / 4] = -i
    out = [len(d), d[5.0], d[True], d['k96'], d[(12, 2)], d[0.25], 1000 in d, 'k97' in d]
    for i in range(0, 200, 3):
        d.pop(i, None)
        d.pop('k%d' % i, None)
    d['new'] = 1
    d[10 ** 20] = 2
    out += [len(d), d.get(3), d.get(4), d['k1'], d.get('k3', 'gone'), d['new'], d[1e20], list(d)[:12], list(d)[-3:]]
    e = d.copy()
    del e['new']
    e['x'] = 3
    d['y'] = 4
    out += ['new' in d, 'x' in d, 'y' in e, d['y'], e['x'], d.popitem(), 'y' in d, e == d]
    s = set(range(100))
    s |= {1000 + i for i in range(50)}
    s -= set(range(0, 100, 2))
    s.discard(1049)
    s.add(0)
    t = s.copy()
    t.add('t')
    out += [len(s), 1 in s, 2 in s, 1049 in s, 1048 in s, 0 in s, 't' in s, 't' in t, 1.0 in s, sorted(s)[:4]]
    long = {'x' * 20000 + str(i): i for i in range(40)}
    out += [long['x' * 20000 + '39'], ('x' * 20000) in long]
    return repr(out)
''',
    'deepcopy_tuple': '''\
from copy import deepcopy
def f():
    t = ([1], 2)
    u = deepcopy(t)
    u[0].append(5)
    from collections import namedtuple
    P = namedtuple('P', 'x y')
    p = P([1], 2)
    q = deepcopy(p)
    q.x.append(3)
    s = (1, 'a', (2, 3))
    return repr([t, u, t[0] is u[0], p, q, type(q) is P, deepcopy(s) is s])
''',
    "container_aliasing": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    a = [1, 2, 3]
    b = a.copy()
    c = a[:]
    t = tuple(a)
    a.append(a)
    a[0] = "x"
    a[-2] = None
    print(b, c, t, len(a), a[3] is a, a[:3])
    a.append(a.pop(0) if a else 0)
    print(a[-1], len(a))
    d = {i: i for i in range(12)}
    e = d.copy()
    ks = d.keys()
    d[3] = d
    d["new"] = d.get(5)
    d[None] = [d.pop(0)]
    print(e, len(d), d[3] is d, list(ks)[-2:], d[None], d["new"])
    s = {1, 2}
    u = s.copy()
    s.add(9)
    s.discard(1)
    print(sorted(s), sorted(u))
    def boom():
        raise KeyError("k")
    try:
        a.append(boom())
    except KeyError:
        print(len(a))
    try:
        a[0] = boom()
    except KeyError:
        print(len(a), a[0])
    for x in b:
        if len(b) < 6:
            b.append(x * 10)
    print(b)
    return "\\n".join(out)
''',
    "generator_errors": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def g():
        try:
            yield 1
            raise StopIteration("inner")
        except StopIteration as e:
            yield str(e)
        raise StopIteration
    it = g()
    print(next(it), next(it))
    try:
        next(it)
    except RuntimeError as e:
        print(e)
    print(list(it))
    def h():
        yield next(iter([]))
    try:
        list(h())
    except RuntimeError as e:
        print("RuntimeError", e)
    def k():
        for i in range(3):
            try:
                yield i
            except ValueError as e:
                print("caught", e)
    it = k()
    print(next(it), it.throw(ValueError("v")), list(it))
    def fails():
        yield 1
        raise KeyError("z")
    it = fails()
    next(it)
    for _ in range(2):
        try:
            print(next(it))
        except (KeyError, StopIteration) as e:
            print(type(e).__name__)
    return "\\n".join(out)
''',
    "comp_range": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    print([i for i in range(5)], [i for i in range(5, 0, -2)], {i: i * i for i in range(3)})
    print([(i, j) for i in range(3) for j in range(i) if i != j])
    fs = [lambda: i for i in range(3)]
    print([f() for f in fs])
    i = "outer"
    print([i for i in range(2)], i)
    n = [0]
    print([n.append(i) for i in range(3)], n)
    print([[x for x in range(y)] for y in range(3)], sum(i for i in range(4)))
    print([y := k for k in range(3)], y)
    try:
        [i for i in range(1.5)]
    except TypeError as e:
        print(e)
    return "\\n".join(out)
''',
    "zero_division": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def t(f):
        try:
            return f()
        except ZeroDivisionError as e:
            return str(e)
    print(t(lambda: 1 // 0), t(lambda: 1 % 0), t(lambda: 1.0 // 0), t(lambda: 1.5 % 0), t(lambda: 1 / 0))
    print(t(lambda: divmod(1, 0)), t(lambda: divmod(1.0, 0)), t(lambda: 0 ** -1), t(lambda: 0.0 ** -1), t(lambda: 10**30 % 0))
    return "\\n".join(out)
''',
    "positional_only": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def g(a, b=2, /, c=3, *, d, e=5):
        return a, b, c, d, e
    def kw(a, b=0, /, **rest):
        return a, b, sorted(rest.items())
    class P:
        def __init__(self, /, x, **attrs):
            self.x, self.attrs = x, attrs
        def m(self, y, /):
            y += 1
            return self.x + y
    def gen(n, /):
        for i in range(n):
            yield i
    def attempt(fn):
        try:
            return fn()
        except TypeError as e:
            return "TypeError: " + str(e)
    print(g(1, d=4), g(1, 9, 8, d=7, e=6))
    print(attempt(lambda: g(a=1, d=2)))
    print(attempt(lambda: g(1, b=1, d=2)))
    print(kw(1, a=5, b=6, c=7))
    p = P(1, self=2)
    print(p.x, p.attrs, p.m(3), list(gen(3)))
    print((lambda x, /, y=1: x + y)(1, y=5))
    return "\\n".join(out)
''',
    "call_messages": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def none(): return 0
    def two(a, b): return 0
    def opt(a, b=1): return 0
    def kwonly(a, *, k=1): return 0
    def attempt(fn):
        try:
            return fn()
        except TypeError as e:
            return str(e)
    print(attempt(lambda: none(1)))
    print(attempt(lambda: none(1, 2)))
    print(attempt(lambda: two(1, 2, 3)))
    print(attempt(lambda: opt(1, 2, 3)))
    print(attempt(lambda: kwonly(1, 2)))
    print(attempt(lambda: two(1, 2, zz=3)))
    print(attempt(lambda: two()))
    print(attempt(lambda: two(1)))
    print(attempt(lambda: two(b=1)))
    return "\\n".join(out)
''',
    "slots": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    class P:
        __slots__ = ("x", "__secret")
        kind = "point"
        def __init__(self, x):
            self.x = x
            self.__secret = 7
        def secret(self): return self.__secret
    class Child(P):
        __slots__ = "y"
    class Open(P):
        pass
    class Listed:
        __slots__ = ["a", "__dict__"]
    class Mixed(Open):
        __slots__ = ()
    def attempt(obj, name, value=1):
        try:
            setattr(obj, name, value)
            return getattr(obj, name)
        except AttributeError as e:
            return str(e)
    print(attempt(P(1), "z"), attempt(P(1), "x"), P(1).secret())
    print(attempt(P(1), "kind"))
    print(attempt(Child(1), "y"), attempt(Child(1), "x"), attempt(Child(1), "z"))
    print(attempt(Open(1), "z"), attempt(Listed(), "z"), attempt(Mixed(1), "z"))
    print([hasattr(o, "__dict__") for o in (P(1), Child(1), Open(1), Listed(), Mixed(1))])
    c = Child(2)
    print(hasattr(c, "y"))
    del c.x
    print(hasattr(c, "x"))
    import copy
    q = copy.copy(P(5))
    print(q.x, q.secret())
    return "\\n".join(out)
''',
    "counter_unary": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    from collections import Counter
    c = Counter(a=-1, b=2, z=0)
    print(+c, -c, type(+c).__name__)
    c["b"] = 5
    print(+c)
    return "\\n".join(out)
''',
    "named_characters": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    print("\\N{BULLET}", "a\\N{LATIN SMALL LETTER E WITH ACUTE}b", len("\\N{GRINNING FACE}"), r"\\N{BULLET}", b"\\N{BULLET}")
    print(f"{1}\\N{BULLET}{2}")
    print("\\u0130".lower() == "i\\u0307", len("\\u0130".lower()), "\\u0130x".casefold() == "i\\u0307x")
    print("\\ufb01".upper(), "\\u0149".upper() == "\\u02bcN", "stra\\u00dfe".upper(), "\\u01c6".title() == "\\u01c5")
    print("\\u039f\\u03a3 \\u03a3".lower() == "\\u03bf\\u03c2 \\u03c3")
    return "\\n".join(out)
''',
    "unbound_locals": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    x = "module"
    def before():
        try:
            print(x)
            x = 1
        except UnboundLocalError as e:
            return str(e)
    def branch(flag):
        if flag:
            x = 1
        try:
            return x
        except UnboundLocalError:
            return "unbound"
    def loop(items):
        for x in items:
            pass
        try:
            return x
        except UnboundLocalError:
            return "unbound"
    def both(flag):
        if flag:
            x = 1
        else:
            x = 2
        return x
    def early(flag):
        if flag:
            x = 3
        else:
            return None
        return x
    def guarded():
        try:
            x = int("q")
        except ValueError:
            pass
        try:
            return x
        except UnboundLocalError:
            return "unbound"
    def gen(flag):
        if flag:
            x = 1
        yield 0
        try:
            yield x
        except UnboundLocalError:
            yield "unbound"
    def aug():
        try:
            x += 1
        except UnboundLocalError:
            return "unbound"
    print(before(), branch(True), branch(False), loop([1, 2]), loop([]))
    print(both(True), both(False), early(True), early(False), guarded(), list(gen(True)), list(gen(False)), aug())
    return "\\n".join(out)
''',
    "str_properties": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    points = list(range(1, 0x700)) + list(range(0x1c80, 0x2200, 3)) + list(range(0x2c00, 0x3100, 5)) + [0xfb01, 0xfb13, 0xff21, 0xff41, 0xff11, 0x10400, 0x10428, 0x1d7ce, 0x1f600, 0x1e900, 0xe000, 0x378, 0xad]
    tests = ["isalpha", "isdigit", "isdecimal", "isnumeric", "isalnum", "isspace", "isupper", "islower", "istitle", "isidentifier", "isprintable", "isascii"]
    for t in tests:
        hits = [p for p in points if getattr(chr(p), t)()]
        print(t, len(hits), sum(hits), hits[-3:])
    for m in ["upper", "lower", "title", "capitalize", "swapcase", "casefold"]:
        total = n = 0
        for p in points:
            r = getattr(chr(p), m)()
            n += len(r)
            total += sum(ord(c) for c in r)
        print(m, n, total)
    return "\\n".join(out)
''',
    "str_case_words": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    words = ["hello world", "they're bill's 3rd", "HeLLo", "", "a1b", "\\u01c4x \\u01c6", "\\u03a3\\u03a3 \\u03a3a\\u03a3", "\\ufb03x", "A\\u03a3.", "x\\u0345\\u03a3"]
    for w in words:
        print([ascii(getattr(w, m)()) for m in ("upper", "lower", "title", "capitalize", "swapcase", "casefold")])
        print([getattr(w, t)() for t in ("isupper", "islower", "istitle", "isalpha", "isidentifier", "isprintable")])
    s = "\\x1f\\x0b\\u00a0 a\\u2003b\\x0c\\x85c \\u3000\\x1c"
    print([ascii(x) for x in (s.strip(), s.lstrip(), s.rstrip())], ascii(s.split()), ascii(s.split(None, 1)), ascii(s.rsplit(None, 1)))
    print(ascii("a\\x0bb\\x0cc\\x1cd\\x85e\\u2028f\\r\\ng\\rh".splitlines()), ascii("a\\r\\nb\\x85c".splitlines(True)))
    return "\\n".join(out)
''',
    "unary_plus": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    for v in ("a", [1], None, (1,), {}):
        try:
            print(+v)
        except TypeError as e:
            print(e)
    print(+True, +1.5, +(2 ** 70))
    return "\\n".join(out)
''',
    "empty_range_loop": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    i = 5
    for i in range(0):
        pass
    print(i)
    for j in range(3):
        j += 10
    print(j)
    def g(n):
        k = "before"
        for k in range(n):
            pass
        return k
    print(g(0), g(2))
    return "\\n".join(out)
''',
    "argument_errors": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    class P:
        def m(self, a): return a
        def __init__(self, x=0, *, y=1): self.x = x
    def star(a, *args, k): return (a, args, k)
    def many(a, b, c, d=4): return 0
    def kw2(a, *, k, j): return 0
    def multi(a, b): return (a, b)
    def collect(a, **kw): return (a, kw)
    def attempt(fn):
        try:
            return fn()
        except TypeError as e:
            return str(e)
    p = P()
    print(attempt(lambda: p.m()))
    print(attempt(lambda: p.m(1, 2)))
    print(attempt(lambda: P(1, 2)))
    print(attempt(lambda: P(z=1)))
    print(attempt(lambda: star(1)))
    print(attempt(lambda: star(1, 2, 3, k=4)))
    print(attempt(lambda: star(k=4)))
    print(attempt(lambda: many()))
    print(attempt(lambda: many(1, 2, 3, 4, 5, 6)))
    print(attempt(lambda: kw2(1)))
    print(attempt(lambda: kw2(1, 2, k=1, j=2)))
    print(attempt(lambda: multi(1, a=2)))
    print(attempt(lambda: multi(1, 2, b=2)))
    print(attempt(lambda: collect(1, a=2)))
    print(attempt(lambda: collect(1, 2)))
    print(attempt(lambda: multi(*[1, 2, 3])))
    print(attempt(lambda: multi(**{"a": 1})))
    print(attempt(lambda: str(multi(1, multi(2)))))
    return "\\n".join(out)
''',
    "except_star": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def tree(e, depth=0):
        if isinstance(e, BaseExceptionGroup):
            return (type(e).__name__, e.message, [tree(x) for x in e.exceptions])
        return type(e).__name__ + ":" + str(e)
    def run(make):
        seen = []
        try:
            try:
                raise make()
            except* ValueError as g:
                seen.append(("value", tree(g)))
            except* (TypeError, KeyError) as g:
                seen.append(("type", tree(g)))
            else:
                seen.append("else")
            finally:
                seen.append("finally")
        except BaseException as e:
            seen.append(("left", tree(e)))
        return seen
    print(run(lambda: ExceptionGroup("eg", [ValueError("a"), TypeError("b"), ValueError("c")])))
    print(run(lambda: ExceptionGroup("eg", [ValueError("a"), OSError("b"), ExceptionGroup("in", [KeyError("k"), OSError("z")])])))
    print(run(lambda: ValueError("plain")))
    print(run(lambda: OSError("plain")))
    def handler_raises():
        try:
            try:
                raise ExceptionGroup("eg", [ValueError("a"), TypeError("b")])
            except* ValueError:
                raise RuntimeError("new")
            except* TypeError:
                pass
        except BaseException as e:
            return tree(e)
    print(handler_raises())
    def reraise():
        try:
            try:
                raise ExceptionGroup("eg", [ValueError("a"), TypeError("b"), OSError("c")])
            except* ValueError:
                raise
            except* TypeError:
                pass
        except BaseException as e:
            return tree(e)
    print(reraise())
    def nothing():
        r = []
        try:
            r.append(1)
        except* ValueError:
            r.append(2)
        else:
            r.append(3)
        return r
    print(nothing())
    def gen():
        try:
            yield 1
            raise ExceptionGroup("eg", [ValueError("a"), TypeError("b")])
        except* ValueError as g:
            yield len(g.exceptions)
        except* TypeError as g:
            yield str(g)
    print(list(gen()))
    def loop():
        r = []
        for i in range(3):
            try:
                if i == 1:
                    raise ValueError(i)
                r.append(i)
            except* ValueError as g:
                r.append(repr(g))
        return r
    print(loop())
    return "\\n".join(out)
''',
    "float_hex": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    for s in ["0x1.8p1", "0x1p-1074", "-0x1.8p+3", "1.8", "0xA", "  0x.8p0 ", "inf", "-nan", "0x1.fffffffffffffp+1023", "0x1.00000000000008p0", "0x1.00000000000018p0", "0x0.1p-1070"]:
        print(repr(float.fromhex(s)))
    for s in ["", "0x", "zz", "0x1p", "0x1p1024"]:
        try:
            float.fromhex(s)
        except (ValueError, OverflowError) as e:
            print(type(e).__name__, e)
    print([x.hex() for x in (1.5, -0.1, 0.0, -0.0, 5e-324, 1e308, float("inf"), float("nan"))])
    print(float.fromhex((0.1).hex()) == 0.1)
    return "\\n".join(out)
''',
    "class_mro": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    class A: pass
    class B(A): pass
    class C(A): pass
    class D(B, C): pass
    print([c.__name__ for c in D.mro()], [c.__name__ for c in D.__mro__])
    print([c.__name__ for c in bool.mro()], [c.__name__ for c in KeyError.mro()])
    return "\\n".join(out)
''',
    "zip_strict": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def attempt(*a, **k):
        out = []
        try:
            for x in zip(*a, **k):
                out.append(x)
        except (ValueError, TypeError) as e:
            out.append(str(e))
        return out
    print(attempt([1, 2], [1], strict=True))
    print(attempt([1], [1, 2], strict=True))
    print(attempt([1], [1], [1, 2], strict=True))
    print(attempt([1, 2], [1, 2], [1], strict=True))
    print(attempt([1, 2], "ab", strict=True), attempt([1, 2], [3], strict=False), attempt(strict=True))
    print(attempt([1], bogus=1))
    return "\\n".join(out)
''',
    "iter_sentinel": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    it = iter([1, 2, 3, 0, 5])
    print(list(iter(lambda: next(it), 0)), next(it))
    import io
    f = io.StringIO("abcdefg")
    print(list(iter(lambda: f.read(3), "")))
    k = iter([].pop, 1)
    try:
        next(k)
    except IndexError as e:
        print(e)
    try:
        iter([1], 2)
    except TypeError as e:
        print(e)
    return "\\n".join(out)
''',
    "lambda_yield": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    g = (lambda: (yield))()
    print(next(g), type(g).__name__)
    h = lambda n: (yield from range(n))
    print(list(h(3)))
    k = lambda x: ((yield x), (yield x + 1))
    it = k(4)
    print(next(it), it.send("a"))
    try:
        it.send("b")
    except StopIteration as e:
        print(e.value)
    return "\\n".join(out)
''',
    "function_info": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import inspect
    from typing import Optional, get_type_hints
    def g(a, b: int = 2, *c, d=3, **e) -> str:
        "doc"
    def h(x, /, y: "str", *, z: Optional[int] = None): pass
    def plain(): pass
    class K:
        def m(self, a, b=[1]): pass
        @staticmethod
        def s(q: float): pass
        @classmethod
        def c(cls, r=1): pass
    class I:
        def __init__(self, u, v=2): pass
    print(g.__defaults__, g.__kwdefaults__, h.__defaults__, h.__kwdefaults__, plain.__defaults__, plain.__kwdefaults__)
    print(g.__annotations__, plain.__annotations__, h.__annotations__["y"])
    c = g.__code__
    print(c.co_argcount, c.co_kwonlyargcount, c.co_posonlyargcount, c.co_name, c.co_varnames[:5], h.__code__.co_posonlyargcount)
    print(inspect.signature(g), inspect.signature(h), inspect.signature(plain))
    print(inspect.signature(K().m), inspect.signature(K.m), inspect.signature(K.s), inspect.signature(K.c), inspect.signature(I))
    s = inspect.signature(g)
    print(list(s.parameters), s.return_annotation, s.parameters["b"].default, s.parameters["b"].annotation)
    print([str(p.kind) for p in s.parameters.values()], s.parameters["a"].default is inspect.Parameter.empty)
    print([p.kind.name for p in inspect.signature(h).parameters.values()], repr(s.parameters["b"]), repr(s))
    print(get_type_hints(g), get_type_hints(h)["y"])
    b = s.bind(1, 5, 6, 7, d=8, k=9)
    print(b.args, b.kwargs, dict(b.arguments))
    b = inspect.signature(h).bind(1, "y")
    b.apply_defaults()
    print(b.arguments)
    try:
        s.bind()
    except TypeError as e:
        print(e)
    try:
        inspect.signature(plain).bind(1)
    except TypeError as e:
        print(e)
    print(inspect.isfunction(g), inspect.getdoc(g), inspect.signature(lambda x, y=1: x))
    print(inspect.getfullargspec(g))
    return "\\n".join(out)
''',
    "dispatch_annotations": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    from functools import singledispatch, singledispatchmethod
    @singledispatch
    def show(x):
        return "obj"
    @show.register
    def _(x: int):
        return "int"
    @show.register
    def _(x: list | tuple):
        return "seq"
    class A:
        @singledispatchmethod
        def go(self, x):
            return "obj"
        @go.register
        def _(self, x: str):
            return "str"
    print(show(1), show([]), show(()), show("s"), show(True), A().go(1), A().go("a"))
    try:
        @show.register
        def _(x):
            return 0
    except TypeError as e:
        print(str(e)[:40])
    return "\\n".join(out)
''',
    "string_template": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    from string import Template
    t = Template("$a-${b} $$ $a")
    print(t.substitute(a=1, b=2), t.substitute({"a": 3, "b": 4}, b=5), t.safe_substitute(a=1))
    print(t.is_valid(), t.get_identifiers(), t.template, Template("$").is_valid())
    for text, kw in [("$x", {}), ("bad $ here", {}), ("l1\\nl2 $5", {})]:
        try:
            Template(text).substitute(**kw)
        except (KeyError, ValueError) as e:
            print(type(e).__name__, e)
    class P(Template):
        delimiter = "%"
        idpattern = "[a-z]+_[a-z]+"
    print(P("%with_under %notunder $x").safe_substitute(with_under="W", notunder="N"))
    return "\\n".join(out)
''',
    "uuid_objects": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import uuid
    u = uuid.UUID("12345678-1234-5678-1234-567812345678")
    print(u, repr(u), u.hex, u.int, u.bytes, u.version, u.variant, u.urn, u.fields)
    print(uuid.uuid3(uuid.NAMESPACE_DNS, "python.org"), uuid.uuid5(uuid.NAMESPACE_URL, "x"))
    print(uuid.UUID(int=5), uuid.UUID(bytes=bytes(range(16))), uuid.UUID(bytes_le=bytes(range(16))))
    r = uuid.uuid4()
    print(r.version, len(str(r)), r == uuid.UUID(str(r)), r != uuid.uuid4(), hash(r) == hash(uuid.UUID(r.hex)))
    print(uuid.UUID(int=1) < uuid.UUID(int=2), uuid.uuid1().version, uuid.UUID("{12345678123456781234567812345678}") == u)
    print(uuid.uuid7().version, uuid.uuid8(1, 2, 3))
    for bad in ["xyz", "1234"]:
        try:
            uuid.UUID(bad)
        except ValueError as e:
            print(e)
    return "\\n".join(out)
''',
    "pathlib_paths": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    from pathlib import Path, PurePath, PosixPath, WindowsPath
    import tempfile, os
    d = Path(tempfile.mkdtemp())
    a = d / "a.txt"
    print(a.write_text("hi\\nyou"), a.read_text(), a.exists(), a.is_file(), a.is_dir(), d.is_dir())
    print((d / "b.bin").write_bytes(b"\\x00\\x01"), (d / "b.bin").read_bytes(), (d / "b.bin").stat().st_size)
    sub = d / "s" / "t"
    sub.mkdir(parents=True)
    (sub / "c.txt").touch()
    print(sorted(x.name for x in d.iterdir()), [x.name for x in d.glob("*.txt")])
    print(sorted(x.relative_to(d).as_posix() for x in d.rglob("*.txt")), sorted(x.relative_to(d).as_posix() for x in d.glob("**/*")))
    for bad in [lambda: d.mkdir(), lambda: (d / "no" / "x").mkdir(), lambda: (d / "none").read_text(), lambda: (d / "none").unlink()]:
        try:
            bad()
        except OSError as e:
            print(type(e).__name__, isinstance(e, OSError))
    d.mkdir(exist_ok=True)
    (d / "none").unlink(missing_ok=True)
    with a.open("a") as f:
        f.write("!")
    with open(a) as f:
        print(f.read())
    n = a.rename(d / "z.txt")
    print(n.name, a.exists(), n.exists(), n.samefile(d / "z.txt"))
    n.replace(a)
    a.unlink()
    (sub / "c.txt").unlink()
    sub.rmdir()
    print(sorted(x.name for x in d.iterdir()), isinstance(d, PurePath), type(d) is type(Path()), Path().resolve() == Path.cwd().resolve())
    print(Path("x") / "y" == Path("x/y"), Path("a/b.c").suffix, str(Path("a") / "b") == os.path.join("a", "b"), Path("q").is_absolute(), Path("q").absolute().is_absolute())
    print([(os.path.basename(r), sorted(ds), sorted(fs)) for r, ds, fs in d.walk()][0][1:])
    print(os.fspath(Path("w")), Path.home().is_absolute(), Path("~").expanduser() == Path.home(), Path("m").exists())
    return "\\n".join(out)
''',
    "yield_in_expressions": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def drive(g, values):
        r = [next(g)]
        for v in values:
            try:
                r.append(g.send(v))
            except StopIteration as e:
                r.append(("end", e.value))
                break
        return r
    def note(x):
        out.append("note " + str(x))
        return x
    def add():
        total = 10
        total += yield "a"
        total = total * (yield "b") + note(1)
        return total
    print(drive(add(), [1, 2]))
    def order():
        return [note(1), (yield "x"), note(2), (yield "y")]
    print(drive(order(), ["p", "q"]))
    def nested():
        x = yield (yield 1)
        return x
    print(drive(nested(), ["in", "out"]))
    def loops():
        seen = []
        while (yield len(seen)):
            seen.append((yield "item"))
            if len(seen) == 3:
                break
        else:
            seen.append("else")
        return seen
    print(drive(loops(), [True, "a", True, "b", False]))
    print(drive(loops(), [True, "a", True, "b", True, "c"]))
    def tests():
        if (yield "if") and note("rhs") and (yield "and"):
            return "yes"
        elif (yield "elif") or (yield "or"):
            return "other"
        return "no"
    print(drive(tests(), [1, 2]))
    print(drive(tests(), [0, 0, 5]))
    print(drive(tests(), [1, 0, 0, 0]))
    def pick():
        d = {"k": (yield "k"), **(yield "rest")}
        d["n"] = f"{(yield 'fmt')!r:>5}"
        d[(yield "key")] = (yield "value")
        return d, (yield "t") if (yield "c") else (yield "e")
    print(drive(pick(), [1, {"z": 2}, "s", "val", "key", True, "T"]))
    print(drive(pick(), [1, {"z": 2}, "s", "val", "key", False, "E"]))
    def chain():
        return 1 < (yield "a") < (yield "b")
    print(drive(chain(), [2, 3]))
    print(drive(chain(), [0]))
    def each():
        r = []
        for x in (yield "iter"):
            r.append(x * (yield x))
        r.extend([v + 1 for v in (yield "comp")])
        if (n := (yield "walrus")) > 3:
            r.append(n)
        r[0] += yield "aug"
        assert (yield "assert"), "msg"
        r.append(max((yield 1), (yield 2), key=lambda v: -v))
        return r
    print(drive(each(), [[1, 2], 10, 20, [5], 7, 100, True, 3, 4]))
    def fails():
        try:
            raise ValueError((yield "raise"))
        except ValueError as e:
            return e.args
    print(drive(fails(), ["why"]))
    return "\\n".join(out)
''',
    "enum_new_members": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import enum
    class Kind(enum.IntEnum):
        A = "first"
        B = "second"
        def __new__(cls, description):
            value = len(cls.__members__)
            member = int.__new__(cls, value)
            member._value_ = value
            member.description = description
            return member
        def __str__(self):
            return self.name
    print(Kind.A.value, Kind.B.value, Kind.B, repr(Kind.B), Kind.B.description, Kind.B > Kind.A, Kind(1))
    class Planet(enum.Enum):
        X = (1, 2)
        Y = (3, 4)
        def __new__(cls, a, b):
            obj = object.__new__(cls)
            obj._value_ = len(cls.__members__) + a
            return obj
    print([p.value for p in Planet], list(Planet.__members__))
    return "\\n".join(out)
''',
    "string_formatter": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import string
    class F(string.Formatter):
        def get_value(self, key, args, kwargs):
            if isinstance(key, str):
                return kwargs.get(key, "<" + key + ">")
            return super().get_value(key, args, kwargs)
        def convert_field(self, value, conversion):
            if conversion == "u":
                return str(value).upper()
            return super().convert_field(value, conversion)
    f = F()
    print(f.format("{} {} {a} {b!r:>5}|{c!u}", 1, 2.5, b="x", c="low"))
    print(f.format("{0[1]} {0[0]:03d} {{x}} {1:{w}}", [7, "q"], "z", w=4) + "|")
    print(list(string.Formatter().parse("a{{b{x.y[0]!s:>{w}}c}}")))
    for bad in ["{", "}", "{a", "{!", "{a!r", "{a!rx}", "{} {0}", "{0} {}", "{a:{b}", "{!z}"]:
        try:
            print(string.Formatter().format(bad, 1, a=1, b=2))
        except (ValueError, KeyError, IndexError) as e:
            print(type(e).__name__, e)
    print(string.capwords(" aBc  dEf "), string.capwords("a-b", "-"), len(string.printable))
    return "\\n".join(out)
''',
    "pathlib_more": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    from pathlib import Path, PosixPath, WindowsPath
    import tempfile, os
    d = Path(tempfile.mkdtemp())
    for n in ["a/x.py", "a/b/y.py", "a/b/.h", "c/z.txt", "top.py"]:
        p = d / n
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(n)
    rel = lambda it: sorted(x.relative_to(d).as_posix() for x in it)
    for pat in ["*", "*/", "**", "**/", "**/*.py", "a/*", "a/**/*.py", "*/b", "a/x.py", "[ac]/*", "?op.py", "../*/top.py", "**/b/*"]:
        print(pat, rel(d.glob(pat)) if ".." not in pat else len(list(d.glob(pat))) > 0)
    print(rel(d.rglob("y.*")), rel(d.rglob("B", case_sensitive=True)), rel(d.rglob("B", case_sensitive=False)))
    for pat in ["", "/x"]:
        try:
            list(d.glob(pat))
        except (ValueError, NotImplementedError) as e:
            print(type(e).__name__, e)
    c = (d / "a").copy(d / "copy")
    print(c.name, rel(c.rglob("*")), (c / "b" / "y.py").read_text())
    m = (d / "top.py").move_into(d / "c")
    print(rel([m]), m.info.is_file(), m.info.is_dir(), m.info.exists(), (d / "top.py").exists())
    for i in sorted((d / "c").iterdir()):
        print(i.name, i.info.is_file(), i.is_symlink(), i.suffix)
    print(sorted(os.listdir(d)), os.path.join(d, "q") == str(d / "q"), os.path.exists(d / "a"))
    print(Path.from_uri((d / "a b").as_uri()) == d / "a b", d.owner is not None)
    try:
        (WindowsPath if os.name == "posix" else PosixPath)("x")
    except NotImplementedError as e:
        print(type(e).__name__)
    try:
        (d / "a").rmdir()
    except OSError as e:
        print("OSError")
    print(len({Path("a"), Path("a/"), Path("b")}), f"{Path('w')}", "%s" % Path("w"), Path("a") < Path("b"))
    return "\\n".join(out)
''',
    "inspect_more": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import inspect, functools
    class A:
        "doc of A"
        x = 1
        def m(self, a, *, b=2):
            """Method.

                Indented.
            """
        @staticmethod
        def s(q): pass
        @classmethod
        def c(cls, z=None): pass
        @property
        def p(self): return 1
    class B(A):
        def m(self, a, *, b=2): pass
    b = B()
    for n in ["m", "s", "c"]:
        print(n, inspect.signature(getattr(b, n)), inspect.signature(getattr(B, n)))
    print(inspect.getdoc(B.m), inspect.getdoc(B), inspect.getdoc(b.m) == inspect.getdoc(A.m))
    print(inspect.isclass(B), inspect.isclass(b), inspect.ismethod(b.m), inspect.ismethod(B.m), inspect.isfunction(B.m), inspect.isfunction(len), inspect.isbuiltin(len))
    print([n for n, v in inspect.getmembers(b, inspect.ismethod)], [c.__name__ for c in inspect.getmro(B)])
    def base(a, b, c=3, *args, d, e=5, **kw): pass
    part = functools.partial(base, 1, d=4)
    print(inspect.signature(part), part.args, part.keywords, part.func is base)
    @functools.wraps(base)
    def w(*args, **kwargs): return base(*args, **kwargs)
    print(inspect.signature(w), inspect.signature(w, follow_wrapped=False), inspect.unwrap(w) is base)
    sig = inspect.signature(base)
    print(sig.replace(return_annotation=int), sig == inspect.signature(base), list(sig.parameters))
    print(sig.bind_partial(1, 2).arguments, inspect.getcallargs(base, 1, 2, d=9))
    p = sig.parameters["c"].replace(default=10)
    print(p, repr(p), p.name, p.default, p.annotation is inspect.Parameter.empty)
    def gen(): yield 1
    print(inspect.isgeneratorfunction(gen), inspect.isgeneratorfunction(base), inspect.isgenerator(gen()))
    def gf(): return [i for i in range(3)]
    print(gf.__code__.co_flags & inspect.CO_VARARGS, base.__code__.co_flags & inspect.CO_VARKEYWORDS)
    print(inspect.cleandoc("a\\n    b\\n      c\\n"))
    for bad in [3, "x"]:
        try:
            inspect.signature(bad)
        except TypeError as e:
            print(e)
    return "\\n".join(out)
''',
    "class_documentation": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import types
    class A:
        "doc of A"
        def m(self): pass
    class B(A):
        def __eq__(self, other): return True
    class C:
        pass
    a, b = A(), B()
    print(A.__doc__, B.__doc__, C.__doc__, a.__doc__, b.__doc__, C().__doc__)
    a.__doc__ = "own"
    print(a.__doc__, getattr(B, "__doc__", "none"), hasattr(C, "__doc__"))
    B.__doc__ = "set"
    print(B.__doc__, b.__doc__, A.__doc__)
    print(type(a.__eq__).__name__, type(a.__init__).__name__, type(b.__eq__).__name__, type(a.m).__name__)
    print(isinstance(a.__lt__, types.MethodType), isinstance(a.__lt__, types.MethodWrapperType), isinstance(b.__eq__, types.MethodType))
    return "\\n".join(out)
''',
    "class_doc_kinds": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import enum, dataclasses, collections
    class E(enum.Enum):
        """Doc E."""
        A = 1
        B = 2
    @dataclasses.dataclass
    class D:
        """Doc D."""
        x: int = 1
    class N(collections.namedtuple("N", "a b")):
        """Doc N."""
    class P:
        @property
        def p(self):
            """Doc p."""
            return 1
        @staticmethod
        def s():
            """Doc s."""
    class X(Exception):
        """Doc X."""
    print(E.__doc__, list(E), D.__doc__, N.__doc__, N(1, 2), P.p.__doc__, P.s.__doc__, P().s.__doc__, X.__doc__, X("a").__doc__, type(P()).__doc__)
    print([k for k in vars(D) if k == "__doc__"], [f.name for f in dataclasses.fields(D)])
    return "\\n".join(out)
''',
    "error_texts": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import collections
    def two(v):
        a, b = v
    def star(v):
        a, *b, c = v
    def attempt(fn, *args):
        try:
            fn(*args)
        except (ValueError, IndexError) as e:
            print(e)
    for v in [[1, 2, 3], (1, 2, 3), {1: 1, 2: 2, 3: 3}, {1, 2, 3}, "abc", iter([1, 2, 3]), range(3), b"abc", [1], "a", iter([1])]:
        attempt(two, v)
    attempt(star, [1])
    for v in [[1], (1,), range(3), collections.deque([1])]:
        attempt(v.index, 5)
    attempt([1].remove, 5)
    attempt(collections.deque([1]).remove, 5)
    return "\\n".join(out)
''',
    "lru_cache_info": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import functools
    @functools.lru_cache(maxsize=2)
    def f(x):
        return x
    f(1); f(1); f(2); f(3)
    i = f.cache_info()
    print(i, i.hits, i.misses, i.maxsize, i.currsize, i == (1, 3, 2, 2))
    f(3); f(1); f(3); f(2); f(3); f(1)
    print(f.cache_info())
    calls = []
    @functools.lru_cache(maxsize=None, typed=True)
    def g(x, y=0):
        calls.append((x, y))
    g(1); g(1.0); g(1); g(1, y=2); g(1, y=2); g(True)
    @functools.lru_cache(maxsize=0)
    def h(x):
        calls.append(x)
    h(1); h(1)
    print(calls, g.cache_info(), h.cache_info())
    f.cache_clear()
    print(f.cache_info())
    return "\\n".join(out)
''',
    "statistics_functions": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import statistics as st
    from fractions import Fraction as F
    from decimal import Decimal as D
    d = [2.5, 3.25, 5.5, 11.25, 11.5, 4.0]
    print(st.mean(d), st.fmean(d), st.median(d), st.median_low(d), st.median_high(d), st.stdev(d), st.pstdev(d), st.variance(d), st.pvariance(d))
    print(st.mean([1, 2, 3, 4, 4]), st.mean([F(3, 7), F(1, 21), F(5, 3)]), st.mean([D("0.5"), D("0.75"), D("0.625")]), st.mean([1, 2]))
    print(st.mode([1, 1, 2, 3]), st.multimode("aabbc"), st.geometric_mean([54, 24, 36]), st.harmonic_mean([40, 60]), st.harmonic_mean([40, 60], weights=[5, 30]))
    print(st.quantiles([1, 2, 3, 4, 5, 6, 7], n=4), st.quantiles(d, n=5, method="inclusive"), st.median_grouped([1, 3, 3, 5, 7], interval=2))
    x, y = [1, 2, 3, 4, 5, 6, 7, 8, 9], [9, 8, 7, 6, 5, 4, 3, 2, 1.5]
    print(st.covariance(x, y), st.correlation(x, y), st.linear_regression(x, y), st.correlation(x, y, method="ranked"))
    n = st.NormalDist(100, 15)
    print(n, n.cdf(120), n.pdf(100), n.inv_cdf(0.95), n + 5, n * 2, n.zscore(130), round(n.overlap(st.NormalDist(110, 10)), 12), n.quantiles(4))
    print(st.NormalDist.from_samples([1, 2, 3, 4]), st.fmean([1, 2, 3], weights=[3, 1, 1]))
    for bad in [lambda: st.mean([]), lambda: st.stdev([1]), lambda: st.mode([])]:
        try:
            bad()
        except st.StatisticsError as e:
            print(type(e).__name__, isinstance(e, ValueError), e)
    return "\\n".join(out)
''',
    "heapq_layout": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import heapq
    h = []
    for x in [5, 3, 8, 1, 9, 2, 7]:
        heapq.heappush(h, x)
        print(h)
    print(heapq.heappop(h), h, heapq.heappushpop(h, 0), heapq.heapreplace(h, 6), h)
    g = [9, 8, 7, 6, 5, 4]
    heapq.heapify(g)
    print(g, list(heapq.merge([1, 4, 7], [2, 5], [3])), list(heapq.merge(["b", "ccc"], ["aa"], key=len)), list(heapq.merge([3, 1], [2], reverse=True)))
    print(heapq.nlargest(3, [4, 1, 7, 3]), heapq.nsmallest(2, ["bb", "a", "ccc"], key=len), heapq.nlargest(1, [2, 5]))
    m = [1, 5, 3]
    heapq.heapify_max(m)
    heapq.heappush_max(m, 9)
    print(m, heapq.heappop_max(m))
    try:
        heapq.heappop([])
    except IndexError as e:
        print(e)
    return "\\n".join(out)
''',
    "json_classes": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import json, datetime, io
    class E(json.JSONEncoder):
        def default(self, o):
            if isinstance(o, datetime.date):
                return o.isoformat()
            if isinstance(o, set):
                return sorted(o)
            return super().default(o)
    print(json.dumps({"d": datetime.date(2024, 1, 2), "s": {3, 1}, "f": 1e100, "u": "\\u00e9\\n", 1: True, "n": None}, cls=E, indent=2))
    print(E(sort_keys=True).encode({"b": [], "a": {}, "c": (1, 2.5)}), "".join(json.JSONEncoder(separators=(",", ":")).iterencode([1, {"a": "x"}])))
    b = io.StringIO()
    json.dump({"s": {2}}, b, cls=E)
    print(b.getvalue())
    try:
        json.dumps({"x": object}, cls=E)
    except TypeError as e:
        print(e)
    class D(json.JSONDecoder):
        def __init__(self, **kw):
            super().__init__(object_hook=self.hook, **kw)
        def hook(self, d):
            return {k.upper(): v for k, v in d.items()}
    print(json.loads('{"a": [1, 2.50, true], "b": {"c": null, "d": "\\\\u00e9x"}}', cls=D))
    print(json.JSONDecoder().raw_decode('[1, 2] tail'), json.JSONDecoder().decode(' {"a": -1e3} '))
    try:
        json.JSONDecoder().decode("[1,")
    except json.JSONDecodeError as e:
        print(e, e.pos)
    return "\\n".join(out)
''',
    "counter_set_operators": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    from collections import Counter
    a, b = Counter("abracadabra"), Counter(a=1, z=3, b=5)
    print(a & b, a | b, b | a)
    a &= b
    print(a)
    a |= Counter(q=2)
    print(a, Counter(a=1) <= Counter(a=2), Counter(a=1, b=0) == Counter(a=1), Counter(a=3) >= Counter(a=4))
    return "\\n".join(out)
''',
    "redirect_streams": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import builtins, io, sys
    from contextlib import redirect_stdout, redirect_stderr, ContextDecorator
    s, e = io.StringIO(), io.StringIO()
    with redirect_stdout(s) as t:
        builtins.print("hi", end="!")
        with redirect_stdout(e):
            builtins.print("inner")
        sys.stdout.write("w")
    with redirect_stderr(e):
        builtins.print("err", file=sys.stderr)
    print(repr(s.getvalue()), repr(e.getvalue()), t is s)
    old = sys.stdout
    sys.stdout = io.StringIO()
    builtins.print("kept")
    kept, sys.stdout = sys.stdout, old
    print(repr(kept.getvalue()))
    class track(ContextDecorator):
        def __enter__(self):
            print("enter")
            return self
        def __exit__(self, *exc):
            print("exit")
            return False
    @track()
    def work(x):
        print("work", x)
    work(1)
    work(2)
    return "\\n".join(out)
''',
    "math_more": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import math
    print(math.dist([0, 0], [3, 4]), math.dist((1.5, 2, 3), (4, 0.25, 9)), round(math.cbrt(27), 12), math.cbrt(-8.0), math.exp2(10), math.exp2(0.5))
    print(math.frexp(8.5), math.frexp(-0.1), math.frexp(0.0), math.frexp(5e-324), math.ldexp(0.75, 4), math.ldexp(1.0, -1074), math.modf(-3.25), math.modf(4), math.modf(float("inf")))
    print(math.gamma(5), math.gamma(0.5), math.lgamma(10), math.lgamma(-0.5), math.pow(2, 10), math.pow(2, 0.5), math.pow(-8, 3), math.remainder(7, 2), math.remainder(5, 2), math.remainder(-7.5, 2))
    print(math.ulp(1.0), math.ulp(0.0), math.ulp(1e300), math.nextafter(1.0, 2), math.nextafter(1.0, 0), math.nextafter(0.0, -1), math.nextafter(1.0, 2, steps=3), math.fma(0.1, 10, -1))
    for bad in [lambda: math.pow(-8, 1/3), lambda: math.gamma(0), lambda: math.gamma(-1), lambda: math.dist([1], [1, 2]), lambda: math.pow(0, -1), lambda: math.ldexp(1.0, 5000), lambda: math.gamma(200)]:
        try:
            print(bad())
        except (ValueError, OverflowError) as e:
            print(type(e).__name__, e)
    return "\\n".join(out)
''',
    "random_distributions": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import random
    r = random.Random(7)
    print(r.gammavariate(2.0, 3.0), r.gammavariate(1.0, 2.0), r.gammavariate(0.4, 1.0), r.betavariate(2, 3))
    print(r.paretovariate(3), r.weibullvariate(1, 1.5), r.vonmisesvariate(0, 4), r.vonmisesvariate(1, 1e-9))
    print(r.binomialvariate(10, 0.3), r.binomialvariate(100, 0.4), r.binomialvariate(5, 1.0), r.randbytes(5))
    random.seed(3)
    print(random.betavariate(1, 2), random.gammavariate(3, 1), random.randbytes(3))
    return "\\n".join(out)
''',
    "dict_changed_in_loop": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    def attempt(d, change, view=lambda d: d):
        seen = []
        try:
            for k in view(d):
                seen.append(k)
                change(d, k)
        except RuntimeError as e:
            print(seen, e)
        else:
            print(seen, "ok")
    attempt({"a": 1, "b": 2}, lambda d, k: d.update({k + "x": 1}))
    attempt({"a": 1, "b": 2}, lambda d, k: d.pop(k))
    attempt({"a": 1, "b": 2}, lambda d, k: d.update({k: 5}))
    attempt({"a": 1, "b": 2}, lambda d, k: d.pop(k[0]), lambda d: d.items())
    attempt({"a": 1, "b": 2}, lambda d, k: d.update({k: 5, 9: 9}), lambda d: d.values())
    attempt({1, 2}, lambda s, k: s.add(k + 10))
    attempt({1}, lambda s, k: s.discard(k))
    attempt({"a": 1, "b": 2}, lambda d, k: d.pop(k), lambda d: list(d))
    d = {"a": 1, "b": 2}
    try:
        print({k: d.pop(k) for k in d})
    except RuntimeError as e:
        print(e)
    return "\\n".join(out)
''',
    "complex_format": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    z = 2 + 3.14159j
    print(f"{z:.1f}", f"{z:.3e}", f"{z:g}", f"{z:>20.2f}|", f"{z:<+20.2f}|", f"{z}", f"{z:.3}", f"{1e6+2j:,.0f}", f"{-z:.2f}", format(z, ""), f"{complex('nan'):.1f}", f"{1-0j:.1f}")
    for spec in ["=10", "05", "d"]:
        try:
            print(format(z, spec))
        except ValueError as e:
            print(e)
    return "\\n".join(out)
''',
    "literal_repr": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    from typing import Literal, Optional, get_args
    print(Literal["a", 1], Literal[None, True], Optional[Literal["x"]], get_args(Literal["a", 1]), Literal["a"] == Literal["a"], Literal[1, 2] == Literal[2, 1])
    return "\\n".join(out)
''',
    "unhashable_messages": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    for fn in [lambda: {}[[]], lambda: {[]: 1}, lambda: {[1]}, lambda: hash([]), lambda: [] in {}, lambda: {} in {1}, lambda: {}.get([]), lambda: {1}.add({}), lambda: dict([([], 1)]), lambda: {(1, []): 2}, lambda: {}.pop([]), lambda: set([[]]), lambda: {}.setdefault({}, 1), lambda: {}.__setitem__([], 1), lambda: {1}.discard([])]:
        try:
            fn()
        except TypeError as e:
            print(e)
        except KeyError as e:
            print("KeyError", e)
    return "\\n".join(out)
''',
    "converted_modules_small": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import colorsys, graphlib, pprint, secrets, tomllib
    print(colorsys.rgb_to_hsv(.2, .4, .6), colorsys.hsv_to_rgb(.5, .5, .5), colorsys.rgb_to_hls(.1, .2, .3), colorsys.hls_to_rgb(.1, .2, .3), colorsys.rgb_to_yiq(.1, .2, .3))
    print(list(graphlib.TopologicalSorter({"d": {"b", "c"}, "b": {"a"}, "c": {"b"}}).static_order()))
    try:
        graphlib.TopologicalSorter({1: [2], 2: [1]}).prepare()
    except graphlib.CycleError as e:
        print(e)
    print(pprint.pformat({"b": list(range(30)), "a": "x" * 30, "c": {"k" * 20: ["v" * 20] * 3}}, width=60))
    print(pprint.pformat([[1, 2], (3,), {"z": 1, "a": {1, 2}}]), pprint.pformat({"b": 1, "a": 2}, sort_dicts=False), pprint.pformat([1, [2, [3]]], depth=2), pprint.saferepr({"b": 1, "a": 2}))
    print(len(secrets.token_hex(4)), len(secrets.token_bytes(5)), secrets.choice([3]), secrets.randbelow(1), secrets.compare_digest("a", "a"), type(secrets.token_urlsafe(8)).__name__)
    doc = """
    title = "T"
    n = 1_000
    f = 1.5e3
    on = true
    when = 2024-01-02T03:04:05Z
    arr = [1, 2,
      3]
    [a.b]
    c = 'raw\\\\x'
    [[p]]
    x = {y = 1, "z w" = "\\\\u00e9"}
    [[p]]
    x = 0xff
    """
    print(tomllib.loads(doc))
    try:
        tomllib.loads("a = ")
    except tomllib.TOMLDecodeError as e:
        print(e)
    return "\\n".join(out)
''',
    "operator_more": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import operator as op
    a = [1]
    print(op.iadd(a, [2]), a, op.concat([1], [2]), op.countOf([1, 2, 1], 1), op.indexOf([4, 5], 5), op.length_hint([1, 2]), op.is_none(None), op.is_not_none(1), op.call(max, 1, 5), op.imul(3, 4), op.isub(3, 4), op.ior({1}, {2}), op.ipow(2, 3), op.itruediv(1, 2), op.ifloordiv(7, 2), op.imod(7, 4), op.iand(6, 3), op.ixor(6, 3), op.ilshift(1, 3), op.irshift(8, 1), op.iconcat([1], [3]))
    try:
        op.indexOf([1], 9)
    except ValueError as e:
        print(e)
    return "\\n".join(out)
''',
    "number_format": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    for v, specs in [(1234567.891, [",", "_", ",.2f", "015,.1f", "+.3e", "F", "%", ".0%", "#.3g", "n", "*^20,.1f", ".3"]),
                     (1234567, [",", "_", "x", "#X", "_b", "#_x", "012,", "+d", "=+12", "e", ".2f", "c" if False else "o"]),
                     (float("inf"), ["F", "010", ",", "+f"]), (float("nan"), ["F", "e", "5"]), (-0.0, ["", ".1f", "z.1f", "g"]),
                     (1000.0, ["#.3g", "#.4g", "#.5G", "g", ".2g"]), (True, ["d", "", "5", ","])]:
        print(*[format(v, s) for s in specs], sep="") if False else print("|".join(format(v, s) for s in specs))
    for v, s in [(5, ".2d"), (5, ",_"), (5, "s"), (1.5, "d"), ("a", "d"), ("a", "=5"), ("a", ","), (10**20, "c"), (-1, "c"), (5, ",x"), (1.5, "_n")]:
        try:
            print(format(v, s))
        except (ValueError, OverflowError) as e:
            print(type(e).__name__, e)
    return "\\n".join(out)
''',
    "complex_arithmetic": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    inf = float("inf")
    values = [2+3j, -1.5-0.5j, 1e200+1e200j, complex(0, -0.0), 3, -2.5, True, inf, 10**20]
    for a in values:
        for b in values:
            if isinstance(a, complex) or isinstance(b, complex):
                row = [a + b, a - b, a * b]
                try:
                    row.append(a / b)
                except ZeroDivisionError as e:
                    row.append(str(e))
                print(*row)
    return "\\n".join(out)
''',
    "heapq_max": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import heapq
    h = [5, 1, 8, 3, 9, 2]
    heapq.heapify_max(h)
    print(h)
    heapq.heappush_max(h, 7)
    print(h, heapq.heappop_max(h), h)
    print(heapq.heapreplace_max(h, 0), h, heapq.heappushpop_max(h, 10), heapq.heappushpop_max(h, 4), h)
    print(list(heapq.merge([1, 4], [2, 3], key=lambda v: v)), list(heapq.merge([4, 1], [3, 2], reverse=True)))
    print(heapq.nlargest(2, ["aa", "b", "cccc"], key=len), heapq.nsmallest(0, [1]))
    class Task:
        def __init__(self, n): self.n = n
        def __lt__(self, other): return self.n < other.n
        def __repr__(self): return f"T{self.n}"
    q = []
    for n in [3, 1, 2]:
        heapq.heappush(q, Task(n))
    print(q, heapq.heappushpop(q, Task(0)), heapq.heapreplace(q, Task(9)), q)
    q = [None]
    print(heapq.heappop(q), q)
    for call in (lambda: heapq.heappop([]), lambda: heapq.heapreplace([], 1), lambda: heapq.heappush((), 1), lambda: heapq.heapify([1, "a"])):
        try:
            call()
        except (IndexError, TypeError) as e:
            print(type(e).__name__, e)
    return "\\n".join(out)
''',
    "json_subclasses": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import io, json
    class Chunks(json.JSONEncoder):
        def iterencode(self, o, _one_shot=False):
            for part in super().iterencode(o, _one_shot):
                yield part.upper()
    print(json.dumps({"a": [1, "b", None]}, cls=Chunks))
    class Sets(json.JSONEncoder):
        def __init__(self, *, tag="set", **kw):
            super().__init__(**kw)
            self.tag = tag
        def default(self, o):
            if isinstance(o, set):
                return {self.tag: sorted(o)}
            return super().default(o)
    print(json.dumps({"s": {3, 1}}, cls=Sets, tag="S", indent=1, sort_keys=True))
    f = io.StringIO()
    json.dump([{2}, 1.5], f, cls=Sets)
    print(f.getvalue())
    class Dec(json.JSONDecoder):
        def decode(self, s):
            return ("decoded", super().decode(s))
    print(json.loads(' {"a": 1} ', cls=Dec), json.load(io.StringIO("[1]"), cls=Dec))
    print(json.JSONDecoder().raw_decode('{"a": 1.5} tail'), json.JSONDecoder().raw_decode("xx 12", 3))
    print(json.JSONDecoder(parse_float=str, parse_int=lambda s: s + "!").decode("[1, 2.5]"))
    print(json.JSONDecoder(object_pairs_hook=list).decode('{"a": 1, "a": 2}'))
    print(json.dumps({(1, 2): 1, "b": 2}, skipkeys=True), json.dumps({(1, 2): 1}, skipkeys=True))
    for call in (lambda: json.dumps(float("nan"), allow_nan=False), lambda: json.dumps([{1}], cls=Sets, nope=1), lambda: json.loads("1", nope=1),
                 lambda: json.JSONDecoder().raw_decode(" 1"), lambda: json.dumps(object, cls=Sets), lambda: json.dumps({(1,): 1})):
        try:
            print(call())
        except (ValueError, TypeError) as e:
            print(type(e).__name__, e)
    return "\\n".join(out)
''',
    "contextlib_more": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import contextlib, io, sys, os, tempfile
    class Track(contextlib.ContextDecorator):
        def __enter__(self): print("in"); return self
        def __exit__(self, *exc): print("out", exc[0] is None); return False
    @Track()
    def work(x):
        "doc"
        print("work", x)
        return x * 2
    print(work(4), work.__name__, work.__doc__)
    @contextlib.contextmanager
    def tag(name):
        print("<" + name + ">")
        try:
            yield
        finally:
            print("</" + name + ">")
    @tag("b")
    def bold(): print("text"); return 1
    print(bold(), bold())
    here = os.getcwd()
    with tempfile.TemporaryDirectory() as d:
        with contextlib.chdir(d):
            print(os.getcwd() == here)
        print(os.getcwd() == here)
    import builtins
    buf = io.StringIO()
    with contextlib.redirect_stdout(buf) as target:
        builtins.print("hidden")
        with contextlib.redirect_stdout(io.StringIO()):
            builtins.print("deeper")
        builtins.print("again")
    print(repr(buf.getvalue()), target is buf)
    return "\\n".join(out)
''',
    "random_more": '''
def f():
    out = []
    def print(*args):
        out.append(" ".join(str(a) for a in args))
    import random
    r = random.Random(3)
    print(r.sample(["red", "blue"], counts=[4, 2], k=5), r.randbytes(5), r.random())
    for call in (lambda: r.sample([1, 2], counts=[1], k=1), lambda: r.sample([1, 2], counts=[1, 1], k=3), lambda: r.binomialvariate(-1)):
        try:
            print(call())
        except ValueError as e:
            print(e)
    s = random.SystemRandom()
    values = [s.random() for _ in range(50)]
    print(all(0 <= v < 1 for v in values), len(set(values)) == 50, all(1 <= s.randint(1, 6) <= 6 for _ in range(50)))
    x = list(range(20))
    s.shuffle(x)
    print(sorted(x) == list(range(20)), len(s.sample(range(100), 5)), s.choice("a"), s.getrandbits(100) < 2**100, s.getrandbits(0))
    try:
        s.getstate()
    except NotImplementedError as e:
        print(e)
    import secrets
    print(len(secrets.token_hex(8)), len(secrets.token_bytes(4)), secrets.randbelow(1), secrets.compare_digest("a", "a"))
    return "\\n".join(out)
''',
    'set_order_numbers': '''\
def f():
    out = []
    state = 7
    def rnd(n):
        nonlocal state
        state = (state * 1103515245 + 12345) % 2147483648
        return state // 65536 % n
    pool = [lambda: rnd(12), lambda: rnd(300) - 150, lambda: rnd(30000) * 7919, lambda: rnd(50) / 4, lambda: (rnd(5), rnd(5)),
            lambda: 2 ** (30 + rnd(60)) + rnd(9), lambda: None, lambda: rnd(2) == 1, lambda: frozenset([rnd(9), rnd(9)]), lambda: -rnd(5) * 1.0]
    for trial in range(60):
        kinds = pool[:3] if trial % 2 else pool
        a = {kinds[rnd(len(kinds))]() for _ in range(rnd(40))}
        b = set([kinds[rnd(len(kinds))]() for _ in range(rnd(25))])
        out.append([list(a), list(b)])
        for step in range(4):
            k = rnd(14)
            if k == 0: a |= b
            elif k == 1: a &= b
            elif k == 2: a -= b
            elif k == 3: a ^= b
            elif k == 4: a = a | b
            elif k == 5: a = b & a
            elif k == 6: a = a - b
            elif k == 7: a = b ^ a
            elif k == 8 and a: out.append(a.pop()); a.add(rnd(100))
            elif k == 9: a.discard(rnd(12)); a.update([rnd(60), rnd(60)], {rnd(9): 1})
            elif k == 10: a = set(a)
            elif k == 11: a = a.copy(); a.add(3)
            elif k == 12: a = a.union(b, [1, 2]); a = a.difference([5], b)
            else: a = set(frozenset(a) | b); a = a.intersection(list(b) + [1, 2, 3, 4])
            out.append(list(a))
    return repr(out)
''',
    'set_order_literals': '''\
def f():
    x = 9
    s = {3, 1, 2}
    t = {33, 1, 65, 8, 97, 129, 40}
    r = [list(t), list({x, 17, 25, 33}), {100, 50, 25, 12, 6, 3, 1}, frozenset([100, 50, 25]), {True, 2, 0}, {-1, -2, 0}, {1.5, 2.0, 0.25}]
    r.append([y for y in {40, 8, 16, 24, 0, 48}])
    for y in {64, 32, 0, 5, 96, 128}:
        r.append(y)
    r.append([list({32, 0}), list({8, 0, 16}), [z for z in {8, 0}], sorted({3, 1, 2}), max({3, 1, 2}), *{16, 8, 24}])
    s.clear()
    s.add(8), s.add(0), s.add(16)
    a, b, c = s
    s.remove(8)
    r += [a, b, c, s, s.pop(), s, tuple({9, 1, 17}), {(1, 2), (0, 1), (5,), ()}, {None, 1, 2}]
    r.append({1: s, 2: {9, 17, 25, 1}})
    return repr(r)
''',
    'hash_values': '''\
def f():
    values = [0, 1, -1, 2**61 - 1, 2**61, -2**70, 1.5, -0.25, 1e300, float("inf"), True, None, (), (1, 2), (1, (2.5, None)), frozenset(), frozenset([1, 2, 3]), 1 + 2j, (-1,), range(3).stop]
    return repr([hash(v) for v in values]) + repr(hash((1, "a")) == hash((1, "a"))) + repr(hash("a") == hash("b"))
''',
    'star_calls': '''\
class A:
    def b(self, n): self.c = list(range(n)); return self
def f():
    m = lambda n: list(range(n))
    a = A(); k = [m, [1, 2]]
    r = [[*m(2)], [*a.b(3).c, 9], {*m(2)}, [*k[1]], [*k[0](2)], [*a.c], [*m(2) + [7]], [*map(lambda x, y: x + y, [1, 2], [3, 4])]]
    x = *m(2), 5
    y, *z = *m(3), 6
    for i in *m(2), 8: r.append(i)
    r.append(max(*m(4), *a.c))
    return repr((r, x, y, z))
''',
    'attribute_builtins': '''\
class C: pass
def f():
    c = C()
    r = [setattr(c, "x", 1), delattr(c, "x"), hasattr(c, "x")]
    for g in (lambda: delattr(c, "x"), lambda: delattr(C, "nope")):
        try: r.append(g())
        except AttributeError as e: r.append(type(e).__name__)
    return repr(r)
''',
    'match_repr': '''\
import re
def f():
    m = re.search(r"l+", "hello")
    return repr([m, re.match("a*", "b"), re.search(b"b", b"abc"), re.compile("a"), re.compile("a", re.I), re.compile("a'", re.I | re.M), re.compile(b"x")]) + str(m) + f"{m}" + repr(re.search(".*", "x" * 80))
''',
    'lambda_arity': '''\
def f():
    r = []
    g = lambda x: x
    h = lambda a, b=1, *, c: a
    for c in (lambda: g(), lambda: g(1, 2), lambda: g(y=1), lambda: g(1, x=2), lambda: h(1), lambda: h(1, 2, 3, c=1), lambda: (lambda x: x)(1, 2), lambda: (lambda x: x)(y=1), lambda: (lambda: 1)(2), lambda: (lambda p, q: p)()):
        try: r.append(c())
        except TypeError as e: r.append(str(e))
    return "\\n".join(map(str, r))
''',
    'type_parameters': '''\
from typing import Any, Callable, ClassVar, Dict, Generic, List, Literal, Optional, Tuple, Type, TypeVar, Union, get_args, get_origin
import collections, types
T = TypeVar("T")
class Box(Generic[T]):
    k = 1
    def __init__(self, v): self.v = v
class D(Dict[str, int]): pass
class E(list[int]):
    def total(self): return sum(self)
class F(List): pass
class G(Box[int]): pass
IntList = list[int]
def f():
    out = [repr(x) for x in (
        List[int], Dict[str, int], list[int], Box[int].k, get_origin(Box[int]) is Box, get_args(Box[int]), get_origin(List[int]),
        get_args(Callable[[int], str]), Callable[[int], str], Tuple[int, ...], collections.abc.Iterable[int], IntList([1]), D(a=1),
        E([1, 2]).total(), F([3]), G(4).v, D.__bases__[0], isinstance({}, Dict), isinstance([], List), types.GenericAlias(list, (int,)),
        Type[int], Optional[List[int]], list[int] == list[int], hash(list[int]) == hash(list[int]), ClassVar[int], Any, tuple[()],
        type(Box[int](1)) is Box, {list[int]: 1}, List, Dict, dict[str, list[int]], list[int] | None, type[int], List[int] == List[int],
        List[int] == list[int], get_origin(int), get_args(int), get_origin(Union[int, str]), get_origin(Literal["a"]), get_args(Literal["a", 1]),
        dict[str, int](a=1), isinstance(D(), dict), list[T], T, collections.deque[int], IntList.__origin__, IntList.__args__)]
    return "\\n".join(out)
''',
    'dict_view_sets': '''\
def f():
    d = {k: 1 for k in (33, 1, 65, 8, 97, 129, 40)}
    e = {k: k for k in (8, 40, 0, 1, 200, 72)}
    a, b = d.keys(), e.keys()
    r = [a & b, b & a, a | b, a - b, b - a, a ^ b, a & [40, 8, 1], [40, 8, 1, 9] & a, a - [1], a | [16, 0], {8, 40, 1} & a, a & {8, 40, 1}, {8, 40, 1, 2} - a, d.items() & {(1, 1), (8, 1), (33, 1)}, d.items() - e.items(), e.items() | d.items()]
    r += [a.isdisjoint(b), a >= {1, 8}, a == set(d), a < b]
    return repr([sorted(x) if isinstance(x, set) and any(isinstance(y, str) for y in x) else x for x in r])
''',
    'lazy_range': '''\
def f():
    r = range(10**9)
    out = [len(r), r[5], r[-1], 10**8 in r, 10**9 in r, -1 in r, r[10:20:3], r[::-1], r[5:][:3], r.index(77), r.step, r.count(4), range(9).count(2.0), range(3).count("a")]
    out += [range(0, 10, 3) == range(0, 12, 3), range(0) == range(5, 2), range(3) == range(4), range(3) != [0, 1, 2], range(1, 2) == range(1, 9, 8)]
    out += [hash(range(3)) == hash(range(0, 3)), len({range(3), range(0, 3), range(4)}), {range(2): "a"}[range(0, 2, 1)]]
    out += [sum(range(1001)), list(range(5, 0, -2)), 3 in range(5, 0, -2), 2 in range(5, 0, -2), 3.0 in range(5), "x" in range(5), True in range(2)]
    out += [list(reversed(range(1, 8, 3))), next(reversed(r)), min(range(3, 9)), max(range(3, 9)), bool(range(0)), tuple(range(2)), [*range(3)], set(range(3))]
    for i in r:
        if i == 3: break
    out.append(i)
    for i in range(0, 10**9, 7):
        if i > 20: break
    it = iter(r); next(it); out += [i, next(it), next(zip(r, r)), next(x * 2 for x in r if x > 4), any(x > 5 for x in r)]
    for i, j in enumerate(r):
        if i == 2: break
    a, *b = range(4)
    out += [i, j, b, range(5)[1:4], range(1, 10, 2)[::2], range(10)[-3:], range(5)[4:1], range(0, 5, 2).stop]
    for bad in (lambda: r[10**9], lambda: range(3).index(7), lambda: range(1, 2, 0), lambda: range(1.5), lambda: range("a"), lambda: range(3).index("a")):
        try: bad()
        except Exception as e: out.append(f"{type(e).__name__}: {e}")
    return "\\n".join(map(repr, out))
''',
    'parameterised_isinstance': '''\
from typing import Dict, List, Type, Iterable
class A: pass
class B(A): pass
def f():
    out = [isinstance({}, Dict), isinstance([], Dict), isinstance([1], (Dict, List)), issubclass(dict, Dict), issubclass(B, List), isinstance(B, Type), isinstance([], Iterable), tuple[()]]
    for bad in (lambda: isinstance([], list[int]), lambda: isinstance([], List[int]), lambda: issubclass(list, list[int])):
        try: bad()
        except TypeError as e: out.append(str(e))
    return repr(out)
''',
    'coroutine_objects': '''\
import inspect, types, collections.abc
class Wait:
    def __init__(self, v): self.v = v
    def __await__(self):
        got = yield self.v
        return (self.v, got)
async def add(a, b):
    "Adds."
    x = await Wait(a)
    return x, b
async def outer():
    r = [await add(1, 2), "z"]
    r.append((await Wait(5))[1] or (await Wait(6)))
    return r
async def fails():
    try:
        await Wait(1)
    except ValueError as e:
        return "caught " + str(e)
    finally:
        await Wait("cleanup")
async def plain(): return 7
def drive(c, *sent):
    out = []; v = None; sent = list(sent)
    try:
        while True:
            out.append(c.send(v)); v = sent.pop(0) if sent else None
    except StopIteration as e:
        out.append(("done", e.value))
    return out
def attempt(f):
    try: return f()
    except BaseException as e: return f"{type(e).__name__}: {e}"
def f():
    out = [drive(outer(), "a", None, "c"), drive(plain())]
    c = fails(); c.send(None)
    out.append(c.throw(ValueError("bad"))); out.append(attempt(lambda: c.send(None)))
    c = plain(); drive(c); out.append(attempt(lambda: c.send(None)))
    c = plain(); n = type(c).__name__, c.__name__, c.__qualname__, inspect.iscoroutine(c), inspect.isawaitable(c), isinstance(c, collections.abc.Coroutine), isinstance(c, collections.abc.Awaitable), isinstance(c, types.CoroutineType), isinstance(c, collections.abc.Iterator)
    out += [n, attempt(lambda: iter(c)), attempt(lambda: next(c)), attempt(lambda: list(c)), inspect.getcoroutinestate(c)]
    c.close(); out.append(inspect.getcoroutinestate(c))
    async def bad(): await 5
    async def stops(): raise StopIteration(3)
    async def none(): pass
    out += [attempt(lambda: drive(bad())), attempt(lambda: drive(stops())), drive(none()), add.__doc__, add.__name__]
    out += [inspect.iscoroutinefunction(x) for x in (add, plain, f, drive, outer)] + [inspect.isgeneratorfunction(add), repr(plain).split(" at ")[0]]
    return "\\n".join(map(repr, out))
''',
    'async_blocks': '''\
import inspect
class Wait:
    def __init__(self, v): self.v = v
    def __await__(self): return (yield self.v)
class CM:
    def __init__(self, log, name, hide=False): self.log, self.name, self.hide = log, name, hide
    async def __aenter__(self):
        await Wait("enter " + self.name); self.log.append("in " + self.name); return self.name
    async def __aexit__(self, t, v, tb):
        await Wait("exit " + self.name); self.log.append(("out " + self.name, t and t.__name__, str(v))); return self.hide
class Count:
    def __init__(self, n): self.i, self.n = 0, n
    def __aiter__(self): return self
    async def __anext__(self):
        if self.i >= self.n: raise StopAsyncIteration
        self.i += 1; await Wait("tick"); return self.i
async def gen(n, log):
    try:
        for i in range(n):
            await Wait(("w", i))
            got = yield i * 10
            if got: log.append(got)
    finally:
        log.append("gen closed")
def drive(c):
    out = []
    try:
        while True: out.append(c.send(None))
    except StopIteration as e: return out, e.value
async def withs(log):
    async with CM(log, "a") as a, CM(log, "b"):
        log.append(a)
    async with CM(log, "hide", True):
        raise KeyError("k")
    for i in range(3):
        async with CM(log, "loop"):
            if i == 0: continue
            if i == 1: break
    try:
        async with CM(log, "x") as (p, *q): raise ValueError("v")
    except ValueError as e: log.append("got " + str(e))
    async with CM(log, "ret"): return "returned"
async def loops(log):
    out = []
    async for i in Count(5):
        if i == 2: continue
        if i == 4: break
        out.append(i)
    else: out.append("no")
    async for a in gen(2, log): out.append(a)
    else: out.append("else")
    out.append([x async for x in gen(3, log)]); out.append({x: y async for x in Count(2) for y in "ab" if x})
    out.append([await Wait2(x) for x in (1, 2)]); out.append({x async for x in Count(3) if x != 2})
    g = (x * 2 async for x in Count(3)); out.append([y async for y in g])
    out.append([[a, b] for a in [1, 2] for b in [z async for z in Count(a)]])
    out.append(sum([x async for x in Count(4)]) if [x async for x in Count(1)] else 0)
    return out
class Wait2:
    def __init__(self, v): self.v = v
    def __await__(self): yield; return self.v + 1
async def manual(log):
    g = gen(3, log); r = [await g.__anext__(), await g.asend("sent"), await anext(g), await anext(g, "end")]
    try: await g.__anext__()
    except StopAsyncIteration as e: r.append("stop")
    g = gen(3, log); await anext(g); await g.aclose()
    g = gen(3, log); await anext(g)
    try: await g.athrow(KeyError("t"))
    except KeyError as e: r.append(repr(e))
    r += [type(g).__name__, inspect.isasyncgen(g), inspect.isasyncgenfunction(gen), inspect.iscoroutinefunction(gen), hasattr(g, "__aiter__"), aiter(g) is g, hasattr(g, "__iter__")]
    return r
async def wrong():
    out = []
    for body in (w1, w2, w3):
        try: await body()
        except Exception as e: out.append(f"{type(e).__name__}: {e}")
    return out
async def w1():
    async with 5: pass
async def w2():
    async for i in [1]: pass
async def w3():
    async for i in bad(): pass
async def bad():
    yield 1
    raise StopAsyncIteration
def f():
    out = []
    for c in (withs, loops, manual):
        log = []; out.append(drive(c(log))); out.append(log)
    out.append(drive(wrong()))
    return "\\n".join(map(repr, out))
''',
    'async_methods': '''\
import functools, types, contextlib
class Base:
    def __init__(self): self.log = []
    async def run(self, *a, k=1, **kw):
        self.log.append((a, k, kw)); return self
    @property
    async def prop(self): return "p"
    @staticmethod
    async def st(x): return x
    @classmethod
    async def cl(cls, x): return cls.__name__, x
class Child(Base):
    async def run(self, *a, **kw):
        r = await super().run(*a, **kw); return r.log
    async def __call__(self, x): return await self.run(x)
def deco(fn):
    @functools.wraps(fn)
    async def inner(*a): return ["deco", await fn(*a)]
    return inner
@deco
async def decorated(x):
    global seen; seen = x
    n = 0
    async def bump():
        nonlocal n; n += 1; return n
    await bump(); m = [await bump() for _ in range(2)]
    return n, m, (y := await bump()), y
@types.coroutine
def old(n):
    got = yield n
    return n + 1
@contextlib.asynccontextmanager
async def ctx(log):
    log.append("start")
    try: yield "value"
    except KeyError: log.append("key")
    finally: log.append("end")
async def main():
    c = Child(); log = []
    out = [await c.run(1, k=2, z=3), await c(4), await Base().prop, await Base.st(1), await Child.cl(2), await decorated(9), decorated.__name__, await old(3)]
    async with ctx(log) as v: log.append(v)
    async with ctx(log): raise KeyError
    f = lambda: c.run(0); out.append(await f())
    x = {"a": await old(1), **{"b": await old(2)}}; out += [x, log, f"{await old(5)}", await old(1) < await old(2) < await old(0)]
    match await old(8):
        case 9: out.append("nine")
    while await old(len(out)) < 15: out.append(0)
    assert await old(1), "m"
    return out
def f():
    c = main(); out = []
    try:
        while True: out.append(c.send(None))
    except StopIteration as e: return repr((out, e.value, seen))
''',
    'object_text': '''\
import re, contextlib, collections, datetime
async def plain(): return 7
class C:
    class D(Exception):
        class E: pass
    def g(self): pass
class Named:
    __qualname__ = "Other"
def gen(): yield
def f():
    def inner(): pass
    class Local(C): pass
    c = plain(); g = gen()
    out = [plain, inner, C, C.D, C.D.E, C(), C().g, C.g, Local, Local(), Named, c, C.D.__qualname__, C.D.__name__, Local.__qualname__, C.__module__, type(C()), type(C.D("x")), (lambda: 1), C.D("x"), len, int, ValueError, contextlib.suppress, collections.OrderedDict, datetime.date, [C], {"k": C.D}, f"{C}", "%s" % (C.D,)]
    c.close()
    out.append("__qualname__" in C.D.__dict__)
    return re.sub("0x[0-9A-Fa-f]{16}", "0x", "\\n".join(x if isinstance(x, str) else repr(x) for x in out))
''',
    'contextvars_module': '''\
import contextvars
v = contextvars.ContextVar("v", default=1)
w = contextvars.ContextVar("w")
def g():
    v.set(9)
    return v.get()
def result():
    out = []
    t = v.set(5)
    out.append((v.get(), t.old_value is contextvars.Token.MISSING, t.var is v, v.name))
    t2 = v.set(6)
    out.append(t2.old_value)
    v.reset(t2)
    out.append(v.get())
    v.reset(t)
    out.append(v.get())
    try:
        v.reset(t)
    except RuntimeError as e:
        out.append(type(e).__name__)
    try:
        w.get()
    except LookupError as e:
        out.append(type(e).__name__)
    out.append(w.get("fallback"))
    c = contextvars.copy_context()
    out += [c.run(g), v.get(), c[v], v in c, w in c, c.get(w, 3), [x.name for x in c if x is v or x is w], c == c.copy(), len(contextvars.Context())]
    try:
        c.run(c.run, g)
    except RuntimeError as e:
        out.append(str(e).startswith("cannot enter context"))
    with v.set(70):
        out.append(v.get())
    out.append(contextvars.Context().run(v.get))
    try:
        v.reset(c.run(v.set, 3))
    except ValueError as e:
        out.append("was created in a different Context" in str(e))
    return out
def f():
    return repr(result())
''',
    'thread_order': '''\
import threading
class Named(threading.Thread):
    def __init__(self, n):
        super().__init__(name=f"n{n}", daemon=True)
        self.n = n
    def run(self):
        self.result = (self.n * 2, threading.current_thread() is self, threading.current_thread().name)
def result():
    out = []
    lock = threading.Lock()
    def w(i, scale=1):
        with lock:
            out.append(i * i * scale)
    ts = [threading.Thread(target=w, args=(i,), kwargs={"scale": 2}) for i in range(4)]
    before = [t.is_alive() for t in ts], ts[0].ident
    for t in ts:
        t.start()
    for t in ts:
        t.join()
    named = [Named(i) for i in range(2)]
    for t in named:
        t.start()
    for t in named:
        t.join(5)
    errors = []
    for call in (ts[0].start, threading.Thread().join, threading.current_thread().join):
        try:
            call()
        except RuntimeError as e:
            errors.append(str(e))
    return (before, sorted(out), ts[0].is_alive(), ts[0].ident is not None, [t.result for t in named], [t.daemon for t in named],
            errors, threading.current_thread() is threading.main_thread(), threading.main_thread().name, threading.active_count())
def f():
    return repr(result())
''',
    'thread_queue': '''\
import threading, queue
def result():
    q = queue.Queue(maxsize=5)
    done = queue.Queue()
    def worker():
        while True:
            item = q.get()
            if item is None:
                q.task_done()
                break
            done.put(item * 10)
            q.task_done()
    t = threading.Thread(target=worker)
    t.start()
    for i in range(2):
        q.put(i)
    q.put(None)
    t.join()
    q.join()
    return [done.get() for _ in range(2)], q.empty(), done.empty()
def f():
    return repr(result())
''',
    'thread_signals': '''\
import threading
def result():
    out = []
    ready, stop = threading.Event(), threading.Event()
    def loop():
        ready.set()
        while not stop.wait(0.01):
            pass
        out.append("stopped")
    t = threading.Thread(target=loop, daemon=True)
    t.start()
    alive = t.is_alive()
    stop.set()
    ready.wait()
    t.join()
    cond = threading.Condition()
    items = []
    def produce():
        with cond:
            items.append(1)
            cond.notify()
    p = threading.Thread(target=produce)
    with cond:
        p.start()
        got = cond.wait_for(lambda: items, timeout=5)
    p.join()
    barrier = threading.Barrier(3)
    met = []
    def meet():
        met.append(barrier.wait() >= 0)
    ts = [threading.Thread(target=meet) for _ in range(3)]
    [x.start() for x in ts]
    [x.join() for x in ts]
    fired = []
    timer = threading.Timer(0.01, fired.append, args=("timer",))
    timer.start()
    other = threading.Timer(5, fired.append, args=("never",))
    other.start()
    other.cancel()
    timer.join()
    other.join()
    sem = threading.BoundedSemaphore(1)
    with sem:
        free = sem.acquire(blocking=False)
    try:
        sem.release()
    except ValueError as e:
        free = free, str(e)
    return out, alive, got, met, fired, free, stop.wait(0), threading.Event().wait(0.01), threading.Lock().acquire(timeout=0.01)
def f():
    return repr(result())
''',
    'thread_local_data': '''\
import threading
class Mine(threading.local):
    kind = "c"
    def __init__(self, start):
        self.items = [start]
def result():
    data = threading.local()
    data.x = 1
    mine = Mine(7)
    mine.items.append(8)
    seen = []
    def w():
        seen.append(hasattr(data, "x"))
        data.x = 2
        seen.append((data.x, mine.items, mine.kind))
        mine.items.append(0)
    t = threading.Thread(target=w)
    t.start()
    t.join()
    return data.x, seen, mine.items, sorted(vars(data))
def f():
    return repr(result())
''',
    'thread_errors': '''\
import threading
def result():
    seen = []
    old = threading.excepthook
    threading.excepthook = lambda args: seen.append((args.exc_type.__name__, str(args.exc_value), args.thread.name))
    try:
        t = threading.Thread(target=lambda: 1 / 0, name="bad")
        t.start()
        t.join()
    finally:
        threading.excepthook = old
    return seen, t.is_alive()
def f():
    return repr(result())
''',
    'executor_pool': '''\
import threading
from concurrent.futures import ThreadPoolExecutor, as_completed, wait, FIRST_COMPLETED, Future, CancelledError, TimeoutError
def bad():
    raise KeyError("k")
def result():
    out = []
    with ThreadPoolExecutor(max_workers=2) as ex:
        fs = [ex.submit(pow, i, 2) for i in range(4)]
        out.append([x.result() for x in fs])
        out.append(list(ex.map(lambda x, y: x + y, [1, 2], [10, 20])))
        out.append(sorted(x.result() for x in as_completed(fs)))
        b = ex.submit(bad)
        out.append((repr(b.exception()), b.done(), b.cancelled(), b.running()))
        try:
            b.result()
        except KeyError as e:
            out.append(e.args)
        called = []
        c = ex.submit(lambda: 5)
        c.add_done_callback(lambda fut: called.append(fut.result()))
        done, pending = wait([c, b])
        out.append((len(done), len(pending), called))
        inner = ex.submit(lambda: ex.submit(lambda: "nested").result())
        out.append(inner.result(timeout=5))
        name = ex.submit(lambda: threading.current_thread().name).result()
        out.append(name.startswith("ThreadPoolExecutor-"))
    try:
        ex.submit(bad)
    except RuntimeError as e:
        out.append(str(e))
    fut = Future()
    out.append((fut.cancel(), fut.cancelled()))
    try:
        fut.result()
    except CancelledError as e:
        out.append(type(e).__name__)
    try:
        Future().result(timeout=0.01)
    except TimeoutError as e:
        out.append(type(e).__name__)
    fut = Future()
    fut.set_result(3)
    return out, fut.result(), repr(fut).startswith("<Future at 0x"), repr(fut).endswith("state=finished returned int>")
def f():
    return repr(result())
''',
    'asyncio_tasks': '''\
import asyncio
async def work(n, d, log):
    await asyncio.sleep(d)
    log.append(n)
    return n * 2
async def bad():
    raise ValueError("b")
async def main():
    log = []
    out = [await work(1, 0, log), await asyncio.gather(work(2, 0.3, log), work(3, 0.01, log)), log]
    out.append([repr(x) for x in await asyncio.gather(bad(), work(4, 0, log), return_exceptions=True)])
    t = asyncio.create_task(asyncio.sleep(5), name="sleeper")
    await asyncio.sleep(0)
    out.append((t.get_name(), t.done(), t.cancel()))
    try:
        await t
    except asyncio.CancelledError:
        out.append(("cancelled", t.cancelled()))
    try:
        await asyncio.wait_for(asyncio.sleep(5), 0.01)
    except asyncio.TimeoutError as e:
        out.append((type(e).__name__, isinstance(e, TimeoutError)))
    out.append(await asyncio.wait_for(work(5, 0, log), 1))
    try:
        async with asyncio.timeout(0.01) as cm:
            await asyncio.sleep(5)
    except TimeoutError:
        out.append(cm.expired())
    d, p = await asyncio.wait([asyncio.create_task(work(6, 0, log)), asyncio.create_task(asyncio.sleep(5))],
                              return_when=asyncio.FIRST_COMPLETED)
    out.append(([x.result() for x in d], len(p)))
    for x in p:
        x.cancel()
    out.append([await x for x in asyncio.as_completed([work(7, 0.3, log), work(8, 0.0, log)])])
    out.append(await asyncio.shield(work(9, 0, log)))
    cur = asyncio.current_task()
    out.append((cur in asyncio.all_tasks(), cur.get_coro().__name__, asyncio.get_running_loop().is_running()))
    return out
def result():
    return asyncio.run(main())
def f():
    return repr(result())
''',
    'asyncio_sync': '''\
import asyncio
async def waiter(e, o, n):
    await e.wait()
    o.append(n)
async def prod(q, n):
    for i in range(n):
        await q.put(i)
    await q.put(None)
async def cons(q, out):
    while (x := await q.get()) is not None:
        out.append(x)
        q.task_done()
    q.task_done()
async def main():
    e, o = asyncio.Event(), []
    sem, lock = asyncio.Semaphore(1), asyncio.Lock()
    async def crit(i):
        async with sem, lock:
            o.append(("s", i))
            await asyncio.sleep(0)
            o.append(("e", i))
    async with asyncio.TaskGroup() as tg:
        tg.create_task(waiter(e, o, 1))
        tg.create_task(crit(1))
        tg.create_task(crit(2))
        await asyncio.sleep(0)
        e.set()
    q, got = asyncio.Queue(maxsize=2), []
    await asyncio.gather(prod(q, 5), cons(q, got))
    await q.join()
    pq = asyncio.PriorityQueue()
    for x in (3, 1, 2):
        pq.put_nowait(x)
    got.append([pq.get_nowait() for _ in range(3)])
    try:
        pq.get_nowait()
    except asyncio.QueueEmpty as x:
        got.append(type(x).__name__)
    cond = asyncio.Condition()
    async def notified():
        async with cond:
            await cond.wait()
            got.append("notified")
    t = asyncio.create_task(notified())
    await asyncio.sleep(0)
    async with cond:
        cond.notify_all()
    await t
    async def fail(n):
        raise ValueError(n)
    try:
        async with asyncio.TaskGroup() as tg:
            tg.create_task(fail(1))
            tg.create_task(asyncio.sleep(5))
    except* ValueError as eg:
        got.append([str(x) for x in eg.exceptions])
    return o, got, lock.locked()
def result():
    return asyncio.run(main())
def f():
    return repr(result())
''',
    'asyncio_loop': '''\
import asyncio, contextvars
var = contextvars.ContextVar("var", default=0)
async def c():
    return 5
async def child():
    var.set(var.get() + 1)
    return var.get()
async def gen(n):
    for i in range(n):
        await asyncio.sleep(0)
        yield i
async def main():
    var.set(10)
    a = await asyncio.create_task(child())
    b = await child()
    loop = asyncio.get_running_loop()
    fut = loop.create_future()
    loop.call_soon(fut.set_result, "r")
    x = await loop.run_in_executor(None, pow, 2, 5)
    y = await asyncio.to_thread(var.get)
    return a, b, var.get(), await fut, x, y, [v async for v in gen(3)]
def result():
    out = []
    loop = asyncio.new_event_loop()
    a = loop.run_until_complete(c())
    loop.call_later(0.02, out.append, 1)
    loop.call_soon(out.append, 0)
    h = loop.call_later(0.01, out.append, "no")
    h.cancel()
    loop.call_later(0.04, loop.stop)
    loop.run_forever()
    loop.close()
    try:
        loop.call_soon(out.append, 3)
    except RuntimeError as e:
        out.append(str(e))
    try:
        asyncio.get_running_loop()
    except RuntimeError as e:
        out.append(str(e))
    try:
        asyncio.run(5)
    except (ValueError, TypeError) as e:
        out.append(str(e))
    with asyncio.Runner() as r:
        out.append(r.run(c()))
    return a, out, h.cancelled(), loop.is_closed(), asyncio.run(main()), asyncio.iscoroutinefunction(c)
def f():
    return repr(result())
''',
    'builtin_method_in_class': '''\
import itertools
class A:
    count = itertools.count(3).__next__
    add = [].append
    up = "abc".upper
    find = {"x": 5}.get
def f():
    a = A()
    out = [a.count(), A.count(), a.up(), a.find("x")]
    out.append(a.add(1))
    return repr(out)
''',
    'signal_module': '''\
import signal, sys
def f():
    seen = []
    def handler(num, frame):
        seen.append((num, type(num).__name__))
    old = signal.signal(signal.SIGINT, handler)
    out = [old is signal.default_int_handler, signal.getsignal(signal.SIGINT) is handler]
    signal.raise_signal(signal.SIGINT)
    signal.signal(signal.SIGINT, old)
    try:
        signal.raise_signal(signal.SIGINT)
    except KeyboardInterrupt:
        out.append("interrupted")
    out += [seen, repr(signal.SIGTERM), signal.Signals(2).name, repr(signal.SIG_DFL), int(signal.SIG_IGN)]
    out.append(signal.signal(signal.SIGTERM, signal.SIG_IGN))
    signal.raise_signal(signal.SIGTERM)
    out.append(signal.signal(signal.SIGTERM, signal.SIG_DFL))
    for bad in (lambda: signal.signal(signal.SIGINT, 7), lambda: signal.getsignal(999)):
        try:
            bad()
        except (TypeError, ValueError, OSError) as e:
            out.append((type(e).__name__, str(e)))
    try:
        signal.signal(999, handler)
    except ValueError as e:
        out.append(str(e) == ("invalid signal value" if sys.platform == "win32" else "signal number out of range"))
    out.append(signal.SIGINT in signal.valid_signals())
    return repr(out)
''',
    'clock_info': '''\
import time
def f():
    out = []
    for name in ("time", "monotonic", "perf_counter", "process_time"):
        info = time.get_clock_info(name)
        out.append((info.monotonic, info.adjustable, 0 < info.resolution < 0.1, type(info.implementation).__name__))
    try:
        time.get_clock_info("x")
    except ValueError as e:
        out.append(str(e))
    return repr(out)
''',
    'asyncio_more': '''\
import asyncio
import time
async def step(name, delay, log):
    log.append("start " + name)
    try:
        await asyncio.sleep(delay)
    except asyncio.CancelledError:
        log.append("cancel " + name)
        raise
    finally:
        log.append("end " + name)
    return name
async def main():
    log = []
    try:
        async with asyncio.TaskGroup() as tg:
            tg.create_task(step("a", 5, log))
            async def bad():
                await asyncio.sleep(0.01)
                raise ValueError("no")
            tg.create_task(bad())
    except* ValueError as eg:
        log.append(repr(eg))
    task = asyncio.create_task(step("b", 5, log), name="bee")
    await asyncio.sleep(0)
    task.cancel()
    try:
        await task
    except asyncio.CancelledError:
        log.append((task.cancelled(), task.get_name(), task.done()))
    done, pending = await asyncio.wait([asyncio.create_task(step("c", 0.01, log)), asyncio.create_task(step("d", 5, log))], return_when=asyncio.FIRST_COMPLETED)
    log.append(([t.result() for t in done], len(pending)))
    for t in pending:
        t.cancel()
    res = await asyncio.gather(*pending, asyncio.sleep(0, 7), return_exceptions=True)
    log.append([type(r).__name__ for r in res])
    for fut in asyncio.as_completed([step("x", 0.05, log)]):
        log.append(await fut)
    log.append(await asyncio.to_thread(sum, [1, 2, 3]))
    try:
        await asyncio.wait_for(step("z", 5, log), 0.01)
    except TimeoutError as e:
        log.append(type(e).__name__)
    cond = asyncio.Condition()
    async def waiter():
        async with cond:
            await cond.wait()
            log.append("woken")
    w = asyncio.create_task(waiter())
    await asyncio.sleep(0)
    async with cond:
        cond.notify_all()
    await w
    reader = asyncio.StreamReader()
    reader.feed_data(b"one\\ntwo")
    reader.feed_eof()
    log.append([await reader.readline(), await reader.read()])
    s = asyncio.Semaphore(1)
    log.append(repr(s).split("[")[1])
    return log
def f():
    out = asyncio.run(main())
    try:
        asyncio.get_running_loop()
    except RuntimeError as e:
        out.append(str(e))
    with asyncio.Runner() as runner:
        out.append(runner.run(asyncio.sleep(0, "again")))
    return repr(out)
''',
    'subprocess_objects': '''\
import signal
import subprocess
from subprocess import CalledProcessError, CompletedProcess, TimeoutExpired


def f():
    out = [str(CalledProcessError(2, "x")), repr(CalledProcessError(2, ["a", "b"], "out", "err"))]
    failed = CalledProcessError(3, "cmd", output="o", stderr="e")
    out.append((failed.returncode, failed.cmd, failed.output, failed.stdout, failed.stderr))
    out.append(str(CalledProcessError(-int(signal.SIGTERM), "x")))
    out.append(str(CalledProcessError(-999, "x")))
    late = TimeoutExpired("cmd", 1.5, output=b"part")
    out.append((str(late), late.timeout, late.stdout, isinstance(late, subprocess.SubprocessError)))
    done = CompletedProcess(["a", "b c"], 0, stdout="x")
    out.append((repr(done), done.stdout, done.stderr, done.check_returncode()))
    try:
        CompletedProcess("a", 1).check_returncode()
    except CalledProcessError as e:
        out.append(str(e))
    out.append(subprocess.list2cmdline(["a b", 'c"d', "", "e\\\\", "f g\\\\"]))
    out.append((subprocess.PIPE, subprocess.STDOUT, subprocess.DEVNULL))
    return repr(out)
''',
    'subprocess_run': '''\
import subprocess


def f():
    out = []
    p = subprocess.run("echo hi", shell=True, capture_output=True, text=True)
    out.append((repr(p), p.stdout.strip(), p.stderr, p.returncode))
    out.append(subprocess.check_output("echo raw", shell=True).strip())
    out.append(subprocess.run("exit 3", shell=True).returncode)
    out.append(subprocess.call("exit 4", shell=True))
    try:
        subprocess.run("echo no&& exit 5", shell=True, check=True, stdout=subprocess.PIPE, text=True)
    except subprocess.CalledProcessError as e:
        out.append((e.returncode, e.cmd, e.output.strip(), str(e)))
    try:
        subprocess.check_call("exit 6", shell=True)
    except subprocess.CalledProcessError as e:
        out.append(str(e))
    p = subprocess.run("echo oops 1>&2", shell=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    out.append((p.stdout.strip(), p.stderr))
    p = subprocess.run("echo oops 1>&2", shell=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
    out.append((p.stdout, p.stderr.strip()))
    out.append(subprocess.run(["sort"], input="b\\na\\nc\\n", capture_output=True, text=True).stdout)
    out.append(subprocess.run(["sort"], input=b"b\\r\\na\\r\\n", capture_output=True).stdout.split())
    out.append(subprocess.check_output(["sort"], input="z\\ny\\n", encoding="utf-8"))
    lines = "".join(f"{i:06d} some text to sort\\n" for i in range(20000))
    out.append(subprocess.run(["sort"], input=lines, capture_output=True, text=True).stdout == lines)
    out.append(subprocess.getoutput("echo got"))
    out.append(subprocess.getstatusoutput("echo got&& exit 2"))
    return repr(out)
''',
    'subprocess_errors': '''\
import subprocess
import sys


def f():
    out = []
    try:
        subprocess.run(["surely-no-such-program-here", "x"])
    except FileNotFoundError as e:
        out.append((type(e).__name__, e.errno))
    for fn in (
        lambda: subprocess.run("x", input="a", stdin=subprocess.PIPE),
        lambda: subprocess.run("x", capture_output=True, stdout=subprocess.PIPE),
        lambda: subprocess.check_output("x", stdout=1),
        lambda: subprocess.Popen("x", stdout=subprocess.STDOUT),
        lambda: subprocess.Popen("x", bufsize="1"),
        lambda: subprocess.Popen("x", text=True, universal_newlines=False),
    ):
        try:
            fn()
        except Exception as e:
            out.append((type(e).__name__, str(e)))
    try:
        slow = ["ping", "-n", "3", "127.0.0.1"] if sys.platform == "win32" else ["sleep", "2"]
        subprocess.run(slow, stdin=subprocess.PIPE, stdout=subprocess.DEVNULL, timeout=0.2)
    except subprocess.TimeoutExpired as e:
        out.append((e.cmd == slow, e.timeout))
    return repr(out)
''',
    'subprocess_popen': '''\
import os
import subprocess
import sys
import tempfile


def f():
    out = []
    with subprocess.Popen(["sort"], stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as p:
        out.append((repr(p), p.poll(), p.pid > 0, p.args, p.stderr))
        p.stdin.write("b\\na\\n")
        p.stdin.close()
        out.append([line for line in p.stdout])
    out.append((p.returncode, p.wait(), p.poll(), repr(p), p.stdout.closed))
    p = subprocess.Popen(["sort"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
    try:
        p.wait(timeout=0.1)
    except subprocess.TimeoutExpired as e:
        out.append(str(e))
    out.append(p.communicate(b"2\\r\\n1\\r\\n")[0].split())
    p = subprocess.Popen(["sort"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
    p.kill()
    out.append((p.wait() != 0, p.communicate()))
    p = subprocess.Popen(["sort"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
    p.terminate()
    out.append(p.communicate(b"a") == (b"", None) and p.returncode != 0)
    windows = sys.platform == "win32"
    show = "echo %PYRT_X%" if windows else "echo $PYRT_X"
    env = dict(os.environ, PYRT_X="given")
    out.append(subprocess.run(show, shell=True, env=env, capture_output=True, text=True).stdout.strip())
    with tempfile.TemporaryDirectory() as folder:
        got = subprocess.run("cd" if windows else "pwd", shell=True, cwd=folder, capture_output=True, text=True).stdout
        out.append(os.path.samefile(got.strip(), folder))
        path = os.path.join(folder, "f.txt")
        with open(path, "w") as file:
            file.write("first\\n")
            file.flush()
            subprocess.run("echo second", shell=True, stdout=file)
            file.write("third\\n")
        with open(path) as file:
            out.append([line.strip() for line in file])
        with open(path) as file:
            out.append(subprocess.run(["sort"], stdin=file, capture_output=True, text=True).stdout.split())
    first = subprocess.Popen("echo piped", shell=True, stdout=subprocess.PIPE)
    second = subprocess.Popen(["sort"], stdin=first.stdout, stdout=subprocess.PIPE, text=True)
    first.stdout.close()
    out.append((second.communicate()[0].strip(), first.wait()))
    return repr(out)
''',
    'subprocess_kill': '''\
import os
import subprocess
import tempfile

def f():
    out = []
    # A program that is ending while it is stopped.
    for _ in range(15):
        p = subprocess.Popen("echo x", shell=True, stdout=subprocess.PIPE)
        text = p.stdout.read()
        p.kill()
        p.terminate()
        p.wait()
        p.stdout.close()
        if text.strip() != b"x" or p.returncode is None:
            out.append("wrong")
    r, w = os.pipe()
    out.append((os.write(w, b"abcdef"), os.read(r, 4), os.read(r, 100)))
    os.close(w)
    out.append(os.read(r, 1))
    with open(r, encoding="utf-8") as file:
        out.append((file.fileno() == r, file.read()))
    try:
        os.close(r)
    except OSError as e:
        out.append(e.errno)
    with tempfile.TemporaryDirectory() as folder:
        path = os.path.join(folder, "both.txt")
        with open(path, "w") as file:
            subprocess.run("echo out&& echo err 1>&2&& echo end", shell=True, stdout=file, stderr=subprocess.STDOUT)
        with open(path) as file:
            out.append([line.strip() for line in file])
        with open(path, "a") as file:
            subprocess.run("echo more", shell=True, stdout=file)
            file.write("last\\n")
        with open(path) as file:
            out.append([line.strip() for line in file])
    return repr(out)
''',
    'expat_events': '''\
import pyexpat
from xml.parsers import expat

HANDLERS = ["StartElement", "EndElement", "CharacterData", "Comment", "ProcessingInstruction", "StartCdataSection",
            "EndCdataSection", "XmlDecl", "StartNamespaceDecl", "EndNamespaceDecl", "StartDoctypeDecl",
            "EndDoctypeDecl", "EntityDecl", "SkippedEntity", "ElementDecl", "AttlistDecl", "NotationDecl",
            "UnparsedEntityDecl"]

def events(text, only=HANDLERS, chunk=None, **options):
    fields = {k: options.pop(k) for k in ("buffer_text", "ordered_attributes") if k in options}
    p = expat.ParserCreate(**options)
    for k, v in fields.items():
        setattr(p, k, v)
    got = []
    for name in only:
        setattr(p, name + "Handler", (lambda n: lambda *a: got.append((n,) + a))(name))
    try:
        if chunk:
            for i in range(0, len(text), chunk):
                p.Parse(text[i:i + chunk], False)
            p.Parse(text[:0], True)
        else:
            p.Parse(text, True)
    except expat.ExpatError as e:
        got.append((str(e), e.code, e.lineno, e.offset, p.ErrorLineNumber))
    return got

def f():
    out = []
    bad = ["<a>", "<a></b>", "", "<a/><b/>", "<a b=1/>", "<a b='1' b='2'/>", "<a>&x;</a>", "x", "<a><", "<a>]]></a>",
           "<a b='<'/>", "<a>&</a>", "<1/>", "<a>\\x01</a>", "<!-- a -- b --><a/>", " <?xml version='1.0'?><a/>",
           "<a  >t</a >tail", "<a", "<a>\\n\\n <b></a>", "<a>&#0;</a>", "<a><![CDATA[x</a>", "<!DOCTYPE a [<!ENTITY e '&e;'>]><a>&e;</a>"]
    for text in bad:
        out.append((text, events(text)))
    good = ["<a>&lt;&#65;&#x42;\\r\\ny</a>", "<?xml version='1.0' encoding='utf-8' standalone='yes'?><a/>", "<a b='x\\n\\ty'/>",
            "<a><!-- c --><?pi  some data ?><![CDATA[x<y]]>z</a>", "<a b='&quot;&#10;'/>", "<p:a/>", "<\\u00e9 \\u00fc='\\u4e2d'/>\\n",
            "<!DOCTYPE a [<!ENTITY e 'v&#65;l<b/>'><!ELEMENT a (#PCDATA|b)*><!ELEMENT c (d,(e|f)?,g+)><!ELEMENT d EMPTY>"
            "<!ELEMENT e ANY><!ATTLIST a k CDATA 'd' m (x|y) #REQUIRED n ID #IMPLIED o NMTOKEN #FIXED 'q'>"
            "<!NOTATION n SYSTEM 's'><!ENTITY u SYSTEM 'f.gif' NDATA n><!ENTITY x PUBLIC 'p' 's'>]><a>&e;</a>",
            "<!DOCTYPE a PUBLIC 'p' 's'><a>&u;</a>"]
    for text in good:
        out.append((text, events(text)))
        out.append(events(text, buffer_text=True, ordered_attributes=True) == events(text, buffer_text=True, ordered_attributes=True, chunk=3))
    out.append(events("<a xmlns='u' xmlns:p='v' p:b='1' c='2'><p:d xml:lang='x'/></a>", namespace_separator="}"))
    out.append(events("<p:a/>", namespace_separator="}"))
    out.append(events("<a xmlns:p='u' xmlns:q='u' p:b='' q:b=''/>", namespace_separator=" "))
    out.append(events(b"<?xml version='1.0' encoding='latin-1'?><a>\\xe9</a>"))
    out.append(events("<a>\\u00e9\\U0001f600</a>".encode("utf-16")))
    out.append(events("<a>\\u00e9</a>".encode()))
    out.append(events(b"<a>\\xff</a>"))
    out.append(events("<a b='1' c='2'><!--x-->t</a>", ["Default"]))
    out.append((expat.errors.XML_ERROR_SYNTAX, expat.errors.codes["no element found"], expat.ErrorString(7), pyexpat.model.XML_CTYPE_SEQ))
    p = expat.ParserCreate()
    p.Parse("<a/>", True)
    try:
        p.Parse("<a/>", True)
    except expat.error as e:
        out.append(str(e))
    out.append((type(p).__name__, p.buffer_text, p.StartElementHandler, p.CurrentLineNumber, p.CurrentColumnNumber))
    return "\\n".join(map(repr, out))
''',
    'etree_basic': '''\
import io
import xml.etree.ElementTree as ET

def f():
    out = []
    root = ET.fromstring("<data v='1'><item name='a'>1</item><item name='b'><sub/>tail</item><!-- no --></data>")
    out.append((root.tag, root.attrib, len(root), [c.get("name") for c in root]))
    out.append([e.tag for e in root.iter()])
    out.append((root.find("item").text, root.findtext("item"), root.find("item/sub").tail, root.find("nope")))
    out.append([e.get("name") for e in root.findall("./item[@name='b']")])
    out.append([e.get("name") for e in root.findall(".//item[2]")] + [e.tag for e in root.iterfind(".//sub/..")])
    new = ET.SubElement(root, "new", {"k": "<&\\">"}, z="\\n")
    new.text = "a & b < c"
    new.tail = "\\u00e9"
    out.append(ET.tostring(root))
    out.append(ET.tostring(root, encoding="unicode"))
    out.append(ET.tostring(root, encoding="utf-8"))
    out.append(ET.tostring(root, encoding="unicode", short_empty_elements=False, xml_declaration=False))
    ET.indent(root)
    out.append(ET.tostring(root, "unicode"))
    root.remove(new)
    root.set("w", "2")
    out.append((sorted(root.items()), root.keys(), list(root.itertext())))
    ns = ET.fromstring("<a xmlns='u' xmlns:p='v' p:b='1'><p:c/></a>")
    out.append((ns.tag, ns.attrib, ns[0].tag, ns.find("{v}c") is ns[0], ns.find("q:c", {"q": "v"}) is ns[0]))
    out.append(ET.tostring(ns, "unicode"))
    ET.register_namespace("vv", "v")
    out.append(ET.tostring(ns, "unicode", default_namespace=None))
    tree = ET.ElementTree(root)
    buffer = io.BytesIO()
    tree.write(buffer, encoding="utf-8", xml_declaration=True)
    out.append(buffer.getvalue())
    buffer.seek(0)
    out.append(ET.parse(buffer).getroot().tag)
    out.append([(event, e.tag) for event, e in ET.iterparse(io.StringIO("<a><b/><c>x</c></a>"), events=("start", "end"))])
    for text in ("<a>", "<a>&x;</a>", "", "<a></b>"):
        try:
            ET.fromstring(text)
        except ET.ParseError as e:
            out.append((str(e), e.code, e.position))
    out.append((repr(root)[:16], ET.iselement(root), ET.iselement(1)))
    pull = ET.XMLPullParser(["end"])
    pull.feed("<r><x>1</x>")
    first = [e.tag for _, e in pull.read_events()]
    pull.feed("<y/></r>")
    out.append((first, [e.tag for _, e in pull.read_events()]))
    out.append(ET.canonicalize("<a z='1' b='2'><c/></a>"))
    root[:] = [ET.Element("only")]
    root.extend([ET.Comment("hey"), ET.ProcessingInstruction("p", "q")])
    root.insert(0, ET.Element("zero"))
    out.append(ET.tostring(root, "unicode"))
    return "\\n".join(map(str, out))
''',
    'minidom_basic': '''\
from xml.dom import minidom
from xml.sax import saxutils
import xml.sax

class Names(xml.sax.ContentHandler):
    def __init__(self):
        super().__init__()
        self.got = []
    def startElement(self, name, attrs):
        self.got.append((name, dict(attrs.items())))
    def characters(self, content):
        self.got.append(content)
    def endElement(self, name):
        self.got.append("/" + name)

def f():
    out = []
    doc = minidom.parseString("<a k='v'><b>text</b><!-- c --><b/></a>")
    out.append(doc.documentElement.tagName)
    out.append([n.firstChild.data if n.firstChild else None for n in doc.getElementsByTagName("b")])
    out.append((doc.documentElement.getAttribute("k"), doc.documentElement.hasAttribute("z")))
    out.append(doc.toxml())
    out.append(doc.toprettyxml(indent="  "))
    e = doc.createElement("new")
    e.setAttribute("q", "<\\">")
    e.appendChild(doc.createTextNode("x & y"))
    doc.documentElement.appendChild(e)
    out.append(doc.documentElement.toxml())
    out.append(doc.toxml(encoding="utf-8"))
    handler = Names()
    xml.sax.parseString(b"<a x='1'>hi<b/></a>", handler)
    out.append(handler.got)
    try:
        xml.sax.parseString(b"<a>", Names())
    except xml.sax.SAXParseException as err:
        out.append(str(err))
    out.append((saxutils.escape("<a&b>"), saxutils.quoteattr("a\\"b"), saxutils.unescape("&lt;&amp;")))
    return "\\n".join(map(str, out))
''',
    'plistlib_basic': '''\
import datetime
import plistlib

def f():
    value = {"s": "a<b", "n": 1, "r": 1.5, "t": True, "l": [1, "x", {}], "d": b"\\x00\\x01", "when": datetime.datetime(2020, 1, 2, 3, 4, 5), "e": []}
    text = plistlib.dumps(value)
    binary = plistlib.dumps(value, fmt=plistlib.FMT_BINARY, sort_keys=False)
    return "\\n".join([text.decode(), repr(plistlib.loads(text) == value), binary.hex(), repr(plistlib.loads(binary) == value), repr(plistlib.loads(text)["when"])])
''',
    'star_import_submodule': '''\
from xml.dom.minicompat import *
from xml.dom import EMPTY_NAMESPACE, Node
def f():
    n = NodeList()
    n.append(3)
    return repr((n.length, n.item(0), n.item(4), EMPTY_NAMESPACE, Node.TEXT_NODE,
                 "a\\U0001F600b".encode("utf-16-be").decode("utf-16-be") == "a\\U0001F600b"))
''',
    'expat_errors': '''\
from xml.parsers import expat

PLAIN = [b"<?xml version='1.0' encoding='foo'?><a/>",
         b"<?xml version='1.0' encoding='utf-16'?><a/>",
         b"<?xml version='1.0' encoding='big5'?><a/>",
         "<?xml encoding='utf-8'?><a/>",
         '<!DOCTYPE a><!DOCTYPE a><a/>',
         '<!DOCTYPE a [<!FOO>]><a/>',
         "<!DOCTYPE a [<!ENTITY e 'a%b;'>]><a/>",
         "<!DOCTYPE a [<!ENTITY e SYSTEM 'x'>]><a b='&e;'/>",
         "<!DOCTYPE a [<!ENTITY e '<b>'>]><a>&e;</a>",
         "<!DOCTYPE a [<!ENTITY e '<'>]><a b='&e;'/>",
         '<!DOCTYPE a [',
         '<!DOCTYPE a',
         '<!DOCTYPE 1>',
         '<a>&',
         '&',
         '  &',
         '<a>&;</a>',
         '<a><!DOCTYPE b></a>',
         '<a></ a>',
         '<a></a',
         '</a>',
         '<a>x',
         '<a/>&x;',
         '<![CDATA[x]]><a/>',
         "<a><?xml version='1.0'?></a>",
         '<a><?XML x?></a>',
         '<a><? x?></a>',
         '\\n x',
         "<a b='1'c='2'/>",
         "<a b='&z;'/>",
         "<a b='&#0;'/>",
         '<a/><!--',
         '<a>&#x110000;</a>']
NAMESPACED = ["<a xmlns:p=''/>",
              "<a xmlns:xml='u'/>",
              "<a xmlns:xmlns='u'/>",
              "<a xmlns:p='http://www.w3.org/2000/xmlns/'/>",
              "<a:b:c xmlns:a='u'/>",
              '<:a/>']

def result(text, separator):
    p = expat.ParserCreate(namespace_separator=separator)
    try:
        return p.Parse(text, True)
    except Exception as e:
        return repr(e)

def f():
    return "\\n".join([repr((d, result(d, None))) for d in PLAIN] + [repr((d, result(d, " "))) for d in NAMESPACED])
''',
    'debug_constant': '''\
def f():
    return repr((__debug__, [1 for _ in range(2) if __debug__]))
''',
    'weakref_proxy': '''\
import weakref, gc
class C:
    def __init__(self):
        self.x = 1
        self.d = {}
    def m(self, k=2):
        return self.x + k
    def __len__(self): return 3
    def __getitem__(self, i): return i * 2
    def __setitem__(self, i, v): self.d[i] = v
    def __contains__(self, i): return i == 7
    def __iter__(self): return iter([1, 2])
    def __add__(self, o): return ("add", o)
    def __radd__(self, o): return ("radd", o)
    def __eq__(self, o): return o == 5
    def __lt__(self, o): return True
    def __str__(self): return "C!"
class F:
    def __call__(self, a): return a + 1
def f():
    c = C()
    p = weakref.proxy(c)
    out = [p.x, p.m(), p.m(k=5), len(p), p[4], 7 in p, 8 in p, list(p), p + 1, 1 + p, p == 5, p == 6, p < 1, str(p), bool(p)]
    p.x = 10
    p["a"] = 1
    out += [c.x, c.d, isinstance(p, C), type(p).__name__, type(p) is weakref.ProxyType, hasattr(p, "nope")]
    del p.x
    out.append(hasattr(c, "x"))
    g = F()
    q = weakref.proxy(g)
    out += [q(2), type(q).__name__, callable(q), callable(p), isinstance(q, weakref.ProxyTypes), type(q) is weakref.CallableProxyType]
    for bad in (lambda: weakref.proxy(3), lambda: p.nope):
        try:
            bad()
        except Exception as e:
            out.append(repr(e))
    del c, g
    gc.collect()
    for use in (lambda: p.d, lambda: q(1), lambda: str(p)):
        try:
            use()
        except ReferenceError as e:
            out.append(repr(e))
    return repr(out)
''',
    'custom_getattribute': '''\
class A:
    k = 1
    def __init__(self):
        self.x = 5
        self.log = []
    def __getattribute__(self, name):
        if name == "secret":
            raise AttributeError("hidden")
        if name.startswith("up_"):
            return name[3:].upper()
        return super().__getattribute__(name)
class B(A):
    def __getattr__(self, name):
        return ("fallback", name)
class D:
    def __getattribute__(self, name):
        log = object.__getattribute__(self, "__dict__")
        log["n"] = log.get("n", 0) + 1
        return object.__getattribute__(self, name)
    def m(self): return "m"
    p = property(lambda self: "prop")
class E:
    def __getattr__(self, name): return name
def f():
    a, b, d = A(), B(), D()
    out = [a.x, a.k, a.up_abc, getattr(a, "secret", "dflt"), hasattr(a, "secret"), b.secret, b.x, b.nope]
    d.z = 3
    out += [d.z, d.m(), d.p, d.n, getattr(d, "zz", None)]
    for g in (lambda: a.secret, lambda: a.nope, lambda: object.__getattribute__(E(), "q")):
        try:
            g()
        except AttributeError as e:
            out.append(str(e))
    return repr(out)
''',
    'custom_delattr': '''\
class A:
    def __init__(self):
        self.x = 1
        self.y = 2
        self.gone = []
    def __delattr__(self, name):
        self.gone.append(name)
        if name != "keep":
            super().__delattr__(name)
class B(A):
    pass
def f():
    b = B()
    b.keep = 0
    del b.x
    delattr(b, "y")
    del b.keep
    object.__delattr__(b, "keep")
    out = [b.gone, sorted(vars(b))]
    try:
        del b.nope
    except AttributeError as e:
        out.append(str(e))
    return repr(out)
''',
    'getopt_optparse': '''\
import getopt, io, contextlib
from optparse import OptionParser, OptionGroup, OptionValueError, make_option
def f():
    out = [getopt.getopt(["-a", "-bval", "--long=3", "--fl", "x", "-c"], "ab:c", ["long=", "flag"]),
           getopt.gnu_getopt(["x", "-a", "y"], "a")]
    for a in (["-z"], ["--long"], ["--nope"], ["-b"]):
        try:
            getopt.getopt(a, "ab:", ["long="])
        except getopt.GetoptError as e:
            out.append((str(e), e.opt))
    def cb(option, opt, value, parser, mul=1):
        parser.values.cb = (opt, value * mul)
    p = OptionParser(usage="%prog [options] arg", version="%prog 1.2", prog="prog", description="A test of the parser. " * 5)
    p.add_option("-f", "--file", dest="filename", help="write report to FILE [default: %default]", metavar="FILE", default="out.txt")
    p.add_option("-q", "--quiet", action="store_false", dest="verbose", default=True, help="don't print status messages to stdout")
    p.add_option("-n", type="int", dest="num", action="append")
    p.add_option("--color", type="choice", choices=["red", "blue"])
    p.add_option("--xy", nargs=2, type="float")
    p.add_option("--cb", action="callback", callback=cb, type="int", callback_kwargs={"mul": 3})
    p.add_option("-v", action="count", dest="v")
    g = OptionGroup(p, "Dangerous Options", "Caution: use these options at your own risk.")
    g.add_option("-g", action="store_true", help="Group option.")
    p.add_option_group(g)
    o, args = p.parse_args(["-f", "a.txt", "-q", "-n", "3", "-n0x10", "--color=red", "--xy", "1", "2.5", "--cb", "4", "-vvv", "rest", "-g"])
    out += [o.filename, o.verbose, o.num, o.color, o.xy, o.cb, o.v, o.g, args, str(o)]
    out.append(p.format_help())
    for bad in (["--color=green"], ["-n", "x"], ["--nope"], ["--co"], ["--version"], ["-f"]):
        err, std = io.StringIO(), io.StringIO()
        try:
            with contextlib.redirect_stderr(err), contextlib.redirect_stdout(std):
                p.parse_args(bad)
        except SystemExit as e:
            out.append((e.code, err.getvalue(), std.getvalue()))
    return "\\n".join(map(str, out))
''',
    'sched_timeit': '''\
import sched, timeit, time
def f():
    now = [0.0]
    log = []
    def sleep(t):
        log.append(("sleep", t))
        now[0] += t
    s = sched.scheduler(lambda: now[0], sleep)
    s.enter(2, 1, log.append, ("two",))
    s.enter(1, 2, log.append, argument=("one-late",))
    s.enter(1, 1, log.append, argument=("one",))
    e = s.enter(3, 1, log.append, ("gone",))
    s.enterabs(5, 1, lambda **k: log.append(k), kwargs={"a": 1})
    s.cancel(e)
    out = [len(s.queue), s.empty(), s.queue[0].priority, s.run(blocking=False)]
    s.run()
    out += [log, s.empty()]
    hits = []
    t = timeit.Timer(lambda: hits.append(1), timer=lambda: len(hits) * 1.0)
    out += [t.timeit(5), t.repeat(2, 3), len(hits), timeit.timeit(lambda: None, number=3) >= 0, timeit.default_timer is time.perf_counter]
    n, took = timeit.Timer(lambda: hits.append(1), timer=lambda: len(hits) * 0.1).autorange()
    out += [n, round(took, 3)]
    return repr(out)
''',
    'wave_module': '''\
import wave, io, struct
def f():
    b = io.BytesIO()
    with wave.open(b, "wb") as w:
        w.setnchannels(2)
        w.setsampwidth(2)
        w.setframerate(8000)
        w.writeframes(struct.pack("<8h", 0, 1, -1, 2, 300, -300, 32767, -32768))
    data = b.getvalue()
    out = [len(data), data[:44].hex()]
    with wave.open(io.BytesIO(data)) as r:
        out += [r.getparams(), r.getnframes(), r.readframes(2).hex(), r.tell()]
        r.setpos(3)
        out.append(r.readframes(9).hex())
        r.rewind()
        out.append(r.getcomptype())
    for bad in (b"nope", b"RIFF\\x04\\x00\\x00\\x00WAVX", b""):
        try:
            wave.open(io.BytesIO(bad))
        except (wave.Error, EOFError) as e:
            out.append((type(e).__name__, str(e)))
    return repr(out)
''',
    'filecmp_fileinput': '''\
import filecmp, fileinput, tempfile, os, getpass
def f():
    out = []
    with tempfile.TemporaryDirectory() as d:
        a, b = os.path.join(d, "a"), os.path.join(d, "b")
        os.mkdir(a)
        os.mkdir(b)
        def put(p, text):
            with open(p, "w") as fh:
                fh.write(text)
        put(os.path.join(a, "same.txt"), "x\\ny\\n")
        put(os.path.join(b, "same.txt"), "x\\ny\\n")
        put(os.path.join(a, "diff.txt"), "x")
        put(os.path.join(b, "diff.txt"), "yy")
        put(os.path.join(a, "only"), "1\\n2\\n")
        os.mkdir(os.path.join(a, "sub"))
        os.mkdir(os.path.join(b, "sub"))
        put(os.path.join(b, "sub", "z"), "")
        out.append(filecmp.cmp(os.path.join(a, "same.txt"), os.path.join(b, "same.txt"), shallow=False))
        out.append(filecmp.cmp(os.path.join(a, "diff.txt"), os.path.join(b, "diff.txt")))
        c = filecmp.dircmp(a, b)
        out += [c.left_only, c.right_only, c.common, c.same_files, c.diff_files, c.common_dirs, sorted(c.subdirs), c.subdirs["sub"].right_only]
        out.append(filecmp.cmpfiles(a, b, ["same.txt", "diff.txt", "only"], shallow=False))
        with fileinput.input(files=[os.path.join(a, "same.txt"), os.path.join(a, "only")]) as fi:
            for line in fi:
                out.append((line, fi.lineno(), fi.filelineno(), fi.isfirstline(), os.path.basename(fi.filename())))
        with fileinput.FileInput(os.path.join(a, "only"), inplace=True, backup=".bak") as fi:
            for line in fi:
                print(line.strip() * 2)
        with open(os.path.join(a, "only")) as fh:
            out.append(fh.read())
        out.append(sorted(os.listdir(a)))
    old = os.environ.get("LOGNAME")
    os.environ["LOGNAME"] = "someone"
    out.append(getpass.getuser())
    if old is None:
        del os.environ["LOGNAME"]
    else:
        os.environ["LOGNAME"] = old
    return repr(out)
''',
    'cmd_module': '''\
import cmd, io
class Shell(cmd.Cmd):
    intro = "Welcome"
    prompt = "(t) "
    def do_add(self, arg):
        "add NUMBERS: prints the sum"
        print(sum(int(x) for x in arg.split()), file=self.stdout)
    def do_quit(self, arg):
        return True
    def help_quit(self):
        self.stdout.write("leaves\\n")
    def complete_add(self, text, line, a, b):
        return [text + "1"]
def f():
    o = io.StringIO()
    s = Shell(stdin=io.StringIO("add 1 2 3\\nnope\\nhelp\\nhelp add\\n? quit\\n!x\\n\\nquit\\nadd 9\\n"), stdout=o)
    s.use_rawinput = False
    s.cmdloop()
    s.onecmd("add 5")
    out = [o.getvalue(), s.completenames("a"), s.parseline("add 1 2"), s.lastcmd]
    s.columnize(["a%d" % i for i in range(30)], 40)
    out.append(o.getvalue()[-200:])
    return "\\n".join(map(str, out))
''',
    'pickle_roundtrip': '''\
import pickle, datetime, decimal, collections, fractions, io
def f():
    values = [None, True, False, 0, 1, -1, 255, 256, 65535, 65536, -70000, 2**31, -2**31, 2**100, -2**70, 1.5, -0.0, float("inf"), 1 + 2j,
              "", "abc", "h\\u00e9\\u20ac\\U0001f600", "x" * 300, b"", b"\\x01\\xff", b"y" * 300, bytearray(b"ab"), (), (1,), (1, 2), (1, 2, 3), (1, 2, 3, 4),
              [], [1, "a"], {}, {"a": 1, 2: [3]}, {1}, frozenset([2]), [[]] * 3, list(range(1005)),
              datetime.datetime(2020, 1, 2, 3, 4, 5, 6), datetime.date(2020, 1, 2), datetime.timedelta(1, 2, 3), decimal.Decimal("1.50"),
              fractions.Fraction(1, 3), collections.OrderedDict([("a", 1)]), collections.deque([1, 2], 5), collections.Counter("aab"), range(3), slice(1, 2)]
    out = []
    for v in values:
        for p in range(6):
            b = pickle.dumps(v, p)
            w = pickle.loads(b)
            if repr(w) != repr(v) or type(w) is not type(v): out.append((p, v, w))
    for v in values[:-13]:
        out.append(pickle.dumps(v, 4)[:60].hex())
    for p in range(6): out.append(pickle.dumps(["a", 1, {"b": (1.5, None, True)}, 300, b"q", "a"], p).hex())
    return "\\n".join(map(str, out))
''',
    'pickle_objects': '''\
import pickle, io, copyreg, enum, collections, dataclasses
class Point:
    def __init__(self, x, y): self.x, self.y = x, y
    def __eq__(self, o): return (self.x, self.y) == (o.x, o.y)
class State:
    def __init__(self): self.a, self.secret = 1, 2
    def __getstate__(self): return {"a": self.a}
    def __setstate__(self, s): self.__dict__.update(s); self.restored = True
class Slots:
    __slots__ = ("p", "q")
class NewArgs(tuple):
    def __new__(cls, a, b): return super().__new__(cls, (a, b))
    def __getnewargs__(self): return tuple(self)
class Reduce:
    def __init__(self, n): self.n = n
    def __reduce__(self): return (Reduce, (self.n + 1,))
class MyList(list): pass
class MyDict(dict): pass
class Color(enum.Enum):
    RED = 1
    BLUE = 2
P = collections.namedtuple("P", "a b")
@dataclasses.dataclass
class D:
    a: int
    b: list = dataclasses.field(default_factory=list)
class Err(Exception): pass
class Outer:
    class Inner: pass
def func(): return 7
def rt(v, p=None): return pickle.loads(pickle.dumps(v, p))
def f():
    out = []
    for p in (0, 1, 2, 4, 5):
        pt = rt(Point(1, [2]), p)
        out.append((type(pt).__name__, pt == Point(1, [2])))
        out.append(rt(Reduce(1), p).n)
        out.append(rt(Color.BLUE, p) is Color.BLUE)
        out.append(rt(P(1, 2), p))
        out.append(rt(func, p) is func)
        out.append(rt(Point, p) is Point)
    s = rt(State()); out.append(vars(s))
    q = Slots(); q.p = 5
    q = rt(q); out.append((q.p, hasattr(q, "q")))
    out.append((rt(NewArgs(1, 2)), type(rt(NewArgs(1, 2))).__name__))
    m = MyList([1, 2]); m.tag = "t"; m = rt(m); out.append((type(m).__name__, list(m), m.tag))
    d = MyDict(a=1); d.tag = "u"; d = rt(d); out.append((type(d).__name__, dict(d), d.tag))
    out.append(rt(D(1, [2])))
    e = rt(Err("a", 3)); out.append((type(e).__name__, e.args))
    out.append(type(rt(ValueError("v"))).__name__)
    out.append(type(rt(Outer.Inner())).__qualname__)
    a = []; a.append(a); a = rt(a); out.append(a[0] is a)
    x = [1]; y = rt([x, x]); out.append(y[0] is y[1])
    pt = Point(1, None); pt.y = pt; pt = rt(pt); out.append(pt.y is pt)
    out.append([rt(t) is t for t in (int, len, list, dict, type(None), Ellipsis, NotImplemented)])
    for bad in (lambda: pickle.dumps(lambda: 1), lambda: pickle.loads(b""), lambda: pickle.dumps(1, 9),
                lambda: pickle.dumps(x for x in [1]), lambda: pickle.loads(b"\\x80\\x04cnomod\\nx\\n.")):
        try: bad()
        except Exception as e: out.append((type(e).__name__, str(e)[:35]))
    return "\\n".join(map(str, out))
''',
    'pickle_streams': '''\
import pickle, io, copyreg
class T:
    def __init__(self, v): self.v = v
class P(pickle.Pickler):
    def persistent_id(self, o): return ("T", o.v) if isinstance(o, T) else None
    def reducer_override(self, o): return (T, (99,)) if isinstance(o, C) else NotImplemented
class U(pickle.Unpickler):
    def persistent_load(self, pid): return T(pid[1] * 2)
class Safe(pickle.Unpickler):
    def find_class(self, module, name): raise pickle.UnpicklingError(f"no {module}.{name}")
class C: 
    def __init__(self, n): self.n = n
copyreg.pickle(C, lambda c: (C, (c.n * 10,)))
def f():
    b = io.BytesIO()
    pickle.dump([1, 2], b); pickle.dump("x", b, protocol=0)
    b.seek(0)
    out = [pickle.load(b), pickle.load(b)]
    try: pickle.load(b)
    except EOFError as e: out.append(str(e))
    b = io.BytesIO(); P(b, 4).dump([T(3), C(1)]); b.seek(0)
    r = U(b).load(); out += [r[0].v, r[1].v]
    try: Safe(io.BytesIO(pickle.dumps(C(1)))).load()
    except pickle.UnpicklingError as e: out.append(str(e))
    out.append(pickle.loads(pickle.dumps(C(2))).n)
    out += [pickle.HIGHEST_PROTOCOL, pickle.DEFAULT_PROTOCOL, issubclass(pickle.PicklingError, pickle.PickleError)]
    return repr(out)
''',
    'shelve_dumb': '''\
import shelve, dbm.dumb, tempfile, os, dbm
def f():
    out = []
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, "db")
        with dbm.dumb.open(p, "c") as db:
            db["a"] = b"1"; db[b"b"] = "two"; db["a"] = b"three"
            out += [sorted(db.keys()), db["a"], len(db), b"b" in db, db.get("zz")]
            del db["b"]
        with shelve.Shelf(dbm.dumb.open(os.path.join(d, "s"), "n"), writeback=True) as s:
            s["k"] = [1]; s["k"].append(2); s["o"] = {"x": (1, 2)}
        with shelve.Shelf(dbm.dumb.open(os.path.join(d, "s"))) as s:
            out += [s["k"], s["o"], sorted(s), "q" in s]
            try: s["q"]
            except KeyError as e: out.append(repr(e))
        out.append(sorted(os.listdir(d)))
    return repr(out)
''',
    'raw_unicode_escape': '''\
import codecs
def f():
    out = []
    for s in ("abc", "h\\u00e9\\u20ac\\U0001f600\\\\n\\n", "\\\\u0041", "\\\\", ""):
        out += [s.encode("raw-unicode-escape"), s.encode("raw_unicode_escape").decode("raw-unicode-escape")]
    for b in (b"\\\\u20ac\\\\U0001f600\\\\n\\xe9", b"\\\\\\\\u0041", b"\\\\\\\\\\\\u0041", b"\\\\x41"):
        out.append(b.decode("raw_unicode_escape"))
    for b in (b"\\\\u12", b"a\\\\U00110000", b"\\\\uzzzz"):
        try: b.decode("raw_unicode_escape")
        except UnicodeDecodeError as e: out.append(str(e))
        out.append(b.decode("raw_unicode_escape", "replace"))
        out.append(b.decode("raw_unicode_escape", "ignore"))
    out += [float(b"1.5"), float(bytearray(b" -2e3 ")), int(b"12"), int(b"0x1f", 0), complex("1+2j"), codecs.lookup("raw_unicode_escape").name]
    for bad in (lambda: float(b"x"), lambda: float(b""), lambda: int(b"q")):
        try: bad()
        except ValueError as e: out.append(str(e))
    return "\\n".join(map(repr, out))
''',
    'unicode_escape': '''\
import codecs
def f():
    out = []
    for s in ("abc", "h\\u00e9\\u20ac\\U0001f600\\\\n\\n\\t\\r\\x01\\x7f'\\"", "\\\\", ""):
        out += [s.encode("unicode-escape"), s.encode("unicode_escape").decode("unicode-escape") == s]
    for b in (b"a\\\\n\\\\t\\\\r\\\\\\\\\\\\'\\\\\\"\\\\a\\\\b\\\\f\\\\v", b"\\\\x41\\\\101\\\\7z\\\\u20ac\\\\U0001f600\\xe9", b"a\\\\\\nb", b"\\\\\\\\n"):
        out.append(b.decode("unicode_escape"))
    for b in (b"\\\\u12", b"a\\\\U00110000", b"\\\\x4", b"\\\\xzz", b"ab\\\\"):
        try: b.decode("unicode_escape")
        except UnicodeDecodeError as e: out.append(str(e))
        out.append(b.decode("unicode_escape", "replace"))
    out += [codecs.decode("a\\\\tb", "unicode_escape"), codecs.encode("\\n", "unicode_escape"), codecs.escape_decode(b"\\\\n")[0] if 0 else None]
    return "\\n".join(map(repr, out))
''',
    'bytes_paths': '''\
import os, os.path as P, posixpath, ntpath, tempfile
def f():
    out = []
    for m in (posixpath, ntpath):
        out += [m.join(b"a", b"b", b"c.d"), m.basename(b"a/b.c"), m.dirname(b"a/b"), m.split(b"x/y"), m.splitext(b"a.tar.gz"), m.isabs(b"/a"),
                m.normpath(b"a//b/../c"), m.commonprefix([b"abc", b"abd"]), m.normcase(b"A/b"), m.relpath(b"a/b", b"a"), m.commonpath([b"a/b", b"a/c"]), m.splitdrive(b"a/b")]
        for bad in (lambda: m.join(b"a", "b"), lambda: m.join("a", b"b")):
            try: bad()
            except TypeError as e: out.append(str(e))
    with tempfile.TemporaryDirectory() as d:
        b = os.fsencode(d); p = P.join(b, b"one")
        with open(p, "w") as h: h.write("hi")
        out += [P.exists(p), P.isfile(p), P.isdir(b), P.getsize(p), P.samefile(p, P.join(d, "one")), P.abspath(p) == p, P.islink(p), P.lexists(p)]
        os.rename(p, p + b"2"); out += [os.listdir(b), P.exists(p)]
        os.unlink(p + b"2"); out.append(os.listdir(b))
        try: os.remove(p)
        except FileNotFoundError as e: out.append(e.filename == p)
        os.mkdir(P.join(b, b"d")); os.rmdir(P.join(b, b"d")); out.append(os.listdir(d))
    return "\\n".join(map(repr, out))
''',
    'ellipsis_name': '''\
def f():
    return repr([Ellipsis, Ellipsis is ..., type(Ellipsis).__name__, [Ellipsis][0] == ..., __import__("builtins").Ellipsis is ..., (1+2j).real, (1+2j).imag, (1-2j).conjugate(), type(1j.imag).__name__])
''',
    'pattern_flags': '''\
import re
def f():
    out = []
    ps = [re.compile("a"), re.compile("a", re.I), re.compile("a", re.A), re.compile(b"a"), re.compile(b"a", re.I), re.compile("(?im)^a"), re.compile("(?x) a b"), re.compile("a", re.S | re.M), re.compile("(?a)\\\\w"), re.compile("(?u)\\\\w")]
    for p in ps:
        out.append((int(p.flags), repr(p), p == re.compile(p.pattern, p.flags), hash(p) == hash(re.compile(p.pattern, p.flags))))
    out.append((ps[5].findall("b\\nA\\na"), ps[6].findall("abab"), ps[8].findall("a\\u00e9"), ps[9].findall("a\\u00e9"), re.compile("a") == re.compile("a", re.I)))
    out.append((re.compile("a").__class__.__module__, repr(NotImplemented), str(NotImplemented)))
    return "\\n".join(map(str, out))
''',
    'pickle_types': '''\
import pickle, datetime as d, decimal, fractions, collections, uuid, ipaddress, re, copy
def f():
    tz = d.timezone(d.timedelta(hours=2), "X")
    out = []
    for v in (d.date(2024,1,2), d.time(3,4,5,6), d.timedelta(1,2,3), d.timezone.utc, tz, d.datetime(2024,1,2,0,4,5,6,tz), d.time(1,2,3,4,tz), decimal.Decimal("1.50"), fractions.Fraction(1,3),
              collections.Counter("aab"), collections.OrderedDict(a=1), collections.deque([1,2],3), collections.defaultdict(list,{1:[2]}), range(1,9,2), 1+2j, slice(1,2), uuid.UUID(int=5), re.compile("a+", re.I),
              ipaddress.ip_address("1.2.3.4"), bytearray(b"a\\0b"), b"a\\0b", frozenset([1]), Ellipsis, NotImplemented, ValueError("v"), len, 2**80, OSError(2, "x")):
        out.append([repr(pickle.loads(pickle.dumps(v, p))) == repr(v) for p in range(6)] + [repr(copy.deepcopy(v)) == repr(v), repr(v)])
    for v in (d.date(2024,1,2), d.timedelta(1,2,3), decimal.Decimal("1.50"), fractions.Fraction(1,3), collections.deque([1,2],3), range(1,9,2), re.compile("a+", re.I), Ellipsis, ValueError("v"), len):
        out.append(pickle.dumps(v, 4).hex())
    out.append(pickle.loads(b'\\x80\\x04\\x95*\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x8c\\x08datetime\\x94\\x8c\\x08datetime\\x94\\x93\\x94C\\n\\x07\\xe8\\x01\\x02\\x03\\x04\\x05\\x00\\x00\\x06\\x94\\x85\\x94R\\x94.'))
    return "\\n".join(map(str, out))
''',
    'surrogate_escape': '''\
def attempt(fn):
    try:
        return fn()
    except (UnicodeError, ValueError) as e:
        return (type(e).__name__, str(e))

def f():
    s = b'caf\\xe9 \\xff\\x80'.decode('ascii', 'surrogateescape')
    out = [len(s), ascii(s), repr(s), s.encode('ascii', 'surrogateescape'), s.encode('utf-8', 'surrogateescape')]
    out += [attempt(lambda: s.encode()), attempt(lambda: s.encode('ascii')), attempt(lambda: s.encode('latin-1'))]
    out += [ord(s[3]), chr(0xdce9) == s[3], s[3] == '\\udce9', s.replace('\\udce9', 'e')[:4], '\\udce9' in s, s.isprintable()]
    out += [s.encode('ascii', 'replace'), s.encode('ascii', 'backslashreplace'), s.encode('ascii', 'ignore'), s.encode('utf-8', 'replace')]
    t = 'é€'.encode()[:-1].decode('utf-8', 'surrogateescape')
    out += [ascii(t), t.encode('utf-8', 'surrogateescape')]
    out += ['\\ud800x'.encode('utf-8', 'surrogatepass'), b'\\xed\\xa0\\x80x'.decode('utf-8', 'surrogatepass') == '\\ud800x']
    out += [sorted(['\\ud800', 'a', '\\ue000', '\\U0001f600']) == ['a', '\\ud800', '\\ue000', '\\U0001f600'], '\\ud800' < '\\ue000']
    out += [attempt(lambda: '\\ud800'.encode('ascii', 'surrogateescape'))]
    return '\\n'.join(ascii(x) for x in out)
''',
    'email_mime': '''\
import email
from email.mime.multipart import MIMEMultipart
from email.mime.text import MIMEText
from email.mime.application import MIMEApplication
from email.mime.image import MIMEImage
from email.utils import formataddr
from email import encoders, policy
from email.mime.base import MIMEBase

def f():
    m = MIMEMultipart('mixed', boundary='==B==')
    m['Subject'] = 'Report für März'
    m['From'] = formataddr(('José', 'jose@example.com'))
    m['To'] = 'a@example.com, b@example.com'
    alt = MIMEMultipart('alternative', boundary='==A==')
    alt.attach(MIMEText('plain text\\nFrom here', 'plain'))
    alt.attach(MIMEText('<p>héllo</p>', 'html', 'utf-8'))
    m.attach(alt)
    part = MIMEApplication(bytes(range(40)), Name='data.bin')
    part.add_header('Content-Disposition', 'attachment', filename='dätä.bin')
    m.attach(part)
    m.attach(MIMEImage(b'\\x89PNG\\r\\n\\x1a\\n1234'))
    b = MIMEBase('application', 'octet-stream'); b.set_payload(b'abc'); encoders.encode_base64(b); m.attach(b)
    text = m.as_string()
    out = [text, m.as_bytes() == text.encode()]
    q = email.message_from_string(text)
    out += [q.is_multipart(), [p.get_content_type() for p in q.walk()], q.get_boundary(), len(q.get_payload())]
    out += [p.get_filename() for p in q.walk()]
    out += [p.get_payload(decode=True) for p in q.walk() if not p.is_multipart()]
    out += [q.as_string() == text, q['subject'], str(email.header.make_header(email.header.decode_header(q['subject'])))]
    r = email.message_from_bytes(text.encode(), policy=policy.default)
    out += [r['subject'], r['to'].addresses, r['from'].addresses[0].display_name, [a.get_filename() for a in r.iter_attachments()]]
    out += [r.get_body(('html',)).get_content(), r.get_body(('plain',)).get_content()]
    return '\\n'.join(x if type(x) is str else repr(x) for x in out)
''',
    'email_modern': '''\
import email, email.policy, datetime
from email.message import EmailMessage
from email.headerregistry import Address, Group
from email.generator import Generator, BytesGenerator, DecodedGenerator
from email.parser import BytesParser, FeedParser
from email.iterators import _structure, body_line_iterator
import io

def attempt(fn):
    try:
        return fn()
    except Exception as e:
        return (type(e).__name__, str(e))

def f():
    m = EmailMessage()
    m['Subject'] = 'A long subject line that has to be folded because it is longer than seventy-eight characters: ünïcode'
    m['From'] = Address('Zoë Example', 'zoe', 'example.com')
    m['To'] = [Address('Bob', 'bob', 'example.org'), Group('team', (Address('', 'x', 'y.z'),))]
    m['Date'] = datetime.datetime(2024, 5, 6, 7, 8, 9, tzinfo=datetime.timezone.utc)
    m.set_content('Hello\\n\\nWörld\\n')
    m.add_alternative('<b>Hello</b>', subtype='html')
    m.add_attachment(b'\\x00\\x01\\x02', maintype='application', subtype='zip', filename='a.zip')
    m.add_attachment('text file', filename='note.txt')
    m.set_boundary('OUT')
    next(m.iter_parts()).set_boundary('IN')
    text = m.as_string()
    out = [text, m['to'].addresses, m['to'].groups, m['date'].datetime, m['from'].addresses[0].addr_spec]
    s = io.StringIO(); _structure(m, s); out.append(s.getvalue())
    out += [[p.get_content() for p in m.iter_attachments()], m.get_body().get_content_type(), m.is_attachment()]
    b = io.BytesIO(); BytesGenerator(b, policy=email.policy.SMTP).flatten(m); out.append(b.getvalue()[:200])
    r = BytesParser(policy=email.policy.default).parsebytes(b.getvalue())
    out += [r['subject'] == m['subject'], r['to'], [p.get_content_type() for p in r.walk()], list(body_line_iterator(r))]
    fp = FeedParser()
    for piece in ('Subject: x', 'y\\nContent-Type: multipart/mixed; bound', 'ary=q\\n\\n--q\\n\\none\\n--q\\n\\ntwo\\n'): fp.feed(piece)
    g = fp.close()
    out += [g['subject'], [p.get_payload() for p in g.get_payload()], g.defects, g.preamble]
    raw = b'Subject: caf\\xe9\\nContent-Type: text/plain; charset=latin-1\\nContent-Transfer-Encoding: 8bit\\n\\nol\\xe9\\n'
    e = email.message_from_bytes(raw)
    out += [e.get_payload(), e.get_payload(decode=True), e.as_bytes() == raw, str(e['subject']), e.as_string()]
    d = email.message_from_bytes(raw, policy=email.policy.default)
    out += [d.get_content(), ascii(d['subject']), d['subject'].defects]
    for h in ('foo <a@b', '"a b" <c@d.e>, , x@y', 'undisclosed-recipients:;', 'a@b (comment)'):
        k = EmailMessage(); k['To'] = h; out += [k['to'], k['to'].addresses, k['to'].defects, k.as_string()]
    k = EmailMessage(); k['Content-Type'] = 'text/plain; charset="utf-8"; format=flowed'; k['MIME-Version'] = '1.0'
    out += [k['content-type'].params, k['content-type'].maintype, k['mime-version'].major, k.get_param('format')]
    out += [attempt(lambda: m.__setitem__('Subject', 'x')), attempt(lambda: m.__setitem__('X', 'a\\nb')), attempt(lambda: m.set_content(3)), attempt(lambda: Address(addr_spec='a b'))]
    m.replace_header('Subject', 'short'); del m['date']; out += [m['subject'], m['date'], m.keys(), len(m), 'to' in m]
    return '\\n'.join(x if type(x) is str else repr(x) for x in out)
''',
    'nul_text': '''\
import json, io, re, struct
def attempt(fn):
    try:
        return fn()
    except Exception as e:
        return (type(e).__name__, str(e))

def f():
    s = 'a\\0b\\x00\\u0000é'
    out = [len(s), s, s.split('\\0'), s.count('\\0'), s.find('\\0'), s.index('b'), '\\0' in s, s.replace('\\0', '-'), s[1] == chr(0), ord(s[1])]
    out += [s.encode(), s.encode('latin-1'), s.encode('utf-16-le'), b'x\\0y'.decode(), b'\\0\\xe9'.decode('latin-1'), b'a\\0'.decode('ascii'), b'a\\0b\\0'.decode('utf-16-le')]
    out += [json.dumps(s), json.loads('"\\\\u0000x"'), 'a\\0'.isascii(), '\\0'.isprintable(), '\\0'.isspace(), 'x\\0 '.strip(), 'x\\0'.strip('\\0'), 'x\\0'.rstrip('\\0x')]
    out += [sorted(['a\\x01', 'a\\0', 'a', 'b', 'a\\0c']), 'a' < 'a\\0' < 'a\\x01', max('\\0', 'a'), {'\\0': 1}['\\0'], len({chr(0), '\\0', ''})]
    out += [f'{s!r}', f'{1:\\0>3}', '%c' % 0, '{:c}'.format(0), '%s|' % '\\0', 'a' 'b\\0', f'\\0{1}', s.translate({0: 'N'}), s.upper(), s.partition('\\0')]
    out += [re.split('\\0', s), re.findall(r'[\\x00-\\x1f]', 'a\\0\\x01\\x1f '), re.sub(r'\\0', '_', s), re.sub('[^\\0]', '.', s), re.search('\\x00-', 'a-\\0-').span(), re.findall('[\\0-b]+', s)]
    out += [re.findall(rb'[\\x00-\\x02]', b'\\0\\1\\2\\3'), re.findall(b'\\0-?', b'\\0-\\0'), re.sub(rb'\\x00+', b'', b'a\\0\\0b'), re.findall('[\\ud800-\\udfff]', 'a\\udc80b'), re.findall('[\\x80-\\uffff]', 'a\\udc80é😀'), re.findall('[\\U00010000-\\U0010ffff]', 'a\\udc80😀')]
    out += [re.sub('b', r'\\0', 'abc'), re.escape('\\0'), re.findall(r'[^\\u0000-\\u007f]', s), re.findall(r'\\u0000|\\u2028', 'x\\0y')]
    b = io.StringIO(); b.write('ab'); b.seek(4); b.write('c'); out += [b.getvalue(), 'x\\0y\\n'.splitlines(), s.title(), '\\0'.join('abc'), 'a\\0' * 2, s[::-1]]
    out += [attempt(lambda: open('a\\0b')), attempt(lambda: int('\\0')), 'cd'.encode() + '\\0'.encode(), b'\\0'.decode('utf-8', 'surrogateescape'), str(b'\\0', 'ascii')]
    return '\\n'.join(ascii(x) for x in out)
''',
    'wide_text': '''\
import io, os.path, pathlib, re

def f():
    n = 7
    s = '😀 naïve\\n😀b\\n'
    out = [f'é{n:>4}|😀{n:\\u00e9^5}|{n = }|é{n=:>{n}}|', io.StringIO(s).readline(), list(io.StringIO(s, newline=''))]
    b = io.StringIO('😀😀\\r\\nx', newline='\\r\\n')
    out += [b.readline(), b.read(), os.path.split('😀😀/b😀.txt'), os.path.splitext('😀😀.a😀.txt'), os.path.join('😀', 'b') == '😀' + os.sep + 'b']
    p = pathlib.PurePosixPath('/x😀/😀😀.tar.gz')
    out += [p.stem, p.suffix, p.parent.name, p.with_suffix('.z').name, s.splitlines(), s.split(), s.find('b'), s.partition('naïve')]
    out += [re.search('b', s).span(), re.sub('n', '😀', s), s.rfind('😀'), s.index('😀', 1), s.expandtabs(), s.title(), s.center(20, '😀')]
    try:
        {}['😀 key']
    except KeyError as e:
        out.append(str(e))
    try:
        int('😀 1')
    except ValueError as e:
        out.append(str(e))
    return '\\n'.join(ascii(x) for x in out)
''',
    'wide_split': '''\
def f():
    s = 'a😀b😀😀c-d-\\\\Ee'
    out = [s.split('😀'), s.rsplit('😀', 1), s.count('😀'), s.rfind('😀'), s.find('😀', 3), s.replace('😀', 'é'), s.split('-'), s.rfind('-'), s.split('\\\\E'), s.rindex('e'), s.rpartition('😀')]
    return '\\n'.join(ascii(x) for x in out)
''',
    'nul_paths': '''\
import os, os.path, pathlib

def f():
    name = 'a\\0b'
    out = [os.path.exists(name), os.path.isfile(name), os.path.isdir(name), os.path.islink(name), pathlib.Path(name).exists()]
    for call in (open, os.stat, os.listdir, os.remove, os.mkdir):
        try:
            call(name)
            out.append('no error')
        except ValueError as e:
            out.append('embedded null character' in str(e))
    return repr(out)
''',
    'int_messages': '''\
def f():
    out = []
    for text, base in (("it's", 10), ('é\\n', 10), ('', 10), ('😀', 16), ('9', 8), ('2', 2), ('z"', 7), ('\\\\', 10)):
        try:
            int(text, base)
        except ValueError as e:
            out.append(str(e))
    return ascii(out)
''',
    'unittest_run': '''\
import io
import unittest


class Base(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.log = ['class']

    def setUp(self):
        self.log.append('setUp')
        self.addCleanup(self.log.append, 'cleanup')

    def tearDown(self):
        self.log.append('tearDown')


class Good(Base):
    def test_equal(self):
        self.assertEqual(1 + 1, 2)
        self.assertNotEqual('a', 'b')
        self.assertTrue([1])
        self.assertFalse([])
        self.assertIs(None, None)
        self.assertIsNone(None)
        self.assertIn(1, [1, 2])
        self.assertIsInstance('a', str)
        self.assertAlmostEqual(0.1 + 0.2, 0.3)
        self.assertGreater(2, 1)
        self.assertLessEqual(1, 1)
        self.assertRegex('hello', 'l+')
        self.assertCountEqual([1, 2, 2], [2, 1, 2])

    def test_raises(self):
        with self.assertRaises(ValueError) as cm:
            int('x')
        self.assertIn('invalid literal', str(cm.exception))
        with self.assertRaisesRegex(KeyError, 'ke.'):
            {}['key']
        self.assertRaises(ZeroDivisionError, lambda: 1 / 0)

    def test_subtests(self):
        for i in range(3):
            with self.subTest(i=i):
                self.assertLess(i, 3)

    @unittest.skip('not now')
    def test_skipped(self):
        self.fail('never')


class Bad(Base):
    def test_list(self):
        self.assertEqual([1, 2, 3], [1, 2, 4])

    def test_text(self):
        self.assertEqual('a\\nb\\n', 'a\\nc\\n')

    def test_dict(self):
        self.assertEqual({'a': 1}, {'a': 2}, 'my message')

    def test_error(self):
        raise RuntimeError('broken')

    @unittest.expectedFailure
    def test_expected(self):
        self.assertTrue(False)

    def test_sub(self):
        for i in range(3):
            with self.subTest('part', i=i):
                self.assertEqual(i, 1)


def run(cls):
    suite = unittest.defaultTestLoader.loadTestsFromTestCase(cls)
    result = unittest.TestResult()
    suite.run(result)
    lines = [f'{result.testsRun} {result.wasSuccessful()} {len(result.skipped)} {len(result.expectedFailures)}']
    for test, text in result.failures + result.errors:
        lines.append(f'{test}: {text.splitlines()[-1]}')
        lines.append(next((x for x in text.splitlines() if 'Error' in x), ''))
    return lines


def f():
    out = run(Good) + run(Bad) + [str(Good.log), str(Bad.log[:4])]
    out.append(str(unittest.defaultTestLoader.getTestCaseNames(Good)))
    out.append(Good('test_equal').id())
    stream = io.StringIO()
    result = unittest.TextTestRunner(stream=stream, verbosity=2).run(unittest.TestSuite([Good('test_equal'), Good('test_skipped')]))
    text = stream.getvalue().splitlines()
    out += [line for line in text if 'Ran' not in line]
    out.append(repr(result))
    return '\\n'.join(out)
''',
    'unittest_async': '''\
import unittest


class T(unittest.IsolatedAsyncioTestCase):
    log = []

    async def asyncSetUp(self):
        self.log.append('up')

    async def test_a(self):
        async def g():
            return 3
        self.assertEqual(await g(), 3)

    async def test_b(self):
        self.assertEqual(1, 2)

    async def asyncTearDown(self):
        self.log.append('down')


def f():
    r = unittest.TestResult()
    unittest.defaultTestLoader.loadTestsFromTestCase(T).run(r)
    return f'{r.testsRun} {len(r.failures)} {len(r.errors)} {T.log}'
''',
    'socket_server': '''\
import http.client
import http.server
import socket
import socketserver
import threading


class Upper(socketserver.StreamRequestHandler):
    def handle(self):
        line = self.rfile.readline()
        self.wfile.write(line.upper())


class Handler(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        body = ('path ' + self.path + ' ' + self.headers.get('X-Test', '-')).encode()
        self.send_response(200)
        self.send_header('Content-Type', 'text/plain')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_POST(self):
        data = self.rfile.read(int(self.headers['Content-Length']))
        self.send_response(201, 'Made')
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        self.wfile.write(data[::-1])

    def log_message(self, *args):
        pass


def serve(server):
    t = threading.Thread(target=server.handle_request)
    t.start()
    return t


def f():
    out = []
    with socketserver.TCPServer(('127.0.0.1', 0), Upper) as server:
        t = serve(server)
        with socket.create_connection(server.server_address) as s:
            s.sendall(b'hello\\n')
            out.append(s.makefile('rb').readline())
        t.join()
    with http.server.HTTPServer(('127.0.0.1', 0), Handler) as server:
        for method, path, body in (('GET', '/a?b=1', None), ('POST', '/p', b'abc'), ('DELETE', '/', None)):
            t = serve(server)
            c = http.client.HTTPConnection('127.0.0.1', server.server_address[1])
            c.request(method, path, body=body, headers={'X-Test': 'yes'})
            r = c.getresponse()
            data = r.read()
            out.append((r.status, r.reason, r.getheader('Content-Type'), data if r.status < 300 else len(data) > 0))
            c.close()
            t.join()
    return '\\n'.join(str(x) for x in out)
''',
    'smtp_client': '''\
import smtplib
from email.message import EmailMessage


class Peer:
    """A socket whose other side answers every line at once."""

    def __init__(self):
        self.seen = []
        self.answers = [b'220 test\\r\\n']
        self.data = False

    def sendall(self, data):
        for line in data.decode().split('\\r\\n')[:-1]:
            self.seen.append(line if not line.startswith('ehlo') else 'ehlo')
            word = line.split(' ')[0].upper()
            if self.data:
                if line == '.':
                    self.data = False
                    self.answers.append(b'250 queued\\r\\n')
            elif word == 'EHLO':
                self.answers += [b'250-test\\r\\n', b'250-SIZE 1000000\\r\\n', b'250 AUTH PLAIN\\r\\n']
            elif word == 'DATA':
                self.data = True
                self.answers.append(b'354 go\\r\\n')
            else:
                codes = {'AUTH': b'235 ok\\r\\n', 'QUIT': b'221 bye\\r\\n'}
                self.answers.append(codes.get(word, b'550 no\\r\\n' if 'bad' in line else b'250 ok\\r\\n'))

    def makefile(self, mode):
        return self

    def readline(self, limit=-1):
        return self.answers.pop(0)

    def close(self):
        self.seen.append('closed')


class Client(smtplib.SMTP):
    def _get_socket(self, host, port, timeout):
        self.peer = Peer()
        return self.peer


def f():
    msg = EmailMessage()
    msg['Subject'] = 'Hello'
    msg['From'] = 'a@example.com'
    msg['To'] = 'b@example.com, bad@example.com'
    msg.set_content('line one\\n.dot\\n')
    with Client('mail.example.com', 25, local_hostname='here') as c:
        c.login('user', 'secret')
        refused = c.send_message(msg)
        peer = c.peer
    out = peer.seen + [str(refused)]
    try:
        with Client('mail.example.com', 25, local_hostname='here') as c:
            c.sendmail('a@example.com', ['bad@example.com'], 'x')
    except smtplib.SMTPRecipientsRefused as e:
        out.append(str(e.recipients))
    return '\\n'.join(out)
''',
    'zone_info': '''\
from datetime import datetime, timedelta, timezone
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError
import pickle


def f():
    ny = ZoneInfo('America/New_York')
    out = []
    for d in (datetime(2024, 1, 15, 12, tzinfo=ny), datetime(2024, 7, 15, 12, tzinfo=ny),
              datetime(2024, 11, 3, 1, 30, tzinfo=ny), datetime(2024, 11, 3, 1, 30, fold=1, tzinfo=ny),
              datetime(2024, 3, 10, 2, 30, tzinfo=ny), datetime(2060, 7, 1, tzinfo=ny), datetime(1900, 1, 1, tzinfo=ny)):
        out.append((str(d), d.tzname(), d.utcoffset(), d.dst()))
    u = datetime(2024, 7, 1, 12, tzinfo=timezone.utc)
    for name in ('Asia/Kolkata', 'Europe/London', 'Australia/Lord_Howe', 'UTC', 'Asia/Kuala_Lumpur'):
        out.append((name, str(u.astimezone(ZoneInfo(name)))))
    out += [str(ny), repr(ny), ny.key, ZoneInfo('America/New_York') is ny, pickle.loads(pickle.dumps(ny)) is ny]
    out.append(str(datetime(2024, 11, 2, 12, tzinfo=ny) + timedelta(days=1)))
    try:
        ZoneInfo('Nowhere/Land')
    except ZoneInfoNotFoundError as e:
        out.append(str(e))
    try:
        ZoneInfo('../x')
    except ValueError as e:
        out.append('value')
    return '\\n'.join(str(x) for x in out)
''',
    'complex_math': '''\
import cmath


def f():
    out = []
    points = [0j, 1 + 2j, -1.5 + 0.5j, 3 - 4j, -2 + 0j, complex(-2, -0.0), 0.5j, 1e-8 + 1e-8j]
    names = ['sqrt', 'exp', 'sin', 'cos', 'tan', 'sinh', 'cosh', 'tanh', 'asin', 'acos', 'atan', 'asinh', 'acosh', 'atanh', 'phase']
    for name in names:
        row = []
        for z in points:
            r = complex(getattr(cmath, name)(z))
            row.append(f'{r.real + 0.0:.9g},{r.imag + 0.0:.9g}')
        out.append(name + ' ' + ' '.join(row))
    out += [cmath.log(1 + 1j), cmath.log(8, 2), cmath.log10(100), cmath.polar(3 + 4j)[0], cmath.rect(2, 0), cmath.pi, cmath.e, cmath.tau]
    out += [cmath.isnan(complex('nan')), cmath.isinf(complex(1, float('inf'))), cmath.isfinite(1j), cmath.infj, cmath.nanj]
    out += [cmath.isclose(1 + 1j, 1 + 1.0000000001j), cmath.isclose(1, 2, abs_tol=2)]
    for bad in (lambda: cmath.log(0), lambda: cmath.sqrt('a'), lambda: cmath.exp(1000), lambda: cmath.atanh(1)):
        try:
            out.append(bad())
        except Exception as e:
            out.append((type(e).__name__, str(e)))
    return '\\n'.join(str(x) for x in out)
''',
    'math_errors': '''\
import math


def f():
    inf, nan = math.inf, math.nan
    one = ['sqrt', 'exp', 'exp2', 'expm1', 'log', 'log2', 'log10', 'log1p', 'sin', 'cos', 'tan', 'asin', 'acos', 'atan', 'sinh',
           'cosh', 'tanh', 'asinh', 'acosh', 'atanh', 'gamma', 'lgamma', 'cbrt', 'erf', 'erfc', 'fabs', 'ceil', 'floor', 'trunc',
           'degrees', 'radians', 'modf', 'frexp', 'ulp', 'isqrt', 'factorial']
    points = [0, 0.0, -1, -1.0, 1.0, 1.5, -2.5, 1000, 1e308, inf, -inf, nan]
    out = []

    def attempt(label, call):
        try:
            v = call()
            v = 'finite' if isinstance(v, float) and math.isfinite(v) else repr(v)[:30]
        except (ValueError, ArithmeticError, TypeError) as e:
            v = type(e).__name__ + ': ' + str(e)
        out.append(f'{label} {v}')
    for name in one:
        for p in points:
            if name == 'factorial' and p == 1000:
                continue
            attempt(f'{name}({p!r})', lambda: getattr(math, name)(p))
    for name in ('pow', 'fmod', 'atan2', 'hypot', 'copysign', 'remainder', 'log', 'nextafter', 'ldexp', 'comb', 'perm'):
        for a, b in ((0.0, -1.0), (-1.0, 0.5), (10.0, 400.0), (inf, 2.0), (2.0, inf), (1.0, 0.0), (nan, 1.0), (1.0, nan), (2.0, 1.0), (0.0, 0.0), (1.0, 5000), (-1, 2), (3, -1)):
            attempt(f'{name}({a!r}, {b!r})', lambda: getattr(math, name)(a, b))
    attempt('log text', lambda: math.log('a'))
    attempt('log big', lambda: math.log(10 ** 400))
    attempt('log big negative', lambda: math.log(-10 ** 400))
    attempt('sqrt big', lambda: math.sqrt(10 ** 400))
    return '\\n'.join(out)
''',
    'datetime_fold': '''\
import copy
import pickle
from datetime import date, datetime, time, timedelta, timezone, tzinfo


class Autumn(tzinfo):
    """One hour is repeated from 01:00 to 02:00 on 3 November 2024."""

    def utcoffset(self, dt):
        return timedelta(hours=-5) + self.dst(dt)

    def dst(self, dt):
        if dt is None:
            return timedelta(0)
        naive = dt.replace(tzinfo=None, fold=0)
        start = datetime(2024, 11, 3, 1)
        if naive < start or (naive < start + timedelta(hours=1) and not dt.fold):
            return timedelta(hours=1)
        return timedelta(0)

    def tzname(self, dt):
        return 'EDT' if self.dst(dt) else 'EST'

    def __repr__(self):
        return 'Autumn()'


def f():
    out = []
    zone = Autumn()
    a = datetime(2024, 11, 3, 1, 30, tzinfo=zone)
    b = a.replace(fold=1)
    out += [a, b, a.fold, b.fold, a.tzname(), b.tzname(), repr(a), repr(b)]
    out += [a == b, b - a, hash(a) == hash(b), a.astimezone(timezone.utc), b.astimezone(timezone.utc)]
    out += [b.timestamp() - a.timestamp(), a == a.astimezone(timezone.utc), b == b.astimezone(timezone.utc)]
    early = datetime(2024, 11, 2, 12, tzinfo=zone)
    late = datetime(2024, 11, 4, 12, tzinfo=zone)
    out += [late - early, late.astimezone(timezone.utc) - early.astimezone(timezone.utc), early < late]
    out += [early == early.astimezone(timezone.utc), (early + timedelta(days=2)).tzname()]
    t = time(1, 30, fold=1)
    out += [repr(t), t.fold, t.replace(hour=2).fold, t.replace(fold=0).fold, repr(t.replace(minute=5, fold=1)), t == time(1, 30)]
    out += [datetime.combine(date(2024, 11, 3), t, zone).tzname(), b.time().fold, b.timetz().fold, b.date()]
    out += [(b + timedelta(0)).fold, b.replace(minute=5).fold, str(b), b.isoformat(), time().fold, datetime.min.fold]
    out += [pickle.loads(pickle.dumps(datetime(2024, 11, 3, 1, fold=1))).fold, copy.copy(t).fold, copy.deepcopy(b.replace(tzinfo=None)).fold]
    out += [pickle.loads(pickle.dumps(t, 2)).fold, datetime(2024, 11, 3, 1, fold=1).__reduce_ex__(4)[1], t.__reduce_ex__(4)[1]]
    for bad in (2, -1):
        for call in (lambda: time(fold=bad), lambda: datetime(2024, 1, 1, fold=bad), lambda: a.replace(fold=bad)):
            try:
                call()
            except ValueError as e:
                out.append(str(e))
    return '\\n'.join(str(x) for x in out)
''',
    'traceback_exception': '''\
import traceback


def f():
    out = []
    try:
        try:
            {}['k']
        except KeyError as e:
            raise ValueError('bad\\nthing') from e
    except ValueError as e:
        exc = e
    exc.add_note('a note')
    t = traceback.TracebackException(type(exc), exc, exc.__traceback__, compact=True)
    out += [t.exc_type, t.exc_type_str, str(t), t.__suppress_context__, t.__notes__, str(t.__cause__), len(traceback.TracebackException(ValueError, ValueError(1), None).stack)]
    out += list(traceback.TracebackException(ValueError, ValueError(1), None).format())
    out += list(t.format_exception_only())
    out += [x for x in t.format() if '  File' not in x and 'Traceback' not in x]
    out += [x for x in t.format(chain=False) if '  File' not in x]
    u = traceback.TracebackException.from_exception(exc)
    out += [u == u, u != u, u == 1]
    try:
        try:
            1 / 0
        except ZeroDivisionError:
            [][1]
    except IndexError as e:
        v = traceback.TracebackException.from_exception(e)
    out += [str(v.__context__), v.__cause__]
    lines = ''.join(v.format()).splitlines()
    out += [x for x in lines if 'Error' in x or 'During' in x]
    return '\\n'.join(str(x) for x in out)
''',
    'name_lookup': '''\
import socket


def f():
    name, aliases, addresses = socket.gethostbyaddr('127.0.0.1')
    host, port = socket.getnameinfo(('127.0.0.1', 80), socket.NI_NUMERICHOST | socket.NI_NUMERICSERV)
    out = [bool(name), type(aliases).__name__, addresses, bool(socket.getfqdn('127.0.0.1')), host, port]
    out.append(socket.getfqdn('no.such.host.invalid'))
    try:
        socket.gethostbyaddr('no.such.host.invalid')
    except OSError as e:
        out.append(type(e).__name__)
    return str(out)
''',
    'raise_from_none': '''\
class MyError(Exception):
    pass


def attempt(kind):
    try:
        try:
            raise KeyError('first')
        except KeyError as e:
            if kind == 'none':
                raise ValueError('second') from None
            if kind == 'none class':
                raise MyError('second') from None
            if kind == 'cause':
                raise MyError('second') from e
            if kind == 'cause variable':
                missing = None
                raise ValueError('second') from missing
            if kind == 'class':
                raise MyError
            raise ValueError('second')
    except Exception as e:
        return [kind, e.__suppress_context__, repr(e.__cause__), repr(e.__context__)]


def f():
    out = [attempt(k) for k in ('none', 'none class', 'cause', 'cause variable', 'class', 'plain')]
    for e in (ValueError(1), MyError(1)):
        out.append(e.__suppress_context__)
        e.__cause__ = KeyError(2)
        out.append(e.__suppress_context__)
        e.__suppress_context__ = False
        out += [e.__suppress_context__, e.__dict__]
    return '\\n'.join(str(x) for x in out)
''',
    'global_only': '''\
def set_it(value):
    global chosen
    chosen = value


def read():
    try:
        return chosen
    except NameError as e:
        return str(e)


def f():
    before = read()
    set_it(3)
    return f'{before} {read()} {chosen + 1}'
''',
    'traceback_group': '''\
import traceback


def f():
    try:
        raise ExceptionGroup('all', [ValueError('one'), ExceptionGroup('in', [KeyError('two'), OSError(1, 'x')])])
    except ExceptionGroup as e:
        g = e
    def lines(text):
        return [x for x in ''.join(text).splitlines() if '  File' not in x and '    ' not in x[4:] and '^' not in x]
    out = lines(traceback.format_exception(g))
    out += lines(traceback.TracebackException.from_exception(g).format())
    out += list(traceback.TracebackException.from_exception(g).format_exception_only(show_group=True))
    return '\\n'.join(out)
''',
    'dataclass_field_table': '''\
import dataclasses
from dataclasses import dataclass, field


@dataclass
class Base:
    a: int
    b: list = field(default_factory=list)

    def names(self):
        return [name for name in self.__dataclass_fields__]


@dataclass
class Child(Base):
    c: str = field(default='x', metadata={'k': 1})

    def __post_init__(self):
        self.seen = {k: v.name for k, v in self.__dataclass_fields__.items()}


@dataclass(frozen=True)
class Section:
    one: str = 'i'

    def __post_init__(self):
        object.__setattr__(self, 'text', ','.join(self.__dataclass_fields__))


@dataclass(frozen=True)
class Theme:
    section: Section = field(default_factory=Section)


def f():
    out = [hasattr(Base, 'b'), hasattr(Child, 'c'), hasattr(Base, 'a'), Base(1).names(), Child(1).seen]
    out += [Child.__dataclass_fields__['c'].metadata['k'], Theme().section.text, hasattr(Theme, 'section')]
    out += [dataclasses.fields(Child)[2] is Child.__dataclass_fields__['c'], sorted(Base.__dataclass_fields__)]
    try:
        Base.b
    except AttributeError as e:
        out.append(str(e))
    return '\\n'.join(str(x) for x in out)
''',
    'method_pickle': '''\
import copy
import pickle
import collections


class A:
    @classmethod
    def make(cls, x):
        return cls(x)

    def __init__(self, x):
        self.x = x

    def get(self):
        return self.x

    def __reduce__(self):
        return self.__class__.make, (self.x,)


def f():
    a = A(3)
    r = A.make.__reduce_ex__(4)
    out = [r[0] is getattr, r[1][0] is A, r[1][1], a.get.__reduce__()[1][1]]
    out += [copy.copy(a).x, copy.deepcopy(a).x, copy.deepcopy(a.get)()]
    out += [collections.OrderedDict.fromkeys("ab")]
    return str(out)
''',
    'exception_dict': '''\
class Mine(Exception):
    pass


def f():
    out = []
    for cls in (ValueError, Mine):
        e = cls(1)
        out += [e.__dict__, vars(e)]
        e.code = 5
        e.add_note('n')
        out += [e.__dict__, 'code' in vars(e), e.__reduce__()[2]]
        try:
            raise e from KeyError(2)
        except Exception as got:
            out += [got.__dict__, got.__reduce__()[2]]
    return '\\n'.join(str(x) for x in out)
''',
    'bisect_key': '''\
import bisect


class Item:
    def __init__(self, k):
        self.k = k

    def __repr__(self):
        return f'I{self.k}'


def f():
    xs = [Item(1), Item(3), Item(3), Item(7)]
    key = lambda i: i.k
    out = [bisect.bisect(xs, 3, key=key), bisect.bisect_left(xs, 3, key=key), bisect.bisect_right([1, 2], 2, lo=1)]
    bisect.insort(xs, Item(3), key=key)
    bisect.insort_left(xs, Item(0), key=key)
    bisect.insort_right(xs, Item(9), key=key)
    out.append(xs)
    for call in (lambda: bisect.bisect([1], 1, -1), lambda: bisect.insort_left([1], 1, lo=-2)):
        try:
            call()
        except ValueError as e:
            out.append(str(e))
    return str(out)
''',
    'iterator_types': '''\
def f():
    out = []
    for x in ([1], (1,), 'a', b'a', {1}, {1: 2}, {1: 2}.keys(), {1: 2}.values(), {1: 2}.items(), range(3), bytearray(b'a')):
        out.append(type(iter(x)).__name__)
    out.append(type(iter(int, 1)).__name__)
    out += [type(map(str, [])).__name__, type(filter(None, [])).__name__, type(zip()).__name__]
    out += [type(enumerate([])).__name__, type(reversed([1])).__name__, type((i for i in [])).__name__]
    it = iter([1, 2])
    out += [iter(it) is it, repr(it).split(' at ')[0], repr(iter(range(2))).split(' at ')[0]]
    try:
        len(iter([1]))
    except TypeError as e:
        out.append(str(e))
    return ' '.join(str(x) for x in out)
''',
    'dataclass_initvar': '''\
import dataclasses
from dataclasses import dataclass, field, InitVar
import typing


@dataclass
class Box:
    w: int
    scale: InitVar[int]
    unit: InitVar[str] = 'cm'
    area: int = field(init=False)
    kind: typing.ClassVar[str] = 'box'

    def __post_init__(self, scale, unit):
        self.area = self.w * scale
        self.label = unit


@dataclass
class Big(Box):
    extra: dataclasses.InitVar = None

    def __post_init__(self, scale, unit, extra):
        super().__post_init__(scale, unit)
        self.more = extra


def f():
    b = Box(2, 3)
    out = [b, b.label, [x.name for x in dataclasses.fields(Box)], dataclasses.asdict(b), b == Box(2, 3, 'mm')]
    out += [hasattr(b, 'scale'), b.unit, Big(1, 2, 'q', extra=5).more, [n for n in Box.__dataclass_fields__ if n != 'kind']]
    for call in (lambda: dataclasses.replace(b, w=3), lambda: Box(1)):
        try:
            call()
        except (TypeError, ValueError) as e:
            out.append(str(e))
    out.append(dataclasses.replace(b, w=5, scale=2))
    return '\\n'.join(str(x) for x in out)
''',
    'generic_syntax': '''\
import typing


class Stack[T]:
    def __init__(self) -> None:
        self.items: list[T] = []

    def push(self, x: T) -> 'Stack[T]':
        self.items.append(x)
        return self


class Named[K, V: int](dict[K, V]):
    pass


class Sub(Stack[int]):
    pass


def first[T](xs: list[T]) -> T:
    return xs[0]


def deco[**P, R](fn: typing.Callable[P, R]) -> typing.Callable[P, R]:
    return fn


type Pair[A] = tuple[A, A]
type Num = int | float


@deco
def add(a, b):
    return a + b


def f():
    s = Stack[int]().push(3)
    out = [s.items, first([4, 5]), add(1, 2), Num.__name__, str(Num), str(Num.__value__), Pair.__name__]
    out += [[t.__name__ for t in Stack.__type_params__], [str(t) for t in first.__type_params__]]
    out += [Sub().push(1).items, Named(a=1), str(Stack[int]), issubclass(Stack, typing.Generic)]
    out += [isinstance(Num, typing.TypeAliasType), [str(t) for t in Pair.__type_params__], str(Pair[int])]
    out += [str(deco.__type_params__), Named.__type_params__[1].__bound__.__name__]
    return '\\n'.join(str(x) for x in out)
''',
    'hash_blake2': '''\
import hashlib
import hmac


def f():
    out = []
    data = bytes(range(256)) * 3
    for name in ('blake2b', 'blake2s', 'sha3_224', 'sha3_256', 'sha3_384', 'sha3_512'):
        h = hashlib.new(name)
        out += [name, h.hexdigest(), h.digest_size, h.block_size, h.name]
        for n in (1, 64, 71, 72, 128, 129, 136, 768):
            out.append(getattr(hashlib, name)(data[:n]).hexdigest())
        h.update(b'ab')
        g = h.copy()
        h.update(b'c')
        out += [h.hexdigest(), g.hexdigest()]
    for name in ('shake_128', 'shake_256'):
        h = hashlib.new(name, b'abc')
        out += [h.hexdigest(20), h.digest(200).hex(), h.digest_size, h.block_size]
    out.append(hashlib.blake2b(b'x', digest_size=16).hexdigest())
    out.append(hashlib.blake2b(b'x', key=b'secret', salt=b'salt', person=b'me', digest_size=20).hexdigest())
    out.append(hashlib.blake2s(b'x', key=b'k' * 32, digest_size=9).hexdigest())
    out.append(hashlib.blake2b(b'x', fanout=2, depth=2, leaf_size=4096, node_offset=1, node_depth=1,
                               inner_size=64, last_node=True).hexdigest())
    out.append(hashlib.blake2s(b'x', fanout=2, depth=2, leaf_size=4096, node_offset=1, node_depth=0,
                               inner_size=32, last_node=True).hexdigest())
    out.append((hashlib.blake2b.MAX_DIGEST_SIZE, hashlib.blake2s.SALT_SIZE, hashlib.blake2b.MAX_KEY_SIZE))
    out.append(hmac.new(b'k', b'm', 'sha3_256').hexdigest())
    for kw in ({'digest_size': 65}, {'key': b'k' * 65}, {'salt': b's' * 17}, {'digest_size': 0}):
        try:
            hashlib.blake2b(b'', **kw)
        except ValueError as e:
            out.append(str(e))
    return '\\n'.join(str(x) for x in out)
''',
    'shutil_which': '''\
import os
import shutil
import sys
import tempfile


def f():
    with tempfile.TemporaryDirectory() as d:
        name = 'tool.exe' if sys.platform == 'win32' else 'tool'
        path = os.path.join(d, name)
        with open(path, 'w') as fh:
            fh.write('x')
        os.chmod(path, 0o755)
        found = shutil.which('tool', path=d)
        out = [found is not None and os.path.normcase(found) == os.path.normcase(path)]
        out += [shutil.which('missing-tool', path=d), shutil.which(path) is not None]
        old = os.environ.get('PATH', '')
        os.environ['PATH'] = d + os.pathsep + old
        out.append(shutil.which('tool') is not None)
        os.environ['PATH'] = old
    return str(out)
''',
    'bytes_percent': '''\
def t(f):
    try:
        return f()
    except Exception as e:
        return f"{type(e).__name__}: {e}"

class B:
    def __bytes__(self):
        return b"<B>"

def f():
    out = [
        b"%d-%s" % (3, b"z"), b"%b|%s" % (bytearray(b"ab"), memoryview(b"cd")), b"%5s|%-5s|" % (b"a", b"b"),
        b"%.2s" % b"abcdef", b"%c%c" % (65, b"\\xff"), b"%x %#06x %o" % (255, 255, 8), b"%.3f" % 2.5,
        b"%r %a" % ("\\xe9", b"q"), b"%%", b"%% %d" % 1, b"%(k)s=%(v)d" % {b"k": b"key", b"v": 7},
        bytearray(b"n=%d") % 5, b"\\x00\\xfe%s\\xff" % b"\\x00\\x80", b"%s" % B(), b"%05d" % -42, b"%i" % True,
        t(lambda: b"%s" % "text"), t(lambda: b"%d" % b"1"), t(lambda: b"%c" % 256), t(lambda: b"%c" % b"ab"),
        t(lambda: b"%s"  % ()), t(lambda: b"a" % 1), t(lambda: b"%s" % 3), t(lambda: b"%(k)s" % 1),
    ]
    return "\\n".join(map(repr, out))
''',
    'partial_method': '''\
from functools import partialmethod, partial

def free(self, *args, **kw):
    return ("free", type(self).__name__, args, sorted(kw.items()))

class Cell:
    def __init__(self):
        self.alive = False

    def set_state(self, state, *, note=None):
        self.alive = state
        return (state, note)

    set_alive = partialmethod(set_state, True)
    set_dead = partialmethod(set_state, False, note="gone")
    other = partialmethod(free, 1, a=2)

    @classmethod
    def make(cls, a, b):
        return (cls.__name__, a, b)

    @staticmethod
    def add(a, b):
        return a + b

    make_one = partialmethod(make, 1)
    add_one = partialmethod(add, 1)

class Sub(Cell):
    pass

def f():
    c = Sub()
    out = [c.set_alive(), c.alive, c.set_alive(note="x"), c.set_dead(), c.alive, c.set_dead(note="y"), c.other(5, b=3),
           c.make_one(2), Sub.make_one(3), c.add_one(4), Cell.add_one(5), Cell.set_alive(c), c.alive]
    pm = Cell.__dict__["set_dead"]
    out += [isinstance(pm, partialmethod), pm.args, pm.keywords, pm.func.__name__]
    try:
        partialmethod(3)
    except TypeError as e:
        out.append(str(e))
    return "\\n".join(map(repr, out))
''',
    'conversion_messages': '''\
def t(f):
    try:
        return f()
    except Exception as e:
        return f"{type(e).__name__}: {e}"

class A:
    pass

def f():
    out = [t(lambda: int([])), t(lambda: int(None)), t(lambda: int(A())), t(lambda: float([])), t(lambda: float(None)),
           t(lambda: "".join([1])), t(lambda: ",".join(["a", None])), t(lambda: b"".join([b"a", "b"])),
           t(lambda: b"".join([1])), t(lambda: "".join(5)), t(lambda: int(1j)), t(lambda: float(1j))]
    return "\\n".join(map(str, out))
''',
    'c_function_objects': '''\
import math, operator, heapq, os

class Holder:
    sine = math.sin

def f():
    out = []
    for fn in (math.sin, operator.add, heapq.heappush, os.getcwd, len):
        out.append(f"{fn!r} {type(fn).__name__} {fn.__name__} {fn.__qualname__} {callable(fn)}")
    out.append(math.sin.__module__ + operator.add.__module__ + heapq.heappush.__module__)
    out.append(type(heapq.merge).__name__)
    out.append(str(Holder().sine(0.0)) + str(hasattr(math.sin, "__code__")) + str(hasattr(math.sin, "__get__")))
    out.append(str(math.sin == math.sin) + str(math.sin is math.cos))
    return "\\n".join(out)
''',
    'c_function_pickle': '''\
import math, operator, heapq, os, bisect, struct, pickle, copy, time, functools

def f():
    out = []
    for fn in (math.sin, operator.add, operator.and_, operator.__and__, heapq.heappush, os.getcwd, bisect.bisect, struct.pack, len):
        again = pickle.loads(pickle.dumps(fn))
        out.append(f"{again is fn} {copy.copy(fn) is fn} {copy.deepcopy([fn])[0] is fn} {fn.__name__}")
    try:
        math.sin.tag = 1
    except AttributeError as e:
        out.append(str(e))
    wrapped = functools.wraps(math.sin)(lambda x: x)
    out.append(wrapped.__name__ + wrapped.__module__)
    out.append(str(functools.partial(math.pow, 2)(3)))
    return "\\n".join(out)
''',
    'builtin_types_called_empty': '''\
from collections import defaultdict
def f():
    out = []
    for t in (bool, int, float, str, list, dict, set, tuple, bytes, complex, frozenset, bytearray):
        d = defaultdict(t)
        out.append((d['x'], type(d['x']).__name__, t()))
    return repr(out)
''',
    'long_generator': '''\
def g():
    total = 0
    yield 1
    yield 2
    x = yield 3
    yield 4
    yield 5
    total += 1
    yield 6
    a, (b, *c) = 1, (2, 3, 4)
    yield 7
    yield 8
    def inner(n):
        nonlocal total
        total += n
        return total
    yield inner(5)
    yield 10
    import math
    yield 11
    with open(__file__) if False else memoryview(b'ab') as v:
        yield v[0]
        w = v[1]
    yield w
    yield 13
    yield 14
    class K:
        z = total
    yield 15
    yield 16
    for i in range(2):
        q = i * 2
        yield q
    yield 17
    yield 18
    yield 19
    yield 20
    yield 21
    try:
        r = 1 // 0
    except ZeroDivisionError as e:
        yield str(e)
        r = 7
    yield 22
    yield 23
    yield 24
    yield 25
    yield 26
    yield 27
    yield 28
    yield 29
    yield 30
    yield (total, x, a, b, c, w, K.z, q, i, r, math.floor(2.5))
def f():
    return repr(list(g()))
''',
    'dir_names_can_be_read': '''\
class A:
    x = 1
    def m(self): pass
class B(A):
    def __init__(self): self.y = 2
def f():
    out = [n for n in dir(B) if not hasattr(B, n)] + [n for n in dir(B()) if not hasattr(B(), n)]
    b = B()
    state = b.__getstate__()
    return repr((out, B.__dir__ is object.__dir__, sorted(b.__dir__()) == dir(b), state, A().__getstate__(),
                 B.__init_subclass__(), A.__subclasshook__(int), 'y' in b.__dir__(), b.__weakref__))
''',
    'cache_without_arguments': '''\
import functools
calls = []
@functools.cache
def g():
    calls.append(1)
    return len(calls)
@functools.lru_cache(maxsize=2)
def h(*a):
    calls.append(a)
    return a
def f():
    r = [g(), g(), g(), h(), h(), h(1), h(2), h(), h('')]
    g.cache_clear()
    return repr((r, g(), calls, h.cache_info()))
''',
    'wraps_with_arguments': '''\
import functools
def base(a, b=2, *, c=3):
    'doc of base'
base.tag = 5
def f():
    @functools.wraps(base, functools.WRAPPER_ASSIGNMENTS + ('__defaults__', '__kwdefaults__'))
    def w(*args, **kw): return (args, kw)
    @functools.wraps(base, assigned=('__doc__',), updated=())
    def v(*args): 'own'; return args
    def u(): 'own u'
    functools.update_wrapper(u, base, ('__name__',))
    return repr((w.__name__, w.__defaults__, w.__kwdefaults__, w.tag, w(1, c=2), v.__name__, v.__doc__, hasattr(v, 'tag'),
                 v.__wrapped__ is base, u.__name__, u.__doc__, u.tag, functools.WRAPPER_ASSIGNMENTS, functools.WRAPPER_UPDATES))
''',
    'locals_dict': '''\
class C:
    b_one = 1
    _hidden = 2
    a_two = 3
    names = [n for n in locals() if not n.startswith('_')]
    locals()['made'] = 9
def g(a, *rest, k=1, **kw):
    z = a + k
    if False: never = 1
    return locals()
def h(x):
    def i(): return (x, sorted(locals().items()))
    y = 3
    return i()
def e(name):
    n = 5
    return '{name} {n}'.format(**locals())
def f():
    return repr((C.names, C.made, g(1, 2, k=3, q=4), h(8), e('ab'), 'C' in f.__globals__))
''',
    'builtin_methods_on_subclass': '''\
class D(dict):
    def __init__(self, *a, **k):
        self._x = 1
        self._update(*a, **k)
    def __setitem__(self, k, v): dict.__setitem__(self, k, v)
    _setitem = __setitem__
    def update(self, *args, **kwargs):
        if not self:
            dict.update(self, *args, **kwargs)
            return
        for key, v in dict(*args, **kwargs).items(): self._setitem(key, v * 10)
    _update = update
    def get(self, k, d=None): return ('got', dict.get(self, k, d))
    def pop(self, k): return ('popped', dict.pop(self, k))
    def items(self): return [('i',) + p for p in dict.items(self)]
    def copy(self): return ('copied', dict.copy(self))
    def __len__(self): return dict.__len__(self) + 100
    def __contains__(self, k): return not dict.__contains__(self, k)
    def __iter__(self): return iter(sorted(dict.__iter__(self), reverse=True))
class L(list):
    def append(self, x): list.append(self, x * 2)
    def extend(self, xs): list.extend(self, xs); list.append(self, 0)
    def sort(self): list.sort(self, reverse=True)
    def index(self, x): return -list.index(self, x)
    def __getitem__(self, i): return ('item', list.__getitem__(self, i))
class T(str):
    def upper(self): return '<' + str.upper(self) + '>'
    def join(self, xs): return '[' + str.join(self, xs) + ']'
    def __len__(self): return -str.__len__(self) * -2
class E(set):
    def add(self, x): set.add(self, x + 1)
    def union(self, *o): return ('u', set.union(self, *o))
def f():
    d = D({'b': 1}); d.update(c=2); l = L([3]); l.append(4); l.extend([5, 6]); l.sort(); t = T('ab'); e = E(); e.add(1)
    return repr((dict.items(d), d.get('b'), d.get('z', 0), d.pop('b'), d.items(), d.copy(), len(d), 'c' in d, list(d),
                 l.index(5), l[0], len(l), t.upper(), t.join(['x', 'y']), len(t), e, e.union({7}), type(e.union([1])[1]).__name__))
''',
    'module_type_subclass': '''\
import types, sys
class M(types.ModuleType):
    'doc of M'
    z = 5
    def __dir__(self): return ['a', 'b']
    def __getattr__(self, name): 
        if name.startswith('__'): raise AttributeError(name)
        return 'made ' + name
class N(types.ModuleType):
    def __init__(self, name):
        super().__init__(name)
        self.extra = 1
def f():
    m = M('pkg.mod', 'text'); m.q = 3; n = N('n'); p = types.ModuleType('plain')
    return repr((m.__name__, m.__doc__, m.q, m.z, m.other, dir(m), isinstance(m, types.ModuleType), n.extra, n.__name__,
                 n.__doc__, p.__name__, p.__doc__, sorted(p.__dict__), repr(n), type(p).__name__))
''',
    'regex_parser': '''\
import re._parser as sre_parse, re._constants as sre_constants
def f():
    out = []
    for p in ('abc', 'a*', '[0-9]+(x|yy)?', '(?i:ab){2,3}', r'\\d{4}-\\w', '(?P<n>a)|bcd', '', '(?<!x)y', '('):
        try:
            t = sre_parse.parse(p); out.append((tuple(int(x) for x in t.getwidth()), len(t), t.state.groups))
        except sre_constants.error as e: out.append(str(e))
    out.append(str(sre_parse.parse('a[b-d]|e')))
    return repr(out)
''',
    'ast_classes': '''\
import ast
class V(ast.NodeVisitor):
    def __init__(self): self.seen = []
    def visit_Name(self, node): self.seen.append(node.id)
    def visit_Constant(self, node): self.seen.append(node.value); self.generic_visit(node)
def f():
    t = ast.BinOp(left=ast.Name('x', ast.Load()), op=ast.Add(), right=ast.List([ast.Constant(1), ast.Constant('s')], ast.Load()))
    v = V(); v.visit(t)
    return repr((v.seen, isinstance(t, ast.expr), isinstance(t, ast.AST), t._fields, [type(n).__name__ for n in ast.walk(t)],
                 ast.Constant(3).value, issubclass(ast.ClassDef, ast.stmt), ast.dump(t), [f for f, _ in ast.iter_fields(t)],
                 isinstance(None, (ast.Assign, ast.AnnAssign)), ast.Module([], []).body))
''',
    'forward_ref': '''\
import typing
def f():
    r = typing.ForwardRef('int')
    return repr((r.__forward_arg__, r == typing.ForwardRef('int'), r == typing.ForwardRef('str'), repr(r), typing.List['X'].__args__[0]))
''',
    'new_returns_subclass': '''\
class A:
    def __new__(cls, items=None, key=None):
        if key is None:
            return object.__new__(cls)
        return object.__new__(B) if cls is A else object.__new__(cls)
    def __init__(self, items=None, key=None):
        assert key is None
        self.items = list(items or [])
        self.key = key
class B(A):
    def __init__(self, items=None, key=len):
        self.items = sorted(items or [], key=key)
        self.key = key
def f():
    a, b, c = A([2, 1]), A(["ccc", "a", "bb"], key=len), B(["xx", "y"])
    return repr([(type(x).__name__, x.items, x.key is len) for x in (a, b, c)])
''',
    'function_get_from_type': '''\
from functools import update_wrapper
from inspect import getmembers, getmro
class W:
    def __init__(self, func, wrap):
        self.func, self.wrap = func, wrap
        update_wrapper(self, func)
    def __call__(self, *args):
        return self.func(*args)
    def __get__(self, instance, owner=None):
        try:
            g = type(self.func).__get__
        except AttributeError:
            return self
        return W(g(self.func, instance, owner), self.wrap)
class D:
    @classmethod
    def apply(cls, wrap):
        mro = getmro(cls)
        known = {name for c in mro[1:] for name, _ in getmembers(c)}
        for name, value in getmembers(cls):
            if name.startswith("_") or (name in known and name not in cls.__dict__) or not callable(value):
                continue
            setattr(cls, name, W(cls.__dict__[name], wrap))
        return cls
    def __class_getitem__(cls, _):
        return cls
def inline(cls):
    return cls.apply(lambda f, children: f(*children))
@inline
class T(D):
    def pair(self, a, b):
        return (type(self).__name__, a, b)
    def one(self, a):
        return a
    def call(self, name, children):
        f = getattr(self, name)
        return f.wrap(f, children) if getattr(f, "wrap", None) else f(children)
class U(T):
    pass
def f():
    t, u = T(), U()
    return repr((t.one.wrap(t.one, [3]), u.pair.wrap(u.pair, [1, 2]), t.pair(5, 6), U.pair.__name__,
                 type(len).__name__, hasattr(type(inline), "__get__")))
''',
    'code_first_line': '''\
def a(): return 1

def c():
    return 3
def b(): return 2
class K:
    def m(self):
        pass
    z = lambda self: 1
def deco(f):
    return f
@deco
def d(): pass
def f():
    names = sorted([b, c, d, a, K.m], key=lambda x: x.__code__.co_firstlineno)
    return repr(([x.__name__ for x in names], [x.__code__.co_firstlineno for x in names], K.z.__code__.co_firstlineno,
                 K().m.__code__.co_firstlineno, a.__code__.co_filename == b.__code__.co_filename))
''',
    'names_of_startup': '''\
import builtins, sys, typing
def f():
    return repr((type(sys.warnoptions), callable(getattr(builtins, "exec")), hasattr(builtins, "exec"),
                 "__forward_is_class__" in typing.ForwardRef.__slots__, isinstance(typing.ForwardRef.__slots__, tuple)))
''',
    'with_conditional_target': '''\
import contextlib
def f():
    out = []
    flag = False
    with contextlib.nullcontext(1) if flag else contextlib.nullcontext(2) as x:
        out.append(x)
    with (contextlib.nullcontext(3) if not flag else contextlib.nullcontext(4)) as y, contextlib.nullcontext(5) as z:
        out.append((y, z))
    with (contextlib.nullcontext(6) if flag else contextlib.nullcontext(7) as v, contextlib.nullcontext(8)):
        out.append(v)
    try:
        with (lambda: 1)() or contextlib.nullcontext() as q:
            pass
    except TypeError as e:
        out.append(type(e).__name__)
    return repr(out)
''',
    'super_class_getitem': '''\
from typing import Any, Generic, TypeVar
T = TypeVar("T")
U = TypeVar("U")


class Pair(Generic[T, U]):
    def __class_getitem__(cls, params):
        if not isinstance(params, tuple):
            params = (params,)
        if len(params) == 1:
            params = (*params, Any)
        return super().__class_getitem__(params)


def f():
    one, two = Pair[int], Pair[int, str]
    return repr((one.__args__ == (int, Any), two.__args__ == (int, str), one.__origin__ is Pair))
''',
    'str_subclass_as_attribute_name': '''\
class Token(str):
    pass


class Box:
    pass


def f():
    box = Box()
    name = Token("size")
    out = [getattr(None, name, "none"), hasattr(box, name)]
    setattr(box, name, 3)
    out += [box.size, getattr(box, name), hasattr(box, name)]
    delattr(box, name)
    out.append(hasattr(box, name))
    try:
        getattr(box, name)
    except AttributeError as e:
        out.append(str(e))
    try:
        getattr(box, 3)
    except TypeError as e:
        out.append(str(e))
    return repr(out)
''',
    'exec_of_constant_text': '''\
import builtins
import sys

run = getattr(builtins, "exec")
exec("limit = 3\\ndef double(x):\\n    return 2 * x\\n")

if sys.version_info[0] > 2:
    run("""def raise_from(value, from_value):
    try:
        raise value from from_value
    finally:
        value = None
""")
else:
    run("""def raise_from(value, from_value):
    raise value, from_value
""")


def f():
    try:
        raise_from(ValueError("a"), KeyError("b"))
    except ValueError as e:
        return repr((limit, double(4), e, e.__cause__))
''',
    'special_methods_are_looked_up_on_the_class': '''\
class Lenient:
    def __init__(self):
        self.seen = []

    def __getattr__(self, name):
        if name == "seen":
            raise AttributeError(name)
        self.seen.append(name)
        return lambda *args: 0


class Strict:
    def __getattr__(self, name):
        raise AttributeError(name)


class Own:
    def __len__(self):
        return 2


def attempt(work, value):
    try:
        return work(value)
    except TypeError:
        return "TypeError"


def f():
    a, own = Lenient(), Own()
    own.__len__ = lambda: 9
    own.__bool__ = lambda: False
    out = [bool(a), bool(Strict()), len(own), bool(own)]
    for work in (len, iter, next, abs, int, float, reversed, lambda x: x[0], lambda x: -x, lambda x: 1 in x,
                 lambda x: x(), lambda x: [][x], round):
        out.append(attempt(work, a))
    try:
        with a:
            pass
    except TypeError as e:
        out.append(str(e))
    out.append(a.seen)
    return repr(out)
''',
    'type_new_with_metaclass': '''\
import types


class Meta(type):
    def __new__(cls, name, bases, d):
        d["made_by"] = "Meta"
        return super().__new__(cls, name, bases, d)


class Base:
    pass


def with_metaclass(meta, *bases):
    class metaclass(type):
        def __new__(cls, name, this_bases, d):
            return meta(name, types.resolve_bases(bases), d)

        @classmethod
        def __prepare__(cls, name, this_bases):
            return meta.__prepare__(name, bases)
    return type.__new__(metaclass, "temporary_class", (), {})


class C(with_metaclass(Meta, Base)):
    size = 3


def f():
    plain = type.__new__(type, "Plain", (Base,), {"x": 1})
    return repr((C.__name__, C.__mro__[1:] == (Base, object), type(C) is Meta, C.made_by, C().size, plain.x,
                 type(plain) is type, plain.__name__))
''',
    'prepare_returns_empty_dict': '''\
class Meta(type):
    @classmethod
    def __prepare__(mcs, name, bases, **kwds):
        return {}

    def __new__(mcs, name, bases, ns, tag=None):
        cls = super().__new__(mcs, name, bases, ns)
        cls.tag = tag
        return cls


class A(metaclass=Meta, tag="t"):
    y = 2


def f():
    return repr((A.tag, A.y, type.__prepare__(), type(A).__name__, Meta.__prepare__("n", ())))
''',
    'text_wrapper_calls_overridden_methods': '''\
import io


class Copying(io.BytesIO):
    def __init__(self, to):
        super().__init__()
        self.to = to

    def write(self, b):
        self.to.write(bytes(b).upper())
        return super().write(b)

    def flush(self):
        super().flush()
        self.to.write(b"|")


class Plain(io.BytesIO):
    pass


def f():
    to = io.BytesIO()
    buffer = Copying(to)
    text = io.TextIOWrapper(buffer, encoding="utf-8", newline="\\n")
    text.write("one\\n")
    print("two", file=text)
    text.flush()
    plain = io.TextIOWrapper(Plain(b"a\\nb\\n"), encoding="utf-8")
    return repr((to.getvalue(), buffer.getvalue(), plain.read()))
''',
    'meta_path_importers': '''\
import importlib
import sys
from importlib.util import spec_from_loader


class Made(type(sys)):
    def __getattr__(self, name):
        if name.startswith("_"):
            raise AttributeError(name)
        return name * 2


class Importer:
    seen = []

    def find_spec(self, fullname, path, target=None):
        self.seen.append(fullname)
        if fullname.startswith("made_up"):
            return spec_from_loader(fullname, self)
        return None

    def is_package(self, fullname):
        return fullname == "made_up"

    def create_module(self, spec):
        return Made(spec.name)

    def exec_module(self, module):
        module.ready = module.__name__ + "!"


def f():
    importer = Importer()
    sys.meta_path.append(importer)
    try:
        module = importlib.import_module("made_up")
        from made_up import ab
        from made_up.part import cd, ready
        spec = spec_from_loader("made_up", importer)
        out = [module.ready, ab, cd, ready, sys.modules["made_up"] is module, spec.name, spec.loader is importer,
               spec.submodule_search_locations, spec.parent, spec_from_loader("made_up.x", importer).parent]
        try:
            import other_name
        except ModuleNotFoundError as e:
            out.append(type(e).__name__)
        out.append("made_up.part" in importer.seen)
        return repr(out)
    finally:
        sys.meta_path.remove(importer)
        sys.modules.pop("made_up", None)
        sys.modules.pop("made_up.part", None)
''',
    'builtin_functions_are_one_object': '''\
def f():
    names = [getattr, setattr, hasattr, delattr, format, len, print]
    same = [getattr is getattr, setattr is setattr, hasattr is hasattr, delattr is delattr, format is format]
    return repr((same, [n.__name__ for n in names], getattr in names, names.index(format)))
''',
}

OUTPUT = Path(__file__).parent.parent / "packages/pyport/tests/testthat/fixtures/python-semantics.json"


def run(code):
    module = types.ModuleType("m")
    sys.modules["m"] = module  # `enum.global_enum` looks the module up.
    exec(code, module.__dict__)
    return module.f()


if __name__ == "__main__":
    # With names as arguments, only those programs run; the others keep their results.
    names = sys.argv[1:]
    # Windows has no time zone data for `zoneinfo`, but R has.
    if os.name == "nt" and "R_HOME" in os.environ:
        zoneinfo.reset_tzpath([os.path.join(os.environ["R_HOME"], "share", "zoneinfo")])
    known = json.loads(OUTPUT.read_text(encoding="utf-8")) if names else {}
    results = {
        name: known[name]
        if name in known and name not in names and known[name]["code"] == code
        else {"code": code, "expected": run(code)}
        for name, code in PROGRAMS.items()
    }
    OUTPUT.write_text(json.dumps(results, indent=1) + "\n", encoding="utf-8", newline="\n")
