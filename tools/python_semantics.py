"""Small Python programs whose results pyport and pyrt have to reproduce.

Each program defines f(), which returns a string. This script runs them with
CPython and stores the results that packages/pyport/tests/testthat/
test-semantics.R compares against. After changing PROGRAMS, run it from the
repository root:

    python tools/python_semantics.py
"""

import json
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
}

OUTPUT = Path(__file__).parent.parent / "packages/pyport/tests/testthat/fixtures/python-semantics.json"


def run(code):
    namespace = {"__name__": "m"}
    exec(code, namespace)
    return namespace["f"]()


if __name__ == "__main__":
    results = {name: {"code": code, "expected": run(code)} for name, code in PROGRAMS.items()}
    OUTPUT.write_text(json.dumps(results, indent=1) + "\n", encoding="utf-8", newline="\n")
