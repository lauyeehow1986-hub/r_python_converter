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
    'recursion_900': '''\
def depth(n):
    if n == 0:
        return 0
    return 1 + depth(n - 1)
def f():
    return repr(depth(900))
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
