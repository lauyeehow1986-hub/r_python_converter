# The part of `inspect` that looks at functions, classes and their members.
# Source code and frames do not exist in converted packages.
function(lib) {
  source <- readLines(file.path(lib, "inspect.py"), encoding = "UTF-8")
  take <- function(name) take_definition(source, name)

  partial <- take("_signature_get_partial")
  partial <- replace_between(
    partial, "                # However, if it is a Placeholder", "                continue\n",
    "                new_params.pop(param_name)\n"
  )
  partial <- replace_between(
    partial, "                    # Do not pop if it is a Placeholder", "                    continue\n",
    "                    new_params.pop(param_name)\n"
  )
  from_function <- take("_signature_from_function")
  from_function <- replace_once(from_function, ",\n                             *, annotation_format=Format.VALUE", "")
  from_function <- replace_once(from_function, "eval_str=eval_str,\n                                  format=annotation_format)", "eval_str=eval_str)")
  from_function <- replace_between(from_function, "    is_duck_function = False\n", "    Parameter = cls", paste0(
    "    if not isfunction(func):\n",
    "        raise TypeError('{!r} is not a Python function'.format(func))\n\n"
  ))
  from_function <- replace_once(from_function, "__validate_parameters__=is_duck_function", "__validate_parameters__=False")
  signature_class <- take("Signature")
  signature_class <- replace_once(signature_class, ",\n                      annotation_format=Format.VALUE", "")
  signature_class <- replace_once(signature_class, ",\n                                        annotation_format=annotation_format", "")
  signature <- take("signature")
  signature <- replace_once(signature, ",\n              annotation_format=Format.VALUE", "")
  signature <- replace_once(signature, ",\n                                   annotation_format=annotation_format", "")

  plain <- c(
    "ismodule", "isclass", "ismethod", "ispackage", "ismethoddescriptor", "isdatadescriptor", "isfunction",
    "isgenerator", "iscoroutine", "isawaitable", "istraceback", "isframe", "iscode", "isbuiltin", "ismethodwrapper",
    "_getmembers", "getmembers", "getmro", "unwrap", "indentsize", "getdoc", "cleandoc",
    "getgeneratorstate", "getcoroutinestate", "getasyncgenstate", "FullArgSpec", "getfullargspec", "formatannotation", "_missing_arguments", "_too_many", "getcallargs"
  )
  paste(c(
    "import collections.abc\nimport enum\nimport functools\nimport itertools\nimport re\nimport sys\nimport types\nimport typing",
    "from collections import namedtuple, OrderedDict\nfrom keyword import iskeyword",
    "CO_OPTIMIZED, CO_NEWLOCALS, CO_VARARGS, CO_VARKEYWORDS, CO_NESTED, CO_GENERATOR = 1, 2, 4, 8, 16, 32",
    "CO_COROUTINE, CO_ITERABLE_COROUTINE, CO_ASYNC_GENERATOR = 128, 256, 512",
    "
class ForwardRef:
    pass

def get_annotations(obj, *, globals=None, locals=None, eval_str=False):
    if not callable(obj):
        raise TypeError(f'{obj!r} does not have annotations')
    annotations = dict(getattr(obj, '__annotations__', None) or {})
    if eval_str:
        hints = typing.get_type_hints(obj, include_extras=True)
        annotations = {name: hints[name] if isinstance(value, str) else value for name, value in annotations.items()}
    return annotations

def isgeneratorfunction(obj):
    return _has_code_flag(obj, CO_GENERATOR)

def _has_code_flag(f, flag):
    while ismethod(f):
        f = f.__func__
    while _is_partial(f):
        f = f.func
    return isfunction(f) and hasattr(f, '__code__') and bool(f.__code__.co_flags & flag)

def markcoroutinefunction(func):
    if hasattr(func, '__func__'):
        func = func.__func__
    func._is_coroutine_mark = _is_coroutine_mark
    return func

_is_coroutine_mark = object()

def _has_coroutine_mark(f):
    while ismethod(f):
        f = f.__func__
    while _is_partial(f):
        f = f.func
    return getattr(f, '_is_coroutine_mark', None) is _is_coroutine_mark

def iscoroutinefunction(obj):
    return _has_code_flag(obj, CO_COROUTINE) or _has_coroutine_mark(obj)

def isasyncgenfunction(obj):
    return _has_code_flag(obj, CO_ASYNC_GENERATOR)

def isasyncgen(object):
    return isinstance(object, types.AsyncGeneratorType)

GEN_CREATED = 'GEN_CREATED'
GEN_RUNNING = 'GEN_RUNNING'
GEN_SUSPENDED = 'GEN_SUSPENDED'
GEN_CLOSED = 'GEN_CLOSED'
CORO_CREATED = 'CORO_CREATED'
CORO_RUNNING = 'CORO_RUNNING'
CORO_SUSPENDED = 'CORO_SUSPENDED'
CORO_CLOSED = 'CORO_CLOSED'
AGEN_CREATED = 'AGEN_CREATED'
AGEN_RUNNING = 'AGEN_RUNNING'
AGEN_SUSPENDED = 'AGEN_SUSPENDED'
AGEN_CLOSED = 'AGEN_CLOSED'

def isroutine(object):
    return isbuiltin(object) or isfunction(object) or ismethod(object) or ismethoddescriptor(object)

def isabstract(object):
    return isinstance(object, type) and bool(getattr(object, '__abstractmethods__', None))

def _is_partial(obj):
    return isfunction(obj) and hasattr(obj, 'func') and hasattr(obj, 'keywords')

def _finddoc(obj):
    if isclass(obj):
        for base in obj.__mro__:
            if base is not object and base.__doc__ is not None:
                return base.__doc__
    elif ismethod(obj):
        name = obj.__func__.__name__
        cls = obj.__self__ if isclass(obj.__self__) else obj.__self__.__class__
        for base in cls.__mro__:
            doc = getattr(getattr(base, name, None), '__doc__', None)
            if doc is not None:
                return doc
    return None

def getmodulename(path):
    name = re.split(r'[/\\\\]', path)[-1]
    return name[:-3] if name.endswith('.py') else None

def _no_source(object):
    raise OSError('could not get source code')

getsource = getsourcelines = getsourcefile = findsource = _no_source
",
    vapply(plain, take, character(1)), partial, take("_signature_bound_method"), from_function,
    "
def _signature_from_callable(obj, *, follow_wrapper_chains=True, skip_bound_arg=True,
                             globals=None, locals=None, eval_str=False, sigcls):
    def _get_signature_of(obj):
        return _signature_from_callable(obj, follow_wrapper_chains=follow_wrapper_chains,
                                        skip_bound_arg=skip_bound_arg, globals=globals,
                                        locals=locals, sigcls=sigcls, eval_str=eval_str)

    if not callable(obj):
        raise TypeError('{!r} is not a callable object'.format(obj))
    if ismethod(obj):
        sig = _get_signature_of(obj.__func__)
        return _signature_bound_method(sig) if skip_bound_arg else sig
    if follow_wrapper_chains:
        obj = unwrap(obj, stop=(lambda f: hasattr(f, '__signature__') or ismethod(f)))
        if ismethod(obj):
            return _get_signature_of(obj)
    sig = getattr(obj, '__signature__', None)
    if sig is not None:
        if not isinstance(sig, Signature):
            raise TypeError('unexpected object {!r} in __signature__ attribute'.format(sig))
        return sig
    if _is_partial(obj):
        return _signature_get_partial(_get_signature_of(obj.func), obj)
    if isfunction(obj) and hasattr(obj, '__code__'):
        return _signature_from_function(sigcls, obj, skip_bound_arg=skip_bound_arg,
                                        globals=globals, locals=locals, eval_str=eval_str)
    if isclass(obj):
        for base in obj.__mro__:
            if base is object:
                continue
            for name in ('__new__', '__init__'):
                method = base.__dict__.get(name)
                if isinstance(method, staticmethod):
                    method = method.__func__
                if isfunction(method) and hasattr(method, '__code__'):
                    sig = _get_signature_of(method)
                    return _signature_bound_method(sig) if skip_bound_arg else sig
        if obj.__mro__ == (obj, object):
            return sigcls()
        raise ValueError('no signature found for builtin type {!r}'.format(obj))
    if not isfunction(obj) and not isbuiltin(obj):
        return _get_signature_of(obj.__call__)
    raise ValueError('no signature found for builtin {!r}'.format(obj))
",
    vapply(c("_void", "_empty", "_ParameterKind"), take, character(1)),
    "
_POSITIONAL_ONLY = _ParameterKind.POSITIONAL_ONLY
_POSITIONAL_OR_KEYWORD = _ParameterKind.POSITIONAL_OR_KEYWORD
_VAR_POSITIONAL = _ParameterKind.VAR_POSITIONAL
_KEYWORD_ONLY = _ParameterKind.KEYWORD_ONLY
_VAR_KEYWORD = _ParameterKind.VAR_KEYWORD
",
    take("Parameter"), take("BoundArguments"), signature_class, signature
  ), collapse = "\n\n")
}
