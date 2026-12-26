# R runs the callbacks after the garbage collection, when `self` may be gone too.
# CPython writes the proxies in C.
function(source) {
  source <- replace_once(source, "            if self._alive:", "            if self is not None and self._alive:")
  source <- replace_once(source, "     proxy,\n     CallableProxyType,\n     ProxyType,\n", "")
  proxies <- '
def _target(proxy):
    target = object.__getattribute__(proxy, "_target")()
    if target is None:
        raise ReferenceError("weakly-referenced object no longer exists")
    return target

class ProxyType:
    __slots__ = ("_target", "__weakref__")
    __hash__ = None

    def __init__(self, object_, callback=None):
        object.__setattr__(self, "_target", ref(object_, callback))

    @property
    def __class__(self):
        return type(_target(self))

    def __getattr__(self, name):
        return getattr(_target(self), name)

    def __setattr__(self, name, value):
        setattr(_target(self), name, value)

    def __delattr__(self, name):
        delattr(_target(self), name)

    def __repr__(self):
        target = object.__getattribute__(self, "_target")()
        return "<weakproxy at 0x%x to %s at 0x%x>" % (id(self), type(target).__name__, id(target))

    def __str__(self):
        return str(_target(self))

    def __bool__(self):
        return bool(_target(self))

    def __len__(self):
        return len(_target(self))

    def __getitem__(self, key):
        return _target(self)[key]

    def __setitem__(self, key, value):
        _target(self)[key] = value

    def __delitem__(self, key):
        del _target(self)[key]

    def __contains__(self, item):
        return item in _target(self)

    def __iter__(self):
        return iter(_target(self))

    def __next__(self):
        return next(_target(self))
'
  binary <- c(
    lt = "<", le = "<=", eq = "==", ne = "!=", gt = ">", ge = ">=", add = "+", sub = "-", mul = "*",
    matmul = "@", truediv = "/", floordiv = "//", mod = "%", pow = "**", lshift = "<<", rshift = ">>",
    and = "&", xor = "^", or = "|"
  )
  method <- "\n    def __%s__(self, other):\n        return %s\n"
  proxies <- paste(c(
    proxies,
    sprintf(method, names(binary), sprintf("_target(self) %s other", binary)),
    sprintf(method, paste0("r", names(binary)[-(1:6)]), sprintf("other %s _target(self)", binary[-(1:6)])),
    sprintf("\n    def __%s__(self):\n        return %s_target(self)\n", c("neg", "pos", "invert"), c("-", "+", "~")),
    sprintf("\n    def __%s__(self):\n        return %s(_target(self))\n", c("abs", "int", "float"), c("abs", "int", "float")),
    '
class CallableProxyType(ProxyType):
    __slots__ = ()

    def __call__(self, *args, **kwargs):
        return _target(self)(*args, **kwargs)

def proxy(object, callback=None, /):
    kind = CallableProxyType if callable(object) else ProxyType
    return kind(object, callback)

ProxyTypes = (ProxyType, CallableProxyType)
'
  ), collapse = "")
  replace_once(source, "\nProxyTypes = (ProxyType, CallableProxyType)\n", proxies)
}
