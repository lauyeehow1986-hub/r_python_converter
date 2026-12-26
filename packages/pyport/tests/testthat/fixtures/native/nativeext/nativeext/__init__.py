"""Python package with extension modules written in C."""
from . import _core
from ._core import gcd, VERSION

try:
    from ._counter import Counter
except ImportError:
    class Counter:
        def __init__(self):
            self.count = 0


def shared_factor(a, b):
    return gcd(a, b)
