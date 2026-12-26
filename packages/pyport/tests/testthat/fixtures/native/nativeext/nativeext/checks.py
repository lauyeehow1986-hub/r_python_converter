"""Calls the functions written in C and describes what they do."""
from . import _core, _text, Counter, shared_factor


def attempt(function, *args, **kwargs):
    try:
        return repr(function(*args, **kwargs))
    except Exception as error:
        return f"{type(error).__name__}: {error}"


def attempts(function, *calls):
    return [attempt(function, *args) for args in calls]


class Count(int):
    pass


def check_numbers():
    return attempts(
        _core.parse_numbers, (1,), (1, 2, 3, 4, 5, 6, 7), (-5, -6, 255, 1.5, 0.75, 2**40, []), (True, False), (), ("1",),
        (1.0,), (2**31,), (-2**31 - 1,), (1, 40000), (1, -40000), (1, 1, 256), (1, 1, -1), (1, 1, 1, "x"), (1, 1, 1, 2**60),
        (1, 1, 1, 1, 1, 2**64), (1, 2, 3, 4, 5, 6, 7, 8), (2**31 - 1,), (-2**31,), (None,), (Count(4),),
    )


def check_gcd():
    return attempts(
        _core.gcd, (12, 18), (-12, 18), (2**62, 2**40), (2**70, 1), (1,), (1, 2, 3), (1, "2"), (0, 0),
    ) + [attempt(shared_factor, 9, 6), attempt(lambda: _core.gcd(1, b=2))]


def check_text_arguments():
    return attempts(
        _core.parse_text, ("abc",), ("é€😀", None, b"\0\1"), ("a", "b", b""), ("a\0b",), (b"x",), (1,), ("a", 2), ("a", None, "s"),
        (None,), ("",), ("a", "z", bytearray(b"xy")),
    )


def check_objects():
    return attempts(
        _core.parse_objects, ([], "t"), ([1], "é", {}, "z"), ((), "t"), ([], b"t"), ([], "t", 1, "ab"), ([], "t", 1, 5), ([], 5),
    )


def check_nested():
    return attempts(_core.parse_nested, ((1, 2), "p"), ((1, 2, 3), "p"), ([1, 2], "p"), (1, "p"), (("1", 2), "p"), ((1, 2),))


def check_keywords():
    f = _core.parse_keywords
    return [
        attempt(f, 1), attempt(f, 1, 3), attempt(f, width=4), attempt(f, 1, height=5, name="n", deep=True), attempt(f),
        attempt(f, 1, 2, 3), attempt(f, 1, width=2), attempt(f, 1, other=2), attempt(f, 1, name=5), attempt(f, height=3),
        attempt(f, 1, 2, name="é", deep=0),
    ]


def check_converted():
    return attempts(_core.parse_converted, (4,), (3,), ("x",), ()) + attempts(
        _core.parse_buffer, (b"abc",), (bytearray(b"\xff\xff"),), (memoryview(b"abc"),), ("abc",), (b"",)
    ) + attempts(_core.unpack, (1,), (1, 2), (), (1, 2, 3))


def check_calls():
    return [
        attempt(_core.no_args), attempt(_core.no_args, 1), attempt(lambda: _core.no_args(a=1)), attempt(_core.kind_of),
        attempt(_core.kind_of, 1, 2), attempt(lambda: _core.kind_of(op=1)), attempt(_core.sum_fast), attempt(_core.sum_fast, 1, 2.5, True),
        attempt(_core.sum_fast, 1, "x"), attempt(lambda: _core.sum_fast(x=1)), attempt(_core.self_name), type(_core.gcd).__name__,
        _core.gcd.__name__, _core.gcd.__doc__, callable(_core.gcd),
    ]


def check_kinds():
    values = [None, True, 1, 2**80, Count(1), 1.5, "s", b"b", bytearray(b"b"), [], (), {}, {1}, frozenset(), int, len, ...]
    return [attempt(_core.kind_of, value) for value in values] + [
        attempt(_core.same_type, value) for value in ([], 1, True, "s", None, Count(2), ValueError)
    ]


def check_integers():
    values = [0, -1, 5, 2**31, -2**63, 2**63 - 1, 2**63, -2**63 - 1, 2**64 + 7, "x", 1.0]
    out = [attempt(_core.integers, value) for value in values]
    for kind in ("ssize", "longlong", "unsigned", "double", "index", "nothing"):
        for value in (3, -3, 2**63, -2**70, 2.5, "x", None, True):
            out.append(attempt(_core.as_c, kind, value))
    return out + [attempt(_core.as_c, "double", 2**2000)]


def check_arithmetic():
    return attempts(_core.arithmetic, (7, 2), (-7, 2.0), (1, 0), (2**70, 3), ("a", 1), (True, True))


def check_containers():
    items = [1, 2, 3]
    out = [
        attempt(_core.squares, 5), attempt(_core.squares, 0), attempt(_core.squares, -1), attempt(_core.squares, "x"),
        attempt(_core.swap_pairs, {"a": 1, "b": (2, 3)}), attempt(_core.swap_pairs, {"a": []}), attempt(_core.swap_pairs, [1]),
        attempt(_core.count_items, "banana"), attempt(_core.count_items, [1, 1.0, None, None]), attempt(_core.count_items, 5),
        attempt(_core.count_items, [[]]), attempt(_core.count_items, (1 // n for n in (1, 0))),
        attempt(_core.list_tools, items), repr(items), attempt(_core.get_items, [1, 2], 1), attempt(_core.get_items, [1, 2], 2),
        attempt(_core.get_items, (1, 2), 5), attempt(_core.get_items, [1, 2], -1),
    ]
    return out


def check_calls_back():
    def add(a, b=10):
        return a + b

    def fail():
        raise KeyError("inner")

    return [
        attempt(_core.objects, "a,b,c"), attempt(_core.objects, 5), attempt(_core.apply, add, (1,)), attempt(_core.apply, add, (1,), {"b": 5}),
        attempt(_core.apply, fail, ()), attempt(_core.apply, 5, ()), attempt(_core.apply, add, ()), attempt(_core.compare, 1, 2),
        attempt(_core.compare, "b", "a"), attempt(_core.compare, 1, "a"), attempt(_core.compare, [], []), attempt(_core.import_path),
    ]


def check_errors():
    out = [attempt(_core.raise_core), _core.CoreError.__name__, issubclass(_core.CoreError, ValueError)]
    try:
        _core.raise_core()
    except _core.CoreError as error:
        out.append(error.args)
    try:
        _core.as_c("nothing", 1)
    except KeyError as error:
        out.append(error.args)
    return out


def check_references():
    first, second = [1, 2], {"k": "v"}
    out = [_core.remember(first)]
    kept = _core.remember(second)
    kept.append(3)
    out += [first, _core.remember(None), _core.remember("end")]
    for n in range(300):
        _core.squares(20)
        _core.count_items("banana")
    return out + [_core.squares(3), _core.remember(0)]


def check_module():
    return [_core.LIMIT, _core.VERSION, _core.__doc__, _text.ready, Counter().__class__.__name__]


def check_escape():
    return attempts(_text.escape, ("a<b&c",), ("plain",), ("é<",), ("€&",), ("😀<x",), ("",), (1,), ("\0<",))


def check_text():
    return attempts(_text.text_info, ("abc",), ("é€😀",), ("",), ("a\0",), ("\ud800",), (1,)) + attempts(
        _text.text_tools, ("banana", "an"), ("é€😀x", "€"), ("a", ""), ("a", 1)
    ) + attempts(_text.formats, ("é",), (None,), ([1, "x"],))


def check_bytes():
    return attempts(_text.reverse_bytes, (b"abc",), (b"",), (b"a\0b",), ("abc",), (b"12345678",)) + attempts(
        _text.shrink_bytes, (3,), (0,), (10,)
    ) + attempts(_text.decode, (b"abc",), ("é€".encode(),), (b"\xff",), (b"\xffa", "replace"), (b"\xffa", "ignore"), (b"a\0b",))


CHECKS = [
    check_numbers, check_gcd, check_text_arguments, check_objects, check_nested, check_keywords, check_converted, check_calls,
    check_kinds, check_integers, check_arithmetic, check_containers, check_calls_back, check_errors, check_references,
    check_module, check_escape, check_text, check_bytes,
]


def results():
    out = []
    for check in CHECKS:
        name = check.__name__[6:]
        for number, value in enumerate(check()):
            out.append(f"{name} {number}: {value}")
    return "\n".join(out)
