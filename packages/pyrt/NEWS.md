# pyrt 0.4.0

## Breaking changes

* `async` functions return coroutines, as in Python. They used to run straight through when called. Run them with `asyncio.run()`.
* `callable()` looks at the class of an object only, `len()` of an iterator is an error, and `map()` and `filter()` go on after an exception, all as in Python.
* Text with the private characters U+10D7FF to U+10DFFF is refused, because `pyrt` uses them for characters that R cannot store.
* `butter()`, `lfilter()`, `filtfilt()`, `welch()`, `periodogram()` and `spectrogram()` of `scipy.signal` raise `NotImplementedError`. They were placeholders that returned wrong results: `butter()` gave the same coefficients for every filter, the two filters returned their input, and the other three returned ones.
* The small `pandas` part raises `NotImplementedError` for what it does not support. It used to go on with wrong results, for example for missing values, for a `DataFrame` made from rows, for `==`, for arithmetic with different labels and for setting `columns`. Wrong lengths, unknown labels and the truth value of a `Series` raise the errors of pandas. `isinstance()`, `in` and `copy()` work.

## New features

* `asyncio`, `threading`, `concurrent.futures`, `contextvars`, `sched` and `signal`. Threads run one at a time: a thread runs until it waits or ends, and then the others continue.
* `subprocess` runs programs, with pipes, timeouts and `Popen`. `os.pipe()` and the related file functions work.
* `sys.meta_path` importers written in Python work, and `importlib.util` has `spec_from_loader()`. `pdb` can be imported and its `Pdb` derived from, but it cannot debug.
* C and Rust extension modules that `pyport` 0.4.0 converts. `py_c_module()` makes a module from their functions.
* `email` with all its parts, `smtplib`, `socketserver`, `http.server`, `socket.gethostbyaddr()` and `socket.getnameinfo()`.
* `xml.etree`, `xml.dom`, `xml.sax`, `plistlib`, `pickle`, `shelve`, `dbm.dumb`, `wave` and `zoneinfo`.
* `unittest`, `optparse`, `getopt`, `cmd`, `getpass`, `fileinput`, `filecmp`, `linecache`, `timeit` and `cmath`.
* `ast` has the node classes, `NodeVisitor`, `dump()` and `unparse()`, but not `parse()`. `re` has its parser modules.
* `hashlib` has SHA-3, SHAKE and BLAKE2, `bisect` has `key=`, `functools` has `partialmethod()`, `shutil` has `which()`, and `weakref` has `proxy()`.
* `traceback` has `TracebackException` and shows chained exceptions and exception groups.
* Text can hold the NUL character and lone surrogates, and the error handlers `surrogateescape` and `surrogatepass` work. Text with NUL cannot be printed to the console.
* `locals()`, `vars()` and `dir()` without arguments, through the new function `py_locals()`.
* `datetime` supports `fold`, `bytes` support `%` formatting, and classes support `__getattribute__()`, `__delattr__()` and type parameters.
* Classes can derive from `types.ModuleType`. `typing` has `ForwardRef` and the bounds of `TypeVar`.

## Performance

* Modules of the standard library load 6 to 10 times as fast as with 0.3.0, for example `argparse` in 0.5 instead of 4 seconds, because R no longer compiles code that runs only once. This also applies to the modules of generated packages.
* Creating objects, lambdas, slices, string indexing and formatting are faster. In the nine benchmarks below, CPython is still about 50 to 850 times faster.

## Fixes

* Sets of numbers print and iterate in the order of CPython. The order of sets of text is stable, but differs from CPython, where it changes from run to run.
* The text form of objects, functions and classes matches CPython, including qualified names.
* Built-in methods work when they are called on an instance of a subclass, as in `dict.update(self, ...)`, and can be used as attributes of a class.
* `__new__()` can return an instance of a subclass, whose own `__init__()` then runs.
* `functools.wraps()` and `update_wrapper()` take `assigned` and `updated`, and work on objects that act as functions.
* Generators with many statements no longer reach the limit on nested calls.
* Regular expressions keep their flags, compare equal, and find the right place in text with emoji on Windows.
* `raise ... from None` hides the earlier exception, and exceptions can have attributes.
* `getattr()` and similar functions accept names of classes derived from `str`.
* `time.sleep()` accepts subclasses of `float`.
* `with` on an object that is no context manager raises `TypeError`.
* Operators and built-in functions look up special methods on the class of an object, so `__getattr__()` no longer answers for them.
* Metaclasses can call `type.__new__()` and define `__prepare__()`, as long as it returns an empty dict. Other results raise an error.
* `io.TextIOWrapper` calls the methods that a subclass of a buffer overrides, and writes a byte order mark only once.
* Dates, decimals, fractions, patterns, enums and other values can be copied and pickled.
* More error messages match those of CPython.

# pyrt 0.3.0

## Performance

* Arithmetic, comparisons, truth tests, item access and iteration are much faster. In nine small benchmarks, converted code runs 1.2 to 35 times as fast as with 0.2.0. CPython is still about 60 to 1,100 times faster in the same benchmarks.

## New features

* New modules in `py_stdlib()`: `colorsys`, `graphlib`, `inspect` (signatures and members), `pprint`, `secrets`, `statistics`, `tomllib` and `uuid`.
* `json` has the classes `JSONEncoder` and `JSONDecoder`, and the `cls` argument.
* `random` has `gammavariate()`, `betavariate()`, `vonmisesvariate()`, `paretovariate()`, `weibullvariate()`, `binomialvariate()`, `randbytes()`, `SystemRandom` and `sample(counts=)`.
* `heapq` has `merge(key=, reverse=)` and the functions for max-heaps.
* `contextlib` has `ContextDecorator`, `redirect_stdout()`, `redirect_stderr()` and `chdir()`. Context managers made with `@contextmanager` also work as decorators.
* `math` and `operator` have the functions they lacked, `pathlib` can read and write files and folders, and `string` has `Template` and `Formatter`.
* `except*`, `functools.singledispatch()` with annotations, and `typing.get_type_hints()`.

## Fixes

* `format()` and f-strings follow CPython for all format specifications. For example, `f"{1234567.891:,}"` gave `1.23457e+06`.
* Division of complex numbers no longer drops the imaginary part. Arithmetic with complex numbers keeps signed zeros.
* `Counter` objects compare by their counts, and support `&`, `|` and unary `+` and `-`.
* Heaps have the same order of elements as in CPython.
* `json.dumps(skipkeys=True)` leaves out keys of other types instead of raising an error.
* `functools.lru_cache()` forgets the least recently used results, and `cache_info()` counts calls.
* Changing the size of a dictionary or set during iteration raises `RuntimeError`.
* `sys.stdout` can be replaced, and `print()` follows it.
* String methods use the Unicode tables of Python 3.14 for case, digits and character classes.
* Importing `zipfile._path` before `zipfile` no longer leaves `zipfile.Path` unusable. A module now always loads after its package.
* Nested calls reach more levels before `RecursionError`: a recursive method about 600 instead of 500.
* More error messages match those of CPython.

# pyrt 0.2.0

## New features

* New modules in `py_stdlib()`: `typing`, `abc`, `numbers`, `types` (`SimpleNamespace`), `warnings`, `contextlib`, `collections.abc`, `io`, `os`, `os.path`, `ntpath`, `posixpath`, `shutil`, `struct`, `array`, `base64`, `binascii`, `codecs`, `textwrap`, `unicodedata`, `time`, `logging`, `gettext`, `pathlib` (pure paths), `urllib.parse`, `email` (messages and parsing), `platform`, `keyword`, `ast` (`literal_eval()`) and `builtins`. `functools`, `collections`, `re`, `json`, `dataclasses`, `enum` and `math` cover more of their Python counterparts.
* `open()` and the classes of `io` read and write text and binary files. The default encoding is always UTF-8, output is written at once instead of being buffered, and file descriptors and `opener` are not supported.
* `bytearray`, `memoryview`, all methods of `bytes`, and more text encodings (`encode()` and `decode()`). `input()` reads from the console.
* `fractions.Fraction`, and `shlex`.
* Modules for the network: `socket` (TCP), `ssl`, `select`, `selectors`, `http.client`, `http.cookies`, `http.cookiejar`, `urllib.request`, `urllib.error`, `xmlrpc.client`, `netrc` and `ipaddress`. `ssl` needs OpenSSL 1.1.1 or later when `pyrt` is built; without it, importing `ssl` raises `ModuleNotFoundError`.
* Modules for files and archives: `zipfile`, `tarfile`, `gzip`, `zlib`, `csv`, `configparser`, `tempfile`, `glob`, `fnmatch`, `stat` and `mimetypes`. Temporary files go to the temporary folder of the R session.
* `argparse`, `calendar`, `copyreg`, `difflib`, `hashlib`, `hmac`, `html`, `html.parser`, `pkgutil`, `importlib.resources`, `queue`, `quopri`, `reprlib`, `token`, `tokenize`, `traceback`, `atexit`, `gc` and `weakref`. Callbacks of weak references run when R collects garbage.
* `decimal`, with contexts, signals, all rounding modes and formatting. `exp()`, `ln()`, `log10()`, the logical operations and powers that are not whole raise an error.
* `ExceptionGroup` and `BaseExceptionGroup`, `str.format_map()`, and `asdict()` and `astuple()` of `dataclasses` with a factory. `compile()` only accepts simple boolean expressions.
* `datetime` is rewritten. It has time zones, ISO parsing, full `timedelta` arithmetic and Python's error messages. `fold` is not supported.
* `str.format()` follows Python more closely.
* Classes derived from `typing.NamedTuple` or `namedtuple()` can have methods, including operators such as `__eq__()`.
* Classes can derive from built-in types (`list`, `dict`, `str`, `int`, ...) and from the `collections` types, and can have a custom metaclass. `type()` with three arguments creates a class.
* `enum` has `Flag`, `IntFlag`, `StrEnum`, `EnumMeta`, mixed-in types and `Enum("Name", "A B")`.
* `dataclasses` has keyword-only fields and `fields()`. `copy` handles objects that contain themselves, `__copy__()` and `__deepcopy__()`.
* Abstract classes cannot be instantiated until all abstract methods are implemented.
* New functions that code generated by `pyport` 0.2.0 calls, for argument checks, `try`/`with` blocks, generators, augmented assignment, `global` variables, imports and package modules.

## System requirements

* `pyrt` now links to zlib and, if present, to OpenSSL.

## Fixes

* Numbers match CPython in more cases: `%`, `//` and `divmod()` on floats (`1 % 0.1` returned 0), comparisons of large integers with floats, formatting with more than 17 digits on Windows, `int()` of large floats, `hash()` of floats, and `random.seed()` with a float.
* Text converts to the nearest `float` on every platform, in `float()`, `complex()`, `json`, `ast.literal_eval()`, `round()` and `repr()`. R's own conversion is off in the last digit for a few numbers, such as `93.617089`, and for many on Macs with Apple Silicon, where it also turned the largest numbers into infinity.
* `float()` rejects text that only R reads as a number, such as `"0x10"` and `"1__0"`, and rounds large integers to the nearest number instead of towards zero.
* `repr()` escapes characters that cannot be printed.
* Many operations that returned a different result from Python without an error now match it. Among them are `==` and `is` on classes, `any()` and `all()` (which now stop early), reversed slices and case conversion of emoji.
* `slice` objects keep and show their original parts, and compare by them.
* Functions that are written in C in Python, such as `len()`, `math.floor()` and `select.select()`, do not become methods when a class has them as attributes.
* On Linux and macOS, a file that is open still works after its name is deleted, as `tempfile.TemporaryFile()` does.
* Functions of modules have a `__name__` when `pyrt` is installed with source references.
* An optional module of a package that cannot be imported no longer gives its warnings when the package loads. They come when code imports it.
* Unsupported modules raise an error that names them, instead of being ignored. The error comes when they are used, not when they are imported.
* Operators evaluate their operands first, so recursive functions reach deeper before R stops them.

# pyrt 0.1.1

* Compiled routines are registered with `R_forceSymbols()`, to address the `forceSymbols` NOTE in the CRAN checks.

# pyrt 0.1.0

* Initial CRAN release of `pyrt`: standalone Python runtime semantics for R packages generated by `pyport` without any Python installation.
* Reference-semantics mutable containers (`py_list`, `py_dict`, `py_set`) and immutable `py_tuple`.
* Arbitrary-precision integers backed by `gmp::bigz` with automatic 32-bit `integer` demotion, Python floor division (`//`), modulo (`%`), and two's-complement bitwise operations.
* C3-linearized multiple-inheritance class system (`py_class`, `py_super`, `py_property`, `py_staticmethod`, `py_classmethod`).
* CPS trampoline generators (`py_generator`, `py_bounce`, `py_yield`) and fast range loop helper (`py_range_seq`).
* Bit-exact CPython 3.12 `random` (`MT19937` + `SHA-512` `version=2` seeding) and NumPy `RandomState` (`MT19937`) and `default_rng` (`PCG64` + `SeedSequence`) implemented in C.
* Curated Python standard library (`math`, `itertools`, `functools`, `operator`, `collections`, `re`, `json`, `copy`, `bisect`, `heapq`, `string`, `datetime`, `dataclasses`, `enum`, `random`, `sys`) plus `numpy`, `scipy`, and `pandas` bridges (`py_ndarray`, `np$einsum`, multi-axis reductions, N-D broadcasting).
