# Stand-in for `ctypes`. Modules that only declare the functions of a system
# library can be imported. Calling such a function is refused. This code is not
# from CPython.
function(lib) {
  '
def _refuse(what):
    raise NotImplementedError(f"pyrt does not support {what}: it cannot call system libraries")


class _CData:
    pass


class _SimpleCData(_CData):
    def __init__(self, value=None):
        self.value = value

    @classmethod
    def in_dll(cls, library, name):
        return _InLibrary(name)


class _InLibrary(_CData):
    def __init__(self, name):
        self._name = name

    @property
    def value(self):
        _refuse(f"the variable {self._name!r}")


class Structure(_CData):
    def __init__(self, *args, **kwargs):
        _refuse(f"the ctypes structure {type(self).__name__!r}")


class Union(Structure):
    pass


class _Pointer(_CData):
    def __init__(self, *args):
        _refuse("ctypes pointers")


_pointer_types = {}


def POINTER(cls):
    if cls is None:
        return c_void_p
    if cls not in _pointer_types:
        _pointer_types[cls] = type(f"LP_{cls.__name__}", (_Pointer,), {"_type_": cls})
    return _pointer_types[cls]


class _FuncPtr(_CData):
    argtypes = None
    restype = None
    errcheck = None

    def __init__(self, name):
        self.__name__ = name

    def __call__(self, *args):
        if self.__name__ == "GetStdHandle" and len(args) == 1 and args[0] in (-10, -11, -12):
            # Only good as an argument of functions that are refused.
            return args[0]
        _refuse(f"the function {self.__name__!r}")


class CDLL:
    def __init__(self, name, mode=0, handle=None, use_errno=False, use_last_error=False, winmode=None):
        self._name = name

    def __getattr__(self, name):
        if name.startswith("__") and name.endswith("__"):
            raise AttributeError(name)
        func = _FuncPtr(name)
        setattr(self, name, func)
        return func


class WinDLL(CDLL):
    pass


class OleDLL(CDLL):
    pass


class LibraryLoader:
    def __init__(self, dlltype):
        self._dlltype = dlltype

    def __getattr__(self, name):
        if name.startswith("_"):
            raise AttributeError(name)
        dll = self._dlltype(name)
        setattr(self, name, dll)
        return dll

    def LoadLibrary(self, name):
        return self._dlltype(name)


cdll = LibraryLoader(CDLL)
windll = LibraryLoader(WinDLL)
oledll = LibraryLoader(OleDLL)
pythonapi = CDLL("pythonapi")


def CFUNCTYPE(restype, *argtypes, use_errno=False, use_last_error=False):
    def declare(target):
        if not (isinstance(target, tuple) and len(target) >= 2):
            _refuse("ctypes callbacks")
        func = _FuncPtr(target[0])
        func.restype, func.argtypes = restype, argtypes
        return func
    return declare


WINFUNCTYPE = PYFUNCTYPE = CFUNCTYPE


class Array(_CData):
    def __init__(self, *args):
        _refuse("ctypes arrays")


class py_object(_SimpleCData):
    pass


def byref(obj, offset=0):
    _refuse("ctypes pointers")

' |>
    paste0(paste(sprintf(
      "class %s(_SimpleCData):\n    pass\n\n",
      c("c_bool", "c_char", "c_wchar", "c_byte", "c_ubyte", "c_short", "c_ushort", "c_int", "c_uint", "c_long",
        "c_ulong", "c_longlong", "c_ulonglong", "c_float", "c_double", "c_char_p", "c_wchar_p", "c_void_p")
    ), collapse = "\n"), '
c_int8 = c_byte
c_uint8 = c_ubyte
c_int16 = c_short
c_uint16 = c_ushort
c_int32 = c_int
c_uint32 = c_uint
c_int64 = c_longlong
c_uint64 = c_ulonglong
c_size_t = c_ulonglong
c_ssize_t = c_longlong

# ctypes.wintypes
BYTE = c_ubyte
WORD = c_ushort
DWORD = ULONG = c_ulong
BOOL = LONG = c_long
INT = c_int
UINT = c_uint
HANDLE = HWND = HMODULE = HINSTANCE = HKEY = LPVOID = LPCVOID = c_void_p
LPSTR = LPCSTR = c_char_p
LPWSTR = LPCWSTR = c_wchar_p


class FILETIME(Structure):
    _fields_ = [("dwLowDateTime", DWORD), ("dwHighDateTime", DWORD)]


LPFILETIME = PFILETIME = POINTER(FILETIME)
LPDWORD = PDWORD = POINTER(DWORD)
')
}
