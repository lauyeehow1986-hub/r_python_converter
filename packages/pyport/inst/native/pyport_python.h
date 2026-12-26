/* The part of the C API of 'Python' that converted C extensions can use.
 * Generated packages contain this file and 'pyport_python.c', which implement
 * it with 'R' objects and functions of the package 'pyrt'. */
#ifndef PYPORT_PYTHON_H
#define PYPORT_PYTHON_H

#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#ifndef STRICT_R_HEADERS
#define STRICT_R_HEADERS
#endif
#include <ctype.h>
#include <errno.h>
#include <limits.h>
#include <math.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#ifdef __cplusplus
extern "C" {
#endif

/* A 'PyObject' is an 'R' object. A type is one, too. */
typedef struct SEXPREC PyObject;
typedef struct SEXPREC PyTypeObject;
typedef ptrdiff_t Py_ssize_t;
typedef Py_ssize_t Py_hash_t;
typedef uint32_t Py_UCS4;
typedef uint16_t Py_UCS2;
typedef uint8_t Py_UCS1;
#define PY_SSIZE_T_MAX PTRDIFF_MAX
#define PY_SSIZE_T_MIN PTRDIFF_MIN
#define PY_LONG_LONG long long

#define PY_MAJOR_VERSION 3
#define PY_MINOR_VERSION 14
#define PY_MICRO_VERSION 0
#define PY_VERSION_HEX 0x030E00F0
#define PY_VERSION "3.14.0"

#define PyDoc_STR(text) text
#define PyDoc_VAR(name) static const char name[]
#define PyDoc_STRVAR(name, text) PyDoc_VAR(name) = PyDoc_STR(text)
#ifdef __cplusplus
#define PyMODINIT_FUNC extern "C" PyObject *
#else
#define PyMODINIT_FUNC PyObject *
#endif
#define PyAPI_FUNC(type) type
#define Py_UNUSED(name) pyport_unused_##name __attribute__((unused))
#define Py_MIN(x, y) (((x) > (y)) ? (y) : (x))
#define Py_MAX(x, y) (((x) > (y)) ? (x) : (y))
#define Py_ABS(x) ((x) < 0 ? -(x) : (x))
#define Py_ARRAY_LENGTH(array) (sizeof(array) / sizeof((array)[0]))
#define Py_STRINGIFY(x) #x
#define Py_CHARMASK(c) ((unsigned char)((c) & 0xff))
#define Py_IS_NAN(x) isnan(x)
#define Py_IS_INFINITY(x) isinf(x)
#define Py_IS_FINITE(x) isfinite(x)
#define Py_HUGE_VAL HUGE_VAL
#define Py_NAN ((double)NAN)
#define Py_INFINITY ((double)INFINITY)
#define Py_ISALPHA(c) (isalpha(Py_CHARMASK(c)) != 0)
#define Py_ISALNUM(c) (isalnum(Py_CHARMASK(c)) != 0)
#define Py_ISDIGIT(c) (isdigit(Py_CHARMASK(c)) != 0)
#define Py_ISXDIGIT(c) (isxdigit(Py_CHARMASK(c)) != 0)
#define Py_ISSPACE(c) (isspace(Py_CHARMASK(c)) != 0)
#define Py_ISUPPER(c) (isupper(Py_CHARMASK(c)) != 0)
#define Py_ISLOWER(c) (islower(Py_CHARMASK(c)) != 0)
#define Py_TOLOWER(c) tolower(Py_CHARMASK(c))
#define Py_TOUPPER(c) toupper(Py_CHARMASK(c))
#define PyOS_snprintf snprintf
#define PyOS_vsnprintf vsnprintf
#define Py_MATH_PI 3.14159265358979323846
#define Py_MATH_E 2.7182818284590452354
#define Py_BEGIN_ALLOW_THREADS {
#define Py_END_ALLOW_THREADS }
#define Py_BLOCK_THREADS
#define Py_UNBLOCK_THREADS

/* Reference counts keep objects that C code owns from being freed by 'R'. */
void Py_IncRef(PyObject *op);
void Py_DecRef(PyObject *op);
PyObject *Py_NewRef(PyObject *op);
PyObject *Py_XNewRef(PyObject *op);
#define Py_INCREF(op) Py_IncRef((PyObject *)(op))
#define Py_XINCREF(op) Py_IncRef((PyObject *)(op))
#define Py_DECREF(op) Py_DecRef((PyObject *)(op))
#define Py_XDECREF(op) Py_DecRef((PyObject *)(op))
#define Py_NewRef(op) Py_NewRef((PyObject *)(op))
#define Py_XNewRef(op) Py_XNewRef((PyObject *)(op))
#define Py_CLEAR(op) do { PyObject *pyport_old = (PyObject *)(op); (op) = NULL; Py_DecRef(pyport_old); } while (0)
#define Py_SETREF(dst, src) do { PyObject *pyport_old = (PyObject *)(dst); (dst) = (src); Py_DecRef(pyport_old); } while (0)
#define Py_XSETREF(dst, src) Py_SETREF(dst, src)

#define Py_None R_NilValue
extern SEXP pyport_true, pyport_false;
#define Py_True pyport_true
#define Py_False pyport_false
#define Py_NotImplemented pyport_builtin("NotImplemented")
#define Py_Is(x, y) ((x) == (y))
#define Py_IsNone(x) ((x) == Py_None)
#define Py_IsTrue(x) ((x) == Py_True)
#define Py_IsFalse(x) ((x) == Py_False)
#define Py_RETURN_NONE return Py_None
#define Py_RETURN_TRUE return Py_True
#define Py_RETURN_FALSE return Py_False
#define Py_RETURN_NOTIMPLEMENTED return Py_NewRef(Py_NotImplemented)

/* A built-in object of 'Python', such as a type. It is never freed. */
PyObject *pyport_builtin(const char *name);

#define PyBaseObject_Type (*pyport_builtin("object"))
#define PyType_Type (*pyport_builtin("type"))
#define PyLong_Type (*pyport_builtin("int"))
#define PyBool_Type (*pyport_builtin("bool"))
#define PyFloat_Type (*pyport_builtin("float"))
#define PyComplex_Type (*pyport_builtin("complex"))
#define PyUnicode_Type (*pyport_builtin("str"))
#define PyBytes_Type (*pyport_builtin("bytes"))
#define PyByteArray_Type (*pyport_builtin("bytearray"))
#define PyList_Type (*pyport_builtin("list"))
#define PyTuple_Type (*pyport_builtin("tuple"))
#define PyDict_Type (*pyport_builtin("dict"))
#define PySet_Type (*pyport_builtin("set"))
#define PyFrozenSet_Type (*pyport_builtin("frozenset"))
#define PyType_Check(op) pyport_is((PyObject *)(op), "type")
/* The name of a type. The converter replaces 'type->tp_name' by this. */
const char *_PyType_Name(PyTypeObject *type);

#define PyExc_BaseException pyport_builtin("BaseException")
#define PyExc_Exception pyport_builtin("Exception")
#define PyExc_ArithmeticError pyport_builtin("ArithmeticError")
#define PyExc_AssertionError pyport_builtin("AssertionError")
#define PyExc_AttributeError pyport_builtin("AttributeError")
#define PyExc_BufferError pyport_builtin("BufferError")
#define PyExc_DeprecationWarning pyport_builtin("DeprecationWarning")
#define PyExc_EOFError pyport_builtin("EOFError")
#define PyExc_FloatingPointError pyport_builtin("FloatingPointError")
#define PyExc_ImportError pyport_builtin("ImportError")
#define PyExc_IndexError pyport_builtin("IndexError")
#define PyExc_KeyError pyport_builtin("KeyError")
#define PyExc_LookupError pyport_builtin("LookupError")
#define PyExc_MemoryError pyport_builtin("MemoryError")
#define PyExc_NameError pyport_builtin("NameError")
#define PyExc_NotImplementedError pyport_builtin("NotImplementedError")
#define PyExc_OSError pyport_builtin("OSError")
#define PyExc_IOError pyport_builtin("OSError")
#define PyExc_OverflowError pyport_builtin("OverflowError")
#define PyExc_RecursionError pyport_builtin("RecursionError")
#define PyExc_RuntimeError pyport_builtin("RuntimeError")
#define PyExc_RuntimeWarning pyport_builtin("RuntimeWarning")
#define PyExc_StopIteration pyport_builtin("StopIteration")
#define PyExc_SystemError pyport_builtin("SystemError")
#define PyExc_TypeError pyport_builtin("TypeError")
#define PyExc_UnicodeError pyport_builtin("UnicodeError")
#define PyExc_UserWarning pyport_builtin("UserWarning")
#define PyExc_ValueError pyport_builtin("ValueError")
#define PyExc_ZeroDivisionError pyport_builtin("ZeroDivisionError")

/* ---- Memory ---- */
void *PyMem_Malloc(size_t size);
void *PyMem_Calloc(size_t count, size_t size);
void *PyMem_Realloc(void *memory, size_t size);
void PyMem_Free(void *memory);
#define PyMem_RawMalloc PyMem_Malloc
#define PyMem_RawCalloc PyMem_Calloc
#define PyMem_RawRealloc PyMem_Realloc
#define PyMem_RawFree PyMem_Free
#define PyMem_MALLOC PyMem_Malloc
#define PyMem_REALLOC PyMem_Realloc
#define PyMem_FREE PyMem_Free
#define PyObject_Malloc PyMem_Malloc
#define PyObject_Calloc PyMem_Calloc
#define PyObject_Realloc PyMem_Realloc
#define PyObject_Free PyMem_Free
#define PyMem_New(type, count) \
  (((size_t)(count) > PY_SSIZE_T_MAX / sizeof(type)) ? NULL : (type *)PyMem_Malloc((count) * sizeof(type)))
#define PyMem_Resize(memory, type, count) \
  ((memory) = ((size_t)(count) > PY_SSIZE_T_MAX / sizeof(type)) \
     ? NULL : (type *)PyMem_Realloc((memory), (count) * sizeof(type)))
#define PyMem_NEW PyMem_New
#define PyMem_RESIZE PyMem_Resize
#define PyMem_Del PyMem_Free
#define PyMem_DEL PyMem_Free

/* ---- Exceptions ---- */
void PyErr_SetString(PyObject *type, const char *message);
void PyErr_SetObject(PyObject *type, PyObject *value);
void PyErr_SetNone(PyObject *type);
PyObject *PyErr_Format(PyObject *type, const char *format, ...);
PyObject *PyErr_FormatV(PyObject *type, const char *format, va_list args);
PyObject *PyErr_NoMemory(void);
int PyErr_BadArgument(void);
PyObject *PyErr_Occurred(void);
void PyErr_Clear(void);
int PyErr_ExceptionMatches(PyObject *type);
int PyErr_GivenExceptionMatches(PyObject *given, PyObject *type);
PyObject *PyErr_GetRaisedException(void);
void PyErr_SetRaisedException(PyObject *exception);
void PyErr_Fetch(PyObject **type, PyObject **value, PyObject **traceback);
void PyErr_Restore(PyObject *type, PyObject *value, PyObject *traceback);
void PyErr_NormalizeException(PyObject **type, PyObject **value, PyObject **traceback);
PyObject *PyErr_NewException(const char *name, PyObject *base, PyObject *dict);
PyObject *PyErr_NewExceptionWithDoc(const char *name, const char *doc, PyObject *base, PyObject *dict);
int PyErr_WarnEx(PyObject *category, const char *message, Py_ssize_t stack_level);
int PyErr_WarnFormat(PyObject *category, Py_ssize_t stack_level, const char *format, ...);
int PyErr_CheckSignals(void);
#define Py_EnterRecursiveCall(where) 0
#define Py_LeaveRecursiveCall() ((void)0)

/* ---- Numbers ---- */
int pyport_is(PyObject *op, const char *type);
int pyport_is_exact(PyObject *op, const char *type);
#define PyLong_Check(op) pyport_is((PyObject *)(op), "int")
#define PyLong_CheckExact(op) pyport_is_exact((PyObject *)(op), "int")
#define PyBool_Check(op) pyport_is((PyObject *)(op), "bool")
#define PyFloat_Check(op) pyport_is((PyObject *)(op), "float")
#define PyFloat_CheckExact(op) pyport_is_exact((PyObject *)(op), "float")
#define PyComplex_Check(op) pyport_is((PyObject *)(op), "complex")
PyObject *PyLong_FromLong(long value);
PyObject *PyLong_FromUnsignedLong(unsigned long value);
PyObject *PyLong_FromLongLong(long long value);
PyObject *PyLong_FromUnsignedLongLong(unsigned long long value);
PyObject *PyLong_FromSsize_t(Py_ssize_t value);
PyObject *PyLong_FromSize_t(size_t value);
PyObject *PyLong_FromDouble(double value);
PyObject *PyLong_FromString(const char *text, char **end, int base);
long PyLong_AsLong(PyObject *op);
int PyLong_AsInt(PyObject *op);
long PyLong_AsLongAndOverflow(PyObject *op, int *overflow);
long long PyLong_AsLongLong(PyObject *op);
long long PyLong_AsLongLongAndOverflow(PyObject *op, int *overflow);
unsigned long PyLong_AsUnsignedLong(PyObject *op);
unsigned long long PyLong_AsUnsignedLongLong(PyObject *op);
unsigned long PyLong_AsUnsignedLongMask(PyObject *op);
unsigned long long PyLong_AsUnsignedLongLongMask(PyObject *op);
Py_ssize_t PyLong_AsSsize_t(PyObject *op);
size_t PyLong_AsSize_t(PyObject *op);
double PyLong_AsDouble(PyObject *op);
PyObject *PyFloat_FromDouble(double value);
PyObject *PyFloat_FromString(PyObject *op);
double PyFloat_AsDouble(PyObject *op);
#define PyFloat_AS_DOUBLE(op) PyFloat_AsDouble((PyObject *)(op))
#define Py_RETURN_NAN return PyFloat_FromDouble(Py_NAN)
PyObject *PyBool_FromLong(long value);
PyObject *PyComplex_FromDoubles(double real, double imag);
double PyComplex_RealAsDouble(PyObject *op);
double PyComplex_ImagAsDouble(PyObject *op);

int PyNumber_Check(PyObject *op);
int PyIndex_Check(PyObject *op);
PyObject *PyNumber_Add(PyObject *a, PyObject *b);
PyObject *PyNumber_Subtract(PyObject *a, PyObject *b);
PyObject *PyNumber_Multiply(PyObject *a, PyObject *b);
PyObject *PyNumber_MatrixMultiply(PyObject *a, PyObject *b);
PyObject *PyNumber_TrueDivide(PyObject *a, PyObject *b);
PyObject *PyNumber_FloorDivide(PyObject *a, PyObject *b);
PyObject *PyNumber_Remainder(PyObject *a, PyObject *b);
PyObject *PyNumber_Divmod(PyObject *a, PyObject *b);
PyObject *PyNumber_Power(PyObject *a, PyObject *b, PyObject *modulo);
PyObject *PyNumber_And(PyObject *a, PyObject *b);
PyObject *PyNumber_Or(PyObject *a, PyObject *b);
PyObject *PyNumber_Xor(PyObject *a, PyObject *b);
PyObject *PyNumber_Lshift(PyObject *a, PyObject *b);
PyObject *PyNumber_Rshift(PyObject *a, PyObject *b);
PyObject *PyNumber_Negative(PyObject *op);
PyObject *PyNumber_Positive(PyObject *op);
PyObject *PyNumber_Absolute(PyObject *op);
PyObject *PyNumber_Invert(PyObject *op);
PyObject *PyNumber_Long(PyObject *op);
PyObject *PyNumber_Float(PyObject *op);
PyObject *PyNumber_Index(PyObject *op);
Py_ssize_t PyNumber_AsSsize_t(PyObject *op, PyObject *overflow);

/* ---- Text and bytes ---- */
#define PyUnicode_Check(op) pyport_is((PyObject *)(op), "str")
#define PyUnicode_CheckExact(op) pyport_is_exact((PyObject *)(op), "str")
PyObject *PyUnicode_FromString(const char *text);
PyObject *PyUnicode_FromStringAndSize(const char *text, Py_ssize_t size);
PyObject *PyUnicode_FromFormat(const char *format, ...);
PyObject *PyUnicode_FromFormatV(const char *format, va_list args);
PyObject *PyUnicode_FromObject(PyObject *op);
PyObject *PyUnicode_FromOrdinal(int ordinal);
PyObject *PyUnicode_InternFromString(const char *text);
#define PyUnicode_InternInPlace(op) ((void)(op))
PyObject *PyUnicode_DecodeUTF8(const char *text, Py_ssize_t size, const char *errors);
PyObject *PyUnicode_DecodeASCII(const char *text, Py_ssize_t size, const char *errors);
PyObject *PyUnicode_DecodeLatin1(const char *text, Py_ssize_t size, const char *errors);
PyObject *PyUnicode_Decode(const char *text, Py_ssize_t size, const char *encoding, const char *errors);
PyObject *PyUnicode_AsUTF8String(PyObject *op);
PyObject *PyUnicode_AsASCIIString(PyObject *op);
PyObject *PyUnicode_AsLatin1String(PyObject *op);
PyObject *PyUnicode_AsEncodedString(PyObject *op, const char *encoding, const char *errors);
const char *PyUnicode_AsUTF8(PyObject *op);
const char *PyUnicode_AsUTF8AndSize(PyObject *op, Py_ssize_t *size);
Py_ssize_t PyUnicode_GetLength(PyObject *op);
#define PyUnicode_GET_LENGTH(op) PyUnicode_GetLength((PyObject *)(op))
#define PyUnicode_READY(op) 0
#define PyUnicode_IS_READY(op) 1
Py_UCS4 PyUnicode_ReadChar(PyObject *op, Py_ssize_t index);
#define PyUnicode_READ_CHAR(op, index) PyUnicode_ReadChar((PyObject *)(op), (index))
PyObject *PyUnicode_Concat(PyObject *a, PyObject *b);
PyObject *PyUnicode_Join(PyObject *separator, PyObject *items);
PyObject *PyUnicode_Substring(PyObject *op, Py_ssize_t start, Py_ssize_t end);
PyObject *PyUnicode_Split(PyObject *op, PyObject *separator, Py_ssize_t max);
PyObject *PyUnicode_Replace(PyObject *op, PyObject *old, PyObject *replacement, Py_ssize_t max);
PyObject *PyUnicode_Format(PyObject *format, PyObject *args);
int PyUnicode_Contains(PyObject *op, PyObject *part);
int PyUnicode_Compare(PyObject *a, PyObject *b);
int PyUnicode_CompareWithASCIIString(PyObject *op, const char *text);
int PyUnicode_EqualToUTF8(PyObject *op, const char *text);

/* Direct access to the characters of a string. */
typedef int PyUnicode_Kind;
#define PyUnicode_1BYTE_KIND 1
#define PyUnicode_2BYTE_KIND 2
#define PyUnicode_4BYTE_KIND 4
int pyport_text_kind(PyObject *op);
void *pyport_text_data(PyObject *op);
Py_UCS4 pyport_text_max(PyObject *op);
PyObject *PyUnicode_New(Py_ssize_t size, Py_UCS4 max);
PyObject *PyUnicode_FromKindAndData(int kind, const void *data, Py_ssize_t size);
#define PyUnicode_KIND(op) pyport_text_kind((PyObject *)(op))
#define PyUnicode_DATA(op) pyport_text_data((PyObject *)(op))
#define PyUnicode_1BYTE_DATA(op) ((Py_UCS1 *)PyUnicode_DATA(op))
#define PyUnicode_2BYTE_DATA(op) ((Py_UCS2 *)PyUnicode_DATA(op))
#define PyUnicode_4BYTE_DATA(op) ((Py_UCS4 *)PyUnicode_DATA(op))
#define PyUnicode_MAX_CHAR_VALUE(op) pyport_text_max((PyObject *)(op))
#define PyUnicode_IS_ASCII(op) (pyport_text_max((PyObject *)(op)) == 127)
#define PyUnicode_IS_COMPACT_ASCII(op) PyUnicode_IS_ASCII(op)
#define PyUnicode_READ(kind, data, index) \
  ((Py_UCS4)((kind) == 1 ? ((const Py_UCS1 *)(data))[(index)] \
             : (kind) == 2 ? ((const Py_UCS2 *)(data))[(index)] : ((const Py_UCS4 *)(data))[(index)]))
#define PyUnicode_WRITE(kind, data, index, value) \
  do { \
    if ((kind) == 1) ((Py_UCS1 *)(data))[(index)] = (Py_UCS1)(value); \
    else if ((kind) == 2) ((Py_UCS2 *)(data))[(index)] = (Py_UCS2)(value); \
    else ((Py_UCS4 *)(data))[(index)] = (Py_UCS4)(value); \
  } while (0)

#define PyBytes_Check(op) pyport_is((PyObject *)(op), "bytes")
#define PyBytes_CheckExact(op) pyport_is_exact((PyObject *)(op), "bytes")
#define PyByteArray_Check(op) pyport_is((PyObject *)(op), "bytearray")
PyObject *PyBytes_FromString(const char *bytes);
PyObject *PyBytes_FromStringAndSize(const char *bytes, Py_ssize_t size);
PyObject *PyBytes_FromObject(PyObject *op);
char *PyBytes_AsString(PyObject *op);
int PyBytes_AsStringAndSize(PyObject *op, char **bytes, Py_ssize_t *size);
Py_ssize_t PyBytes_Size(PyObject *op);
int _PyBytes_Resize(PyObject **bytes, Py_ssize_t size);
#define PyBytes_AS_STRING(op) PyBytes_AsString((PyObject *)(op))
#define PyBytes_GET_SIZE(op) PyBytes_Size((PyObject *)(op))

/* Access to the bytes of an object. Changes reach the object when the buffer is
 * released. */
typedef struct {
  void *buf;
  PyObject *obj;
  Py_ssize_t len;
  Py_ssize_t itemsize;
  int readonly;
  int ndim;
  char *format;
  Py_ssize_t *shape;
  Py_ssize_t *strides;
  Py_ssize_t *suboffsets;
  void *internal;
} Py_buffer;
#define PyBUF_SIMPLE 0
#define PyBUF_WRITABLE 1
#define PyBUF_CONTIG_RO 0
#define PyBUF_CONTIG 1
int PyObject_CheckBuffer(PyObject *op);
int PyObject_GetBuffer(PyObject *op, Py_buffer *view, int flags);
void PyBuffer_Release(Py_buffer *view);

/* ---- Containers ---- */
#define PyList_Check(op) pyport_is((PyObject *)(op), "list")
#define PyList_CheckExact(op) pyport_is_exact((PyObject *)(op), "list")
PyObject *PyList_New(Py_ssize_t size);
Py_ssize_t PyList_Size(PyObject *op);
PyObject *PyList_GetItem(PyObject *op, Py_ssize_t index);
PyObject *PyList_GetItemRef(PyObject *op, Py_ssize_t index);
int PyList_SetItem(PyObject *op, Py_ssize_t index, PyObject *item);
int PyList_Append(PyObject *op, PyObject *item);
int PyList_Insert(PyObject *op, Py_ssize_t index, PyObject *item);
PyObject *PyList_GetSlice(PyObject *op, Py_ssize_t start, Py_ssize_t end);
int PyList_Sort(PyObject *op);
int PyList_Reverse(PyObject *op);
PyObject *PyList_AsTuple(PyObject *op);
#define PyList_GET_SIZE(op) PyList_Size((PyObject *)(op))
#define PyList_GET_ITEM(op, index) PyList_GetItem((PyObject *)(op), (index))
#define PyList_SET_ITEM(op, index, item) ((void)PyList_SetItem((PyObject *)(op), (index), (PyObject *)(item)))

#define PyTuple_Check(op) pyport_is((PyObject *)(op), "tuple")
#define PyTuple_CheckExact(op) pyport_is_exact((PyObject *)(op), "tuple")
PyObject *PyTuple_New(Py_ssize_t size);
PyObject *PyTuple_Pack(Py_ssize_t size, ...);
Py_ssize_t PyTuple_Size(PyObject *op);
PyObject *PyTuple_GetItem(PyObject *op, Py_ssize_t index);
int PyTuple_SetItem(PyObject *op, Py_ssize_t index, PyObject *item);
PyObject *PyTuple_GetSlice(PyObject *op, Py_ssize_t start, Py_ssize_t end);
#define PyTuple_GET_SIZE(op) PyTuple_Size((PyObject *)(op))
#define PyTuple_GET_ITEM(op, index) PyTuple_GetItem((PyObject *)(op), (index))
#define PyTuple_SET_ITEM(op, index, item) ((void)PyTuple_SetItem((PyObject *)(op), (index), (PyObject *)(item)))

#define PyDict_Check(op) pyport_is((PyObject *)(op), "dict")
#define PyDict_CheckExact(op) pyport_is_exact((PyObject *)(op), "dict")
PyObject *PyDict_New(void);
Py_ssize_t PyDict_Size(PyObject *op);
#define PyDict_GET_SIZE(op) PyDict_Size((PyObject *)(op))
PyObject *PyDict_GetItem(PyObject *op, PyObject *key);
PyObject *PyDict_GetItemWithError(PyObject *op, PyObject *key);
PyObject *PyDict_GetItemString(PyObject *op, const char *key);
int PyDict_GetItemRef(PyObject *op, PyObject *key, PyObject **value);
int PyDict_GetItemStringRef(PyObject *op, const char *key, PyObject **value);
PyObject *PyDict_SetDefault(PyObject *op, PyObject *key, PyObject *value);
int PyDict_SetItem(PyObject *op, PyObject *key, PyObject *value);
int PyDict_SetItemString(PyObject *op, const char *key, PyObject *value);
int PyDict_DelItem(PyObject *op, PyObject *key);
int PyDict_DelItemString(PyObject *op, const char *key);
int PyDict_Contains(PyObject *op, PyObject *key);
void PyDict_Clear(PyObject *op);
PyObject *PyDict_Copy(PyObject *op);
int PyDict_Update(PyObject *op, PyObject *other);
PyObject *PyDict_Keys(PyObject *op);
PyObject *PyDict_Values(PyObject *op);
PyObject *PyDict_Items(PyObject *op);
int PyDict_Next(PyObject *op, Py_ssize_t *position, PyObject **key, PyObject **value);

#define PySet_Check(op) pyport_is((PyObject *)(op), "set")
#define PyFrozenSet_Check(op) pyport_is((PyObject *)(op), "frozenset")
#define PyAnySet_Check(op) (PySet_Check(op) || PyFrozenSet_Check(op))
PyObject *PySet_New(PyObject *items);
PyObject *PyFrozenSet_New(PyObject *items);
Py_ssize_t PySet_Size(PyObject *op);
#define PySet_GET_SIZE(op) PySet_Size((PyObject *)(op))
int PySet_Contains(PyObject *op, PyObject *item);
int PySet_Add(PyObject *op, PyObject *item);
int PySet_Discard(PyObject *op, PyObject *item);

int PySequence_Check(PyObject *op);
Py_ssize_t PySequence_Size(PyObject *op);
#define PySequence_Length PySequence_Size
PyObject *PySequence_GetItem(PyObject *op, Py_ssize_t index);
int PySequence_SetItem(PyObject *op, Py_ssize_t index, PyObject *item);
PyObject *PySequence_GetSlice(PyObject *op, Py_ssize_t start, Py_ssize_t end);
PyObject *PySequence_Concat(PyObject *a, PyObject *b);
PyObject *PySequence_Repeat(PyObject *op, Py_ssize_t count);
int PySequence_Contains(PyObject *op, PyObject *item);
PyObject *PySequence_List(PyObject *op);
PyObject *PySequence_Tuple(PyObject *op);
PyObject *PySequence_Fast(PyObject *op, const char *message);
PyObject *PySequence_Fast_GET_ITEM(PyObject *op, Py_ssize_t index);
#define PySequence_Fast_GET_SIZE(op) PySequence_Size((PyObject *)(op))
int PyMapping_Check(PyObject *op);
#define PyMapping_Size PySequence_Size
#define PyMapping_Length PySequence_Size
PyObject *PyMapping_GetItemString(PyObject *op, const char *key);
int PyMapping_HasKey(PyObject *op, PyObject *key);
PyObject *PyMapping_Keys(PyObject *op);
PyObject *PyMapping_Values(PyObject *op);
PyObject *PyMapping_Items(PyObject *op);

/* ---- Objects ---- */
#define Py_LT 0
#define Py_LE 1
#define Py_EQ 2
#define Py_NE 3
#define Py_GT 4
#define Py_GE 5
#define Py_TYPE(op) pyport_type((PyObject *)(op))
#define Py_IS_TYPE(op, type) (pyport_type((PyObject *)(op)) == (type))
PyTypeObject *pyport_type(PyObject *op);
PyObject *PyObject_Type(PyObject *op);
#define PyObject_TypeCheck(op, type) (PyObject_IsInstance((PyObject *)(op), (PyObject *)(type)) == 1)
PyObject *PyObject_Repr(PyObject *op);
PyObject *PyObject_Str(PyObject *op);
PyObject *PyObject_ASCII(PyObject *op);
PyObject *PyObject_Bytes(PyObject *op);
PyObject *PyObject_Format(PyObject *op, PyObject *spec);
PyObject *PyObject_Dir(PyObject *op);
PyObject *PyObject_RichCompare(PyObject *a, PyObject *b, int operation);
int PyObject_RichCompareBool(PyObject *a, PyObject *b, int operation);
Py_hash_t PyObject_Hash(PyObject *op);
int PyObject_IsTrue(PyObject *op);
int PyObject_Not(PyObject *op);
int PyObject_IsInstance(PyObject *op, PyObject *type);
int PyObject_IsSubclass(PyObject *type, PyObject *parent);
#define PyObject_Size PySequence_Size
#define PyObject_Length PySequence_Size
PyObject *PyObject_GetItem(PyObject *op, PyObject *key);
int PyObject_SetItem(PyObject *op, PyObject *key, PyObject *value);
int PyObject_DelItem(PyObject *op, PyObject *key);
PyObject *PyObject_GetAttr(PyObject *op, PyObject *name);
PyObject *PyObject_GetAttrString(PyObject *op, const char *name);
int PyObject_SetAttr(PyObject *op, PyObject *name, PyObject *value);
int PyObject_SetAttrString(PyObject *op, const char *name, PyObject *value);
int PyObject_HasAttr(PyObject *op, PyObject *name);
int PyObject_HasAttrString(PyObject *op, const char *name);
int PyObject_GetOptionalAttr(PyObject *op, PyObject *name, PyObject **value);
int PyObject_GetOptionalAttrString(PyObject *op, const char *name, PyObject **value);
int PyCallable_Check(PyObject *op);
PyObject *PyObject_Call(PyObject *function, PyObject *args, PyObject *kwargs);
PyObject *PyObject_CallObject(PyObject *function, PyObject *args);
PyObject *PyObject_CallNoArgs(PyObject *function);
PyObject *PyObject_CallOneArg(PyObject *function, PyObject *arg);
PyObject *PyObject_CallFunction(PyObject *function, const char *format, ...);
PyObject *PyObject_CallMethod(PyObject *op, const char *name, const char *format, ...);
PyObject *PyObject_Vectorcall(PyObject *function, PyObject *const *args, size_t count, PyObject *names);
#define PY_VECTORCALL_ARGUMENTS_OFFSET ((size_t)1 << (8 * sizeof(size_t) - 1))
#define PyVectorcall_NARGS(count) ((Py_ssize_t)((count) & ~PY_VECTORCALL_ARGUMENTS_OFFSET))
PyObject *PyObject_CallFunctionObjArgs(PyObject *function, ...);
PyObject *PyObject_CallMethodObjArgs(PyObject *op, PyObject *name, ...);
PyObject *PyObject_CallMethodNoArgs(PyObject *op, PyObject *name);
PyObject *PyObject_CallMethodOneArg(PyObject *op, PyObject *name, PyObject *arg);
PyObject *PyObject_GetIter(PyObject *op);
int PyIter_Check(PyObject *op);
PyObject *PyIter_Next(PyObject *op);
PyObject *PyImport_ImportModule(const char *name);
PyObject *PyImport_Import(PyObject *name);

/* ---- Arguments ---- */
int PyArg_ParseTuple(PyObject *args, const char *format, ...);
int PyArg_ParseTupleAndKeywords(PyObject *args, PyObject *kwargs, const char *format, char *const *names, ...);
int PyArg_Parse(PyObject *arg, const char *format, ...);
int PyArg_UnpackTuple(PyObject *args, const char *name, Py_ssize_t min, Py_ssize_t max, ...);
PyObject *Py_BuildValue(const char *format, ...);

/* ---- Modules ---- */
typedef PyObject *(*PyCFunction)(PyObject *, PyObject *);
typedef PyObject *(*PyCFunctionWithKeywords)(PyObject *, PyObject *, PyObject *);
typedef PyObject *(*PyCFunctionFast)(PyObject *, PyObject *const *, Py_ssize_t);
typedef PyObject *(*PyCFunctionFastWithKeywords)(PyObject *, PyObject *const *, Py_ssize_t, PyObject *);
#define _PyCFunctionFastWithKeywords PyCFunctionFastWithKeywords
#define _PyCFunctionFast PyCFunctionFast
typedef struct PyMethodDef {
  const char *ml_name;
  PyCFunction ml_meth;
  int ml_flags;
  const char *ml_doc;
} PyMethodDef;
#define METH_VARARGS 0x0001
#define METH_KEYWORDS 0x0002
#define METH_NOARGS 0x0004
#define METH_O 0x0008
#define METH_FASTCALL 0x0080
#define _PyCFunction_CAST(function) ((PyCFunction)(void (*)(void))(function))
#define PyCFunction_CAST(function) _PyCFunction_CAST(function)

typedef struct PyModuleDef_Slot {
  int slot;
  void *value;
} PyModuleDef_Slot;
typedef int (*visitproc)(PyObject *, void *);
typedef int (*traverseproc)(PyObject *, visitproc, void *);
typedef int (*inquiry)(PyObject *);
typedef void (*freefunc)(void *);
typedef struct PyModuleDef {
  int m_base;
  const char *m_name;
  const char *m_doc;
  Py_ssize_t m_size;
  PyMethodDef *m_methods;
  PyModuleDef_Slot *m_slots;
  traverseproc m_traverse;
  inquiry m_clear;
  freefunc m_free;
} PyModuleDef;
#define PyModuleDef_HEAD_INIT 0
#define Py_mod_create 1
#define Py_mod_exec 2
#define Py_mod_multiple_interpreters 3
#define Py_mod_gil 4
#define Py_MOD_MULTIPLE_INTERPRETERS_NOT_SUPPORTED ((void *)0)
#define Py_MOD_MULTIPLE_INTERPRETERS_SUPPORTED ((void *)1)
#define Py_MOD_PER_INTERPRETER_GIL_SUPPORTED ((void *)2)
#define Py_MOD_GIL_USED ((void *)0)
#define Py_MOD_GIL_NOT_USED ((void *)1)
PyObject *PyModule_Create(PyModuleDef *definition);
PyObject *PyModuleDef_Init(PyModuleDef *definition);
int PyModule_AddObject(PyObject *module, const char *name, PyObject *value);
int PyModule_AddObjectRef(PyObject *module, const char *name, PyObject *value);
int PyModule_Add(PyObject *module, const char *name, PyObject *value);
int PyModule_AddIntConstant(PyObject *module, const char *name, long value);
int PyModule_AddStringConstant(PyObject *module, const char *name, const char *value);
int PyModule_AddFunctions(PyObject *module, PyMethodDef *functions);
int PyModule_SetDocString(PyObject *module, const char *doc);
#define PyModule_AddIntMacro(module, name) PyModule_AddIntConstant(module, #name, name)
#define PyModule_AddStringMacro(module, name) PyModule_AddStringConstant(module, #name, name)
void *PyModule_GetState(PyObject *module);
PyObject *PyState_FindModule(PyModuleDef *definition);

/* Entry points for 'R'. */
SEXP pyport_module(SEXP module, SEXP api, PyObject *(*init)(void));
SEXP pyport_call(SEXP function, SEXP module, SEXP args, SEXP names);

#ifdef __cplusplus
}
#endif

#endif /* PYPORT_PYTHON_H */
