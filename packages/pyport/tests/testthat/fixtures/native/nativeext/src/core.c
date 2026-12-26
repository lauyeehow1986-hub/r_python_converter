#define PY_SSIZE_T_CLEAN
#include <Python.h>
#include "helpers.h"

static PyObject *CoreError = NULL;
static PyObject *cached = NULL;

static PyObject *core_gcd(PyObject *self, PyObject *args) {
  long long a, b;
  if (!PyArg_ParseTuple(args, "LL:gcd", &a, &b)) return NULL;
  return PyLong_FromLongLong(helper_gcd(a, b));
}

static PyObject *parse_numbers(PyObject *self, PyObject *args) {
  int i;
  short h = 0;
  unsigned char b = 0;
  double d = 0.5;
  float f = 0.25f;
  Py_ssize_t n = -1;
  int p = 0;
  if (!PyArg_ParseTuple(args, "i|hbdfnp:parse_numbers", &i, &h, &b, &d, &f, &n, &p)) return NULL;
  return Py_BuildValue("(ihbdfni)", i, h, b, d, f, n, p);
}

static PyObject *parse_text(PyObject *self, PyObject *args) {
  const char *s;
  const char *z = "unset";
  const char *y = "";
  Py_ssize_t size = 0;
  if (!PyArg_ParseTuple(args, "s|zy#", &s, &z, &y, &size)) return NULL;
  return Py_BuildValue("{s:s,s:z,s:y#,s:n}", "s", s, "z", z, "y", y, size, "size", size);
}

static PyObject *parse_objects(PyObject *self, PyObject *args) {
  PyObject *list, *text, *any = Py_None;
  int c = 'x';
  if (!PyArg_ParseTuple(args, "O!U|OC", &PyList_Type, &list, &text, &any, &c)) return NULL;
  return Py_BuildValue("[OOOC]", list, text, any, c);
}

static PyObject *parse_nested(PyObject *self, PyObject *args) {
  int x, y;
  const char *label;
  if (!PyArg_ParseTuple(args, "(ii)s;need a point and a label", &x, &y, &label)) return NULL;
  return PyUnicode_FromFormat("%s=%d,%d", label, x, y);
}

static PyObject *parse_keywords(PyObject *self, PyObject *args, PyObject *kwargs) {
  static char *names[] = {"width", "height", "name", "deep", NULL};
  int width, height = 2, deep = 0;
  const char *name = "none";
  if (!PyArg_ParseTupleAndKeywords(args, kwargs, "i|i$sp:parse_keywords", names, &width, &height, &name, &deep)) return NULL;
  return Py_BuildValue("iisO", width, height, name, deep ? Py_True : Py_False);
}

static int to_even(PyObject *op, void *out) {
  long value = PyLong_AsLong(op);
  if (value == -1 && PyErr_Occurred()) return 0;
  if (value % 2) {
    PyErr_Format(PyExc_ValueError, "%ld is odd", value);
    return 0;
  }
  *(long *)out = value;
  return 1;
}

static PyObject *parse_converted(PyObject *self, PyObject *args) {
  long value;
  if (!PyArg_ParseTuple(args, "O&", to_even, &value)) return NULL;
  return PyLong_FromLong(value / 2);
}

static PyObject *parse_buffer(PyObject *self, PyObject *args) {
  Py_buffer view;
  if (!PyArg_ParseTuple(args, "y*", &view)) return NULL;
  unsigned long total = 0;
  const unsigned char *bytes = (const unsigned char *)view.buf;
  for (Py_ssize_t i = 0; i < view.len; i++) total += bytes[i];
  PyBuffer_Release(&view);
  return PyLong_FromUnsignedLong(total);
}

static PyObject *unpack(PyObject *self, PyObject *args) {
  PyObject *a, *b = NULL;
  if (!PyArg_UnpackTuple(args, "unpack", 1, 2, &a, &b)) return NULL;
  return PyBool_FromLong(b == NULL);
}

static PyObject *no_args(PyObject *self, PyObject *unused) {
  Py_RETURN_NONE;
}

static PyObject *kind_of(PyObject *self, PyObject *op) {
  if (op == Py_None) return PyUnicode_FromString("none");
  if (op == Py_True || op == Py_False) return PyUnicode_FromString("bool");
  if (PyBool_Check(op)) return PyUnicode_FromString("other bool");
  if (PyLong_Check(op)) return PyUnicode_FromString(PyLong_CheckExact(op) ? "int" : "int subclass");
  if (PyFloat_Check(op)) return PyUnicode_FromString("float");
  if (PyUnicode_Check(op)) return PyUnicode_FromString("str");
  if (PyBytes_Check(op)) return PyUnicode_FromString("bytes");
  if (PyByteArray_Check(op)) return PyUnicode_FromString("bytearray");
  if (PyList_Check(op)) return PyUnicode_FromString("list");
  if (PyTuple_Check(op)) return PyUnicode_FromString("tuple");
  if (PyDict_Check(op)) return PyUnicode_FromString("dict");
  if (PyAnySet_Check(op)) return PyUnicode_FromString("set");
  if (PyType_Check(op)) return PyUnicode_FromString("type");
  if (PyCallable_Check(op)) return PyUnicode_FromString("callable");
  return PyUnicode_FromFormat("other: %R", op);
}

static PyObject *same_type(PyObject *self, PyObject *op) {
  return Py_BuildValue("(NNN)", PyBool_FromLong(Py_TYPE(op) == &PyList_Type), PyBool_FromLong(Py_IS_TYPE(op, &PyLong_Type)),
                       PyObject_Type(op));
}

static PyObject *sum_fast(PyObject *self, PyObject *const *args, Py_ssize_t count) {
  double total = 0;
  for (Py_ssize_t i = 0; i < count; i++) {
    double value = PyFloat_AsDouble(args[i]);
    if (value == -1.0 && PyErr_Occurred()) return NULL;
    total += value;
  }
  return PyFloat_FromDouble(total);
}

static PyObject *integers(PyObject *self, PyObject *op) {
  int overflow = 0;
  PyObject *out = PyList_New(0);
  if (!out) return NULL;
  long long value = PyLong_AsLongLongAndOverflow(op, &overflow);
  if (value == -1 && PyErr_Occurred()) goto error;
  PyObject *item = Py_BuildValue("(Li)", value, overflow);
  if (!item || PyList_Append(out, item) < 0) goto error;
  Py_DECREF(item);
  item = PyLong_FromUnsignedLongLong(PyLong_AsUnsignedLongLongMask(op));
  if (!item || PyList_Append(out, item) < 0) goto error;
  Py_DECREF(item);
  return out;
error:
  Py_DECREF(out);
  return NULL;
}

static PyObject *as_c(PyObject *self, PyObject *args) {
  const char *kind;
  PyObject *op;
  if (!PyArg_ParseTuple(args, "sO", &kind, &op)) return NULL;
  if (!strcmp(kind, "ssize")) {
    Py_ssize_t value = PyLong_AsSsize_t(op);
    return value == -1 && PyErr_Occurred() ? NULL : PyLong_FromSsize_t(value);
  }
  if (!strcmp(kind, "longlong")) {
    long long value = PyLong_AsLongLong(op);
    return value == -1 && PyErr_Occurred() ? NULL : PyLong_FromLongLong(value);
  }
  if (!strcmp(kind, "unsigned")) {
    unsigned long long value = PyLong_AsUnsignedLongLong(op);
    return value == (unsigned long long)-1 && PyErr_Occurred() ? NULL : PyLong_FromUnsignedLongLong(value);
  }
  if (!strcmp(kind, "double")) {
    double value = PyFloat_AsDouble(op);
    return value == -1.0 && PyErr_Occurred() ? NULL : PyFloat_FromDouble(value);
  }
  if (!strcmp(kind, "index")) {
    Py_ssize_t value = PyNumber_AsSsize_t(op, PyExc_IndexError);
    return value == -1 && PyErr_Occurred() ? NULL : PyLong_FromSsize_t(value);
  }
  PyErr_SetObject(PyExc_KeyError, PyTuple_GET_ITEM(args, 0));
  return NULL;
}

static PyObject *arithmetic(PyObject *self, PyObject *args) {
  PyObject *a, *b;
  if (!PyArg_ParseTuple(args, "OO", &a, &b)) return NULL;
  PyObject *out = PyList_New(0);
  PyObject *(*operations[])(PyObject *, PyObject *) = {
    PyNumber_Add, PyNumber_Subtract, PyNumber_Multiply, PyNumber_TrueDivide, PyNumber_FloorDivide, PyNumber_Remainder,
    PyNumber_Divmod
  };
  for (size_t i = 0; i < Py_ARRAY_LENGTH(operations); i++) {
    PyObject *value = operations[i](a, b);
    if (value == NULL) {
      if (!PyErr_ExceptionMatches(PyExc_ArithmeticError)) {
        Py_DECREF(out);
        return NULL;
      }
      PyErr_Clear();
      value = Py_NewRef(Py_None);
    }
    int failed = PyList_Append(out, value);
    Py_DECREF(value);
    if (failed) {
      Py_DECREF(out);
      return NULL;
    }
  }
  return out;
}

static PyObject *squares(PyObject *self, PyObject *op) {
  Py_ssize_t size = PyLong_AsSsize_t(op);
  if (size == -1 && PyErr_Occurred()) return NULL;
  if (size < 0) {
    PyErr_SetString(PyExc_ValueError, "size must not be negative");
    return NULL;
  }
  PyObject *list = PyList_New(size);
  for (Py_ssize_t i = 0; i < size; i++) PyList_SET_ITEM(list, i, PyLong_FromSsize_t(i * i));
  return list;
}

static PyObject *swap_pairs(PyObject *self, PyObject *dict) {
  if (!PyDict_Check(dict)) {
    PyErr_Format(PyExc_TypeError, "expected dict, not %R", PyObject_Type(dict));
    return NULL;
  }
  PyObject *out = PyDict_New(), *key, *value;
  Py_ssize_t position = 0;
  while (PyDict_Next(dict, &position, &key, &value)) {
    if (PyDict_SetItem(out, value, key) < 0) {
      Py_DECREF(out);
      return NULL;
    }
  }
  return out;
}

static PyObject *count_items(PyObject *self, PyObject *items) {
  PyObject *iterator = PyObject_GetIter(items);
  if (iterator == NULL) return NULL;
  PyObject *counts = PyDict_New();
  PyObject *item;
  while ((item = PyIter_Next(iterator))) {
    PyObject *old = PyDict_GetItemWithError(counts, item);
    if (old == NULL && PyErr_Occurred()) goto error;
    PyObject *updated = PyLong_FromLong(old ? PyLong_AsLong(old) + 1 : 1);
    if (PyDict_SetItem(counts, item, updated) < 0) goto error;
    Py_DECREF(updated);
    Py_DECREF(item);
  }
  Py_DECREF(iterator);
  if (PyErr_Occurred()) {
    Py_DECREF(counts);
    return NULL;
  }
  return counts;
error:
  Py_DECREF(item);
  Py_DECREF(iterator);
  Py_DECREF(counts);
  return NULL;
}

static PyObject *list_tools(PyObject *self, PyObject *list) {
  if (PyList_Insert(list, 0, Py_None) < 0) return NULL;
  if (PyList_Reverse(list) < 0) return NULL;
  PyObject *tuple = PyList_AsTuple(list);
  PyObject *slice = PyList_GetSlice(list, 1, 3);
  PyObject *last = PySequence_GetItem(tuple, -1);
  return Py_BuildValue("(nNNN)", PyList_GET_SIZE(list), tuple, slice, last);
}

static PyObject *get_items(PyObject *self, PyObject *args) {
  PyObject *list;
  Py_ssize_t index;
  if (!PyArg_ParseTuple(args, "On", &list, &index)) return NULL;
  PyObject *item = PyTuple_Check(list) ? PyTuple_GetItem(list, index) : PyList_GetItem(list, index);
  return Py_XNewRef(item);
}

static PyObject *objects(PyObject *self, PyObject *op) {
  PyObject *upper = PyObject_CallMethod(op, "upper", NULL);
  if (upper == NULL) return NULL;
  PyObject *parts = PyObject_CallMethod(op, "split", "si", ",", 1);
  PyObject *length = PyObject_GetAttrString(op, "missing");
  int missing = length == NULL && PyErr_ExceptionMatches(PyExc_AttributeError);
  PyErr_Clear();
  return Py_BuildValue("{s:N,s:N,s:i,s:n}", "upper", upper, "parts", parts, "missing", missing, "size", PyObject_Length(op));
}

static PyObject *apply(PyObject *self, PyObject *args) {
  PyObject *function, *rest, *kwargs = NULL;
  if (!PyArg_ParseTuple(args, "OO|O", &function, &rest, &kwargs)) return NULL;
  if (!PyCallable_Check(function)) {
    PyErr_SetString(PyExc_TypeError, "first argument must be callable");
    return NULL;
  }
  return PyObject_Call(function, rest, kwargs);
}

static PyObject *compare(PyObject *self, PyObject *args) {
  PyObject *a, *b;
  if (!PyArg_ParseTuple(args, "OO", &a, &b)) return NULL;
  int less = PyObject_RichCompareBool(a, b, Py_LT);
  if (less < 0) return NULL;
  return Py_BuildValue("iNi", less, PyObject_RichCompare(a, b, Py_EQ), PyObject_IsTrue(a));
}

static PyObject *import_path(PyObject *self, PyObject *args) {
  PyObject *module = PyImport_ImportModule("math");
  if (module == NULL) return NULL;
  PyObject *out = PyObject_CallMethod(module, "floor", "d", 2.75);
  Py_DECREF(module);
  return out;
}

static PyObject *raise_core(PyObject *self, PyObject *args) {
  PyErr_SetString(CoreError, "core failed");
  return NULL;
}

static PyObject *remember(PyObject *self, PyObject *op) {
  PyObject *old = cached;
  cached = Py_NewRef(op);
  if (old == NULL) Py_RETURN_NONE;
  return old;
}

static PyObject *self_name(PyObject *self, PyObject *args) {
  return PyObject_GetAttrString(self, "VERSION");
}

PyDoc_STRVAR(gcd_doc, "Greatest common divisor.");

static PyMethodDef methods[] = {
  {"gcd", core_gcd, METH_VARARGS, gcd_doc},
  {"parse_numbers", parse_numbers, METH_VARARGS, NULL},
  {"parse_text", parse_text, METH_VARARGS, NULL},
  {"parse_objects", parse_objects, METH_VARARGS, NULL},
  {"parse_nested", parse_nested, METH_VARARGS, NULL},
  {"parse_keywords", (PyCFunction)(void (*)(void))parse_keywords, METH_VARARGS | METH_KEYWORDS, NULL},
  {"parse_converted", parse_converted, METH_VARARGS, NULL},
  {"parse_buffer", parse_buffer, METH_VARARGS, NULL},
  {"unpack", unpack, METH_VARARGS, NULL},
  {"no_args", no_args, METH_NOARGS, NULL},
  {"kind_of", kind_of, METH_O, NULL},
  {"same_type", same_type, METH_O, NULL},
  {"sum_fast", _PyCFunction_CAST(sum_fast), METH_FASTCALL, NULL},
  {"integers", integers, METH_O, NULL},
  {"as_c", as_c, METH_VARARGS, NULL},
  {"arithmetic", arithmetic, METH_VARARGS, NULL},
  {"squares", squares, METH_O, NULL},
  {"swap_pairs", swap_pairs, METH_O, NULL},
  {"count_items", count_items, METH_O, NULL},
  {"list_tools", list_tools, METH_O, NULL},
  {"get_items", get_items, METH_VARARGS, NULL},
  {"objects", objects, METH_O, NULL},
  {"apply", apply, METH_VARARGS, NULL},
  {"compare", compare, METH_VARARGS, NULL},
  {"import_path", import_path, METH_NOARGS, NULL},
  {"raise_core", raise_core, METH_NOARGS, NULL},
  {"remember", remember, METH_O, NULL},
  {"self_name", self_name, METH_NOARGS, NULL},
  {NULL, NULL, 0, NULL}
};

static struct PyModuleDef module = {
  PyModuleDef_HEAD_INIT, "_core", "Functions written in C.", -1, methods, NULL, NULL, NULL, NULL
};

PyMODINIT_FUNC PyInit__core(void) {
  PyObject *m = PyModule_Create(&module);
  if (m == NULL) return NULL;
  CoreError = PyErr_NewException("nativeext.CoreError", PyExc_ValueError, NULL);
  if (PyModule_AddObjectRef(m, "CoreError", CoreError) < 0 || PyModule_AddIntConstant(m, "LIMIT", 100) < 0 ||
      PyModule_AddStringConstant(m, "VERSION", "1.2") < 0) {
    Py_DECREF(m);
    return NULL;
  }
  return m;
}
