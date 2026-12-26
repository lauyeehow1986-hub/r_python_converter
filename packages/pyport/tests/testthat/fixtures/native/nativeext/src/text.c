#define PY_SSIZE_T_CLEAN
#include <Python.h>

#if PY_VERSION_HEX < 0x03000000
#error "Python 3 is needed"
static PyObject *old_text(void) { return PyString_FromString("old"); }
#endif

/* Escapes '&' and '<' with direct access to the characters. */
static PyObject *escape(PyObject *self, PyObject *text) {
  if (!PyUnicode_Check(text)) {
    PyErr_SetString(PyExc_TypeError, "expected str");
    return NULL;
  }
  int kind = PyUnicode_KIND(text);
  const void *data = PyUnicode_DATA(text);
  Py_ssize_t size = PyUnicode_GET_LENGTH(text), extra = 0;
  for (Py_ssize_t i = 0; i < size; i++) {
    Py_UCS4 c = PyUnicode_READ(kind, data, i);
    extra += c == '&' ? 4 : c == '<' ? 3 : 0;
  }
  if (extra == 0) return Py_NewRef(text);
  PyObject *out = PyUnicode_New(size + extra, PyUnicode_MAX_CHAR_VALUE(text));
  if (out == NULL) return NULL;
  int out_kind = PyUnicode_KIND(out);
  void *out_data = PyUnicode_DATA(out);
  Py_ssize_t at = 0;
  for (Py_ssize_t i = 0; i < size; i++) {
    Py_UCS4 c = PyUnicode_READ(kind, data, i);
    const char *with = c == '&' ? "&amp;" : c == '<' ? "&lt;" : NULL;
    if (with == NULL) {
      PyUnicode_WRITE(out_kind, out_data, at, c);
      at++;
    } else {
      while (*with) {
        PyUnicode_WRITE(out_kind, out_data, at, (Py_UCS4)*with);
        at++;
        with++;
      }
    }
  }
  return out;
}

static PyObject *text_info(PyObject *self, PyObject *text) {
  Py_ssize_t size;
  const char *utf8 = PyUnicode_AsUTF8AndSize(text, &size);
  if (utf8 == NULL) return NULL;
  Py_ssize_t length = PyUnicode_GetLength(text);
  return Py_BuildValue("(nnkN)", length, size, length ? (unsigned long)PyUnicode_READ_CHAR(text, length - 1) : 0UL,
                       PyUnicode_AsUTF8String(text));
}

static PyObject *text_tools(PyObject *self, PyObject *args) {
  PyObject *text, *other;
  if (!PyArg_ParseTuple(args, "UU", &text, &other)) return NULL;
  PyObject *list = Py_BuildValue("[OO]", text, other);
  PyObject *out = Py_BuildValue(
    "[NNNNNii]", PyUnicode_Concat(text, other), PyUnicode_Join(other, list), PyUnicode_Substring(text, 1, 3),
    PyUnicode_Split(text, other, -1), PyUnicode_Replace(text, other, text, 1), PyUnicode_Contains(text, other),
    PyUnicode_Compare(text, other)
  );
  Py_DECREF(list);
  return out;
}

static PyObject *formats(PyObject *self, PyObject *op) {
  return PyUnicode_FromFormat("%d|%5d|%-5d|%05d|%u|%x|%zd|%ld|%lld|%c|%%|%s|%.2s|%5s|%U|%S|%R|%A|%V", -7, 42, 42, 42, 7u,
                              255, (Py_ssize_t)-3, 9L, -9LL, 'k', "text", "text", "ab", PyTuple_Pack(0) ? PyUnicode_FromString("u") : NULL,
                              op, op, op, NULL, "fallback");
}

static PyObject *reverse_bytes(PyObject *self, PyObject *op) {
  char *data;
  Py_ssize_t size;
  if (PyBytes_AsStringAndSize(op, &data, &size) < 0) return NULL;
  PyObject *out = PyBytes_FromStringAndSize(NULL, size);
  if (out == NULL) return NULL;
  char *target = PyBytes_AS_STRING(out);
  for (Py_ssize_t i = 0; i < size; i++) target[i] = data[size - 1 - i];
  return out;
}

static PyObject *shrink_bytes(PyObject *self, PyObject *op) {
  Py_ssize_t size = PyLong_AsSsize_t(op);
  PyObject *out = PyBytes_FromStringAndSize(NULL, 10);
  memset(PyBytes_AS_STRING(out), 'a', 10);
  if (_PyBytes_Resize(&out, size) < 0) return NULL;
  return out;
}

static PyObject *decode(PyObject *self, PyObject *args) {
  const char *data, *errors = NULL;
  Py_ssize_t size;
  if (!PyArg_ParseTuple(args, "y#|z", &data, &size, &errors)) return NULL;
  return PyUnicode_DecodeUTF8(data, size, errors);
}

static PyMethodDef methods[] = {
  {"escape", (PyCFunction)escape, METH_O, NULL},
  {"text_info", (PyCFunction)text_info, METH_O, NULL},
  {"text_tools", (PyCFunction)text_tools, METH_VARARGS, NULL},
  {"formats", formats, METH_O, NULL},
  {"reverse_bytes", reverse_bytes, METH_O, NULL},
  {"shrink_bytes", shrink_bytes, METH_O, NULL},
  {"decode", decode, METH_VARARGS, NULL},
  {NULL, NULL, 0, NULL}
};

static int text_exec(PyObject *m) {
  return PyModule_AddIntConstant(m, "ready", 1);
}

static PyModuleDef_Slot slots[] = {
  {Py_mod_exec, text_exec},
#ifdef Py_mod_gil
  {Py_mod_gil, Py_MOD_GIL_USED},
#endif
  {0, NULL}
};

static struct PyModuleDef module = {
  PyModuleDef_HEAD_INIT, .m_name = "_text", .m_size = 0, .m_methods = methods, .m_slots = slots
};

PyMODINIT_FUNC PyInit__text(void) {
  return PyModuleDef_Init(&module);
}
