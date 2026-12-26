/* A type of its own: the converter leaves this module out. */
#define PY_SSIZE_T_CLEAN
#include <Python.h>

typedef struct {
  PyObject_HEAD
  int count;
} Counter;

static PyTypeObject CounterType = {
  PyVarObject_HEAD_INIT(NULL, 0)
  .tp_name = "nativeext._counter.Counter",
  .tp_basicsize = sizeof(Counter),
  .tp_flags = Py_TPFLAGS_DEFAULT,
  .tp_new = PyType_GenericNew,
};

static struct PyModuleDef module = {PyModuleDef_HEAD_INIT, "_counter", NULL, -1, NULL};

PyMODINIT_FUNC PyInit__counter(void) {
  if (PyType_Ready(&CounterType) < 0) return NULL;
  PyObject *m = PyModule_Create(&module);
  if (m == NULL) return NULL;
  Py_INCREF(&CounterType);
  PyModule_AddObject(m, "Counter", (PyObject *)&CounterType);
  return m;
}
