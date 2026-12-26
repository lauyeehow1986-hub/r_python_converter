/* The part of the C API of 'Python' in 'Python.h' of this folder, made with 'R'
 * objects and functions of the package 'pyrt'.
 *
 * A 'PyObject *' is an 'R' object. 'R' frees objects that nothing refers to, so
 * the objects that C code owns are in a table with their reference counts. A
 * borrowed reference needs no entry in the table: the container of the object
 * protects it. After each call from 'R', the entries that the call made and
 * that C code no longer owns are removed. */
#include "Python.h"
#include <Rversion.h>

SEXP pyport_true = NULL, pyport_false = NULL;

/* ---- Table of objects ---- */
typedef struct entry {
  SEXP object;
  Py_ssize_t refs;
  int level;            /* Depth of the call that made the entry. */
  int slot;             /* Position in 'kept'. */
  char held;            /* Keep the entry until the end of the call. */
  char listed;          /* In the list of entries of the running calls. */
  char fresh;           /* C code made the object and can still write to it. */
  char writer;          /* C code may have written to the buffer. */
  char immortal;
  char *bytes;          /* Bytes, or text as UTF-8, with a final zero. */
  Py_ssize_t size;
  void *chars;          /* The characters of a string. */
  int kind;
  Py_ssize_t length;
  struct entry *next, *older, *newer;
} entry;

static entry **buckets = NULL;
static size_t n_buckets = 0, n_entries = 0;
static entry *newest = NULL;
static int depth = 0;
static SEXP kept = NULL;
static int *free_slots = NULL, n_free = 0;
static entry **writers = NULL;
static int n_writers = 0, max_writers = 0;

static SEXP api_env = NULL;
static SEXP state = NULL; /* The exception that is set. */
static int pending = 0;

static void *memory(void *old, size_t size) {
  void *out = realloc(old, size ? size : 1);
  if (out == NULL) Rf_error("out of memory in a converted C extension");
  return out;
}

static size_t bucket(SEXP object) {
  uintptr_t key = (uintptr_t)object;
  return (size_t)((key >> 4) ^ (key >> 13)) & (n_buckets - 1);
}

static entry *find(SEXP object) {
  if (n_buckets == 0) return NULL;
  for (entry *e = buckets[bucket(object)]; e; e = e->next) if (e->object == object) return e;
  return NULL;
}

static void more_buckets(void) {
  size_t old = n_buckets;
  entry **previous = buckets;
  size_t size = old ? old * 2 : 256;
  entry **table = (entry **)calloc(size, sizeof(entry *));
  if (table == NULL) Rf_error("out of memory in a converted C extension");
  buckets = table;
  n_buckets = size;
  for (size_t i = 0; i < old; i++) {
    for (entry *e = previous[i], *next; e; e = next) {
      next = e->next;
      size_t b = bucket(e->object);
      e->next = buckets[b];
      buckets[b] = e;
    }
  }
  free(previous);
}

static void more_slots(void) {
  int old = kept ? LENGTH(kept) : 0, size = old ? old * 2 : 256;
  SEXP bigger = PROTECT(Rf_allocVector(VECSXP, size));
  for (int i = 0; i < old; i++) SET_VECTOR_ELT(bigger, i, VECTOR_ELT(kept, i));
  R_PreserveObject(bigger);
  if (kept) R_ReleaseObject(kept);
  kept = bigger;
  UNPROTECT(1);
  free_slots = (int *)memory(free_slots, (size_t)size * sizeof(int));
  for (int i = size - 1; i >= old; i--) free_slots[n_free++] = i;
}

static void enlist(entry *e) {
  e->level = depth;
  e->older = newest;
  e->newer = NULL;
  if (newest) newest->newer = e;
  newest = e;
  e->listed = 1;
}

static void unlist(entry *e) {
  if (!e->listed) return;
  if (e->newer) e->newer->older = e->older;
  else newest = e->older;
  if (e->older) e->older->newer = e->newer;
  e->listed = 0;
}

static entry *add(SEXP object) {
  PROTECT(object);
  if (n_entries >= n_buckets) more_buckets();
  if (n_free == 0) more_slots();
  entry *e = (entry *)calloc(1, sizeof(entry));
  if (e == NULL) Rf_error("out of memory in a converted C extension");
  e->object = object;
  e->slot = free_slots[--n_free];
  SET_VECTOR_ELT(kept, e->slot, object);
  size_t b = bucket(object);
  e->next = buckets[b];
  buckets[b] = e;
  n_entries++;
  enlist(e);
  UNPROTECT(1);
  return e;
}

static entry *entry_of(SEXP object) {
  entry *e = find(object);
  return e ? e : add(object);
}

static void free_entry(entry *e) {
  entry **at = &buckets[bucket(e->object)];
  while (*at != e) at = &(*at)->next;
  *at = e->next;
  unlist(e);
  if (e->writer) {
    for (int i = 0; i < n_writers; i++) {
      if (writers[i] == e) {
        writers[i] = writers[--n_writers];
        break;
      }
    }
  }
  SET_VECTOR_ELT(kept, e->slot, R_NilValue);
  free_slots[n_free++] = e->slot;
  n_entries--;
  free(e->bytes);
  free(e->chars);
  free(e);
}

/* C code gave up a reference. A container may still have the object, so that
 * pointers to its text stay valid until the end of the call. */
static void drop(entry *e, int given_away) {
  if (e->refs > 0) e->refs--;
  if (e->refs > 0 || e->immortal) return;
  if ((e->bytes || e->chars) && (given_away || MAYBE_SHARED(e->object))) e->held = 1;
  if (!e->held) free_entry(e);
  else if (!e->listed) enlist(e);
}

static int is_constant(SEXP object) {
  return object == R_NilValue || object == pyport_true || object == pyport_false;
}

/* A new reference to an object. */
static PyObject *own(SEXP object) {
  if (object == NULL || is_constant(object)) return object;
  entry_of(object)->refs++;
  return object;
}

/* Keeps an object until the end of the call. */
static PyObject *hold(SEXP object) {
  if (object == NULL || is_constant(object)) return object;
  entry_of(object)->held = 1;
  return object;
}

/* A container takes over the reference of the C code. */
static void steal(SEXP object) {
  if (object == NULL || is_constant(object)) return;
  entry *e = find(object);
  if (e) drop(e, 1);
}

void Py_IncRef(PyObject *op) {
  own(op);
}

void Py_DecRef(PyObject *op) {
  if (op == NULL || is_constant(op)) return;
  entry *e = find(op);
  if (e) drop(e, 0);
}

PyObject *(Py_NewRef)(PyObject *op) {
  return own(op);
}

PyObject *(Py_XNewRef)(PyObject *op) {
  return own(op);
}

/* ---- Values that enter and leave C ---- */

/* Types are 'R' functions, and 'pyrt' makes a new one at each use. C code
 * compares pointers to types, so it always gets the first one. */
typedef struct {
  SEXP key;
  SEXP type;
} known_type;
static known_type *types = NULL;
static int n_types = 0, max_types = 0;

static SEXP intern_type(SEXP x) {
  SEXP key = Rf_getAttrib(x, Rf_install("cls_env"));
  if (TYPEOF(key) != ENVSXP) {
    key = Rf_getAttrib(x, Rf_install("pyrt_type"));
    if (TYPEOF(key) != STRSXP || XLENGTH(key) != 1) return x;
    key = Rf_installTrChar(STRING_ELT(key, 0));
  }
  for (int i = 0; i < n_types; i++) if (types[i].key == key) return types[i].type;
  if (n_types == max_types) {
    max_types = max_types ? max_types * 2 : 64;
    types = (known_type *)memory(types, (size_t)max_types * sizeof(known_type));
  }
  entry *e = entry_of(x);
  e->immortal = 1;
  unlist(e);
  types[n_types].key = key;
  types[n_types].type = x;
  n_types++;
  return x;
}

static SEXP enter(SEXP x) {
  if (TYPEOF(x) == LGLSXP && XLENGTH(x) == 1 && !Rf_isObject(x)) return LOGICAL(x)[0] ? pyport_true : pyport_false;
  if (TYPEOF(x) == CLOSXP) {
    PROTECT(x);
    x = intern_type(x);
    UNPROTECT(1);
  }
  return x;
}

static void write_back(entry *e);

static void write_shared(void) {
  for (int i = 0; i < n_writers; i++) if (MAYBE_SHARED(writers[i]->object)) write_back(writers[i]);
}

static SEXP evaluate(SEXP call, SEXP env) {
  PROTECT(call);
  if (n_writers) write_shared();
  SEXP value = Rf_eval(call, env);
  UNPROTECT(1);
  return value;
}

static void set_pending(SEXP exception) {
  SET_VECTOR_ELT(state, 0, exception);
  pending = 1;
}

/* Runs a function of 'pyrt'. The result is NULL if there was an exception. */
static SEXP run(SEXP call) {
  SEXP value = evaluate(call, api_env);
  if (TYPEOF(value) == VECSXP && Rf_isObject(value) && Rf_inherits(value, "pyrt_c_error")) {
    set_pending(VECTOR_ELT(value, 0));
    return NULL;
  }
  return value;
}

static SEXP plain_tuple(SEXP items) {
  return run(Rf_lang2(Rf_install("tuple"), items));
}

static int is_arguments(SEXP x) {
  return TYPEOF(x) == VECSXP && !Rf_isObject(x);
}

/* The arguments of a function are an 'R' list in C, and a tuple elsewhere. */
static SEXP leave(SEXP x) {
  return x != NULL && is_arguments(x) ? plain_tuple(x) : x;
}

static PyObject *null_error(void) {
  if (!pending) PyErr_SetString(PyExc_SystemError, "null argument to internal routine");
  return NULL;
}

static SEXP api1(const char *name, SEXP a) {
  if (a == NULL) return null_error();
  a = PROTECT(leave(a));
  SEXP out = run(Rf_lang2(Rf_install(name), a));
  UNPROTECT(1);
  return out;
}

static SEXP api2(const char *name, SEXP a, SEXP b) {
  if (a == NULL || b == NULL) return null_error();
  a = PROTECT(leave(a));
  b = PROTECT(leave(b));
  SEXP out = run(Rf_lang3(Rf_install(name), a, b));
  UNPROTECT(2);
  return out;
}

static SEXP api3(const char *name, SEXP a, SEXP b, SEXP c) {
  if (a == NULL || b == NULL || c == NULL) return null_error();
  a = PROTECT(leave(a));
  b = PROTECT(leave(b));
  c = PROTECT(leave(c));
  SEXP out = run(Rf_lang4(Rf_install(name), a, b, c));
  UNPROTECT(3);
  return out;
}

static SEXP api4(const char *name, SEXP a, SEXP b, SEXP c, SEXP d) {
  if (a == NULL || b == NULL || c == NULL || d == NULL) return null_error();
  a = PROTECT(leave(a));
  b = PROTECT(leave(b));
  c = PROTECT(leave(c));
  d = PROTECT(leave(d));
  SEXP out = run(Rf_lang5(Rf_install(name), a, b, c, d));
  UNPROTECT(4);
  return out;
}

/* A result of 'pyrt' as a new reference. */
static PyObject *result(SEXP value) {
  return value == NULL ? NULL : own(enter(value));
}

static int truth(SEXP value) {
  return value == NULL ? -1 : LOGICAL(value)[0];
}

static int status(SEXP value) {
  return value == NULL ? -1 : 0;
}

static SEXP ascii(const char *text) {
  return Rf_mkString(text);
}

static SEXP or_none(SEXP x) {
  return x == NULL ? R_NilValue : x;
}

static SEXP optional_text(const char *text) {
  return text == NULL ? R_NilValue : ascii(text);
}

static SEXP get_var(SEXP env, SEXP name) {
#if R_VERSION >= R_Version(4, 5, 0)
  return R_getVarEx(name, env, FALSE, R_NilValue);
#else
  SEXP value = Rf_findVarInFrame(env, name);
  if (value == R_UnboundValue) return R_NilValue;
  if (TYPEOF(value) == PROMSXP) value = Rf_eval(value, env);
  return value;
#endif
}

typedef struct {
  const char *name;
  SEXP value;
} known_builtin;
static known_builtin *builtins = NULL;
static int n_builtins = 0, max_builtins = 0;

PyObject *pyport_builtin(const char *name) {
  for (int i = 0; i < n_builtins; i++) {
    if (builtins[i].name == name || strcmp(builtins[i].name, name) == 0) return builtins[i].value;
  }
  SEXP value = run(Rf_lang2(Rf_install("builtin"), PROTECT(ascii(name))));
  UNPROTECT(1);
  if (value == NULL) Rf_error("'%s' is not a built-in object", name);
  PROTECT(value = enter(value));
  if (n_builtins == max_builtins) {
    max_builtins = max_builtins ? max_builtins * 2 : 64;
    builtins = (known_builtin *)memory(builtins, (size_t)max_builtins * sizeof(known_builtin));
  }
  entry *e = entry_of(value);
  e->immortal = 1;
  unlist(e);
  builtins[n_builtins].name = name;
  builtins[n_builtins].value = value;
  n_builtins++;
  UNPROTECT(1);
  return value;
}

/* The built-in type of an 'R' object, "instance" for an object whose class
 * 'pyrt' has to look up, or NULL if it has none of the types below. */
static const char *kind_of(SEXP op) {
  if (op == R_NilValue) return NULL;
  switch (TYPEOF(op)) {
  case LGLSXP: return Rf_isObject(op) ? "instance" : "bool";
  case INTSXP: return Rf_isObject(op) ? "instance" : "int";
  case REALSXP: return Rf_isObject(op) ? "instance" : "float";
  case CPLXSXP: return Rf_isObject(op) ? "instance" : "complex";
  case STRSXP: return Rf_isObject(op) ? "instance" : "str";
  case RAWSXP: return !Rf_isObject(op) ? "bytes" : Rf_inherits(op, "bigz") ? "int" : "instance";
  case VECSXP: return Rf_isObject(op) ? "instance" : "tuple";
  case ENVSXP:
    if (Rf_inherits(op, "pyrt_instance")) return "instance";
    if (Rf_inherits(op, "pyrt_list")) return "list";
    if (Rf_inherits(op, "pyrt_dict")) return "dict";
    if (Rf_inherits(op, "pyrt_tuple")) return "tuple";
    if (Rf_inherits(op, "pyrt_frozenset")) return "frozenset";
    if (Rf_inherits(op, "pyrt_set")) return "set";
    if (Rf_inherits(op, "pyrt_bytearray")) return "bytearray";
    return "instance";
  default: return "instance";
  }
}

int pyport_is(PyObject *op, const char *type) {
  if (op == NULL) return 0;
  const char *kind = kind_of(op);
  if (kind == NULL) return 0;
  if (strcmp(kind, type) == 0) return 1;
  if (strcmp(kind, "bool") == 0) return strcmp(type, "int") == 0;
  if (strcmp(kind, "instance") != 0) return 0;
  SEXP name = PROTECT(ascii(type));
  int out = truth(api2("is", op, name));
  UNPROTECT(1);
  if (out < 0) PyErr_Clear();
  return out > 0;
}

int pyport_is_exact(PyObject *op, const char *type) {
  if (op == NULL) return 0;
  const char *kind = kind_of(op);
  if (kind == NULL || strcmp(kind, type) != 0) return 0;
  /* Subclasses such as 'OrderedDict' have their own class first. */
  if (TYPEOF(op) != ENVSXP) return 1;
  SEXP classes = Rf_getAttrib(op, R_ClassSymbol);
  return TYPEOF(classes) == STRSXP && strncmp(CHAR(STRING_ELT(classes, 0)), "pyrt_", 5) == 0 &&
    strcmp(CHAR(STRING_ELT(classes, 0)) + 5, type) == 0;
}

PyTypeObject *pyport_type(PyObject *op) {
  const char *kind = kind_of(op);
  if (kind != NULL && strcmp(kind, "instance") != 0 && pyport_is_exact(op, kind)) return pyport_builtin(kind);
  SEXP type = api1("type", op);
  return type == NULL ? NULL : hold(enter(type));
}

/* The name of the type of an object, for messages. */
static const char *type_name(SEXP op) {
  static char name[256];
  int set = pending;
  SEXP old = PROTECT(VECTOR_ELT(state, 0));
  SEXP label = api1("type_name", op);
  snprintf(name, sizeof(name), "%s", label == NULL ? "object" : CHAR(STRING_ELT(label, 0)));
  SET_VECTOR_ELT(state, 0, old);
  pending = set;
  UNPROTECT(1);
  return name;
}

const char *_PyType_Name(PyTypeObject *type) {
  SEXP name = api1("class_name", type);
  if (name == NULL) return NULL;
  hold(name);
  return CHAR(STRING_ELT(name, 0));
}

/* ---- Memory ---- */
void *PyMem_Malloc(size_t size) {
  return size > (size_t)PY_SSIZE_T_MAX ? NULL : malloc(size ? size : 1);
}

void *PyMem_Calloc(size_t count, size_t size) {
  if (size != 0 && count > (size_t)PY_SSIZE_T_MAX / size) return NULL;
  return count == 0 || size == 0 ? calloc(1, 1) : calloc(count, size);
}

void *PyMem_Realloc(void *old, size_t size) {
  return size > (size_t)PY_SSIZE_T_MAX ? NULL : realloc(old, size ? size : 1);
}

void PyMem_Free(void *old) {
  free(old);
}

/* ---- Exceptions ---- */
void PyErr_SetObject(PyObject *type, PyObject *value) {
  SEXP exception = api2("error", type, or_none(value));
  if (exception != NULL) set_pending(exception);
}

void PyErr_SetNone(PyObject *type) {
  PyErr_SetObject(type, R_NilValue);
}

void PyErr_SetString(PyObject *type, const char *message) {
  PyObject *text = PyUnicode_DecodeUTF8(message, (Py_ssize_t)strlen(message), "replace");
  if (text == NULL) return;
  PyErr_SetObject(type, text);
  Py_DecRef(text);
}

PyObject *PyErr_FormatV(PyObject *type, const char *format, va_list args) {
  PyErr_Clear();
  PyObject *text = PyUnicode_FromFormatV(format, args);
  if (text == NULL) return NULL;
  PyErr_SetObject(type, text);
  Py_DecRef(text);
  return NULL;
}

PyObject *PyErr_Format(PyObject *type, const char *format, ...) {
  va_list args;
  va_start(args, format);
  PyErr_FormatV(type, format, args);
  va_end(args);
  return NULL;
}

PyObject *PyErr_NoMemory(void) {
  PyErr_SetNone(PyExc_MemoryError);
  return NULL;
}

int PyErr_BadArgument(void) {
  PyErr_SetString(PyExc_TypeError, "bad argument type for built-in operation");
  return 0;
}

static PyObject *bad_call(void) {
  PyErr_SetString(PyExc_SystemError, "bad argument to internal function");
  return NULL;
}

PyObject *PyErr_Occurred(void) {
  if (!pending) return NULL;
  SEXP type = run(Rf_lang2(Rf_install("error_type"), VECTOR_ELT(state, 0)));
  return type == NULL ? PyExc_SystemError : hold(enter(type));
}

void PyErr_Clear(void) {
  if (!pending) return;
  pending = 0;
  SET_VECTOR_ELT(state, 0, R_NilValue);
}

int PyErr_GivenExceptionMatches(PyObject *given, PyObject *type) {
  if (given == NULL || type == NULL) return 0;
  int set = pending;
  SEXP old = PROTECT(VECTOR_ELT(state, 0));
  int out = truth(api2("error_matches", given, type));
  SET_VECTOR_ELT(state, 0, old);
  pending = set;
  UNPROTECT(1);
  return out > 0;
}

int PyErr_ExceptionMatches(PyObject *type) {
  return pending ? PyErr_GivenExceptionMatches(VECTOR_ELT(state, 0), type) : 0;
}

PyObject *PyErr_GetRaisedException(void) {
  if (!pending) return NULL;
  SEXP exception = PROTECT(VECTOR_ELT(state, 0));
  PyErr_Clear();
  PyObject *out = result(run(Rf_lang2(Rf_install("error_value"), exception)));
  UNPROTECT(1);
  return out;
}

void PyErr_SetRaisedException(PyObject *exception) {
  if (exception == NULL) {
    PyErr_Clear();
    return;
  }
  SEXP value = api1("raisable", exception);
  if (value != NULL) set_pending(value);
  steal(exception);
}

void PyErr_Fetch(PyObject **type, PyObject **value, PyObject **traceback) {
  *type = own(PyErr_Occurred());
  *traceback = NULL;
  *value = PyErr_GetRaisedException();
}

void PyErr_Restore(PyObject *type, PyObject *value, PyObject *traceback) {
  if (type == NULL) {
    PyErr_Clear();
  } else {
    PyErr_SetObject(type, value);
  }
  steal(type);
  steal(value);
  steal(traceback);
}

void PyErr_NormalizeException(PyObject **type, PyObject **value, PyObject **traceback) {
  (void)traceback;
  if (*type == NULL) return;
  int set = pending;
  SEXP old = PROTECT(VECTOR_ELT(state, 0));
  PyErr_SetObject(*type, *value);
  PyObject *made = PyErr_GetRaisedException();
  steal(*value);
  *value = made;
  SET_VECTOR_ELT(state, 0, old);
  pending = set;
  UNPROTECT(1);
}

PyObject *PyErr_NewExceptionWithDoc(const char *name, const char *doc, PyObject *base, PyObject *dict) {
  SEXP r_name = PROTECT(ascii(name)), r_doc = PROTECT(optional_text(doc));
  PyObject *out = result(api4("exception_class", r_name, or_none(base), or_none(dict), r_doc));
  UNPROTECT(2);
  return out;
}

PyObject *PyErr_NewException(const char *name, PyObject *base, PyObject *dict) {
  return PyErr_NewExceptionWithDoc(name, NULL, base, dict);
}

static int warn(PyObject *category, PyObject *message, Py_ssize_t level) {
  if (message == NULL) return -1;
  SEXP r_level = PROTECT(Rf_ScalarInteger((int)level));
  int out = status(api3("warn", category == NULL ? PyExc_RuntimeWarning : category, message, r_level));
  UNPROTECT(1);
  Py_DecRef(message);
  return out;
}

int PyErr_WarnEx(PyObject *category, const char *message, Py_ssize_t level) {
  return warn(category, PyUnicode_FromString(message), level);
}

int PyErr_WarnFormat(PyObject *category, Py_ssize_t level, const char *format, ...) {
  va_list args;
  va_start(args, format);
  PyObject *message = PyUnicode_FromFormatV(format, args);
  va_end(args);
  return warn(category, message, level);
}

int PyErr_CheckSignals(void) {
  R_CheckUserInterrupt();
  return 0;
}

/* ---- Numbers ---- */
typedef struct {
  int negative;
  int over;                 /* More than 64 bits. */
  unsigned long long size;
  unsigned long long low;   /* The last 64 bits, as in two's complement. */
} int_parts;

static unsigned long long halves(double high, double low) {
  return ((unsigned long long)high << 32) | (unsigned long long)low;
}

static int parts_from(SEXP value, int_parts *out) {
  if (value == NULL) return 0;
  const double *part = REAL(value);
  out->negative = part[0] != 0;
  out->over = part[1] != 0;
  out->size = halves(part[2], part[3]);
  out->low = halves(part[4], part[5]);
  return 1;
}

static int parts_of(PyObject *op, int strict, int_parts *out) {
  if (op == NULL) {
    null_error();
    return 0;
  }
  if ((TYPEOF(op) == INTSXP || TYPEOF(op) == LGLSXP) && !Rf_isObject(op)) {
    long long value = TYPEOF(op) == INTSXP ? INTEGER(op)[0] : LOGICAL(op)[0];
    out->negative = value < 0;
    out->over = 0;
    out->size = (unsigned long long)(value < 0 ? -value : value);
    out->low = (unsigned long long)value;
    return 1;
  }
  return parts_from(api2("int_parts", op, strict ? pyport_true : pyport_false), out);
}

static PyObject *make_int(int negative, unsigned long long size) {
  if (size <= INT_MAX) return own(Rf_ScalarInteger(negative ? -(int)size : (int)size));
  SEXP high = PROTECT(Rf_ScalarReal((double)(size >> 32)));
  SEXP low = PROTECT(Rf_ScalarReal((double)(size & 0xffffffffULL)));
  PyObject *out = result(api3("int", negative ? pyport_true : pyport_false, high, low));
  UNPROTECT(2);
  return out;
}

PyObject *PyLong_FromLongLong(long long value) {
  return make_int(value < 0, value < 0 ? 0ULL - (unsigned long long)value : (unsigned long long)value);
}

PyObject *PyLong_FromUnsignedLongLong(unsigned long long value) {
  return make_int(0, value);
}

PyObject *PyLong_FromLong(long value) {
  return PyLong_FromLongLong(value);
}

PyObject *PyLong_FromUnsignedLong(unsigned long value) {
  return make_int(0, value);
}

PyObject *PyLong_FromSsize_t(Py_ssize_t value) {
  return PyLong_FromLongLong(value);
}

PyObject *PyLong_FromSize_t(size_t value) {
  return make_int(0, value);
}

PyObject *PyLong_FromDouble(double value) {
  SEXP number = PROTECT(Rf_ScalarReal(value));
  PyObject *out = result(api1("as_int", number));
  UNPROTECT(1);
  return out;
}

PyObject *PyLong_FromString(const char *text, char **end, int base) {
  SEXP r_text = PROTECT(ascii(text)), r_base = PROTECT(Rf_ScalarInteger(base));
  PyObject *out = result(api2("int_value", r_text, r_base));
  UNPROTECT(2);
  if (end != NULL) *end = (char *)text + (out == NULL ? 0 : strlen(text));
  return out;
}

/* Reads a signed integer. The result is -1, 0 or 1 for a value below, in and
 * above the range, and 2 after an exception. */
static int signed_value(PyObject *op, int strict, long long min, long long max, long long *out) {
  int_parts parts;
  *out = -1;
  if (!parts_of(op, strict, &parts)) return 2;
  unsigned long long limit = parts.negative ? 0ULL - (unsigned long long)min : (unsigned long long)max;
  if (parts.over || parts.size > limit) return parts.negative ? -1 : 1;
  *out = (long long)parts.low;
  return 0;
}

static long long signed_or_error(PyObject *op, int strict, long long min, long long max, const char *message) {
  long long value;
  int out = signed_value(op, strict, min, max, &value);
  if (out == 1 || out == -1) PyErr_SetString(PyExc_OverflowError, message);
  return value;
}

long PyLong_AsLong(PyObject *op) {
  return (long)signed_or_error(op, 0, LONG_MIN, LONG_MAX, "Python int too large to convert to C long");
}

int PyLong_AsInt(PyObject *op) {
  return (int)signed_or_error(op, 0, INT_MIN, INT_MAX, "Python int too large to convert to C int");
}

long long PyLong_AsLongLong(PyObject *op) {
  return signed_or_error(op, 0, LLONG_MIN, LLONG_MAX, "int too big to convert");
}

Py_ssize_t PyLong_AsSsize_t(PyObject *op) {
  return (Py_ssize_t)signed_or_error(op, 1, PY_SSIZE_T_MIN, PY_SSIZE_T_MAX, "Python int too large to convert to C ssize_t");
}

long long PyLong_AsLongLongAndOverflow(PyObject *op, int *overflow) {
  long long value;
  int out = signed_value(op, 0, LLONG_MIN, LLONG_MAX, &value);
  *overflow = out == 2 ? 0 : out;
  return value;
}

long PyLong_AsLongAndOverflow(PyObject *op, int *overflow) {
  long long value;
  int out = signed_value(op, 0, LONG_MIN, LONG_MAX, &value);
  *overflow = out == 2 ? 0 : out;
  return (long)value;
}

static unsigned long long unsigned_or_error(PyObject *op, unsigned long long max, const char *negative, const char *large) {
  int_parts parts;
  if (!parts_of(op, 1, &parts)) return (unsigned long long)-1;
  if (parts.negative || parts.over || parts.size > max) {
    PyErr_SetString(PyExc_OverflowError, parts.negative ? negative : large);
    return (unsigned long long)-1;
  }
  return parts.size;
}

unsigned long PyLong_AsUnsignedLong(PyObject *op) {
  return (unsigned long)unsigned_or_error(op, ULONG_MAX, "can't convert negative value to unsigned int",
                                          "Python int too large to convert to C unsigned long");
}

unsigned long long PyLong_AsUnsignedLongLong(PyObject *op) {
  return unsigned_or_error(op, ULLONG_MAX, "can't convert negative int to unsigned", "int too big to convert");
}

size_t PyLong_AsSize_t(PyObject *op) {
  return (size_t)unsigned_or_error(op, SIZE_MAX, "can't convert negative value to size_t",
                                   "Python int too large to convert to C size_t");
}

unsigned long long PyLong_AsUnsignedLongLongMask(PyObject *op) {
  int_parts parts;
  return parts_of(op, 0, &parts) ? parts.low : (unsigned long long)-1;
}

unsigned long PyLong_AsUnsignedLongMask(PyObject *op) {
  return (unsigned long)PyLong_AsUnsignedLongLongMask(op);
}

PyObject *PyFloat_FromDouble(double value) {
  return own(Rf_ScalarReal(value));
}

PyObject *PyFloat_FromString(PyObject *op) {
  return result(api1("as_float", op));
}

double PyFloat_AsDouble(PyObject *op) {
  if (op != NULL && !Rf_isObject(op)) {
    if (TYPEOF(op) == REALSXP) return REAL(op)[0];
    if (TYPEOF(op) == INTSXP) return INTEGER(op)[0];
  }
  SEXP value = api1("float", op);
  return value == NULL ? -1.0 : REAL(value)[0];
}

double PyLong_AsDouble(PyObject *op) {
  if (!pyport_is(op, "int")) {
    PyErr_SetString(PyExc_TypeError, "an integer is required");
    return -1.0;
  }
  return PyFloat_AsDouble(op);
}

PyObject *PyBool_FromLong(long value) {
  return value ? pyport_true : pyport_false;
}

PyObject *PyComplex_FromDoubles(double real, double imag) {
  Rcomplex value;
  value.r = real;
  value.i = imag;
  return own(Rf_ScalarComplex(value));
}

double PyComplex_RealAsDouble(PyObject *op) {
  if (!pyport_is(op, "complex")) return PyFloat_AsDouble(op);
  SEXP value = api1("complex", op);
  return value == NULL ? -1.0 : COMPLEX(value)[0].r;
}

double PyComplex_ImagAsDouble(PyObject *op) {
  if (!pyport_is(op, "complex")) return 0.0;
  SEXP value = api1("complex", op);
  return value == NULL ? -1.0 : COMPLEX(value)[0].i;
}

int PyNumber_Check(PyObject *op) {
  return op != NULL && truth(api1("is_number", op)) > 0;
}

int PyIndex_Check(PyObject *op) {
  return op != NULL && truth(api1("is_index", op)) > 0;
}

static SEXP binary(const char *name, PyObject *a, PyObject *b) {
  SEXP r_name = PROTECT(ascii(name));
  SEXP out = api3("binary", r_name, a, b);
  UNPROTECT(1);
  return out;
}

#define BINARY(function, name) \
  PyObject *function(PyObject *a, PyObject *b) { return result(binary(name, a, b)); }
BINARY(PyNumber_Add, "add")
BINARY(PyNumber_Subtract, "subtract")
BINARY(PyNumber_Multiply, "multiply")
BINARY(PyNumber_MatrixMultiply, "matmul")
BINARY(PyNumber_TrueDivide, "divide")
BINARY(PyNumber_FloorDivide, "floordiv")
BINARY(PyNumber_Remainder, "remainder")
BINARY(PyNumber_Divmod, "divmod")
BINARY(PyNumber_And, "and")
BINARY(PyNumber_Or, "or")
BINARY(PyNumber_Xor, "xor")
BINARY(PyNumber_Lshift, "lshift")
BINARY(PyNumber_Rshift, "rshift")

#define UNARY(function, name) \
  PyObject *function(PyObject *op) { return result(api1(name, op)); }
UNARY(PyNumber_Negative, "negative")
UNARY(PyNumber_Positive, "positive")
UNARY(PyNumber_Absolute, "absolute")
UNARY(PyNumber_Invert, "invert")
UNARY(PyNumber_Long, "as_int")
UNARY(PyNumber_Float, "as_float")
UNARY(PyNumber_Index, "index")

PyObject *PyNumber_Power(PyObject *a, PyObject *b, PyObject *modulo) {
  return result(api3("power", a, b, or_none(modulo)));
}

Py_ssize_t PyNumber_AsSsize_t(PyObject *op, PyObject *error) {
  long long value;
  int out = signed_value(op, 0, PY_SSIZE_T_MIN, PY_SSIZE_T_MAX, &value);
  if (out == 0 || out == 2) return (Py_ssize_t)value;
  if (error == NULL) return out < 0 ? PY_SSIZE_T_MIN : PY_SSIZE_T_MAX;
  PyErr_Format(error, "cannot fit '%.200s' into an index-sized integer", type_name(op));
  return -1;
}

/* Calls a method of an object. */
static SEXP method(PyObject *op, const char *name, int count, SEXP *args) {
  if (op == NULL) return null_error();
  SEXP call = R_NilValue;
  PROTECT_INDEX at;
  PROTECT_WITH_INDEX(call, &at);
  for (int i = count - 1; i >= 0; i--) {
    if (args[i] == NULL) {
      UNPROTECT(1);
      return null_error();
    }
    SEXP arg = PROTECT(leave(args[i]));
    REPROTECT(call = Rf_cons(arg, call), at);
    UNPROTECT(1);
  }
  REPROTECT(call = Rf_cons(PROTECT(ascii(name)), call), at);
  UNPROTECT(1);
  REPROTECT(call = Rf_cons(PROTECT(leave(op)), call), at);
  UNPROTECT(1);
  REPROTECT(call = Rf_lcons(Rf_install("method"), call), at);
  SEXP out = run(call);
  UNPROTECT(1);
  return out;
}

static SEXP size_object(Py_ssize_t value) {
  return value >= INT_MIN + 1LL && value <= INT_MAX ? Rf_ScalarInteger((int)value) : Rf_ScalarReal((double)value);
}

/* ---- Text ---- */

/* 'R' strings cannot have the character NUL or half of a surrogate pair. 'pyrt'
 * has private characters for them. */
#define HELD_NUL 0x10D7FF
#define HELD_FIRST 0x10D800
#define HELD_LAST 0x10DFFF

typedef struct {
  char *data;
  size_t used;
  size_t size;
} text_buffer;

static void put_bytes(text_buffer *out, const char *data, size_t size) {
  if (out->used + size + 1 > out->size) {
    out->size = (out->used + size + 1) * 2;
    out->data = (char *)memory(out->data, out->size);
  }
  if (size) memcpy(out->data + out->used, data, size);
  out->used += size;
  out->data[out->used] = 0;
}

static int utf8(Py_UCS4 c, char *out) {
  if (c == 0) c = HELD_NUL;
  else if (c >= 0xD800 && c <= 0xDFFF) c += HELD_FIRST - 0xD800;
  if (c < 0x80) {
    out[0] = (char)c;
    return 1;
  }
  if (c < 0x800) {
    out[0] = (char)(0xC0 | (c >> 6));
    out[1] = (char)(0x80 | (c & 0x3F));
    return 2;
  }
  if (c < 0x10000) {
    out[0] = (char)(0xE0 | (c >> 12));
    out[1] = (char)(0x80 | ((c >> 6) & 0x3F));
    out[2] = (char)(0x80 | (c & 0x3F));
    return 3;
  }
  out[0] = (char)(0xF0 | (c >> 18));
  out[1] = (char)(0x80 | ((c >> 12) & 0x3F));
  out[2] = (char)(0x80 | ((c >> 6) & 0x3F));
  out[3] = (char)(0x80 | (c & 0x3F));
  return 4;
}

/* The next character of valid UTF-8. */
static Py_UCS4 next_point(const char **at) {
  const unsigned char *p = (const unsigned char *)*at;
  Py_UCS4 c = p[0];
  int size = c < 0x80 ? 1 : c < 0xE0 ? 2 : c < 0xF0 ? 3 : 4;
  if (size > 1) {
    c &= 0xFFu >> (size + 1);
    for (int i = 1; i < size; i++) c = (c << 6) | (p[i] & 0x3Fu);
  }
  *at += size;
  if (c == HELD_NUL) return 0;
  if (c >= HELD_FIRST && c <= HELD_LAST) return c - HELD_FIRST + 0xD800;
  return c;
}

/* Whether bytes are UTF-8 that an 'R' string can have as it is. */
static int is_plain_utf8(const char *text, size_t size) {
  const unsigned char *p = (const unsigned char *)text, *end = p + size;
  while (p < end) {
    if (*p == 0) return 0;
    if (*p < 0x80) {
      p++;
      continue;
    }
    int more = *p >= 0xC2 && *p < 0xE0 ? 1 : *p >= 0xE0 && *p < 0xF0 ? 2 : *p >= 0xF0 && *p < 0xF5 ? 3 : 0;
    if (more == 0 || end - p <= more) return 0;
    for (int i = 1; i <= more; i++) if ((p[i] & 0xC0) != 0x80) return 0;
    if ((*p == 0xE0 && p[1] < 0xA0) || (*p == 0xED && p[1] > 0x9F) || (*p == 0xF0 && p[1] < 0x90) ||
        (*p == 0xF4 && p[1] > 0x8F)) return 0;
    if (*p == 0xF4 && p[1] == 0x8D && (p[2] > 0x9F || (p[2] == 0x9F && p[3] == 0xBF))) return 0;
    p += more + 1;
  }
  return 1;
}

/* 0 for a string without private characters, 1 if it has NUL, 2 if it has
 * surrogates. */
static int held_characters(const char *text) {
  int out = 0;
  for (const char *p = text; (p = strstr(p, "\xF4\x8D")) != NULL; p += 4) {
    unsigned char third = (unsigned char)p[2];
    if (third > 0x9F) return 2;
    if (third == 0x9F && (unsigned char)p[3] == 0xBF) out = 1;
  }
  return out;
}

static SEXP make_string(const char *text, size_t size) {
  if (size > INT_MAX) Rf_error("a string of a converted C extension is too long for 'R'");
  SEXP string = PROTECT(Rf_mkCharLenCE(text, (int)size, CE_UTF8));
  SEXP out = Rf_ScalarString(string);
  UNPROTECT(1);
  return out;
}

static SEXP make_raw(const char *bytes, size_t size) {
  SEXP out = Rf_allocVector(RAWSXP, (R_xlen_t)size);
  if (size) memcpy(RAW(out), bytes, size);
  return out;
}

static Py_UCS4 read_point(const void *data, int kind, Py_ssize_t i) {
  return PyUnicode_READ(kind, data, i);
}

static SEXP string_from_points(const void *data, int kind, Py_ssize_t size) {
  text_buffer out = {NULL, 0, 0};
  put_bytes(&out, "", 0);
  for (Py_ssize_t i = 0; i < size; i++) {
    char one[4];
    put_bytes(&out, one, (size_t)utf8(read_point(data, kind, i), one));
  }
  SEXP string = make_string(out.data, out.used);
  free(out.data);
  return string;
}

static void write_back(entry *e) {
  if (e->chars) {
    SEXP string = PROTECT(string_from_points(e->chars, e->kind, e->length));
    SET_STRING_ELT(e->object, 0, STRING_ELT(string, 0));
    UNPROTECT(1);
  } else if (e->size) {
    memcpy(RAW(e->object), e->bytes, (size_t)e->size);
  }
}

static void add_writer(entry *e) {
  if (n_writers == max_writers) {
    max_writers = max_writers ? max_writers * 2 : 16;
    writers = (entry **)memory(writers, (size_t)max_writers * sizeof(entry *));
  }
  writers[n_writers++] = e;
  e->writer = 1;
  e->fresh = 1;
}

/* The plain string of a string or of an object of a subclass of 'str'. */
static SEXP text_value(PyObject *op) {
  if (op == NULL) return null_error();
  if (TYPEOF(op) == STRSXP && !Rf_isObject(op)) return op;
  if (!pyport_is(op, "str")) {
    PyErr_BadArgument();
    return NULL;
  }
  SEXP value = api1("data", op);
  return value == NULL ? NULL : hold(value);
}

static const char *text_utf8(SEXP text) {
  entry *e = find(text);
  if (e && e->fresh) write_back(e);
  return Rf_translateCharUTF8(STRING_ELT(text, 0));
}

/* The characters of a string, which stay in the table until the end of the call. */
static entry *text_chars(SEXP text) {
  entry *e = entry_of(text);
  if (e->chars) return e;
  if (e->refs == 0) e->held = 1;
  const char *start = text_utf8(text), *end = start + strlen(start);
  Py_ssize_t count = 0;
  Py_UCS4 max = 0;
  for (const char *p = start; p < end; count++) {
    Py_UCS4 c = next_point(&p);
    if (c > max) max = c;
  }
  e->kind = max < 0x100 ? 1 : max < 0x10000 ? 2 : 4;
  e->length = count;
  e->chars = memory(NULL, (size_t)(count + 1) * (size_t)e->kind);
  const char *p = start;
  for (Py_ssize_t i = 0; i < count; i++) {
    Py_UCS4 c = next_point(&p);
    PyUnicode_WRITE(e->kind, e->chars, i, c);
  }
  PyUnicode_WRITE(e->kind, e->chars, count, 0);
  return e;
}

int pyport_text_kind(PyObject *op) {
  SEXP text = text_value(op);
  return text == NULL ? 0 : text_chars(text)->kind;
}

void *pyport_text_data(PyObject *op) {
  SEXP text = text_value(op);
  return text == NULL ? NULL : text_chars(text)->chars;
}

Py_UCS4 pyport_text_max(PyObject *op) {
  SEXP text = text_value(op);
  if (text == NULL) return 0;
  entry *e = text_chars(text);
  if (e->kind == 4) return 0x10FFFF;
  if (e->kind == 2) return 0xFFFF;
  for (Py_ssize_t i = 0; i < e->length; i++) if (((Py_UCS1 *)e->chars)[i] > 127) return 255;
  return 127;
}

Py_ssize_t PyUnicode_GetLength(PyObject *op) {
  SEXP text = text_value(op);
  if (text == NULL) return -1;
  entry *e = find(text);
  if (e && e->chars) return e->length;
  const char *p = text_utf8(text);
  if (strlen(p) > 64) return text_chars(text)->length;
  Py_ssize_t count = 0;
  for (; *p; p++) if (((unsigned char)*p & 0xC0) != 0x80) count++;
  return count;
}

Py_UCS4 PyUnicode_ReadChar(PyObject *op, Py_ssize_t index) {
  SEXP text = text_value(op);
  if (text == NULL) return (Py_UCS4)-1;
  entry *e = text_chars(text);
  if (index < 0 || index >= e->length) {
    PyErr_SetString(PyExc_IndexError, "string index out of range");
    return (Py_UCS4)-1;
  }
  return read_point(e->chars, e->kind, index);
}

PyObject *PyUnicode_New(Py_ssize_t size, Py_UCS4 max) {
  if (size < 0) {
    PyErr_SetString(PyExc_SystemError, "Negative size passed to PyUnicode_New");
    return NULL;
  }
  PyObject *out = own(Rf_ScalarString(R_BlankString));
  entry *e = find(out);
  e->kind = max < 0x100 ? 1 : max < 0x10000 ? 2 : 4;
  e->length = size;
  e->chars = calloc((size_t)size + 1, (size_t)e->kind);
  if (e->chars == NULL) Rf_error("out of memory in a converted C extension");
  add_writer(e);
  return out;
}

static int check_point(Py_UCS4 c) {
  if (c < HELD_NUL || c > HELD_LAST) return 1;
  SEXP point = PROTECT(Rf_ScalarInteger((int)c));
  int out = api1("character", point) != NULL;
  UNPROTECT(1);
  return out;
}

PyObject *PyUnicode_FromKindAndData(int kind, const void *data, Py_ssize_t size) {
  if (size < 0) {
    PyErr_SetString(PyExc_ValueError, "size must be positive");
    return NULL;
  }
  if (kind != 1 && kind != 2 && kind != 4) {
    PyErr_SetString(PyExc_SystemError, "invalid kind");
    return NULL;
  }
  if (kind == 4) for (Py_ssize_t i = 0; i < size; i++) if (!check_point(read_point(data, kind, i))) return NULL;
  return own(string_from_points(data, kind, size));
}

PyObject *PyUnicode_FromOrdinal(int ordinal) {
  if (ordinal < 0 || ordinal > 0x10FFFF) {
    PyErr_SetString(PyExc_ValueError, "chr() arg not in range(0x110000)");
    return NULL;
  }
  Py_UCS4 c = (Py_UCS4)ordinal;
  return PyUnicode_FromKindAndData(4, &c, 1);
}

PyObject *PyUnicode_Decode(const char *text, Py_ssize_t size, const char *encoding, const char *errors) {
  SEXP bytes = PROTECT(make_raw(text, (size_t)size));
  SEXP r_encoding = PROTECT(ascii(encoding ? encoding : "utf-8")), r_errors = PROTECT(ascii(errors ? errors : "strict"));
  PyObject *out = result(api3("decode", bytes, r_encoding, r_errors));
  UNPROTECT(3);
  return out;
}

PyObject *PyUnicode_DecodeUTF8(const char *text, Py_ssize_t size, const char *errors) {
  if (is_plain_utf8(text, (size_t)size)) return own(make_string(text, (size_t)size));
  return PyUnicode_Decode(text, size, "utf-8", errors);
}

PyObject *PyUnicode_DecodeASCII(const char *text, Py_ssize_t size, const char *errors) {
  return PyUnicode_Decode(text, size, "ascii", errors);
}

PyObject *PyUnicode_DecodeLatin1(const char *text, Py_ssize_t size, const char *errors) {
  (void)errors;
  return PyUnicode_FromKindAndData(1, text, size);
}

PyObject *PyUnicode_FromStringAndSize(const char *text, Py_ssize_t size) {
  if (size < 0) {
    PyErr_SetString(PyExc_SystemError, "Negative size passed to PyUnicode_FromStringAndSize");
    return NULL;
  }
  if (text == NULL && size > 0) {
    PyErr_SetString(PyExc_SystemError, "NULL string with positive size with NULL passed to PyUnicode_FromStringAndSize");
    return NULL;
  }
  return PyUnicode_DecodeUTF8(text == NULL ? "" : text, size, "strict");
}

PyObject *PyUnicode_FromString(const char *text) {
  return PyUnicode_DecodeUTF8(text, (Py_ssize_t)strlen(text), "strict");
}

PyObject *PyUnicode_InternFromString(const char *text) {
  return PyUnicode_FromString(text);
}

PyObject *PyUnicode_FromObject(PyObject *op) {
  if (!pyport_is(op, "str")) {
    if (op != NULL) PyErr_Format(PyExc_TypeError, "Can't convert '%.100s' object to str implicitly", type_name(op));
    return op == NULL ? null_error() : NULL;
  }
  return own(text_value(op));
}

PyObject *PyUnicode_AsEncodedString(PyObject *op, const char *encoding, const char *errors) {
  SEXP text = text_value(op);
  if (text == NULL) return NULL;
  SEXP r_encoding = PROTECT(ascii(encoding ? encoding : "utf-8")), r_errors = PROTECT(ascii(errors ? errors : "strict"));
  PyObject *out = result(api3("encode", text, r_encoding, r_errors));
  UNPROTECT(2);
  return out;
}

PyObject *PyUnicode_AsUTF8String(PyObject *op) {
  return PyUnicode_AsEncodedString(op, "utf-8", NULL);
}

PyObject *PyUnicode_AsASCIIString(PyObject *op) {
  return PyUnicode_AsEncodedString(op, "ascii", NULL);
}

PyObject *PyUnicode_AsLatin1String(PyObject *op) {
  return PyUnicode_AsEncodedString(op, "latin-1", NULL);
}

const char *PyUnicode_AsUTF8AndSize(PyObject *op, Py_ssize_t *size) {
  if (size != NULL) *size = -1;
  SEXP text = text_value(op);
  if (text == NULL) return NULL;
  const char *out = text_utf8(text);
  int held = held_characters(out);
  if (held == 2) {
    PyObject *bytes = PyUnicode_AsUTF8String(text);
    Py_DecRef(bytes);
    return NULL;
  }
  if (held == 1) {
    entry *e = entry_of(text);
    if (e->refs == 0) e->held = 1;
    if (e->bytes == NULL || e->fresh) {
      text_buffer buffer = {NULL, 0, 0};
      const char *end = out + strlen(out);
      for (const char *p = out; p < end;) {
        const char *start = p;
        if (next_point(&p) == 0) put_bytes(&buffer, "", 1);
        else put_bytes(&buffer, start, (size_t)(p - start));
      }
      free(e->bytes);
      e->bytes = buffer.data;
      e->size = (Py_ssize_t)buffer.used;
    }
    if (size != NULL) *size = e->size;
    return e->bytes;
  }
  if (size != NULL) *size = (Py_ssize_t)strlen(out);
  return out;
}

const char *PyUnicode_AsUTF8(PyObject *op) {
  return PyUnicode_AsUTF8AndSize(op, NULL);
}

PyObject *PyUnicode_Concat(PyObject *a, PyObject *b) {
  if (a != NULL && !pyport_is(a, "str")) return PyErr_Format(PyExc_TypeError, "must be str, not %.100s", type_name(a));
  return PyNumber_Add(a, b);
}

PyObject *PyUnicode_Join(PyObject *separator, PyObject *items) {
  SEXP space = PROTECT(ascii(" "));
  PyObject *out = result(method(separator == NULL ? space : separator, "join", 1, &items));
  UNPROTECT(1);
  return out;
}

PyObject *PyUnicode_Substring(PyObject *op, Py_ssize_t start, Py_ssize_t end) {
  SEXP text = text_value(op);
  if (text == NULL) return NULL;
  if (start < 0 || end < 0) {
    PyErr_SetString(PyExc_IndexError, "string index out of range");
    return NULL;
  }
  entry *e = text_chars(text);
  if (end > e->length) end = e->length;
  if (start >= end) return own(ascii(""));
  return own(string_from_points((char *)e->chars + start * e->kind, e->kind, end - start));
}

PyObject *PyUnicode_Split(PyObject *op, PyObject *separator, Py_ssize_t max) {
  SEXP args[] = {or_none(separator), PROTECT(size_object(max))};
  PyObject *out = result(method(op, "split", 2, args));
  UNPROTECT(1);
  return out;
}

PyObject *PyUnicode_Replace(PyObject *op, PyObject *old, PyObject *replacement, Py_ssize_t max) {
  SEXP args[] = {old, replacement, PROTECT(size_object(max))};
  PyObject *out = result(method(op, "replace", 3, args));
  UNPROTECT(1);
  return out;
}

PyObject *PyUnicode_Format(PyObject *format, PyObject *args) {
  return PyNumber_Remainder(format, args);
}

int PyUnicode_Contains(PyObject *op, PyObject *part) {
  return truth(api2("contains", op, part));
}

int PyUnicode_Compare(PyObject *a, PyObject *b) {
  if (!pyport_is(a, "str") || !pyport_is(b, "str")) {
    if (a == NULL || b == NULL) {
      null_error();
    } else {
      char first[128];
      snprintf(first, sizeof(first), "%.100s", type_name(a));
      PyErr_Format(PyExc_TypeError, "Can't compare %.100s and %.100s", first, type_name(b));
    }
    return -1;
  }
  const char *x = text_utf8(text_value(a)), *y = text_utf8(text_value(b));
  while (*x && *y) {
    Py_UCS4 p = next_point(&x), q = next_point(&y);
    if (p != q) return p < q ? -1 : 1;
  }
  return *x ? 1 : *y ? -1 : 0;
}

int PyUnicode_CompareWithASCIIString(PyObject *op, const char *text) {
  const char *x = text_utf8(text_value(op));
  const unsigned char *y = (const unsigned char *)text;
  while (*x && *y) {
    Py_UCS4 p = next_point(&x), q = *y++;
    if (p != q) return p < q ? -1 : 1;
  }
  return *x ? 1 : *y ? -1 : 0;
}

int PyUnicode_EqualToUTF8(PyObject *op, const char *text) {
  return strcmp(text_utf8(text_value(op)), text) == 0;
}

/* ---- Text from a format ---- */
static void put_text(text_buffer *out, const char *text, size_t size, long width, int left) {
  long count = 0;
  for (size_t i = 0; i < size; i++) if (((unsigned char)text[i] & 0xC0) != 0x80) count++;
  if (!left) for (long i = count; i < width; i++) put_bytes(out, " ", 1);
  put_bytes(out, text, size);
  if (left) for (long i = count; i < width; i++) put_bytes(out, " ", 1);
}

static int put_object(text_buffer *out, PyObject *text, long width, long precision, int left) {
  if (text == NULL) return 0;
  const char *value = text_utf8(text), *end = value;
  while (*end && precision != 0) {
    next_point(&end);
    if (precision > 0) precision--;
  }
  put_text(out, value, (size_t)(end - value), width, left);
  return 1;
}

static int put_string(text_buffer *out, const char *text, long width, long precision, int left) {
  size_t size = 0;
  while ((precision < 0 || size < (size_t)precision) && text[size]) size++;
  PyObject *value = PyUnicode_DecodeUTF8(text, (Py_ssize_t)size, "replace");
  int done = put_object(out, value, width, -1, left);
  Py_DecRef(value);
  return done;
}

static void put_number(text_buffer *out, int negative, unsigned long long value, char type, long width, long precision,
                       int left, int zeros) {
  char digits[72];
  int used = 0;
  unsigned base = type == 'o' ? 8 : type == 'x' || type == 'X' ? 16 : 10;
  const char *symbols = type == 'X' ? "0123456789ABCDEF" : "0123456789abcdef";
  do {
    digits[used++] = symbols[value % base];
    value /= base;
  } while (value);
  text_buffer number = {NULL, 0, 0};
  if (negative) put_bytes(&number, "-", 1);
  long pad = precision;
  if (precision < 0 && zeros && !left) pad = width - negative;
  for (long i = used; i < pad; i++) put_bytes(&number, "0", 1);
  while (used) put_bytes(&number, &digits[--used], 1);
  put_text(out, number.data, number.used, width, left);
  free(number.data);
}

PyObject *PyUnicode_FromFormatV(const char *format, va_list args) {
  text_buffer out = {NULL, 0, 0};
  put_bytes(&out, "", 0);
  int good = 1;
  while (*format && good) {
    if (*format != '%') {
      size_t size = strcspn(format, "%");
      put_bytes(&out, format, size);
      format += size;
      continue;
    }
    const char *start = format++;
    int left = 0, zeros = 0, colon = 0;
    long width = -1, precision = -1;
    for (;; format++) {
      if (*format == '-') left = 1;
      else if (*format == '0') zeros = 1;
      else if (*format == '#') colon = 1;
      else break;
    }
    if (*format == '*') {
      width = va_arg(args, int);
      if (width < 0) {
        left = 1;
        width = -width;
      }
      format++;
    } else if (isdigit((unsigned char)*format)) {
      width = strtol(format, (char **)&format, 10);
    }
    if (*format == '.') {
      format++;
      if (*format == '*') {
        precision = va_arg(args, int);
        format++;
      } else {
        precision = strtol(format, (char **)&format, 10);
      }
    }
    char size = 0;
    if (*format == 'l' && format[1] == 'l') {
      size = 'q';
      format += 2;
    } else if (*format && strchr("lzjt", *format)) {
      size = *format++;
    }
    char type = *format ? *format++ : 0;
    switch (type) {
    case '%':
      put_bytes(&out, "%", 1);
      break;
    case 'c': {
      int value = va_arg(args, int);
      if (value < 0 || value > 0x10FFFF) {
        PyErr_SetString(PyExc_OverflowError, "character argument not in range(0x110000)");
        good = 0;
        break;
      }
      if (!(good = check_point((Py_UCS4)value))) break;
      char one[4];
      put_text(&out, one, (size_t)utf8((Py_UCS4)value, one), width, left);
      break;
    }
    case 'd':
    case 'i': {
      long long value = size == 'q' ? va_arg(args, long long) : size == 'l' ? va_arg(args, long) :
        size == 'z' || size == 't' ? va_arg(args, ptrdiff_t) : size == 'j' ? va_arg(args, intmax_t) : va_arg(args, int);
      unsigned long long parts = value < 0 ? 0ULL - (unsigned long long)value : (unsigned long long)value;
      put_number(&out, value < 0, parts, 'd', width, precision, left, zeros);
      break;
    }
    case 'u':
    case 'x':
    case 'X':
    case 'o': {
      unsigned long long value = size == 'q' ? va_arg(args, unsigned long long) :
        size == 'l' ? va_arg(args, unsigned long) : size == 'z' || size == 't' ? va_arg(args, size_t) :
        size == 'j' ? va_arg(args, uintmax_t) : va_arg(args, unsigned int);
      put_number(&out, 0, value, type, width, precision, left, zeros);
      break;
    }
    case 'p': {
      char pointer[40];
      snprintf(pointer, sizeof(pointer), "0x%llx", (unsigned long long)(uintptr_t)va_arg(args, void *));
      put_text(&out, pointer, strlen(pointer), width, left);
      break;
    }
    case 's':
      good = put_string(&out, va_arg(args, const char *), width, precision, left);
      break;
    case 'U':
      good = put_object(&out, text_value(va_arg(args, PyObject *)), width, precision, left);
      break;
    case 'V': {
      PyObject *op = va_arg(args, PyObject *);
      const char *text = va_arg(args, const char *);
      good = op != NULL ? put_object(&out, text_value(op), width, precision, left) :
        put_string(&out, text, width, precision, left);
      break;
    }
    case 'S':
    case 'R':
    case 'A': {
      PyObject *op = va_arg(args, PyObject *);
      PyObject *text = type == 'S' ? PyObject_Str(op) : type == 'R' ? PyObject_Repr(op) : PyObject_ASCII(op);
      good = put_object(&out, text, width, precision, left);
      Py_DecRef(text);
      break;
    }
    case 'T':
    case 'N': {
      PyObject *op = va_arg(args, PyObject *);
      PyObject *type_of = type == 'T' ? pyport_type(op) : op;
      PyObject *name = result(api2("full_name", type_of, colon ? pyport_true : pyport_false));
      good = put_object(&out, name, width, precision, left);
      Py_DecRef(name);
      break;
    }
    default:
      PyErr_Format(PyExc_SystemError, "invalid format string: %s", start);
      good = 0;
    }
  }
  PyObject *text = good ? own(make_string(out.data, out.used)) : NULL;
  free(out.data);
  return text;
}

PyObject *PyUnicode_FromFormat(const char *format, ...) {
  va_list args;
  va_start(args, format);
  PyObject *out = PyUnicode_FromFormatV(format, args);
  va_end(args);
  return out;
}

/* ---- Bytes ---- */
static SEXP bytes_value(PyObject *op) {
  if (op == NULL) return null_error();
  if (TYPEOF(op) == RAWSXP && !Rf_isObject(op)) return op;
  if (!pyport_is(op, "bytes")) {
    PyErr_Format(PyExc_TypeError, "expected bytes, %.200s found", type_name(op));
    return NULL;
  }
  SEXP value = api1("data", op);
  return value == NULL ? NULL : hold(value);
}

PyObject *PyBytes_FromStringAndSize(const char *bytes, Py_ssize_t size) {
  if (size < 0) {
    PyErr_SetString(PyExc_SystemError, "Negative size passed to PyBytes_FromStringAndSize");
    return NULL;
  }
  PyObject *out = own(Rf_allocVector(RAWSXP, size));
  if (bytes != NULL) {
    if (size) memcpy(RAW(out), bytes, (size_t)size);
    return out;
  }
  entry *e = find(out);
  e->bytes = (char *)calloc((size_t)size + 1, 1);
  if (e->bytes == NULL) Rf_error("out of memory in a converted C extension");
  e->size = size;
  add_writer(e);
  return out;
}

PyObject *PyBytes_FromString(const char *bytes) {
  return PyBytes_FromStringAndSize(bytes, (Py_ssize_t)strlen(bytes));
}

PyObject *PyBytes_FromObject(PyObject *op) {
  if (op != NULL && pyport_is(op, "str")) {
    return PyErr_Format(PyExc_TypeError, "cannot convert '%.200s' object to bytes", type_name(op));
  }
  return result(api1("bytes", op));
}

char *PyBytes_AsString(PyObject *op) {
  SEXP value = bytes_value(op);
  if (value == NULL) return NULL;
  entry *e = entry_of(value);
  if (e->refs == 0) e->held = 1;
  if (e->bytes == NULL) {
    e->size = XLENGTH(value);
    e->bytes = (char *)memory(NULL, (size_t)e->size + 1);
    if (e->size) memcpy(e->bytes, RAW(value), (size_t)e->size);
    e->bytes[e->size] = 0;
  }
  return e->bytes;
}

Py_ssize_t PyBytes_Size(PyObject *op) {
  SEXP value = bytes_value(op);
  return value == NULL ? -1 : (Py_ssize_t)XLENGTH(value);
}

int PyBytes_AsStringAndSize(PyObject *op, char **bytes, Py_ssize_t *size) {
  *bytes = PyBytes_AsString(op);
  if (*bytes == NULL) return -1;
  Py_ssize_t length = PyBytes_Size(op);
  if (size != NULL) {
    *size = length;
  } else if (strlen(*bytes) != (size_t)length) {
    PyErr_SetString(PyExc_ValueError, "embedded null byte");
    return -1;
  }
  return 0;
}

int _PyBytes_Resize(PyObject **bytes, Py_ssize_t size) {
  PyObject *old = *bytes;
  *bytes = NULL;
  const char *data = PyBytes_AsString(old);
  PyObject *out = data == NULL ? NULL : PyBytes_FromStringAndSize(NULL, size);
  if (out != NULL) {
    Py_ssize_t length = PyBytes_Size(old);
    memcpy(find(out)->bytes, data, (size_t)(length < size ? length : size));
  }
  Py_DecRef(old);
  *bytes = out;
  return out == NULL ? -1 : 0;
}

int PyObject_CheckBuffer(PyObject *op) {
  return op != NULL && truth(api1("is_buffer", op)) > 0;
}

static int fill_buffer(Py_buffer *view, PyObject *op, void *data, Py_ssize_t size, int readonly) {
  memset(view, 0, sizeof(Py_buffer));
  view->buf = data;
  view->obj = own(op);
  view->len = size;
  view->itemsize = 1;
  view->readonly = readonly;
  view->ndim = 1;
  view->format = (char *)"B";
  return 0;
}

int PyObject_GetBuffer(PyObject *op, Py_buffer *view, int flags) {
  memset(view, 0, sizeof(Py_buffer));
  if (op != NULL && pyport_is(op, "bytes")) {
    if (flags & PyBUF_WRITABLE) {
      PyErr_SetString(PyExc_BufferError, "Object is not writable.");
      return -1;
    }
    char *data = PyBytes_AsString(op);
    return data == NULL ? -1 : fill_buffer(view, op, data, PyBytes_Size(op), 1);
  }
  SEXP readonly = api1("is_readonly", op);
  if (readonly == NULL) return -1;
  int fixed = LOGICAL(readonly)[0];
  if (fixed && (flags & PyBUF_WRITABLE)) {
    PyErr_SetString(PyExc_BufferError, "Object is not writable.");
    return -1;
  }
  SEXP bytes = api1("buffer", op);
  if (bytes == NULL) return -1;
  own(bytes);
  size_t size = (size_t)XLENGTH(bytes);
  char *copy = (char *)memory(NULL, size + 1);
  if (size) memcpy(copy, RAW(bytes), size);
  copy[size] = 0;
  fill_buffer(view, op, copy, (Py_ssize_t)size, fixed);
  view->internal = bytes;
  return 0;
}

void PyBuffer_Release(Py_buffer *view) {
  if (view->obj == NULL) return;
  if (view->internal != NULL) {
    SEXP before = (SEXP)view->internal;
    size_t size = (size_t)XLENGTH(before);
    if (!view->readonly && size && memcmp(RAW(before), view->buf, size) != 0) {
      SEXP old = PROTECT(VECTOR_ELT(state, 0)), bytes = PROTECT(make_raw((char *)view->buf, size));
      int set = pending;
      api2("set_bytes", view->obj, bytes);
      if (set) {
        SET_VECTOR_ELT(state, 0, old);
        pending = 1;
      }
      UNPROTECT(2);
    }
    free(view->buf);
    Py_DecRef(before);
  }
  Py_DecRef(view->obj);
  view->obj = NULL;
  view->buf = NULL;
  view->internal = NULL;
}

/* ---- Containers ---- */

/* The environment with the items of a container. */
static SEXP container(PyObject *op, const char *type) {
  if (op == NULL || !pyport_is(op, type)) {
    if (!pending) bad_call();
    return NULL;
  }
  if (TYPEOF(op) == ENVSXP && !Rf_inherits(op, "pyrt_instance")) return op;
  SEXP value = api1("data", op);
  return value == NULL ? NULL : hold(value);
}

static SEXP items_symbol(const char *type) {
  return Rf_install(strcmp(type, "tuple") == 0 ? "items" : ".items");
}

static SEXP items_of(PyObject *op, const char *type) {
  if (op != NULL && is_arguments(op) && strcmp(type, "tuple") == 0) return op;
  SEXP env = container(op, type);
  return env == NULL ? NULL : get_var(env, items_symbol(type));
}

static int set_item(PyObject *op, const char *type, Py_ssize_t index, PyObject *item) {
  SEXP items = items_of(op, type);
  int done = -1;
  if (items != NULL) {
    if (index < 0 || index >= XLENGTH(items)) {
      PyErr_SetString(PyExc_IndexError, strcmp(type, "list") == 0 ? "list assignment index out of range" :
                        "tuple assignment index out of range");
    } else {
      SEXP value = PROTECT(or_none(leave(item)));
      if (!is_arguments(op) && MAYBE_SHARED(items)) {
        PROTECT(items = Rf_shallow_duplicate(items));
        Rf_defineVar(items_symbol(type), items, container(op, type));
        UNPROTECT(1);
      }
      SET_VECTOR_ELT(items, index, value);
      UNPROTECT(1);
      done = 0;
    }
  }
  steal(item);
  return done;
}

static PyObject *get_item(PyObject *op, const char *type, Py_ssize_t index) {
  SEXP items = items_of(op, type);
  if (items == NULL) return NULL;
  if (index < 0 || index >= XLENGTH(items)) {
    PyErr_SetString(PyExc_IndexError, strcmp(type, "list") == 0 ? "list index out of range" : "tuple index out of range");
    return NULL;
  }
  SEXP item = VECTOR_ELT(items, index), value = enter(item);
  return TYPEOF(item) == LGLSXP || value == item ? value : hold(value);
}

static SEXP plain_list(SEXP items) {
  return run(Rf_lang2(Rf_install("list"), items));
}

static SEXP part_of(SEXP items, Py_ssize_t start, Py_ssize_t end) {
  Py_ssize_t size = XLENGTH(items);
  if (start < 0) start = 0;
  if (start > size) start = size;
  if (end < start) end = start;
  if (end > size) end = size;
  SEXP out = PROTECT(Rf_allocVector(VECSXP, end - start));
  for (Py_ssize_t i = start; i < end; i++) SET_VECTOR_ELT(out, i - start, VECTOR_ELT(items, i));
  UNPROTECT(1);
  return out;
}

PyObject *PyList_New(Py_ssize_t size) {
  if (size < 0) return bad_call();
  SEXP items = PROTECT(Rf_allocVector(VECSXP, size));
  PyObject *out = result(plain_list(items));
  UNPROTECT(1);
  return out;
}

Py_ssize_t PyList_Size(PyObject *op) {
  SEXP items = items_of(op, "list");
  return items == NULL ? -1 : (Py_ssize_t)XLENGTH(items);
}

PyObject *PyList_GetItem(PyObject *op, Py_ssize_t index) {
  return get_item(op, "list", index);
}

PyObject *PyList_GetItemRef(PyObject *op, Py_ssize_t index) {
  return own(get_item(op, "list", index));
}

int PyList_SetItem(PyObject *op, Py_ssize_t index, PyObject *item) {
  return set_item(op, "list", index, item);
}

static int list_method(PyObject *op, const char *name, int count, SEXP *args) {
  SEXP list = container(op, "list");
  return list == NULL ? -1 : status(method(list, name, count, args));
}

int PyList_Append(PyObject *op, PyObject *item) {
  SEXP list = container(op, "list");
  if (list == NULL || item == NULL) {
    if (!pending) bad_call();
    return -1;
  }
  item = PROTECT(leave(item));
  SEXP append = PROTECT(get_var(list, Rf_install("append")));
  evaluate(Rf_lang2(append, item), api_env);
  UNPROTECT(2);
  return 0;
}

int PyList_Insert(PyObject *op, Py_ssize_t index, PyObject *item) {
  SEXP args[] = {PROTECT(size_object(index)), item};
  int out = list_method(op, "insert", 2, args);
  UNPROTECT(1);
  return out;
}

int PyList_Sort(PyObject *op) {
  return list_method(op, "sort", 0, NULL);
}

int PyList_Reverse(PyObject *op) {
  return list_method(op, "reverse", 0, NULL);
}

PyObject *PyList_GetSlice(PyObject *op, Py_ssize_t start, Py_ssize_t end) {
  SEXP items = items_of(op, "list");
  if (items == NULL) return NULL;
  PyObject *out = result(plain_list(PROTECT(part_of(items, start, end))));
  UNPROTECT(1);
  return out;
}

PyObject *PyList_AsTuple(PyObject *op) {
  SEXP items = items_of(op, "list");
  return items == NULL ? NULL : result(plain_tuple(items));
}

PyObject *PyTuple_New(Py_ssize_t size) {
  if (size < 0) return bad_call();
  SEXP items = PROTECT(Rf_allocVector(VECSXP, size));
  PyObject *out = result(plain_tuple(items));
  UNPROTECT(1);
  return out;
}

PyObject *PyTuple_Pack(Py_ssize_t size, ...) {
  SEXP items = PROTECT(Rf_allocVector(VECSXP, size));
  va_list args;
  va_start(args, size);
  for (Py_ssize_t i = 0; i < size; i++) SET_VECTOR_ELT(items, i, or_none(leave(va_arg(args, PyObject *))));
  va_end(args);
  PyObject *out = result(plain_tuple(items));
  UNPROTECT(1);
  return out;
}

Py_ssize_t PyTuple_Size(PyObject *op) {
  SEXP items = items_of(op, "tuple");
  return items == NULL ? -1 : (Py_ssize_t)XLENGTH(items);
}

PyObject *PyTuple_GetItem(PyObject *op, Py_ssize_t index) {
  return get_item(op, "tuple", index);
}

int PyTuple_SetItem(PyObject *op, Py_ssize_t index, PyObject *item) {
  return set_item(op, "tuple", index, item);
}

PyObject *PyTuple_GetSlice(PyObject *op, Py_ssize_t start, Py_ssize_t end) {
  SEXP items = items_of(op, "tuple");
  if (items == NULL) return NULL;
  PyObject *out = result(plain_tuple(PROTECT(part_of(items, start, end))));
  UNPROTECT(1);
  return out;
}

PyObject *PyDict_New(void) {
  return result(run(Rf_lang1(Rf_install("dict"))));
}

Py_ssize_t PyDict_Size(PyObject *op) {
  SEXP dict = container(op, "dict");
  return dict == NULL ? -1 : (Py_ssize_t)XLENGTH(get_var(dict, Rf_install(".keys")));
}

static int is_simple_key(SEXP key) {
  return (TYPEOF(key) == STRSXP || TYPEOF(key) == INTSXP) && !Rf_isObject(key);
}

/* Looks up a key. The result is 1 if the dict has it, 0 if not and -1 after an
 * exception. */
static int dict_get(PyObject *op, PyObject *key, PyObject **value) {
  *value = NULL;
  SEXP dict = container(op, "dict");
  if (dict == NULL) return -1;
  if (key != NULL && is_simple_key(key)) {
    SEXP get = PROTECT(get_var(dict, Rf_install("get")));
    SEXP found = evaluate(Rf_lang3(get, key, state), api_env);
    UNPROTECT(1);
    if (found == state) return 0;
    *value = enter(found);
    return 1;
  }
  SEXP found = api2("dict_get", dict, key);
  if (found == NULL) return -1;
  if (found == R_NilValue) return 0;
  *value = enter(VECTOR_ELT(found, 0));
  return 1;
}

PyObject *PyDict_GetItemWithError(PyObject *op, PyObject *key) {
  PyObject *value;
  dict_get(op, key, &value);
  return value;
}

PyObject *PyDict_GetItem(PyObject *op, PyObject *key) {
  SEXP old = PROTECT(VECTOR_ELT(state, 0));
  int set = pending;
  PyObject *value = PyDict_GetItemWithError(op, key);
  SET_VECTOR_ELT(state, 0, old);
  pending = set;
  UNPROTECT(1);
  return value;
}

PyObject *PyDict_GetItemString(PyObject *op, const char *key) {
  PyObject *name = PyUnicode_FromString(key);
  if (name == NULL) {
    PyErr_Clear();
    return NULL;
  }
  PyObject *value = PyDict_GetItem(op, name);
  Py_DecRef(name);
  return value;
}

int PyDict_GetItemRef(PyObject *op, PyObject *key, PyObject **value) {
  int out = dict_get(op, key, value);
  own(*value);
  return out;
}

int PyDict_GetItemStringRef(PyObject *op, const char *key, PyObject **value) {
  PyObject *name = PyUnicode_FromString(key);
  *value = NULL;
  if (name == NULL) return -1;
  int out = PyDict_GetItemRef(op, name, value);
  Py_DecRef(name);
  return out;
}

int PyDict_SetItem(PyObject *op, PyObject *key, PyObject *value) {
  SEXP dict = container(op, "dict");
  if (dict == NULL) return -1;
  if (key == NULL || value == NULL) {
    null_error();
    return -1;
  }
  if (!is_simple_key(key)) return status(api3("dict_set", dict, key, value));
  value = PROTECT(leave(value));
  SEXP set = PROTECT(get_var(dict, Rf_install("set")));
  evaluate(Rf_lang3(set, key, value), api_env);
  UNPROTECT(2);
  return 0;
}

int PyDict_SetItemString(PyObject *op, const char *key, PyObject *value) {
  PyObject *name = PyUnicode_FromString(key);
  if (name == NULL) return -1;
  int out = PyDict_SetItem(op, name, value);
  Py_DecRef(name);
  return out;
}

PyObject *PyDict_SetDefault(PyObject *op, PyObject *key, PyObject *value) {
  PyObject *found;
  int out = dict_get(op, key, &found);
  if (out != 0) return found;
  return PyDict_SetItem(op, key, value == NULL ? R_NilValue : value) < 0 ? NULL : value;
}

int PyDict_DelItem(PyObject *op, PyObject *key) {
  SEXP dict = container(op, "dict");
  return dict == NULL ? -1 : status(api2("dict_del", dict, key));
}

int PyDict_DelItemString(PyObject *op, const char *key) {
  PyObject *name = PyUnicode_FromString(key);
  if (name == NULL) return -1;
  int out = PyDict_DelItem(op, name);
  Py_DecRef(name);
  return out;
}

int PyDict_Contains(PyObject *op, PyObject *key) {
  PyObject *value;
  return dict_get(op, key, &value);
}

static SEXP dict_method(PyObject *op, const char *name, int count, SEXP *args) {
  SEXP dict = container(op, "dict");
  return dict == NULL ? NULL : method(dict, name, count, args);
}

void PyDict_Clear(PyObject *op) {
  if (op != NULL && pyport_is(op, "dict")) dict_method(op, "clear", 0, NULL);
}

PyObject *PyDict_Copy(PyObject *op) {
  return result(dict_method(op, "copy", 0, NULL));
}

int PyDict_Update(PyObject *op, PyObject *other) {
  return status(dict_method(op, "update", 1, &other));
}

static PyObject *dict_part(PyObject *op, const char *name) {
  SEXP dict = container(op, "dict");
  if (dict == NULL) return NULL;
  SEXP r_name = PROTECT(ascii(name));
  PyObject *out = result(api2("dict_part", dict, r_name));
  UNPROTECT(1);
  return out;
}

PyObject *PyDict_Keys(PyObject *op) {
  return dict_part(op, "keys");
}

PyObject *PyDict_Values(PyObject *op) {
  return dict_part(op, "values");
}

PyObject *PyDict_Items(PyObject *op) {
  return dict_part(op, "items");
}

int PyDict_Next(PyObject *op, Py_ssize_t *position, PyObject **key, PyObject **value) {
  if (op == NULL || !pyport_is(op, "dict")) return 0;
  SEXP dict = container(op, "dict");
  if (dict == NULL) return 0;
  SEXP keys = get_var(dict, Rf_install(".keys")), values = get_var(dict, Rf_install(".vals"));
  Py_ssize_t i = *position;
  if (i < 0 || i >= XLENGTH(keys)) return 0;
  *position = i + 1;
  if (key != NULL) *key = enter(VECTOR_ELT(keys, i));
  if (value != NULL) *value = enter(VECTOR_ELT(values, i));
  return 1;
}

PyObject *PySet_New(PyObject *items) {
  return result(api1("set", or_none(items)));
}

PyObject *PyFrozenSet_New(PyObject *items) {
  return result(api1("frozenset", or_none(items)));
}

static int need_set(PyObject *op) {
  if (op != NULL && (pyport_is(op, "set") || pyport_is(op, "frozenset"))) return 1;
  bad_call();
  return 0;
}

Py_ssize_t PySet_Size(PyObject *op) {
  return need_set(op) ? PySequence_Size(op) : -1;
}

int PySet_Contains(PyObject *op, PyObject *item) {
  return need_set(op) ? truth(api2("contains", op, item)) : -1;
}

int PySet_Add(PyObject *op, PyObject *item) {
  return need_set(op) ? status(method(op, "add", 1, &item)) : -1;
}

int PySet_Discard(PyObject *op, PyObject *item) {
  int found = PySet_Contains(op, item);
  return found <= 0 ? found : method(op, "discard", 1, &item) == NULL ? -1 : 1;
}

int PySequence_Check(PyObject *op) {
  return op != NULL && truth(api1("is_sequence", op)) > 0;
}

Py_ssize_t PySequence_Size(PyObject *op) {
  if (op != NULL && is_arguments(op)) return (Py_ssize_t)XLENGTH(op);
  if (op != NULL && pyport_is_exact(op, "list")) return PyList_Size(op);
  SEXP size = api1("len", op);
  if (size == NULL) return -1;
  int_parts parts;
  return parts_of(size, 0, &parts) ? (Py_ssize_t)parts.low : -1;
}

static int not_mapping(PyObject *op) {
  if (op == NULL || !pyport_is(op, "dict")) return 1;
  PyErr_Format(PyExc_TypeError, "%.200s is not a sequence", type_name(op));
  return 0;
}

PyObject *PySequence_GetItem(PyObject *op, Py_ssize_t index) {
  if (!not_mapping(op)) return NULL;
  SEXP r_index = PROTECT(size_object(index));
  PyObject *out = result(api2("getitem", op, r_index));
  UNPROTECT(1);
  return out;
}

int PySequence_SetItem(PyObject *op, Py_ssize_t index, PyObject *item) {
  if (!not_mapping(op)) return -1;
  SEXP r_index = PROTECT(size_object(index));
  int out = status(item == NULL ? api2("delitem", op, r_index) : api3("setitem", op, r_index, item));
  UNPROTECT(1);
  return out;
}

PyObject *PySequence_GetSlice(PyObject *op, Py_ssize_t start, Py_ssize_t end) {
  SEXP r_start = PROTECT(size_object(start)), r_end = PROTECT(size_object(end));
  PyObject *out = result(api3("slice", op, r_start, r_end));
  UNPROTECT(2);
  return out;
}

PyObject *PySequence_Concat(PyObject *a, PyObject *b) {
  return PyNumber_Add(a, b);
}

PyObject *PySequence_Repeat(PyObject *op, Py_ssize_t count) {
  SEXP r_count = PROTECT(size_object(count));
  PyObject *out = PyNumber_Multiply(op, r_count);
  UNPROTECT(1);
  return out;
}

int PySequence_Contains(PyObject *op, PyObject *item) {
  return truth(api2("contains", op, item));
}

PyObject *PySequence_List(PyObject *op) {
  SEXP items = api1("collect", op);
  if (items == NULL) return NULL;
  PyObject *out = result(plain_list(PROTECT(items)));
  UNPROTECT(1);
  return out;
}

PyObject *PySequence_Tuple(PyObject *op) {
  if (op != NULL && pyport_is_exact(op, "tuple")) return own(op);
  SEXP items = api1("collect", op);
  if (items == NULL) return NULL;
  PyObject *out = result(plain_tuple(PROTECT(items)));
  UNPROTECT(1);
  return out;
}

PyObject *PySequence_Fast(PyObject *op, const char *message) {
  if (op == NULL) return null_error();
  if (pyport_is(op, "list") || pyport_is(op, "tuple")) return own(op);
  PyObject *iterator = PyObject_GetIter(op);
  if (iterator == NULL) {
    if (PyErr_ExceptionMatches(PyExc_TypeError)) PyErr_SetString(PyExc_TypeError, message);
    return NULL;
  }
  PyObject *out = PySequence_List(iterator);
  Py_DecRef(iterator);
  return out;
}

PyObject *PySequence_Fast_GET_ITEM(PyObject *op, Py_ssize_t index) {
  return get_item(op, pyport_is(op, "list") ? "list" : "tuple", index);
}

int PyMapping_Check(PyObject *op) {
  return op != NULL && truth(api1("is_mapping", op)) > 0;
}

PyObject *PyMapping_GetItemString(PyObject *op, const char *key) {
  PyObject *name = PyUnicode_FromString(key);
  if (name == NULL) return NULL;
  PyObject *out = PyObject_GetItem(op, name);
  Py_DecRef(name);
  return out;
}

int PyMapping_HasKey(PyObject *op, PyObject *key) {
  PyObject *value = PyObject_GetItem(op, key);
  if (value == NULL) PyErr_Clear();
  Py_DecRef(value);
  return value != NULL;
}

static PyObject *mapping_part(PyObject *op, const char *name) {
  SEXP part = method(op, name, 0, NULL);
  if (part == NULL) return NULL;
  PyObject *out = PySequence_List(PROTECT(part));
  UNPROTECT(1);
  return out;
}

PyObject *PyMapping_Keys(PyObject *op) {
  return mapping_part(op, "keys");
}

PyObject *PyMapping_Values(PyObject *op) {
  return mapping_part(op, "values");
}

PyObject *PyMapping_Items(PyObject *op) {
  return mapping_part(op, "items");
}

/* ---- Objects ---- */
PyObject *PyObject_Type(PyObject *op) {
  return op == NULL ? null_error() : own(pyport_type(op));
}

PyObject *PyObject_Repr(PyObject *op) {
  return op == NULL ? PyUnicode_FromString("<NULL>") : result(api1("repr", op));
}

PyObject *PyObject_Str(PyObject *op) {
  return op == NULL ? PyUnicode_FromString("<NULL>") : result(api1("str", op));
}

PyObject *PyObject_ASCII(PyObject *op) {
  return op == NULL ? PyUnicode_FromString("<NULL>") : result(api1("ascii", op));
}

PyObject *PyObject_Bytes(PyObject *op) {
  return op == NULL ? PyBytes_FromString("<NULL>") : result(api1("bytes", op));
}

PyObject *PyObject_Format(PyObject *op, PyObject *spec) {
  return result(api2("format", op, or_none(spec)));
}

PyObject *PyObject_Dir(PyObject *op) {
  return result(api1("dir", op));
}

PyObject *PyObject_RichCompare(PyObject *a, PyObject *b, int operation) {
  static const char *names[] = {"lt", "le", "eq", "ne", "gt", "ge"};
  return result(binary(names[operation], a, b));
}

int PyObject_RichCompareBool(PyObject *a, PyObject *b, int operation) {
  if (a == b && operation == Py_EQ) return 1;
  if (a == b && operation == Py_NE) return 0;
  PyObject *value = PyObject_RichCompare(a, b, operation);
  if (value == NULL) return -1;
  int out = PyObject_IsTrue(value);
  Py_DecRef(value);
  return out;
}

Py_hash_t PyObject_Hash(PyObject *op) {
  int_parts parts;
  return parts_from(api1("hash", op), &parts) ? (Py_hash_t)parts.low : -1;
}

int PyObject_IsTrue(PyObject *op) {
  if (op == pyport_true) return 1;
  if (op == pyport_false || op == R_NilValue) return 0;
  return truth(api1("truth", op));
}

int PyObject_Not(PyObject *op) {
  int out = PyObject_IsTrue(op);
  return out < 0 ? out : !out;
}

int PyObject_IsInstance(PyObject *op, PyObject *type) {
  return truth(api2("isinstance", op, type));
}

int PyObject_IsSubclass(PyObject *type, PyObject *parent) {
  return truth(api2("issubclass", type, parent));
}

PyObject *PyObject_GetItem(PyObject *op, PyObject *key) {
  return result(api2("getitem", op, key));
}

int PyObject_SetItem(PyObject *op, PyObject *key, PyObject *value) {
  return status(api3("setitem", op, key, value));
}

int PyObject_DelItem(PyObject *op, PyObject *key) {
  return status(api2("delitem", op, key));
}

PyObject *PyObject_GetAttr(PyObject *op, PyObject *name) {
  return result(api2("getattr", op, name));
}

PyObject *PyObject_GetAttrString(PyObject *op, const char *name) {
  PyObject *text = PyUnicode_FromString(name);
  if (text == NULL) return NULL;
  PyObject *out = PyObject_GetAttr(op, text);
  Py_DecRef(text);
  return out;
}

int PyObject_SetAttr(PyObject *op, PyObject *name, PyObject *value) {
  return status(value == NULL ? api2("delattr", op, name) : api3("setattr", op, name, value));
}

int PyObject_SetAttrString(PyObject *op, const char *name, PyObject *value) {
  PyObject *text = PyUnicode_FromString(name);
  if (text == NULL) return -1;
  int out = PyObject_SetAttr(op, text, value);
  Py_DecRef(text);
  return out;
}

int PyObject_GetOptionalAttr(PyObject *op, PyObject *name, PyObject **value) {
  *value = PyObject_GetAttr(op, name);
  if (*value != NULL) return 1;
  if (!PyErr_ExceptionMatches(PyExc_AttributeError)) return -1;
  PyErr_Clear();
  return 0;
}

int PyObject_GetOptionalAttrString(PyObject *op, const char *name, PyObject **value) {
  PyObject *text = PyUnicode_FromString(name);
  *value = NULL;
  if (text == NULL) return -1;
  int out = PyObject_GetOptionalAttr(op, text, value);
  Py_DecRef(text);
  return out;
}

int PyObject_HasAttr(PyObject *op, PyObject *name) {
  PyObject *value = PyObject_GetAttr(op, name);
  if (value == NULL) PyErr_Clear();
  Py_DecRef(value);
  return value != NULL;
}

int PyObject_HasAttrString(PyObject *op, const char *name) {
  PyObject *value = PyObject_GetAttrString(op, name);
  if (value == NULL) PyErr_Clear();
  Py_DecRef(value);
  return value != NULL;
}

int PyCallable_Check(PyObject *op) {
  return op != NULL && truth(api1("callable", op)) > 0;
}

/* Calls a function with an 'R' list of arguments. */
static PyObject *call_with(PyObject *function, SEXP items, PyObject *kwargs) {
  if (function == NULL) return null_error();
  return result(run(Rf_lang4(Rf_install("call"), function, items, or_none(kwargs))));
}

PyObject *PyObject_Call(PyObject *function, PyObject *args, PyObject *kwargs) {
  SEXP items = items_of(args, "tuple");
  return items == NULL ? NULL : call_with(function, items, kwargs);
}

PyObject *PyObject_CallObject(PyObject *function, PyObject *args) {
  if (args == NULL) return PyObject_CallNoArgs(function);
  if (!pyport_is(args, "tuple")) {
    PyErr_SetString(PyExc_TypeError, "argument list must be a tuple");
    return NULL;
  }
  return PyObject_Call(function, args, NULL);
}

static PyObject *call_array(PyObject *function, PyObject *const *args, Py_ssize_t count) {
  SEXP items = PROTECT(Rf_allocVector(VECSXP, count));
  for (Py_ssize_t i = 0; i < count; i++) SET_VECTOR_ELT(items, i, or_none(leave(args[i])));
  PyObject *out = call_with(function, items, NULL);
  UNPROTECT(1);
  return out;
}

PyObject *PyObject_CallNoArgs(PyObject *function) {
  return call_array(function, NULL, 0);
}

PyObject *PyObject_CallOneArg(PyObject *function, PyObject *arg) {
  return call_array(function, &arg, 1);
}

PyObject *PyObject_Vectorcall(PyObject *function, PyObject *const *args, size_t count, PyObject *names) {
  Py_ssize_t given = PyVectorcall_NARGS(count);
  Py_ssize_t named = names == NULL || names == Py_None ? 0 : PyTuple_Size(names);
  if (named <= 0) return named < 0 ? NULL : call_array(function, args, given);
  PyObject *kwargs = PyDict_New();
  for (Py_ssize_t i = 0; kwargs != NULL && i < named; i++) {
    PyDict_SetItem(kwargs, PyTuple_GetItem(names, i), args[given + i]);
  }
  SEXP items = PROTECT(Rf_allocVector(VECSXP, given));
  for (Py_ssize_t i = 0; i < given; i++) SET_VECTOR_ELT(items, i, or_none(leave(args[i])));
  PyObject *out = kwargs == NULL ? NULL : call_with(function, items, kwargs);
  UNPROTECT(1);
  Py_DecRef(kwargs);
  return out;
}

static PyObject *call_objects(PyObject *function, va_list args) {
  va_list again;
  va_copy(again, args);
  Py_ssize_t count = 0;
  while (va_arg(again, PyObject *) != NULL) count++;
  va_end(again);
  SEXP items = PROTECT(Rf_allocVector(VECSXP, count));
  for (Py_ssize_t i = 0; i < count; i++) SET_VECTOR_ELT(items, i, or_none(leave(va_arg(args, PyObject *))));
  PyObject *out = call_with(function, items, NULL);
  UNPROTECT(1);
  return out;
}

PyObject *PyObject_CallFunctionObjArgs(PyObject *function, ...) {
  va_list args;
  va_start(args, function);
  PyObject *out = call_objects(function, args);
  va_end(args);
  return out;
}

PyObject *PyObject_CallMethodObjArgs(PyObject *op, PyObject *name, ...) {
  PyObject *function = PyObject_GetAttr(op, name);
  if (function == NULL) return NULL;
  va_list args;
  va_start(args, name);
  PyObject *out = call_objects(function, args);
  va_end(args);
  Py_DecRef(function);
  return out;
}

PyObject *PyObject_CallMethodNoArgs(PyObject *op, PyObject *name) {
  return PyObject_CallMethodObjArgs(op, name, NULL);
}

PyObject *PyObject_CallMethodOneArg(PyObject *op, PyObject *name, PyObject *arg) {
  return PyObject_CallMethodObjArgs(op, name, arg, NULL);
}

PyObject *PyObject_GetIter(PyObject *op) {
  return result(api1("iter", op));
}

int PyIter_Check(PyObject *op) {
  return op != NULL && truth(api1("is_iter", op)) > 0;
}

PyObject *PyIter_Next(PyObject *op) {
  SEXP next = api1("next", op);
  return next == NULL || next == R_NilValue ? NULL : own(enter(VECTOR_ELT(next, 0)));
}

PyObject *PyImport_Import(PyObject *name) {
  return result(api1("import", name));
}

PyObject *PyImport_ImportModule(const char *name) {
  PyObject *text = PyUnicode_FromString(name);
  if (text == NULL) return NULL;
  PyObject *out = PyImport_Import(text);
  Py_DecRef(text);
  return out;
}

/* ---- Arguments ---- */
typedef struct {
  va_list list;
} arg_list;
#define MAX_LEVELS 32

static const char *wrong_type(const char *expected, PyObject *arg, char *message) {
  snprintf(message, 256, "must be %.50s, not %.50s", expected, arg == Py_None ? "None" : type_name(arg));
  return message;
}

static const char *failed = "(error)";

static int in_range(PyObject *arg, long min, long max, const char *type, long *value) {
  *value = PyLong_AsLong(arg);
  if (*value == -1 && pending) return 0;
  if (*value >= min && *value <= max) return 1;
  PyErr_Format(PyExc_OverflowError, "%s is %s", type, *value < min ? "less than minimum" : "greater than maximum");
  return 0;
}

static const char *not_bytes(PyObject *arg, char *message) {
  Py_buffer view;
  if (PyObject_GetBuffer(arg, &view, PyBUF_SIMPLE) < 0) return failed;
  PyBuffer_Release(&view);
  return wrong_type("read-only bytes-like object", arg, message);
}

static const char *text_argument(PyObject *arg, const char **format, arg_list *args, char *message, int none) {
  char next = **format;
  const char *expected = none ? "str or None" : "str";
  if (next == '*') {
    (*format)++;
    Py_buffer *view = va_arg(args->list, Py_buffer *);
    if (arg == NULL) return NULL;
    if (none && arg == Py_None) {
      fill_buffer(view, NULL, NULL, 0, 1);
      return NULL;
    }
    if (!pyport_is(arg, "str")) return PyObject_GetBuffer(arg, view, PyBUF_SIMPLE) < 0 ? failed : NULL;
    Py_ssize_t size;
    const char *text = PyUnicode_AsUTF8AndSize(arg, &size);
    if (text == NULL) return failed;
    fill_buffer(view, arg, (void *)text, size, 1);
    return NULL;
  }
  const char **out = va_arg(args->list, const char **);
  Py_ssize_t *size = NULL;
  if (next == '#') {
    (*format)++;
    size = va_arg(args->list, Py_ssize_t *);
  }
  if (arg == NULL) return NULL;
  if (none && arg == Py_None) {
    *out = NULL;
    if (size != NULL) *size = 0;
    return NULL;
  }
  if (pyport_is(arg, "str")) {
    Py_ssize_t length;
    *out = PyUnicode_AsUTF8AndSize(arg, &length);
    if (*out == NULL) return failed;
    if (size != NULL) {
      *size = length;
    } else if (strlen(*out) != (size_t)length) {
      PyErr_SetString(PyExc_ValueError, "embedded null character");
      return failed;
    }
    return NULL;
  }
  if (size == NULL) return wrong_type(expected, arg, message);
  if (!pyport_is(arg, "bytes")) return not_bytes(arg, message);
  *out = PyBytes_AsString(arg);
  *size = PyBytes_Size(arg);
  return *out == NULL ? failed : NULL;
}

static const char *bytes_argument(PyObject *arg, const char **format, arg_list *args, char *message) {
  if (**format == '*') {
    (*format)++;
    Py_buffer *view = va_arg(args->list, Py_buffer *);
    return arg != NULL && PyObject_GetBuffer(arg, view, PyBUF_SIMPLE) < 0 ? failed : NULL;
  }
  const char **out = va_arg(args->list, const char **);
  Py_ssize_t *size = NULL;
  if (**format == '#') {
    (*format)++;
    size = va_arg(args->list, Py_ssize_t *);
  }
  if (arg == NULL) return NULL;
  if (!pyport_is(arg, "bytes")) return not_bytes(arg, message);
  *out = PyBytes_AsString(arg);
  if (*out == NULL) return failed;
  Py_ssize_t length = PyBytes_Size(arg);
  if (size != NULL) {
    *size = length;
  } else if (strlen(*out) != (size_t)length) {
    PyErr_SetString(PyExc_ValueError, "embedded null byte");
    return failed;
  }
  return NULL;
}

/* Converts one argument, or only takes its pointers from 'args' if it is NULL.
 * The result is NULL or a message. */
static const char *simple_argument(PyObject *arg, const char **format, arg_list *args, char *message) {
  char unit = *(*format)++;
  long value = 0;
  switch (unit) {
  case 'b': {
    unsigned char *out = va_arg(args->list, unsigned char *);
    if (arg == NULL) return NULL;
    if (!in_range(arg, 0, UCHAR_MAX, "unsigned byte integer", &value)) return failed;
    *out = (unsigned char)value;
    return NULL;
  }
  case 'h': {
    short *out = va_arg(args->list, short *);
    if (arg == NULL) return NULL;
    if (!in_range(arg, SHRT_MIN, SHRT_MAX, "signed short integer", &value)) return failed;
    *out = (short)value;
    return NULL;
  }
  case 'i': {
    int *out = va_arg(args->list, int *);
    if (arg == NULL) return NULL;
    *out = (int)signed_or_error(arg, 0, INT_MIN, INT_MAX, "Python int too large to convert to C long");
    return *out == -1 && pending ? failed : NULL;
  }
  case 'l': {
    long *out = va_arg(args->list, long *);
    if (arg == NULL) return NULL;
    *out = PyLong_AsLong(arg);
    return *out == -1 && pending ? failed : NULL;
  }
  case 'L': {
    long long *out = va_arg(args->list, long long *);
    if (arg == NULL) return NULL;
    *out = PyLong_AsLongLong(arg);
    return *out == -1 && pending ? failed : NULL;
  }
  case 'n': {
    Py_ssize_t *out = va_arg(args->list, Py_ssize_t *);
    if (arg == NULL) return NULL;
    *out = (Py_ssize_t)signed_or_error(arg, 0, PY_SSIZE_T_MIN, PY_SSIZE_T_MAX,
                                       "Python int too large to convert to C ssize_t");
    return *out == -1 && pending ? failed : NULL;
  }
  case 'B':
  case 'H':
  case 'I':
  case 'k':
  case 'K': {
    void *out = va_arg(args->list, void *);
    if (arg == NULL) return NULL;
    unsigned long long bits = PyLong_AsUnsignedLongLongMask(arg);
    if (bits == (unsigned long long)-1 && pending) return failed;
    if (unit == 'B') *(unsigned char *)out = (unsigned char)bits;
    else if (unit == 'H') *(unsigned short *)out = (unsigned short)bits;
    else if (unit == 'I') *(unsigned int *)out = (unsigned int)bits;
    else if (unit == 'k') *(unsigned long *)out = (unsigned long)bits;
    else *(unsigned long long *)out = bits;
    return NULL;
  }
  case 'f':
  case 'd': {
    void *out = va_arg(args->list, void *);
    if (arg == NULL) return NULL;
    double number = PyFloat_AsDouble(arg);
    if (number == -1.0 && pending) return failed;
    if (unit == 'f') *(float *)out = (float)number;
    else *(double *)out = number;
    return NULL;
  }
  case 'c': {
    char *out = va_arg(args->list, char *);
    if (arg == NULL) return NULL;
    int is_bytes = pyport_is(arg, "bytes");
    if (!is_bytes && !pyport_is(arg, "bytearray")) return wrong_type("a byte string of length 1", arg, message);
    SEXP bytes = api1("buffer", arg);
    if (bytes == NULL) return failed;
    if (XLENGTH(bytes) != 1) {
      snprintf(message, 256, "must be a byte string of length 1, not a %s object of length %lld",
               is_bytes ? "bytes" : "bytearray", (long long)XLENGTH(bytes));
      return message;
    }
    *out = (char)RAW(bytes)[0];
    return NULL;
  }
  case 'C': {
    int *out = va_arg(args->list, int *);
    if (arg == NULL) return NULL;
    if (!pyport_is(arg, "str")) return wrong_type("a unicode character", arg, message);
    Py_ssize_t length = PyUnicode_GetLength(arg);
    if (length != 1) {
      snprintf(message, 256, "must be a unicode character, not a string of length %lld", (long long)length);
      return message;
    }
    *out = (int)PyUnicode_ReadChar(arg, 0);
    return NULL;
  }
  case 'p': {
    int *out = va_arg(args->list, int *);
    if (arg == NULL) return NULL;
    *out = PyObject_IsTrue(arg);
    return *out < 0 ? failed : NULL;
  }
  case 's': return text_argument(arg, format, args, message, 0);
  case 'z': return text_argument(arg, format, args, message, 1);
  case 'y': return bytes_argument(arg, format, args, message);
  case 'w':
    if (**format == '*') {
      (*format)++;
      Py_buffer *view = va_arg(args->list, Py_buffer *);
      if (arg == NULL || PyObject_GetBuffer(arg, view, PyBUF_WRITABLE) == 0) return NULL;
      PyErr_Clear();
      return wrong_type("read-write bytes-like object", arg, message);
    }
    break;
  case 'S':
  case 'Y':
  case 'U': {
    PyObject **out = va_arg(args->list, PyObject **);
    if (arg == NULL) return NULL;
    const char *type = unit == 'S' ? "bytes" : unit == 'Y' ? "bytearray" : "str";
    if (!pyport_is(arg, type)) return wrong_type(type, arg, message);
    *out = arg;
    return NULL;
  }
  case 'O': {
    if (**format == '!') {
      (*format)++;
      PyTypeObject *type = va_arg(args->list, PyTypeObject *);
      PyObject **out = va_arg(args->list, PyObject **);
      if (arg == NULL) return NULL;
      int matches = PyObject_IsInstance(arg, type);
      if (matches < 0) return failed;
      if (!matches) return wrong_type(_PyType_Name(type), arg, message);
      *out = arg;
      return NULL;
    }
    if (**format == '&') {
      (*format)++;
      int (*convert)(PyObject *, void *) = va_arg(args->list, int (*)(PyObject *, void *));
      void *out = va_arg(args->list, void *);
      return arg != NULL && !convert(arg, out) ? "(unspecified)" : NULL;
    }
    PyObject **out = va_arg(args->list, PyObject **);
    if (arg != NULL) *out = arg;
    return NULL;
  }
  }
  snprintf(message, 256, "(impossible<bad format char '%c'>)", unit);
  return message;
}

static const char *convert_argument(PyObject *arg, const char **format, arg_list *args, int *levels, int depth_left,
                                    char *message);

static const char *tuple_argument(PyObject *arg, const char **format, arg_list *args, int *levels, int depth_left,
                                  char *message) {
  int level = 0, count = 0;
  for (const char *p = *format; ; p++) {
    if (*p == '(') {
      if (level++ == 0) count++;
    } else if (*p == ')') {
      if (level-- == 0) break;
    } else if (*p == ':' || *p == ';' || *p == 0) {
      break;
    } else if (level == 0 && isalpha((unsigned char)*p)) {
      count++;
    }
  }
  if (arg == NULL) {
    for (int i = 0; i < count; i++) {
      const char *problem = convert_argument(NULL, format, args, levels + 1, depth_left - 1, message);
      if (problem != NULL) return problem;
    }
    return NULL;
  }
  int is_tuple = pyport_is(arg, "tuple");
  if (!is_tuple && (!PySequence_Check(arg) || pyport_is(arg, "bytes") || pyport_is(arg, "str"))) {
    levels[0] = 0;
    snprintf(message, 256, "must be %d-item tuple, not %.50s", count, arg == Py_None ? "None" : type_name(arg));
    return message;
  }
  Py_ssize_t length = PySequence_Size(arg);
  if (length != count) {
    levels[0] = 0;
    snprintf(message, 256, "must be %s of length %d, not %lld", is_tuple ? "tuple" : "sequence", count, (long long)length);
    return message;
  }
  for (int i = 0; i < count; i++) {
    PyObject *item = PySequence_GetItem(arg, i);
    if (item == NULL) {
      PyErr_Clear();
      levels[0] = i + 1;
      levels[1] = 0;
      return strcpy(message, "is not retrievable");
    }
    const char *problem = convert_argument(item, format, args, levels + 1, depth_left - 1, message);
    hold(item);
    Py_DecRef(item);
    if (problem != NULL) {
      levels[0] = i + 1;
      return problem;
    }
  }
  return NULL;
}

static const char *convert_argument(PyObject *arg, const char **format, arg_list *args, int *levels, int depth_left,
                                    char *message) {
  levels[0] = 0;
  if (depth_left <= 1) return "(too many tuple nesting levels in argument format string)";
  if (**format != '(') return simple_argument(arg, format, args, message);
  (*format)++;
  const char *problem = tuple_argument(arg, format, args, levels, depth_left, message);
  if (problem == NULL) (*format)++;
  return problem;
}

static void argument_error(Py_ssize_t position, const char *problem, const int *levels, const char *function,
                           const char *message) {
  if (pending) return;
  text_buffer out = {NULL, 0, 0};
  char part[300];
  if (message == NULL) {
    if (function != NULL) {
      put_bytes(&out, function, strlen(function));
      put_bytes(&out, "() ", 3);
    }
    if (position != 0) {
      snprintf(part, sizeof(part), "argument %lld", (long long)position);
      put_bytes(&out, part, strlen(part));
      for (int i = 0; i < MAX_LEVELS && levels[i] > 0; i++) {
        snprintf(part, sizeof(part), ", item %d", levels[i] - 1);
        put_bytes(&out, part, strlen(part));
      }
    } else {
      put_bytes(&out, "argument", 8);
    }
    put_bytes(&out, " ", 1);
    put_bytes(&out, problem, strlen(problem));
    message = out.data;
  }
  PyErr_SetString(problem[0] == '(' ? PyExc_SystemError : PyExc_TypeError, message);
  free(out.data);
}

static int is_format_end(char c) {
  return c == 0 || c == ':' || c == ';';
}

/* Finds the name and the message at the end of a format. */
static void format_names(const char *format, const char **function, const char **message) {
  *function = *message = NULL;
  const char *end = strpbrk(format, ":;");
  if (end == NULL) return;
  if (*end == ':') *function = end + 1;
  else *message = end + 1;
}

static int parse_items(SEXP items, const char *format, arg_list *args) {
  const char *function, *message;
  format_names(format, &function, &message);
  int level = 0, min = -1, max = 0;
  for (const char *p = format; level > 0 || !is_format_end(*p); p++) {
    if (*p == 0) break;
    if (*p == '(') {
      if (level++ == 0) max++;
    } else if (*p == ')') {
      level--;
    } else if (level == 0 && *p == '|') {
      min = max;
    } else if (level == 0 && isalpha((unsigned char)*p)) {
      max++;
    }
  }
  if (min < 0) min = max;
  Py_ssize_t count = XLENGTH(items);
  if (count < min || count > max) {
    if (message != NULL) {
      PyErr_SetString(PyExc_TypeError, message);
    } else {
      int limit = count < min ? min : max;
      PyErr_Format(PyExc_TypeError, "%.150s%s takes %s %d argument%s (%zd given)", function ? function : "function",
                   function ? "()" : "", min == max ? "exactly" : count < min ? "at least" : "at most", limit,
                   limit == 1 ? "" : "s", count);
    }
    return 0;
  }
  int levels[MAX_LEVELS];
  char problem[256];
  for (Py_ssize_t i = 0; i < count; i++) {
    if (*format == '|') format++;
    const char *wrong = convert_argument(enter(VECTOR_ELT(items, i)), &format, args, levels, MAX_LEVELS, problem);
    if (wrong != NULL) {
      argument_error(i + 1, wrong, levels, function, message);
      return 0;
    }
  }
  return 1;
}

int PyArg_ParseTuple(PyObject *args, const char *format, ...) {
  SEXP items = items_of(args, "tuple");
  if (items == NULL) return 0;
  arg_list list;
  va_start(list.list, format);
  int out = parse_items(items, format, &list);
  va_end(list.list);
  return out;
}

int PyArg_Parse(PyObject *arg, const char *format, ...) {
  const char *function, *message, *at = format;
  format_names(format, &function, &message);
  int levels[MAX_LEVELS];
  char problem[256];
  arg_list list;
  va_start(list.list, format);
  const char *wrong = convert_argument(arg, &at, &list, levels, MAX_LEVELS, problem);
  va_end(list.list);
  if (wrong == NULL) return 1;
  argument_error(levels[0], wrong, levels + 1, function, message);
  return 0;
}

static int parse_named(SEXP items, PyObject *kwargs, const char *format, char *const *names, arg_list *args) {
  const char *function, *message;
  format_names(format, &function, &message);
  const char *name = function ? function : "function", *brackets = function ? "()" : "";
  int first = 0, total;
  while (names[first] && !*names[first]) first++;
  for (total = first; names[total]; total++) {}
  int given = (int)XLENGTH(items), named = kwargs == NULL ? 0 : (int)PyDict_Size(kwargs);
  if (given + named > total) {
    PyErr_Format(PyExc_TypeError, "%.200s%s takes %s %d %sargument%s (%zd given)", name, brackets, "at most", total,
                 given == 0 ? "keyword " : "", total == 1 ? "" : "s", (Py_ssize_t)(given + named));
    return 0;
  }
  int min = INT_MAX, max = INT_MAX, missing = 0, left = named, levels[MAX_LEVELS], i;
  char problem[256];
  for (i = 0; i < total; i++) {
    if (*format == '|') {
      min = i;
      format++;
    }
    if (*format == '$') {
      max = i;
      format++;
      if (max < given) {
        PyErr_Format(PyExc_TypeError, "%.200s%s takes %s %d positional argument%s (%zd given)", name, brackets,
                     min != INT_MAX ? "at most" : "exactly", max, max == 1 ? "" : "s", (Py_ssize_t)given);
        return 0;
      }
    }
    if (is_format_end(*format)) {
      PyErr_Format(PyExc_SystemError, "More keyword list entries (%d) than format specifiers (%d)", total, i);
      return 0;
    }
    PyObject *arg = NULL;
    if (!missing) {
      if (i < given) {
        arg = enter(VECTOR_ELT(items, i));
      } else if (left > 0 && i >= first) {
        PyObject *key = PyUnicode_FromString(names[i]);
        int found = dict_get(kwargs, key, &arg);
        Py_DecRef(key);
        if (found < 0) return 0;
        left -= found;
      }
      if (arg == NULL && i < min) {
        if (i >= first) {
          PyErr_Format(PyExc_TypeError, "%.200s%s missing required argument '%s' (pos %i)", name, brackets, names[i], i + 1);
          return 0;
        }
        missing = 1;
      }
    }
    const char *wrong = convert_argument(arg, &format, args, levels, MAX_LEVELS, problem);
    if (wrong != NULL) {
      argument_error(i + 1, wrong, levels, function, message);
      return 0;
    }
  }
  if (missing) {
    int needed = first < min ? first : min;
    PyErr_Format(PyExc_TypeError, "%.200s%s takes %s %d positional argument%s (%zd given)", name, brackets,
                 needed < i ? "at least" : "exactly", needed, needed == 1 ? "" : "s", (Py_ssize_t)given);
    return 0;
  }
  if (!is_format_end(*format) && *format != '|' && *format != '$') {
    PyErr_Format(PyExc_SystemError, "more argument specifiers than keyword list entries (remaining format:'%s')", format);
    return 0;
  }
  if (left <= 0) return 1;
  for (i = first; i < given; i++) {
    if (PyDict_GetItemString(kwargs, names[i]) != NULL) {
      PyErr_Format(PyExc_TypeError, "argument for %.200s%s given by name ('%s') and position (%d)", name, brackets, names[i],
                   i + 1);
      return 0;
    }
  }
  PyObject *key;
  Py_ssize_t position = 0;
  while (PyDict_Next(kwargs, &position, &key, NULL)) {
    if (!pyport_is(key, "str")) {
      PyErr_SetString(PyExc_TypeError, "keywords must be strings");
      return 0;
    }
    int known = 0;
    for (i = first; i < total && !known; i++) known = PyUnicode_EqualToUTF8(key, names[i]);
    if (!known) {
      PyErr_Format(PyExc_TypeError, "%.200s%s got an unexpected keyword argument '%S'", function ? function : "this function",
                   brackets, key);
      return 0;
    }
  }
  return 1;
}

int PyArg_ParseTupleAndKeywords(PyObject *args, PyObject *kwargs, const char *format, char *const *names, ...) {
  SEXP items = items_of(args, "tuple");
  if (items == NULL) return 0;
  arg_list list;
  va_start(list.list, names);
  int out = parse_named(items, kwargs, format, names, &list);
  va_end(list.list);
  return out;
}

int PyArg_UnpackTuple(PyObject *args, const char *name, Py_ssize_t min, Py_ssize_t max, ...) {
  SEXP items = items_of(args, "tuple");
  if (items == NULL) return 0;
  Py_ssize_t count = XLENGTH(items);
  if (count < min || count > max) {
    Py_ssize_t limit = count < min ? min : max;
    const char *bound = min == max ? "" : count < min ? "at least " : "at most ";
    if (name != NULL) {
      PyErr_Format(PyExc_TypeError, "%.200s expected %s%zd argument%s, got %zd", name, bound, limit, limit == 1 ? "" : "s",
                   count);
    } else {
      PyErr_Format(PyExc_TypeError, "unpacked tuple should have %s%zd element%s, but has %zd", bound, limit,
                   limit == 1 ? "" : "s", count);
    }
    return 0;
  }
  va_list list;
  va_start(list, max);
  for (Py_ssize_t i = 0; i < count; i++) *va_arg(list, PyObject **) = enter(VECTOR_ELT(items, i));
  va_end(list);
  return 1;
}

/* ---- Values from a format ---- */
static PyObject *build_one(const char **format, arg_list *args);

static int is_separator(char c) {
  return c == ',' || c == ' ' || c == '\t' || c == ':';
}

static int count_values(const char *format, char end) {
  int count = 0, level = 0;
  for (; level > 0 || *format != end; format++) {
    if (*format == 0) {
      PyErr_SetString(PyExc_SystemError, "unmatched paren in format");
      return -1;
    }
    if (strchr("([{", *format)) {
      if (level++ == 0) count++;
    } else if (strchr(")]}", *format)) {
      level--;
    } else if (level == 0 && !is_separator(*format) && *format != '#' && *format != '&') {
      count++;
    }
  }
  return count;
}

/* Makes all values up to 'end' as an 'R' list. */
static SEXP build_items(const char **format, arg_list *args, char end) {
  int count = count_values(*format, end), good = count >= 0;
  if (!good) return NULL;
  SEXP items = PROTECT(Rf_allocVector(VECSXP, count));
  for (int i = 0; i < count; i++) {
    PyObject *value = build_one(format, args);
    if (value == NULL) {
      good = 0;
      continue;
    }
    SET_VECTOR_ELT(items, i, leave(value));
    steal(value);
  }
  while (is_separator(**format)) (*format)++;
  if (**format == end && end) (*format)++;
  UNPROTECT(1);
  return good ? items : NULL;
}

static PyObject *build_one(const char **format, arg_list *args) {
  while (is_separator(**format)) (*format)++;
  char unit = *(*format)++;
  switch (unit) {
  case '(':
  case '[':
  case '{': {
    SEXP items = build_items(format, args, unit == '(' ? ')' : unit == '[' ? ']' : '}');
    if (items == NULL) return NULL;
    PROTECT(items);
    PyObject *out;
    if (unit == '{') {
      if (XLENGTH(items) % 2) {
        PyErr_SetString(PyExc_SystemError, "Bad dict format");
        out = NULL;
      } else {
        out = PyDict_New();
        for (R_xlen_t i = 0; out != NULL && i < XLENGTH(items); i += 2) {
          if (PyDict_SetItem(out, enter(VECTOR_ELT(items, i)), VECTOR_ELT(items, i + 1)) < 0) {
            Py_DecRef(out);
            out = NULL;
          }
        }
      }
    } else {
      out = result(unit == '(' ? plain_tuple(items) : plain_list(items));
    }
    UNPROTECT(1);
    return out;
  }
  case 'b':
  case 'B':
  case 'h':
  case 'i': return PyLong_FromLong(va_arg(args->list, int));
  case 'H': return PyLong_FromLong(va_arg(args->list, int));
  case 'I': return PyLong_FromUnsignedLong(va_arg(args->list, unsigned int));
  case 'n': return PyLong_FromSsize_t(va_arg(args->list, Py_ssize_t));
  case 'l': return PyLong_FromLong(va_arg(args->list, long));
  case 'k': return PyLong_FromUnsignedLong(va_arg(args->list, unsigned long));
  case 'L': return PyLong_FromLongLong(va_arg(args->list, long long));
  case 'K': return PyLong_FromUnsignedLongLong(va_arg(args->list, unsigned long long));
  case 'f':
  case 'd': return PyFloat_FromDouble(va_arg(args->list, double));
  case 'D': {
    const Rcomplex *value = va_arg(args->list, const Rcomplex *);
    return PyComplex_FromDoubles(value->r, value->i);
  }
  case 'p': return PyBool_FromLong(va_arg(args->list, int));
  case 'c': {
    char value = (char)va_arg(args->list, int);
    return PyBytes_FromStringAndSize(&value, 1);
  }
  case 'C': return PyUnicode_FromOrdinal(va_arg(args->list, int));
  case 's':
  case 'z':
  case 'U':
  case 'y': {
    const char *value = va_arg(args->list, const char *);
    Py_ssize_t size = -1;
    if (**format == '#') {
      (*format)++;
      size = va_arg(args->list, Py_ssize_t);
    }
    if (value == NULL) return Py_None;
    if (size < 0) size = (Py_ssize_t)strlen(value);
    return unit == 'y' ? PyBytes_FromStringAndSize(value, size) : PyUnicode_FromStringAndSize(value, size);
  }
  case 'N':
  case 'S':
  case 'O': {
    if (**format == '&') {
      (*format)++;
      PyObject *(*convert)(void *) = va_arg(args->list, PyObject *(*)(void *));
      return convert(va_arg(args->list, void *));
    }
    PyObject *value = va_arg(args->list, PyObject *);
    if (value != NULL) return unit == 'N' ? value : own(value);
    if (!pending) PyErr_SetString(PyExc_SystemError, "NULL object passed to Py_BuildValue");
    return NULL;
  }
  }
  PyErr_SetString(PyExc_SystemError, "bad format char passed to Py_BuildValue");
  return NULL;
}

static PyObject *build_value(const char *format, arg_list *args) {
  int count = count_values(format, 0);
  if (count < 0) return NULL;
  if (count == 0) return Py_None;
  if (count == 1) return build_one(&format, args);
  SEXP items = build_items(&format, args, 0);
  if (items == NULL) return NULL;
  PyObject *out = result(plain_tuple(PROTECT(items)));
  UNPROTECT(1);
  return out;
}

PyObject *Py_BuildValue(const char *format, ...) {
  arg_list list;
  va_start(list.list, format);
  PyObject *out = build_value(format, &list);
  va_end(list.list);
  return out;
}

static PyObject *call_format(PyObject *function, const char *format, arg_list *args) {
  if (function == NULL) return null_error();
  if (format == NULL || *format == 0) return PyObject_CallNoArgs(function);
  PyObject *value = build_value(format, args);
  if (value == NULL) return NULL;
  PyObject *out = pyport_is(value, "tuple") ? PyObject_Call(function, value, NULL) : PyObject_CallOneArg(function, value);
  Py_DecRef(value);
  return out;
}

PyObject *PyObject_CallFunction(PyObject *function, const char *format, ...) {
  arg_list list;
  va_start(list.list, format);
  PyObject *out = call_format(function, format, &list);
  va_end(list.list);
  return out;
}

PyObject *PyObject_CallMethod(PyObject *op, const char *name, const char *format, ...) {
  PyObject *function = PyObject_GetAttrString(op, name);
  if (function == NULL) return NULL;
  arg_list list;
  va_start(list.list, format);
  PyObject *out = call_format(function, format, &list);
  va_end(list.list);
  Py_DecRef(function);
  return out;
}

/* ---- Modules ---- */
typedef struct {
  SEXP module;
  PyModuleDef *definition;
  void *memory;
} module_state;
static module_state *modules = NULL;
static int n_modules = 0;
static SEXP current_module = NULL;

int PyModule_AddObjectRef(PyObject *module, const char *name, PyObject *value) {
  if (value == NULL) {
    if (!pending) PyErr_SetString(PyExc_SystemError, "PyModule_AddObjectRef() must be called with an exception raised if value is NULL");
    return -1;
  }
  return PyObject_SetAttrString(module, name, value);
}

int PyModule_AddObject(PyObject *module, const char *name, PyObject *value) {
  int out = PyModule_AddObjectRef(module, name, value);
  if (out == 0) steal(value);
  return out;
}

int PyModule_Add(PyObject *module, const char *name, PyObject *value) {
  int out = PyModule_AddObjectRef(module, name, value);
  steal(value);
  return out;
}

int PyModule_AddIntConstant(PyObject *module, const char *name, long value) {
  return PyModule_Add(module, name, PyLong_FromLong(value));
}

int PyModule_AddStringConstant(PyObject *module, const char *name, const char *value) {
  return PyModule_Add(module, name, PyUnicode_FromString(value));
}

int PyModule_SetDocString(PyObject *module, const char *doc) {
  return PyModule_Add(module, "__doc__", PyUnicode_FromString(doc));
}

/* Documentation may start with the signature of the function. */
static const char *doc_text(const char *name, const char *doc) {
  if (doc == NULL || strncmp(doc, name, strlen(name)) != 0 || doc[strlen(name)] != '(') return doc;
  const char *end = strstr(doc, ")\n--\n\n");
  return end == NULL ? doc : end + 6;
}

int PyModule_AddFunctions(PyObject *module, PyMethodDef *functions) {
  for (PyMethodDef *f = functions; f != NULL && f->ml_name != NULL; f++) {
    SEXP name = PROTECT(ascii(f->ml_name)), pointer = PROTECT(R_MakeExternalPtr((void *)f, R_NilValue, R_NilValue));
    const char *text = doc_text(f->ml_name, f->ml_doc);
    PyObject *doc = text == NULL ? Py_None : PyUnicode_FromString(text);
    int out = status(api4("func", module, name, pointer, doc));
    Py_DecRef(doc);
    UNPROTECT(2);
    if (out < 0) return -1;
  }
  return 0;
}

PyObject *PyModule_Create(PyModuleDef *definition) {
  if (current_module == NULL) {
    PyErr_SetString(PyExc_SystemError, "a converted C extension can only make its own module");
    return NULL;
  }
  SEXP module = current_module;
  modules = (module_state *)memory(modules, (size_t)(n_modules + 1) * sizeof(module_state));
  modules[n_modules].module = module;
  modules[n_modules].definition = definition;
  modules[n_modules].memory = definition->m_size > 0 ? calloc(1, (size_t)definition->m_size) : NULL;
  n_modules++;
  R_PreserveObject(module);
  if (definition->m_doc != NULL && PyModule_SetDocString(module, definition->m_doc) < 0) return NULL;
  return PyModule_AddFunctions(module, definition->m_methods) < 0 ? NULL : own(module);
}

static PyModuleDef *waiting = NULL;

PyObject *PyModuleDef_Init(PyModuleDef *definition) {
  waiting = definition;
  return (PyObject *)definition;
}

void *PyModule_GetState(PyObject *module) {
  for (int i = n_modules - 1; i >= 0; i--) if (modules[i].module == module) return modules[i].memory;
  return NULL;
}

PyObject *PyState_FindModule(PyModuleDef *definition) {
  for (int i = n_modules - 1; i >= 0; i--) if (modules[i].definition == definition) return modules[i].module;
  return NULL;
}

/* ---- Entry points ---- */
typedef struct {
  SEXP function;            /* Of a call. */
  SEXP module;
  SEXP args;
  SEXP names;
  PyObject *(*init)(void);  /* Of a module. */
  SEXP old_error;
  int old_pending;
  SEXP old_module;
} c_call;

/* Writes what C code did to its new strings and bytes, which nothing can change
 * after the call. */
static void finish_writers(void) {
  for (int i = n_writers - 1; i >= 0; i--) {
    entry *e = writers[i];
    if (e->level < depth) continue;
    write_back(e);
    e->fresh = 0;
    e->writer = 0;
    writers[i] = writers[--n_writers];
  }
}

static void end_call(void *data) {
  c_call *call = (c_call *)data;
  entry *next;
  for (entry *e = newest; e != NULL && e->level >= depth; e = next) {
    next = e->older;
    e->held = 0;
    if (e->refs <= 0) {
      free_entry(e);
      continue;
    }
    unlist(e);
    if (e->writer) {
      e->writer = e->fresh = 0;
      for (int i = 0; i < n_writers; i++) {
        if (writers[i] == e) {
          writers[i] = writers[--n_writers];
          break;
        }
      }
    }
  }
  depth--;
  current_module = call->old_module;
  pending = call->old_pending;
  SET_VECTOR_ELT(state, 0, call->old_error);
}

static SEXP error_result(void) {
  SEXP out = PROTECT(Rf_allocVector(VECSXP, 1));
  SET_VECTOR_ELT(out, 0, VECTOR_ELT(state, 0));
  Rf_setAttrib(out, R_ClassSymbol, PROTECT(ascii("pyrt_c_error")));
  UNPROTECT(2);
  return out;
}

static SEXP start_call(SEXP (*body)(void *), c_call *call) {
  call->old_error = PROTECT(VECTOR_ELT(state, 0));
  call->old_pending = pending;
  call->old_module = current_module;
  current_module = NULL;
  PyErr_Clear();
  depth++;
  SEXP out = R_ExecWithCleanup(body, call, end_call, call);
  UNPROTECT(1);
  return out;
}

static PyObject *refuse_call(SEXP module, PyMethodDef *method, const char *format, Py_ssize_t given) {
  PyObject *name = PyObject_GetAttrString(module, "__name__");
  if (name == NULL) return NULL;
  PyErr_Format(PyExc_TypeError, format, name, method->ml_name, given);
  Py_DecRef(name);
  return NULL;
}

static PyObject *run_method(c_call *call, PyMethodDef *method) {
  R_xlen_t total = XLENGTH(call->args), named = 0;
  int has_names = TYPEOF(call->names) == STRSXP;
  for (R_xlen_t i = 0; has_names && i < total; i++) if (*CHAR(STRING_ELT(call->names, i))) named++;
  R_xlen_t given = total - named;
  SEXP items = PROTECT(Rf_allocVector(VECSXP, given)), values = PROTECT(Rf_allocVector(VECSXP, named));
  SEXP names = PROTECT(Rf_allocVector(VECSXP, named));
  for (R_xlen_t i = 0, item = 0, value = 0; i < total; i++) {
    SEXP arg = enter(VECTOR_ELT(call->args, i));
    if (has_names && *CHAR(STRING_ELT(call->names, i))) {
      SET_VECTOR_ELT(names, value, Rf_ScalarString(STRING_ELT(call->names, i)));
      SET_VECTOR_ELT(values, value++, arg);
    } else {
      SET_VECTOR_ELT(items, item++, arg);
    }
  }
  int flags = method->ml_flags, keywords = flags & METH_KEYWORDS;
  void (*pointer)(void) = (void (*)(void))method->ml_meth;
  PyObject *out = NULL;
  if (named > 0 && !keywords) {
    if (flags & METH_VARARGS) PyErr_Format(PyExc_TypeError, "%.200s() takes no keyword arguments", method->ml_name);
    else refuse_call(call->module, method, "%U.%.200s() takes no keyword arguments", 0);
  } else if (flags & METH_NOARGS) {
    if (given != 0) refuse_call(call->module, method, "%U.%.200s() takes no arguments (%zd given)", given);
    else out = method->ml_meth(call->module, NULL);
  } else if (flags & METH_O) {
    if (given != 1) refuse_call(call->module, method, "%U.%.200s() takes exactly one argument (%zd given)", given);
    else out = method->ml_meth(call->module, VECTOR_ELT(items, 0));
  } else if (flags & METH_FASTCALL) {
    PyObject **array = (PyObject **)R_alloc((size_t)total + 1, sizeof(PyObject *));
    for (R_xlen_t i = 0; i < given; i++) array[i] = VECTOR_ELT(items, i);
    for (R_xlen_t i = 0; i < named; i++) array[given + i] = VECTOR_ELT(values, i);
    if (keywords) {
      PyObject *keys = named ? result(plain_tuple(names)) : NULL;
      out = ((PyCFunctionFastWithKeywords)pointer)(call->module, array, given, keys);
      Py_DecRef(keys);
    } else {
      out = ((PyCFunctionFast)pointer)(call->module, array, given);
    }
  } else if (keywords) {
    PyObject *kwargs = named ? result(run(Rf_lang3(Rf_install("kwargs"), names, values))) : NULL;
    if (!pending) out = ((PyCFunctionWithKeywords)pointer)(call->module, items, kwargs);
    Py_DecRef(kwargs);
  } else {
    out = method->ml_meth(call->module, items);
  }
  UNPROTECT(3);
  return out;
}

static SEXP call_body(void *data) {
  c_call *call = (c_call *)data;
  PyMethodDef *method = (PyMethodDef *)R_ExternalPtrAddr(call->function);
  if (method == NULL) Rf_error("the C function belongs to another 'R' session");
  PyObject *out = run_method(call, method);
  if (out != NULL) PROTECT(out);
  if (out == NULL && !pending) {
    PyErr_Format(PyExc_SystemError, "<built-in function %s> returned NULL without setting an exception", method->ml_name);
  } else if (out != NULL && pending) {
    PyErr_Format(PyExc_SystemError, "<built-in function %s> returned a result with an exception set", method->ml_name);
  }
  finish_writers();
  if (pending) {
    if (out != NULL) UNPROTECT(1);
    return error_result();
  }
  SEXP value = PROTECT(leave(out));
  steal(out);
  UNPROTECT(2);
  return value;
}

SEXP pyport_call(SEXP function, SEXP module, SEXP args, SEXP names) {
  c_call call = {function, module, args, names, NULL, R_NilValue, 0, NULL};
  return start_call(call_body, &call);
}

static SEXP module_body(void *data) {
  c_call *call = (c_call *)data;
  current_module = call->module;
  PyObject *module = call->init();
  if (module != NULL && module == (PyObject *)waiting) {
    PyModuleDef *definition = waiting;
    waiting = NULL;
    module = PyModule_Create(definition);
    for (PyModuleDef_Slot *slot = definition->m_slots; module != NULL && slot != NULL && slot->slot != 0; slot++) {
      if (slot->slot == Py_mod_exec) {
        int (*execute)(PyObject *);
        memcpy(&execute, &slot->value, sizeof execute);
        if (execute(module) < 0) module = NULL;
      } else if (slot->slot == Py_mod_create) {
        PyErr_SetString(PyExc_SystemError, "a converted C extension cannot use Py_mod_create");
        module = NULL;
      }
    }
  }
  if (module == NULL && !pending) {
    PyErr_SetString(PyExc_SystemError, "initialization of a C extension failed without raising an exception");
  }
  finish_writers();
  return pending ? error_result() : R_NilValue;
}

SEXP pyport_module(SEXP module, SEXP api, PyObject *(*init)(void)) {
  if (state == NULL) {
    state = Rf_allocVector(VECSXP, 1);
    R_PreserveObject(state);
    pyport_true = Rf_ScalarLogical(1);
    pyport_false = Rf_ScalarLogical(0);
    R_PreserveObject(pyport_true);
    R_PreserveObject(pyport_false);
  }
  if (api_env != api) {
    R_PreserveObject(api);
    api_env = api;
  }
  c_call call = {R_NilValue, module, R_NilValue, R_NilValue, init, R_NilValue, 0, NULL};
  return start_call(module_body, &call);
}
