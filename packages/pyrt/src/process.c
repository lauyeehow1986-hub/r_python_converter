/* Pipes and programs for Python's `subprocess` and `os.pipe()`.
 *
 * Nothing here waits for long: a call that cannot go on yet says so, and the R
 * code tries again. The user can then interrupt R, and other threads of Python
 * code get their turn. A failing call returns minus its error code. */
#ifdef _WIN32
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0601
#endif
#include <windows.h>
typedef HANDLE pipe_t;
#define NO_PIPE INVALID_HANDLE_VALUE
#define close_pipe CloseHandle
#else
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE
#endif
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#ifdef __APPLE__
#include <crt_externs.h>
#define environ (*_NSGetEnviron())
#else
extern char** environ;
#endif
typedef int pipe_t;
#define NO_PIPE (-1)
#define close_pipe close
#endif
#include <errno.h>
#include <stdlib.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>
#include <R_ext/Utils.h>

#define CHUNK 65536

static SEXP failure(int code) { return Rf_ScalarReal(-(double) code); }

/* ---- Pipes ---- */

typedef struct {
  pipe_t end;
} pipe_box;

static void pipe_finalize(SEXP x) {
  pipe_box* box = (pipe_box*) R_ExternalPtrAddr(x);
  if (!box) return;
  if (box->end != NO_PIPE) close_pipe(box->end);
  free(box);
  R_ClearExternalPtr(x);
}

static SEXP new_pipe_box(pipe_t end) {
  pipe_box* box = (pipe_box*) malloc(sizeof(pipe_box));
  if (!box) {
    close_pipe(end);
    Rf_error("out of memory");
  }
  box->end = end;
  SEXP res = PROTECT(R_MakeExternalPtr(box, R_NilValue, R_NilValue));
  R_RegisterCFinalizerEx(res, pipe_finalize, TRUE);
  UNPROTECT(1);
  return res;
}

static pipe_t pipe_of(SEXP x) {
  pipe_box* box = TYPEOF(x) == EXTPTRSXP ? (pipe_box*) R_ExternalPtrAddr(x) : NULL;
  return box ? box->end : NO_PIPE;
}

SEXP ffi_pipe_close(SEXP x) {
  pipe_box* box = (pipe_box*) R_ExternalPtrAddr(x);
  if (box && box->end != NO_PIPE) {
    close_pipe(box->end);
    box->end = NO_PIPE;
  }
  return R_NilValue;
}

#ifdef _WIN32

static int errno_of(DWORD code) {
  switch (code) {
    case ERROR_FILE_NOT_FOUND:
    case ERROR_PATH_NOT_FOUND:
    case ERROR_INVALID_DRIVE:
    case ERROR_BAD_PATHNAME:
      return ENOENT;
    case ERROR_ACCESS_DENIED:
    case ERROR_SHARING_VIOLATION:
      return EACCES;
    case ERROR_BAD_FORMAT:
    case ERROR_BAD_EXE_FORMAT:
      return ENOEXEC;
    case ERROR_DIRECTORY:
      return ENOTDIR;
    case ERROR_INVALID_HANDLE:
      return EBADF;
    case ERROR_NOT_ENOUGH_MEMORY:
      return ENOMEM;
    case ERROR_BROKEN_PIPE:
    case ERROR_NO_DATA:
      return EPIPE;
    default:
      return EINVAL;
  }
}

static int open_pipe(pipe_t* ends) {
  return CreatePipe(&ends[0], &ends[1], NULL, CHUNK) ? 0 : errno_of(GetLastError());
}

/* The number of bytes, 0 at the end, -1 if there are none yet, or below that
 * minus an error code minus 1. */
static int read_pipe(pipe_t end, unsigned char* to, int size) {
  DWORD ready = 0, got = 0;
  if (!PeekNamedPipe(end, NULL, 0, NULL, &ready, NULL)) {
    DWORD code = GetLastError();
    return code == ERROR_BROKEN_PIPE ? 0 : -errno_of(code) - 1;
  }
  if (ready == 0) return -1;
  if (!ReadFile(end, to, (DWORD) size < ready ? (DWORD) size : ready, &got, NULL)) {
    DWORD code = GetLastError();
    return code == ERROR_BROKEN_PIPE ? 0 : -errno_of(code) - 1;
  }
  return (int) got;
}

static int write_pipe(pipe_t end, const unsigned char* from, int size) {
  DWORD mode = PIPE_NOWAIT, done = 0;
  int code = 0;
  /* A write that does not fit writes nothing. */
  SetNamedPipeHandleState(end, &mode, NULL, NULL);
  for (int tried = size; tried > 0; tried /= 2) {
    if (!WriteFile(end, from, (DWORD) tried, &done, NULL)) {
      code = errno_of(GetLastError());
      break;
    }
    if (done > 0) break;
  }
  mode = PIPE_WAIT;
  SetNamedPipeHandleState(end, &mode, NULL, NULL);
  if (code) return -code - 1;
  return done > 0 ? (int) done : -1;
}

#else

static void keep_from_children(int fd) { fcntl(fd, F_SETFD, FD_CLOEXEC); }

static int open_pipe(pipe_t* ends) {
  if (pipe(ends) != 0) return errno;
  keep_from_children(ends[0]);
  keep_from_children(ends[1]);
  return 0;
}

/* The ends stay blocking, because programs that get them expect that. */
static int is_ready(int fd, short event) {
  struct pollfd item = {fd, event, 0};
  int n = poll(&item, 1, 0);
  if (n < 0) return errno == EINTR ? 0 : -errno;
  if (item.revents & POLLNVAL) return -EBADF;
  return n > 0;
}

static int read_pipe(pipe_t end, unsigned char* to, int size) {
  int ready = is_ready(end, POLLIN);
  if (ready <= 0) return ready - 1;
  ssize_t got = read(end, to, (size_t) size);
  if (got < 0) return errno == EINTR || errno == EAGAIN ? -1 : -errno - 1;
  return (int) got;
}

static int write_pipe(pipe_t end, const unsigned char* from, int size) {
  /* R turns this signal into an error of its own. */
  struct sigaction ignore, old;
  memset(&ignore, 0, sizeof(ignore));
  ignore.sa_handler = SIG_IGN;
  sigaction(SIGPIPE, &ignore, &old);
  int done = 0, res = -1;
  while (done < size) {
    int ready = is_ready(end, POLLOUT);
    if (ready <= 0) {
      res = ready - 1;
      break;
    }
    /* A pipe that is ready has room for this many bytes. */
    size_t count = size - done < 512 ? (size_t) (size - done) : 512;
    ssize_t wrote = write(end, from + done, count);
    if (wrote < 0) {
      res = errno == EINTR || errno == EAGAIN ? -1 : -errno - 1;
      break;
    }
    done += (int) wrote;
  }
  sigaction(SIGPIPE, &old, NULL);
  return done > 0 ? done : res;
}

#endif

SEXP ffi_pipe_open(void) {
  pipe_t ends[2];
  int code = open_pipe(ends);
  if (code) return failure(code);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(res, 0, new_pipe_box(ends[0]));
  SET_VECTOR_ELT(res, 1, new_pipe_box(ends[1]));
  UNPROTECT(1);
  return res;
}

/* Bytes, none of them at the end, or NULL if there are none yet. */
SEXP ffi_pipe_read(SEXP x, SEXP size) {
  double wanted = Rf_asReal(size);
  int count = wanted > CHUNK ? CHUNK : (int) wanted;
  if (pipe_of(x) == NO_PIPE) return failure(EBADF);
  if (count <= 0) return Rf_allocVector(RAWSXP, 0);
  unsigned char* buffer = (unsigned char*) R_alloc((size_t) count, 1);
  int got = read_pipe(pipe_of(x), buffer, count);
  if (got == -1) return R_NilValue;
  if (got < 0) return failure(-(got + 1));
  SEXP res = Rf_allocVector(RAWSXP, got);
  if (got > 0) memcpy(RAW(res), buffer, (size_t) got);
  return res;
}

/* The number of bytes written, or NULL if the pipe has no room yet. */
SEXP ffi_pipe_write(SEXP x, SEXP bytes, SEXP from) {
  R_xlen_t start = (R_xlen_t) Rf_asReal(from);
  R_xlen_t left = Rf_xlength(bytes) - start;
  if (pipe_of(x) == NO_PIPE) return failure(EBADF);
  if (left <= 0) return Rf_ScalarReal(0);
  int done = write_pipe(pipe_of(x), RAW(bytes) + start, left > CHUNK ? CHUNK : (int) left);
  if (done == -1) return R_NilValue;
  if (done < 0) return failure(-(done + 1));
  return Rf_ScalarReal((double) done);
}

/* ---- Programs ---- */

typedef struct {
#ifdef _WIN32
  HANDLE handle;
#else
  pid_t pid;
#endif
  int finished;
  double code;
  /* The files that the program got as standard streams, for their positions. */
  pipe_t files[3];
} program;

static void close_files(program* p) {
  for (int i = 0; i < 3; ++i) {
    if (p->files[i] != NO_PIPE) close_pipe(p->files[i]);
    p->files[i] = NO_PIPE;
  }
}

static void program_finalize(SEXP x) {
  program* p = (program*) R_ExternalPtrAddr(x);
  if (!p) return;
  close_files(p);
#ifdef _WIN32
  CloseHandle(p->handle);
#else
  if (!p->finished) waitpid(p->pid, NULL, WNOHANG);
#endif
  free(p);
  R_ClearExternalPtr(x);
}

static program* program_of(SEXP x) {
  program* p = TYPEOF(x) == EXTPTRSXP ? (program*) R_ExternalPtrAddr(x) : NULL;
  if (!p) Rf_error("this program is no longer known");
  return p;
}

static SEXP field(SEXP x, const char* name) {
  SEXP names = Rf_getAttrib(x, R_NamesSymbol);
  for (int i = 0; i < Rf_length(x); ++i) {
    if (!strcmp(CHAR(STRING_ELT(names, i)), name)) return VECTOR_ELT(x, i);
  }
  return R_NilValue;
}

/* The file that is also the standard output. */
static int is_same_as_output(SEXP spec) { return TYPEOF(spec) == INTSXP && Rf_asInteger(spec) == -2; }

static SEXP started(program* p, double pid) {
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 2));
  SEXP ptr = R_MakeExternalPtr(p, R_NilValue, R_NilValue);
  SET_VECTOR_ELT(res, 0, ptr);
  R_RegisterCFinalizerEx(ptr, program_finalize, TRUE);
  SET_VECTOR_ELT(res, 1, Rf_ScalarReal(pid));
  UNPROTECT(1);
  return res;
}

#ifdef _WIN32

static wchar_t* wide_text(SEXP x) {
  const char* text = Rf_translateCharUTF8(x);
  int n = MultiByteToWideChar(CP_UTF8, 0, text, -1, NULL, 0);
  wchar_t* wide = (wchar_t*) R_alloc((size_t) n, sizeof(wchar_t));
  MultiByteToWideChar(CP_UTF8, 0, text, -1, wide, n);
  return wide;
}

static wchar_t* wide_or_null(SEXP x) { return x == R_NilValue ? NULL : wide_text(STRING_ELT(x, 0)); }

/* One stream for the program: a pipe, a file, a standard stream of R (0 to 2)
 * or the null device (-3). */
static DWORD open_stream(SEXP spec, int which, HANDLE* out) {
  SECURITY_ATTRIBUTES inherit = {sizeof(inherit), NULL, TRUE};
  HANDLE own = GetCurrentProcess(), from = NULL;
  *out = NO_PIPE;
  if (TYPEOF(spec) == VECSXP) {
    int appends = Rf_asLogical(field(spec, "appends"));
    DWORD access = Rf_asLogical(field(spec, "writes")) ? (appends ? FILE_APPEND_DATA : GENERIC_WRITE) : GENERIC_READ;
    HANDLE h = CreateFileW(wide_or_null(field(spec, "path")), access,
                           FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, &inherit, OPEN_EXISTING,
                           FILE_ATTRIBUTE_NORMAL, NULL);
    if (h == INVALID_HANDLE_VALUE) return GetLastError();
    LARGE_INTEGER at;
    at.QuadPart = (LONGLONG) Rf_asReal(field(spec, "at"));
    if (!appends) SetFilePointerEx(h, at, NULL, FILE_BEGIN);
    *out = h;
    return 0;
  }
  if (TYPEOF(spec) == EXTPTRSXP) {
    from = pipe_of(spec);
    if (from == NO_PIPE) return ERROR_INVALID_HANDLE;
  } else {
    int number = spec == R_NilValue ? which : Rf_asInteger(spec);
    if (number >= 0) {
      from = GetStdHandle(number == 0 ? STD_INPUT_HANDLE : number == 1 ? STD_OUTPUT_HANDLE : STD_ERROR_HANDLE);
    }
  }
  if (from && from != INVALID_HANDLE_VALUE && DuplicateHandle(own, from, own, out, 0, TRUE, DUPLICATE_SAME_ACCESS)) {
    return 0;
  }
  if (TYPEOF(spec) == EXTPTRSXP) return GetLastError();
  /* R has no such stream, for example in RGui. */
  *out = CreateFileW(L"NUL", which == 0 ? GENERIC_READ : GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, &inherit,
                     OPEN_EXISTING, 0, NULL);
  return *out == INVALID_HANDLE_VALUE ? GetLastError() : 0;
}

static SEXP windows_failure(DWORD code) {
  wchar_t wide[512];
  char text[2048] = "";
  DWORD n = FormatMessageW(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL, code, 0, wide, 511, NULL);
  while (n > 0 && (wide[n - 1] <= L' ' || wide[n - 1] == L'.')) --n;
  wide[n] = 0;
  WideCharToMultiByte(CP_UTF8, 0, wide, -1, text, sizeof(text), NULL, NULL);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 3));
  SET_VECTOR_ELT(res, 0, failure(errno_of(code)));
  SET_VECTOR_ELT(res, 1, Rf_ScalarString(Rf_mkCharCE(text, CE_UTF8)));
  SET_VECTOR_ELT(res, 2, Rf_ScalarReal((double) code));
  UNPROTECT(1);
  return res;
}

SEXP ffi_program_start(SEXP spec) {
  SEXP streams = field(spec, "streams"), env = field(spec, "env"), show = field(spec, "show");
  wchar_t* program_name = wide_or_null(field(spec, "program"));
  wchar_t* command = wide_or_null(field(spec, "command"));
  wchar_t* folder = wide_or_null(field(spec, "folder"));
  wchar_t* block = NULL;
  if (env != R_NilValue) {
    size_t size = 2;
    int n = Rf_length(env);
    wchar_t** items = (wchar_t**) R_alloc((size_t) n + 1, sizeof(wchar_t*));
    for (int i = 0; i < n; ++i) {
      items[i] = wide_text(STRING_ELT(env, i));
      size += wcslen(items[i]) + 1;
    }
    block = (wchar_t*) R_alloc(size, sizeof(wchar_t));
    wchar_t* at = block;
    for (int i = 0; i < n; ++i) {
      wcscpy(at, items[i]);
      at += wcslen(at) + 1;
    }
    *at++ = 0;
    *at = 0;
  }
  SIZE_T attr_size = 0;
  InitializeProcThreadAttributeList(NULL, 1, 0, &attr_size);
  LPPROC_THREAD_ATTRIBUTE_LIST attrs = (LPPROC_THREAD_ATTRIBUTE_LIST) R_alloc(attr_size, 1);
  program* p = (program*) calloc(1, sizeof(program));
  if (!p) Rf_error("out of memory");

  STARTUPINFOEXW info;
  PROCESS_INFORMATION made;
  memset(&info, 0, sizeof(info));
  info.StartupInfo.cb = sizeof(info);
  for (int i = 0; i < 3; ++i) p->files[i] = NO_PIPE;
  DWORD code = 0, flags = (DWORD) Rf_asReal(field(spec, "flags")) | CREATE_UNICODE_ENVIRONMENT;
  HANDLE handles[3] = {NO_PIPE, NO_PIPE, NO_PIPE};
  HANDLE unique[3];
  int count = 0, redirects = streams != R_NilValue, has_attrs = 0;
  if (show != R_NilValue) {
    info.StartupInfo.dwFlags |= STARTF_USESHOWWINDOW;
    info.StartupInfo.wShowWindow = (WORD) Rf_asInteger(show);
  }
  if (redirects) {
    for (int i = 0; i < 3 && !code; ++i) {
      if (is_same_as_output(VECTOR_ELT(streams, i))) {
        HANDLE own = GetCurrentProcess();
        if (!DuplicateHandle(own, handles[1], own, &handles[i], 0, TRUE, DUPLICATE_SAME_ACCESS)) code = GetLastError();
      } else {
        code = open_stream(VECTOR_ELT(streams, i), i, &handles[i]);
      }
    }
    for (int i = 0; i < 3; ++i) unique[count++] = handles[i];
    info.StartupInfo.dwFlags |= STARTF_USESTDHANDLES;
    info.StartupInfo.hStdInput = handles[0];
    info.StartupInfo.hStdOutput = handles[1];
    info.StartupInfo.hStdError = handles[2];
    /* The program gets these three handles and no others of R. */
    if (!code && InitializeProcThreadAttributeList(attrs, 1, 0, &attr_size)) {
      has_attrs = 1;
      if (UpdateProcThreadAttribute(attrs, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST, unique, sizeof(HANDLE) * (size_t) count,
                                    NULL, NULL)) {
        info.lpAttributeList = attrs;
        flags |= EXTENDED_STARTUPINFO_PRESENT;
      }
    }
  }
  if (!info.lpAttributeList) info.StartupInfo.cb = sizeof(STARTUPINFOW);
  if (!code && !CreateProcessW(program_name, command, NULL, NULL, redirects, flags, block, folder, &info.StartupInfo, &made)) {
    code = GetLastError();
  }
  if (has_attrs) DeleteProcThreadAttributeList(attrs);
  for (int i = 0; i < 3; ++i) {
    if (handles[i] == NO_PIPE) continue;
    if (!code && TYPEOF(VECTOR_ELT(streams, i)) == VECSXP) {
      SetHandleInformation(handles[i], HANDLE_FLAG_INHERIT, 0);
      p->files[i] = handles[i];
    } else {
      CloseHandle(handles[i]);
    }
  }
  if (code) {
    free(p);
    return windows_failure(code);
  }
  CloseHandle(made.hThread);
  p->handle = made.hProcess;
  return started(p, (double) made.dwProcessId);
}

static int check_program(program* p, int wait) {
  if (p->finished) return 1;
  if (WaitForSingleObject(p->handle, (DWORD) wait) != WAIT_OBJECT_0) return 0;
  DWORD code = 0;
  GetExitCodeProcess(p->handle, &code);
  p->code = (double) code;
  return p->finished = 1;
}

SEXP ffi_program_signal(SEXP x, SEXP number) {
  program* p = program_of(x);
  if (check_program(p, 0)) return Rf_ScalarReal(0);
  int sig = Rf_asInteger(number);
  BOOL done = sig < 2 ? GenerateConsoleCtrlEvent((DWORD) sig, GetProcessId(p->handle)) : TerminateProcess(p->handle, 1);
  if (done) return Rf_ScalarReal(0);
  DWORD code = GetLastError();
  /* A program that is just ending refuses this. */
  if (check_program(p, code == ERROR_ACCESS_DENIED ? 1000 : 0)) return Rf_ScalarReal(0);
  return failure(errno_of(code));
}

static double position_of(pipe_t file) {
  LARGE_INTEGER none, at;
  none.QuadPart = 0;
  return SetFilePointerEx(file, none, &at, FILE_CURRENT) ? (double) at.QuadPart : -1;
}

SEXP ffi_pause(SEXP milliseconds) {
  Sleep((DWORD) Rf_asInteger(milliseconds));
  R_CheckUserInterrupt();
  return R_NilValue;
}

#else

/* A copy above the standard streams, so that connecting one of them cannot
 * replace another. */
static int copy_above(int fd) {
  int copy = fcntl(fd, F_DUPFD_CLOEXEC, 3);
  return copy;
}

static int open_stream(SEXP spec, int which, int* out) {
  *out = NO_PIPE;
  if (spec == R_NilValue) return 0;
  int fd;
  if (TYPEOF(spec) == VECSXP) {
    int appends = Rf_asLogical(field(spec, "appends"));
    int flags = (Rf_asLogical(field(spec, "writes")) ? O_WRONLY : O_RDONLY) | (appends ? O_APPEND : 0) | O_CLOEXEC;
    fd = open(R_ExpandFileName(Rf_translateChar(STRING_ELT(field(spec, "path"), 0))), flags);
    if (fd < 0) return errno;
    if (!appends) lseek(fd, (off_t) Rf_asReal(field(spec, "at")), SEEK_SET);
  } else if (TYPEOF(spec) == EXTPTRSXP) {
    *out = copy_above(pipe_of(spec));
    return *out < 0 ? errno : 0;
  } else if (Rf_asInteger(spec) >= 0) {
    *out = copy_above(Rf_asInteger(spec));
    return *out < 0 ? errno : 0;
  } else {
    fd = open("/dev/null", which == 0 ? O_RDONLY | O_CLOEXEC : O_WRONLY | O_CLOEXEC);
    if (fd < 0) return errno;
  }
  if (fd < 3) {
    *out = copy_above(fd);
    int code = errno;
    close(fd);
    return *out < 0 ? code : 0;
  }
  *out = fd;
  return 0;
}

static char** text_array(SEXP x) {
  int n = Rf_length(x);
  char** res = (char**) R_alloc((size_t) n + 1, sizeof(char*));
  for (int i = 0; i < n; ++i) {
    SEXP item = VECTOR_ELT(x, i);
    size_t size = (size_t) Rf_length(item);
    res[i] = (char*) R_alloc(size + 1, 1);
    memcpy(res[i], RAW(item), size);
    res[i][size] = 0;
  }
  res[n] = NULL;
  return res;
}

/* `where`: 1 if the folder caused the failure. */
static SEXP unix_failure(int code, int where) {
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(res, 0, failure(code));
  SET_VECTOR_ELT(res, 1, Rf_ScalarLogical(where));
  UNPROTECT(1);
  return res;
}

SEXP ffi_program_start(SEXP spec) {
  SEXP streams = field(spec, "streams"), env = field(spec, "env"), folder = field(spec, "folder");
  int session = Rf_asLogical(field(spec, "session")), group = Rf_asInteger(field(spec, "group"));
  int mask = Rf_asInteger(field(spec, "umask"));
#ifndef POSIX_SPAWN_SETSID
  if (session) return unix_failure(ENOTSUP, 0);
#endif
  char** programs = text_array(field(spec, "program"));
  char** args = text_array(field(spec, "command"));
  char** vars = env == R_NilValue ? environ : text_array(env);
  char** folders = folder == R_NilValue ? NULL : text_array(folder);
  program* p = (program*) calloc(1, sizeof(program));
  if (!p) Rf_error("out of memory");
  int fds[3] = {NO_PIPE, NO_PIPE, NO_PIPE}, code = 0, in_folder = 0, back = -1;
  for (int i = 0; i < 3; ++i) p->files[i] = NO_PIPE;
  if (streams != R_NilValue) {
    for (int i = 0; i < 3 && !code; ++i) {
      if (is_same_as_output(VECTOR_ELT(streams, i))) {
        fds[i] = copy_above(fds[1]);
        if (fds[i] < 0) code = errno;
      } else {
        code = open_stream(VECTOR_ELT(streams, i), i, &fds[i]);
      }
    }
  }

  posix_spawn_file_actions_t actions;
  posix_spawnattr_t attr;
  posix_spawn_file_actions_init(&actions);
  posix_spawnattr_init(&attr);
  for (int i = 0; i < 3; ++i) {
    if (fds[i] != NO_PIPE) posix_spawn_file_actions_adddup2(&actions, fds[i], i);
  }
  short flags = POSIX_SPAWN_SETSIGDEF | POSIX_SPAWN_SETSIGMASK;
#if defined(__GLIBC__) && defined(__GLIBC_PREREQ)
#if __GLIBC_PREREQ(2, 34)
  posix_spawn_file_actions_addclosefrom_np(&actions, 3);
#endif
#endif
#ifdef POSIX_SPAWN_CLOEXEC_DEFAULT
  flags |= POSIX_SPAWN_CLOEXEC_DEFAULT;
  for (int i = 0; i < 3; ++i) {
    if (fds[i] == NO_PIPE) posix_spawn_file_actions_addinherit_np(&actions, i);
  }
#endif
#ifdef POSIX_SPAWN_SETSID
  if (session) flags |= POSIX_SPAWN_SETSID;
#endif
  if (group >= 0) {
    flags |= POSIX_SPAWN_SETPGROUP;
    posix_spawnattr_setpgroup(&attr, group);
  }
  sigset_t signals;
  sigemptyset(&signals);
  posix_spawnattr_setsigmask(&attr, &signals);
  sigaddset(&signals, SIGPIPE);
  sigaddset(&signals, SIGINT);
  sigaddset(&signals, SIGQUIT);
#ifdef SIGXFSZ
  sigaddset(&signals, SIGXFSZ);
#endif
  posix_spawnattr_setsigdefault(&attr, &signals);
  posix_spawnattr_setflags(&attr, flags);

  /* The program starts in the folder that R is in. */
  if (!code && folders) {
    back = open(".", O_RDONLY | O_CLOEXEC);
    if (chdir(folders[0]) != 0) {
      code = errno;
      in_folder = 1;
    }
  }
  if (!code) {
    mode_t old = 0;
    if (mask >= 0) old = umask((mode_t) mask);
    code = ENOENT;
    int kept = 0;
    for (char** name = programs; *name; ++name) {
      code = posix_spawn(&p->pid, *name, &actions, &attr, args, vars);
      if (!code) break;
      if (code != ENOENT && code != ENOTDIR && !kept) kept = code;
    }
    if (code && kept) code = kept;
    if (mask >= 0) umask(old);
  }
  int stranded = 0;
  if (back >= 0) {
    stranded = !in_folder && fchdir(back) != 0;
    close(back);
  }
  posix_spawn_file_actions_destroy(&actions);
  posix_spawnattr_destroy(&attr);
  for (int i = 0; i < 3; ++i) {
    if (fds[i] == NO_PIPE) continue;
    if (!code && TYPEOF(VECTOR_ELT(streams, i)) == VECSXP) {
      p->files[i] = fds[i];
    } else {
      close(fds[i]);
    }
  }
  if (code) {
    free(p);
    return unix_failure(code, in_folder);
  }
  SEXP res = PROTECT(started(p, (double) p->pid));
  if (stranded) Rf_warning("cannot return to the working directory");
  UNPROTECT(1);
  return res;
}

static void short_pause(int milliseconds) {
  struct timespec t = {milliseconds / 1000, (long) (milliseconds % 1000) * 1000000L};
  nanosleep(&t, NULL);
}

static int check_program(program* p, int wait) {
  for (;;) {
    if (p->finished) return 1;
    int status = 0;
    pid_t got = waitpid(p->pid, &status, WNOHANG);
    if (got == p->pid || (got < 0 && errno == ECHILD)) {
      if (got < 0) p->code = 0;
      else if (WIFSIGNALED(status)) p->code = -WTERMSIG(status);
      else p->code = WEXITSTATUS(status);
      return p->finished = 1;
    }
    if (wait-- <= 0) return 0;
    short_pause(1);
  }
}

SEXP ffi_program_signal(SEXP x, SEXP number) {
  program* p = program_of(x);
  if (check_program(p, 0)) return Rf_ScalarReal(0);
  if (kill(p->pid, Rf_asInteger(number)) == 0 || errno == ESRCH) return Rf_ScalarReal(0);
  return failure(errno);
}

static double position_of(pipe_t file) { return (double) lseek(file, 0, SEEK_CUR); }

SEXP ffi_pause(SEXP milliseconds) {
  short_pause(Rf_asInteger(milliseconds));
  R_CheckUserInterrupt();
  return R_NilValue;
}

#endif

/* The exit code, or NULL while the program runs. Waits a short time for it. */
SEXP ffi_program_poll(SEXP x, SEXP milliseconds) {
  program* p = program_of(x);
  R_CheckUserInterrupt();
  return check_program(p, Rf_asInteger(milliseconds)) ? Rf_ScalarReal(p->code) : R_NilValue;
}

/* Where the program left the files that it got, and -1 for other streams. */
SEXP ffi_program_positions(SEXP x) {
  program* p = program_of(x);
  SEXP res = PROTECT(Rf_allocVector(REALSXP, 3));
  for (int i = 0; i < 3; ++i) REAL(res)[i] = p->files[i] == NO_PIPE ? -1 : position_of(p->files[i]);
  close_files(p);
  UNPROTECT(1);
  return res;
}
