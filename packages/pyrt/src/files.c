/* What `os.stat()` reports about a file. R's file.info() has no device, file
 * number or number of links. */
#define R_NO_REMAP
#ifndef _WIN32
#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE
#endif
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE
#endif
#endif

#include <stdio.h>
#include <errno.h>
#include <sys/types.h>
#include <sys/stat.h>
#ifdef _WIN32
#include <windows.h>
#include <bcrypt.h>
#endif

#include <R.h>
#include <Rinternals.h>

/* Random bytes from the operating system, fit for keys. */
SEXP ffi_random(SEXP size) {
  int n = Rf_asInteger(size);
  if (n == NA_INTEGER || n < 0) Rf_error("negative argument not allowed");
  SEXP res = PROTECT(Rf_allocVector(RAWSXP, n));
  if (n > 0) {
#ifdef _WIN32
    if (BCryptGenRandom(NULL, RAW(res), (ULONG) n, BCRYPT_USE_SYSTEM_PREFERRED_RNG) != 0) {
      Rf_error("the system has no random bytes");
    }
#else
    FILE* source = fopen("/dev/urandom", "rb");
    size_t got = source ? fread(RAW(res), 1, (size_t) n, source) : 0;
    if (source) fclose(source);
    if (got != (size_t) n) Rf_error("the system has no random bytes");
#endif
  }
  UNPROTECT(1);
  return res;
}

static SEXP stat_values(double mode, const char* ino, const char* dev, double nlink, double uid, double gid, double size,
                        const double* seconds, const double* nanoseconds) {
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 3));
  SEXP numbers = PROTECT(Rf_allocVector(REALSXP, 5));
  SEXP ids = PROTECT(Rf_allocVector(STRSXP, 2));
  SEXP times = PROTECT(Rf_allocVector(REALSXP, 6));
  REAL(numbers)[0] = mode;
  REAL(numbers)[1] = nlink;
  REAL(numbers)[2] = uid;
  REAL(numbers)[3] = gid;
  REAL(numbers)[4] = size;
  SET_STRING_ELT(ids, 0, Rf_mkChar(ino));
  SET_STRING_ELT(ids, 1, Rf_mkChar(dev));
  for (int i = 0; i < 3; ++i) {
    REAL(times)[i] = seconds[i];
    REAL(times)[i + 3] = nanoseconds[i];
  }
  SET_VECTOR_ELT(res, 0, numbers);
  SET_VECTOR_ELT(res, 1, ids);
  SET_VECTOR_ELT(res, 2, times);
  UNPROTECT(4);
  return res;
}

#ifdef _WIN32

static void split_time(FILETIME t, double* seconds, double* nanoseconds) {
  ULONGLONG ticks = ((ULONGLONG) t.dwHighDateTime << 32) | t.dwLowDateTime;
  LONGLONG since = (LONGLONG) (ticks - 116444736000000000ULL);
  LONGLONG whole = since / 10000000;
  LONGLONG rest = since % 10000000;
  if (rest < 0) {
    rest += 10000000;
    whole -= 1;
  }
  *seconds = (double) whole;
  *nanoseconds = (double) (rest * 100);
}

SEXP ffi_stat(SEXP path, SEXP follow) {
  const char* text = Rf_translateCharUTF8(STRING_ELT(path, 0));
  int n = MultiByteToWideChar(CP_UTF8, 0, text, -1, NULL, 0);
  wchar_t* wide = (wchar_t*) R_alloc((size_t) n, sizeof(wchar_t));
  MultiByteToWideChar(CP_UTF8, 0, text, -1, wide, n);
  DWORD flags = FILE_FLAG_BACKUP_SEMANTICS;
  if (!Rf_asLogical(follow)) flags |= FILE_FLAG_OPEN_REPARSE_POINT;
  HANDLE h = CreateFileW(wide, FILE_READ_ATTRIBUTES, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                         OPEN_EXISTING, flags, NULL);
  if (h == INVALID_HANDLE_VALUE) {
    DWORD code = GetLastError();
    return Rf_ScalarInteger(code == ERROR_ACCESS_DENIED || code == ERROR_SHARING_VIOLATION ? EACCES : ENOENT);
  }
  BY_HANDLE_FILE_INFORMATION info;
  if (!GetFileInformationByHandle(h, &info)) {
    CloseHandle(h);
    return Rf_ScalarInteger(EACCES);
  }
  FILE_ATTRIBUTE_TAG_INFO tag;
  int is_link = 0;
  if ((info.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) && !Rf_asLogical(follow) &&
      GetFileInformationByHandleEx(h, FileAttributeTagInfo, &tag, sizeof(tag))) {
    is_link = tag.ReparseTag == IO_REPARSE_TAG_SYMLINK;
  }
  CloseHandle(h);
  int mode = 0444;
  if (!(info.dwFileAttributes & FILE_ATTRIBUTE_READONLY)) mode |= 0222;
  if (is_link) {
    mode = 0120777;
  } else if (info.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) {
    mode |= 0040111;
  } else {
    mode |= 0100000;
    const wchar_t* dot = wcsrchr(wide, L'.');
    if (dot && (!_wcsicmp(dot, L".exe") || !_wcsicmp(dot, L".bat") || !_wcsicmp(dot, L".cmd") || !_wcsicmp(dot, L".com"))) {
      mode |= 0111;
    }
  }
  char ino[32], dev[32];
  ULONGLONG number = ((ULONGLONG) info.nFileIndexHigh << 32) | info.nFileIndexLow;
  /* No format for 64-bit numbers is portable among the C libraries here. */
  char* at = ino + sizeof(ino) - 1;
  *at = 0;
  do {
    *--at = (char) ('0' + (int) (number % 10));
    number /= 10;
  } while (number);
  snprintf(dev, sizeof(dev), "%lu", (unsigned long) info.dwVolumeSerialNumber);
  double seconds[3], nanoseconds[3];
  split_time(info.ftLastAccessTime, seconds, nanoseconds);
  split_time(info.ftLastWriteTime, seconds + 1, nanoseconds + 1);
  split_time(info.ftCreationTime, seconds + 2, nanoseconds + 2);
  double size = (double) info.nFileSizeHigh * 4294967296.0 + (double) info.nFileSizeLow;
  return stat_values(mode, at, dev, (double) info.nNumberOfLinks, 0, 0, size, seconds, nanoseconds);
}

#else

SEXP ffi_stat(SEXP path, SEXP follow) {
  struct stat st;
  const char* text = R_ExpandFileName(Rf_translateChar(STRING_ELT(path, 0)));
  int failed = Rf_asLogical(follow) ? stat(text, &st) : lstat(text, &st);
  if (failed) return Rf_ScalarInteger(errno);
  char ino[32], dev[32];
  snprintf(ino, sizeof(ino), "%lu", (unsigned long) st.st_ino);
  snprintf(dev, sizeof(dev), "%lu", (unsigned long) st.st_dev);
  double seconds[3] = {(double) st.st_atime, (double) st.st_mtime, (double) st.st_ctime};
#if defined(__APPLE__)
  double nanoseconds[3] = {(double) st.st_atimespec.tv_nsec, (double) st.st_mtimespec.tv_nsec,
                           (double) st.st_ctimespec.tv_nsec};
#elif defined(__linux__) || defined(__FreeBSD__) || defined(__sun)
  double nanoseconds[3] = {(double) st.st_atim.tv_nsec, (double) st.st_mtim.tv_nsec, (double) st.st_ctim.tv_nsec};
#else
  double nanoseconds[3] = {0, 0, 0};
#endif
  return stat_values((double) st.st_mode, ino, dev, (double) st.st_nlink, (double) st.st_uid, (double) st.st_gid,
                     (double) st.st_size, seconds, nanoseconds);
}

#endif
