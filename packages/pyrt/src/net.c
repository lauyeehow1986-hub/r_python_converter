/* Sockets for Python's `socket` and `select`.
 *
 * All sockets are non-blocking here. Waiting happens in short steps, so that
 * the user can interrupt R. A failing call returns minus its error code. */
#ifdef _WIN32
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0601
#endif
#include <winsock2.h>
#include <ws2tcpip.h>
typedef SOCKET sock_t;
#define SOCK_ERR WSAGetLastError()
#define poll WSAPoll
#define close_socket closesocket
#define ERR_AGAIN WSAEWOULDBLOCK
#define ERR_INTR WSAEINTR
#define ERR_TIMEOUT WSAETIMEDOUT
#define SHUT_RD SD_RECEIVE
#define SHUT_WR SD_SEND
#define SHUT_RDWR SD_BOTH
#else
#include <arpa/inet.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <unistd.h>
typedef int sock_t;
#define SOCK_ERR errno
#define close_socket close
#define ERR_AGAIN EAGAIN
#define ERR_INTR EINTR
#define ERR_TIMEOUT ETIMEDOUT
#endif
#include <errno.h>
#include <stdlib.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>
#include <R_ext/Utils.h>

static SEXP failure(int code) { return Rf_ScalarReal(-(double) code); }
static sock_t sock_of(SEXP fd) { return (sock_t) Rf_asReal(fd); }

static int start_sockets(void) {
#ifdef _WIN32
  static int ready = 0;
  if (!ready) {
    WSADATA data;
    int code = WSAStartup(MAKEWORD(2, 2), &data);
    if (code != 0) return code;
    ready = 1;
  }
#endif
  return 0;
}

static int make_nonblocking(sock_t fd) {
#ifdef _WIN32
  u_long on = 1;
  return ioctlsocket(fd, FIONBIO, &on) == 0 ? 0 : SOCK_ERR;
#else
  int flags = fcntl(fd, F_GETFL, 0);
  if (flags < 0 || fcntl(fd, F_SETFL, flags | O_NONBLOCK) < 0) return errno;
  /* Other programs that R starts do not get the socket. */
  fcntl(fd, F_SETFD, FD_CLOEXEC);
  return 0;
#endif
}

static SEXP new_socket(sock_t fd) {
#ifdef _WIN32
  if (fd == INVALID_SOCKET) return failure(SOCK_ERR);
#else
  if (fd < 0) return failure(SOCK_ERR);
#endif
  int code = make_nonblocking(fd);
  if (code != 0) {
    close_socket(fd);
    return failure(code);
  }
#ifdef SO_NOSIGPIPE
  int on = 1;
  setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, (void*) &on, sizeof(on));
#endif
  return Rf_ScalarReal((double) fd);
}

/* Waits for any of the events: 0 when the time is over, or minus an error code. */
static int wait_for(struct pollfd* fds, int n, double timeout) {
  double waited = 0;
  for (;;) {
    int step = 200;
    if (timeout >= 0 && (timeout - waited) * 1000 < step) {
      double left = (timeout - waited) * 1000;
      step = left <= 0 ? 0 : (int) left + 1;
    }
    int found = poll(fds, (unsigned) n, step);
    if (found > 0) return found;
    if (found < 0 && SOCK_ERR != ERR_INTR) return -SOCK_ERR;
    waited += step / 1000.0;
    if (timeout >= 0 && waited >= timeout) return 0;
    R_CheckUserInterrupt();
  }
}

static int wait_one(sock_t fd, short events, double timeout) {
  struct pollfd one;
  one.fd = fd;
  one.events = events;
  one.revents = 0;
  return wait_for(&one, 1, timeout);
}

/* A numeric address; the names were resolved before. */
static int make_address(int family, SEXP host, SEXP port, struct sockaddr_storage* out, socklen_t* len) {
  const char* text = CHAR(STRING_ELT(host, 0));
  memset(out, 0, sizeof(*out));
  if (family == AF_INET6) {
    struct sockaddr_in6* address = (struct sockaddr_in6*) out;
    address->sin6_family = AF_INET6;
    address->sin6_port = htons((unsigned short) Rf_asInteger(port));
    *len = sizeof(*address);
    return inet_pton(AF_INET6, text, &address->sin6_addr) == 1;
  }
  struct sockaddr_in* address = (struct sockaddr_in*) out;
  address->sin_family = AF_INET;
  address->sin_port = htons((unsigned short) Rf_asInteger(port));
  *len = sizeof(*address);
  return inet_pton(AF_INET, text, &address->sin_addr) == 1;
}

/* `list(host, port)` */
static SEXP show_address(const struct sockaddr_storage* address) {
  char text[INET6_ADDRSTRLEN] = "";
  int port = 0;
  if (address->ss_family == AF_INET6) {
    const struct sockaddr_in6* v6 = (const struct sockaddr_in6*) address;
    inet_ntop(AF_INET6, (void*) &v6->sin6_addr, text, sizeof(text));
    port = ntohs(v6->sin6_port);
  } else if (address->ss_family == AF_INET) {
    const struct sockaddr_in* v4 = (const struct sockaddr_in*) address;
    inet_ntop(AF_INET, (void*) &v4->sin_addr, text, sizeof(text));
    port = ntohs(v4->sin_port);
  }
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(res, 0, Rf_mkString(text));
  SET_VECTOR_ELT(res, 1, Rf_ScalarInteger(port));
  UNPROTECT(1);
  return res;
}

SEXP ffi_sock_open(SEXP family, SEXP type, SEXP proto) {
  int code = start_sockets();
  if (code != 0) return failure(code);
  return new_socket(socket(Rf_asInteger(family), Rf_asInteger(type), Rf_asInteger(proto)));
}

SEXP ffi_sock_connect(SEXP fd, SEXP family, SEXP host, SEXP port, SEXP timeout) {
  struct sockaddr_storage address;
  socklen_t len;
  if (!make_address(Rf_asInteger(family), host, port, &address, &len)) return failure(EINVAL);
  if (connect(sock_of(fd), (struct sockaddr*) &address, len) == 0) return Rf_ScalarReal(0);
  int code = SOCK_ERR;
#ifdef _WIN32
  if (code != WSAEWOULDBLOCK) return failure(code);
#else
  if (code != EINPROGRESS && code != EINTR) return failure(code);
#endif
  double limit = Rf_asReal(timeout);
  if (limit == 0) return failure(code);
#ifdef _WIN32
  /* Older versions of WSAPoll do not report a refused connection. */
  double waited = 0;
  for (;;) {
    fd_set writable, broken;
    FD_ZERO(&writable);
    FD_ZERO(&broken);
    FD_SET(sock_of(fd), &writable);
    FD_SET(sock_of(fd), &broken);
    struct timeval step = {0, 100000};
    int found = select(0, NULL, &writable, &broken, &step);
    if (found > 0) break;
    if (found < 0) return failure(SOCK_ERR);
    waited += 0.1;
    if (limit >= 0 && waited >= limit) return failure(ERR_TIMEOUT);
    R_CheckUserInterrupt();
  }
#else
  int ready = wait_one(sock_of(fd), POLLOUT, limit);
  if (ready < 0) return failure(-ready);
  if (ready == 0) return failure(ERR_TIMEOUT);
#endif
  int result = 0;
  socklen_t size = sizeof(result);
  if (getsockopt(sock_of(fd), SOL_SOCKET, SO_ERROR, (void*) &result, &size) != 0) return failure(SOCK_ERR);
  return result == 0 ? Rf_ScalarReal(0) : failure(result);
}

SEXP ffi_sock_bind(SEXP fd, SEXP family, SEXP host, SEXP port) {
  struct sockaddr_storage address;
  socklen_t len;
  if (!make_address(Rf_asInteger(family), host, port, &address, &len)) return failure(EINVAL);
  return bind(sock_of(fd), (struct sockaddr*) &address, len) == 0 ? Rf_ScalarReal(0) : failure(SOCK_ERR);
}

SEXP ffi_sock_listen(SEXP fd, SEXP backlog) {
  return listen(sock_of(fd), Rf_asInteger(backlog)) == 0 ? Rf_ScalarReal(0) : failure(SOCK_ERR);
}

/* `list(fd, address)` */
SEXP ffi_sock_accept(SEXP fd, SEXP timeout) {
  for (;;) {
    struct sockaddr_storage address;
    socklen_t len = sizeof(address);
    memset(&address, 0, sizeof(address));
    sock_t got = accept(sock_of(fd), (struct sockaddr*) &address, &len);
#ifdef _WIN32
    int failed = got == INVALID_SOCKET;
#else
    int failed = got < 0;
#endif
    if (!failed) {
      SEXP res = PROTECT(Rf_allocVector(VECSXP, 2));
      SET_VECTOR_ELT(res, 0, new_socket(got));
      SET_VECTOR_ELT(res, 1, show_address(&address));
      UNPROTECT(1);
      return res;
    }
    int code = SOCK_ERR;
    if (code != ERR_AGAIN && code != ERR_INTR) return failure(code);
    if (Rf_asReal(timeout) == 0) return failure(code);
    int ready = wait_one(sock_of(fd), POLLIN, Rf_asReal(timeout));
    if (ready < 0) return failure(-ready);
    if (ready == 0) return failure(ERR_TIMEOUT);
  }
}

/* The number of bytes that were sent. */
SEXP ffi_sock_send(SEXP fd, SEXP data, SEXP offset, SEXP timeout) {
  R_xlen_t start = (R_xlen_t) Rf_asReal(offset);
  R_xlen_t left = XLENGTH(data) - start;
  int count = left > 1048576 ? 1048576 : (int) left;
#ifdef MSG_NOSIGNAL
  int flags = MSG_NOSIGNAL;
#else
  int flags = 0;
#endif
  for (;;) {
    int sent = (int) send(sock_of(fd), (const char*) RAW(data) + start, (size_t) count, flags);
    if (sent >= 0) return Rf_ScalarReal((double) sent);
    int code = SOCK_ERR;
    if (code != ERR_AGAIN && code != ERR_INTR) return failure(code);
    if (Rf_asReal(timeout) == 0) return failure(code);
    int ready = wait_one(sock_of(fd), POLLOUT, Rf_asReal(timeout));
    if (ready < 0) return failure(-ready);
    if (ready == 0) return failure(ERR_TIMEOUT);
  }
}

SEXP ffi_sock_recv(SEXP fd, SEXP size, SEXP peek, SEXP timeout) {
  double most = Rf_asReal(size);
  int count = most > 1048576 ? 1048576 : (int) most;
  SEXP res = PROTECT(Rf_allocVector(RAWSXP, count));
  for (;;) {
    int got = (int) recv(sock_of(fd), (char*) RAW(res), (size_t) count, Rf_asLogical(peek) ? MSG_PEEK : 0);
    if (got >= 0) {
      if (got < count) res = Rf_lengthgets(res, got);
      UNPROTECT(1);
      return res;
    }
    int code = SOCK_ERR;
    int ready = 1;
    if (code != ERR_AGAIN && code != ERR_INTR) ready = -code;
    else if (Rf_asReal(timeout) == 0) ready = -code;
    else ready = wait_one(sock_of(fd), POLLIN, Rf_asReal(timeout));
    if (ready <= 0) {
      UNPROTECT(1);
      return failure(ready == 0 ? ERR_TIMEOUT : -ready);
    }
  }
}

/* Another descriptor for the same socket. */
SEXP ffi_sock_dup(SEXP fd) {
#ifdef _WIN32
  WSAPROTOCOL_INFOW info;
  if (WSADuplicateSocketW(sock_of(fd), GetCurrentProcessId(), &info) != 0) return failure(SOCK_ERR);
  return new_socket(WSASocketW(FROM_PROTOCOL_INFO, FROM_PROTOCOL_INFO, FROM_PROTOCOL_INFO, &info, 0, WSA_FLAG_OVERLAPPED));
#else
  return new_socket(dup(sock_of(fd)));
#endif
}

SEXP ffi_sock_close(SEXP fd) {
  return close_socket(sock_of(fd)) == 0 ? Rf_ScalarReal(0) : failure(SOCK_ERR);
}

SEXP ffi_sock_shutdown(SEXP fd, SEXP how) {
  return shutdown(sock_of(fd), Rf_asInteger(how)) == 0 ? Rf_ScalarReal(0) : failure(SOCK_ERR);
}

/* Options with an integer value. A NULL `value` reads the option. */
SEXP ffi_sock_option(SEXP fd, SEXP level, SEXP name, SEXP value) {
  int option = value == R_NilValue ? 0 : Rf_asInteger(value);
  socklen_t size = sizeof(option);
  int status = value == R_NilValue
                   ? getsockopt(sock_of(fd), Rf_asInteger(level), Rf_asInteger(name), (void*) &option, &size)
                   : setsockopt(sock_of(fd), Rf_asInteger(level), Rf_asInteger(name), (void*) &option, size);
  return status == 0 ? Rf_ScalarReal((double) option) : failure(SOCK_ERR);
}

SEXP ffi_sock_name(SEXP fd, SEXP peer) {
  struct sockaddr_storage address;
  socklen_t len = sizeof(address);
  memset(&address, 0, sizeof(address));
  int status = Rf_asLogical(peer) ? getpeername(sock_of(fd), (struct sockaddr*) &address, &len)
                                  : getsockname(sock_of(fd), (struct sockaddr*) &address, &len);
  return status == 0 ? show_address(&address) : failure(SOCK_ERR);
}

/* `events` has 1 for reading and 2 for writing. The result has the same bits,
 * and 4 for an error or a closed connection. */
SEXP ffi_sock_poll(SEXP fds, SEXP events, SEXP timeout) {
  int n = Rf_length(fds);
  struct pollfd* set = (struct pollfd*) R_alloc((size_t) (n > 0 ? n : 1), sizeof(struct pollfd));
  for (int i = 0; i < n; ++i) {
    int wanted = INTEGER(events)[i];
    set[i].fd = (sock_t) REAL(fds)[i];
    set[i].events = (short) (((wanted & 1) ? POLLIN : 0) | ((wanted & 2) ? POLLOUT : 0));
    set[i].revents = 0;
  }
  int found = wait_for(set, n, Rf_asReal(timeout));
  if (found < 0) return failure(-found);
  SEXP res = PROTECT(Rf_allocVector(INTSXP, n));
  for (int i = 0; i < n; ++i) {
    short got = set[i].revents;
    INTEGER(res)[i] = ((got & POLLIN) ? 1 : 0) | ((got & POLLOUT) ? 2 : 0) |
                      ((got & (POLLERR | POLLHUP | POLLNVAL)) ? 4 : 0);
  }
  UNPROTECT(1);
  return res;
}

/* A list of `list(family, type, proto, canonical name, address)`, or a code of getaddrinfo(). */
SEXP ffi_sock_resolve(SEXP host, SEXP port, SEXP family, SEXP type, SEXP proto, SEXP flags) {
  int code = start_sockets();
  if (code != 0) return Rf_ScalarInteger(code);
  struct addrinfo hints;
  struct addrinfo* found = NULL;
  memset(&hints, 0, sizeof(hints));
  hints.ai_family = Rf_asInteger(family);
  hints.ai_socktype = Rf_asInteger(type);
  hints.ai_protocol = Rf_asInteger(proto);
  hints.ai_flags = Rf_asInteger(flags);
  code = getaddrinfo(host == R_NilValue ? NULL : CHAR(STRING_ELT(host, 0)),
                     port == R_NilValue ? NULL : CHAR(STRING_ELT(port, 0)), &hints, &found);
  if (code != 0) return Rf_ScalarInteger(code);
  int n = 0;
  for (struct addrinfo* at = found; at != NULL; at = at->ai_next) n += at->ai_family == AF_INET || at->ai_family == AF_INET6;
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  int i = 0;
  for (struct addrinfo* at = found; at != NULL; at = at->ai_next) {
    if (at->ai_family != AF_INET && at->ai_family != AF_INET6) continue;
    struct sockaddr_storage address;
    memset(&address, 0, sizeof(address));
    memcpy(&address, at->ai_addr, (size_t) at->ai_addrlen);
    SEXP one = Rf_allocVector(VECSXP, 5);
    SET_VECTOR_ELT(res, i++, one);
    SET_VECTOR_ELT(one, 0, Rf_ScalarInteger(at->ai_family));
    SET_VECTOR_ELT(one, 1, Rf_ScalarInteger(at->ai_socktype));
    SET_VECTOR_ELT(one, 2, Rf_ScalarInteger(at->ai_protocol));
    SET_VECTOR_ELT(one, 3, Rf_mkString(at->ai_canonname == NULL ? "" : at->ai_canonname));
    SET_VECTOR_ELT(one, 4, show_address(&address));
  }
  freeaddrinfo(found);
  UNPROTECT(1);
  return res;
}

/* The names of the host and the service at an address, or an error code. */
SEXP ffi_sock_names(SEXP family, SEXP host, SEXP port, SEXP flags) {
  int code = start_sockets();
  if (code != 0) return Rf_ScalarInteger(code);
  struct sockaddr_storage address;
  socklen_t size;
  if (!make_address(Rf_asInteger(family), host, port, &address, &size)) return Rf_ScalarInteger(EAI_NONAME);
  char name[1025] = "", service[64] = "";
  code = getnameinfo((struct sockaddr*) &address, size, name, sizeof(name), service, sizeof(service), Rf_asInteger(flags));
  if (code != 0) return Rf_ScalarInteger(code);
  SEXP res = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(res, 0, Rf_mkChar(name));
  SET_STRING_ELT(res, 1, Rf_mkChar(service));
  UNPROTECT(1);
  return res;
}

SEXP ffi_sock_message(SEXP code, SEXP resolving) {
#ifdef _WIN32
  char text[512] = "";
  DWORD len = FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL,
                             (DWORD) Rf_asInteger(code), 0, text, sizeof(text), NULL);
  while (len > 0 && (text[len - 1] == '\n' || text[len - 1] == '\r' || text[len - 1] == '.')) text[--len] = '\0';
  return Rf_mkString(text);
#else
  return Rf_mkString(Rf_asLogical(resolving) ? gai_strerror(Rf_asInteger(code)) : strerror(Rf_asInteger(code)));
#endif
}

SEXP ffi_sock_hostname(void) {
  int code = start_sockets();
  if (code != 0) return failure(code);
  char name[256] = "";
  if (gethostname(name, sizeof(name) - 1) != 0) return failure(SOCK_ERR);
  return Rf_mkString(name);
}

/* The bytes of an address, or its text. */
SEXP ffi_sock_pton(SEXP family, SEXP text) {
  int v6 = Rf_asInteger(family) == AF_INET6;
  unsigned char bytes[16];
  if (start_sockets() != 0 || inet_pton(v6 ? AF_INET6 : AF_INET, CHAR(STRING_ELT(text, 0)), bytes) != 1) return R_NilValue;
  SEXP res = Rf_allocVector(RAWSXP, v6 ? 16 : 4);
  memcpy(RAW(res), bytes, v6 ? 16 : 4);
  return res;
}

SEXP ffi_sock_ntop(SEXP family, SEXP bytes) {
  char text[INET6_ADDRSTRLEN] = "";
  if (start_sockets() != 0) return R_NilValue;
  inet_ntop(Rf_asInteger(family) == AF_INET6 ? AF_INET6 : AF_INET, (void*) RAW(bytes), text, sizeof(text));
  return Rf_mkString(text);
}

typedef struct {
  const char* name;
  int value;
} constant;

static SEXP named_constants(const constant* all, int n) {
  SEXP res = PROTECT(Rf_allocVector(INTSXP, n));
  SEXP names = PROTECT(Rf_allocVector(STRSXP, n));
  for (int i = 0; i < n; ++i) {
    INTEGER(res)[i] = all[i].value;
    SET_STRING_ELT(names, i, Rf_mkChar(all[i].name));
  }
  Rf_setAttrib(res, R_NamesSymbol, names);
  UNPROTECT(2);
  return res;
}

#define ONE(name) {#name, name}
#ifdef _WIN32
/* Python reports the codes of Windows sockets under the usual names. */
#define NET(name) {#name, WSA##name}
#else
#define NET(name) {#name, name}
#endif

SEXP ffi_sock_constants(void) {
  static const constant all[] = {
      ONE(AF_UNSPEC), ONE(AF_INET), ONE(AF_INET6), ONE(SOCK_STREAM), ONE(SOCK_DGRAM), ONE(SOL_SOCKET),
      ONE(SO_KEEPALIVE), ONE(SO_REUSEADDR), ONE(SO_ERROR), ONE(SO_SNDBUF), ONE(SO_RCVBUF), ONE(SO_TYPE),
      ONE(SO_BROADCAST), ONE(SO_LINGER), ONE(SHUT_RD), ONE(SHUT_WR), ONE(SHUT_RDWR),
      ONE(AI_PASSIVE), ONE(AI_CANONNAME), ONE(AI_NUMERICHOST), ONE(NI_NAMEREQD), ONE(NI_NUMERICHOST), ONE(NI_NUMERICSERV), ONE(NI_NOFQDN), ONE(NI_DGRAM),
      ONE(MSG_PEEK), ONE(TCP_NODELAY), ONE(SOMAXCONN),
      ONE(EAI_AGAIN), ONE(EAI_FAIL), ONE(EAI_FAMILY), ONE(EAI_NONAME), ONE(EAI_SERVICE), ONE(EAI_SOCKTYPE),
      ONE(IPPROTO_IP), ONE(IPPROTO_TCP), ONE(IPPROTO_UDP), ONE(IPPROTO_IPV6), ONE(IPV6_V6ONLY),
#ifdef TCP_KEEPINTVL
      ONE(TCP_KEEPINTVL),
#endif
#ifdef TCP_KEEPCNT
      ONE(TCP_KEEPCNT),
#endif
#ifdef TCP_KEEPIDLE
      ONE(TCP_KEEPIDLE),
#endif
  };
  return named_constants(all, (int) (sizeof(all) / sizeof(all[0])));
}

SEXP ffi_errno_constants(void) {
  static const constant all[] = {
      ONE(EPERM), ONE(ENOENT), ONE(ESRCH), ONE(EINTR), ONE(EIO), ONE(EBADF), ONE(ECHILD), ONE(ENOMEM), ONE(EACCES),
      ONE(EEXIST), ONE(EXDEV), ONE(ENODEV), ONE(ENOTDIR), ONE(EISDIR), ONE(EINVAL), ONE(EMFILE), ONE(EFBIG),
      ONE(ENOSPC), ONE(ESPIPE), ONE(EROFS), ONE(EPIPE), ONE(EDOM), ONE(ERANGE), ONE(ENOTEMPTY), ONE(EAGAIN),
      ONE(ENOSYS), ONE(ENAMETOOLONG), ONE(EILSEQ), ONE(E2BIG), ONE(EFAULT), ONE(EBUSY),
      NET(EWOULDBLOCK), NET(EINPROGRESS), NET(EALREADY), NET(ENOTSOCK), NET(EDESTADDRREQ), NET(EMSGSIZE),
      NET(EPROTOTYPE), NET(ENOPROTOOPT), NET(EPROTONOSUPPORT), NET(EOPNOTSUPP), NET(EAFNOSUPPORT), NET(EADDRINUSE),
      NET(EADDRNOTAVAIL), NET(ENETDOWN), NET(ENETUNREACH), NET(ENETRESET), NET(ECONNABORTED), NET(ECONNRESET),
      NET(ENOBUFS), NET(EISCONN), NET(ENOTCONN), NET(ETIMEDOUT), NET(ECONNREFUSED), NET(ELOOP), NET(EHOSTDOWN),
      NET(EHOSTUNREACH),
  };
  return named_constants(all, (int) (sizeof(all) / sizeof(all[0])));
}
