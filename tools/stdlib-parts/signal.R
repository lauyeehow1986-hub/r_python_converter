# `signal`, whose constants and functions CPython writes in C. R cannot call a
# Python function when the system sends a signal, only for `raise_signal()`.
function(lib) {
  '
import os
import sys
from enum import IntEnum as _IntEnum

if sys.platform == "win32":
    _numbers = {"SIGINT": 2, "SIGILL": 4, "SIGFPE": 8, "SIGSEGV": 11, "SIGTERM": 15, "SIGBREAK": 21, "SIGABRT": 22,
                "CTRL_C_EVENT": 0, "CTRL_BREAK_EVENT": 1}
    NSIG = 23
elif sys.platform == "darwin":
    _numbers = {"SIGHUP": 1, "SIGINT": 2, "SIGQUIT": 3, "SIGILL": 4, "SIGTRAP": 5, "SIGABRT": 6, "SIGEMT": 7,
                "SIGFPE": 8, "SIGKILL": 9, "SIGBUS": 10, "SIGSEGV": 11, "SIGSYS": 12, "SIGPIPE": 13, "SIGALRM": 14,
                "SIGTERM": 15, "SIGURG": 16, "SIGSTOP": 17, "SIGTSTP": 18, "SIGCONT": 19, "SIGCHLD": 20,
                "SIGTTIN": 21, "SIGTTOU": 22, "SIGIO": 23, "SIGXCPU": 24, "SIGXFSZ": 25, "SIGVTALRM": 26,
                "SIGPROF": 27, "SIGWINCH": 28, "SIGINFO": 29, "SIGUSR1": 30, "SIGUSR2": 31}
    NSIG = 32
else:
    _numbers = {"SIGHUP": 1, "SIGINT": 2, "SIGQUIT": 3, "SIGILL": 4, "SIGTRAP": 5, "SIGABRT": 6, "SIGBUS": 7,
                "SIGFPE": 8, "SIGKILL": 9, "SIGUSR1": 10, "SIGSEGV": 11, "SIGUSR2": 12, "SIGPIPE": 13,
                "SIGALRM": 14, "SIGTERM": 15, "SIGSTKFLT": 16, "SIGCHLD": 17, "SIGCONT": 18, "SIGSTOP": 19,
                "SIGTSTP": 20, "SIGTTIN": 21, "SIGTTOU": 22, "SIGURG": 23, "SIGXCPU": 24, "SIGXFSZ": 25,
                "SIGVTALRM": 26, "SIGPROF": 27, "SIGWINCH": 28, "SIGIO": 29, "SIGPWR": 30, "SIGSYS": 31,
                "SIGRTMIN": 34, "SIGRTMAX": 64}
    NSIG = 65

Signals = _IntEnum("Signals", _numbers, module=__name__)
globals().update(Signals.__members__)


class Handlers(_IntEnum):
    SIG_DFL = 0
    SIG_IGN = 1


SIG_DFL = Handlers.SIG_DFL
SIG_IGN = Handlers.SIG_IGN


def default_int_handler(signalnum, frame, /):
    raise KeyboardInterrupt


_handlers = {2: default_int_handler}
_wakeup_fd = -1


def _check(signalnum):
    signalnum = int(signalnum)
    if signalnum < 1 or signalnum >= NSIG:
        raise ValueError("signal number out of range")
    return signalnum


def signal(signalnum, handler, /):
    number = int(signalnum)
    if sys.platform == "win32" and number not in valid_signals():
        raise ValueError("invalid signal value")
    if handler != SIG_DFL and handler != SIG_IGN and not callable(handler):
        raise TypeError("signal handler must be signal.SIG_IGN, signal.SIG_DFL, or a callable object")
    number = _check(number)
    if sys.platform != "win32" and number in (Signals.SIGKILL, Signals.SIGSTOP):
        raise OSError(22, "Invalid argument")
    old = _handlers.get(number, SIG_DFL)
    _handlers[number] = handler
    return old


def getsignal(signalnum, /):
    return _handlers.get(_check(signalnum), SIG_DFL)


def valid_signals():
    return {value for name, value in Signals.__members__.items() if name.startswith("SIG")}


def raise_signal(signalnum, /):
    number = _check(signalnum)
    handler = _handlers.get(number, SIG_DFL)
    if handler == SIG_IGN:
        return
    if handler == SIG_DFL:
        raise NotImplementedError(f"pyrt does not end R for {Signals(number).name}")
    handler(number, None)


def strsignal(signalnum, /):
    return _descriptions.get(_check(signalnum))


_descriptions = {4: "Illegal instruction", 8: "Floating-point exception", 11: "Segmentation fault", 15: "Terminated",
                 2: "Interrupt", 22: "Aborted", 21: "Break"}
if sys.platform != "win32":
    _descriptions = {1: "Hangup", 2: "Interrupt", 3: "Quit", 4: "Illegal instruction", 6: "Aborted",
                     8: "Floating point exception", 9: "Killed", 11: "Segmentation fault", 13: "Broken pipe",
                     14: "Alarm clock", 15: "Terminated"}


def set_wakeup_fd(fd, /, *, warn_on_full_buffer=True):
    global _wakeup_fd
    old = _wakeup_fd
    _wakeup_fd = fd
    return old
'
}
