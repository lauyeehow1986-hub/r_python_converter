# CPython starts programs and connects pipes with other functions on Windows than
# elsewhere, and both need C code. Here `_pyrt_process` does this for all systems,
# and `Popen` uses descriptors everywhere.
function(source) {
  source <- replace_between(source, "try:\n    import fcntl\n", "\n__all__ = [", "import _pyrt_process\n\n")
  source <- replace_between(source, "try:\n    import msvcrt\n", "if _mswindows:\n    import _winapi", "_mswindows = sys.platform == \"win32\"\n\n")
  source <- replace_between(
    source, "    import _winapi\n    from _winapi import", "    __all__.extend(",
    "    CREATE_NEW_CONSOLE = 0x00000010
    CREATE_NEW_PROCESS_GROUP = 0x00000200
    STD_INPUT_HANDLE = 0xFFFFFFF6
    STD_OUTPUT_HANDLE = 0xFFFFFFF5
    STD_ERROR_HANDLE = 0xFFFFFFF4
    SW_HIDE = 0
    STARTF_USESHOWWINDOW = 0x00000001
    STARTF_USESTDHANDLES = 0x00000100
    STARTF_FORCEONFEEDBACK = 0x00000040
    STARTF_FORCEOFFFEEDBACK = 0x00000080
    ABOVE_NORMAL_PRIORITY_CLASS = 0x00008000
    BELOW_NORMAL_PRIORITY_CLASS = 0x00004000
    HIGH_PRIORITY_CLASS = 0x00000080
    IDLE_PRIORITY_CLASS = 0x00000040
    NORMAL_PRIORITY_CLASS = 0x00000020
    REALTIME_PRIORITY_CLASS = 0x00000100
    CREATE_NO_WINDOW = 0x08000000
    DETACHED_PROCESS = 0x00000008
    CREATE_DEFAULT_ERROR_MODE = 0x04000000
    CREATE_BREAKAWAY_FROM_JOB = 0x01000000

"
  )
  source <- replace_between(source, "else:\n    if _can_fork_exec:", "# Exception classes used by this module.", "\n")
  source <- replace_between(source, "\n    class Handle(int):", "PIPE = -1\n", "\n")
  source <- replace_between(source, "# XXX This function is only used by multiprocessing", "def _text_encoding():")
  source <- replace_between(source, "def _use_posix_spawn():", "class Popen:")
  source <- replace_between(
    source, "        if not _can_fork_exec:", "        self._input = None\n",
    "        for name, value in ((\"preexec_fn\", preexec_fn), (\"pass_fds\", pass_fds), (\"user\", user), (\"group\", group),
                            (\"extra_groups\", extra_groups)):
            if value and not (_mswindows and name == \"preexec_fn\"):
                raise NotImplementedError(f\"pyrt does not support subprocess with '{name}'\")
"
  )
  source <- replace_between(source, "            if pass_fds and not close_fds:", "            if startupinfo is not None:")
  source <- replace_between(source, "        gid = None\n", "        # Input and output objects.")
  source <- replace_between(source, "        if _mswindows:\n            if p2cwrite != -1:", "        try:\n            if p2cwrite != -1:")
  source <- replace_between(
    source, "            self._execute_child(args, executable, preexec_fn", "        except:\n            # Cleanup",
    "            self._execute_child(args, executable, cwd, env, startupinfo, creationflags, shell,
                                (p2cread, c2pwrite, errwrite), umask, start_new_session, process_group)
            self._close_pipe_fds(p2cread, p2cwrite, c2pread, c2pwrite, errread, errwrite)
"
  )
  source <- replace_between(source, "                if hasattr(self, '_devnull'):\n                    to_close", "                for fd in to_close:")
  source <- replace_once(
    source, "                        if _mswindows and isinstance(fd, Handle):
                            fd.Close()
                        else:
                            os.close(fd)
                    except OSError:
                        pass

            raise", "                        os.close(fd)
                    except OSError:
                        pass

            raise"
  )
  source <- replace_between(source, "    def _get_devnull(self):", "    def _stdin_write(self, input):")
  source <- replace_between(source, "    def __del__(self, _maxsize", "    def _stdin_write(self, input):")
  source <- replace_between(source, "        # self._devnull is not always defined.", "        # Prevent a double close",
    "        for fd, own in ((p2cread, p2cwrite), (c2pwrite, c2pread), (errwrite, errread)):
            if fd != -1 and own != -1:
                os.close(fd)

"
  )
  source <- replace_between(paste0(source, "\n# end"), "    @contextlib.contextmanager\n    def _on_error_fd_closer", "# end", '
    def _get_handles(self, stdin, stdout, stderr):
        p2cread, p2cwrite = -1, -1
        c2pread, c2pwrite = -1, -1
        errread, errwrite = -1, -1

        def given(stream):
            if stream is None:
                return -1
            return stream if isinstance(stream, int) else stream.fileno()

        if stdin == PIPE:
            p2cread, p2cwrite = os.pipe()
        else:
            p2cread = given(stdin)
        if stdout == PIPE:
            c2pread, c2pwrite = os.pipe()
        else:
            c2pwrite = given(stdout)
        if stderr == PIPE:
            errread, errwrite = os.pipe()
        elif stderr == STDOUT:
            errwrite = c2pwrite if c2pwrite != -1 else 1
        else:
            errwrite = given(stderr)
        return p2cread, p2cwrite, c2pread, c2pwrite, errread, errwrite

    def _execute_child(self, args, executable, cwd, env, startupinfo, creationflags, shell, streams, umask,
                       start_new_session, process_group):
        is_path = isinstance(args, os.PathLike)
        if is_path and shell:
            raise TypeError("path-like args is not allowed when shell is true")
        if _mswindows:
            self._execute_windows(args, executable, cwd, env, startupinfo, creationflags, shell, streams)
            return

        args = [args] if is_path or isinstance(args, (str, bytes)) else list(args)
        if shell:
            args = ["/bin/sh", "-c"] + args
            if executable:
                args[0] = executable
        if executable is None:
            executable = args[0]
        if env is not None:
            env_list = []
            for k, v in env.items():
                k = os.fsencode(k)
                if b"=" in k:
                    raise ValueError("illegal environment variable name")
                env_list.append(k + b"=" + os.fsencode(v))
        else:
            env_list = None
        executable = os.fsencode(executable)
        if os.path.dirname(executable):
            executable_list = [executable]
        else:
            path = os.environ if env is None else env
            path = path.get("PATH", os.defpath)
            executable_list = [os.path.join(os.fsencode(folder), executable) for folder in path.split(os.pathsep)]
        started = _pyrt_process.start(executable_list, [os.fsencode(arg) for arg in args],
                                      None if cwd is None else os.fsencode(cwd), env_list, streams, None, 0,
                                      start_new_session, process_group, umask)
        if started[0] is None:
            _, code, message, in_folder = started
            raise OSError(code, message, cwd if in_folder else os.fsdecode(executable))
        self._handle, self.pid = started
        self._child_created = True

    def _execute_windows(self, args, executable, cwd, env, startupinfo, creationflags, shell, streams):
        if isinstance(args, bytes):
            if shell:
                raise TypeError("bytes args is not allowed on Windows")
            args = list2cmdline([args])
        elif isinstance(args, os.PathLike):
            args = list2cmdline([args])
        elif not isinstance(args, str):
            args = list2cmdline(args)
        if executable is not None:
            executable = os.fsdecode(executable)
        show = None
        if startupinfo is not None:
            if any(handle is not None for handle in (startupinfo.hStdInput, startupinfo.hStdOutput, startupinfo.hStdError)):
                raise NotImplementedError("pyrt does not support handles in STARTUPINFO")
            if startupinfo.dwFlags & STARTF_USESHOWWINDOW:
                show = startupinfo.wShowWindow
        if shell:
            show = SW_HIDE
            if not executable:
                comspec = os.environ.get("ComSpec")
                if not comspec:
                    comspec = os.path.join(os.environ.get("SystemRoot", ""), "System32", "cmd.exe")
                    if not os.path.isabs(comspec):
                        raise FileNotFoundError("shell not found: neither %ComSpec% nor %SystemRoot% is set")
                if os.path.isabs(comspec):
                    executable = comspec
            else:
                comspec = executable
            args = \'{} /c "{}"\'.format(comspec, args)
        env_list = None
        if env is not None:
            env_list = []
            for k, v in env.items():
                if not isinstance(k, str) or not isinstance(v, str):
                    raise TypeError("environment can only contain strings")
                if not k or "=" in k[1:]:
                    raise ValueError("illegal environment variable name")
                env_list.append(f"{k}={v}")
        self._handle, self.pid = _pyrt_process.start(executable, args, None if cwd is None else os.fsdecode(cwd), env_list,
                                                     streams, show, creationflags, False, -1, -1)
        self._child_created = True

    def _internal_poll(self):
        if self.returncode is None:
            self.returncode = _pyrt_process.poll(self._handle)
        return self.returncode

    def _wait(self, timeout):
        endtime = None if timeout is None else _time() + timeout
        delay = 1
        while self._internal_poll() is None:
            if endtime is not None and _time() >= endtime:
                raise TimeoutExpired(self.args, timeout)
            _pyrt_process.pause(delay)
            delay = min(delay * 2, 10)
        return self.returncode

    def _communicate(self, input, endtime, orig_timeout):
        if self.stdin and not self._communication_started:
            if input and self.text_mode:
                input = input.replace("\\n", os.linesep).encode(self.stdin.encoding, self.stdin.errors)
            self._input = input
            self._input_offset = 0
            if not input:
                self._stdin_write(None)
        if not self._communication_started:
            self._output = {}
            for name in ("stdout", "stderr"):
                if getattr(self, name):
                    self._output[name] = []

        delay = 1
        while True:
            moved = False
            waits = False
            if self.stdin and not self.stdin.closed:
                waits = True
                try:
                    count = _pyrt_process.write(self.stdin.fileno(), self._input, self._input_offset)
                except OSError as exc:
                    # The program closed its input.
                    if exc.errno not in (errno.EPIPE, errno.EINVAL):
                        raise
                    count = len(self._input)
                if count is not None:
                    moved = True
                    self._input_offset += count
                    if self._input_offset >= len(self._input):
                        self.stdin.close()
            for name, chunks in self._output.items():
                stream = getattr(self, name)
                if stream.closed:
                    continue
                waits = True
                data = _pyrt_process.read(stream.fileno())
                if data is None:
                    continue
                moved = True
                if data:
                    chunks.append(data)
                else:
                    stream.close()
            if not waits:
                break
            if moved:
                delay = 1
            if endtime is not None and _time() > endtime:
                # Partial output is only known on some systems.
                output, errors = (None if _mswindows or not self._output.get(name) else b"".join(self._output[name])
                                  for name in ("stdout", "stderr"))
                raise TimeoutExpired(self.args, orig_timeout, output=output, stderr=errors)
            if not moved:
                _pyrt_process.pause(delay)
                delay = min(delay * 2, 10)

        def result(name):
            if name not in self._output:
                return None
            data = b"".join(self._output[name])
            if self.text_mode:
                stream = getattr(self, name)
                data = self._translate_newlines(data, stream.encoding, stream.errors)
            return data

        return result("stdout"), result("stderr")

    def send_signal(self, sig):
        self.poll()
        if self.returncode is not None:
            return
        if _mswindows and sig not in (signal.SIGTERM, signal.CTRL_C_EVENT, signal.CTRL_BREAK_EVENT):
            raise ValueError("Unsupported signal: {}".format(sig))
        _pyrt_process.signal(self._handle, int(sig))

    def terminate(self):
        self.send_signal(signal.SIGTERM)

    def kill(self):
        self.send_signal(signal.SIGTERM if _mswindows else signal.SIGKILL)
')
  sub("# end$", "", source)
}
