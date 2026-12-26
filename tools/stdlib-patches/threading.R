# A thread that has been started does not run at once: see `threads.R` in pyrt.
function(source) {
  source <- replace_between(
    source, "            if _sys.flags.thread_inherit_context:", "        try:\n            # Start joinable thread",
    "            self._context = _contextvars.Context()\n\n"
  )
  source <- replace_once(source, "        self._started.wait()  # Will set ident and native_id\n", paste0(
    "        self._ident = self._native_id = self._os_thread_handle.ident\n",
    "        self._started.set()\n",
    "        with _active_limbo_lock:\n",
    "            _active[self._ident] = self\n",
    "            del _limbo[self]\n"
  ))
  source <- replace_between(source, "            self._set_ident()\n            if _HAVE_THREAD_NATIVE_ID:", "            if _trace_hook:")
  paste0(source, "\nimport atexit as _atexit\n_atexit.register(_shutdown)\n")
}
