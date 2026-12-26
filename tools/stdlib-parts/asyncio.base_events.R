# The event loop of `asyncio` without connections, servers and processes.
function(lib) {
  source <- readLines(file.path(lib, "asyncio", "base_events.py"), encoding = "UTF-8")
  loop <- strsplit(take_definition(source, "BaseEventLoop"), "\n", fixed = TRUE)[[1L]]
  starts <- grep("^    (async )?def ", loop)
  names <- sub("^    (async )?def (\\w+).*", "\\2", loop[starts])
  ends <- c(starts[-1L] - 1L, length(loop))
  left_out <- grep(
    "transport|_getaddrinfo|getaddrinfo|getnameinfo|sendfile|connect|start_tls|datagram|_ensure_resolved|create_server|pipe$|subprocess",
    names, value = TRUE
  )
  kept <- !(names %in% left_out) & names != "__del__"
  public <- names[!kept & !startsWith(names, "_")]
  is_async <- startsWith(loop[starts], "    async")
  refused <- vapply(public, function(name) sprintf(
    "    %sdef %s(self, *args, **kwargs):\n        raise NotImplementedError(\"pyrt does not support %s() of an event loop\")\n",
    if (is_async[match(name, names)]) "async " else "", name, name
  ), character(1))
  methods <- unlist(Map(function(from, to) loop[from:to], starts[kept], ends[kept]))
  paste0(
    "import collections\nimport collections.abc\nimport concurrent.futures\nimport heapq\nimport itertools\n",
    "import os\nimport threading\nimport time\nimport traceback\nimport sys\nimport warnings\nimport weakref\n",
    "from . import constants, coroutines, events, exceptions, futures, tasks, timeouts\nfrom .log import logger\n\n",
    "__all__ = 'BaseEventLoop',\n\n",
    paste(vapply(
      c("_MIN_SCHEDULED_TIMER_HANDLES", "_MIN_CANCELLED_TIMER_HANDLES_FRACTION", "MAXIMUM_SELECT_TIMEOUT",
        "_format_handle", "_run_until_complete_cb"),
      take_definition, character(1), source = source
    ), collapse = "\n\n"),
    "\n\n", paste(c(loop[1:(starts[[1L]] - 1L)], methods), collapse = "\n"), "\n\n",
    paste(refused, collapse = "\n"), "\n"
  )
}
