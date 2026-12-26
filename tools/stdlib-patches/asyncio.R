# Star imports name what they import, as the modules do not exist in pyrt when
# this converts them for the first time.
function(source) {
  star <- "from .%s import *\n"
  for (name in regmatches(source, gregexpr("(?<=from [.])\\w+(?= import [*]\n)", source, perl = TRUE))[[1L]]) {
    if (endsWith(name, "x_events") || endsWith(name, "windows_events")) next
    text <- paste(c("", readLines(file.path(lib, "asyncio", paste0(name, ".py")), encoding = "UTF-8")), collapse = "\n")
    listed <- regmatches(text, regexpr("(?s)\n__all__ = .*?\n\n", text, perl = TRUE))
    exported <- setdiff(gsub("['\"]", "", regmatches(listed, gregexpr("['\"]\\w+['\"]", listed))[[1L]]), "Server")
    source <- replace_once(
      source, sprintf(star, name),
      sprintf("from . import %s\nfrom .%s import %s\n", name, name, paste(exported, collapse = ", "))
    )
  }
  source <- replace_between(source, "if sys.platform == 'win32':  # pragma: no cover", "def __getattr__(name: str):", paste0(
    "from . import selector_events\n",
    "from .selector_events import SelectorEventLoop, EventLoop\n",
    "__all__ += ('SelectorEventLoop', 'EventLoop')\n",
    "if sys.platform == 'win32':\n",
    "    from .selector_events import ProactorEventLoop\n",
    "    __all__ += ('ProactorEventLoop',)\n\n"
  ))
  gsub("(windows|unix)_events[.]_", "selector_events._", source)
}
