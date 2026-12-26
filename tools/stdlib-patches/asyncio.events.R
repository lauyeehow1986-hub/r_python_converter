function(source) {
  # R has no frames of Python code.
  source <- replace_once(source, "sys._getframe(1)", "None")
  source <- replace_between(
    source, "            if sys.platform == 'win32':\n", "            _event_loop_policy = _Default",
    "            from .selector_events import _DefaultEventLoopPolicy\n"
  )
  replace_between(paste0(source, "\n# end"), "if hasattr(os, 'fork'):", "# end")
}
