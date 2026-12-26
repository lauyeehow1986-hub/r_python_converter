# `TracebackException` of `traceback`. The rest of the module is written in R.
# R does not keep the lines of Python code, so a stack never has frames. The
# heading of the traceback of a raised exception is there nonetheless.
function(lib) {
  source <- readLines(file.path(lib, "traceback.py"), encoding = "UTF-8")
  exception <- take_definition(source, "TracebackException")
  exception <- replace_between(
    exception, "        self.stack = StackSummary._extract", "        self._exc_type = exc_type if",
    "        self.stack = StackSummary()\n        self._raised = getattr(exc_value, '.raised', False)\n\n"
  )
  # Suggestions and the marked line of a syntax error need the code.
  exception <- replace_between(
    exception, "        if exc_type and issubclass(exc_type, SyntaxError):",
    "        if lookup_lines:\n            self._load_lines()\n", ""
  )
  exception <- replace_once(exception, "        if lookup_lines:\n            self._load_lines()\n", "")
  exception <- replace_between(exception, "    def _load_lines(self):", "    def __eq__(self, other):")
  exception <- replace_between(exception, "    def _find_keyword_typos(self):", "    def format(self,")
  exception <- replace_once(
    exception, "                if exc.stack:\n                    yield from _ctx.emit('Traceback",
    "                if exc._raised:\n                    yield from _ctx.emit('Traceback"
  )
  exception <- replace_once(
    exception, "                if exc.stack:\n                    yield from _ctx.emit(\n",
    "                if exc._raised:\n                    yield from _ctx.emit(\n"
  )
  # The methods of a list make no frames either.
  paste0(
    "import collections.abc\nimport sys\nimport textwrap\nimport warnings\n\n",
    "_cause_message = (\n    \"\\nThe above exception was the direct cause \"\n    \"of the following exception:\\n\\n\")\n\n",
    "_context_message = (\n    \"\\nDuring handling of the above exception, \"\n    \"another exception occurred:\\n\\n\")\n\n\n",
    "class StackSummary(list):\n    @classmethod\n",
    "    def extract(klass, frame_gen, *, limit=None, lookup_lines=True, capture_locals=False):\n",
    "        return klass()\n\n    @classmethod\n    def from_list(klass, a_list):\n        return klass(a_list)\n\n",
    "    def format(self, **kwargs):\n        return []\n\n\n",
    "def walk_stack(f):\n    return iter(())\n\n\ndef walk_tb(tb):\n    return iter(())\n\n\n",
    take_definition(source, "_safe_string"), "\n\n",
    "def _format_final_exc_line(etype, value, *, insert_final_newline=True, colorize=False):\n",
    "    valuestr = _safe_string(value, 'exception')\n    end_char = \"\\n\" if insert_final_newline else \"\"\n",
    "    if value is None or not valuestr:\n        return f\"{etype}{end_char}\"\n",
    "    return f\"{etype}: {valuestr}{end_char}\"\n\n\n",
    take_definition(source, "_ExceptionPrintContext"), "\n\n", exception, "\n"
  )
}
