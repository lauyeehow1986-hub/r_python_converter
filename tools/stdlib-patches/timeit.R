# Without `exec()` only functions can be timed, not statements in strings.
function(source) {
  source <- replace_between(source, "_globals = globals\n", "class Timer:", '
def _function(code, role):
    if callable(code):
        return code
    if not isinstance(code, str):
        raise ValueError(f"{role} is neither a string nor callable")
    if code.strip() in ("", "pass"):
        return lambda: None
    raise NotImplementedError(f"timeit: {role} must be a function, as pyrt cannot run Python code in strings")


')
  source <- replace_between(source, "        self.timer = timer\n        local_ns", "    def print_exc(self", '        self.timer = timer
        self.src = None
        setup = _function(setup, "setup")
        stmt = _function(stmt, "stmt")

        def inner(_it, _timer):
            setup()
            _t0 = _timer()
            for _i in _it:
                stmt()
            _t1 = _timer()
            return _t1 - _t0
        self.inner = inner

')
  # What `python -m timeit` runs.
  source <- replace_between(source, "def main(args=None", 'if __name__ == "__main__":')
  sub('if __name__ == "__main__":.*$', "", source)
}
