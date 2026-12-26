# A worker without work ends, since the code that adds more can then run. The next
# task starts a new one.
function(source) {
  source <- replace_between(
    source, "                # attempt to increment idle count if queue is empty", "\n            if work_item is not None:",
    paste0(
      "                executor = executor_reference()\n",
      "                if executor is not None:\n",
      "                    executor._threads.discard(threading.current_thread())\n",
      "                return\n"
    )
  )
  source <- replace_between(source, "        # if idle threads are available, don't spin new threads", "        # When the executor gets lost")
  # `concurrent.futures._base` does not record docstrings.
  source <- replace_once(source, "    submit.__doc__ = _base.Executor.submit.__doc__\n", "")
  source <- replace_once(source, "    shutdown.__doc__ = _base.Executor.shutdown.__doc__", "")
  replace_once(source, "            for t in self._threads:\n", "            for t in list(self._threads):\n")
}
