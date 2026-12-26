# The event loops that `asyncio` creates. Nothing wakes them but time and the
# threads of `threads.R` in pyrt.
function(lib) {
  '
import sys
import _thread
from . import base_events, events


class _Selector:
    def __init__(self, loop):
        self._loop = loop

    def select(self, timeout=None):
        _thread._wait_for(lambda: bool(self._loop._ready), timeout)
        return []


class BaseSelectorEventLoop(base_events.BaseEventLoop):
    def __init__(self, selector=None):
        super().__init__()
        self._selector = _Selector(self)

    def _write_to_self(self):
        pass

    def _process_events(self, event_list):
        pass

    def close(self):
        if self.is_running():
            raise RuntimeError("Cannot close a running event loop")
        super().close()

    def add_signal_handler(self, sig, callback, *args):
        raise NotImplementedError

    def remove_signal_handler(self, sig):
        raise NotImplementedError


class _WindowsSelectorEventLoop(BaseSelectorEventLoop):
    pass


class _UnixSelectorEventLoop(BaseSelectorEventLoop):
    pass


class ProactorEventLoop(BaseSelectorEventLoop):
    pass


if sys.platform == "win32":
    SelectorEventLoop = _WindowsSelectorEventLoop
    EventLoop = ProactorEventLoop
else:
    SelectorEventLoop = _UnixSelectorEventLoop
    EventLoop = SelectorEventLoop


class _DefaultEventLoopPolicy(events._BaseDefaultEventLoopPolicy):
    _loop_factory = EventLoop


class _WindowsSelectorEventLoopPolicy(events._BaseDefaultEventLoopPolicy):
    _loop_factory = SelectorEventLoop


class _WindowsProactorEventLoopPolicy(events._BaseDefaultEventLoopPolicy):
    _loop_factory = ProactorEventLoop
'
}
