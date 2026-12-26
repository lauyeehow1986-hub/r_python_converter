# Stand-in for `pdb`. Packages can derive from `Pdb` and replace its methods.
# Debugging is refused. This code is not from CPython.
function(lib) {
  '
import cmd


def _refuse():
    raise NotImplementedError("pyrt does not support the Python debugger: use browser() of R")


class Pdb(cmd.Cmd):
    def __init__(self, completekey="tab", stdin=None, stdout=None, skip=None, nosigint=False, readrc=True,
                 mode=None, backend=None, colorize=False):
        cmd.Cmd.__init__(self, completekey, stdin, stdout)
        self.skip = skip
        self.nosigint = nosigint
        self.mode = mode

    def set_trace(self, frame=None, *, commands=None):
        _refuse()

    def run(self, cmd, globals=None, locals=None):
        _refuse()

    def runcall(self, func, /, *args, **kwds):
        _refuse()

    def interaction(self, frame, tb_or_exc):
        _refuse()


def set_trace(*, header=None, commands=None):
    _refuse()


def post_mortem(t=None):
    _refuse()


def pm():
    _refuse()


def run(statement, globals=None, locals=None):
    _refuse()


def runcall(*args, **kwds):
    _refuse()
'
}
