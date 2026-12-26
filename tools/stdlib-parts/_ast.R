# `_ast`, which is written in C in CPython: the classes of the nodes of a syntax tree.
function(lib) {
  # Class, base class and fields. `*` marks a list, `?` a field that can be None and `!` a context, which is `Load()`
  # by default.
  nodes <- "
alias AST name asname?
arg AST arg annotation? type_comment?
arguments AST posonlyargs* args* vararg? kwonlyargs* kw_defaults* kwarg? defaults*
boolop AST
cmpop AST
comprehension AST target iter ifs* is_async
excepthandler AST
expr AST
expr_context AST
keyword AST arg? value
match_case AST pattern guard? body*
mod AST
operator AST
pattern AST
stmt AST
type_ignore AST
type_param AST
unaryop AST
withitem AST context_expr optional_vars?
Add operator
And boolop
AnnAssign stmt target annotation value? simple
Assert stmt test msg?
Assign stmt targets* value type_comment?
AsyncFor stmt target iter body* orelse* type_comment?
AsyncFunctionDef stmt name args body* decorator_list* returns? type_comment? type_params*
AsyncWith stmt items* body* type_comment?
Attribute expr value attr ctx!
AugAssign stmt target op value
Await expr value
BinOp expr left op right
BitAnd operator
BitOr operator
BitXor operator
BoolOp expr op values*
Break stmt
Call expr func args* keywords*
ClassDef stmt name bases* keywords* body* decorator_list* type_params*
Compare expr left ops* comparators*
Constant expr value kind?
Continue stmt
Del expr_context
Delete stmt targets*
Dict expr keys* values*
DictComp expr key value generators*
Div operator
Eq cmpop
ExceptHandler excepthandler type? name? body*
Expr stmt value
Expression mod body
FloorDiv operator
For stmt target iter body* orelse* type_comment?
FormattedValue expr value conversion format_spec?
FunctionDef stmt name args body* decorator_list* returns? type_comment? type_params*
FunctionType mod argtypes* returns
GeneratorExp expr elt generators*
Global stmt names*
Gt cmpop
GtE cmpop
If stmt test body* orelse*
IfExp expr test body orelse
Import stmt names*
ImportFrom stmt module? names* level?
In cmpop
Interactive mod body*
Interpolation expr value str conversion format_spec?
Invert unaryop
Is cmpop
IsNot cmpop
JoinedStr expr values*
LShift operator
Lambda expr args body
List expr elts* ctx!
ListComp expr elt generators*
Load expr_context
Lt cmpop
LtE cmpop
MatMult operator
Match stmt subject cases*
MatchAs pattern pattern? name?
MatchClass pattern cls patterns* kwd_attrs* kwd_patterns*
MatchMapping pattern keys* patterns* rest?
MatchOr pattern patterns*
MatchSequence pattern patterns*
MatchSingleton pattern value
MatchStar pattern name?
MatchValue pattern value
Mod operator
Module mod body* type_ignores*
Mult operator
Name expr id ctx!
NamedExpr expr target value
Nonlocal stmt names*
Not unaryop
NotEq cmpop
NotIn cmpop
Or boolop
ParamSpec type_param name default_value?
Pass stmt
Pow operator
RShift operator
Raise stmt exc? cause?
Return stmt value?
Set expr elts*
SetComp expr elt generators*
Slice expr lower? upper? step?
Starred expr value ctx!
Store expr_context
Sub operator
Subscript expr value slice ctx!
TemplateStr expr values*
Try stmt body* handlers* orelse* finalbody*
TryStar stmt body* handlers* orelse* finalbody*
Tuple expr elts* ctx!
TypeAlias stmt name type_params* value
TypeIgnore type_ignore lineno tag
TypeVar type_param name bound? default_value?
TypeVarTuple type_param name default_value?
UAdd unaryop
USub unaryop
UnaryOp expr op operand
While stmt test body* orelse*
With stmt items* body* type_comment?
Yield expr value?
YieldFrom expr value
"
  # Kinds of nodes that have a position.
  with_position <- c("alias", "arg", "excepthandler", "expr", "keyword", "pattern", "stmt", "type_param")
  rows <- strsplit(strsplit(trimws(nodes), "\n", fixed = TRUE)[[1L]], " ", fixed = TRUE)
  text <- function(x) paste0("(", paste(sprintf("'%s', ", x), collapse = ""), ")")
  classes <- vapply(rows, function(row) {
    marked <- row[-(1:2)]
    fields <- sub("[*?!]$", "", marked)
    kind <- function(mark) fields[endsWith(marked, mark)]
    lines <- c(
      sprintf("class %s(%s):", row[[1L]], row[[2L]]),
      sprintf("    _fields = __match_args__ = %s", text(fields)),
      sprintf("    _field_types = {%s}", paste(c(
        sprintf("'%s': list[object]", kind("*")), sprintf("'%s': expr_context", kind("!"))
      ), collapse = ", ")),
      if (row[[1L]] %in% with_position) {
        c("    _attributes = ('lineno', 'col_offset', 'end_lineno', 'end_col_offset')", if (row[[1L]] != "pattern") "    end_lineno = end_col_offset = None")
      },
      sprintf("    %s = None", kind("?"))
    )
    paste(lines, collapse = "\n")
  }, character(1))
  base <- '
import warnings

PyCF_ONLY_AST = 1024
PyCF_TYPE_COMMENTS = 4096
PyCF_ALLOW_TOP_LEVEL_AWAIT = 8192
PyCF_OPTIMIZED_AST = 33792

class AST:
    _fields = ()
    _attributes = ()
    _field_types = {}
    __match_args__ = ()

    def __init__(self, *args, **kwargs):
        cls = type(self)
        name = cls.__name__
        fields = self._fields
        if len(args) > len(fields):
            raise TypeError(f"{name} constructor takes at most {len(fields)} positional argument{\'\' if len(fields) == 1 else \'s\'}")
        for field, value in zip(fields, args):
            setattr(self, field, value)
        given = fields[:len(args)]
        for key, value in kwargs.items():
            if key in given:
                raise TypeError(f"{name} got multiple values for argument {key!r}")
            if key not in fields and key not in self._attributes:
                warnings.warn(
                    f"{name}.__init__ got an unexpected keyword argument {key!r}. "
                    "Support for arbitrary keyword arguments is deprecated and will be removed in Python 3.15.",
                    DeprecationWarning, stacklevel=2)
            setattr(self, key, value)
        for field in fields[len(args):]:
            if field in kwargs or hasattr(cls, field):
                continue
            kind = cls._field_types.get(field)
            if kind is None:
                warnings.warn(
                    f"{name}.__init__ missing 1 required positional argument: {field!r}. "
                    "This will become an error in Python 3.15.", DeprecationWarning, stacklevel=2)
            else:
                setattr(self, field, Load() if kind is expr_context else [])

    def __repr__(self):
        return _shown(self, 3)

    def __reduce__(self):
        return _made, (type(self), self.__dict__.copy())

def _shown(value, depth):
    if isinstance(value, list):
        if len(value) > 2:
            return f"[{_shown(value[0], depth)}, ..., {_shown(value[-1], depth)}]"
        return "[" + ", ".join(_shown(item, depth) for item in value) + "]"
    if not isinstance(value, AST):
        return repr(value)
    if depth == 0:
        return f"{type(value).__name__}(...)"
    fields = ", ".join(f"{name}={_shown(getattr(value, name), depth - 1)}" for name in value._fields)
    return f"{type(value).__name__}({fields})"

def _made(cls, fields):
    node = cls.__new__(cls)
    node.__dict__.update(fields)
    return node

'
  paste0(base, paste(classes, collapse = "\n\n"), "\n")
}
