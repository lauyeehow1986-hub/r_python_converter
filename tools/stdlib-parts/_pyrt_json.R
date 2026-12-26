# The classes `JSONEncoder` and `JSONDecoder` of `json`, on top of the functions
# that are written in R.
function(lib) {
  source <- readLines(file.path(lib, "json", "encoder.py"), encoding = "UTF-8")
  encoder <- paste(
    "import json",
    "c_make_encoder = None",
    "INFINITY = float('inf')",
    "def encode_basestring_ascii(s): return json.dumps(s)",
    "def encode_basestring(s): return json.dumps(s, ensure_ascii=False)",
    take_definition(source, "JSONEncoder"), take_definition(source, "_make_iterencode"),
    sep = "\n"
  )
  # The function in R gives the whole text faster.
  encoder <- replace_once(
    encoder, "        chunks = self.iterencode(o, _one_shot=True)\n",
    paste0(
      "        if type(self).iterencode is JSONEncoder.iterencode:\n",
      "            return json.dumps(\n",
      "                o, skipkeys=self.skipkeys, ensure_ascii=self.ensure_ascii, check_circular=self.check_circular,\n",
      "                allow_nan=self.allow_nan, indent=self.indent, default=self.default, sort_keys=self.sort_keys,\n",
      "                separators=(self.item_separator, self.key_separator))\n",
      "        chunks = self.iterencode(o, _one_shot=True)\n"
    )
  )
  decoder <- "
class JSONDecoder(object):
    def __init__(self, *, object_hook=None, parse_float=None,
            parse_int=None, parse_constant=None, strict=True,
            object_pairs_hook=None):
        self.object_hook = object_hook
        self.parse_float = parse_float or float
        self.parse_int = parse_int or int
        self.parse_constant = parse_constant or {'-Infinity': -INFINITY, 'Infinity': INFINITY, 'NaN': float('nan')}.__getitem__
        self.strict = strict
        self.object_pairs_hook = object_pairs_hook

    def decode(self, s):
        return json._scan(s, None, self)

    def raw_decode(self, s, idx=0):
        if idx < 0:
            raise ValueError('idx cannot be negative')
        return json._scan(s, idx, self)
"
  paste(encoder, decoder, sep = "\n")
}
