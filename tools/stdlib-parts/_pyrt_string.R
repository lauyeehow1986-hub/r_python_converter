# `Template`, `Formatter` and `capwords()` of `string`. The rest of the module is written in R.
function(lib) {
  source <- readLines(file.path(lib, "string", "__init__.py"), encoding = "UTF-8")
  first <- grep("^_sentinel_dict", source)
  stopifnot(length(first) == 1L)
  text <- paste(c(take_definition(source, "capwords"), source[first:length(source)]), collapse = "\n")
  text <- gsub("_string.formatter_parser", "_formatter_parser", text, fixed = TRUE)
  text <- gsub("_string.formatter_field_name_split", "_formatter_field_name_split", text, fixed = TRUE)
  # In CPython these two functions are written in C.
  paste0("
def _formatter_parser(text):
    pos = 0
    end = len(text)
    while pos < end:
        start = pos
        while pos < end and text[pos] not in '{}':
            pos += 1
        if pos == end:
            yield text[start:], None, None, None
            return
        brace = text[pos]
        literal = text[start:pos]
        pos += 1
        if pos < end and text[pos] == brace:
            pos += 1
            yield literal + brace, None, None, None
            continue
        if brace == '}' or pos == end:
            raise ValueError(f\"Single '{brace}' encountered in format string\")
        start = pos
        in_index = False
        while pos < end and (in_index or text[pos] not in '}:!'):
            if text[pos] == '{':
                raise ValueError(\"unexpected '{' in field name\")
            if text[pos] == '[':
                in_index = True
            elif text[pos] == ']':
                in_index = False
            pos += 1
        if pos == end:
            raise ValueError(\"expected '}' before end of string\")
        name = text[start:pos]
        conversion = None
        if text[pos] == '!':
            if pos + 1 == end:
                raise ValueError('end of string while looking for conversion specifier')
            conversion = text[pos + 1]
            pos += 2
            if pos == end:
                raise ValueError('unmatched \\'{\\' in format spec')
            if text[pos] not in ':}':
                raise ValueError(\"expected ':' after conversion specifier\")
        spec = ''
        if text[pos] == ':':
            pos += 1
            start = pos
            depth = 1
            while pos < end:
                if text[pos] == '{':
                    depth += 1
                elif text[pos] == '}':
                    depth -= 1
                    if depth == 0:
                        break
                pos += 1
            if pos == end:
                raise ValueError(\"unmatched '{' in format spec\")
            spec = text[start:pos]
        pos += 1
        yield literal, name, spec, conversion


def _formatter_field_name_split(name):
    def key(text):
        return int(text) if text.isdecimal() else text

    def rest(pos):
        while pos < len(name):
            if name[pos] == '.':
                start = pos = pos + 1
                while pos < len(name) and name[pos] not in '.[':
                    pos += 1
                if start == pos:
                    raise ValueError('Empty attribute in format string')
                yield True, name[start:pos]
            elif name[pos] == '[':
                start = pos + 1
                pos = name.find(']', start)
                if pos < 0:
                    raise ValueError(\"Missing ']' in format string\")
                if start == pos:
                    raise ValueError('Empty attribute in format string')
                yield False, key(name[start:pos])
                pos += 1
            else:
                raise ValueError(\"Only '.' or '[' may follow ']' in format field specifier\")

    pos = 0
    while pos < len(name) and name[pos] not in '.[':
        pos += 1
    return key(name[:pos]), rest(pos)


", text, "\n")
}
