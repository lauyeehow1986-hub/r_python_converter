"""Writes the tables behind the `unicodedata` module of pyrt as text files.

Dev-only. Run through tools/unicode-data.R, which packs them into
packages/pyrt/R/sysdata.rda. The tables come from CPython's `unicodedata`.
"""
import os
import sys
import unicodedata as u

out = sys.argv[1]
ALL = [chr(i) for i in range(0x110000)]


def write(name, lines):
    with open(os.path.join(out, name + ".txt"), "w", encoding="utf-8", newline="\n") as f:
        f.writelines(line + "\n" for line in lines)


def runs(name, value):
    """The first code point of each run of characters with the same value."""
    lines, last = [], None
    for i, c in enumerate(ALL):
        v = str(value(c))
        if v != last:
            lines.append(f"{i}\t{v}")
            last = v
    write(name, lines)


def number(get):
    def value(c):
        v = get(c, None)
        return "" if v is None else repr(v)
    return value


runs("category", u.category)
runs("bidirectional", u.bidirectional)
runs("combining", u.combining)
runs("mirrored", u.mirrored)
runs("east_asian_width", u.east_asian_width)
runs("decimal", number(u.decimal))
runs("digit", number(u.digit))
runs("numeric", number(u.numeric))

# Names and decompositions that follow a rule are left to the R code.
is_hangul = lambda c: "\uac00" <= c <= "\ud7a3"
names, ideographs = [], []
for i, c in enumerate(ALL):
    name = u.name(c, "")
    if name == f"CJK UNIFIED IDEOGRAPH-{i:X}":
        if ideographs and ideographs[-1][1] == i - 1:
            ideographs[-1][1] = i
        else:
            ideographs.append([i, i])
    elif name and not is_hangul(c):
        names.append(f"{i}\t{name}")
write("names", names)
write("ideographs", [f"{a}\t{b}" for a, b in ideographs])
write("decomposition", [
    f"{i}\t{u.decomposition(c)}" for i, c in enumerate(ALL) if u.decomposition(c) and not is_hangul(c)
])

# Pairs that NFC joins.
pairs = []
for i, c in enumerate(ALL):
    parts = u.decomposition(c).split()
    if len(parts) == 2 and parts[0][0] != "<" and not is_hangul(c) and u.normalize("NFC", c) == c:
        pairs.append(f"{int(parts[0], 16)}\t{int(parts[1], 16)}\t{i}")
write("compositions", pairs)
write("version", [u.unidata_version])


# What the methods of `str` need beyond the properties above. A letter of
# `flags` stands for a test that holds for the character.
def flags(c):
    sigma_is_final = (c + "\u03a3").lower()[-1] == "\u03c2"
    return "".join(letter for letter, holds in [
        ("s", c.isspace()),
        ("u", c.isupper()),
        ("l", c.islower()),
        ("i", c.isidentifier()),
        ("c", ("a" + c).isidentifier()),
        # Before a final sigma: a cased letter, or a character to look past.
        ("k", sigma_is_final),
        ("x", not sigma_is_final and ("A" + c + "\u03a3").lower()[-1] == "\u03c2"),
    ] if holds)


SURROGATES = range(0xd800, 0xe000)
runs("flags", lambda c: "" if ord(c) in SURROGATES else flags(c))
for case in ("upper", "lower", "title", "casefold"):
    changed = [(i, getattr(c, case)()) for i, c in enumerate(ALL)]
    write(case, [f"{i}\t{' '.join(str(ord(d)) for d in t)}" for i, t in changed if t != ALL[i]])
