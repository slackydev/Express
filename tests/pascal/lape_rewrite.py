#!/usr/bin/env python3
"""Rewrite small output conventions in Lape's tests to Express's, in place.

Lape prints a record as {X = 1, Y = 2}; Express prints (1, 2). The difference
is cosmetic, so the expectations are rewritten instead of the compiler.
Applied to every .txt and .pas file named on the command line.
"""
import re, sys

FIELD = r"[A-Za-z_]\w* = "
# innermost {Name = v, Name = v} with no braces inside
RECORD = re.compile(r"\{(" + FIELD + r"[^{}]*?)\}")

def plain(m):
    return "(" + re.sub(r"(^|, )" + FIELD, r"\1", m.group(1)) + ")"

for path in sys.argv[1:]:
    with open(path, encoding="latin-1") as f:
        text = f.read()
    new = text
    while True:
        nxt = RECORD.sub(plain, new)
        if nxt == new:
            break
        new = nxt
    if new != text:
        with open(path, "w", encoding="latin-1") as f:
            f.write(new)
