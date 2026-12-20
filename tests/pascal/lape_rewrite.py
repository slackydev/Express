#!/usr/bin/env python3
"""Rewrite small output conventions in Lape's tests to Express's, in place.

Lape prints a record as {X = 1, Y = 2}; Express prints (1, 2). The difference
is cosmetic, so the expectations are rewritten instead of the compiler.
Applied to every .txt and .pas file named on the command line.

PER_FILE holds exact text swaps for single tests whose only blocker is a Lape
quirk we do not copy, such as 1-based string indexing.
"""
import re, sys

FIELD = r"[A-Za-z_]\w* = "
# innermost {Name = v, Name = v} with no braces inside
RECORD = re.compile(r"\{(" + FIELD + r"[^{}]*?)\}")

PER_FILE = {
    # strings are 0-based here
    "Algorithms_Death-Star.pas": [
        ("cShades[ClampInt(intensity+1, 1, Length(cShades))]",
         "cShades[ClampInt(intensity, 0, Length(cShades)-1)]"),
    ],
    "System_Delete.pas": [
        ("Delete(a, 3);", "Delete(a, 2);"),
        ("Delete(b, 3);", "Delete(b, 2);"),
        ("Delete(c, 3, 2);", "Delete(c, 2, 2);"),
    ],
    "Algorithms_SHA256.pas": [("Pointer(@Data[1])", "Pointer(@Data[0])")],
    # 0-based strings, and `/` on two integers divides as integers (Oxygene)
    "Algorithms_Fasta-Redux.pas": [
        ("Copy(alu, 1, width - 1)", "Copy(alu, 0, width - 1)"),
        ("  here := 1;", "  here := 0;"),
        ("if here > length( alu ) then", "if here >= length( alu ) then"),
        ("codes[i+1]", "codes[i]"),
        ("@line[1]", "@line[0]"),
        ("@line[size]", "@line[size-1]"),
        ("limit * seed * (1 / IM)", "limit * seed * (1.0 / IM)"),
    ],
}

# a Pascal string literal; in a .pas file only these are rewritten, so a
# comment such as {j = j - k ; } stays a comment
STRING = re.compile(r"'(?:[^']|'')*'")

def plain(m):
    return "(" + re.sub(r"(^|, )" + FIELD, r"\1", m.group(1)) + ")"

def records(text):
    while True:
        nxt = RECORD.sub(plain, text)
        if nxt == text:
            return text
        text = nxt

for path in sys.argv[1:]:
    with open(path, encoding="latin-1") as f:
        text = f.read()
    if path.endswith(".pas"):
        new = STRING.sub(lambda m: records(m.group(0)), text)
    else:
        new = records(text)
    for old, rep in PER_FILE.get(path.replace("\\", "/").rsplit("/", 1)[-1], []):
        new = new.replace(old, rep)
    if new != text:
        with open(path, "w", encoding="latin-1") as f:
            f.write(new)
