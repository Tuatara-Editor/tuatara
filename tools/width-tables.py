#!/usr/bin/env python3
# tools/width-tables.py --- Print the tables of character widths in src/display/width.lisp.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""Print *WIDE-RANGES* and *EMOJI-VARIATION-BASES* of src/display/width.lisp as
Lisp lists, made from two files of the Unicode Character Database.

Usage: python3 -I tools/width-tables.py [EastAsianWidth.txt emoji-variation-sequences.txt]

Without the files, those of the distribution's package of the database are
read (unicode-ucd on Fedora), whose version the first line of each names. Put
what is printed in place of the lists in width.lisp, and the version in the
comment above them."""
import sys

UCD = "/usr/share/unicode/ucd/"
REGIONAL_INDICATORS = range(0x1F1E6, 0x1F200)


def fields(path):
    """The fields of each line of the database's file at PATH, comments left out."""
    with open(path, encoding="utf-8") as f:
        for line in f:
            line = line.split("#")[0].strip()
            if line:
                yield [field.strip() for field in line.split(";")]


def wide_codes(path):
    """The codes drawn two columns wide: W and F in the file at PATH, EastAsianWidth.txt,
    and the regional indicators."""
    codes = set(REGIONAL_INDICATORS)
    for code, width in fields(path):
        if width in ("W", "F"):
            first, _, last = code.partition("..")
            codes.update(range(int(first, 16), int(last or first, 16) + 1))
    return codes


def variation_bases(path):
    """The codes the file at PATH, emoji-variation-sequences.txt, gives a sequence that asks for an emoji."""
    return {int(sequence.split()[0], 16) for sequence, *_ in fields(path) if sequence.split()[1] == "FE0F"}


def ranges(codes):
    """CODES as a list of pairs, the first and the last of each run of them."""
    runs = []
    for code in sorted(codes):
        if runs and code == runs[-1][1] + 1:
            runs[-1][1] = code
        else:
            runs.append([code, code])
    return runs


def lisp_ranges(codes, width=110):
    """CODES as a quoted Lisp list of ranges, in lines of at most WIDTH columns."""
    lines, line = [], "  '("
    for first, last in ranges(codes):
        pair = f"(#x{first:X} . #x{last:X})"
        if not line.endswith("(") and len(line) + 1 + len(pair) > width:
            lines.append(line)
            line = "    " + pair
        else:
            line += pair if line.endswith("(") else " " + pair
    return "\n".join(lines + [line + ")"])


def main():
    """Print both tables."""
    given = sys.argv[1:]
    if len(given) not in (0, 2):
        sys.exit(__doc__)
    widths, variations = given or (UCD + "EastAsianWidth.txt", UCD + "emoji/emoji-variation-sequences.txt")
    wide = wide_codes(widths)
    print("*wide-ranges*\n" + lisp_ranges(wide))
    print("*emoji-variation-bases*\n" + lisp_ranges(variation_bases(variations) - wide))


if __name__ == "__main__":
    main()
