#!/usr/bin/env python3
# tools/package-reaches.py --- List the names a file takes from another Lisp package with two colons.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""List the references of the form PACKAGE::NAME that cross a package boundary.

Usage: tools/package-reaches.py [--summary] [--packages] [ROOT...]

Each ROOT is a repository (the current directory when left out); with
--packages the package repositories beside this one (../tuatara-packages/*/)
are looked at as well. A file's own package is the one its first IN-PACKAGE
form names; a double-colon reference to that package is not counted, and
neither is one inside a comment or a string that only mentions it. Test files
(test/ and a package's test.lisp) are left out, as they are meant to look
inside, and so are the scripts of tools/, which are not the program.
Everything else is a reach into a package that did not export the name.
Prints one line per reach as FILE:LINE: PACKAGE::NAME, then the total. With
--summary it prints the count for each file instead. The count is a fact for
the health report: it always exits with 0.
"""
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from lisp_text import code_only
from repositories import lisp_files, report, text_lines

OWN = re.compile(r"\(in-package\s+#?:?([^\s)]+)", re.I)
REACH = re.compile(r"(?<![\w:.-])#?:?([A-Za-z][\w.-]*)::([^\s()'`,\"]+)")


def program_files(root):
    """The Lisp files of ROOT that are part of the program or a package: those of lisp_files, but tools/."""
    return [name for name in lisp_files(root) if not name.startswith("tools/")]


def reaches(text):
    """The (line number, reference) pairs in TEXT that name a package other than the file's own, the one its first
    IN-PACKAGE form in code (not in a comment or a string) names."""
    blanked = code_only(text)
    in_package = OWN.search(blanked)
    own = in_package.group(1).lower() if in_package else ""
    found = []
    for number, line in enumerate(text_lines(blanked), 1):
        for match in REACH.finditer(line):
            if match.group(1).lower() != own:
                found.append((number, f"{match.group(1)}::{match.group(2)}"))
    return found


def main(argv):
    """Run the check for the command line ARGV; return the exit status."""
    return report(argv, program_files, lambda _, text: [f"{n}: {reference}" for n, reference in reaches(text)],
                  "references past a package boundary with two colons")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
