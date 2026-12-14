# tools/languages/common.py --- What the language generators share: where Helix's sources are, and Lisp text.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""What tools/languages/generate.py, languages.py, licenses.py and tools.py
share: the project's root (ROOT, two directories above this file), where
Helix's sources are (HELIX_SOURCE, else ../helix beside the project) and at
which commit, and how a string and a list of strings are written in Lisp."""
import os
import subprocess

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
HELIX = os.environ.get("HELIX_SOURCE") or os.path.join(ROOT, "..", "helix")


def helix_commit():
    """The first 12 digits of the commit Helix's sources are at."""
    return subprocess.run(["git", "-C", HELIX, "rev-parse", "HEAD"], capture_output=True, text=True,
                          check=True).stdout.strip()[:12]


def lisp_string(s):
    """S written as a Lisp string, its backslashes and double quotes escaped."""
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def lisp_list(items):
    """The strings ITEMS written as a Lisp list of strings."""
    return "(" + " ".join(lisp_string(x) for x in items) + ")"


def lisp_option(key, items, indent=2, width=119):
    """The option KEY (a keyword's name) with ITEMS, strings, as a list, in a
form indented INDENT columns: on one line when it fits WIDTH columns (one
less than a line holds, for a bracket after it), else filled, the lines after
the first set in under the first item."""
    head = f":{key} ("
    words = [lisp_string(x) for x in items]
    one = head + " ".join(words) + ")"
    if indent + len(one) <= width:
        return one
    lines, line = [], head
    for k, word in enumerate(words):
        tail = ")" if k == len(words) - 1 else ""
        if line.strip() != head.strip() and indent + len(line) + 1 + len(word) + len(tail) > width:
            lines.append(line)
            line = " " * len(head) + word
        else:
            line += ("" if line.endswith("(") else " ") + word
    lines.append(line + ")")
    return ("\n" + " " * indent).join(lines)


def lisp_string_option(key, text, indent=5, width=120):
    """The option KEY (a keyword's name) with the string TEXT, on one line when it
fits WIDTH columns at INDENT, else as #.(concatenate 'string ...) of pieces, a
line each, the lines after the first set in under the first piece, each cut
after a comma, else after a brace, a bracket or a colon."""
    one = f":{key} " + lisp_string(text)
    if indent + len(one) + 1 <= width:
        return one
    head = f":{key} #.(concatenate 'string "
    room = width - indent - len(head) - 2
    pieces, piece = [], ""
    for ch in text:
        if len(lisp_string(piece + ch)) > room:
            # after a comma where there is one, else after an opening brace or bracket or a colon, never
            # in a word
            cut = piece.rfind(",") + 1 or max(piece.rfind(c) for c in "{[:") + 1 or len(piece)
            pieces.append(piece[:cut])
            piece = piece[cut:]
        piece += ch
    pieces.append(piece)
    return head + ("\n" + " " * (indent + len(head))).join(lisp_string(p) for p in pieces) + ")"


def language_options(options, indent=2, width=120):
    """The OPTIONS of a language's definition, strings, as lines in a form
indented INDENT columns, each as full as WIDTH columns allow, the last with
room for the closing bracket."""
    lines, line = [], ""
    for option in options:
        if line and indent + len(line) + 1 + len(option) + 1 > width:
            lines.append(line)
            line = option
        else:
            line = line + " " + option if line else option
    lines.append(line)
    return ("\n" + " " * indent).join(lines)
