#!/usr/bin/env python3
# tools/line-check.py --- List the lines that run past the column set for their kind of file.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""List lines longer than the set columns in the files a repository tracks.

Usage: tools/line-check.py [--summary] [--packages] [ROOT...]
       tools/line-check.py --message FILE

Each ROOT is a repository (the current directory when left out). With
--packages the package repositories next to this one (../tuatara-packages/*/)
are looked at as well. Code files (Lisp, C, shell, Python, Emacs Lisp,
JavaScript, Rust, workflows, and scripts with no ending whose first line
starts "#!") are held to 120 columns. Documents (Org, Markdown) are held to
80; their tables, lines that are only a link, and source, example and quote
blocks are left out. A character drawn two columns wide counts two, and a combining mark none. The
grammars' queries and licences taken from elsewhere (syntax/rules/ and the
directories beside it), patches, expected outputs and data files are not
looked at; Tuatara's own C in syntax/ is. Nor are the release notes and pull
request template of .github/: GitHub shows each line end in them as a
break, so a paragraph there is one line.

Prints one line per long line as REPOSITORY/FILE:LINE: LENGTH, then the
total. With --summary it prints the count for each file instead. The columns
are targets, so this only lists: it always exits with 0 when it could read
ROOT.

With --message FILE it reads a commit message instead and says on standard
error when its subject or a line of its body is over 72 columns, counted the
same way. Lines that are only a URL, a trailer or a comment are left out, and
so is everything below the scissors line git commit -v writes. The commit-msg
hook of tools/git-hooks runs it.
"""
import re
import subprocess
import sys
import unicodedata
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from repositories import report

CODE_COLUMN = 120
DOCUMENT_COLUMN = 80
MESSAGE_COLUMN = 72
CODE = {".lisp", ".asd", ".c", ".h", ".sh", ".py", ".el", ".js", ".rs", ".yml", ".yaml"}
DOCUMENTS = {".org", ".md"}
# the grammars' queries and what comes with them, taken from elsewhere as they are; patches; built files
SKIPPED = tuple(f"syntax/{d}/" for d in ("rules", "indents", "textobjects", "injections", "locals", "tags", "patches",
                                        "licenses")) + ("test/syntax/", "build/")
# documents whose line ends GitHub shows as breaks
UNBROKEN = {".github/release-notes.md", ".github/pull_request_template.md"}
BLOCK_START = re.compile(r"^\s*#\+begin_(src|example|export|quote|verse)\b|^\s*```|^\s*~~~", re.I)
BLOCK_END = re.compile(r"^\s*#\+end_(src|example|export|quote|verse)\b|^\s*```|^\s*~~~", re.I)
ONLY_LINK = re.compile(r"^\s*([-+*]\s+)?(\[\[[^\]]*\](\[[^\]]*\])?\]|<?https?://\S+>?|\[[^\]]*\]\([^)]*\))\s*$")
SCISSORS = re.compile(r"^# -+ >8 -+$")
TRAILER = re.compile(r"^[A-Za-z-]+: ")
ONLY_URL = re.compile(r"^\s*<?https?://\S*>?$")


def tracked_files(root):
    """The files of ROOT's repository that are kept in it, as relative path strings; every file when ROOT has none."""
    done = subprocess.run(["git", "-C", str(root), "ls-files", "-z"], capture_output=True)
    if done.returncode == 0:
        return sorted(name for name in done.stdout.decode().split("\0") if name)
    return sorted(str(p.relative_to(root)) for p in root.rglob("*") if p.is_file() and ".git" not in p.parts)


def columns(line):
    """The columns LINE takes: two for each character drawn wide (East Asian wide or full-width), none for each
    combining mark, one for others."""
    return sum(2 if unicodedata.east_asian_width(char) in "WF" else 0 if unicodedata.category(char) in ("Mn", "Me")
               else 1 for char in line)


def script_p(path):
    """True when the file at PATH, with no ending, is a script: its first line starts "#!"."""
    try:
        with open(path, "rb") as f:
            return f.read(2) == b"#!"
    except OSError:
        return False


def long_lines(path, text):
    """The (line number, length) of each line of TEXT, a file at PATH, past the column for that kind of file."""
    if path.suffix in CODE or not path.suffix:
        return [(n, columns(line)) for n, line in enumerate(text.splitlines(), 1) if columns(line) > CODE_COLUMN]
    found, inside = [], False
    for n, line in enumerate(text.splitlines(), 1):
        if inside:
            inside = not BLOCK_END.match(line)
        elif BLOCK_START.match(line):
            inside = True
        elif (columns(line) > DOCUMENT_COLUMN and not line.lstrip().startswith(("|", ": "))
              and not ONLY_LINK.match(line)):
            found.append((n, columns(line)))
    return found


def checked_files(root):
    """The files of ROOT's repository whose lines are held to a column, as relative path strings: code, scripts
    with no ending, and documents."""
    return [name for name in tracked_files(root)
            if not name.startswith(SKIPPED) and name not in UNBROKEN
            and (Path(name).suffix in CODE | DOCUMENTS
                 or (not Path(name).suffix and script_p(Path(root) / name)))]


def message_warnings(text):
    """What to say about the commit message TEXT: for its subject, and each line of its body, that is over 72
    columns, a sentence naming the line. A comment line, a trailer, a line that is only a URL and all that follows
    the scissors line are not looked at."""
    said, number = [], 0
    for line in text.splitlines():
        if SCISSORS.match(line):
            break
        if line.startswith("#"):
            continue
        number += 1
        width = columns(line)
        if width <= MESSAGE_COLUMN:
            continue
        if number == 1:
            said.append(f"commit-msg: subject is {width} columns, {MESSAGE_COLUMN} is the aim")
        elif not TRAILER.match(line) and not ONLY_URL.match(line):
            said.append(f"commit-msg: line {number} is {width} columns, {MESSAGE_COLUMN} is the aim")
    return said


def main(argv):
    """Run the check for the command line ARGV; return the exit status."""
    if argv[:1] == ["--message"] and len(argv) == 2:
        try:
            text = Path(argv[1]).read_text(encoding="utf-8", errors="replace")
        except OSError as error:
            print(f"line-check.py: {error}", file=sys.stderr)
            return 2
        for warning in message_warnings(text):
            print(warning, file=sys.stderr)
        return 0
    return report(argv, checked_files, lambda path, text: [f"{n}: {length}" for n, length in long_lines(path, text)],
                  f"lines past the column (code {CODE_COLUMN}, documents {DOCUMENT_COLUMN})")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
