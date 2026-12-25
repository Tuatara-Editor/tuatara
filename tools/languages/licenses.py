#!/usr/bin/env python3
# tools/languages/licenses.py --- Fill in the licence column of the grammars' manifest.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""Fill in the licence column of syntax/grammars.tsv for rows that say
"unknown", from every licence file of each fetched repository
(build/grammar-sources/NAME/), found and named by tools/licence-names.sh as
the build finds and checks them. A GNU licence (GPL, LGPL, AGPL) is written
with its version and whether a later one may be taken (GPL-3.0-only,
GPL-3.0-or-later), as the repository's package.json, Cargo.toml or
tree-sitter.json names it; the licence files alone cannot say, and such a
row is left "unknown" to be filled in by hand. A name taken from those files
is written only when it is an SPDX expression (letters, digits, . + - ( )
and spaces). The manifest is written whole or not at all."""
import os
import re
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from common import ROOT

NAMES = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "licence-names.sh")
GNU = re.compile(r"(A|L)?GPL-[0-9.]+")
SPDX = re.compile(r"[A-Za-z0-9.+() -]+")


def namer(*arguments):
    """The lines tools/licence-names.sh prints given ARGUMENTS."""
    return subprocess.run(["bash", NAMES, *arguments], capture_output=True, text=True, check=True).stdout.split("\n")


def licence_files(directory):
    """The licence files of DIRECTORY, as the build finds them (tools/licence-names.sh --files)."""
    return [line for line in namer("--files", directory) if line] if os.path.isdir(directory) else []


def names_in(paths):
    """The SPDX names of the licences the files PATHS hold, as tools/licence-names.sh names them: a GNU licence
    by its version alone (GPL-3.0)."""
    return [line for line in namer(*paths) if line] if paths else []


def spdx_or_none(text):
    """TEXT when it is an SPDX expression that fits a column of the manifest, else None."""
    return text if SPDX.fullmatch(text) else None


def label(dirs):
    """The licence to write for a grammar whose directories are DIRS (its own first), or None when it cannot be
    told."""
    names = []
    for directory in dirs:
        names = names_in(licence_files(directory))
        if names:
            break
    if "LLVM-exception" in names and "Apache-2.0" in names:
        # an exception is no licence of its own: it goes with the one it is to
        names = ["Apache-2.0 WITH LLVM-exception" if name == "Apache-2.0" else name
                 for name in names if name != "LLVM-exception"]
    gnu = [name for name in names if GNU.fullmatch(name)]
    if names and not gnu:
        return " AND ".join(names)
    # a licence named in package.json or Cargo.toml; for a GNU licence, only one that names its version and
    # whether a later one may be taken
    for path in [os.path.join(d, meta) for d in dirs for meta in ("package.json", "Cargo.toml", "tree-sitter.json")]:
        if not os.path.exists(path):
            continue
        with open(path, encoding="utf-8") as f:
            m = re.search(r'"?license"?[ ]*[:=][ ]*"([^"\n\t]+)"', f.read())
        if not m or not spdx_or_none(m.group(1)):
            continue
        if not gnu:
            return m.group(1)
        if len(gnu) == 1 and re.fullmatch(re.escape(gnu[0]) + r"-(only|or-later)", m.group(1)):
            return " AND ".join(m.group(1) if name in gnu else name for name in names)
    return None


def main(root=ROOT):
    """Fill in each "unknown" licence of the syntax/grammars.tsv of the tree ROOT (this one unless given) that
    its repository's files in ROOT/build/grammar-sources/ name, and say which rows are still unknown."""
    path = os.path.join(root, "syntax/grammars.tsv")
    with open(path, encoding="utf-8") as f:
        lines = f.read().split("\n")
    unknown = []
    for i, line in enumerate(lines):
        cols = line.split("\t")
        if len(cols) >= 4 and not line.startswith("#") and cols[3] == "unknown":
            # the grammar's own directory first (a subpath), then the repository's
            dirs = [os.path.join(root, "build/grammar-sources", cols[0])]
            if len(cols) > 4 and cols[4]:
                dirs.insert(0, os.path.join(root, "build/grammar-sources", cols[0], cols[4]))
            found = label(dirs)
            if found:
                cols[3] = found
                lines[i] = "\t".join(cols)
            else:
                unknown.append(cols[0])
    with open(path + ".part", "w", encoding="utf-8") as f:
        f.write("\n".join(lines))
    os.replace(path + ".part", path)
    print("still unknown:", unknown)


if __name__ == "__main__":
    main()
