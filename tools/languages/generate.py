#!/usr/bin/env python3
# tools/languages/generate.py --- Bring Helix's languages into Tuatara.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""Bring Helix's languages into Tuatara: grammar pins (syntax/grammars.tsv),
Helix's query files with their licence notice (syntax/{rules,...}/NAME.scm),
and one Lisp file of major modes and languages for each family of them
(lisp/modes/more-languages-*.lisp).

Usage: tools/languages/languages.py > tools/languages/languages.json, then
tools/languages/generate.py (writes everything for the languages of
tools/languages/languages.toml, where a language is added or changed).
The Helix sources are only read: HELIX_SOURCE names them, ../helix beside
the project by default. It stops when languages.json was not read from
Helix as it is now (another commit)."""
import json
import os
import re
import sys
import tomllib

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from common import HELIX, ROOT, helix_commit, language_options, lisp_option, lisp_string

HELIX_COMMIT = helix_commit()
with open(os.path.join(ROOT, "tools/languages/languages.json"), encoding="utf-8") as f:
    READ = json.load(f)
if READ.get("commit") != HELIX_COMMIT:
    sys.exit(f"tools/languages/languages.json was read from Helix at {READ.get('commit') or 'no commit it records'},"
             f" not {HELIX_COMMIT}: make it again with tools/languages/languages.py")
LANGS = {language["name"]: language for language in READ["languages"]}

# the languages taken, the files they are written to and what is changed in them (its comments say how it is written)
with open(os.path.join(ROOT, "tools/languages/languages.toml"), "rb") as f:
    TAKEN = tomllib.load(f)
FILES = TAKEN["file"]
CHANGES = TAKEN["changes"]
OWN_MODES = set(TAKEN["own_modes"])
DROPPED = set(TAKEN["dropped"])
NAMES = {row[0] for file in FILES for row in file["languages"]}

# said after the description of every mode made from lisp-family-mode
LISP_FAMILY_WORDS = " Only read and coloured here: nothing of it is evaluated."

KINDS = [("highlights", "rules", "The colouring rules"), ("indents", "indents", "The indentation rules"),
         ("textobjects", "textobjects", "The selection rules"),
         ("injections", "injections", "The rules for text in other languages in"),
         ("locals", "locals", "The rules for local names in"),
         ("tags", "tags", "The rules naming the definitions and headings in")]


def notice(what, name, kind, changed=False):
    """The licence notice at the top of NAME's KIND query file taken from Helix, saying WHAT it holds; CHANGED,
    that a comment says what was changed."""
    return ("; This Source Code Form is subject to the terms of the Mozilla Public\n"
            "; License, v. 2.0. If a copy of the MPL was not distributed with this\n"
            "; file, You can obtain one at https://mozilla.org/MPL/2.0/.\n;\n"
            f'; {what}{"" if what.endswith(" in") else " for"} {name}: runtime/queries/{name}/{kind}.scm of\n'
            f"; Helix (https://github.com/helix-editor/helix) at commit {HELIX_COMMIT},\n"
            + ("; unchanged below this notice but where a comment says what was changed.\n\n" if changed
               else "; unchanged below this notice.\n\n"))


def query_fixes(name, kind):
    """What is changed in NAME's KIND query, in turn: a list of the text there, what replaces it and why."""
    return [(fix["old"], fix["new"], fix["why"]) for fix in TAKEN["fix"]
            if name in fix["languages"] and fix["query"] == kind]


def copy_queries(name, done):
    """Copy NAME's query files, and those they inherit, into syntax/; return the kinds copied."""
    if name in done:
        return done[name]
    done[name] = set()
    qdir = os.path.join(HELIX, "runtime", "queries", name)
    for kind, directory, what in KINDS:
        if kind in CHANGES.get(name, {}).get("own_queries", ()):
            if os.path.exists(os.path.join(ROOT, "syntax", directory, name + ".scm")):
                done[name].add(kind)
            continue
        src = os.path.join(qdir, kind + ".scm")
        if not os.path.exists(src):
            continue
        with open(src, encoding="utf-8") as f:
            text = f.read()
        fixes = query_fixes(name, kind)
        for bad, good, why in fixes:
            assert bad in text, (name, kind, bad)
            if "\n" in bad:
                old = "\n".join(";   " + line for line in bad.splitlines())
                text = text.replace(bad, f"; changed: {why}; it read\n{old}\n{good}")
            else:
                text = text.replace(bad, f"; changed: {why}; it read {bad}\n{good}")
        # what a query inherits is named on a comment line; a query-only directory (ecma) has no row of
        # languages.json to say it
        for m in re.finditer(r";+\s*inherits\s*:?\s*([A-Za-z0-9_.,()-]+)\s*", text):
            for other in m.group(1).split(","):
                copy_queries(other, done)
        out = os.path.join(ROOT, "syntax", directory, name + ".scm")
        # a language Tuatara had before keeps its own copy (checked against its grammar then)
        if os.path.exists(out) and name not in NAMES:
            done[name].add(kind)
            continue
        with open(out, "w", encoding="utf-8") as f:
            f.write(notice(what, name, kind, bool(fixes)) + text)
        done[name].add(kind)
    return done[name]


def existing_claims():
    """The extensions, file names and #! programs Tuatara's own modes already claim."""
    exts, names, interpreters = set(), set(), set()
    for dirpath, _, files in os.walk(os.path.join(ROOT, "lisp")):
        for fn in files:
            if not fn.endswith(".lisp") or fn.startswith("more-languages-"):
                continue
            with open(os.path.join(dirpath, fn), encoding="utf-8") as f:
                text = f.read()
            for m in re.finditer(r":extensions \(([^)]*)\)", text):
                exts.update(re.findall(r'"([^"]+)"', m.group(1)))
            for m in re.finditer(r":file-names \(([^)]*)\)", text):
                names.update(re.findall(r'"([^"]+)"', m.group(1)))
            for m in re.finditer(r":interpreters \(([^)]*)\)", text):
                interpreters.update(re.findall(r'"([^"]+)"', m.group(1)))
    return exts, names, interpreters


def glob_regex(glob):
    """A regular expression for a path ending as the glob GLOB says."""
    out = ""
    i = 0
    while i < len(glob):
        c = glob[i]
        if glob.startswith("**/", i):
            out += "(?:.*/)?"
            i += 3
        elif glob.startswith("**", i):
            out += ".*"
            i += 2
        elif c == "[":
            j = glob.index("]", i)
            out += glob[i:j + 1]
            i = j + 1
        elif c == "{":
            j = glob.index("}", i)
            out += "(?:" + "|".join(re.escape(a) for a in glob[i + 1:j].split(",")) + ")"
            i = j + 1
        else:
            if c == "*":
                out += "[^/]*"
            elif c == "?":
                out += "[^/]"
            elif c in ".+()^$|\\}":
                out += "\\" + c
            else:
                out += c
            i += 1
    return ("" if glob.startswith("/") else "/") + out + "$"


def injection_names(regex):
    """Helix's injection-regex without its anchors, and without a group around all of it."""
    if not regex:
        return None
    if regex.startswith("^"):
        regex = regex[1:]
    if regex.endswith("$") and not regex.endswith("\\$"):
        regex = regex[:-1]
    if regex.startswith("(") and regex.endswith(")"):
        depth = 0
        for i, c in enumerate(regex):
            depth += {"(": 1, ")": -1}.get(c, 0)
            if depth == 0 and i < len(regex) - 1:
                break
        else:
            regex = regex[1:-1]
    return regex


def main():
    """Write the grammar pins, query files and mode files for the languages of languages.toml."""
    # a name from Helix's list is written bare, as a Lisp symbol: it must hold nothing that would read as more,
    # every one checked before anything is written
    for name in sorted(NAMES):
        if not re.fullmatch(r"[a-z0-9+._-]+", name):
            sys.exit(f"generate.py: the language name {name!r} cannot be written as a Lisp symbol")
    claimed_exts, claimed_names, claimed_interpreters = existing_claims()
    with open(os.path.join(ROOT, "syntax/grammars.tsv"), encoding="utf-8") as f:
        grammars = f.read()
    pinned = {line.split("\t")[0] for line in grammars.splitlines() if line and not line.startswith("#")}
    rows, done = [], {}
    forms = {file["name"]: [] for file in FILES}
    for form, (name, mode, lighter, parent, doc) in [(forms[file["name"]], row) for file in FILES
                                                     for row in file["languages"]]:
        if parent == "lisp-family-mode":
            doc += LISP_FAMILY_WORDS
        language = LANGS[name]
        grammar = language["grammar"]
        dropped = name in DROPPED
        if grammar not in pinned and not dropped:
            pinned.add(grammar)
            rows.append("\t".join([grammar, language["git"], language["rev"], "unknown"]
                                  + ([language["subpath"]] if language["subpath"] else [])))
        kinds = set() if dropped else copy_queries(name, done)
        exts, names, patterns = [], [], []
        override = CHANGES.get(name, {})
        types = [t for t in language["file_types"] if t not in override.get("drop", [])] + override.get("add", [])
        if mode in OWN_MODES:
            types = []
        for t in types:
            # a glob naming a few files by braces, {t,j}sconfig.json: each of them
            if isinstance(t, dict) and re.fullmatch(r"[^*?\[/{}]*\{[^}]*\}[^*?\[/{}]*", t["glob"]):
                head, rest = t["glob"].split("{", 1)
                inside, tail = rest.split("}", 1)
                for file_name in (head + a + tail for a in inside.split(",")):
                    if file_name not in claimed_names:
                        names.append(file_name)
                        claimed_names.add(file_name)
                continue
            # an extension with a dot in it, js.map: a file is matched by its whole name
            if isinstance(t, str) and "." in t:
                patterns.append(glob_regex("*." + t))
                continue
            if isinstance(t, str):
                # an extension, and for Kconfig, Caddyfile a file of that name too, as Emacs
                # has it: Helix matches such a word both ways (x.Kconfig, Kconfig)
                if t not in claimed_exts:
                    exts.append(t)
                    claimed_exts.add(t)
                if len(t) > 3 and t[0].isupper() and any(c.islower() for c in t) and t not in claimed_names:
                    names.append(t)
                    claimed_names.add(t)
            else:
                g = t["glob"]
                if not re.search(r"[*?\[/]", g):
                    if g not in claimed_names:
                        names.append(g)
                        claimed_names.add(g)
                elif re.fullmatch(r"\*\.[A-Za-z0-9_+-]+", g):
                    e = g[2:]
                    if e not in claimed_exts:
                        exts.append(e)
                        claimed_exts.add(e)
                else:
                    patterns.append(glob_regex(g))
        comment = override.get("comment", language["comment"])
        injection = injection_names(language["injection_regex"])
        unit = language["indent_unit"]
        indent = (language["tab_width"] or 4) if unit == "\t" else (len(unit) if unit else 4)
        lang_symbol = name.replace(".", "-").replace("_", "-")
        if mode and mode not in OWN_MODES:
            opts = [f":lighter {lisp_string(lighter)}"]
            block = override.get("block_comment", language["block_comment"])
            # a comment token that is a block comment's two ends, OCaml's (**), comments no line
            if comment and not (isinstance(block, dict) and comment == block["start"] + block["end"]):
                # a line is commented as Emacs comments one: ;; in the Lisps
                put = ";;" if comment == ";" else comment
                opts.append(f":comment {lisp_string(put)}" if put == comment
                            else f":comment ({lisp_string(comment)} {lisp_string(put)})")
            elif block:
                # only comments with an end: each line commented between them
                opts.append(f':block-comment ({lisp_string(block["start"])} {lisp_string(block["end"])})')
            for key, values in (("extensions", exts), ("file-names", names), ("patterns", patterns)):
                if values:
                    opts.append(lisp_option(key, values))
            # the program a #! line names, its first word: v of v run; one another mode claims stays its
            interpreters = [i for i in dict.fromkeys(i.split()[0] for i in language["shebangs"] if i.split())
                            if i not in claimed_interpreters]
            claimed_interpreters.update(interpreters)
            if interpreters:
                opts.append(lisp_option("interpreters", interpreters))
            form.append(f"(define-major-mode {mode} {parent}\n  {lisp_string(doc)}\n  "
                        + "\n  ".join(opts) + ")")
        if dropped:
            continue
        lang_opts = [f":grammar {lisp_string(grammar)}", f':modes ({mode or ""})'.replace("()", "nil"),
                     f":indent {indent}", f":queries {lisp_string(name)}"]
        if injection:
            lang_opts.append(f":injection-names {lisp_string(injection)}")
        if "definitions" in override:
            lang_opts.append(f':definitions {lisp_string(override["definitions"])}')
        elif "textobjects" in kinds:
            lang_opts.append(":definitions :textobjects")
        words = re.split(r"[.](?:\s|$)", doc)[0] + ", parsed with tree-sitter-" + grammar.replace("_", "-") + "."
        form.append(f"(define-language {lang_symbol}\n  {lisp_string(words)}\n  "
                    + language_options(lang_opts) + ")")
    for file in FILES:
        header = (f";;;; lisp/modes/more-languages-{file['name']}.lisp --- Modes for the {file['holds']}.\n"
                  + ";;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.\n;;;;\n"
                  ";;;; Each language is parsed with the grammar and coloured, indented and\n"
                  ";;;; selected by its rules in syntax/, taken from Helix, in a major mode of\n"
                  ";;;; the name it is usually edited under. A file type or a #! program another\n"
                  ";;;; mode already claims stays that mode's.\n;;;;\n"
                  ";;;; Written by tools/languages/generate.py from tools/languages/languages.toml:\n"
                  ";;;; change that, not this file.\n\n"
                  "(in-package #:tuatara.defaults)\n\n")
        with open(os.path.join(ROOT, f"lisp/modes/more-languages-{file['name']}.lisp"), "w", encoding="utf-8") as f:
            f.write(header + "\n\n".join(forms[file["name"]]) + "\n")
    if rows:
        header = "# languages Helix knows (lisp/modes/more-languages-*.lisp), pinned where Helix pins them\n"
        with open(os.path.join(ROOT, "syntax/grammars.tsv"), "a", encoding="utf-8") as f:
            f.write(("" if header in grammars else header) + "\n".join(rows) + "\n")
    print(f"{len(NAMES)} languages, {len(rows)} grammars pinned, {sum(len(v) for v in done.values())} query files")


if __name__ == "__main__":
    main()
