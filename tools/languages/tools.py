#!/usr/bin/env python3
# tools/languages/tools.py --- Bring Helix's language servers and formatters into Tuatara.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""Bring Helix's language servers and formatters into Tuatara: which
programs serve and format each language, how each server is started, and the
files that mark a language's project (lisp/lsp/usual-tools.lisp).

Usage: tools/languages/tools.py. The Helix sources are only read:
HELIX_SOURCE names them, ../helix beside the project by default."""
import json
import os
import sys
import tomllib

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from common import HELIX, ROOT, helix_commit, lisp_list, lisp_option, lisp_string

HELIX_COMMIT = helix_commit()

# Tuatara's names for languages Helix calls otherwise
ALIASES = {"common-lisp": "lisp", "dockerfile": "containerfile", "sshclientconfig": "ssh"}

# Programs that fetch what they run from the network as they start (coursier's launcher, pixi, npx, uvx,
# bunx): a server or formatter run through one is left out, to be named in *language-servers* or
# *language-formatters* knowingly. Nothing the editor starts by itself fetches code to run.
FETCHING = {"cs", "pixi", "npx", "uvx", "bunx"}

# Servers languages.toml names for a language without saying how to start them: left out. Any other name
# not defined stops the generator.
UNDEFINED = {"haxe-language-server"}

WIDTH = 120
INDENT = 5  # an entry's lines after its first, within the list four columns in


def lisp_text(key, text):
    """The option KEY with the string TEXT, on one line when it fits WIDTH
columns at INDENT, else as #.(concatenate 'string ...) of pieces, a line each,
the lines after the first set in under the first piece, each cut after a
comma, else after a brace, a bracket or a colon."""
    one = f":{key} " + lisp_string(text)
    if INDENT + len(one) + 1 <= WIDTH:
        return one
    head = f":{key} #.(concatenate 'string "
    room = WIDTH - INDENT - len(head) - 2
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
    return head + ("\n" + " " * (INDENT + len(head))).join(lisp_string(p) for p in pieces) + ")"


def entry(parts):
    """PARTS as one entry of a list, four columns in: on one line when it fits
WIDTH columns, else its first two parts on the first line and each other on
lines of its own, at INDENT (a part of several lines indented so already)."""
    line = "(" + " ".join(parts) + ")"
    if 4 + len(line) <= WIDTH or len(parts) < 2:
        return line
    lines = ["(" + " ".join(parts[:2])] + [(" " * INDENT) + p for p in parts[2:]]
    lines[-1] += ")"
    return "\n".join(lines)


def option(key, items):
    """The option KEY with the strings ITEMS as a list, filled across lines at INDENT."""
    return lisp_option(key, items, indent=INDENT, width=WIDTH - 1)


def fetching(command):
    """True when COMMAND, a program's name, fetches what it runs (FETCHING)."""
    return command in FETCHING


def main():
    """Write lisp/lsp/usual-tools.lisp from Helix's languages.toml."""
    with open(os.path.join(HELIX, "languages.toml"), "rb") as f:
        toml = tomllib.load(f)
    servers, defined, left_out = [], set(), set()
    for name, server in sorted(toml.get("language-server", {}).items()):
        if fetching(server["command"]):
            left_out.add(name)
            continue
        defined.add(name)
        args = [a.replace("--client-id=helix", "--client-id=tuatara") for a in server.get("args", [])]
        parts = [lisp_string(name), lisp_list([server["command"]] + args)]
        if server.get("config"):
            config = dict(server["config"])
            if config.get("hostInfo") == "helix":
                config["hostInfo"] = "tuatara"  # servers shape their behaviour by the client's name
            config.pop("isHttpEnabled", None)  # metals would serve a web page on a port of its own
            parts.append(lisp_text("options", json.dumps(config, separators=(",", ":"), ensure_ascii=False)))
        if server.get("environment"):
            parts.append(":environment " + lisp_list(f"{k}={v}" for k, v in sorted(server["environment"].items())))
        servers.append(entry(parts))
    languages, undefined = [], set()
    for lang in toml.get("language", []):
        names, features = [], []
        for s in lang.get("language-servers", []):
            name = s if isinstance(s, str) else s["name"]
            if name in left_out or name in UNDEFINED:
                continue
            if name not in defined:
                undefined.add(name)
            names.append(name)
            if not isinstance(s, str) and (s.get("only-features") or s.get("except-features")):
                features.append((name, s.get("only-features"), s.get("except-features")))
        formatter = lang.get("formatter")
        if formatter and fetching(formatter["command"]):
            formatter = None
        roots = lang.get("roots", [])
        if not (names or formatter or roots):
            continue
        parts = [lisp_string(ALIASES.get(lang["name"], lang["name"]))]
        if lang.get("language-id"):
            parts.append(":language-id " + lisp_string(lang["language-id"]))
        if names:
            parts.append(option("servers", names))
        for name, only, exclude in features:
            if only:
                parts.append(f":only ({lisp_string(name)} . {lisp_list(only)})")
            if exclude:
                parts.append(f":except ({lisp_string(name)} . {lisp_list(exclude)})")
        if formatter:
            parts.append(option("formatter", [formatter["command"]] + formatter.get("args", [])))
        if roots:
            parts.append(option("roots", roots))
        languages.append(entry(parts))
    if undefined:
        sys.exit("Servers named but not defined in languages.toml: " + ", ".join(sorted(undefined)))
    header = (";;;; lisp/lsp/usual-tools.lisp --- The usual language servers and formatters of each language, "
              "and what marks a project.\n"
              ";;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.\n;;;;\n"
              ";;;; From the languages.toml of Helix (https://github.com/helix-editor/helix) at\n"
              f";;;; commit {HELIX_COMMIT}, MPL-2.0.\n;;;;\n"
              ";;;; Written by tools/languages/tools.py: change that, not this file.\n\n"
              "(in-package #:tuatara.lsp)\n\n")
    with open(os.path.join(ROOT, "lisp/lsp/usual-tools.lisp"), "w", encoding="utf-8") as f:
        f.write(header
                + "(defparameter *usual-language-servers*\n  '(" + "\n    ".join(servers) + ")\n"
                + '  "The language servers each language usually has, by name: each (NAME COMMAND\n'
                + '&key OPTIONS ENVIRONMENT), COMMAND a list of the program and its arguments.")\n\n'
                + "(defparameter *usual-language-tools*\n  '(" + "\n    ".join(languages) + ")\n"
                + '  "What each language\'s tools usually are: each (NAME &key SERVERS ONLY EXCEPT\n'
                + "FORMATTER ROOTS LANGUAGE-ID), :ONLY and :EXCEPT more than once when there are\n"
                + 'several.")\n\n'
                + "(know-language-servers *usual-language-servers*)\n"
                + "(know-language-tools *usual-language-tools*)\n")
    print(f"{len(servers)} servers, {len(languages)} languages")


if __name__ == "__main__":
    main()
