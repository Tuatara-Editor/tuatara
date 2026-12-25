#!/usr/bin/env python3
# tools/possible-copies.py --- Show what looks like a copy: a branch's additions, alike bodies, pass-throughs.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""Show what looks like a copy: a branch's additions, alike bodies and pass-throughs.

Lists the definitions (defun, defmacro, defgeneric, defmethod, defvar,
defparameter) that the changes from BASE to HEAD add, and under each the
five entries of test/api/reuse-index.txt nearest to it: those whose
docstring's first sentence shares meaningful words with the new one, or
whose name shares parts (split at "-") with the new name; rarer words weigh
more, and one the docstring names outright more still. The definition itself
(same name, same file) is left out. Only the diff, the changed files and the
index are read; nothing is loaded.
Two more reports read the whole tree (lisp/, src/ and frontends/):
  --bodies         the pairs of definitions whose bodies are alike. A body
                   is read with its local variables numbered by first use
                   and each literal as its kind, so a copy with other
                   names and other strings still matches. The score is
                   the share of 4-token runs the two bodies have in common;
                   short bodies (under 40 tokens) by 3-token runs, and
                   only with each other.
  --pass-through   the functions whose whole body calls one other function
                   with the arguments it was given, in the order given;
                   those the reuse index lists (exported) are named apart.
With --meaning, each added definition also gets the five definitions of the
whole tree nearest to it by meaning, internal ones too, ranked by a local
embedding model (tools/meaning.py, which says how to set it up); the two
lists are labelled. Without the model it says so in one line and gives the
word list alone.
  --where TEXT...  the ten definitions nearest by meaning to each
                   description TEXT, for finding where code that does
                   something already lives.
  --alike-meaning  the pairs of definitions whose names and docstrings are
                   alike by meaning (the same model), the tree's candidates
                   for a merge. Each pair gives both names, files and lines,
                   the cosine and, where both are functions, the --bodies
                   score; pairs alike in both come first. Left out as noise:
                   the methods of one generic function, a function and its
                   setf, two definitions of the same name, two names that
                   differ only by parts naming a direction or an end
                   (forward, next, start, day) or by the order of a
                   conversion (byte->char, char->byte), pairs where one
                   docstring or body names the other, pairs of one file with
                   bodies too short to compare, and the pairs listed in
                   test/api/kept-apart.txt. Each line of that file is
                   "NAME-A NAME-B reason": two names as written in the code,
                   either order, then the reason the two were read and
                   judged distinct. Lines starting with ; are comments.
                   Without the model it prints one line saying so and ends
                   well. The vectors are cached (see tools/meaning.py), so a
                   later run embeds only what changed.
Usage: tools/possible-copies.sh [--meaning] BASE [HEAD]
       tools/possible-copies.sh --where "what the code would do" ...
       tools/possible-copies.sh --bodies [--packages] [--threshold SCORE]
       tools/possible-copies.sh --pass-through [--packages]
       tools/possible-copies.sh --alike-meaning [--packages] [--threshold COSINE] [--top N]
  HEAD is a commit; without it the working tree is compared, new files included.
  --packages adds the package repositories in ../tuatara-packages/*/.
  SCORE is a percentage, 60 unless given. COSINE is 0.85 unless given; N, the pairs shown, 100.
Run through tools/possible-copies.sh, from the root of the checkout it looks at.
"""
import json
import math
import os
import re
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import meaning
from lisp_text import QUOTES, is_comment, split_form, tokens as read_tokens
from repositories import lisp_files, package_roots, packages_directory

INDEX = "test/api/reuse-index.txt"
DEFINERS = ("defun", "defmacro", "defgeneric", "defmethod", "defvar", "defparameter")


def definition_pattern(definers):
    """A pattern for a definition by one of DEFINERS at the start of a line: the definer is its group 1, the name
    defined (a symbol, or (setf NAME)) its group 2."""
    return re.compile(r"^\((" + "|".join(definers) + r")\s+(\(setf\s+\S+?\)|[^\s()]+)", re.M)


DEFINITION = definition_pattern(DEFINERS)
SHOWN = 5
MINIMUM = 12.0
# A term only one entry uses weighs this much; commoner ones weigh less.
RAREST = 10.0
# Words that say nothing about what a definition does: English function words and what docstrings repeat.
STOP = set("""a an the of to in on at by for from with without and or but not no is are was were be been being it its
this that these those as if when while then than so such into onto over under after before up out off all any each
every some one two more most other another which what who whom whose how can may might will would should shall must
do does did done has have had there their they them you your we our i also only just both either neither per via
given gives give use used uses using return returns returned true false nil function functions value values
argument arguments list lists name names string strings symbol t""".split())
STOP_PARTS = {"p", "the", "of", "to", "for", "in", "by", "with", "and", "or", "a"}


def run(*command):
    """What the COMMAND, a program and its arguments, writes to standard output; it ends the run when it fails."""
    return subprocess.run(command, check=True, capture_output=True, text=True).stdout


def stem(word):
    """The word with a plural or verb ending taken off, so "opens" and "open" agree."""
    for ending in ("ing", "es", "ed", "s"):
        if word.endswith(ending) and len(word) - len(ending) >= 3:
            return word[:-len(ending)]
    return word


def sentence_words(text):
    """The meaningful words of the first sentence of TEXT, stemmed."""
    first = re.split(r"(?<=[.!?])\s", text.strip(), maxsplit=1)[0]
    return {stem(w) for w in re.findall(r"[a-z]+", first.lower()) if len(w) > 2 and w not in STOP}


def name_parts(name):
    """The parts of a Lisp NAME split at "-", without punctuation or filler."""
    parts = re.split(r"[-/:*+<>=\s]+", re.sub(r"\(internal\)", "", name.lower()))
    return {stem(p) for p in parts if p and p not in STOP_PARTS and len(p) > 1}


def read_text(path):
    """The text of the file at PATH, read as UTF-8, an octet that is not UTF-8 read as the replacement character."""
    with open(path, encoding="utf-8", errors="replace") as f:
        return f.read()


def read_index():
    """The entries of the index as dicts of name, kind, file, terms (the words of its sentence and the parts of its
    name) and internal, true for a name the index marks (internal), one its package does not export."""
    entries = []
    with open(INDEX, encoding="utf-8") as f:
        lines = f.read().splitlines()
    for line in lines:
        found = re.match(r"^(\S+(?: \(internal\))?)  (\S+)  (.*)  (\S+)$", line)
        if not found:
            continue
        qualified, kind, sentence, file = found.groups()
        name = qualified.split(":", 1)[-1]
        entries.append({"name": name.replace(" (internal)", ""), "kind": kind, "file": file,
                        "terms": sentence_words(sentence) | name_parts(name),
                        "internal": qualified.endswith(" (internal)")})
    # a name listed twice for one file (exported by the API, internal in its own package) is one entry, exported
    merged = {}
    for entry in entries:
        key = (entry["name"], entry["file"])
        if key in merged:
            entry["internal"] = entry["internal"] and merged[key]["internal"]
        merged[key] = entry
    return list(merged.values())


def docstring(text, start):
    """The docstring of the definition beginning at START in TEXT, or an empty string."""
    elements = split_form(text, start)
    kind = elements[0]
    string = None
    if kind in ("defvar", "defparameter"):
        string = elements[3] if len(elements) > 3 else None
    elif kind == "defgeneric":
        found = re.search(r'\(:documentation\s+("(?:[^"\\]|\\.)*")', "".join(elements[2:]))
        string = found.group(1) if found else None
    else:
        lambda_list = next((n for n, e in enumerate(elements[2:], 2) if e.startswith("(")), None)
        if lambda_list is not None and lambda_list + 1 < len(elements):
            string = elements[lambda_list + 1]
    return string[1:-1].replace('\\"', '"') if string and string.startswith('"') else ""


def added_definitions(base, head):
    """A list of (file, name, docstring) for each definition the changes add in a Lisp file of the tree."""
    command = (["git", "-c", "core.quotePath=false", "diff", "-U0", "--no-color", "--end-of-options", base]
               + ([head] if head else []) + ["--", "*.lisp"])
    diff = run(*command)
    lines = {}
    path = None
    for line in diff.splitlines():
        if line.startswith("+++ "):
            path = line[6:] if line.startswith("+++ b/") else None
        elif path and line.startswith("+("):
            lines.setdefault(path, []).append(line[1:])
    if not head:
        for path in filter(None, run("git", "ls-files", "-z", "--others", "--exclude-standard", "--",
                                     "*.lisp").split("\0")):
            lines.setdefault(path, []).extend(each for each in read_text(path).splitlines() if each.startswith("("))
    found = []
    for path, added in lines.items():
        if path.startswith(("test/", "tools/", ".project/")):
            continue
        text = run("git", "show", "--end-of-options", f"{head}:{path}") if head else read_text(path)
        for line in added:
            match = DEFINITION.match(line)
            if not match:
                continue
            start = text.find(line)
            doc = docstring(text, start) if start >= 0 else ""
            found.append((path, match.group(2).lower(), doc))
    return found


def score(entry, terms, weight, doc):
    """How alike ENTRY is to a definition whose docstring DOC and name give TERMS: the weights of the terms they
share, and a full weight more when DOC names the entry."""
    named = "-" in entry["name"] and entry["name"] in doc.lower()
    return sum(weight[t] for t in terms & entry["terms"]) + (RAREST if named else 0)


# What the meaning lists rank: every definition of these kinds in the tree, internal ones included.
MEANING_DEFINERS = ("defun", "defmacro", "defgeneric", "defmethod", "define-command")
MEANING_SHOWN = 10


# The model reads at most this many characters of a definition (about 2000 tokens of Lisp, well inside a slot of
# tools/meaning.py's server, which holds 4096).
MEANING_LONGEST = 6000


def signature(text, start):
    """The lambda list of the definition beginning at START in TEXT, whitespace collapsed, or an empty string."""
    elements = split_form(text, start)
    found = next((e for e in elements[2:] if e.startswith("(")), "")
    return re.sub(r"\s+", " ", found)


def meaning_corpus(packages=False, plain=False):
    """A list of (file, name, line, number) for each definition of the tree, LINE being its name, its lambda list, its
    whole docstring with whitespace collapsed and its file, cut at MEANING_LONGEST characters: the text the model
    reads; NUMBER is the line of the file the definition starts on. With PLAIN, LINE is only the name and the docstring
    (and a definition without a docstring is left out), so that file and arguments do not make definitions alike."""
    found = []
    pattern = definition_pattern(MEANING_DEFINERS)
    for path in source_files(packages):
        text = read_text(path)
        for match in pattern.finditer(text):
            doc = re.sub(r"\s+", " ", docstring(text, match.start())).strip()
            name = match.group(2).lower()
            number = text.count("\n", 0, match.start()) + 1
            if plain:
                if doc:
                    found.append((path, name, f"{name}: {doc}"[:MEANING_LONGEST], number))
                continue
            line = f"{name}  {signature(text, match.start())}  {doc}"
            found.append((path, name, f"{line[:MEANING_LONGEST - len(path) - 2]}  {path}", number))
    return found


def ask_model(request, fallback):
    """The answer of tools/meaning.py to REQUEST, a dict, as a dict; or None after a line on standard error saying
    why the model could not be used and what FALLBACK, a phrase, follows instead."""
    run_with, reason = meaning.command()
    if not run_with:
        print(f"meaning: {reason}; {fallback}", file=sys.stderr)
        return None
    done = subprocess.run(run_with, input=json.dumps(request), stdout=subprocess.PIPE, text=True)
    if done.returncode != 0:
        print(f"meaning: the model could not be run (see above); {fallback}", file=sys.stderr)
        return None
    return json.loads(done.stdout)


def by_meaning(corpus, queries, top):
    """For each of QUERIES a list of (score, index into CORPUS), TOP long, from tools/meaning.py; or None after a
    line on standard error saying why the model could not be used."""
    answer = ask_model({"corpus": [c[2] for c in corpus], "queries": queries, "top": top},
                       "the word list alone follows")
    return answer["nearest"] if answer else None


def report_where(descriptions):
    """Print the definitions nearest by meaning to each of DESCRIPTIONS, with scores."""
    corpus = meaning_corpus()
    found = by_meaning(corpus, descriptions, MEANING_SHOWN)
    if found is None:
        sys.exit(1)
    for text, near in zip(descriptions, found):
        print(f"== {text}")
        for points, i in near:
            print(f"  {points:.3f}  {corpus[i][1]}  {corpus[i][0]}")


# The tree's definitions, read for the reports that cover all of it.
TREE_DEFINERS = ("defun", "defmacro", "defmethod")
DIRECTORIES = ("lisp", "src", "frontends")
# A body of fewer tokens than this is short: it is compared by runs of SHORT_RUN tokens, and only with short ones.
SHORTEST_BODY = 40
RUN = 4
# A body of fewer tokens than this is too short to say anything of its likeness.
SHORT_BODY = 12
SHORT_RUN = 3
# A run that more definitions than this share is boilerplate and starts no pair.
COMMON_RUN = 30
BINDERS = {"let", "let*", "dolist", "dotimes", "do-symbols", "do-external-symbols", "multiple-value-bind",
           "destructuring-bind", "lambda", "with-open-file", "with-input-from-string", "with-output-to-string"}
NUMBER = re.compile(r"^[-+]?(?:\d+\.?\d*(?:[eEdD][-+]?\d+)?|\d+/\d+|#x[0-9a-fA-F]+|#b[01]+|#o[0-7]+)$")


def source_files(packages):
    """The Lisp files the whole-tree reports read: those git keeps in the directories, and with PACKAGES those the
    package repositories keep (their own repositories, not the worktrees of their branches), leaving out any
    directory called test or tests. Without ../tuatara-packages/ it says so on standard error and goes on."""
    def kept(name):
        """Whether the file NAME is in no directory of tests."""
        return not {"test", "tests"} & set(name.split("/")[:-1])
    for name in lisp_files("."):
        if name.split("/")[0] in DIRECTORIES and kept(name):
            yield name
    if packages:
        base = packages_directory()
        if not os.path.isdir(base):
            print(f"{base}/ is not there: the package repositories are left out", file=sys.stderr)
        for root in package_roots():
            for name in lisp_files(root):
                if kept(name):
                    yield os.path.join(base, root.name, name)


def tree_definitions(packages):
    """A list of (file, name, parameters, body) for each defun, defmacro and defmethod of the tree, where
    PARAMETERS is the text of its lambda list and BODY the list of its body forms as text, docstring left out. The
    forms are read with split_form."""
    found = []
    pattern = definition_pattern(TREE_DEFINERS)
    for path in source_files(packages):
        text = read_text(path)
        for match in pattern.finditer(text):
            elements = split_form(text, match.start())
            lambda_list = next((n for n, e in enumerate(elements[2:], 2) if e.startswith("(")), None)
            if lambda_list is None:
                continue
            body = elements[lambda_list + 1:]
            if len(body) > 1 and body[0].startswith('"'):
                body = body[1:]
            found.append((path, match.group(2).lower(), elements[lambda_list], body))
    return found


def tokens_of(text):
    """The tokens of TEXT without comments, a string being one token and the quote marks before an atom one more."""
    found = []
    for _, token in read_tokens(text):
        if is_comment(token):
            continue
        marks = QUOTES.match(token)
        if marks and 0 < marks.end() < len(token) and not token.startswith(("#\\", '"')):
            found += [marks.group(), token[marks.end():]]
        else:
            found.append(token)
    return found


def local_names(parameters, tokens):
    """The names the code binds itself, as a set: its parameters, and what let, dolist, loop and the like name (not
    what their init forms say)."""
    names = {t.lower() for t in tokens_of(parameters) if t not in "()" and not t.startswith("&")}
    for i, token in enumerate(tokens):
        head = token.lower()
        if i and tokens[i - 1] == "(" and head in BINDERS and i + 1 < len(tokens) and tokens[i + 1] == "(":
            if head in ("let", "let*"):
                # (let ((a 1) b) ...): a name is the first token of a binding, or a token standing alone
                depth, j = 0, i + 1
                while j < len(tokens):
                    t = tokens[j]
                    depth += 1 if t == "(" else -1 if t == ")" else 0
                    if depth <= 0:
                        break
                    if t not in "()" and depth == 1:
                        names.add(t.lower())
                    elif t == "(" and depth == 2 and tokens[j + 1] not in "()":
                        names.add(tokens[j + 1].lower())
                    j += 1
            elif head in ("multiple-value-bind", "destructuring-bind", "lambda"):
                # every name in the first list
                depth, j = 0, i + 1
                while j < len(tokens):
                    t = tokens[j]
                    depth += 1 if t == "(" else -1 if t == ")" else 0
                    if depth <= 0:
                        break
                    if t not in "()":
                        names.add(t.lower())
                    j += 1
            elif i + 2 < len(tokens) and tokens[i + 2] not in "()":
                # (dolist (x list) ...): the first token of the list
                names.add(tokens[i + 2].lower())
        elif head in ("for", "with", "as") and i and tokens[i - 1] != "(" and i + 1 < len(tokens):
            nxt = tokens[i + 1]
            if nxt == "(":
                j = i + 2
                while j < len(tokens) and tokens[j] != ")":
                    names.add(tokens[j].lower())
                    j += 1
            else:
                names.add(nxt.lower())
    return {n for n in names if re.match(r"^[a-z][^:]*$", n) and n not in ("nil", "t")}


def normalised(parameters, body):
    """The tokens of BODY (a list of forms as text) with each local name replaced by v and the number of its first
    use, each string by S, each number by N and each character by C, package prefixes dropped."""
    tokens = tokens_of(" ".join(body))
    names = local_names(parameters, tokens)
    numbered, out = {}, []
    for token in tokens:
        if token.startswith('"'):
            out.append("S")
        elif token.startswith("#\\"):
            out.append("C")
        elif NUMBER.match(token):
            out.append("N")
        else:
            word = token.lower()
            if word in names:
                out.append("v%d" % numbered.setdefault(word, len(numbered)))
            else:
                out.append(word.rsplit(":", 1)[-1] if not word.startswith((":", "#")) else word)
    return out


def runs_of(tokens, run=RUN):
    """The set of the runs of RUN successive tokens."""
    return {tuple(tokens[i:i + run]) for i in range(len(tokens) - run + 1)}


def alike_bodies(packages, threshold):
    """A list of (score, definition, definition) for the pairs of definitions, each (file, name), whose bodies share
    at least THRESHOLD percent of their runs of tokens, best first. A definition and one of the same name in the same
    file (the methods of a generic function) are not a pair. Short bodies (under SHORTEST_BODY tokens) are compared
    by shorter runs and only with each other, so that a short function is not lost beside a long one."""
    definitions = []
    for path, name, parameters, body in tree_definitions(packages):
        tokens = normalised(parameters, body)
        if len(tokens) >= SHORTEST_BODY:
            definitions.append((path, name, runs_of(tokens)))
        elif len(tokens) >= SHORT_BODY:
            definitions.append((path, name, {("short",) + run for run in runs_of(tokens, SHORT_RUN)}))
    holders = {}
    for n, (_, _, runs) in enumerate(definitions):
        for run in runs:
            holders.setdefault(run, []).append(n)
    shared = {}
    for numbers in holders.values():
        if 2 <= len(numbers) <= COMMON_RUN:
            for a in range(len(numbers)):
                for b in range(a + 1, len(numbers)):
                    pair = (numbers[a], numbers[b])
                    shared[pair] = shared.get(pair, 0) + 1
    found = []
    for (a, b), common in shared.items():
        (file_a, name_a, runs_a), (file_b, name_b, runs_b) = definitions[a], definitions[b]
        if (file_a, name_a) == (file_b, name_b) or common * 100 < threshold * min(len(runs_a), len(runs_b)):
            continue
        score = 100.0 * len(runs_a & runs_b) / len(runs_a | runs_b)
        if score >= threshold:
            found.append((score, (file_a, name_a), (file_b, name_b)))
    return sorted(found, key=lambda f: (-f[0], f[1], f[2]))


KEPT_APART = "test/api/kept-apart.txt"
# The most pairs asked of the model; the filters below take some away.
PAIR_LIMIT = 50000


def kept_apart():
    """The pairs of names KEPT_APART lists as judged distinct, as a set of frozensets of two names."""
    if not os.path.exists(KEPT_APART):
        return set()
    pairs = set()
    for line in read_text(KEPT_APART).splitlines():
        words = line.split()
        if len(words) >= 2 and not line.startswith(";"):
            pairs.add(frozenset((words[0].lower(), words[1].lower())))
    return pairs


# Name parts that say opposite ends of one thing: a pair differing only by such parts is two directions or two
# ends of one job, written twice on purpose.
MIRRORS = (("forward", "backward", "forwards", "backwards"), ("next", "previous", "prev"),
           ("start", "end", "begin", "beginning", "stop"), ("before", "after"),
           ("up", "down", "upward", "downward"), ("left", "right"), ("first", "second", "last"),
           ("open", "close", "opening", "closing"), ("encode", "decode"), ("get", "set"), ("push", "pop"),
           ("in", "out"), ("top", "bottom"), ("enable", "disable"), ("show", "hide", "leave"),
           ("add", "remove"), ("save", "load", "restore"), ("min", "max"), ("increase", "decrease"),
           ("later", "earlier"), ("clockwise", "anticlockwise"), ("here", "elsewhere"),
           ("day", "week", "month", "year"),
           ("yes", "no"), ("on", "off"), ("lf", "cr", "crlf"), ("inner", "outer"), ("more", "less"))
MIRROR_OF = {word for group in MIRRORS for word in group}


def mirrored(a, b):
    """True when the names A and B are the same once the parts that name an end or a direction (forward, next,
    start, day) are taken out, and whatever the order of the rest (byte->char, char->byte)."""
    def parts(name):
        """The words of NAME, sorted, without those that name an end or a direction."""
        return sorted(p for p in re.split(r"[-:>*+/<=\s]+", name.split(":")[-1]) if p and p not in MIRROR_OF)
    return parts(a) == parts(b)


def same_thing(a, b):
    """True when definitions A and B, (file, name, ...) tuples, are no pair worth a look: the same name (the methods
    of a generic function), a function and its setf, or two mirrored names."""
    def unwrap(name):
        """NAME, or the name inside it when it is (setf NAME)."""
        return re.sub(r"^\(setf\s+(\S+?)\)$", r"\1", name)
    return unwrap(a[1]) == unwrap(b[1]) or mirrored(unwrap(a[1]), unwrap(b[1]))


def body_facts(packages, wanted):
    """A dict of ((file, name), (file, name)) to (score, linked) for each pair in WANTED, a list of two such keys:
    SCORE is the --bodies score (a percentage), or None where a body is too short to compare; LINKED is true when
    the body of one names the other (a caller and what it calls are layers, not copies). Where a name has several
    methods the best score counts."""
    keys = {key for pair in wanted for key in pair}
    runs, called = {}, {}
    for path, name, parameters, body in tree_definitions(packages):
        if (path, name) in keys:
            tokens = normalised(parameters, body)
            if len(tokens) >= SHORTEST_BODY:
                runs.setdefault((path, name), []).append(runs_of(tokens))
            called.setdefault((path, name), set()).update(
                t.lower().lstrip("#'").rsplit(":", 1)[-1] for t in tokens_of(" ".join(body)))
    facts = {}
    for a, b in wanted:
        best = max((100.0 * len(x & y) / len(x | y) for x in runs.get(a, []) for y in runs.get(b, [])), default=None)
        facts[(a, b)] = (best, b[1] in called.get(a, ()) or a[1] in called.get(b, ()))
    return facts


def mentions(line, name):
    """True when the corpus LINE (a name and a docstring) names NAME as a word, whatever the case."""
    return re.search(r"(?<![\w*+<>=/-])" + re.escape(name) + r"(?![\w*+<>=/-])", line, re.I) is not None


def alike_meaning(corpus, found, apart, packages):
    """The pairs of FOUND, a list of (cosine, i, j) over CORPUS, that stay after the noise filters and APART, a set
    of frozensets of names, as a list of (rank, cosine, body score or None, definition, definition) with the
    definitions as (file, name, line); best first. Left out as well: pairs where one docstring or body names the
    other definition (layers, not copies) and pairs of one file whose bodies are too short to compare."""
    kept = []
    for cosine, i, j in found:
        a, b = corpus[i], corpus[j]
        if (same_thing(a, b) or frozenset((a[1], b[1])) in apart or mentions(a[2].split(": ", 1)[-1], b[1])
                or mentions(b[2].split(": ", 1)[-1], a[1])):
            continue
        kept.append((cosine, (a[0], a[1], a[3]), (b[0], b[1], b[3])))
    facts = body_facts(packages, [[(a[0], a[1]), (b[0], b[1])] for _, a, b in kept])
    ranked = []
    for cosine, a, b in kept:
        body, linked = facts[((a[0], a[1]), (b[0], b[1]))]
        # two short definitions of one file are sibling commands or accessors: little to merge
        if not linked and (body is not None or a[0] != b[0]):
            ranked.append((cosine + 0.2 * (body or 0) / 100, cosine, body, a, b))
    return sorted(ranked, key=lambda r: (-r[0], r[3], r[4]))


def report_alike_meaning(packages, threshold, top):
    """Print the pairs of definitions alike in name and docstring by meaning, TOP of them, the count first."""
    run_with, reason = meaning.command()
    if run_with is None:
        print(f"no meaning model here: {reason}")
        return
    corpus = meaning_corpus(packages, plain=True)
    answer = ask_model({"corpus": [c[2] for c in corpus], "pairs": threshold, "limit": PAIR_LIMIT},
                       "the alike-by-meaning list is left out")
    if answer is None:
        print("no meaning model here: it could not be run")
        return
    ranked = alike_meaning(corpus, answer["pairs"], kept_apart(), packages)
    print(f"{len(ranked)} pairs of definitions alike by meaning (cosine {threshold:g} or more), "
          f"{min(top, len(ranked))} shown")
    for _, cosine, body, (file_a, name_a, line_a), (file_b, name_b, line_b) in ranked[:top]:
        shown = "body  - " if body is None else f"body {body:3.0f}"
        print(f"  {cosine:.3f}  {shown}  {name_a}  {file_a}:{line_a}  {name_b}  {file_b}:{line_b}")


def pass_throughs(packages):
    """A list of (file, name, target) for each function whose one body form calls TARGET with its required and
    optional parameters in the order given, or with apply and its rest parameter after them."""
    found = []
    for path, name, parameters, body in tree_definitions(packages):
        body = [b for b in body if not b.startswith("(declare")]
        if len(body) != 1 or not body[0].startswith("(") or name.startswith("("):
            continue
        parts = [t for t in tokens_of(parameters) if t not in "()"]
        call = list(tokens_of(body[0]))
        if any(t.startswith("&") and t.lower() not in ("&optional", "&rest") for t in parts) or call.count("(") != 1:
            continue
        words = [t.lower() for t in call[1:-1]]
        arguments = [p.lower() for p in parts if p.lower() not in ("&optional", "&rest")]
        if len(words) > 1 and words[0] == "apply" and "&rest" in [p.lower() for p in parts]:
            # the function's quote marks are a token of their own
            words = [w for i, w in enumerate(words[1:]) if i or w not in ("#'", "'")]
        if words and words[1:] == arguments and words[0] != name and not words[0].startswith(("'", "#")):
            found.append((path, name, words[0]))
    return found


def report_alike(packages, threshold):
    """Print the alike bodies, one pair to a line with the score."""
    pairs = alike_bodies(packages, threshold)
    print(f"{len(pairs)} pairs of definitions with alike bodies (score {threshold:g} or more)")
    for score, (file_a, name_a), (file_b, name_b) in pairs:
        print(f"  {score:5.1f}  {name_a}  {file_a}  {name_b}  {file_b}")


def report_pass_through(packages):
    """Print the pass-through functions: those nothing lists as exported first, then the exported ones."""
    exported = {e["name"] for e in read_index() if not e["internal"]}
    found = pass_throughs(packages)
    def kept(name):
        """True when NAME, written with its package or without, is exported, as the reuse index lists it."""
        return name.split(":")[-1] in exported
    internal = [f for f in found if not kept(f[1])]
    api = [f for f in found if kept(f[1])]
    print(f"{len(internal)} functions that only call another with their own arguments")
    for path, name, target in internal:
        print(f"  {name}  {path}  calls {target}")
    print(f"{len(api)} more are exported in the reuse index, an interface kept on purpose")
    for path, name, target in api:
        print(f"  {name}  {path}  calls {target}")


USAGE = ("usage: tools/possible-copies.sh [--meaning] BASE [HEAD] | --bodies [--packages] [--threshold SCORE] "
         "| --pass-through [--packages] | --where DESCRIPTION... "
         "| --alike-meaning [--packages] [--threshold COSINE] [--top N]")


def report_added(base, head, with_meaning):
    """Print, under each definition the changes from BASE to HEAD (the working tree when None) add, the entries of
    the reuse index nearest to it by words, and with WITH_MEANING those of the whole tree nearest by meaning."""
    entries = read_index()
    frequency = {}
    for entry in entries:
        for term in entry["terms"]:
            frequency[term] = frequency.get(term, 0) + 1
    scale = RAREST / math.log(len(entries))
    weight = {t: scale * math.log(len(entries) / n) for t, n in frequency.items()}
    added = added_definitions(base, head)
    if with_meaning and not added:
        print(f"no definitions added since {base}")
    corpus = meaning_corpus() if with_meaning and added else []
    meant = by_meaning(corpus, [f"{name}: {doc}" for _, name, doc in added], MEANING_SHOWN) if corpus else None
    for number, (path, name, doc) in enumerate(added):
        terms = sentence_words(doc) | name_parts(name)
        for term in terms:
            weight.setdefault(term, RAREST)
        near = sorted(((score(e, terms, weight, doc), e) for e in entries
                       if (e["file"], e["name"]) != (path, name)),
                      key=lambda pair: (-pair[0], pair[1]["name"]))
        near = [pair for pair in near[:SHOWN] if pair[0] >= MINIMUM]
        close = [(points, corpus[i]) for points, i in meant[number] if corpus[i][:2] != (path, name)][:SHOWN] \
            if meant else []
        if not near and not close:
            continue
        print(f"{path}  {name}")
        if meant:
            print("  by words:")
        for points, entry in near:
            print(f"  {points:5.1f}  {entry['name']}  {entry['file']}")
        if close:
            print("  by meaning:")
            for points, (file, other, *_) in close:
                print(f"  {points:5.3f}  {other}  {file}")


def main(argv):
    """Make the report ARGV, the command line without the program's name, asks for; return the exit status."""
    if argv[:1] == ["--where"]:
        return report_where(argv[1:]) if argv[1:] else sys.exit("usage: --where DESCRIPTION...")
    options = {a for a in argv if a in ("--bodies", "--pass-through", "--packages", "--meaning", "--alike-meaning")}
    threshold = 0.85 if "--alike-meaning" in options else 60.0
    top = 100
    for flag in ("--threshold", "--top"):
        if flag in argv:
            at = argv.index(flag)
            try:
                value = argv[at + 1]
                if flag == "--top":
                    top = int(value)
                else:
                    threshold = float(value)
            except (IndexError, ValueError):
                sys.exit(f"{flag} needs a number. {USAGE}")
            argv = argv[:at] + argv[at + 2:]
    if "--alike-meaning" in options:
        return report_alike_meaning("--packages" in options, threshold, top)
    argv = [a for a in argv if a not in options]
    if "--bodies" in options:
        return report_alike("--packages" in options, threshold)
    if "--pass-through" in options:
        return report_pass_through("--packages" in options)
    if not 1 <= len(argv) <= 2:
        sys.exit(USAGE)
    return report_added(argv[0], argv[1] if len(argv) > 1 else None, "--meaning" in options)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
