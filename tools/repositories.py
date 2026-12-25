# tools/repositories.py --- Find the package repositories beside this checkout, and report over repositories.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""Where the package repositories are and which files they keep, and the one way the report scripts of tools/
print what they find in them."""
import subprocess
import sys
from pathlib import Path


def packages_directory():
    """The directory of the package repositories, relative to this checkout: beside it, or beside the one it is a
    worktree of, four directories up when it lies in the repository; the first when neither is there."""
    here = Path(__file__).resolve().parent.parent
    beside, above = "../tuatara-packages", "../../../../tuatara-packages"
    return above if (here / above).is_dir() and not (here / beside).is_dir() else beside


def package_roots():
    """The package repositories beside this checkout (PACKAGES_DIRECTORY), in name order. Only repositories of
    their own, with a .git directory: the worktrees of their branches, which have a .git file, are left out."""
    beside = (Path(__file__).resolve().parent.parent / packages_directory()).resolve()
    return sorted(p for p in beside.glob("tuatara-*") if (p / ".git").is_dir())


def text_lines(text):
    """The lines of TEXT as the editor counts them: cut at the line feed only, not at the form feed, the
    separators and other characters str.splitlines cuts at; an ending line feed starts no further line."""
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return lines


def tracked_files(root, everything_without_git=False):
    """The files ROOT's repository keeps, as relative path strings in order. When git cannot list them (ROOT is no
    repository, git says its owner is another, git is missing) every file under ROOT if EVERYTHING_WITHOUT_GIT, else
    OSError saying what git said, so that a report over nothing is not taken for a clean one."""
    done = subprocess.run(["git", "-C", str(root), "ls-files", "-z"], capture_output=True)
    if done.returncode == 0:
        return sorted(name for name in done.stdout.decode().split("\0") if name)
    if everything_without_git:
        root = Path(root)
        return sorted(str(p.relative_to(root)) for p in root.rglob("*") if p.is_file() and ".git" not in p.parts)
    raise OSError(f"git ls-files failed in {root}: {done.stderr.decode(errors='replace').strip()}")


def lisp_files(root):
    """The Lisp files ROOT's repository keeps, as relative paths, without its tests (test/ and a package's
    test.lisp); OSError when git cannot list them (TRACKED_FILES)."""
    return [n for n in tracked_files(root)
            if n.endswith(".lisp") and not n.startswith("test/") and n != "test.lisp"]


def report_roots(argv):
    """The repositories a report's command line ARGV names: each argument that is no option, else the current
    directory, and with --packages the package repositories beside this checkout after them."""
    roots = [Path(a) for a in argv if not a.startswith("--")] or [Path(".")]
    return roots + package_roots() if "--packages" in argv else roots


def report(argv, files, find, total):
    """Print a report over the repositories the command line ARGV names (REPORT_ROOTS) and return its exit status,
    2 when one is not a directory, its files cannot be listed or it has none to read, else 0. For each repository
    FILES gives the relative paths of its files to read, and FIND, given a file's path (the repository's joined to
    it) and its text, the rows found in it, each a string. Each row is printed as REPOSITORY/PATH:ROW, or with
    --summary each file's count, then the count of all of them followed by TOTAL, the words that say what was
    counted."""
    count = 0
    for root in report_roots(argv):
        if not root.is_dir():
            print(f"{Path(sys.argv[0]).name}: {root} is not a directory", file=sys.stderr)
            return 2
        label = root.resolve().name
        try:
            names = files(root)
        except OSError as error:
            print(f"{Path(sys.argv[0]).name}: {error}", file=sys.stderr)
            return 2
        if not names:
            print(f"{Path(sys.argv[0]).name}: {root} has no file to look at", file=sys.stderr)
            return 2
        for name in names:
            try:
                text = (root / name).read_text(encoding="utf-8")
            except (OSError, UnicodeDecodeError) as error:
                print(f"{Path(sys.argv[0]).name}: {label}/{name} not looked at: {error}", file=sys.stderr)
                continue
            found = find(root / name, text)
            count += len(found)
            if "--summary" in argv and found:
                print(f"{len(found):6d} {label}/{name}")
            elif "--summary" not in argv:
                for row in found:
                    print(f"{label}/{name}:{row}")
    print(f"{count} {total}")
    return 0
