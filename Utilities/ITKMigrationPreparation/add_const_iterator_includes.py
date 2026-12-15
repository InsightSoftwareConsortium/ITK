#!/usr/bin/env python3
"""Add the missing ``#include "itkFooConstIterator.h"`` for read-only iterators.

In ITK 6 each read-only iterator class, such as
``itk::ImageRegionConstIterator``, is defined in its own header,
``itkImageRegionConstIterator.h``. Until ITK 6 the non-const iterator derived
from its read-only counterpart, so including ``itkImageRegionIterator.h`` also
provided ``ImageRegionConstIterator``. That transitive include is kept for
backward compatibility, but it is removed when ``ITK_FUTURE_LEGACY_REMOVE`` is
ON.

This script adds the include to every C++ file that uses one of those classes
without including its header. An include counts only for later uses in the same
``#if`` branch or one nested inside it, so an include that only some platforms
see does not cover an unconditional use. The new include goes right after the
file's include of the non-const counterpart when that include covers every use,
and otherwise after the last unconditional include before the first line of
code. Code under ``#if 0``, ``#if (0)``, or ``#elif 0`` and forward declarations
are not uses. Run it from the root of any project that uses ITK:

    python3 add_const_iterator_includes.py [--dry-run] [paths ...]

It exits with status 1 when a file needs a hand edit, and lists that file. A
file that is not UTF-8 is listed, never changed.
"""

import argparse
import re
import sys
from pathlib import Path

CONST_ITERATORS = (
    "FrequencyFFTLayoutImageRegionConstIteratorWithIndex",
    "FrequencyHalfHermitianFFTLayoutImageRegionConstIteratorWithIndex",
    "FrequencyImageRegionConstIteratorWithIndex",
    "FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex",
    "ImageConstIterator",
    "ImageConstIteratorWithIndex",
    "ImageLinearConstIteratorWithIndex",
    "ImageRandomConstIteratorWithIndex",
    "ImageRandomNonRepeatingConstIteratorWithIndex",
    "ImageRegionConstIterator",
    "ImageRegionConstIteratorWithIndex",
    "ImageRegionExclusionConstIteratorWithIndex",
    "ImageRegionReverseConstIterator",
    "ImageReverseConstIterator",
    "ImageScanlineConstIterator",
    "ImageSliceConstIteratorWithIndex",
    "LineConstIterator",
    "PathConstIterator",
    "ReflectiveImageRegionConstIterator",
)

SUFFIXES = {".h", ".hxx", ".txx", ".hpp", ".hh", ".cxx", ".cpp", ".cc", ".c++", ".in"}

USE_PATTERNS = {cls: re.compile(rf"\b{cls}\b") for cls in CONST_ITERATORS}
FORWARD_PATTERNS = {cls: re.compile(rf"\bclass\s+{cls}\s*;") for cls in CONST_ITERATORS}
DEFINITION_PATTERNS = {
    cls: re.compile(rf"\bclass\s+(?:\w+\s+)?{cls}\s*[:{{]") for cls in CONST_ITERATORS
}
COMMENT_OR_STRING = re.compile(
    r'//[^\n]*|/\*.*?\*/|"(?:\\.|[^"\\\n])*"|\'(?:\\.|[^\'\\\n])*\'', re.S
)
INCLUDE_LINE = re.compile(r'^(\s*#\s*include\s*)([<"])([^>"]+)[>"]')
DIRECTIVE = re.compile(r"\s*#\s*(\w+)\s*(\w*)")
DEAD_BRANCH = re.compile(r"\s*#\s*(?:el)?if\s*\(?\s*0\s*\)?\s*$")
OPENERS = ("if", "ifdef", "ifndef")


def split_lines(text: str) -> list[str]:
    """Split on newlines only, keeping them; splitlines also splits on form feeds."""
    return re.findall(r"[^\n]*\n|[^\n]+$", text)


def included_header(line: str):
    """Return the base name of the header a line includes, or None."""
    m = INCLUDE_LINE.match(line)
    return m.group(3).rsplit("/", 1)[-1] if m else None


def blank_out(match: re.Match) -> str:
    """Replace a comment or literal with spaces, keeping its newlines."""
    return re.sub(r"[^\n]", " ", match.group(0))


def logical_starts(code_lines: list[str]) -> list[int]:
    """Map each line to the first line of its backslash-continued logical line."""
    starts: list[int] = []
    for i in range(len(code_lines)):
        continued = i > 0 and code_lines[i - 1].rstrip().endswith("\\")
        starts.append(starts[i - 1] if continued else i)
    return starts


def logical_end(code_lines: list[str], i: int) -> int:
    """Return the last line of the logical line that starts at line i."""
    while i + 1 < len(code_lines) and code_lines[i].rstrip().endswith("\\"):
        i += 1
    return i


def directives(code_lines: list[str], starts: list[int]) -> dict:
    """Map each directive's line to its (keyword, first word)."""
    found = {}
    for i, line in enumerate(code_lines):
        m = DIRECTIVE.match(line) if starts[i] == i else None
        if m:
            found[i] = (m.group(1), m.group(2))
    return found


def include_guard(code_lines: list[str], starts: list[int], found: dict):
    """Return the #ifndef and #endif lines of the include guard, or ()."""
    items = [item for item in found.items() if item[1][0] != "pragma"]
    if (
        len(items) < 3
        or items[0][1][0] != "ifndef"
        or items[1][1] != ("define", items[0][1][1])
    ):
        return ()
    depth = 0
    for n, (i, (word, _)) in enumerate(items):
        depth += word in OPENERS
        depth -= word == "endif"
        if depth == 0:
            start = items[0][0]
            # A short #ifndef/#define block such as NOMINMAX holds no code.
            has_code = any(
                code_lines[k].strip() and starts[k] not in found
                for k in range(start + 1, i)
            )
            return (start, i) if n == len(items) - 1 or has_code else ()
    return ()


def scopes(code_lines: list[str]):
    """Return each line's stack of open #if branches, and the #if 0 branches."""
    starts = logical_starts(code_lines)
    found = directives(code_lines, starts)
    guard = include_guard(code_lines, starts, found)
    stack: list[int] = []
    dead = set()
    result: list[tuple] = []
    for i in range(len(code_lines)):
        if starts[i] != i:
            result.append(result[starts[i]])
            continue
        word = found.get(i, ("", ""))[0]
        if i in guard:
            word = ""
        if word in ("endif", "else", "elif") and stack:
            stack.pop()
        result.append(tuple(stack))
        if word in OPENERS + ("else", "elif"):
            stack.append(i)
            if DEAD_BRANCH.match(code_lines[i]):
                dead.add(i)
    return result, dead


def covers(include_scope: tuple, use_scope: tuple) -> bool:
    """True when an include in include_scope is seen by code in use_scope."""
    return use_scope[: len(include_scope)] == include_scope


def include_lines(lines: list[str], code_lines: list[str]):
    """Yield (index, match) for each #include outside a comment."""
    for i, line in enumerate(lines):
        m = INCLUDE_LINE.match(line)
        if m and DIRECTIVE.match(code_lines[i]):
            yield i, m


def insertion_index(lines, code_lines, scope, anchor_header, uses):
    """Return (index, line) for the new include, or None.

    The line holds a {} where the header name goes.
    """
    first_use = min(u for u, _ in uses)
    for i, m in include_lines(lines, code_lines):
        directory, _, name = m.group(3).rpartition("/")
        if (
            name == anchor_header
            and i < first_use
            and all(covers(scope[i], u) for _, u in uses)
        ):
            close = ">" if m.group(2) == "<" else '"'
            prefix = f"{directory}/" if directory else ""
            return i + 1, f"{m.group(1)}{m.group(2)}{prefix}{{}}{close}\n"
    starts = logical_starts(code_lines)
    found = directives(code_lines, starts)
    last_include = None
    guard_define = None
    opened_at = None
    for i, code in enumerate(code_lines):
        if starts[i] != i or not code.strip():
            continue
        word = found.get(i, ("", ""))[0]
        if i not in found:
            if not scope[i]:
                return last_include or guard_define or (i, '#include "{}"\n\n')
            if opened_at is not None:
                return last_include or guard_define or (opened_at, '#include "{}"\n\n')
            return None
        if scope[i]:
            continue
        if word == "include" and INCLUDE_LINE.match(lines[i]):
            last_include = (i + 1, '#include "{}"\n')
        elif word == "define" and guard_define is None:
            guard_define = (logical_end(code_lines, i) + 1, '\n#include "{}"\n')
        elif word in OPENERS and opened_at is None:
            opened_at = i
    return last_include or guard_define


def uncovered_uses(cls, lines, code_lines, scope, dead) -> list[tuple]:
    """Return (line, scope) of each use of cls that no earlier include covers."""
    header = f"itk{cls}.h"
    included = [
        (i, scope[i])
        for i, m in include_lines(lines, code_lines)
        if m.group(3).rsplit("/", 1)[-1] == header
    ]
    return [
        (i, scope[i])
        for i, code in enumerate(code_lines)
        if USE_PATTERNS[cls].search(FORWARD_PATTERNS[cls].sub("", code))
        and not dead.intersection(scope[i])
        and not any(j < i and covers(s, scope[i]) for j, s in included)
    ]


def process(path: Path, dry_run: bool):
    """Return (headers added, classes that need a hand edit)."""
    if path.suffix not in SUFFIXES:
        return [], []
    try:
        data = path.read_bytes()
    except OSError as error:
        print(f"{path}: cannot read ({error.strerror})", file=sys.stderr)
        return [], []
    try:
        original = data.decode("utf-8")
        utf8 = True
    except UnicodeDecodeError:
        # Latin-1 decodes any bytes, which is enough to find what is missing.
        original = data.decode("latin-1")
        utf8 = False
    # A byte order mark must stay first, so set it aside while lines are inserted.
    bom = "\ufeff" if original.startswith("\ufeff") else ""
    original = original[len(bom) :]
    newline = "\r\n" if "\r\n" in original else "\n"
    lines = split_lines(original)
    added = []
    by_hand = []
    for cls in CONST_ITERATORS:
        header = f"itk{cls}.h"
        code = COMMENT_OR_STRING.sub(blank_out, "".join(lines))
        if path.name == header or DEFINITION_PATTERNS[cls].search(code):
            continue
        code_lines = code.split("\n")
        scope, dead = scopes(code_lines)
        uses = uncovered_uses(cls, lines, code_lines, scope, dead)
        if not uses:
            continue
        anchor = f"itk{cls.replace('Const', '', 1)}.h"
        where = insertion_index(lines, code_lines, scope, anchor, uses)
        if where is None or not utf8:
            print(
                f'{path}: uses {cls}; add #include "{header}" by hand', file=sys.stderr
            )
            by_hand.append(cls)
            continue
        index, template = where
        # Keep several includes after one anchor in list order.
        while index < len(lines) and included_header(lines[index]) in added:
            index += 1
        lines.insert(index, template.format(header).replace("\n", newline))
        lines = split_lines("".join(lines))
        added.append(header)
    if added and not dry_run:
        path.write_bytes((bom + "".join(lines)).encode("utf-8"))
    return added, by_hand


def iter_files(paths):
    """Yield source files, skipping .git and build trees (with a CMakeCache.txt)."""
    for p in map(Path, paths):
        if p.is_file():
            yield p
            continue
        stack = [p]
        while stack:
            directory = stack.pop()
            if directory.name == ".git" or (directory / "CMakeCache.txt").exists():
                continue
            for entry in sorted(directory.iterdir()):
                if entry.is_dir() and not entry.is_symlink():
                    stack.append(entry)
                elif entry.is_file():
                    yield entry


def main() -> int:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "paths", nargs="*", default=["."], help="files or directories to update"
    )
    parser.add_argument(
        "--dry-run", action="store_true", help="report changes without writing"
    )
    args = parser.parse_args()

    files = 0
    includes = 0
    by_hand = 0
    for path in iter_files(args.paths):
        added, manual = process(path, args.dry_run)
        by_hand += len(manual)
        if added:
            files += 1
            includes += len(added)
            print(f"{path}: {', '.join(added)}")
    verb = "would add" if args.dry_run else "added"
    print(f"{verb} {includes} includes in {files} files", file=sys.stderr)
    if by_hand:
        print(f"{by_hand} includes need a hand edit (listed above)", file=sys.stderr)
    return 1 if by_hand else 0


if __name__ == "__main__":
    sys.exit(main())
