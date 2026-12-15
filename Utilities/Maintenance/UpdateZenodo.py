#!/usr/bin/env python3
"""Update and sort the creators list of the zenodo record.

Every person with at least MIN_COMMITS commits on HEAD is listed, ordered by
commit count. Counts come from `git shortlog`, so .mailmap decides who is one
person; an e-mail seen under two names is reported so it can be added to
.mailmap. Entries already in
.zenodo.json keep their ORCID and affiliation; people without an entry are
added by name only.

With --check the file is not written; the exit status is 1 when it differs.
"""
import argparse
import json
import re
import sys
import unicodedata
from pathlib import Path
from subprocess import run, PIPE

from fuzzywuzzy import fuzz

MIN_COMMITS = 10  # inclusive
MATCH_SCORE = 80  # token_sort_ratio must be greater than this
AMBIGUOUS_MARGIN = 5

# Not credited: anonymous or unidentifiable contributors, robots, and upstream trackers.
SKIP_NAMES = {
    "Albert GitHub",
    "HDF Group",
    "ITK Developers",
    "ITK Maintainer",
    "ITK Migration V4",
    "Kitware SysAdmin",
    "bvadmin",
}
SKIP_PATTERN = re.compile(r"Upstream|Robot|Maintainers|\[bot\]", re.IGNORECASE)

PARTICLES = {"da", "de", "del", "della", "di", "van", "von", "der", "den", "le", "la"}


def normalize(name):
    """Casefold, drop diacritics and punctuation: 'Zukić, D.' -> 'zukic d'."""
    decomposed = unicodedata.normalize("NFKD", name)
    stripped = "".join(c for c in decomposed if not unicodedata.combining(c))
    return " ".join(re.sub(r"[\W_]+", " ", stripped.casefold()).split())


SKIP_KEYS = {normalize(name) for name in SKIP_NAMES}


def is_skipped(name):
    return normalize(name) in SKIP_KEYS or bool(SKIP_PATTERN.search(name))


def decommify(name):
    return " ".join(name.split(", ")[::-1])


def commify(name):
    """'Hans J. Johnson' -> 'Johnson, Hans J.'; the family name is the last
    word plus any preceding particles ('van der Walt')."""
    words = name.split()
    if len(words) < 2:
        return name
    if any(w.isupper() and len(w) > 1 for w in words) and not all(
        w.isupper() for w in words
    ):
        words = [w.title() if w.isupper() and len(w) > 1 else w for w in words]
    split = len(words) - 1
    while split > 1 and words[split - 1].lower() in PARTICLES:
        split -= 1
    return f"{' '.join(words[split:])}, {' '.join(words[:split])}"


def read_people(git_root, report):
    """Return the people counted by `git shortlog`, which applies .mailmap.
    Names that differ only in case or diacritics are one person. An e-mail
    used under two names is reported, not merged: add it to .mailmap."""
    result = run(
        ["git", "-C", str(git_root), "shortlog", "-nse", "HEAD"],
        stdout=PIPE,
        check=True,
    )
    people = {}
    by_email = {}
    for line in result.stdout.decode("utf-8").splitlines():
        match = re.match(r"\s*(\d+)\t(.*?) <(.*)>$", line)
        if not match or is_skipped(match.group(2)):
            continue
        count, name, email = int(match.group(1)), match.group(2), match.group(3).lower()
        key = normalize(name)
        person = people.setdefault(key, {"count": 0, "names": {}})
        person["count"] += count
        person["names"][name] = person["names"].get(name, 0) + count
        if not email.endswith("(none)"):
            by_email.setdefault(email, {})[key] = person

    for email, group in by_email.items():
        if len(group) > 1 and sum(p["count"] for p in group.values()) >= MIN_COMMITS:
            names = sorted(n for p in group.values() for n in p["names"])
            report.append(f"Same e-mail {email} under {names}; add to .mailmap")
    return sorted(people.values(), key=lambda p: -p["count"])


def best_creator(person, creator_keys):
    """Return (creator name, score, runner-up score) for the best match of any
    of the person's names, or (None, 0, 0)."""
    scores = []
    for creator, key in creator_keys.items():
        score = max(
            (
                100
                if normalize(name) == key
                else fuzz.token_sort_ratio(normalize(name), key)
            )
            for name in person["names"]
        )
        scores.append((score, creator))
    scores.sort(reverse=True)
    if not scores or scores[0][0] <= MATCH_SCORE:
        return None, 0, 0
    runner_up = scores[1][0] if len(scores) > 1 else 0
    return scores[0][1], scores[0][0], runner_up


def build_creators(zenodo, people, report):
    creator_map = {decommify(c["name"]): c for c in zenodo.get("creators", [])}
    creator_keys = {name: normalize(name) for name in creator_map}

    ranked = {}  # creator name -> (count, entry)
    for person in people:
        display = max(person["names"], key=lambda n: (person["names"][n], len(n)))
        creator, score, runner_up = best_creator(person, creator_keys)
        if creator is not None:
            if score - runner_up < AMBIGUOUS_MARGIN:
                report.append(f"Ambiguous match, check: {display!r} -> {creator!r}")
            if creator in ranked:
                report.append(f"Counts combined for {creator!r}: also {display!r}")
            count = ranked.get(creator, (0, None))[0] + person["count"]
            ranked[creator] = (count, creator_map[creator])
            if count < MIN_COMMITS:
                report.append(f"Kept below {MIN_COMMITS} commits: {creator} ({count})")
        elif person["count"] >= MIN_COMMITS and len(display.split()) < 2:
            report.append(
                f"Needs a full name, not added: {display!r} ({person['count']})"
            )
        elif person["count"] >= MIN_COMMITS:
            entry = {"name": commify(display)}
            ranked[display] = (person["count"], entry)
            report.append(f"Added: {entry['name']} ({person['count']} commits)")
            if len(display.split()) > 2:
                report.append(f"Check the name form: {entry['name']!r}")

    ordered = sorted(ranked.items(), key=lambda item: (-item[1][0], item[0]))
    creators = [entry for _, (_, entry) in ordered]
    for name, entry in creator_map.items():
        if name not in ranked:
            report.append(f"No matching commits, kept last: {name}")
            creators.append(entry)
    return creators


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument(
        "--check",
        action="store_true",
        help="do not write; exit 1 if .zenodo.json would change",
    )
    args = parser.parse_args(argv)

    git_root = Path(
        run(["git", "rev-parse", "--show-toplevel"], stdout=PIPE, check=True)
        .stdout.decode()
        .strip()
    )
    zenodo_file = git_root / ".zenodo.json"
    original = zenodo_file.read_text(encoding="utf-8") if zenodo_file.exists() else ""
    zenodo = json.loads(original) if original else {}

    report = []
    zenodo["creators"] = build_creators(zenodo, read_people(git_root, report), report)
    updated = f"{json.dumps(zenodo, indent=2, ensure_ascii=False)}\n"

    for line in report:
        print(line)
    if args.check:
        if updated != original:
            print(f"{zenodo_file} is out of date; run {Path(__file__).name}")
            return 1
        return 0
    zenodo_file.write_text(updated, encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
