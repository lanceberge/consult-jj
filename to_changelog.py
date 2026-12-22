#!/usr/bin/env python3
import argparse
import re
import subprocess
import sys


def main():
    parser = argparse.ArgumentParser(
        description="Print a Markdown changelog from jj commit subjects."
    )
    parser.add_argument(
        "revset",
        nargs="?",
        default="latest(tags() & ::master)..master",
        help="jj revision set (default: latest tag on master through master)",
    )
    args = parser.parse_args()
    result = subprocess.run(
        [
            "jj",
            "log",
            "--no-graph",
            "--color",
            "never",
            "-r",
            args.revset,
            "-T",
            r'description.first_line() ++ "\n"',
        ],
        stdout=subprocess.PIPE,
        encoding="utf-8",
    )
    if result.returncode:
        return result.returncode

    changelog = format_changelog(result.stdout.splitlines())
    if changelog:
        print(changelog)
    return 0


def format_changelog(subjects):
    headings = {"feat": "Features", "minor": "Minor", "fix": "Fixes"}
    sections = {heading: [] for heading in headings.values()}
    for subject in subjects:
        subject = re.sub(r"(?:\s+\(#[0-9]+\))+$", "", subject.strip())
        if subject.startswith("fix(ci):"):
            continue
        match = re.fullmatch(r"(feat|minor|fix)(?:\([^)]+\))?:\s*(.+)", subject)
        if match:
            kind, message = match.groups()
            sections[headings[kind]].append(f"- {message}")
    return "\n\n".join(
        "\n".join([f"## {heading}", *items])
        for heading, items in sections.items()
        if items
    )


if __name__ == "__main__":
    sys.exit(main())
