#!/usr/bin/env python3
"""List what a release holds in the open develop -> main pull request.

  .claude/scripts/release-content.py            rebuild the list and save it
  .claude/scripts/release-content.py --dry-run  show what would change

Lists every pull request merged into develop and not yet in main, newest first.
Only the text between the two markers is replaced.
"""

import json
import re
import subprocess
import sys

REPO = "TIP-Global-Health/eheza-app"
START = "<!-- release-content:start -->"
END = "<!-- release-content:end -->"
FOOTER = "🤖 Generated with [Claude Code]"


def run(*command, stdin=None):
    return subprocess.run(
        command, input=stdin, capture_output=True, text=True, check=True
    ).stdout


def merged_pull_requests():
    run("git", "fetch", "-q", "origin", "main", "develop")
    log = run(
        "git", "log", "--merges", "--format=%s%x1f%b%x1e", "origin/main..origin/develop"
    )
    lines = []
    for record in log.split("\x1e"):
        subject, _, body = record.strip().partition("\x1f")
        match = re.match(r"Merge pull request #(\d+) ", subject)
        if match:
            title = body.strip().split("\n")[0] or "(no title)"
            lines.append(f"- {title} (#{match.group(1)})")
    return lines


def with_section(body, section):
    if body.count(START) != body.count(END) or body.count(START) > 1:
        sys.exit("release-content: the markers are broken, fix them by hand.")
    if START in body:
        before, rest = body.split(START)
        if END not in rest:
            sys.exit("release-content: the end marker comes before the start marker.")
        return before + section + rest.split(END)[1]
    before, footer, after = body.partition(FOOTER)
    text = before.rstrip() + "\n\n" + section
    return text + "\n\n" + footer + after if footer else text + "\n"


def main():
    dry_run = sys.argv[1:] == ["--dry-run"]
    if sys.argv[1:] and not dry_run:
        sys.exit(__doc__)

    pulls = json.loads(
        run("gh", "api", f"repos/{REPO}/pulls?state=open&base=main&head=TIP-Global-Health:develop")
    )
    if len(pulls) != 1:
        sys.exit(f"release-content: expected one open release PR, found {len(pulls)}.")
    number = pulls[0]["number"]

    lines = merged_pull_requests()
    if not lines:
        sys.exit("release-content: no merged pull requests found, nothing written.")
    section = "\n".join([START, "### Content of this release:", "", *lines, END])

    # Read right before writing, so an edit made meanwhile is kept.
    path = f"repos/{REPO}/pulls/{number}"
    body = (json.loads(run("gh", "api", path))["body"] or "").replace("\r\n", "\n")
    listed = body.partition(START)[2].partition(END)[0].split("\n")
    old = [line for line in listed if line.startswith("- ")]
    for line in lines:
        if line not in old:
            print("added:  ", line)
    for line in old:
        if line not in lines:
            print("removed:", line)

    new = with_section(body, section)
    if new == body:
        print(f"#{number}: up to date, {len(lines)} pull requests.")
    elif dry_run:
        print(f"#{number}: would list {len(lines)} pull requests. Nothing written.")
    else:
        run("gh", "api", path, "-X", "PATCH", "--input", "-", stdin=json.dumps({"body": new}))
        print(f"#{number}: lists {len(lines)} pull requests.")


if __name__ == "__main__":
    main()
