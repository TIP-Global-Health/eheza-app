#!/bin/bash
# Post a drafted review of a PR's QA report as a comment and print the comment's URL.
#
#   bash .claude/skills/qa-tester/scripts/post-qa-review.sh <pr> <review.md>
#
# Refuses a review that does not open with the review caption, has no "Verdict:" line,
# or does not name the report and commit it reviewed. An incomplete one must list at
# least one numbered finding, since the re-test is scoped from them.

set -eu

pr=${1:?usage: $0 <pr> <review.md>}
file=${2:?usage: $0 <pr> <review.md>}
caption='**QA report review**'

[ -s "$file" ] || { echo "empty or missing: $file" >&2; exit 1; }
first=$(grep -m1 -v '^[[:space:]]*$' "$file")
if [ "$first" != "$caption" ]; then
  echo "the review's first line must be exactly, with no '>' in front: $caption" >&2
  exit 1
fi
if ! grep -qE '^Reviewed report [0-9]+ at `[0-9a-f]{7,40}`' "$file"; then
  echo 'the review must have a line "Reviewed report <comment-id> at `<commit>`"' >&2
  exit 1
fi
verdict=$(sed -n 's/^Verdict: \(approved\|incomplete\)\b.*/\1/p' "$file" | head -1)
if [ -z "$verdict" ]; then
  echo 'the review must have a line "Verdict: approved" or "Verdict: incomplete"' >&2
  exit 1
fi
if [ "$verdict" = incomplete ] && ! grep -qE '^\*\*Finding [0-9]+' "$file"; then
  echo 'an incomplete review must list its findings, each opening "**Finding <n> — row <r>:**"' >&2
  exit 1
fi

gh pr comment "$pr" -R TIP-Global-Health/eheza-app --body-file "$file"
