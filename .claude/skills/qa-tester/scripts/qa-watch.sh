#!/bin/bash
# The GitHub and environment side of the QA watch (`/loop /qa-tester watch`).
#
#   bash .claude/skills/qa-tester/scripts/qa-watch.sh next
#       prints "<pr> <label>" for the PR to run next, or nothing
#   bash .claude/skills/qa-tester/scripts/qa-watch.sh ready
#       fast-forwards the main tree's develop, then prints what stops a run on this
#       station, or "ready"
#   bash .claude/skills/qa-tester/scripts/qa-watch.sh next-review
#       prints "<pr> <label>" for the PR whose QA report is to be reviewed next, or
#       nothing. It first fast-forwards the main tree's develop, unless a QA run holds it
#   bash .claude/skills/qa-tester/scripts/qa-watch.sh label <pr> ready|running|passed|reviewing|approved|followup|blocked
#       gives the PR that QA label and removes the other QA labels; passed is QA Review,
#       a run that passed and waits for its report's review, which alone gives approved;
#       reviewing is QA Review Running
#   bash .claude/skills/qa-tester/scripts/qa-watch.sh last-report <pr>
#       prints "<comment-id> <tested-commit>" for this skill's newest report on the PR,
#       or nothing when QA has not reported on it yet
#   bash .claude/skills/qa-tester/scripts/qa-watch.sh last-review <pr>
#       prints "<comment-id> <verdict> <current|outdated> <rejections>" for the newest
#       review of the PR's QA report, or nothing. "current" means the report has not
#       changed since; <rejections> counts the reviews that found it incomplete

set -eu

repo=TIP-Global-Health/eheza-app
main=$(git -C "$(dirname "$0")" worktree list --porcelain | sed -n '1s/^worktree //p')

case ${1:-} in
  next)
    # A PR still labelled QA Running had its run end without a result, so it goes first.
    for l in 'QA Running' 'Ready for QA'; do
      n=$(gh pr list -R "$repo" --state open --label "$l" --json number \
        --jq 'map(.number) | sort | .[0] // empty')
      if [ -n "$n" ]; then echo "$n $l"; exit 0; fi
    done
    ;;

  next-review)
    # The review reads this skill's scripts from the main tree, so it wants origin's latest.
    # A QA run has a PR's files laid over that tree and gulp building it: leave it alone.
    testing=$(gh pr list -R "$repo" --state open --label 'QA Running' --json number --jq length)
    if [ "$testing" = 0 ] && [ "$(git -C "$main" branch --show-current)" = develop ] \
      && [ -z "$(git -C "$main" diff --cached --name-only)" ]; then
      git -C "$main" pull -q --ff-only origin develop 2>/dev/null \
        || echo "the main tree's develop cannot fast-forward to origin/develop" >&2
    fi
    # A PR still labelled QA Review Running had its review end without a verdict, so it goes first.
    for l in 'QA Review Running' 'QA Review'; do
      n=$(gh pr list -R "$repo" --state open --label "$l" --json number \
        --jq 'map(.number) | sort | .[0] // empty')
      if [ -n "$n" ]; then echo "$n $l"; exit 0; fi
    done
    ;;

  ready)
    problems=()
    branch=$(git -C "$main" branch --show-current)
    [ "$branch" = develop ] || problems+=("the main tree is on '$branch', not develop")
    staged=$(git -C "$main" diff --cached --name-only)
    [ -z "$staged" ] || problems+=("the main tree has staged files: $staged")
    # The run reads this skill from the main tree, so it must hold origin's latest develop.
    if [ ${#problems[@]} -eq 0 ]; then
      git -C "$main" pull -q --ff-only origin develop 2>/dev/null \
        || problems+=("the main tree's develop cannot fast-forward to origin/develop")
    fi
    port=$(sed -n 's/.*- \([0-9]*\):3000.*/\1/p' "$main/.ddev/docker-compose.client-http.yaml" 2>/dev/null | head -1)
    code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 5 "http://localhost:${port:-3000}/Main.js" || true)
    [ "$code" = 200 ] || problems+=("gulp does not serve Main.js on port ${port:-3000} (HTTP $code)")
    if [ ${#problems[@]} -eq 0 ]; then echo ready; else printf '%s\n' "${problems[@]}"; fi
    ;;

  label)
    pr=${2:?usage: $0 label <pr> ready|running|passed|reviewing|approved|followup|blocked}
    case ${3:-} in
      ready) want='Ready for QA' ;;
      running) want='QA Running' ;;
      passed) want='QA Review' ;;
      reviewing) want='QA Review Running' ;;
      approved) want='Approved by QA' ;;
      followup) want='QA Followup' ;;
      blocked) want='QA Blocked' ;;
      *) echo "unknown QA state: ${3:-}" >&2; exit 1 ;;
    esac
    have=$(gh api "repos/$repo/issues/$pr/labels" --jq '.[].name')
    while IFS= read -r l; do
      case $l in
        'Ready for QA' | 'QA Running' | 'Approved by QA' | 'QA Followup' | 'QA Blocked' | 'QA Review' | 'QA Review Running') ;;
        *) continue ;;
      esac
      [ "$l" = "$want" ] && continue
      gh api -X DELETE "repos/$repo/issues/$pr/labels/$(jq -rn --arg l "$l" '$l | @uri')" >/dev/null
    done <<<"$have"
    gh api "repos/$repo/issues/$pr/labels" -f "labels[]=$want" --jq '[.[].name] | join(", ")'
    ;;

  last-report)
    pr=${2:?usage: $0 last-report <pr>}
    caption='**Manual tests executed using the QA Tester skill**'
    report=$(gh api --paginate "repos/$repo/issues/$pr/comments" \
      | jq -s --arg c "$caption" 'add | map(select(.body | startswith($c))) | last // empty')
    [ -n "$report" ] || exit 0
    id=$(jq -r .id <<<"$report")
    sha=$(jq -r .body <<<"$report" | sed -n 's/^Tested at `\([0-9a-f]\{7,40\}\)`.*/\1/p' | head -1)
    # A report from before the "Tested at" line: the PR's last commit made before its last edit.
    if [ -z "$sha" ]; then
      at=$(jq -r .updated_at <<<"$report")
      sha=$(gh api --paginate "repos/$repo/pulls/$pr/commits" 2>/dev/null \
        | jq -rs --arg at "$at" 'add | map(select(.commit.committer.date <= $at)) | last | .sha // empty' | cut -c1-9)
      [ -z "$sha" ] || sha="$sha (inferred)"
    fi
    echo "$id $sha"
    ;;

  last-review)
    pr=${2:?usage: $0 last-review <pr>}
    comments=$(gh api --paginate "repos/$repo/issues/$pr/comments" | jq -s 'add')
    # A report edited after the review was written is one the review has not seen.
    jq -r --arg report '**Manual tests executed using the QA Tester skill**' \
      --arg review '**QA report review**' '
      (map(select(.body | startswith($review)))) as $reviews
      | (map(select(.body | startswith($report))) | last) as $r
      | ($reviews | last) as $v
      | if $v == null then empty else
          [ $v.id,
            ($v.body | capture("(?m)^Verdict: (?<v>approved|incomplete)").v // "unknown"),
            (if $r != null and $r.updated_at > $v.created_at then "outdated" else "current" end),
            ($reviews | map(select(.body | test("(?m)^Verdict: incomplete"))) | length)
          ] | join(" ")
        end' <<<"$comments"
    ;;

  *)
    sed -n '3,24p' "$0" >&2
    exit 1
    ;;
esac
