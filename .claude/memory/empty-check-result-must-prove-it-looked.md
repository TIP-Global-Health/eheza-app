---
name: empty-check-result-must-prove-it-looked
description: "⛔ before an EMPTY check result backs a recommendation, prove the check looked at something real — wrong paths make git log / grep / find silently print nothing"
metadata:
  node_type: memory
  type: feedback
  originSessionId: e8ffcb10-a8f1-4b47-9f24-55a963c97895
  modified: 2026-12-06T09:56:24.859Z
---

An empty result is only evidence when the check could have printed something. `git log -- <missing path>`, `grep` on a missing file and `find` in the wrong folder all exit quietly with no output, which reads exactly like "no changes".

**Why:** on 2026-12-06 I told the user no reinstall was needed for a multidev deploy, based on `git log v1.18.3..main -- server/drupal-org*.make`. The make files are really at `server/hedley/`, so the release's core bump to 7.109 went unseen. The deploy pushed a stale local `www` and took Rwanda `qa` from Drupal 7.109 back to 7.107. This led to issue #2650 / PR #2651, a deploy guard based on `server/scripts/www-checksum.sh`.

**How to apply:** when "nothing found" is going to support advice, first confirm the target exists (`ls`, `git ls-files | grep`), or run the check on a case known to match. Name the exact paths checked in the recommendation, so the user can spot a wrong one. Related: [[verify-by-running-not-reasoning]], [[deploy-multidev-recurring-gotchas]].
