---
name: ready-for-qa-label-triggers-qa-loop
description: "Adding the `Ready for QA` label to a PR starts an automated qa-tester run on another laptop — the label IS the QA run"
metadata:
  node_type: memory
  type: project
  originSessionId: c23e1c87-800e-452e-a9b9-1fff6e0ca941
  modified: 2026-11-02T11:08:06.338Z
---

A `qa-tester` watch loop runs on ONE station at a time. On 2026-11-03 the user moved it to this laptop (`anatoly-Latitude-3540`) and said the other laptop's loop must be off. Two watching stations would claim and re-run each other's `QA Running` PRs.

Earlier note: another laptop ran the loop. When a PR gets the `Ready for QA` label, that loop picks it up and runs `qa-tester` on it (user, 2026-11-02, after PR #2457).

**Why:** the label is not just a status marker; it dispatches real QA work on a separate machine with its own running app.

**How to apply:**
- After review round 2, the "suggest a qa-tester run" and "move to QA?" questions are one decision: labelling = QA runs. Say so in that message, e.g. "labelling starts the QA loop's run".
- Don't offer to run `qa-tester` here as well after labelling, and don't take this station's running app for it — that duplicates the loop.
- Still label only on the user's approval ([[pr-first-review-workflow]]).
- A QA verdict may arrive on the PR from that loop; read it before reporting the PR's state.

**Since 2026-12-18 (user approved the scheme):** a run that passes is labelled `QA Review`, not `Approved by QA`. The same loop then starts the `qa-report-reviewer` agent, which checks the plan against the diff and the posted videos against the report. Only its verdict gives `Approved by QA`; an incomplete report goes back to `Ready for QA`, and a second rejection to `QA Blocked`.

- `QA Review` and `QA Review Running` (the reviewer is at work) are NOT merge-ready. Report a PR as QA-approved only on `Approved by QA`.
- A declared gap is accepted when the report points to the review thread that declined it (user, 2026-12-18, #2723 / B-705).
- The reviewer's pilot ledger is `.claude/skills/qa-tester/knowledge/reviews.md`; after about ten rows, see whether its findings were confirmed.
