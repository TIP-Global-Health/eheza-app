---
name: healthy-start-pediatric-visit-feature
description: "HealthyStart pediatric visit feature (epics #2810 + #2385) — feature branch, issue order, #2812 storage decision, and the user's rule that every step is done by Opus sub-agents"
metadata:
  node_type: memory
  type: project
  originSessionId: 22c76e76-f9f5-4533-a397-165b05cb4aee
  modified: 2026-12-31T09:25:55.429Z
---

Feature started 2026-12-31. Adam (adamhstewart) assigned #2385–#2389 (growth velocity epic, rewritten
2026-12-31 against the December 2026 HealthyStart workbook) and opened epic #2810 with #2811–#2813.

**Decisions by the user, 2026-12-31:**
- Feature name "HealthyStart pediatric visit"; feature branch `2810-healthy-start-pediatric-visit`
  off `develop`. Item branches start from it and their PRs use `--base` that branch
  ([[stacked-pr-base-is-parent-branch]]). The feature PR to `develop` ("[Feature] HealthyStart
  pediatric visit", labels `Healthy Start` + `Feature Branch`) is opened once the branch is ahead.
- "Development cycle is the same as we do for backlog items, and all steps should be done by Opus 5.6
  sub-agents" — implementation, blind tests, both review rounds and their fixes run in `Agent` calls
  with `model: "opus"`; the main session only briefs, checks and reports.
- Order, revised 2026-12-31 (user: "yes"): #2813 (wording, PR #2814) first; then two lanes —
  the lane needing the shared app: #2812 (earlier measurements), then #2811 (birth history); the
  lane needing no app: #2386 (calculation). Last: #2387 (report tables and charts), #2388 (next
  steps). #2811 and #2812 are not run together: same Well Child pages, same nurse e2e spec.
- #2812's branch is stacked on `2813-length-under-24-months`; its PR base is that branch until
  #2814 merges. #2813's progress-report criterion was carried over to #2387.
- #2389 is NOT part of this feature: it belongs to eHS Dashboards (#2237, branch
  `2230-dashboards-scaffold`) and is built only after this feature is merged.
- #2812 storage: one new measurement holding a list of earlier visits, no new encounter type; stored
  like `field_contacts_trace_data` (multi-value text, parts joined by `[&]`, read with
  `decodeListDroppingUnknown`). Posted on #2812.
- Rollout: a new record type failing old devices' download is accepted as usual — uploads still run
  at every app start, before the failing download. No reader-first release, no release-note line.
- The feature is not delivered until HealthyStart's open questions (on #2385 and #2810) are answered
  and implemented.

**Estimates for Adam are for scheduling** (user 2026-12-31: "it is for scheduling"): give elapsed
time to `Ready for QA`, not human hours. #2812's is posted: about one working day. Measured on
#2813: about 20 minutes of agent work, CI about 40 minutes per push. **Posted on #2385:** the 2-week review cannot re-check
length gain for a child of 12+ months (open question 3).

**#2386 scope (user 2027-01-01: "option B"):** #2386 / PR #2817 is the calculation only. Showing the flags in the Standard Pediatric Visit, and making the MUAC form's colours agree with the new cut-offs, belongs to #2388; the criterion was carried over by comments on #2386 and #2388. **How to apply:** do not thread `features` or the new flags into `generateNutritionAssessment` before #2388.

**#2819 (opened 2027-01-01, user chose "Option C"):** two devices adding a child's first earlier visits at the SAME encounter leave two records and the app shows one. Built as its own PR after #2818 merges, not on #2818. Also decided that day: the "first 4 weeks" reading of the 1-month table waits for HealthyStart's answer on #2386 (code stays at 30 days), and the WHO generator script stays in PR #2817.

**Feature PR is #2820** (`2810-healthy-start-pediatric-visit` → develop, opened 2027-01-01 after #2814 merged into the feature branch). **How to apply:** at every item merge into the feature branch, move that item from "Still to come" to "In this branch" in #2820's body; merge item PRs with a merge commit, not a squash, and never delete a branch that an open PR is based on.

**#2812 UI (user 2027-01-01, after trying PR #2818):** earlier visits is its own task, FIRST in the Nutrition Assessment row (not a section under every task form); entries can be removed, not only corrected; the list has column headers. **Why:** the user found a section repeated under each form poor UI. **How to apply:** for #2811 and later forms in this feature, prefer a dedicated task/activity over a section attached to existing forms, give lists headers, and give every list entry a remove action.

**#2812 UI, second round (user 2027-01-01):** the Earlier Visits task goes LAST in the Nutrition Assessment row, not first; a row with more tasks keeps its normal gaps and scrolls like the immunisation activity's row (no squeezed six-column grid); edit/delete controls copy the immunisation activity's previous-dose controls; table headers are centred and one font step larger than values. **How to apply:** for new forms in this feature, reuse the immunisation activity's row and dose-control markup and styles instead of inventing layouts, and show the user a rendering early — two rounds of UI change came after the PR was reviewed and QA-approved.

**Styling scope (user 2027-01-01):** a styling change the user asks for while looking at a new form applies to THAT form only; shared styles of existing activities (immunisation and others) stay as they are. Set the value on the new form's own selector and do not ask whether the existing control should follow.
