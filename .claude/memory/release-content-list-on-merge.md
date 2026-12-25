---
name: release-content-list-on-merge
description: "After every merge into develop, rebuild the Content of this release list in the open release PR; full check once a week"
metadata:
  type: feedback
---

The open develop→main release PR (#2654 as of 2026-12-25) has a "Content of this release" section below the post-deploy steps. It lists every pull request merged since the previous release.

After merging any PR into `develop`, run `.claude/scripts/release-content.py` in the same turn. It always rebuilds the full list.

**Why:** the user wants the release's content visible in its PR (2026-12-25). They chose updating at merge over a GitHub Action, because Claude sessions do the merging, with a weekly full rebuild so nothing is left out.

**How to apply:** one run after the last merge of a batch. The weekly date is on HANDOFF's "Monitoring due" line. Never edit between the markers by hand. A new release PR gets its list on the first run. Deploy steps are still added by hand: [[post-deploy-steps-go-in-release-pr]].
