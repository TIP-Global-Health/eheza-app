---
name: deep-check-before-proposing-batch
description: "Before proposing a backlog item for a batch, check requirement, reachability and live data first; entries alone led to wrong conclusions"
metadata:
  type: feedback
---

Do the deep check of every item before putting it in a proposed batch, not after the user asks.

**Why:** on 2026-12-28 the user asked to elaborate on B-555 and the recommendation flipped to park. They then asked whether the others needed the same look. Two of four did: B-744's criteria were wrong, and most of B-675 was text no screen shows.

**How to apply:** for each item, (1) read the written requirement or the code it was ported from, (2) follow the callers until a screen shows it, (3) size it on live with a query proven to match rows, (4) ask what the fix would break. See [[read-the-issue-for-requirements]], [[verify-by-running-not-reasoning]], [[empty-check-result-must-prove-it-looked]].
