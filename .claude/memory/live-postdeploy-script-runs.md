---
name: live-postdeploy-script-runs
description: "How post-deploy drush scripts behave on Pantheon LIVE (multi-appserver): stale drush command cache per server, app-server kills, resume points, run times"
metadata:
  node_type: memory
  type: project
  originSessionId: fbccea47-f98a-46a9-ae34-c77d70a0f28d
  modified: 2026-12-06T22:27:49.382Z
---

Learned running the #2417 post-deploy on all four live sites, 2026-12-06.

- **A new drush command can be refused on live** ("needs the following extension(s) enabled: hedley_patient", or "Invalid command") although the code is deployed. Drush caches its command list per app server; one `drush cc drush` reaches only the server that answered. Run `cc drush` ~8 times, then retry: a refused call does nothing, so retrying is safe. `drush help` is NOT a valid probe (answers OK while the command is refused). QA (one server) needed a single `cc drush`.
- **Run from host `terminus`, not `ddev exec terminus`.** A ddev restart by another session killed two QA runs mid-way; the remote script dies with the local client.
- **Pantheon app servers get killed under long runs**: two Rwanda scripts died at the same second with exit 137 (85 MB PHP memory each); a third on another server lived. Resume with `--nid`: `generate-data-for-all.php` prints `Last nid`; completion scripts print only a count, so look up the Nth participant's nid by SQL.
- **Rwanda run times**: #2572-style `generate-data-for-all.php` ≈ 7 h (232k people, ~7/s); nutrition-group completion ≈ 3 h (181k attendance); prenatal completion ≈ 3 h; `recalculate-large-datasets.php` provinces+districts+HCs ≈ 1 h.
- **Open (2026-12-06):** `recalculate-large-datasets.php` Global scope on Rwanda live dies twice at the same step (after "Processed 90000 out of 93611 nutrition data items", connection closed, no PHP error). Old code built Global at 00:39 UTC that night. Cause not found.

**How to apply:** plan Rwanda post-deploy as an all-day job, in parallel streams, with a resume loop; see [[deploy-multidev-recurring-gotchas]], [[production-sql-via-host-terminus]], [[post-deploy-steps-go-in-release-pr]].
