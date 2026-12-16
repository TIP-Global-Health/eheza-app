---
name: rwanda-pantheon-cron-never-completes
description: "On Rwanda live (eheza.global), Pantheon's hourly cron never completes; cron finishes only every 3 h, when a device sync request triggers it, and each such run logs a burst of \"re-run cron\" warnings (seen 2026-12-08)"
metadata:
  node_type: memory
  type: project
  originSessionId: e8ffcb10-a8f1-4b47-9f24-55a963c97895
  modified: 2026-12-08T13:22:09.572Z
---

**Cause confirmed 2026-12-16 → backlog item B-703:** the `cache_field` delete in `hedley_general_cron`, caught running on live. The notes below are from before that.

Observed 2026-12-08 on `ihangane.live`, across 48 h of logs:

- **Pantheon's hourly job.** It runs `drush pantheon_cron 3600`, which runs cron only when `cron_last` is more than 1 h old. It never logged "Cron run completed" from 127.0.0.1.
- **What the database showed today.**
  - At 12:46:20 UTC some process took the `cron` lock and logged nothing.
  - At 12:54:10 the Pantheon run warned that cron was already running.
  - The 12:46 holder never finished. Its lock row was still there at 13:20, expired, with no idle DB connection left behind. It was killed outright.
  - The database doesn't show who that holder was.
- **Cron that does finish.** Every ~3 h, a device sync request triggers Drupal's automated cron (`cron_safe_threshold` unset, so 10800 s). That run takes ~4–5 min, and every request that ends meanwhile logs "Attempting to re-run cron while it is already running."
- **Suspect for the slowness.** `hedley_general_cron` deletes from `cache_field` by `created`, a column with no index. That is a full scan of a 9.3 GB, 4.65M-row table on every run (EXPLAIN type ALL). Which cron hook actually takes the time was not measured, because `cron_detailed_logging` is off.
- **Times.** Watchdog timestamps are UTC; the dblog page shows Kigali time (UTC+2).
- **Drush.** Drush forces `cron_safe_threshold` to 0 in its own process, so `drush php-eval` shows 0 even though web requests use 10800.

**Why:** explains the dblog warnings; turning off automated cron would stop all cron until the hourly job completes.
**How to apply:** don't set `cron_safe_threshold` to 0 as a fix; first find what kills the hourly run. Related: [[live-queries-must-filter-field-deleted]], [[production-sql-via-host-terminus]].
