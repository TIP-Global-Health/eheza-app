---
name: night-discovery-cron-paused
description: The nightly backlog discovery cron is disabled since 2026-12-30; re-enable it after the weekly quota reset on 2027-01-05 10:00
metadata:
  type: project
---

The user's crontab line for `.claude/scripts/night-discovery.sh` (00:00 on Sat, Sun, Mon, Tue) is commented out since 2026-12-30.

**Why:** the user wants no discovery rounds until the weekly quota resets (2027-01-05 10:00 local time), and to enable it again that week.

**How to apply:** after the reset, remind the user. To enable, remove the `# DISABLED … reset: ` prefix from the line in `crontab -e`; the next night is then Sat 2027-01-09. Delete this note afterwards.
