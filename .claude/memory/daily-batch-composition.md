---
name: daily-batch-composition
description: A daily backlog batch is 1 tier 3 item plus 3 tier 4 items; use this whenever the user asks for a batch
metadata:
  type: feedback
---

When the user asks for a batch from the backlog, propose exactly 1 tier 3 item and 3 tier 4 items (user, 2026-12-21: "A daily batch is considered to be 1 t3 item and 3 t4 items. Remember this for future use").

**Why:** I proposed four tier 3 items on 2026-12-21 and the user had the batch reselected.

**How to apply:** Select from READY items only, checked against today's `develop`. Leave out items gated on a clinician, a live query or an unread spec. An explicit different size or mix from the user overrides it. See [[pr-first-review-workflow]] for what follows once the batch is approved.
