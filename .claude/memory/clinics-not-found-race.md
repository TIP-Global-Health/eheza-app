---
name: clinics-not-found-race
description: Groups and family members showed "Not Found" after pairing because a failed group-list read was never reset; fixed by #2767, e2e needs no reload loop
metadata:
  node_type: memory
  type: project
---

Fixed by #2767 (B-734), merged 2026-12-25, not yet deployed: `ResetFailedToFetchAuthorities` now resets the group list too.

**Cause.** The group list was asked behind the pairing screen, before IndexedDB existed, and the failure was never reset after the first download. It was not a write/read race.

**Until the release ships**, live tablets still show "Not Found" for family members and groups after pairing, until the app is reloaded. A CHW's newborn enrolled then gets no village group.

**How to apply:** e2e tests need no reload after `setupDevice`; use a plain wait. If "Not Found" returns after pairing, treat it as a new defect.
