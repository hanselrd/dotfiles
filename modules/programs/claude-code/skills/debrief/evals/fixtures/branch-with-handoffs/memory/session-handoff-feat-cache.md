---
name: session-handoff-feat-cache
description: Where the last session on feat/cache stopped, what is in flight, and the next step
metadata:
  type: project
---

As of @DAYS_AGO_1@ 17:00, branch feat/cache, HEAD @BASE_SHA@ (clean). Everything below was true then.
Before you act, run `git diff --stat @BASE_SHA@` and look at branches, PRs and files.

**Goal:** add TTL eviction to the cache.
**In flight:** TTL eviction in `src/cache.sh`.
**Verify:** `sh scripts/test.sh` -> `ok`
**Next step:** add the TTL test.
