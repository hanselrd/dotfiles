---
name: project-migration
description: Status of the database migration to the new schema, and what remains
metadata:
  node_type: memory
  type: project
  originSessionId: 22222222-3333-4444-5555-666666666666
  modified: 2026-12-05T09:00:00.000Z
---

The schema migration finished yesterday. Only the cleanup of the old columns remains.

**Why:** the cleanup needs a maintenance window.

**How to apply:** do not start new schema work until the cleanup ships.
