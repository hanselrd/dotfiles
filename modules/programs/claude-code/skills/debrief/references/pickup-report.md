# Pickup report

Read this file in `pickup` mode. It is the only file that defines the chat text of `pickup`. `references/pickup-panes.md` has the panes. Follow the rules in `SKILL.md`.

## Report

```
DEBRIEF · pickup · <slug>
Handoff: <file> · written <date> at <sha> · HEAD now <sha> (<n> commits since)
Warning: the handoff is for branch <branch>, not this branch
Other sessions: 1 active on this branch
Changed since: <diff --stat summary, or "nothing">
Verify: <command> -> <actual> (expected <expected>)
Verify: <command> -> not run
In flight: <item> [<id8>] - <open | done | unknown>
Running state: <item> - <still running | gone>
Next: <text of the handoff, without a final period>
Other handoffs: <slug> (<n> days), ...
Memory index: loaded MEMORY.md (<n> lines) because auto memory is off
Memory: <n> to fix. Run /debrief review memories.
```

- The report has 8 lines or fewer for a handoff with one item. The `Warning:`, `Other sessions:`, `Other handoffs:` and `Memory:` lines do not count.
- `Verify:` shows the actual output next to the expected output. `not run` means that the user chose `Skip`. `not run (plan mode)` means that plan mode is on.
- Print the owner tag only when the item has one. Never print a placeholder such as `[no tag]`.
- If the tag is the id of an active session, add `(active session)` after the state. If `liveness` is `guessed`, add `(may be active)`. Do not tell the user to resume that item. **Why:** the other session is working on it now.
- If the handoff has no "Running state", leave out the line and check nothing.
- Add one line if the handoff is stale, or if its facts no longer match the repository. Say what to check first.
- `Memory index:` appears only when auto memory is off and the run read `MEMORY.md`.

## Other lines

- `Ignoring "<text>": pickup takes no focus.` Print it before the report when text follows the word `pickup`.
- `Other sessions: 1 active on this branch`. Print it when `active_session=yes` for the handoff. If `liveness` is `guessed`, print `Other sessions: 1 may be active on this branch (guessed from file times)`.
- `Verify: <command> -> no command` for a `**Verify:**` line with no command. `Verify: <command> -> timed out` after 60 seconds.
- `DEBRIEF · pickup · no handoff`, then `Next: /debrief handoff only to write one`. No handoff exists.
