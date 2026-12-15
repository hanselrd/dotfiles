# Chat text of pickup

Read this file in `pickup` mode. It defines the content of each line that Claude prints in the chat for `pickup`. `SKILL.md` ("Output") defines the shape: the header, the summary and the bullets. `references/panes-pickup.md` has the panes. Follow the rules in `SKILL.md`.

## Report

```
**Debrief · pickup** · <slug>

<summary>

- Warning: the handoff is for branch <branch>, not this branch
- Other sessions: 1 active on this branch
- Handoff: <file> · written <date> at <sha> · HEAD now <sha> (<n> commits since)
- Changed since: <diff --stat summary, or "nothing">
- Verify: <command> -> <actual> (expected <expected>)
- Verify: <command> -> not run
- In flight: <item> [<id8>] - <open | done | unknown>
- Running state: <item> - <still running | gone>
- Next: <text of the handoff, without a final period>
- Other handoffs: <slug> (<n> days), ...
- Memory index: loaded MEMORY.md (<n> lines) because auto memory is off
- Memory: <n> to fix. Run /debrief review memories.
```

- **Summary.** Say what the goal of the handoff is, and where the work stands now. Use the state of each "In flight" item and the count of commits since the handoff. Example: `Resume the cache rewrite. Three commits landed since the handoff, and the LRU test is open.`
- The report has 8 bullets or fewer for a handoff with one item. The `Warning:`, `Other sessions:`, `Other handoffs:` and `Memory:` bullets do not count.
- `Verify:` shows the actual output next to the expected output. `not run` means that the user chose `Skip`. `not run (plan mode)` means that plan mode is on.
- Print the owner tag only when the item has one. Never print a placeholder such as `[no tag]`.
- If the tag is the id of an active session, add `(active session)` after the state. If `liveness` is `guessed`, add `(may be active)`. Do not tell the user to resume that item. **Why:** the other session is working on it now.
- If the handoff has no "Running state", leave out the bullet and check nothing.
- Add one bullet if the handoff is stale, or if its facts no longer match the repository. Say what to check first.
- `Memory index:` appears only when auto memory is off and the run read `MEMORY.md`.

## Other output

- `Ignoring "<text>": pickup takes no focus.` Print it as a plain line before the report when text follows the word `pickup`.
- `Other sessions: 1 active on this branch`. Print it when `active_session=yes` for the handoff. If `liveness` is `guessed`, print `Other sessions: 1 may be active on this branch (guessed from file times)`.
- `Verify: <command> -> no command` for a `**Verify:**` line with no command. `Verify: <command> -> timed out` after 60 seconds.
- **No handoff.** The summary says that no handoff exists for the project, and the bullet tells how to write one:

```
**Debrief · pickup** · no handoff

No session has written a handoff for this project yet.

- Next: /debrief handoff only to write one
```

- **After the `handoff` pane.** Print the result after the answer `Delete`. Print nothing after `Keep`.

```
**Debrief · pickup** · applied 1 of 1

The feat-cache handoff is gone. The next pickup on this branch finds no handoff.

- Applied: deleted session-handoff-feat-cache.md and its index line
- Failed: <file> - <error text>
```

  After a failed delete, the header is `**Debrief · pickup** · handoff not deleted`, the summary says that the handoff is still there, and the `Failed:` bullet replaces the `Applied:` bullet.
