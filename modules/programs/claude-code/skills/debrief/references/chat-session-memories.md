# Chat text of session and memories

Read this file in `session` and `memories` modes. It defines the content of each line that Claude prints in the chat for those modes. `SKILL.md` ("Output") defines the shape: the header, the summary and the bullets. `references/chat-pickup.md` has the text of `pickup`. `references/panes-shared-rules.md` has the panes. `references/plan-mode.md` has the plan file. Follow the rules in `SKILL.md`.

## Rules

- **Result only.** Print no lead-in and no narration between tool calls. The summary says what happened.
- **Header.** The modes are `session` and `memories`. Add `(plan mode)` after the mode inside the bold text, before the form. `pickup` does the same (`references/plan-mode.md`). The report after the approval has no `(plan mode)`.
- **Summary.** Write it with the rules of `SKILL.md`. The tables below give its subject for each output.
- **Print a text one time.** The chat shows no list of changes before the form. The list pane shows it. Name each path one time in each output.
- **Print a bullet only when it has content.** Never print `(none)` or `none`.
- **Form line.** A series is several forms that one step sends: the panes of a form beyond 4, the panes of `Review each`, or the panes of `Each memory`. Print `Form <i> of <k>` as a plain line before each form of a series that has more than one form, the first form too. The step knows `<k>` when the series starts. Print no form line for a series of one form, or for any other form, for example the list form before `Review each`.
- **Full detail** stays for three events: a failed write, a secret in memory, and a delete. Show a secret value as `****`.
- **Auto memory is off.** Print the note of `references/auto-memory-off.md` one time, as the last lines of the output. Never print it before a form.

## Header before a form

```
**Debrief · session** · <n> changes

<summary>

- Memory directory: <absolute memory directory>
- Other sessions: <n> active (<same-branch count> on this branch, newest <m> min ago)
- Warning: another session on this branch writes the same handoff. Run /debrief there too, or merge the handoffs here.
- Warning: <path> is read-only (<reason>). The rule goes to the memory directory. <tail>
- Not saved: <item> (<reason>), <item> (<reason>)
- Flagged: <file> (<check>, <evidence>)
- Skill idea: <name> - <trigger> - <steps>
- MEMORY.md: <lines> lines, <n> KB
```

- Write `1 change` for one change.
- **Summary.** Say what the session did, and what the debrief proposes to keep. Example: `You fixed the cache eviction bug and found that the build needs just. The debrief proposes two memories and an update of the handoff.`
- **Memory directory.** If `memory_store` in `STATE` is `missing`, write `(will be created)` after the path.
- **Other sessions.** Print it only when `active` in `SESSIONS` is more than 0 (`references/other-sessions.md`). If `liveness` is `guessed`, write `<n> may be active (guessed from file times, <same-branch count> on this branch, newest <m> min ago)`. Print the same-branch `Warning:` only when `same_branch=yes` for an active session.
- **Warning.** One bullet for each read-only instruction file that a rule needed. `references/instruction-files.md` ("Read-only files") gives `<reason>` and `<tail>`.
- **Not saved.** Each candidate that no change keeps, with the reason. Include each memory that auto memory wrote in this session and that needs no change. Every decision and open item of the session is a change or a `Not saved:` item. Name auto memory as the reason only for a file with `this_session=yes`, and never when auto memory is off. Never list an item that a change saves. Never put a `Skill idea:` here. `memories` mode prints no `Not saved:` bullet.
- **Flagged.** Each finding that has no change (`memories` mode). Write `unverified` when you could not check it.
- **Skill idea.** A skill that no change builds or writes.
- **MEMORY.md.** Print it only when the file is near a limit (150 lines or 20 KB).

## Header of `memories` mode

Print the header `**Debrief · memories** · <n> changes`, the summary and the state bullets before the inventory:

```
**Debrief · memories** · <n> changes

<summary>

- Memory directory: <path> · MEMORY.md <lines> lines · <n> handoffs (`1 handoff` for one) · auto memory <on | off (<reason>)>
- Warning: <path> is read-only (<reason>). The rule stays a memory.
- Other sessions: <n> active
- Flagged: <file> (<check>, <evidence>)
```

- **Summary.** Say what state the memory is in, and what the main findings are. Example: `The memory has 12 files, and 3 need a fix. One handoff is stale, and one memory repeats a rule of CLAUDE.md.`
- Print each bullet after the first only when it has content. The `Other sessions:` bullet and the same-branch `Warning:` bullet follow the rules of the session header. An end state of `memories` prints the same state bullets, then the inventory.
- Print the inventory after the bullets, in a block. Copy the numbers of `INVENTORY`. Do not renumber.

```
 #  type       file                       modified    index    description
 1  feedback   feedback-build-cmd.md      -           ok       Build with `just build`, not `make`
 2  project    project-migration.md       2026-12-05  ok       Status of the database migration
```

## Report after the writes

```
**Debrief · <mode>** · applied <n> of <m>

<summary>

- Applied: <kind> <file> - <what it holds>
- Skipped: <kind> <file> - <what it holds>
- No answer: <kind> <file> - <what it holds>
- Failed: <file> - <error text>
- Note: <one line>
- Flagged: <file> (secret still in memory, rotate the <name> credential)
- Conflict: <file> changed by another session (<merged | asked>)
- Warning: <path> is read-only (<reason>). The rule is in <memory file>.
- Git: <N uncommitted paths, N unpushed commits>
- Other projects: <path> needs its own /debrief
- Next: <one line>
- Memory: <n> to fix. Run /debrief review memories.
```

- Print the bullets in the order of the template.
- **Header.** The result is `applied <n> of <m>` only. The bullets show each skip, each missing answer and each failure. After a failed write, count only the files that you wrote in `<n>`.
- **Summary.** After `session`, say what the run kept, and what stays open for the next session. After `memories`, say what the review changed, and what stays flagged. Example: `The run saved the build fix and updated the handoff. The LRU test stays open, and the staging reset is not saved.`
- **Change bullets.** One bullet for each change, in the order of the list. Write what the file holds, not the action: `memory feedback-build-cmd.md - build with just build, not make`. A `merge`, a rename and a promotion are one bullet with the names of all files. A delete names the file, and the bullet has the label `Applied`. For an instruction file, write the file name only (`AGENTS.md`), because the form already showed the path.
- **Long reports.** If more than 8 changes have the same label, group the changes of each kind into one bullet: `Applied: 6 memories - build fix, cache TTL, ...`. Keep each `Failed:` bullet apart. **Why:** a long run must not fill the screen.
- `Failed:` has one bullet for each failed write, with the error text. Print it before any `Note:` bullet.
- `Note:` has one bullet for each of two events. Print no other `Note:` bullet. The events are: a link to a file that failed (`references/writing-files.md`), and a secret that a change deleted from memory. For a link, write `Note: <file> names <missing file>, which was not written`. For a secret, write `Note: rotate the <name> credential, because its value was in plain text in memory`.
- `Flagged:` has one bullet for each possible-secret change that the user skipped, or that failed. The secret stays in the file, so the bullet tells the user to rotate the credential. Leave out the bullet when the user applies the change.
- `Conflict:` has one bullet for each file that had a conflict. Write `merged` when you wrote the file with no question, and `asked` when the user answered a pane.
- `Warning:` repeats each `Warning:` bullet of the header, with the memory file that holds the rule.
- `Git:` comes from `GIT`. Print it only when `status` is not clean or `unpushed` lists commits. Print nothing when `unpushed` is `none` or `(no upstream)`. Leave out the files that this run wrote.
- `Other projects:` applies when the run edited files outside this repository.
- `Next:` after `session` is `/debrief pickup at the start of the next session`. `memories` prints no `Next:` bullet.
- `Memory:` is the memory hint (`SKILL.md`, "Memory"). Subtract each issue that this run fixed. Print the bullet only when the number that remains is more than 0, and print it last. `memories` mode and a cancel print no hint.
- The `Skill idea:` bullet of the header stays the only record of a skill idea in the chat.

Example, with the user applying changes 1 and 2 and skipping change 3:

```
**Debrief · session** · applied 2 of 3

The run saved the build fix and updated the handoff for feat-cache. The Monday staging reset is not saved.

- Applied: memory feedback-build-cmd.md - build with just build, not make
- Applied: handoff feat-cache - 2 items in flight
- Skipped: memory project-staging.md - Monday staging reset
- Next: /debrief pickup at the start of the next session
```

## End states

Each end state has the header, a summary and its bullets. It has no change list and no form. The bullets that follow are the memory hint (never after a cancel) and the auto memory note. After a `memories` end state, the state bullets, the inventory and the `next` pane can follow. After `session · nothing to save`, the `memories` pane can follow. Print the memory hint after the pane only when the user answers `Done`. The answer `Review memories` starts `memories` mode, which prints no hint.

| Header | When | The summary says |
|---|---|---|
| `**Debrief · session** · nothing to save` | The session has nothing durable and nothing open. Change no handoff. | Why nothing needs a save, for example `The session was a short lookup with no correction, decision or open work.` |
| `**Debrief · memories** · no findings (<n> checked)` | The checks find nothing, and the request is empty. | That each memory passed, and what the checks cover |
| `**Debrief · memories** · no changes (<m> flagged)` | The checks give only flags. Print the `Flagged:` bullets after the inventory. | What the flags are, and why no change follows |
| `**Debrief · memories** · no changes (<n> kept)` | Each answer of `Each memory` is `Keep`. | That the user kept each memory |
| `**Debrief · <mode>** · canceled, nothing applied` | The user rejects the form. | That the run wrote no file, and how to start again |
| `**Debrief · memories** · canceled, applied <n> of <m> before it` | The user rejects a form after an earlier round applied changes. | What the earlier rounds applied |
| `**Debrief · <mode>** · all skipped, nothing applied` | The user skips each change, in every form. The header replaces the `applied` report. | That the run wrote no file, and what stays unsaved |
| `**Debrief · <mode>** · questions are off, nothing applied` | `AskUserQuestion` is not available. | That the run cannot ask for approval, and how to start again |

- Each end state has one `Next:` bullet when a next step helps. Example: `Next: /debrief review memories to check the saved memories`.
- A cancel prints no `Memory:` bullet.
