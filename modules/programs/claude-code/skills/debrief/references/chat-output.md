# Chat output

Read this file in `session` and `memories` modes. It is the only file that defines the text that Claude prints in the chat for those modes. `references/pickup-report.md` has the text of `pickup`. `references/pane-rules.md` has the panes. `references/plan-mode.md` has the plan file. Follow the rules in `SKILL.md`.

## Rules

- **Result only.** The header says what happened. Print no lead-in, no narration between tool calls, and no closing recap.
- **One header.** `DEBRIEF · <mode> · <summary>`. The modes are `session`, `memories` and `pickup`. Add `(plan mode)` after the mode in the header before the form. The report after the approval has no `(plan mode)`.
- **Print a text one time.** The chat shows no list of changes. The list pane shows it. The report shows no path again.
- **Print a line only when it has content.**
- **Form line.** A series is several forms that one step sends: the panes of a form beyond 4, the panes of `Review each`, or the panes of `Each memory`. Print `Form <i> of <k>` before each form of a series that has more than one form, the first form too. The step knows `<k>` when the series starts. Print no form line for a series of one form, or for any other form, for example the list form before `Review each`.
- **Full detail** stays for three events: a failed write, a secret in memory, and a delete. Show a secret value as `****`.
- **Auto memory is off.** Print the note of `references/auto-memory-off.md` one time, as the last lines of the output. Never print it before a form.

## Header before a form

```
DEBRIEF · session · <n> changes · <absolute memory directory>
Other sessions: <n> active (<same-branch count> on this branch, newest <m> min ago)
Warning: another session on this branch writes the same handoff. Run /debrief there too, or merge the handoffs here.
Warning: <path> is read-only (<reason>). The rule goes to the memory directory. <tail>
Not saved: <item> (<reason>), <item> (<reason>)
Flagged: <file> (<check>, <evidence>)
Skill idea: <name> - <trigger> - <steps>
MEMORY.md: <lines> lines, <n> KB
```

- Write `1 change` for one change.
- Print each line after the first only when it has content. Never print `(none)` or `none` for an empty line.
- If `memory_store` in `STATE` is `missing`, write `(will be created)` after the path.
- **Other sessions.** Print it only when `active` in `SESSIONS` is more than 0 (`references/other-sessions.md`). If `liveness` is `guessed`, write `<n> may be active (guessed from file times, <same-branch count> on this branch, newest <m> min ago)`. Print the same-branch `Warning:` only when `same_branch=yes` for an active session.
- **Warning.** One line for each read-only instruction file that a rule needed. `references/instruction-files.md` ("Read-only files") gives `<reason>` and `<tail>`.
- **Not saved.** Each candidate that no change keeps, with the reason. Include each memory that auto memory wrote in this session and that needs no change. Every decision and open item of the session is a change or a `Not saved:` item. Name auto memory as the reason only for a file with `this_session=yes`, and never when auto memory is off. Never list an item that a change saves. Never put a `Skill idea:` here. `memories` mode prints no `Not saved:` line.
- **Flagged.** Each finding that has no change (`memories` mode). Write `unverified` when you could not check it.
- **Skill idea.** A skill that no change builds or writes.
- **MEMORY.md.** Print it only when the file is near a limit (150 lines or 20 KB).

## Header of `memories` mode

Print the header `DEBRIEF · memories · <n> changes`. Print at most two more lines before the inventory:

```
Memory directory: <path> · MEMORY.md <lines> lines · <n> handoffs (`1 handoff` for one) · auto memory <on | off (<reason>)>
Read-only: <path> (<reason>), <path> (<reason>) · Other sessions: <n> active
```

Print the second line only when it has content. Print the inventory after it, in a block. Copy the numbers of `INVENTORY`. Do not renumber.

```
 #  type       file                       modified    index    description
 1  feedback   feedback-build-cmd.md      -           ok       Build with `just build`, not `make`
 2  project    project-migration.md       2026-12-05  ok       Status of the database migration
```

## Report after the writes

```
DEBRIEF · <mode> · applied <n> of <m> (skipped: <numbers>, no answer: <numbers>, failed: <numbers>)
Next: <one line>
Failed: <file> (<error text>)
Note: <one line>
Flagged: <file> (secret still in memory, rotate the <name> credential)
Conflict: <file> changed by another session (<merged | asked>)
Warning: <path> is read-only (<reason>). The rule is in <memory file>.
Git: <N uncommitted paths, N unpushed commits>
Other projects: <path> needs its own /debrief
Memory: <n> to fix. Run /debrief review memories.
```

- Print the lines in the order of the template.
- Put each group in the one pair of parentheses, in this order: `skipped`, `no answer`, `failed`. Leave out a group that has no numbers, and leave out the parentheses when no group remains. After a failed write, count only the files that you wrote in `applied <n> of <m>`.
- `Next:` after `session` is `/debrief pickup at the start of the next session`. `memories` prints no `Next:` line.
- `Failed:` has one line for each failed write, with the error text. Print it before any `Note:` line.
- `Note:` has one line for each of two events: a link to a file that failed (`references/writing-files.md`), and a secret that a change deleted from memory. For a secret, write `Note: rotate the <name> credential, because its value was in plain text in memory`.
- `Flagged:` has one line for each possible-secret change that the user skipped, or that failed. The secret stays in the file, so the line tells the user to rotate the credential. Leave out the line when the user applies the change.
- `Conflict:` has one line for each file that had a conflict. Write `merged` when you wrote the file with no question, and `asked` when the user answered a pane.
- `Warning:` repeats each `Warning:` line of the header, with the memory file that holds the rule.
- `Git:` comes from `GIT`. Print it only when `status` is not clean or `unpushed` lists commits. Print nothing when `unpushed` is `none` or `(no upstream)`. Leave out the files that this run wrote.
- `Other projects:` applies when the run edited files outside this repository.
- `Memory:` is the memory hint. `HANDOFFS` ends with `memory_issues: <n>`. It counts the index problems, the frontmatter problems and the stale handoffs. Subtract each issue that this run fixed. Print the line only when the number that remains is more than 0. `memories` mode and a cancel print no hint.
- The `Skill idea:` line of the header stays the only record of a skill idea in the chat.

Example, with the user applying changes 1 and 2 and skipping change 3:

```
DEBRIEF · session · applied 2 of 3 (skipped: 3)
Next: /debrief pickup at the start of the next session
```

## End states

Each end state is one line. It has no change list and no form. These lines follow it: the memory hint (never after a cancel) and the auto memory note. After a `memories` end line, the inventory and the `next` pane can follow. After `session · nothing to save`, the `memories` pane can follow. Print the memory hint after the pane only when the user answers `Done`. The answer `Review memories` starts `memories` mode, which prints no hint.

| Line | When |
|---|---|
| `DEBRIEF · session · nothing to save: <reason>` | The session has nothing durable and nothing open. Change no handoff. |
| `DEBRIEF · memories · no findings (<n> checked)` | The checks find nothing, and the request is empty. |
| `DEBRIEF · memories · no changes (<m> flagged)` | The checks give only flags. Print the `Flagged:` lines after the inventory. |
| `DEBRIEF · memories · no changes (<n> kept)` | Each answer of `Each memory` is `Keep`. |
| `DEBRIEF · <mode> · canceled, nothing applied` | The user rejects the form. |
| `DEBRIEF · memories · canceled, applied <n> of <m> before it` | The user rejects a form after an earlier round applied changes. |
| `DEBRIEF · <mode> · all skipped, nothing applied` | The user skips each change, in every form. The line replaces the `applied` report. |
| `DEBRIEF · <mode> · questions are off, nothing applied` | `AskUserQuestion` is not available. |
