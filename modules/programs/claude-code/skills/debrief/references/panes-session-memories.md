# Form panes

Read this file when `session` or `memories` asks a pane. The rules for all panes are in `references/panes-shared-rules.md`. Follow the rules in `SKILL.md`.

## List pane: `changes`

The list holds each `handoff`, `memory` and `index` change except the handoff of this branch, which has its own pane (see "Handoff pane"). Question: one line for each change, in the order of the list: `<number>. <action> <name> - <change>`. Keep each line to 70 characters. Then the hint:

```
2. delete session-handoff-old.md - stale, 40 days
3. new feedback-build-cmd.md - use just build, not make
Type "show 2", "skip 3" or an edit in Other.
```

| Option | Description |
|---|---|
| `Apply all <n>` | `Apply all <n> changes.` |
| `Review each` | `Show each change in its own pane, 4 panes in each form.` |
| `Skip all` | `Apply nothing from this list.` |

A text such as `skip 3 and 5` in `Other` applies the rest of the list. The panes of `Review each` are change panes. If the list holds a delete, show the text that it deletes in `Review each` and on `show`.

## Change pane: `<n> <kind>` and instruction panes

Question:

```
File: <file name, or the absolute path of an instruction file>
Change: <one line>
Reason: <one line>
<diff>
(<n> more lines. Type "show" in Other.)
To do something else, tell Claude in Other.
```

- If the instruction file is a link, `File:` shows the path of the real file. **Why:** the edit changes that file.
- Options: `Apply` with the description `Apply this change.` and `Skip` with the description `Apply nothing for this change.`
- The handoff of this branch has its own pane (see "Handoff pane"), and it keeps the `Skip` description of that pane.

## Handoff pane: `<n> handoff`

Use it for the change of the handoff of this branch. Ask it in the first form, before the list pane. The handoff of another branch, which only expires, stays in the list pane. Question:

```
File: <file name>
Change: <one line>
Reason: <one line>
<diff of the merge>
(<n> more lines. Type "show" in Other.)
To do something else, tell Claude in Other.
```

| State | Options |
|---|---|
| The handoff exists, and the action is `edit` | `Merge` (Recommended), `Overwrite`, `Skip` |
| The action is `new` or `delete` | `Apply`, `Skip` |

| Option | Description |
|---|---|
| `Merge` (Recommended) | `Merge this session into the handoff. Items that stay open are kept.` |
| `Overwrite` | `Replace the handoff with this session only. Deletes <n> older items.` Write `1 older item` for one. |
| `Apply` | `Apply this change.` |
| `Skip` | `Apply nothing for this change.` |

- The diff shows the merge. The text of `Overwrite` is a handoff that holds only this session. It has the `As of` line, the sections of this session, and each item that has the tag of an active session. `<n>` is the count of in-flight items and dead ends that the overwrite deletes from the current handoff. If an active session owns items, add `Keeps <m> items of an active session.` to the description (`Keeps 1 item of an active session.` for one). If it owns no items, add nothing. **Why:** an overwrite must never delete the work of a session that still runs (`references/other-sessions.md`).
- If the overwrite text equals the merge text, `<n>` is 0. Ask the `Apply` and `Skip` pane, because the choice has no effect.
- `show` in `Other` prints the merge text and the overwrite text. Then ask the same pane again.
- When open work remains after the session, the `Skip` description is `Apply nothing. The in-flight work stays unrecorded.` Never give it to a pane that deletes a handoff.
- `Other` text that asks for the overwrite, for example `overwrite`, selects `Overwrite`. Each `Overwrite` gets a `review` pane that shows the overwrite text before the write. `Skip` in that pane writes nothing for the handoff. It does not apply the merge.

## Review pane: `<n> review`

Question:

```
File: <file name, or the absolute path of an instruction file>
Result: <one line that says what the instruction changed>
<new diff>
To do something else, tell Claude in Other.
```

Options: `Apply` with the description `Apply the new text.` and `Skip` with the description `Apply nothing for this change.`

## Conflict pane: `<n> conflict`

Question:

```
File: <file name>
Change: another session changed this file
Reason: <what is different>
<diff against the new text>
(<n> more lines. Type "show" in Other.)
To do something else, tell Claude in Other.
```

Options: `Apply` with the description `Apply this change on top of the new text.` and `Skip` with the description `Apply nothing for this change.` **Why:** the file stays as the other session left it.

## Promotion pane: `<n> promotion`

Question:

```
File: <absolute path of the file that gets the rule>
Change: move the rule up from the <layer> layer to the <layer> layer
Reason: <one line>
Also: <absolute path of each file that loses its copy>
<diff>
(<n> more lines. Type "show" in Other.)
To do something else, tell Claude in Other.
```

- `Also:` is the only extra field line. Leave it out when no file loses a copy.
- If the rule moves from the `local` layer to `project`, `Reason:` says that the rule becomes visible to the team. If it moves to `user`, `Reason:` says that the rule applies in every project.
- Options: `Apply` with the description `Add the rule to the higher file and delete the lower copies.` and `Skip` with the description `Apply nothing for this change.`

## Two files: `<n> two files`

Use it when a rule has two valid files, for example the project file and the user file for a rule of unknown scope. The question has the field lines, the text that the options write, and the paths of both files. Show 10 lines or fewer for each file.

- Options: the file with the narrower layer first, with `(Recommended)`. Then the other file, and `Skip`.
- The description of a file option is `Add the rule to this file.`

## Shared rule: `<n> shared`

Use it for a shared rule when the `AGENTS.md` file has `loaded=no`, and `CLAUDE.md` exists in the same directory. The question shows one block for each file.

| Option | Description |
|---|---|
| `Both files` (Recommended) | `Add the rule to AGENTS.md and add @AGENTS.md to CLAUDE.md.` |
| `CLAUDE.md only` | `Add the rule to CLAUDE.md. Other AI tools do not get the rule.` |
| `Skip` | `Apply nothing for this change.` |

## Save to: `save to`

Use it when auto memory is off and the memory directory does not exist. The changes must also include a lasting rule. Ask it alone in its own form (`references/approval-form.md`). After the first applied change, the directory exists. Then the pane does not appear again.

Question:

```
Auto memory is off, and <memory directory> does not exist.
Claude Code does not load saved memories while auto memory is off. Use /debrief pickup to read them.
Writable instruction files: <absolute paths, or "none">
Read-only instruction files: <absolute paths and reasons, or leave out the line>
To do something else, tell Claude in Other.
```

| Writable files | Options |
|---|---|
| At least one | `Instruction files` (Recommended), `Memory directory`, `Skip` |
| None | `Memory directory` (Recommended), `Skip` |

| Option | Description |
|---|---|
| `Instruction files` | `Add each lasting rule to its instruction file. Other memories and the handoff go to the new memory directory.` |
| `Memory directory` | `Create the memory directory. Save each lasting rule as a memory.` |
| `Skip` | `Create no memory directory. Skip the memory and handoff changes.` |

## Memories: `memories`

Use it when `session` finds nothing to save. Ask it alone, after the end state `nothing to save`. Question: `Nothing to save from this session. Review all memories?`

| Option | Description |
|---|---|
| `Review memories` (Recommended) | `Check all memories and fix the findings.` |
| `Done` | `End now. Apply nothing.` |

## Next: `next`

Use it as the last pane of the last form of `memories`. It counts in the limit of 4 panes. In plan mode, ask no `next` pane.

Question: `Change more? Tell Claude in Other, for example "4 shorten the description". Type "show all" to print each memory.`

| Option | Description |
|---|---|
| `Done` | `End the review.` |
| `Each memory` | `Show each memory in its own pane, 4 panes in each form.` |

`Done` applies nothing. The flow of each option is in `references/memory-review.md`.

## Each memory: `<number> <type>`

Question:

```
File: <file name>
Description: <description>
<text of the memory: 12 lines or fewer, each line 60 characters or fewer>
(<n> more lines. Type "show" in Other.)
To do something else, tell Claude in Other.
```

The `Each memory` pane shows 12 lines, not 10. **Why:** a memory is short, and the user judges the whole text. Replace a colon in the description with a dash.

Take the text from `BODIES`, which shows a secret as `****`. Leave out the `(<n> more lines ...)` line when the text has 12 lines or fewer.

| Option | Description |
|---|---|
| `Keep` | `Leave this memory as it is.` |
| `Delete` | `Delete the file and its index line.` |
