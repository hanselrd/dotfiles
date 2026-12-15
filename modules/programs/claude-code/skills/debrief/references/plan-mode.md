# Plan mode

Read this file only when the system prompt says that plan mode is on. Plan mode allows reads, `AskUserQuestion` and writes to the plan file. It blocks every other write. The plan mode message gives the path of the plan file. Plan mode ends each turn with `ExitPlanMode`, and its rules win over the other files. Follow the rules in `SKILL.md`.

The plan file is the full record. The chat shows only the header (`references/chat-session-memories.md`). The header lines `Not saved:`, `Flagged:` and `Skill idea:` stay in the chat, and the plan file section repeats them. **Why:** the user approves the plan file, and the chat line can scroll off. The panes show only the instruction files (`references/panes-session-memories.md`).

## `session` and `memories`

1. Run the review. Build the changes (`references/approval-form.md`, section 1). Print the chat header with `(plan mode)` after the mode.
2. Ask the `save to` pane if it applies. Ask one pane for each instruction change. Ask no handoff pane, no list pane and no `next` pane. The section shows the merge text of the handoff, and the footer offers `overwrite handoff` in its place. **Why:** `ExitPlanMode` approves the list.
3. If the review finds nothing to save, print the end state (`references/chat-session-memories.md`, "End states") and stop. Do not call `ExitPlanMode`.
   If the user skips every change, print the end state `all skipped, nothing applied` (`references/chat-session-memories.md`, "End states") and stop. Do not call `ExitPlanMode`.
4. Leave out each change that the user skipped in an instruction pane. Add one section at the end of the plan file. Do not edit the rest of the file. If the file holds other text, add the line `Approving this plan also approves the debrief changes.` at the top of the section.
5. Call `ExitPlanMode`:
   - **Approve:** write exactly the text of the section (`references/writing-files.md`). Delete the section from the plan file. Print the report. A conflict follows the recovery in `references/writing-files.md`.
   - **Feedback:** treat the text as `Other` text (`references/approval-form.md`). In `memories` mode, text that asks for a memory change is the request of the next round. In `session` mode, text that asks to review memories starts `memories` mode after the exit. Run it with the text as the request, and add its changes to the same section. Rewrite the section, and call `ExitPlanMode` again.
   - **No feedback:** write nothing. Leave the section in the plan file.

The plan file holds the exact text, so a compaction before the approval loses nothing.

### Section format

````
## Debrief changes (applied when you approve)

1. <action> <name> - <change>
2. <action> <name> - <change>

### 1. <kind> · <action> · <name>
- Change: <one line>
- Reason: <one line>
- Index: added | changed | removed

```
<the full text to write, or the full diff of an edit>
```

### 2. ...

- Not saved: <item> (<reason>)
- Flagged: <file> (<check>, <evidence>)
- Skill idea: <name> - <trigger> - <steps>

To skip a change, reject this plan and type "skip <n>". To overwrite the handoff, type "overwrite handoff". To review all memories, type "review memories".
````

- The index at the top has one line for each change, in the format of the list pane. **Why:** the approval screen can show only the start of a long plan, and the index keeps every change in view.
- Each change shows the full text. Never cut a diff in the plan file. Show a secret value as `****`.
- For an instruction file, `<name>` is the absolute path. A promotion lists the file that gets the rule first, then each file that loses a copy.
- For an `Other` instruction, show the text that the user approved in the review pane.
- In `memories` mode, add the inventory and the `Flagged:` bullets to the section. Each round adds its changes to the same section. Number the changes across the rounds, so that `skip <n>` stays clear.
- Feedback `overwrite handoff` replaces the text of the handoff change with the overwrite text (`references/session-review.md`, "Overwrite text"). Add no review pane, because the section shows the full text.
- Feedback `skip <n>` takes change `<n>` out of the section. The other changes keep their numbers. The report counts the change in `<m>` and lists it as a `Skipped:` bullet. Add no `Not saved:` item for it.
- Leave out the `Index:` line, and each footer line, when it has no content. Print the `overwrite handoff` sentence only when the section has an `edit` of the handoff of this branch, and the overwrite text differs from the merge text.
- Print the final line only in `session` mode with at least one change. In `memories` mode, print `To skip a change, reject this plan and type "skip <n>". To ask for another change, reject this plan and type it.`
- **Why:** the user reads the section in the plan file, and the footer tells how to change it. The footer names no button, because the buttons of the approval screen can change between versions.

## `pickup`

`pickup` writes no file, except the plan file. Plan mode blocks the commands of the `**Verify:**` line and the delete of the handoff. So ask no `verify` pane and no `handoff` pane, and write `Verify: <command> -> not run (plan mode)`.

1. Print the report (`references/chat-pickup.md`), with `(plan mode)` after the mode in the bold header.
2. Add one section at the end of the plan file: `## Resume from handoff`. It holds the goal of the handoff and each "In flight" item with its state. Step 1 is the `**Verify:**` commands. Step 2 is the "Next step" of the handoff. If the plan file holds other text, keep it.
3. Call `ExitPlanMode`:
   - **Approve:** the approval is the go-ahead. Run each `**Verify:**` command. Print `Verify: <command> -> <actual> (expected <expected>)` for each one, with the real output. Then start the next step.
   - **Reject:** stay in plan mode. The context stays loaded.
