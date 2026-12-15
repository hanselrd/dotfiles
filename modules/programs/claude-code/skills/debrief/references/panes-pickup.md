# Pickup panes

Read this file when `pickup` asks a pane. The rules for all panes are in `references/panes-shared-rules.md`. Follow the rules in `SKILL.md`.

## Pickup: `pickup`

Question: `Which handoff?` List the handoffs, newest first, with four options at most. The first option is the newest handoff. Add `(Recommended)` only to the handoff for this branch, if the list has it. Each label has the slug and the age, for example `main, 2 days`. Each description is `Read this handoff. It is for this branch.` or `Read this handoff. It is for another branch.`

If only one handoff exists, add the option `Skip` with the description `Read no handoff.` If more than four handoffs exist, name the rest in the question. The user can type one in `Other`.

## Handoff: `handoff`

Use it after the report (`references/handoff-pickup.md`). Ask it alone, in its own call. Question: `Keep or delete the handoff for <slug>?` Add ` <n> items are still open.` when an item is `open` or `unknown`, and ` 1 item is still open.` for one. Unknown items count as open.

| Option | Description |
|---|---|
| `Keep` | `Leave the handoff for the next session.` |
| `Delete` | `Delete the handoff and its index line. <n> open items are lost.` |

- Write `<n> open items are lost.` with the same count, and `1 open item is lost.` for one item. Leave out the sentence when no item is open. Add `(Recommended)` to `Delete` only when each item is `done`. Give `Keep` no recommendation. **Why:** the user decides what to do with open work.

## Verify: `verify`

Question: `Run these commands from the handoff?` for more than one command, and `Run this command from the handoff?` for one. Then list each full command, one for each line.

| Commands | Options |
|---|---|
| One | `Run` with the description `Run the command now.`, and `Skip` with the description `Run no command. The report shows it as not run.` |
| Two or more | `Run all <n>` with the description `Run all <n> commands now, in order.`, and `Skip` with the same description as above |
