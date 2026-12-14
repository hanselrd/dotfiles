# Pickup panes

Read this file when `pickup` asks a pane. The rules for all panes are in `references/pane-rules.md`. Follow the rules in `SKILL.md`.

## Pickup: `pickup`

Question: `Which handoff?` List the handoffs, newest first, with four options at most. The first option is the newest handoff. Add `(Recommended)` only to the handoff for this branch, if the list has it. Each label has the slug and the age, for example `main, 2 days`. Each description is `Read this handoff. It is for this branch.` or `Read this handoff. It is for another branch.`

If only one handoff exists, add the option `Skip` with the description `Read no handoff.` If more than four handoffs exist, name the rest in the question. The user can type one in `Other`.

## Verify: `verify`

Question: `Run these commands from the handoff?` for more than one command, and `Run this command from the handoff?` for one. Then list each full command, one for each line.

| Commands | Options |
|---|---|
| One | `Run` with the description `Run the command now.`, and `Skip` with the description `Run no command. The report shows it as not run.` |
| Two or more | `Run all <n>` with the description `Run all <n> commands now, in order.`, and `Skip` with the same description as above |
