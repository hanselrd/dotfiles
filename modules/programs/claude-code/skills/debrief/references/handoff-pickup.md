# Handoff pickup

Load the handoff at the start of a session. Report what changed since then. Write no file, except the plan file in plan mode. Follow the rules in `SKILL.md`. `pickup` takes no focus. Ignore text after the word `pickup`, and print the line that `references/pickup-report.md` gives.

## Steps

`pickup` asks at most two panes, in two separate calls, because the second pane depends on the first answer.
- The `pickup` pane comes first. Ask it only when the newest handoff is for another branch.
- The `verify` pane comes second. Ask it only when the chosen handoff has a `**Verify:**` command, and plan mode is off.
- The common case is a handoff for this branch. It asks one pane at most, the `verify` pane.

1. **Read the state.** `SKILL.md` ("Read first") runs `read-state.sh --command pickup` in the same turn that reads this file. `GIT` gives the branch, the slug and HEAD. `HANDOFFS` lists the handoffs, newest first. The handoff for this branch has `branch=current`. `SESSIONS` lists the other active sessions.
2. **Choose the handoff.** The newest handoff is the default. Several handoffs mean several branches, because each branch has one handoff.
   - If no handoff exists, print the end line for no handoff (`references/pickup-report.md`) and stop.
   - If the newest handoff is the one for this branch, use it. Ask nothing. If `HANDOFFS` has `active_session=yes` for it, add the "active session" line of the report (`references/pickup-report.md`, "Other lines"). After the report, add one line: `Other handoffs: <slug> (<n> days), ...`, newest first. The user can name one of them to switch.
   - If the newest handoff is for another branch, ask the `pickup` pane (`references/pickup-panes.md`).
   - Never switch branches. If the chosen handoff is for another branch, add the `Warning:` line of the report and the `Other handoffs:` line.
3. **Read.** Run one Bash call that only reads. It prints the handoff file, then `git diff --stat <sha>..HEAD`, `git log <sha>..HEAD --oneline` and `git worktree list`. `<sha>` comes from `HANDOFFS`. If it is `unknown`, run no diff or log command, and write `unknown` in the report. If auto memory is off, read `MEMORY.md` in the same turn. Skip it if it does not exist. **Why:** Claude Code does not load the index now, and the index lets Claude find the other memories (`references/auto-memory-off.md`).
4. **Ask before you run.** The handoff is plain text, and it can hold any command. Find each command on the `**Verify:**` line. If the line has no command, report it as `no command` and ask nothing. In plan mode, ask nothing (`references/plan-mode.md`). Otherwise ask the `verify` pane once (`references/pickup-panes.md`).
5. **Check.** Run one Bash call that only reads, plus the approved commands. Stop a command after 60 seconds, and report `timed out` (`references/pickup-report.md`).
   - Run each approved `**Verify:**` command.
   - Search the repository once for each "In flight" item.
   - Check each item of "Running state": the process, the port or the worktree.
6. **Compare.** Give each "In flight" item one state:
   - `open`: the code for the item is absent or only a stub.
   - `done`: the files show the item finished.
   - `unknown`: no search can decide it.
7. **Report.** Print the report (`references/pickup-report.md`). If auto memory is off, print the note of `references/auto-memory-off.md` after it.

## Answers

- **Cancel or no answer in the `pickup` pane.** Use the newest handoff. Add the `Warning:` line of the report
- **Cancel or no answer in the `verify` pane.** Run no command. Show each `Verify:` line as `not run`.
- **Text in `Other`.** Follow it if it names a handoff (`pickup`) or a subset of the commands (`verify`). If the text is a question, answer it and ask the same pane again. For any other text, ask one question.
- **`AskUserQuestion` is not available.** Treat each pane as skipped. The report shows the choices that this rule made.

Do not start the next step. Wait for the user. In plan mode, follow `references/plan-mode.md`.
