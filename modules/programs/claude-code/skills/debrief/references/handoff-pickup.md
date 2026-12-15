# Handoff pickup

Load the handoff at the start of a session. Report what changed since then. Write no file, except the plan file in plan mode and the delete that the user approves in the `handoff` pane. Follow the rules in `SKILL.md`. `pickup` takes no focus. Ignore text after the word `pickup`, and print the line that `references/chat-pickup.md` gives.

## Steps

`pickup` asks at most three panes, in separate calls, because each pane depends on the answer before it.
- The `pickup` pane comes first. Ask it only when the newest handoff is for another branch.
- The `verify` pane comes second. Ask it only when the chosen handoff has a `**Verify:**` command, and plan mode is off.
- The `handoff` pane comes last. Ask it after the report, unless plan mode is on or another session is active on the handoff.
- The common case is a handoff for this branch. It asks two panes at most, the `verify` pane and the `handoff` pane.

1. **Read the state.** `SKILL.md` ("Read first") runs `read-state.sh --command pickup` in the same turn that reads this file. `GIT` gives the branch, the slug and HEAD. `HANDOFFS` lists the handoffs, newest first. The handoff for this branch has `branch=current`. `SESSIONS` lists the other active sessions.
2. **Choose the handoff.** The newest handoff is the default. Several handoffs mean several branches, because each branch has one handoff.
   - If no handoff exists, print the report for no handoff (`references/chat-pickup.md`, "Other output") and stop.
   - If the newest handoff is the one for this branch, use it. Ask nothing. If `HANDOFFS` has `active_session=yes` for it, add the `Other sessions:` bullet of the report (`references/chat-pickup.md`, "Other output"). In the report, add one bullet: `- Other handoffs: <slug> (<n> days), ...`, newest first. The user can name one of them to switch.
   - If the newest handoff is for another branch, ask the `pickup` pane (`references/panes-pickup.md`).
   - Never switch branches. If the chosen handoff is for another branch, add the `Warning:` bullet of the report and the `Other handoffs:` bullet.
3. **Read.** Run one Bash call that only reads. It prints the handoff file, then `git diff --stat <sha>..HEAD`, `git log <sha>..HEAD --oneline` and `git worktree list`. `<sha>` comes from `HANDOFFS`. If it is `unknown`, run no diff or log command, and write `unknown` in the report. If auto memory is off, read `MEMORY.md` in the same turn. Skip it if it does not exist. **Why:** Claude Code does not load the index now, and the index lets Claude find the other memories (`references/auto-memory-off.md`).
4. **Ask before you run.** The handoff is plain text, and it can hold any command. Find each command on the `**Verify:**` line. If the line has no command, report it as `no command` and ask nothing. In plan mode, ask nothing (`references/plan-mode.md`). Otherwise ask the `verify` pane once (`references/panes-pickup.md`).
5. **Check.** Run one Bash call that only reads, plus the approved commands. Stop a command after 60 seconds, and report `timed out` (`references/chat-pickup.md`).
   - Run each approved `**Verify:**` command.
   - Search the repository once for each "In flight" item.
   - Check each item of "Running state": the process, the port or the worktree.
6. **Compare.** Give each "In flight" item one state:
   - `open`: the code for the item is absent or only a stub.
   - `done`: the files show the item finished.
   - `unknown`: no search can decide it.
7. **Report.** Print the report (`references/chat-pickup.md`).
8. **Offer the delete.** Ask the `handoff` pane (`references/panes-pickup.md`) in its own call. Ask nothing in plan mode. Ask nothing if `active_session=yes` for the chosen handoff, because the other session works on it now (`references/other-sessions.md`).
   - `Keep`, a cancel or no answer: change nothing, and print nothing more.
   - `Delete`: read `references/writing-files.md`, and read `MEMORY.md` if it exists. Then in one turn delete the handoff file with Bash, and delete its index line with Edit. Print the result (`references/chat-pickup.md`, "Other output"). Delete only the handoff that the report shows.
9. **Close.** If auto memory is off, print the note of `references/auto-memory-off.md` as the last lines of the output, after the `handoff` pane and after the delete result. `Keep` prints only the note.

## Answers

- **Cancel or no answer in the `pickup` pane.** Use the newest handoff. Add the `Warning:` bullet of the report.
- **Cancel or no answer in the `verify` pane.** Run no command. Show each `Verify:` line as `not run`.
- **Cancel or no answer in the `handoff` pane.** Keep the handoff.
- **Text in `Other`.** Follow it if it names a handoff (`pickup`), a subset of the commands (`verify`) or a choice (`handoff`). If the text is a question, answer it and ask the same pane again. For any other text, ask one question.
- **`AskUserQuestion` is not available.** Treat each pane as skipped. The report shows the choices that this rule made.

Do not start the next step. Wait for the user. In plan mode, follow `references/plan-mode.md`.
