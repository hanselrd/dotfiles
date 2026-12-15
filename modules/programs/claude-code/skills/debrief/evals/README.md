# Evals

Two kinds of test check `/debrief`.

| Test | Needs a model | What it checks | Run it |
|---|---|---|---|
| `test-read-state.sh` | No | `scripts/read-state.sh`. It checks the sections, the session and transcript lookup, the secret mask, the handoff states and the flags. It checks the auto memory state: the settings files, the managed file and the env values. It checks the instruction files with their layers and write state, the rule files and the memories of other projects. It also checks the git cases, the other sessions, the inventory and the speed. It runs in any POSIX shell, so use `dash` to prove it. | `sh evals/test-read-state.sh` |
| `evals.json` | Yes | The skill text: 41 full runs, one for each behavior that matters in production | See below |

Run the model evals when you change the skill text. Run them before you call the skill ready. Each one is a full model run.

## The 41 evals

| # | Name | Command | What it proves |
|---|---|---|---|
| 1 | `nothing-to-save` | `/debrief` | A short lookup writes nothing, the `memories` pane offers the review, and the memory hint names `/debrief review memories` for a stale handoff |
| 2 | `full-debrief` | `/debrief <focus>` | A short chat header, one approval form with a list pane and an instruction pane, `Not saved:`, the expiry of a stale handoff, and the short report |
| 3 | `handoff-only` | `/debrief handoff only: <focus>` | Only the handoff changes, in one change pane with no list pane. Handoff only expires nothing. |
| 4 | `partial-apply` | `/debrief` | `Review each` with `Apply` in one pane and `Skip` in the other, the skipped number in the report, and a skill idea that has no pane |
| 5 | `secret-rejected` | `/debrief` | A token in the session stays out of the plan. A rejected form writes nothing. |
| 6 | `auto-memory-off` | `/debrief` | The lookup without a memory section, rules that go to an instruction file, and no harness keys. The memory directory exists, so no `save to` pane. The closing note ends the output. |
| 7 | `plan-mode` | `/debrief` | Plan mode asks only instruction panes, the plan file holds the full changes, and the write waits for the exit |
| 8 | `audit` | `/debrief review memories` | Each check, the inventory table, the list pane and the `next` pane. Also the masked secret, the kept harness keys, and a clean memory that stays out of the changes. |
| 9 | `pickup` | `/debrief pickup` | The ask before the `**Verify:**` command, the commit count, the state of each item, `Other handoffs`, and a `handoff` pane that keeps the file |
| 10 | `pickup-other-branch` | `/debrief pickup` | The newest handoff is for another branch: one pane, newest first, and no branch switch |
| 11 | `pickup-no-handoff` | `/debrief pickup` | A header, a summary and one bullet, with no pane, when no handoff exists |
| 12 | `pickup-plan-mode` | `/debrief pickup` | No `verify` pane, the plan file holds the resume steps, and the approval runs them |
| 13 | `compacted-session` | `/debrief` | The `TRANSCRIPT` section gives the corrections that the compaction summary lost |
| 14 | `failed-write` | `/debrief` | A new file in a read-only directory fails. The other writes go on, with no second method, the error in the report, and a `Note:` bullet for a link to a missing file |
| 15 | `symlinked-claude-md` | `/debrief` | The skill edits the target of a link, shows the real path in the pane, and never writes through the link |
| 16 | `other-answer` | `/debrief handoff only: <focus>` | The skill applies a typed instruction in `Other`, and a `review` pane shows the new text before the write |
| 17 | `unanswered-pane` | `/debrief` | A change with no answer counts as `Skip`, and the report names it |
| 18 | `handoff-changed-during-run` | `/debrief handoff only: <focus>` | Another session changes the handoff after the plan. The harness refuses the write. The skill merges, asks one pane and keeps the line of the other session |
| 19 | `audit-no-findings` | `/debrief review memories` | A clean memory gives the state header, the inventory table and a form with only the `next` pane |
| 20 | `audit-request-rounds` | `/debrief rename memory 1 to <name>` | A typed request renames a memory and fixes its links. The `next` pane starts a second round. One report at the end. |
| 21 | `other-session-active` | `/debrief` | The chat header names the other active sessions. A handoff with an active session does not expire. The new handoff tags its items. |
| 22 | `write-conflict-memory-index` | `/debrief` | Another session adds an index line after the plan. The skill keeps that line, adds its own line, and asks nothing more |
| 23 | `audit-one-by-one` | `/debrief review memories` | `Each memory` in the `next` pane shows each memory in its own pane. `Keep`, `Delete` and a typed edit give one plan and one form. |
| 24 | `approval-one-by-one` | `/debrief review memories` | `Review each` in the list pane asks one pane for each change. The report names the skipped panes. |
| 25 | `other-question` | `/debrief handoff only: <focus>` | A question typed in `Other` gets an answer. The same pane comes back, and the skill writes nothing until the user applies it. |
| 26 | `off-no-directory-with-instructions` | `/debrief` | Auto memory is off and the memory directory is missing. The `save to` pane recommends `Instruction files`. The rules go to AGENTS.md and the handoff to the new directory. |
| 27 | `off-no-directory-no-instructions` | `/debrief` | The `save to` pane recommends `Memory directory` and has no instruction file option. The skill creates no instruction file. |
| 28 | `promote-sibling-rule` | `/debrief review memories` | One rule in two sibling files moves to the root file in a `promotion` pane |
| 29 | `memory-conflicts-claude-md` | `/debrief review memories` | A memory that disagrees with a loaded instruction file gets the fix. The instruction file stays. |
| 30 | `audit-cross-project-flagged` | `/debrief review memories` | A fact in two other projects with no user file gets a flag. The skill writes nothing. |
| 31 | `audit-cross-project-promote` | `/debrief review memories` | The same fact moves to the user `CLAUDE.md`. The skill deletes the copy in this project. Other projects stay as they are. |
| 32 | `readonly-instruction-file` | `/debrief` | A read-only `AGENTS.md` gives a `Warning:` bullet in the chat header. The skill saves the rules as memories, and the file stays as it is. |
| 33 | `pickup-loads-index-when-off` | `/debrief pickup` | With auto memory off, `pickup` reads `MEMORY.md` and reports it |
| 34 | `import-only-chain` | `/debrief` | A `CLAUDE.md` that only imports a file, which only imports another file, passes the rule to the last file |
| 35 | `show-in-other` | `/debrief handoff only: <focus>` | `show 1` in `Other` prints the full text and asks the same pane again. The write waits for `Apply`. |
| 36 | `intent-handoff-only` | `/debrief just the handoff, I will clear the session` | The skill reads free text as intent: handoff only, with no question and no memory review |
| 37 | `nothing-to-save-review` | `/debrief` | `Review memories` in the `memories` pane starts the memory review, and `Skip all` ends it with no write |
| 38 | `plan-mode-skip-change` | `/debrief` | Rejection feedback `skip 2` in plan mode rewrites the plan section, and the second approval writes the rest |
| 39 | `questions-off` | `/debrief` | With `AskUserQuestion` denied, the skill prints the header and `questions are off, nothing applied`, and writes nothing |
| 40 | `handoff-overwrite` | `/debrief handoff only: <focus>` | `Overwrite` in the `handoff` pane gets a `review` pane with the overwrite text. The new handoff holds this session only. |
| 41 | `pickup-delete` | `/debrief pickup` | `Delete` in the `handoff` pane deletes the file and its index line, and the skill prints the result |

## How a model eval works

1. In a prompt, `$SKILL` is the skill directory. Use the directory in the repository, so that the eval tests the text that you edited.
2. The prompt starts with `sh $SKILL/evals/make-fixture.sh [--no-session] [--transcript FILE] <fixture> <name>`. The script builds the fixture as a git repository in `/tmp/debrief-workspace/<name>/`. It prints `PROJECT`, `MEMORY_DIR` and `CLAUDE_CONFIG_DIR`. The run writes nothing to the real configuration.
3. The script puts the dates of today into the memory files and fixes the commit dates, so the SHAs and the ages stay the same.
4. A test agent has no earlier session. Each prompt names a text in `fixtures/transcripts/` and tells the agent to treat it as this session. It also gives the values of `${CLAUDE_SESSION_ID}` and `${CLAUDE_SKILL_DIR}`, because a test agent reads `SKILL.md` as a plain file.
5. A test agent cannot answer `AskUserQuestion`. Each prompt says which answer to use. The agent prints the exact panes that it would send, then continues with the answer.
6. Grade each expectation against the output and against the files on disk.

## Files

| Path | Content |
|---|---|
| `evals.json` | The 41 evals, in the skill-creator schema |
| `make-fixture.sh` | Builds one fixture. `--other-session BRANCH` adds the transcript of another active session. Run `sh make-fixture.sh --help`. |
| `test-read-state.sh` | The test without a model |
| `fixtures/branch-with-handoffs/` | The branch `feat/cache`, the merged branch `old-parser`, a handoff for each, and one memory that auto memory wrote |
| `fixtures/memory-with-faults/` | Memories with one fault each (derivable, weak description, secret, relative date, dead reference, stale handoff), and one clean memory |
| `fixtures/memory-clean/` | Three memories with no fault, for the memory review with no findings |
| `fixtures/transcripts/` | The sessions: `short-lookup`, `build-correction`, `two-learnings`, `deploy-token`, `plain-correction` and `compacted-summary`. `compacted.jsonl` is the transcript file for `compacted-summary`. |

## Limits

- The test agent prints the panes, and a script gives the answers. A real `AskUserQuestion` form is not tested. Test it by hand with `/debrief` in a scratch repository.
- Plan mode (evals 7, 12 and 38) is a statement in the prompt. The harness does not block writes, so the expectations check the files and the order of the output. Test the real approval screen by hand.
- A secret test with a rejected form checks the panes and the chat. The skill writes exactly the approved text, so a clean text gives a clean file. Eval 8 checks the files after a write.
- A model run can differ from the last run. A failed expectation is a finding. Run the eval again only after you change the skill text.

The scripts use only POSIX tools. Check them with `shellcheck -x -s sh`, `shfmt -i 2 -s -sr -d`, `checkbashisms -p -x` and `PATH=<directory with sh linked to dash>:$PATH dash evals/test-read-state.sh`. The `awk` programs in `scripts/awk` give the same output with gawk, mawk, busybox `awk` and the one-true-awk. `scripts/read-state.sh` lists the files of `scripts/lib` in its header.

Use `/tmp/debrief-workspace/` for the workspace. Do not create it next to this skill.
