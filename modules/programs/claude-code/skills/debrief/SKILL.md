---
name: debrief
description: Run /debrief at the end of a session to save memories, a branch handoff and rules for CLAUDE.md and AGENTS.md. Run /debrief handoff only before /clear. Run /debrief pickup at the start of a session to resume from the handoff. Run /debrief review memories to check or clean up memories. The skill applies only what the user approves.
argument-hint: "[pickup] [focus, or a request such as 'handoff only' or 'review memories']"
disable-model-invocation: true
---

# /debrief

Keep what the next session needs. The result is a few memory files and one handoff for the current branch. The skill shows each change and asks once, in one approval form. It applies only what the user approves.

Each tool call makes Claude read the whole session again. Keep the calls few: read in one turn, ask once, and write in one turn. These steps ask again:
- `pickup` can ask a second pane (`references/handoff-pickup.md`).
- The `save to` pane and the `memories` pane each ask in their own form (`references/form-panes.md`).
- `Review each` and `Each memory` ask one form for each group of 4 panes. More than 4 panes also make more forms.
- `memories` mode asks one more form for each round, and the `next` pane ends each one.
- In plan mode, a rejected `ExitPlanMode` starts another round (`references/plan-mode.md`).
- A `review` pane shows the result of each `Other` instruction (`references/approval-form.md`).
- A question in `Other` gets an answer. An unclear instruction in `Other` gets one question.
- A write conflict asks one pane for each file (`references/writing-files.md`).
- `memories` mode runs the state script a second time when it starts after a `session` review.

## Commands and modes

The arguments are the last line of this text, after `ARGUMENTS:`. If that line is missing, the arguments are empty.

| Command | Mode | Use it | Result |
|---|---|---|---|
| `/debrief [focus]` | `session` | At the end of a session | Memories, instruction-file rules, skill ideas and the handoff. The focus sets the next step. |
| `/debrief handoff only` | `session` | In mid-session, or before `/clear` | The handoff for this branch only |
| `/debrief review memories` | `memories` | To check, review or change memory | A list of all memories, fixes for the findings, and the changes that the request asks for |
| `/debrief pickup` | `pickup` | At the start of a session | A report on the handoff. It writes no file. |

**Routing.** Compare the first word of the arguments with `pickup`, without case. If it matches, run `pickup`. Otherwise read all the arguments as the intent of the user:
- A request for the handoff alone (`handoff`, `just the handoff`, `before /clear`) selects `session` mode with the scope `handoff only`.
- A request about memories selects `memories` mode. The request names a memory number or a memory file, or it says `audit`, `review memories` or `clean up memory`. The text is the request of the first round, for example `merge session-handoff-old.md into project-release.md`. A memory number works only if the user knows it from an earlier inventory. If the text only names the review (`audit`, `review memories`), the request is empty.
- Any other text is the focus of the `session` mode. If the arguments are empty, run `session` mode with no focus.
- If the intent is not clear, ask one question.

The script keeps four command names: `debrief` (the full `session` review), `handoff` (handoff only), `audit` (`memories`) and `pickup`.

## Read first

In one turn, run the script and read the files for the mode. Use parallel tool calls.

`sh "${CLAUDE_SKILL_DIR}/scripts/read-state.sh" --command <script command> --session "${CLAUDE_SESSION_ID}" [<memory-dir>]`. Give the memory directory from the system prompt. If auto memory is off, give no argument. The script only reads. `STATE` has the current time as `now`.

| Mode | Also read |
|---|---|
| `session` | `references/session-review.md`, `references/approval-form.md`, `references/pane-rules.md`, `references/form-panes.md`, `references/chat-output.md`, `references/writing-files.md`, `references/handoff-format.md` |
| `memories` | `references/memory-review.md`, `references/memory-checks.md`, `references/approval-form.md`, `references/pane-rules.md`, `references/form-panes.md`, `references/chat-output.md`, `references/writing-files.md` |
| `pickup` | `references/handoff-pickup.md`, `references/pane-rules.md`, `references/pickup-panes.md`, `references/pickup-report.md` |

- Plan mode: also read `references/plan-mode.md`.
- When `session` starts `memories` mode (the `memories` pane, or text in `ExitPlanMode`), read the files of `memories` mode that you have not read yet.
- Auto memory is off when the system prompt has no memory section. Then also read `references/auto-memory-off.md`. `STATE` shows `auto_memory: off`.
- Read `references/instruction-files.md` when a change edits an instruction file, when a rule can go to one, and in `memories` mode.
- Read `references/other-sessions.md` when `active` in `SESSIONS` is more than 0, or when a write has a conflict.
- An instruction file is `CLAUDE.md`, `.claude/CLAUDE.md`, `CLAUDE.local.md`, `AGENTS.md` or a rule file in a `rules` directory.

## Output

Every mode has the same shape: the header, the footer lines, the panes, and a short report. `references/chat-output.md` and `references/pickup-report.md` own the chat text. `references/pane-rules.md`, `references/form-panes.md` and `references/pickup-panes.md` own the panes. `references/plan-mode.md` owns the plan file. A mode file may name an end line, but it never defines a header, a report or a pane.

- **One header.** `DEBRIEF · <mode> · <summary>`.
- **One verb.** The user applies or skips a change. The report says `applied <n> of <m>`.
- **One way to see more.** The user types `show <n>` or `show all` in `Other` of any pane.
- **One text style.** The chat header is `DEBRIEF · <mode> · <summary>`, and the summary starts in lowercase. A pane header starts in lowercase, except a name such as `AGENTS.md`. An option label uses sentence case with 1 to 5 words. An option description is one sentence with a final period. A chat line has the form `Label: value`. The label starts with a capital letter. The value starts in lowercase, unless it is a name, a path or a command. A line with one clause has no final period. Use straight double quotes. Use `·` between the parts of a header or a state line, ` - ` between the parts of a list line, `,` between items and `->` before a result. One pair of parentheses holds one group.
- **No narration.** Print the result. Print no lead-in, no step narration and no closing recap. A failed write, a secret and a delete keep full detail.

## Glossary

Use each term for one meaning, in every file and in every output.

| Term | Meaning |
|---|---|
| mode | `session`, `memories` or `pickup` |
| surface | Where the user reads: the chat, a pane or the plan file |
| change | One planned write. It touches one file, or more files for a `merge`, a rename or a promotion. |
| round | One pass of `memories` mode: build changes, ask one form, write |
| scope | What `session` covers: the full review, or `handoff only` |
| pane | One question of the approval form |
| form | One `AskUserQuestion` call, with 4 panes at most |
| apply | Write a change that the user approved |
| skip | Do not apply a change |
| handoff | The file `session-handoff-<slug>.md` for one branch |
| memory | A memory file that holds one fact |
| instruction file | A file that the user owns and that loads in full (see "Memory and instruction files") |

## Rules

These rules apply to every mode.

- **Show each change, and ask before you write.** The list pane, a change pane or the plan file shows it. Name each instruction file by its absolute path. **Why:** memory lives in several places, and the user cannot approve a change that they cannot see.
- **Ask separately about instruction files.** Each instruction file gets its own pane in the approval form. A general approval never covers it. **Why:** these files load in every session, and `AGENTS.md` also reaches other AI tools.
- **Keep the harness keys.** When you edit a memory file, keep every key in `metadata` (`node_type`, `originSessionId`, `modified` and unknown keys). Write only `name`, `description` and `metadata.type` yourself. Add no harness key to a file that has none. **Why:** the memory review uses the keys to date relative phrases. A lost key cannot be recovered.
- **Never write a credential-shaped value into memory.** Record where the secret lives. If a memory holds one, plan to replace it, and tell the user to rotate the credential. **Why:** memory files are plain text and load in every session.
- **Never create an instruction file.** Edit only a file that exists and that you can write. If no such file fits, save the rule as a memory. **Why:** the user owns these files, and a new file changes what loads in every session.
- **Never edit an encrypted secret file** (for example `.age` or `.sops.*`). **Why:** a wrong edit breaks the file, and the user must encrypt it again.
- **Never stage, commit or push.** **Why:** the user reviews the diff and stages it.
- **Never write into the memory directory of another project.** **Why:** that project loads the file in sessions that lack this context.
- **Never overwrite the work of another session.** All sessions of one project share the memory directory. If a write fails because the file changed, read the file again and merge. Follow `references/writing-files.md` ("Conflict"). **Why:** the other session wrote text that the user approved too.
- **Read before you write.** Edit and Write refuse a file that you did not read in this session. Read each file that a change edits before the write turn.

## Plan mode

Plan mode ends each turn with `ExitPlanMode`, and its rules win over this skill. So the skill works with it. `session` and `memories` run the review, ask only the `save to` pane and the instruction panes, and write nothing until the user approves the exit. `pickup` prints the report and seeds the plan file. The steps are in `references/plan-mode.md`.

## Memory

Auto memory is on by default. It writes memories during the session, in the directory that this skill uses. `/debrief` runs at the end. It adds what is missing, edits what auto memory wrote, and writes the handoff. If the system prompt has a memory section, use its path, its memory types and its file format.

Claude reads a topic file only when its `description` matches the task. Write a description that names the subject and the condition in which the memory applies.

**Memory and instruction files.** Memory holds what Claude learned: corrections, decisions, gotchas and project state. Only the `MEMORY.md` index loads at the start of a session. Memory has no layers: it is one directory for each repository. Instruction files hold rules that the user owns. They load in full, in layers: managed, user, project, local and subdirectory (`references/instruction-files.md`).
- Write a new fact to memory first, unless auto memory is off (`references/auto-memory-off.md`). Write a rule to an instruction file only when it must apply in every session, and an existing, writable file covers it.
- One fact goes to one place. Layers do not override each other, so write a rule once. If a memory and a loaded instruction file disagree, the instruction file wins. Edit or delete the memory. **Why:** the instruction file loads in full, and Claude can follow either text when two texts disagree.
- Promote a rule that is useful in more than one place to the nearest existing file above those places (`references/instruction-files.md`, "Promotion").
- If auto memory is off, the skill does the work of auto memory in the same directory and format (`references/auto-memory-off.md`).

**Limits of `MEMORY.md`.**
- Load limit: the first 200 lines or 25 KB load, whichever comes first.
- Merge threshold: propose that the user merge related memories near 150 lines or 20 KB.
- Index line: 150 characters or fewer, with the title and the link. If a line is longer, leave out detail from the hook.

**Handoff.** One handoff exists for each branch: `session-handoff-<slug>.md`. Each `session` run merges into it. The slug is the branch name with `/` replaced by `-`. Use `detached-<worktree directory name>` for a detached HEAD, so two detached worktrees keep two handoffs. Use `nobranch` outside git. `GIT` shows the slug. Several handoffs mean several branches, not several runs. Two sessions on one branch share one handoff. Each "In flight" item has the tag of its session (`references/handoff-format.md`).

**Stale handoff.** A handoff is stale when `age_days` is more than 14, or when `branch` is `gone` or starts with `merged`. A handoff with `active_session=yes` is not stale.

**Memory hint.** `HANDOFFS` ends with `memory_issues: <n>`. It counts the index problems, the frontmatter problems and the stale handoffs that the mode read. After the run, if `n` is more than 0, print one last line: `Memory: <n> to fix. Run /debrief review memories.` Do not count an issue that this run fixed. `memories` mode prints no hint, and a cancel prints no hint.
