# Session review

Read this file in `session` mode. It is the review of the session. Follow the rules in `SKILL.md`.

The mode has two scopes:
- **Full review.** The default scope. It saves memories, rules, skill ideas and the handoff.
- **Handoff only.** The user asks for it in the arguments, for example `/debrief handoff only` or `/debrief before /clear`. It changes the handoff of this branch and nothing else.

| Step | Full review | Handoff only |
|---|---|---|
| 1. Check the session | both kinds | open items |
| 2. Find memory candidates | yes | no |
| 3. Propose rules and skills | yes | no |
| 4. Draft the handoff | yes | yes |
| 5. Ask, write and report | yes | yes |

## 1. Check the session

Look in the session for:
- **Durable:** a correction, a gotcha, a constraint, or a decision with its reason. A short lookup has none.
- **Open:** unfinished work, an unfinished task, a running process, a dead end, or work that closes an item of the handoff for this branch.

`TRANSCRIPT` in the script output says if a compaction happened. After a compaction, the summary can miss early corrections. If `compacted: yes`, each line that starts with `U ` is a user message from before the last compaction. Treat these lines as part of the session. If `compacted: unknown`, or if jq is missing, use the session as you see it. Do not read a transcript file yourself, and never read the transcript of another session.

**Nothing found.** Print the end state `nothing to save` (`references/chat-session-memories.md`, "End states"). The summary gives the reason. Change no handoff. Then:
- Full review, plan mode off: ask the `memories` pane alone (`references/panes-session-memories.md`). If the user chooses `Review memories`, start `memories` mode (`references/memory-review.md`).
- Handoff only, or plan mode: ask nothing.
- Print the memory hint (`references/chat-session-memories.md`) only after the user answers `Done`.

**Something found.** In one turn, read the handoff for this branch (`branch=current`) and the memory files whose descriptions relate to this session. Also read each file that a change can edit. Note the background shells, ports and worktrees that still run, the plan file path, and the unfinished tasks. If `active` in `SESSIONS` is more than 0, also read `references/other-sessions.md` in this turn.

## 2. Find memory candidates

Search the whole session for corrections, unusual choices that the user approved, gotchas, constraints, and decisions with their reasons.

Keep a candidate only if all three are true: you checked it this session, it is not obvious, and it will matter again. Delete what code, git history, `CLAUDE.md` or `AGENTS.md` already shows, and what matters only to this session. Write `feedback` and `project` memories with **Why** and **How to apply**. A new fact goes to memory first. If a rule goes to an instruction file (step 3), do not also save it as a memory.

Compare with the existing memories:
- Edit the matching memory. Do not add a duplicate.
- Delete or edit a memory that this session contradicted.
- If a memory disagrees with a loaded instruction file, the instruction file wins. Edit or delete the memory (`SKILL.md`, "Memory and instruction files").
- Add `[[links]]` between related memories.

Auto memory writes during the session. Find the files that it wrote: look for Write and Edit calls in the session, and `this_session=yes` in `MEMORIES`. If `session_id` in `MEMORIES` says `no guess`, no file has `this_session=yes`. Use the Write and Edit calls of the session only. Treat each file that auto memory wrote as saved, and add no copy. Edit one only if it is wrong, vague, or lacks **Why** or **How to apply**. List the others on the `Not saved:` bullet, with the reason `auto memory has it`. Use that reason only for a file that auto memory wrote in this session.

## 3. Propose rules and skills

- **Instruction files.** Propose only rules that stay true after this session, and only rules that must apply in every session. Never add session narrative. Choose the file with `references/instruction-files.md`. Use only files that exist and that have `writable=yes`. If no such file fits, save the rule as a memory. If the user does not say if a rule is for all projects or for this repository, offer both targets.
- **Promotion.** Read each loaded instruction file that this session touched or that a proposed rule would edit. If one rule is in more than one of them, plan the move or the delete that `references/instruction-files.md` ("Promotion") gives. Do not scan other files in `session` mode. `memories` mode does that.
- **Skills.** If the session repeated a defined multi-step procedure, print one `Skill idea:` bullet with the name, the trigger and the steps. Do not build the skill and do not plan a file for it. If a handoff change exists, add a `Suggested skills` line to it. Do not edit a skill that comes from a plugin. Propose the change to the plugin source instead.

## 4. Draft the handoff

Follow `references/handoff-format.md`. Always read the current handoff first, even when its SHA equals HEAD, because another session can have written it. Merge only what is still true:
- Keep each "In flight" item that this session did not close. Keep each item that has the tag of another session (see `references/other-sessions.md`).
- Keep dead ends with their original dates.
- Delete finished and stale items.

If the merged text differs from the current handoff only in the `As of` line, plan no change for it. If nothing is open, plan to delete the handoff. If none exists, plan nothing, and list it on the `Not saved:` bullet. A stale handoff misleads later sessions.

**Overwrite text.** If a handoff exists and the merge differs from it, also draft the overwrite text. It holds only what this session knows: the `As of` line, the goal, and the sections that this session wrote. It keeps each item that has the tag of an active session, and nothing else from the old handoff. The `<n> handoff` pane offers it as `Overwrite` (`references/panes-session-memories.md`). Count the in-flight items and the dead ends that it deletes.

**Expiry.** The full review plans a delete for each other stale handoff in `HANDOFFS`, except a handoff with `active_session=yes`. Handoff only does not expire handoffs.

## 5. Ask, write and report

Build the changes and ask the form (`references/approval-form.md`). The panes are in `references/panes-session-memories.md`. The chat text is in `references/chat-session-memories.md`. Write with `references/writing-files.md`. In plan mode, follow `references/plan-mode.md`.

- If `INDEX` shows `MEMORY.md: missing`, add an `index` change. Each memory change carries its own `MEMORY.md` line. The handoff line is part of the handoff change.
- If auto memory is off, follow `references/auto-memory-off.md`: the `save to` pane, if it applies, and the closing note.
