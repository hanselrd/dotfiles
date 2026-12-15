# Auto memory off

Read this file when the system prompt has no memory section. Every mode still works. Only the steps below change.

Claude Code does not read or write the auto memory directory while auto memory is off, and it loads no `MEMORY.md`. So the skill does the work of auto memory. It uses the same directory, the same file format and the same index. When the user turns auto memory on again, Claude Code reads these files with no change.

## Find the directory

`read-state.sh` finds the directory when you give it no argument. Use the `memory_dir` line of `STATE`. The script reads `autoMemoryDirectory` from the user, local and managed settings. Claude Code ignores that key in the project settings, so the script does too. If no setting has it, the directory is `<config>/projects/<key>/memory/`.

`memory_store` in `STATE` is `existing`, `empty` or `missing`. If it is `missing`, create the directory only when the user approves a write. Print its absolute path in the chat header first, with `(will be created)`.

## What changes

- Nothing writes memory during the session. `/debrief` is the only writer. Never name auto memory as a reason as a `Not saved:` bullet, and skip the `this_session` check.
- Claude Code does not load `MEMORY.md` at session start. `/debrief` still writes the memories and the handoff. `pickup` reads `MEMORY.md` itself (see below). `memories` mode reads the files directly.
- A rule that must apply in every session needs a file that always loads. Memory files do not load now. Choose where the rule goes:

  | Memory directory | Instruction file that can hold the rule | Where the rule goes |
  |---|---|---|
  | Exists | A writable file exists | The instruction file (`references/instruction-files.md`). Give it its own `instruction` change. |
  | Exists | None, or only read-only files | A memory. For a read-only file, print the `Warning:` bullet. |
  | Missing | A writable file exists | The user chooses in the `save to` pane (`references/panes-session-memories.md`). |
  | Missing | None, or only read-only files | The user approves the new directory in the `save to` pane (`references/panes-session-memories.md`). |

  Other memories and the handoff always go to the memory directory. **Why:** they are session state, and the instruction files hold only rules.
- The `save to` pane is in `references/panes-session-memories.md`. The flow of its answers is in `references/approval-form.md`.
- `pickup` also reads `MEMORY.md`, in the same turn as the handoff. Skip it if it does not exist. The index is then in the session, and Claude reads a memory file when its description fits the task. Add one bullet to the report: `Memory index: loaded MEMORY.md (<n> lines) because auto memory is off`.

## File format

The system prompt does not give this format now, so use it:

```markdown
---
name: <short-kebab-case-slug, the same as the file name without .md>
description: <one line: the subject, and the condition in which the memory applies>
metadata:
  type: user | feedback | project | reference
---

<the fact. For feedback and project: add **Why:** and **How to apply:** lines.>
```

- `user`: who the user is, and how they like to work.
- `feedback`: a correction or an approved approach, with the reason.
- `project`: ongoing work, a goal or a constraint that the code does not show. Use absolute dates.
- `reference`: where to find something outside the repository.
- Link related memories with `[[name]]`, where `name` is the `name` of the other memory.
- Add one index line to `MEMORY.md` for each file: `- [Title](file.md) — hook`. Put no memory content in the index.
- Do not add `node_type`, `originSessionId` or `modified`. Only the harness adds them.

## The note

Print this note one time in every run, as the last lines of the output. Print it after the report, and never before a form. This includes `pickup`, `memories`, a cancel and `nothing to save`.

> Auto memory is off (`<reason>`). Saved memories do not load in a new session. Use `/debrief pickup` to read the handoff.
> Recommended: turn auto memory on, because this skill works best with it. `<how>`

**Why:** auto memory is the Claude Code default. Without it, a new session does not see the memories that /debrief saved. The user must open them with `/debrief pickup` or the memory review.

Choose `<how>` with the `reason` and `setting_file` lines of `STATE`:

- The environment has `CLAUDE_CODE_DISABLE_AUTO_MEMORY` with a true value (`1`, `true`, `yes` or `on`): "Unset `CLAUDE_CODE_DISABLE_AUTO_MEMORY` in your environment."
- The environment has `CLAUDE_CODE_SIMPLE`: "Start Claude Code without `CLAUDE_CODE_SIMPLE` (the `--bare` flag sets it)."
- The `setting_file` is in the managed directory (`/etc/claude-code` on Linux): "Ask the administrator to change the managed settings." Do not suggest `/memory`, because it cannot change a managed file.
- A settings file has `autoMemoryEnabled: false`, and `symlink_into_nix_store=yes`: "Set `autoMemoryEnabled = true` in the Nix module that writes this settings file." The `/memory` toggle cannot write to a read-only file, so do not suggest it in this case.
- A settings file that can be written has `autoMemoryEnabled: false`: "Run `/memory` and turn auto memory on, or delete `autoMemoryEnabled: false` from `<file>`."
- The reason is `unknown`: "Run `/memory` to see the state."

Do not turn auto memory on yourself. Do not edit settings. **Why:** the user can have a reason to keep it off (for example, privacy or a shared machine). The user decides.
