# Handoff format

Read this file to write `session-handoff-<slug>.md` as a `project` memory. The slug rules are in `SKILL.md`. Use the frontmatter format of the memory section of the system prompt. If auto memory is off, use the format in `references/auto-memory-off.md`. Aim for 15 to 30 lines. Leave out each section that would be empty. Do not write "none".

```markdown
---
name: session-handoff-<slug>
description: Where the last session on <branch> stopped, what is in flight, and the next step
metadata:
  type: project
---

As of <YYYY-MM-DD HH:MM, from `now` in STATE>, branch <branch>, HEAD <short-sha> (<clean|dirty>), session <id8>. Everything below was true then.
Before you act, run `git diff --stat <sha>` and check branches, PRs and files.

**Goal:** one line.
**Done:** what changed and where, by reference.
**Decisions:** `chose X over Y because Z`.
**In flight:** unfinished work and unfinished tasks, one item for each line: `- <item> [<id8>]`. Link the plan file by path.
**Dead ends:** `tried X -> failed because Y (YYYY-MM-DD)`.
**Constraints / errors (verbatim):** exact error text and user constraints, quoted.
**Verify:** `command` -> expected output.
**Running state:** process, port or worktree, and the command that stops it.
**Open questions:** for the user.
**Next step:** one concrete action, tailored to the user's stated focus.
**Suggested skills:** which to call, and each "build with skill-creator" idea.
```

## Rules

- **The `As of` line.** Keep its form. `read-state.sh` reads the date and the SHA from it. Outside git, write `branch (none), HEAD none`. On a detached HEAD, write `branch (detached)`.
- **Owner tag.** `<id8>` is the first 8 characters of the session id. Take it from `current:` in `SESSIONS`. If the script gives no id, leave out `, session <id8>` and the tags. A tag says which session owns the item. **Why:** two sessions can work on one branch, and `pickup` must not give the item of one session to the other. When you merge, keep the tag of each item that you keep. Give your tag to each item that you add. When this session continues an item of another session, replace the tag only if the user says so.
- **Several owners.** Keep the `As of` line of the newest writer. Do not merge two `As of` lines.
- **Done.** Name what changed and where (`path: what area`), in one line. Do not give how or why: the diff holds the details, and a copy goes stale. Cite artifacts (specs, plans, commits, issues) by path or URL. Example: write `modules/services/printing.nix: cups fix`, not "cups.drivers needed lib.mkForce". Keep a reason only when the code does not show it. Keep a number only when the user cares about it.
- **Decisions.** Write only choices that the code does not show.
- **Dead ends.** Carry each dead end forward with its original date. A dead end that keeps recurring becomes its own feedback or project memory. Delete dead ends that no longer touch work in flight.
- **No copies.** Do not repeat a rule that a change saves in a memory or an instruction file. Write `see <file>`. **Why:** two copies drift apart.
- **Secrets and personal data.** Follow the credential rule in `SKILL.md`. Redact personal data.
- **Paths.** Use repository-relative paths for files in the repository. Use absolute paths for files outside it.
- **Verify.** Write a command that only reads, or runs the tests. `pickup` shows each command to the user before it runs it.
