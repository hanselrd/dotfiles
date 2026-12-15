# Other sessions

Read this file when `active` in `SESSIONS` is more than 0, or when a write has a conflict. Follow the rules in `SKILL.md`.

All sessions of one repository share one memory directory. Two sessions can write the same handoff, `MEMORY.md` or memory file. This file tells you how to find them and how to protect their work. The harness refuses a write to a file that changed after you read it. That refusal is the lock, so the skill has no lock file. The recovery is in `references/writing-files.md` ("Conflict").

## The facts

`SESSIONS` in the script output has these lines:

```
current: <id> (given | guessed from the newest transcript | <n> active sessions, no guess)
liveness: <process | guessed>
active: <n>
  <id8> last_write=<m> min branch=<branch> cwd=<path> same_branch=<yes | no> [status=<busy | idle>]
```

- An active session is a Claude Code process that runs now, other than yours, with a transcript in this project.
- The script finds them in the session registry of Claude Code. Each file in the registry names a process and its session. The process must still run, and its start time must match the file. A process that stopped is not active, even if its transcript changed a minute ago. The script then prints `liveness: process`.
- If the registry does not exist, the script uses the old test: a transcript that changed in the last 30 minutes. Then it prints `liveness: guessed`. A guessed session can be a session that the user closed.
- When the script prints `liveness: guessed`, write "may be active" and not "active". The header bullet is in `references/chat-session-memories.md`. Rules 2 to 4 still apply to that session, because it can still run.
- `<id8>` is the first 8 characters of the session id. It is the owner tag in the handoff.
- If the script gives `no guess`, it cannot tell which session is yours. The list then has every active session, and it can include yours. Treat each `this_session` value in `MEMORIES` as unknown. Do not say that auto memory wrote a file in this session.
- `HANDOFFS` has `active_session=yes` for a handoff when an active session works on its branch.

## Rules

1. **Print the bullet.** The chat header has `Other sessions: <n> active (...)`. `memories` mode prints it with the state bullets. **Why:** the user can decide to wait, or to run `/debrief` in the other session first.
2. **Do not expire a handoff that is in use.** A handoff with `active_session=yes` is not stale. `session` mode plans no delete for it, and `pickup` asks no `handoff` pane for it. The memory hint does not count it.
3. **Keep the items of other sessions.** Each "In flight" item has an owner tag (see `references/handoff-format.md`). When you merge the handoff, keep each item that has another tag. Delete such an item only if this session closed it. `Overwrite` keeps each item that has the tag of an active session. Then give the evidence that closed it in `Reason:`. An item with no tag belongs to the session that wrote the older handoff. Keep it unless this session closed it.
4. **Do not change a file of another session in `memories` mode.** If a memory has an `originSessionId` of an active session, do not plan a `delete` or a `merge` for it. Put it on the `Flagged:` bullet with `written by an active session`. **Why:** that session can still change the file, and an edit by the memory review would start a conflict.
5. **Same branch.** If `same_branch=yes` for an active session, add the same-branch `Warning:` bullet to the chat header (`references/chat-session-memories.md`). **Why:** both sessions write one handoff, and the second write must merge the first.

## What a conflict looks like

1. Session A and session B read the handoff.
2. Session A writes the handoff.
3. Session B tries to write. The harness refuses, because the file changed after B read it.
4. Session B reads the new file, merges its own items into it, and asks the user to approve the merged text.

The user sees the merge in a pane. Nothing is lost, and no session overwrites the other.
