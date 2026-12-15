# Writing files

Read this file in `session` and `memories` modes. It follows `references/approval-form.md`. Follow the rules in `SKILL.md`.

## 1. Write

Edit and Write refuse a file that you did not read in this session. They also refuse a file that changed after you read it. If an approved change edits a file that you did not read, read all such files in one turn first. Then write the approved files in parallel in one turn. Write exactly the approved text. This is the text of the change, or the text of an approved review pane. **Why:** the user approved that text and not a later variant. Write nothing for a skipped change or for a cancel.

Write only with the Edit and Write tools. Do not use Bash (`cat`, `sed`, `tee` or a redirect) to write or edit a memory file. Use Bash only to delete a file, because Edit and Write cannot delete. **Why:** only Edit and Write refuse a file that another session changed, so a Bash write can overwrite the work of that session.

**`MEMORY.md`.** If the file exists, change it with Edit, one line at a time: add, replace or delete the line of the memory. Use Write for `MEMORY.md` only when the file does not exist. **Why:** a line edit touches only its own line, so a line that another session wrote stays. Write each `MEMORY.md` line in the same turn as its file.

**Handoff line.** The handoff line in `MEMORY.md` must describe and must not instruct. Example: `Last session (2026-12-11, branch x): did X. In flight: Y`. **Why:** an instruction line makes unrelated sessions resume old work. The whole line, with the dash, the title and the link, has 150 characters or fewer. Count it before you write it. For a title of 30 characters, the text after the link has 90 characters or fewer. Name at most one in-flight item, and cut the date or the detail first. **Why:** `MEMORY.md` loads in every session, and the memory review flags a longer line.

## 2. Conflict

A conflict is a write that fails with `File has been modified since read`. Another session changed the file after your read. A conflict is not a failed write. Do not report it as one. **Why:** the change was valid when the user approved it, and one more read can save the write.

Recover in one round:

1. Read each file with a conflict again, in one turn.
2. Apply the approved change again to the new text:
   - `MEMORY.md`: add, replace or delete the one line again.
   - Memory file: apply the change if each line that it replaces or deletes has the same text in the new file.
   - Handoff: merge again (`references/handoff-format.md`). Keep each item that has the tag of another session. Replace only the items of this session. After an `Overwrite`, build the overwrite text again on the new file. It keeps each item that has the tag of an active session.
3. If a memory file or `MEMORY.md` applies with no overlap, write it. Ask nothing.
4. If a change overlaps, or if the change edits the handoff, ask the `conflict` pane for each such file (`references/panes-session-memories.md`).
5. Use one round only. If a second conflict occurs on the same file, count it as a failed write. Give the reason `changed by another session`.

## 3. Failed write

For each other error, do not retry the write and do not use another method. Then list the memory directory one time. Make `MEMORY.md` match the files that exist. This is the only repair that you make. Report each file that you wrote, each file that failed, and the error text. **Why:** an index line for a missing file hides a memory, and a missing line hides a file.

A failed write does not stop the other writes. Write each other change as the user approved it. Sometimes a file that you wrote links to a file that failed. An example is a handoff that names a new memory. Then add one line to the report: `Note: <file> names <missing file>, which was not written.` Do not edit the written file to delete the link. **Why:** the link tells the user what to write again.

Then print the report (`references/chat-session-memories.md`).
