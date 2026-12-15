# Memory review

Read this file in `memories` mode. The mode reviews all memories, not only the ones from this session. It finds problems, and it makes the changes that the user asks for. It applies nothing until the user approves it. Follow the rules in `SKILL.md`. The mode reads no transcript.

The mode has two inputs. The checks of `references/memory-checks.md` give findings. The request gives the changes that the user types. The request is the text of the arguments, the text in `Other` of the `next` pane, or the text of a rejection in plan mode.

## Entry

The mode starts in three ways:
- The user asks for it in the arguments, for example `/debrief review memories` or `/debrief merge 5 and 9` (the numbers come from an earlier inventory).
- The user chooses `Review memories` in the `memories` pane (`references/session-review.md`).
- The memory hint of a report names it.

Run `read-state.sh --command audit` when the mode starts, and not before. **Why:** most runs of `/debrief` do not need `BODIES`, `INVENTORY` and `OTHER_PROJECTS`. If the mode starts after a `session` review, read the files of this mode in the same turn.

## Steps

1. **Read the state.** `BODIES` has the text of each memory file, so do not read the memory files now. In one turn, read each instruction file with `loaded=yes` or `loaded=conditional` in `INSTRUCTIONS`. Also read each file in the `nested` list (15 files at most). The checks for rules in sibling files need them. `OTHER_PROJECTS` lists the memories of other projects. Read those files only for the check "Fact repeated in other projects".
2. **Run the checks.** Follow `references/memory-checks.md`. This gives findings and flags.
3. **Read the request.** If a request exists, turn it into changes (see "Request"). Add them to the changes of step 5.
4. **Build the changes** (`references/approval-form.md`, section 1). Then print the header, the state header and the inventory (`references/chat-session-memories.md`). Take the values from `STATE`, `INDEX`, `HANDOFFS`, `SESSIONS`, `INSTRUCTIONS`, `INVENTORY` and `OTHER_PROJECTS`.
5. **Ask the form** (`references/approval-form.md`, section 2). The form ends with the `next` pane (`references/panes-session-memories.md`).
6. **Write and report** (`references/writing-files.md`). Edit and Write refuse a file that you did not read. Read each file that an approved change edits, in one turn, before the write turn. Write the approved changes of each round at once. Print the report one time, after the last round. It counts the changes of all rounds. The mode writes memory files and `MEMORY.md` only. It reads instruction files. It writes one only for a promotion that `references/instruction-files.md` allows, or when the user typed a request for it. It never creates one.
7. **Next round.** Start a round in two cases. The user typed text in the `next` pane, or an answer of `Each memory` is not `Keep`. Go to step 3 with that text or those answers as the request. Do not run the checks again. Number the changes from 1 again. In plan mode, continue the numbers. Print the inventory again only if a change of an earlier round added, renamed or deleted a file. Use the numbers of the first inventory for a file that did not change.

## With no findings

Print the end state `no findings (<n> checked)` (`references/chat-session-memories.md`, "End states"), then the state header and the inventory. Then ask a form that has only the `next` pane. **Why:** the user can still review the memories and ask for a change.

If the checks give only flags and no change, print the end state `no changes (<m> flagged)` (`references/chat-session-memories.md`, "End states") and the `Flagged:` bullets after the inventory. Then ask the same form.

If a request exists, step 3 gives changes, and the list is not empty.

In plan mode, ask no `next` pane. Print the end state and the inventory, and stop.

## Request

The request is free text. The user names a memory by its number in the inventory, or by its file name. Turn it into changes:

| The user asks to | Change |
|---|---|
| Change the text, the description or the type of a memory | `edit` |
| Rename a memory | One `edit` change for the new file name. The diff is the full text with the new `name`, and the same change deletes the old file. Add an `edit` change for each other memory that has a `[[link]]` to the old name. The index line is part of the change. |
| Merge two memories | `merge` |
| Split a memory | `edit` of the old file and `new` for each new file |
| Delete a memory | `delete`, and one `edit` change for each other memory that has a `[[link]]` to it. The edit deletes the link. |
| Move a memory to an instruction file | `instruction` change with its own pane, and `delete` of the memory. Use only an existing file with `writable=yes`. If the file has `writable=no`, follow "Read-only files" in `references/instruction-files.md`: the memory stays, and the header has the `Warning:` bullet. |
| Show a memory, or show all | Print the full text from `BODIES`. This is not a change. |

- If the request is not clear, ask one question. Do not guess which memory the user means.
- If a request names a number that is not in the inventory, say so, and ask for the right number.
- A request can conflict with a finding. For example, it edits a memory that a check plans to delete. Then plan one change for the file, and give both reasons.
- The rules of `SKILL.md` apply to a request. Never write a secret value. Never edit an encrypted file. Never write into the memory directory of another project.

## The `next` pane

The `next` pane (`references/panes-session-memories.md`) is the last pane of the last form. It counts in the limit of four panes.

`Done` ends the review. `Each memory` starts the walk-through. Text in `Other` is the request of the next round. If the user chooses `Each memory` and also types text in `Other`, do the walk-through first, and the next round after it.

When the user chooses `Review each` in the list pane, the form has a `next` pane too. Ignore the choice in that `next` pane. If the user typed text there, keep it as the request of the next round. Ask the `next` pane again after the forms of `Review each`, in its own form. **Why:** the user must see the panes before they can say `Done`.

## Each memory

Use this part when the user chooses `Each memory` in the `next` pane. **Why:** a long inventory scrolls off the screen, and the user can read each memory in its own pane without scrolling up.

- Ask one pane for each file in `INVENTORY`, in the order of the inventory (`references/panes-session-memories.md`, "Each memory"). Put 4 panes in each call. Print the form line (`references/chat-session-memories.md`) before each call.
- `Keep` makes no change. `Delete` gives a `delete` change. Text in `Other` is a request for that number. The table in "Request" applies: edit, rename, merge, split or move. If the text is a question, answer it. Then ask the same pane again.
- A pane with no answer counts as `Keep`. If the user cancels a form, stop the walk-through and apply nothing.
- After the last form, collect the answers. If an answer is not `Keep`, go to step 3 with the answers as the request. That round builds the changes and asks a form that ends with the `next` pane. If each answer is `Keep`, print the end state `no changes (<n> kept)` (`references/chat-session-memories.md`, "End states"). Then ask the `next` pane again.

A cancel ends the review. Ask no further pane. Each round writes its approved changes in step 6, so a cancel keeps the writes of the earlier rounds. If an earlier round applied changes, print the end state `canceled, applied <n> of <m> before it` (`references/chat-session-memories.md`, "End states"). Otherwise print the end state `canceled, nothing applied`.

## Plan mode

Each round adds its approved changes to the section of the plan file (`references/plan-mode.md`). The rounds end when the user approves the exit with no further request.
