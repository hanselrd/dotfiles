# Approval form

Read this file in `session` and `memories` modes. It defines the changes and the approval flow. `references/panes-session-memories.md` has each pane. `references/chat-session-memories.md` has the chat text. `references/writing-files.md` has the writes. `references/plan-mode.md` has the plan-mode variant. Follow the rules in `SKILL.md`.

## 1. Build the changes

A change is one planned write. It touches one file, or more files for a `merge`, a rename or a promotion. Each change has these fields:

| Field | Values |
|---|---|
| Kind | `handoff`, `memory`, `index` or `instruction` |
| Action | `new`, `edit`, `delete` or `merge` |
| Name | The file name. For an instruction file, the absolute path. |
| Change | One line |
| Reason | One line, in plain words. Do not quote a field name of the script, such as `age_days=60`. |
| Index | `added`, `changed` or `removed`. Add it only when `MEMORY.md` changes. |
| Diff | The text that the change writes |

**Numbers.** Number the changes in one sequence. The handoff of this branch comes first. The other handoff, memory and index changes follow. The instruction changes come last. **Why:** the handoff of this branch and each instruction change have their own panes, and the list pane holds the rest.

**Actions.**
- A `merge` gives the file that stays. Its `Reason:` names the file that the change deletes.
- A promotion is one `instruction` change with the action `edit`. It lists the file that gets the rule first, and each file that loses a copy after it.
- Choose the file for an instruction change with `references/instruction-files.md`.

**Index.** Do not print the index line. Give `MEMORY.md` its own `index` change only when no other change explains it: a line over 150 characters, or a `MEMORY.md` that does not exist. A new `MEMORY.md` has one line for each memory file.

**Diff.** Show only what changes.
- `new`: the full file.
- `edit`: the changed lines with 2 lines of context.
- `delete`: the body of the file, then `(file is deleted)`.
- Print no hunk marker (`@@`) and no note such as `(frontmatter unchanged)`.
- Show a secret value as `****`. Never show the value.

`references/panes-shared-rules.md` sets the length of a diff in a pane. `references/plan-mode.md` sets it in the plan file.

## 2. Ask

Print the chat header first (`references/chat-session-memories.md`). Ask the form only after the header is on screen.

**The `save to` pane.** Ask it alone, in its own form, after the header and before the form. Ask it only when auto memory is off, `memory_store` is `missing`, and the changes include a lasting rule. `handoff only` never asks it. **Why:** the answer changes the other panes. Use the answer to build the form:
- `Instruction files`: apply each `instruction` change as its pane says. The other changes go to the new memory directory.
- `Memory directory`: leave out each `instruction` change that adds a new rule. For each one, plan a `feedback` memory with **Why** and **How to apply**. Print the new list lines. An `instruction` change that only moves or deletes text stays.
- `Skip`: create no memory directory. Leave out each `memory`, `handoff` and `index` change. Each `instruction` change stays. If no change stays, print the end state `all skipped, nothing applied` (`references/chat-session-memories.md`, "End states").

**The form.** One `AskUserQuestion` call holds 4 panes at most.
1. **Handoff pane** `1 handoff`: the change of the handoff of this branch, when one exists. It has the options `Merge`, `Overwrite` and `Skip`, or `Apply` and `Skip` (`references/panes-session-memories.md`). **Why:** the user chooses what happens to the open work of the branch.
2. **List pane** `changes`: each other `handoff`, `memory` and `index` change, one line each. It has the options `Apply all <n>`, `Review each` and `Skip all`.
3. **Instruction panes**: one pane for each `instruction` change. **Why:** these files load in every session, and `AGENTS.md` also reaches other AI tools. A general approval never covers them.

**Special cases.**
- If the list group has one change, ask its change pane. Do not ask a list pane. If it has none, ask no list pane.
- If only the handoff pane and the instruction panes remain, ask those panes only.
- If the panes need more than 4, send forms of 4 panes in the same order. Print the form line (`references/chat-session-memories.md`) before each call.
- In `memories` mode, the `next` pane is the last pane of the last form. It counts in the limit of 4.

**`Review each`.** After the form returns, ask one change pane for each change of the list, in list order. The handoff pane is not part of the list. Put 4 panes in each call. Print the form line (`references/chat-session-memories.md`) before each call. The rules in "No answer" and "Other text" apply with no change.

**No answer.**
- A pane with no answer counts as `Skip`. Report each one as a `No answer:` bullet.
- A timeout with no choice counts as no answer.
- If the user cancels the form (the user rejects it, or the tool returns no answer), apply nothing and print the end state `canceled, nothing applied` (`references/chat-session-memories.md`, "End states").
- If `AskUserQuestion` is not available, print the end state `questions are off, nothing applied` (`references/chat-session-memories.md`, "End states").

**Other text.** Text in `Other` is an instruction about a pane. The form has already returned the other answers. Keep them. Ask only the pane that needs another answer, in a new form. It can ask for an edit, an answer, a different file, a split or a different action.
- `show <n>` or `show all`: print the full text of the change, or of all changes. Then ask the same pane again. A delete shows the text that it deletes. A bare `show` means the change of that pane.
- A question: answer it. Then ask the same pane again.
- An unclear instruction: ask one question.
- An instruction that only selects an option or a change, for example `skip 3 and 5`: do it. Apply the rest of the list. Ask no review pane.
- An instruction that changes the text, the file or the action: do it. Then ask a review pane.
- The answer `Overwrite` in the handoff pane is such a change. The user did not see the new text, so ask a review pane that shows the overwrite text.
- The rules of `SKILL.md` still apply. For example, never write a secret value.

**Review pane.** The user approves the result of each `Other` instruction before you write it. **Why:** Claude can misread the instruction, and the user did not see the new text in the first pane. After the form returns, ask one review pane for each such change. Put 4 panes in each call. Text in `Other` follows the rules above again.

Then write the approved changes (`references/writing-files.md`).
