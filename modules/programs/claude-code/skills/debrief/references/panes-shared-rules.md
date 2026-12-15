# Pane rules

Read this file in every mode that asks a pane. It defines the rules that all panes share and the catalog of panes. `references/panes-session-memories.md` defines the panes of `session` and `memories`. `references/panes-pickup.md` defines the panes of `pickup`. Together, these three files are the only place that defines a pane: the header, the question, the options and the option descriptions. The other files say when to ask a pane and what each answer does. Follow the rules in `SKILL.md`.

## Rules for all panes

- **Header.** Use 12 characters or fewer. A header that starts with a number follows these rules:
  - A change pane has the number of its change in the list of the form. A form with one change has no list, so the number is 1. The number is never the inventory row of the file, and text in `Other` never changes it.
  - A memory pane in `Each memory` has the number of its row in the inventory.
  - A `conflict` pane has the number of the change that conflicted.
  - The list pane `changes` has no number, because it holds many changes.
  The header forms:
  - The list pane: `changes`.
  - A change pane: `<n> <kind>`, for example `1 memory`, `2 handoff`. The kinds are `handoff`, `memory` and `index`. A move to a higher layer has the pane kind `promotion`.
  - An instruction file: `<n> AGENTS.md` or `<n> CLAUDE.md` for a file at the git root. Other headers: `<n> local` for `CLAUDE.local.md`, `<n> user` for a file of the user layer, and `<n> nested` for a file below the git root. Use `<n> rule` for a rule file. Use `<n> imported` for a file that another instruction file imports. The `File:` line gives the full path.
  - A pane for a memory in `Each memory`: `<number> <type>`, for example `4 feedback`.
  - A pane that is not a change: a short label (`save to`, `memories`, `next`, `pickup`, `verify` or `handoff`).
- **Label.** Each option label has 1 to 5 words.
- **Question.** The question has field lines, then the diff or the text, then the hint line. The `memories`, `pickup`, `verify` and `handoff` panes have one question line and no hint line. Each field line has one colon. Put no colon inside a value. Write `add the rule to run just fmt`, not `add: run just fmt`. **Why:** a second colon makes one line look like two fields, and the user reads each pane fast.
- **Diff.** Show 10 lines or fewer, and keep each line to 60 characters or fewer. If the full text is longer, add the line `(<n> more lines. Type "show" in Other.)`. Show a secret value as `****`.
- **Hint line.** The last line is `To do something else, tell Claude in Other.` The list pane and `next` have a longer hint.
- **Options.** The option that applies comes first. `Keep` is the exception: it comes first in `Each memory` and sits before `Delete` in `handoff`. The option that applies nothing is `Skip`. Every option has a description that starts with the result.
- **Recommended.** Add `(Recommended)` only to an option that applies. Never add it to `Skip` or `Keep`. A plain `Apply` and `Skip` pane has no recommendation, because the change is the recommendation. The `changes` pane has no recommendation: its options are `Apply all <n>`, `Review each` and `Skip all`, and none carries a tag.
- **No previews.** Never put a `preview` on an option. **Why:** a pane with a preview has no `Other` row, and the user cannot type an instruction.
- **Other text.** Every pane has the `Other` row. The rules for the text are in `references/approval-form.md`.

## Catalog

| Pane | Options | Use |
|---|---|---|
| `changes` | `Apply all <n>`, `Review each`, `Skip all` | All `handoff`, `memory` and `index` changes, except the handoff of this branch |
| `<n> <kind>` | `Apply`, `Skip` | One change, in `Review each` |
| `<n> AGENTS.md` and the other instruction headers | `Apply`, `Skip` | One instruction change |
| `<n> handoff` | `Merge`, `Overwrite`, `Skip`, or `Apply`, `Skip` | The handoff of this branch |
| `<n> review` | `Apply`, `Skip` | The result of an `Other` instruction |
| `<n> conflict` | `Apply`, `Skip` | A write conflict |
| `<n> promotion` | `Apply`, `Skip` | A rule that moves to a higher layer |
| `<n> two files` | `<first file>`, `<second file>`, `Skip` | A rule with two valid files |
| `<n> shared` | `Both files`, `CLAUDE.md only`, `Skip` | A shared rule for an `AGENTS.md` file that does not load |
| `save to` | `Instruction files`, `Memory directory`, `Skip` | Auto memory is off, and the memory directory is missing |
| `memories` | `Review memories`, `Done` | `session` finds nothing to save |
| `next` | `Done`, `Each memory` | The end of each form of `memories` |
| `<number> <type>` | `Keep`, `Delete` | `Each memory` |
| `pickup` | One option for each handoff | The newest handoff is for another branch |
| `handoff` | `Keep`, `Delete` | The end of the `pickup` report |
| `verify` | `Run`, `Skip` | The handoff has `**Verify:**` commands |
