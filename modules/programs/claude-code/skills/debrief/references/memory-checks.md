# Memory checks

Read this file in `memories` mode. It has the checks. `references/memory-review.md` has the flow. Turn each finding into a change, or into a flag.

## Mechanical checks

Take these from the script output. Do not run them again yourself.

| Check | Source | Action |
|---|---|---|
| Index: `MEMORY.md` does not exist | `INDEX` | `new` index change, with one line for each file |
| Index: a line over 150 characters, a link without a file, or a file without a line | `INDEX` | `edit` index change |
| Size: `MEMORY.md` is over 150 lines or over 20 KB | `INDEX` | `merge` related memories |
| Frontmatter: a missing key, a type that is not allowed, or a `name` that differs from the file name | `MEMORIES` `problems` | `edit` |
| Stale handoff (see `SKILL.md`) | `HANDOFFS` | `delete` |
| No Why or How to apply in a `feedback` or `project` memory | `FLAGS` | `edit` |
| Relative date in a `project` memory | `FLAGS` | `edit` |
| Dangling `[[link]]` | `FLAGS` | Flag only |
| Possible secret | `FLAGS` | `edit` |
| Fact repeated in other projects | `OTHER_PROJECTS` | `instruction` change, or flag |

- **Relative date.** Write an absolute date only if `modified` gives the date. If there is no `modified`, use the file time (`stat`). If neither gives the date, put the file on the `Flagged:` bullet as `unverified`.
- **Dangling link.** It is not an error. The system prompt allows links to memories that do not exist yet. Put it on the `Flagged:` bullet. Do not edit it. Propose a new memory only if the target is clearly worth writing.
- **Missing Why or How to apply.** Write it from the memory text if the text makes it clear. If it does not, write `**Why:** not recorded` or `**How to apply:** not recorded`. Do not invent a reason.
- **Fact repeated in other projects.** `OTHER_PROJECTS` lists the memories of other projects, one line each. Find a fact that two projects or more hold, this one included, with the same meaning. The names of the files can differ. Read the memory text of the other project only to check the match. If the `user` instruction file exists and has `writable=no`, or no such file exists, put the fact on the `Flagged:` bullet. Otherwise plan the promotion in `references/instruction-files.md` ("Promotion"). The change edits the `user` file. A separate `memory` change deletes the copy in this project. Never write to another project.
- **Possible secret.** `BODIES` shows the value as `****`. Propose to replace the value with where the secret lives. Show the old line in the change with the value replaced by `****`. Never show the value. Tell the user to rotate the credential, and name the service and not the path. If the user skips the change, the report shows a `Flagged:` bullet (`references/chat-session-memories.md`).

## Judgment checks

Do these yourself:

- **Dead reference.** The memory names a file, function, flag or command. Check that it still exists (`ls`, LSP or Grep). If it does not, choose by one rule: `edit` if you can find a replacement, and `delete` if none exists. If the memory also has a dangling `[[link]]` and you delete it, add nothing for the link.
- **Contradiction.** Two memories say opposite things. Mark the older one.
- **Duplicate.** Two memories cover one fact. `merge` them into one file. Keep the `[[links]]`.
- **Derivable.** Code, git history or a loaded instruction file already shows the fact. Propose to `delete` the memory.
- **Conflict with an instruction file.** A memory and a loaded instruction file say opposite things. The instruction file wins. Propose to `edit` or `delete` the memory. Do not edit the instruction file.
- **Rule in two layers.** One rule is in two loaded instruction files of different layers. Follow `references/instruction-files.md` ("Promotion"). Delete the lower copy only where that table says so.
- **Rule repeated in sibling files.** One rule is in two files or more below one directory. Plan the move to the nearest common file that exists and that you can write. If none exists, put the files on the `Flagged:` bullet.
- **Weak description.** The description is too general to find the memory by (for example, "notes" or "misc"). Propose a description that names the subject and the condition in which the memory applies.

## Do not guess

If a check needs a fact that you cannot check, keep the memory. Put it on the `Flagged:` bullet with `unverified` as the evidence. Propose no change for it.

## Other sessions

If a memory has an `originSessionId` of an active session, plan no `delete` and no `merge` for it. Follow `references/other-sessions.md`.

## Map the findings to changes

One finding is one change. Use one change for each file, even when two checks apply to it. Give both checks in `Reason:`, with the evidence (the command or the file that proved it).

- `delete` uses the kind `handoff` for a handoff and `memory` for other files.
- `merge`: the diff is the diff of the file that stays. The same change deletes the other file.
- `edit` of a memory is the default for a fix.
- `edit` of the index is for a problem that no other change explains.
- A move to a higher file is one `instruction` change with the pane `promotion`. A delete of a lower copy is one `instruction` change with the normal change pane. A read-only file gives a flag and no change.
- A flag goes on the `Flagged:` bullet. It has no change.
- The index line of a memory is part of the change of that memory. A `delete` deletes its line. An `edit` that changes the description replaces its line.
