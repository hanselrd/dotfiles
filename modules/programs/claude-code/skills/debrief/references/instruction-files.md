# Instruction files

Read this file when a change edits an instruction file, or when a rule can go to one. Take the facts from the `INSTRUCTIONS` section of the script output. Follow the rules in `SKILL.md`.

The rule "Never create an instruction file" in `SKILL.md` applies. If no existing, writable file can hold a rule, save the rule as a memory.

Other AI tools read `AGENTS.md` and do not read `CLAUDE.md`. A rule that all tools need goes to `AGENTS.md`. A rule that only Claude Code needs goes to `CLAUDE.md`. User-level files are always `CLAUDE.md` files.

## Layers

A higher layer is more general. All layers load together, and Claude Code does not make one win over another. Do not write the same rule in two layers.

| Layer | Files | Edit |
|---|---|---|
| `managed` | The `CLAUDE.md` file in the managed directory (`/etc/claude-code` on Linux) | Never |
| `user` | `<config_dir>/CLAUDE.md` and `<config_dir>/rules/*.md` | Only for a rule that covers all projects |
| `project` | `CLAUDE.md`, `.claude/CLAUDE.md`, `AGENTS.md` and `.claude/rules/*.md` at the git root | Yes |
| `local` | `CLAUDE.local.md`. It is personal and not checked in. | Yes |
| `subdirectory` | Any of these files below the git root | Yes. It loads only when Claude works in that subtree. |

A file in a directory above the git root has the layer `outside`. Never edit it.

## Facts in the script output

Each `file=` line has these values:
- `layer`: one of the layers above, or `outside`.
- `kind`: `claude`, `local` (`CLAUDE.local.md`), `agents` (`AGENTS.md`) or `rule` (a file in a `rules` directory).
- `loaded`: `yes`, `no` (Claude Code does not read the file in this session) or `conditional` (a rule file with a `paths` key. It loads only for matching files.)
- `load_reason`: `always` for a `CLAUDE.md` file and for a rule file with no `paths` key. For `AGENTS.md`: `import` (a loaded file imports it), `link` (a loaded file is a link to it), `no-claude-file` (no `CLAUDE.md` file exists) or `none` (`loaded=no`). `paths` for a conditional rule file.
- `symlink`: the real path, if the file is a symbolic link.
- `imports`: the files that this file imports with `@path` lines.
- `writable` and `readonly_reason`: `writable=no` means that the real file cannot be edited. The reason is `managed`, `nix-store` or `permission`.
- `paths`: `yes` or `no`, for a rule file only.
- `import_only`: `yes` if each line of the file that is not blank is an `@` import. The next lines are `import_target=` lines. Each one gives the real path of a final file, with its `writable` and `readonly_reason` values. A final file is an imported file that has text of its own. If an imported file only imports other files, the script follows it, up to four hops. `via=` shows the chain.

`nested` lines list files below the working directory (layer `subdirectory`), with their `writable` and `readonly_reason` values. The `/config` setting "Project instructions" can change which files load. The script cannot read it.

## Choose the file

1. Decide what the rule covers: all projects, one person, the whole repository, one subtree, or the area of the working directory.
2. Pick the layer and the directory. Use only files with `writable=yes`.

   | The rule covers | File |
   |---|---|
   | All projects | The `layer=user` file with `kind=claude`. If none exists, save the rule as a memory. Stop here. |
   | One person | The `layer=local` file |
   | The whole repository | The files at the git root |
   | One subtree with a `nested` file | The files of that directory |
   | The area of the working directory | The files of the nearest directory, from the working directory up to the git root, that has a `CLAUDE.md` or `AGENTS.md` file |

3. Classify the rule. A rule that names a Claude Code feature (a slash command, a skill, a hook, a Claude setting, or Claude memory) is Claude-only. Every other rule applies to all tools (build and test commands, code style, conventions). Call it a shared rule.
4. Pick the file in that directory:

   | Case | File |
   |---|---|
   | Claude-only rule | The `kind=claude` file. If none exists, save the rule as a memory. |
   | Personal rule | The `kind=local` file. If none exists, save the rule as a memory. |
   | Shared rule, `AGENTS.md` has `loaded=yes` | The `AGENTS.md` file |
   | Shared rule, `AGENTS.md` has `loaded=no` | Step 6 |
   | Shared rule, no `AGENTS.md` file | The `kind=claude` file. If none exists, save the rule as a memory. |

   A rule file (`kind=rule`) is a target only for a rule that fits the topic of that file. A rule file with `paths=yes` is a target only for a rule about those paths.

   **Import-only files.** If the file that you picked has `import_only=yes`, the imported file is the target. Use the `import_target=` line for the path and the write state. **Why:** the file holds no text of its own, and the user keeps the rules in the imported file.
   - One final file: that file is the target.
   - Several final files: pick the one whose topic fits the rule. If none fits, or two fit, ask one question.
   - The imported file is `AGENTS.md` and the rule is Claude-only: `AGENTS.md` cannot hold it. Add the rule to the import-only file, after the import line.
   - A target with `writable=no` follows "Read-only files". A target with `readonly_reason=missing` is not a target. Use the import-only file itself.
   - The pane shows the path of the imported file in `File:`. `Reason:` names the chain from the `via=` value.

   If a loaded file already has the rule, do not propose it again. Never write one rule into two files.

   Text for `AGENTS.md` must work for every AI tool. Do not name Claude, Claude Code or its features in it. This also applies when `CLAUDE.md` imports `AGENTS.md`, and when one file is a link to the other.
5. Ask before you edit an instruction file. Give each file its own `instruction` change and its own pane (`references/panes-session-memories.md`). Name the absolute path. Add a reason to the question when:
   - The target is a `subdirectory` file: it does not load in this session unless work happens in its subtree.
   - The target is a `user` file: it changes every project.
   - Two files qualify, for example the project file and the user file for a rule of unknown scope: name both, and use the pane `Two files`.
6. A shared rule with an `AGENTS.md` file that has `loaded=no`: if a `CLAUDE.md` file exists in the same directory and has `writable=yes`, plan one `instruction` change with two files. The rule goes into `AGENTS.md`. The line `@AGENTS.md` goes first into that `CLAUDE.md` file. Give both paths. Use the pane `shared`. If no such `CLAUDE.md` file exists, write the rule to the nearest loaded file that can hold it, or save it as a memory.
7. If no instruction file can hold the rule, save it as a memory. Do not propose a new file.

## Read-only files

If the file that a rule needs has `writable=no`, do not edit it. Save the rule as a memory in the memory directory. Print one `Warning:` bullet in the chat header, and print it again in the report (`references/chat-session-memories.md`):

`Warning: <path> is read-only (<reason>). The rule goes to the memory directory. <tail>`

| `readonly_reason` | `<reason>` | `<tail>` |
|---|---|---|
| `managed` | a managed policy file | `Ask the administrator to add the rule.` |
| `nix-store` | a link into the Nix store | `To keep the rule in the file, change the Nix module that writes it.` |
| `permission` | no write permission | `To keep the rule in the file, give yourself write permission.` |

Use this rule also when the only file that covers the rule has `writable=no`. **Why:** the user learns why the rule is a memory, and the memory still helps in the next session.

## Symbolic links

If `CLAUDE.md` links to `AGENTS.md`, or the reverse, the two names are one file. Edit only the real file: the file with `symlink=no` whose path another file shows in its `symlink=` value. Never write through the link, because Edit and Write refuse to do that. The `File:` line of the pane shows the path of the real file.

- Real file is `CLAUDE.md`: any rule goes there. Write a shared rule in plain terms.
- Real file is `AGENTS.md`, shared rule: edit `AGENTS.md`. Use the normal pane.
- Real file is `AGENTS.md`, Claude-only rule: `AGENTS.md` cannot hold it. Save the rule as a memory.
- A link to a path outside the repository: the real file is the target. If it has `writable=yes`, edit it, and say in `Reason:` that the file is outside the repository. If it has `writable=no`, follow "Read-only files".

## Promotion

A rule that is useful in more than one place belongs in a higher layer. Move it to the nearest existing, writable file that covers all those places. Delete the lower copies of an instruction file in the same change. A memory copy is its own `memory` change. Give each move its own pane `promotion`. A plain delete of a lower copy uses the normal change pane.

| What you find | Change | Mode |
|---|---|---|
| One rule in two files or more below one directory (for example two `subdirectory` files) | Move the rule to the nearest common file above them. Delete the copies. | `session` (files that this session touched), `memories` (all loaded files) |
| One rule in a `subdirectory` file and in a `project` file | Delete the `subdirectory` copy. | `session`, `memories` |
| One rule in a `local` file and in a `project` file | Delete the `local` copy. | `session`, `memories` |
| One rule in a `project` file and in the `user` file | Keep both. Put the file on the `Flagged:` bullet. **Why:** the team shares the `project` file, and no one shares the `user` file. | `memories` |
| A memory that repeats a loaded instruction file | Delete the memory (`references/memory-checks.md`, "Derivable"). | `memories` |
| A memory fact that two projects or more repeat, this one included | Add it to the `user` file, if that file exists and has `writable=yes`. A separate `memory` change deletes the copy in this project. Otherwise put it on the `Flagged:` bullet. | `memories` only |
| A rule in a `local` file that the user wants to share | Move it to the `project` file. | Only when the user asks |

- A move from `local` to `project` makes a personal rule visible to the team. A move to `user` changes every project. Say so in `Reason:`.
- Memory has no layers. Its only promotion is from memory to an instruction file.
- A memory fact from other projects comes from `OTHER_PROJECTS`. Read those files and never write to them. Delete only the copy in this project.
- If a file in the move has `writable=no`, follow "Read-only files". Plan no move.
