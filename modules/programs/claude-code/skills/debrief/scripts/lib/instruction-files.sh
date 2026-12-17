#!/bin/sh
# shellcheck disable=SC2154,SC2034 # the files in lib read and set variables across files
# Claude Code loads CLAUDE.md and CLAUDE.local.md from the working directory and each parent
# directory except "/".
# It loads AGENTS.md in two cases.
#   Case 1: those directories have no CLAUDE.md, .claude/CLAUDE.md or CLAUDE.local.md. The user file
#           does not count.
#   Case 2: a loaded file imports AGENTS.md ("@path") or links to it.
# Imports inside code spans and fenced blocks do not count.
# Files below the working directory are "nested". They load only when Claude works in that subtree,
# so the script only lists them.
# Reads: config_dir, managed_dir, literal_tilde, in_git_repo, git_toplevel, scripts_dir, HOME.
max_import_hops=4

classify_instruction_kind() {
  case "$1" in
  */rules/*.md)
    case "$1" in
    "$config_dir"/rules/* | */.claude/rules/*)
      instruction_kind=rule
      return 0
      ;;
    esac
    ;;
  esac
  case "${1##*/}" in
  AGENTS.md) instruction_kind=agents ;;
  CLAUDE.local.md) instruction_kind=local ;;
  *) instruction_kind=claude ;;
  esac
}

# Call classify_instruction_kind for the same file first.
classify_instruction_layer() {
  case "$1" in
  "$managed_dir"/CLAUDE.md)
    instruction_layer=managed
    return 0
    ;;
  "$config_dir/CLAUDE.md" | "$HOME/.claude/CLAUDE.md" | "$config_dir"/rules/*)
    instruction_layer=user
    return 0
    ;;
  esac
  case "$1" in
  */.claude/*) file_directory=${1%/.claude/*} ;;
  *) file_directory=${1%/*} ;;
  esac
  if [ "$file_directory" = "$git_root_real" ]; then
    if [ "$instruction_kind" = "local" ]; then instruction_layer=local; else instruction_layer=project; fi
  else
    case "$file_directory" in
    "$git_root_real"/*) instruction_layer=subdirectory ;;
    *) instruction_layer=outside ;;
    esac
  fi
}

classify_instruction_file() {
  classify_instruction_kind "$1"
  classify_instruction_layer "$1"
}

# Claude Code edits the real file behind a link, so give this function the real path.
check_file_write_state() {
  file_writable=no
  file_readonly_reason=none
  if [ "$2" = "managed" ]; then
    file_readonly_reason=managed
    return 0
  fi
  case "$1" in
  /nix/store/*) file_readonly_reason=nix-store ;;
  *)
    if [ -w "$1" ]; then file_writable=yes; else file_readonly_reason=permission; fi
    ;;
  esac
}

file_only_imports() {
  found_import=no
  while IFS= read -r line || [ -n "$line" ]; do
    trimmed=${line#"${line%%[![:space:]]*}"}
    trimmed=${trimmed%"${trimmed##*[![:space:]]}"}
    case "$trimmed" in
    "") continue ;;
    @ | @*[[:space:]]*) return 1 ;;
    @*) found_import=yes ;;
    *) return 1 ;;
    esac
  done < "$1"
  [ "$found_import" = yes ]
}

rule_file_has_paths_key() {
  on_first_line=yes
  while IFS= read -r line || [ -n "$line" ]; do
    if [ "$on_first_line" = yes ]; then
      [ "$line" = "---" ] || return 1
      on_first_line=no
      continue
    fi
    case "$line" in
    ---) return 1 ;;
    paths:*) return 0 ;;
    esac
  done < "$1"
  return 1
}

imports_of() {
  import_directory=${1%/*}
  awk -f "$scripts_dir/awk/find-imports.awk" "$1" | while IFS= read -r import_path; do
    case "$import_path" in
    "$literal_tilde"/*) import_path="$HOME/${import_path#"$literal_tilde"/}" ;;
    /*) ;;
    *) import_path="$import_directory/$import_path" ;;
    esac
    real_path "$import_path"
  done || true
}

cache_imports_of() {
  cached_imports=$(imports_of "$1")
  while IFS= read -r cached_import; do
    if [ -n "$cached_import" ]; then
      import_cache="$import_cache$1|$cached_import
"
    fi
  done << EOF
$cached_imports
EOF
}

cached_imports_of() {
  while IFS='|' read -r cached_file cached_import; do
    if [ "$cached_file" = "$1" ]; then printf '%s\n' "$cached_import"; fi
  done << EOF
$import_cache
EOF
  return 0
}

find_imported_files() {
  frontier=$1
  imported_files=""
  hop=0
  while [ "$hop" -lt "$max_import_hops" ] && [ -n "$frontier" ]; do
    next_frontier=""
    while IFS= read -r source_file; do
      [ -f "$source_file" ] || continue
      if [ "$hop" -eq 0 ]; then imports=$(cached_imports_of "$source_file"); else imports=$(imports_of "$source_file"); fi
      while IFS= read -r imported; do
        [ -n "$imported" ] || continue
        if ! list_has_line "$imported_files" "$imported" && ! list_has_line "$next_frontier" "$imported"; then
          next_frontier="$next_frontier$imported
"
        fi
      done << EOF
$imports
EOF
    done << EOF
$frontier
EOF
    imported_files="$imported_files$next_frontier"
    frontier=$next_frontier
    hop=$((hop + 1))
  done
  printf '%s' "$imported_files"
}

# Each output line is "<final file>|<chain>". A file that closes a cycle is a final file.
print_import_leaves() {
  leaves_chain=$2
  leaves_hops=$3
  imports_of "$1" | while IFS= read -r imported; do
    case "$leaves_chain" in
    *"$imported"*) closes_cycle=yes ;;
    *) closes_cycle=no ;;
    esac
    if [ -f "$imported" ] && [ "$leaves_hops" -lt "$max_import_hops" ] && [ "$closes_cycle" = no ] && file_only_imports "$imported"; then
      # The subshell keeps leaves_chain and leaves_hops, because sh has no local variables.
      (print_import_leaves "$imported" "$leaves_chain > $imported" $((leaves_hops + 1)))
    else
      printf '%s|%s\n' "$imported" "$leaves_chain"
    fi
  done
}

add_candidate_if_new() {
  if [ -f "$1" ] && ! list_has_line "$candidate_files" "$1"; then
    candidate_files="$candidate_files$1
"
  fi
}

find_files_up_the_tree() {
  directory=$working_directory
  while [ "$directory" != "/" ]; do
    for relative_name in CLAUDE.md .claude/CLAUDE.md CLAUDE.local.md AGENTS.md; do
      add_candidate_if_new "$directory/$relative_name"
    done
    directory=${directory%/*}
    [ -n "$directory" ] || directory=/
  done
}

find_files_at_fixed_places() {
  for fixed_file in "$managed_dir/CLAUDE.md" "$config_dir/CLAUDE.md" "$HOME/.claude/CLAUDE.md"; do
    add_candidate_if_new "$fixed_file"
  done
  for rules_directory in "$git_root_real/.claude/rules" "$config_dir/rules"; do
    [ -d "$rules_directory" ] || continue
    rule_files=$(find "$rules_directory" \( -type f -o -type l \) -name '*.md' | sort)
    while IFS= read -r rule_file; do
      if [ -n "$rule_file" ]; then add_candidate_if_new "$rule_file"; fi
    done << EOF
$rule_files
EOF
  done
}

prepare_load_decisions() {
  has_claude_file=no
  loaded_start_files=""
  loaded_start_real_paths=""
  import_cache=""
  while IFS= read -r candidate; do
    [ -n "$candidate" ] || continue
    classify_instruction_file "$candidate"
    cache_imports_of "$candidate"
    if [ "$instruction_kind" != "agents" ] && [ "$instruction_kind" != "rule" ] && [ "$instruction_layer" != "user" ] && [ "$instruction_layer" != "managed" ]; then
      has_claude_file=yes
    fi
    if [ "$instruction_kind" != "agents" ]; then
      loaded_start_files="$loaded_start_files$candidate
"
      loaded_start_real_paths="$loaded_start_real_paths$(real_path "$candidate")
"
    fi
  done << EOF
$candidate_files
EOF
  imported_real_paths=$(find_imported_files "$loaded_start_files")
}

# AGENTS.md loads only in the cases in the header of this file.
decide_if_loaded() {
  file_loaded=yes
  file_load_reason=always
  rule_paths_field=""
  if [ "$instruction_kind" = "agents" ]; then
    if list_has_line "$loaded_start_real_paths" "$2"; then
      file_load_reason="link"
    elif list_has_line "$imported_real_paths" "$2"; then
      file_load_reason="import"
    elif [ "$has_claude_file" = no ]; then
      file_load_reason=no-claude-file
    else
      file_loaded=no
      file_load_reason=none
    fi
  elif [ "$instruction_kind" = "rule" ]; then
    if rule_file_has_paths_key "$1"; then rule_has_paths="yes"; else rule_has_paths="no"; fi
    rule_paths_field=" paths=$rule_has_paths"
    if [ "$rule_has_paths" = "yes" ]; then
      # Claude Code loads a rule with a paths key only for matching files.
      file_loaded=conditional
      file_load_reason=paths
    fi
  fi
}

print_import_targets() {
  import_leaves=$(print_import_leaves "$1" "$1" 0)
  while IFS='|' read -r target_path import_chain; do
    [ -n "$target_path" ] || continue
    if [ -f "$target_path" ]; then
      check_file_write_state "$target_path" "$2"
    else
      file_writable=no
      file_readonly_reason=missing
    fi
    echo "  import_target=$target_path writable=$file_writable readonly_reason=$file_readonly_reason via=$import_chain"
  done << EOF
$import_leaves
EOF
}

print_instruction_file() {
  real=$(real_path "$1")
  classify_instruction_file "$1"
  decide_if_loaded "$1" "$real"
  link_target_path="no"
  if [ -L "$1" ]; then link_target_path="$real"; fi
  imports_text=""
  while IFS= read -r imported; do
    if [ -n "$imported" ]; then imports_text="${imports_text:+$imports_text }$imported"; fi
  done << EOF
$(cached_imports_of "$1")
EOF
  check_file_write_state "$real" "$instruction_layer"
  if file_only_imports "$1"; then only_imports="yes"; else only_imports="no"; fi
  echo "file=$1 layer=$instruction_layer kind=$instruction_kind loaded=$file_loaded load_reason=$file_load_reason symlink=$link_target_path imports=${imports_text:-none} writable=$file_writable readonly_reason=$file_readonly_reason$rule_paths_field import_only=$only_imports"
  if [ "$only_imports" = yes ]; then print_import_targets "$1" "$instruction_layer"; fi
}

print_nested_files() {
  nested_files=""
  if [ "$in_git_repo" = yes ]; then
    nested_files=$(git ls-files -co --exclude-standard -- '*CLAUDE.md' '*CLAUDE.local.md' '*AGENTS.md' 2> /dev/null | awk '/\/(CLAUDE\.md|CLAUDE\.local\.md|AGENTS\.md)$/ && !/^\.claude\//')
  fi
  if [ -z "$nested_files" ]; then
    echo "nested: none"
    return 0
  fi
  echo "nested: $(count_lines "$nested_files") files below the working directory (layer=subdirectory, first 15 shown)"
  printf '%s\n' "$nested_files" | head -n 15 | while IFS= read -r nested_file; do
    nested_real=$(real_path "$nested_file")
    classify_instruction_kind "$nested_real"
    check_file_write_state "$nested_real" subdirectory
    echo "  $nested_real kind=$instruction_kind writable=$file_writable readonly_reason=$file_readonly_reason"
  done
}

print_instructions_section() {
  echo
  echo "== INSTRUCTIONS =="
  working_directory=$(pwd -P)
  git_root_real=$(cd "${git_toplevel:-$working_directory}" && pwd -P)
  candidate_files=""
  find_files_up_the_tree
  find_files_at_fixed_places
  if [ -z "$candidate_files" ]; then
    echo "files: none"
  else
    prepare_load_decisions
    while IFS= read -r candidate; do
      if [ -n "$candidate" ]; then print_instruction_file "$candidate"; fi
    done << EOF
$candidate_files
EOF
  fi
  print_nested_files
}
