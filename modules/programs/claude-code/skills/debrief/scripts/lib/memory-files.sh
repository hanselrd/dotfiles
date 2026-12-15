#!/bin/sh
# Facts about the memory files: the index, the files, the handoffs, the inventory,
# the flags and the bodies. Load this file with ".".
#
# One awk pass (awk/scan-memory-files.awk) reads all files. scan_memory_files splits its
# result into the scan_* variables. Each print_*_section function then prints from them.
#
# Reads: command_name, memory_dir, memory_dir_exists, session_id, session_id_note, today,
#        in_git_repo, current_branch_slug, default_branch, local_branches, merged_branches,
#        active_slugs, want_* (which sections the command prints), scripts_dir.
# Sets:  scan_index_line_count, scan_index_problems, scan_file_lines, scan_flag_lines,
#        scan_inventory_lines, scan_inventory_count, scan_handoff_lines, scan_issue_count.

# shellcheck disable=SC2154,SC2034 # the files in lib share their facts in variables: the header names them

# Split the output of the awk scan by tag. Each scan_* variable keeps its lines with a newline at the end.
split_scan_output() { # scan output
  scan_index_line_count=""
  scan_index_problems=""
  scan_file_lines=""
  scan_flag_lines=""
  scan_inventory_lines=""
  scan_inventory_count=0
  scan_handoff_lines=""
  scan_issue_count=0
  while IFS= read -r scan_line; do
    scan_tag=${scan_line%% *}
    scan_text=${scan_line#* }
    case "$scan_tag" in
    INDEX_LINES) scan_index_line_count=$scan_text ;;
    INDEX_PROBLEM)
      scan_index_problems="$scan_index_problems$scan_text
"
      ;;
    FILE)
      scan_file_lines="$scan_file_lines$scan_text
"
      ;;
    FLAG)
      scan_flag_lines="$scan_flag_lines$scan_text
"
      ;;
    INVENTORY)
      scan_inventory_lines="$scan_inventory_lines$scan_text
"
      scan_inventory_count=$((scan_inventory_count + 1))
      ;;
    HANDOFF)
      scan_handoff_lines="$scan_handoff_lines$scan_text
"
      ;;
    ISSUES) scan_issue_count=$scan_text ;;
    esac
  done << EOF
$1
EOF
}

# Print the names of the memory files, as " a.md b.md ".
list_memory_file_names() {
  memory_file_names=" "
  for memory_file in "$memory_dir"/*.md; do
    if [ -e "$memory_file" ]; then memory_file_names="$memory_file_names${memory_file##*/} "; fi
  done
}

# Run the awk scan. "pickup" reads only the handoffs. Every other command reads each file.
scan_memory_files() {
  split_scan_output ""
  [ "$memory_dir_exists" = yes ] || return 0
  list_memory_file_names
  if [ "$command_name" = pickup ]; then
    set -- "$memory_dir"/session-handoff-*.md
  else
    set -- "$memory_dir"/*.md
  fi
  [ -e "$1" ] || return 0
  scan_output=$(awk \
    -v all_file_names="$memory_file_names" -v session_id="$session_id" -v today="$today" \
    -v in_git_repo="$in_git_repo" -v current_slug="$current_branch_slug" -v default_branch="$default_branch" \
    -v local_branches="$local_branches" -v merged_branches="$merged_branches" -v active_slugs="$active_slugs" \
    -v find_problems="$want_flags" -v build_inventory="$want_inventory" \
    -v count_index_issues="$want_index" -v count_file_problems="$want_memories" \
    -f "$scripts_dir/awk/days-since-epoch.awk" -f "$scripts_dir/awk/frontmatter-value.awk" -f "$scripts_dir/awk/scan-memory-files.awk" \
    "$@")
  split_scan_output "$scan_output"
}

print_index_section() {
  echo
  echo "== INDEX =="
  index_file="$memory_dir/MEMORY.md"
  if [ ! -f "$index_file" ]; then
    echo "MEMORY.md: missing"
    return 0
  fi
  index_bytes=$(wc -c < "$index_file")
  echo "MEMORY.md: ${scan_index_line_count:-0} lines, ${index_bytes##* } bytes"
  if [ -n "$scan_index_problems" ]; then
    printf '%s' "$scan_index_problems"
  else
    echo "index_problems: none"
  fi
}

print_memories_section() {
  echo
  echo "== MEMORIES =="
  echo "session_id: ${session_id:-unknown} ($session_id_note)"
  printf '%s' "$scan_file_lines"
}

print_handoffs_section() {
  echo
  echo "== HANDOFFS =="
  if [ -n "$scan_handoff_lines" ]; then
    printf '%s' "$scan_handoff_lines"
  else
    echo "none"
  fi
  # The issue count is a free result of the scan. The hint line of the skill uses it.
  echo "memory_issues: $scan_issue_count"
}

# One numbered line for each memory, for the memory review.
print_inventory_section() {
  echo
  echo "== INVENTORY =="
  if [ -z "$scan_inventory_lines" ]; then
    echo "count: 0"
    return 0
  fi
  echo "count: $scan_inventory_count"
  echo "(number type file modified index description; the numbers stay the same during one run)"
  printf '%s' "$scan_inventory_lines"
}

# The format problems that the scan found, and each possible secret.
print_flags_section() {
  echo
  echo "== FLAGS =="
  flag_lines=$scan_flag_lines
  set -- "$memory_dir"/*.md
  if [ -e "$1" ]; then
    secret_hits=$(find_possible_secrets "$@")
    if [ -n "$secret_hits" ]; then
      flag_lines="$flag_lines$secret_hits
"
    fi
  fi
  if [ -n "$flag_lines" ]; then
    printf '%s' "$flag_lines"
  else
    echo "none"
  fi
}

# The first 200 lines of each memory file, for the memory review. Each possible secret shows as ****.
print_bodies_section() {
  echo
  echo "== BODIES =="
  echo "(first 200 lines of each file, each possible secret masked as ****)"
  set -- "$memory_dir"/*.md
  [ -e "$1" ] || return 0
  awk 'FNR == 1 { line_count = 0; name = FILENAME; sub(/.*\//, "", name); print "--- " name } ++line_count <= 200' "$@" | mask_secrets
}

print_missing_memory_dir_note() {
  echo
  echo "(memory directory does not exist: memory sections skipped)"
}
