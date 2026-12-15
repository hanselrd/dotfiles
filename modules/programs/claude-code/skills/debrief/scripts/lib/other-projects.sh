#!/bin/sh
# The memories of the other projects, for the memory review. Load this file with ".".
# The memory review looks for one fact that two projects repeat. The script reads the first lines of
# each file for the type and the description. It skips the index and the handoffs.
# It reads other projects and never writes to them.
#
# Reads: config_dir, memory_dir, scripts_dir

# shellcheck disable=SC2154,SC2034 # the files in lib share their facts in variables: the header names them

max_other_project_lines=200

# Print the memory files of every other project, one for each line.
list_other_project_files() {
  current_memory_real=$(real_path "$memory_dir")
  for other_memory_dir in "$config_dir"/projects/*/memory; do
    [ -d "$other_memory_dir" ] || continue
    [ "$(real_path "$other_memory_dir")" != "$current_memory_real" ] || continue
    for other_file in "$other_memory_dir"/*.md; do
      [ -e "$other_file" ] || continue
      case "${other_file##*/}" in
      MEMORY.md | session-handoff-*) continue ;;
      esac
      printf '%s\n' "$other_file"
    done
  done
}

print_other_projects_section() {
  echo
  echo "== OTHER_PROJECTS =="
  set --
  while IFS= read -r other_file; do
    if [ -n "$other_file" ]; then set -- "$@" "$other_file"; fi
  done << EOF
$(list_other_project_files)
EOF
  if [ $# -eq 0 ]; then
    echo "none"
    return 0
  fi
  entries=$(awk -f "$scripts_dir/awk/frontmatter-value.awk" -f "$scripts_dir/awk/scan-other-projects.awk" "$@" | mask_secrets)
  entry_count=$(count_lines "$entries")
  echo "count: $entry_count (project|file|type|description)"
  printf '%s\n' "$entries" | head -n "$max_other_project_lines"
  if [ "$entry_count" -gt "$max_other_project_lines" ]; then echo "(first $max_other_project_lines shown)"; fi
}
