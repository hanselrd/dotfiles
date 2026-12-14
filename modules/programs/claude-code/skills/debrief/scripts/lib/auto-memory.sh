#!/bin/sh
# Facts about auto memory: if it is on, why it is off, and where the memory directory is.
# Load this file with ".".
#
# Reads:  memory_dir_argument, config_dir, managed_dir, repo_root, project_dir, literal_tilde.
# Sets:   auto_memory_state (on | off), auto_memory_off_reason, memory_dir, memory_dir_exists (yes | no),
#         memory_store (existing | empty | missing), setting_file_line.

# shellcheck disable=SC2154,SC2034 # the files in lib share their facts in variables: the header names them

# Print an environment value as Claude Code reads it: in lower case and with no spaces.
normalize_env_flag() { # text -> text
  [ -n "$1" ] || return 0
  printf '%s' "$1" | tr '[:upper:]' '[:lower:]' | tr -d ' '
}

# Read autoMemoryEnabled and autoMemoryDirectory from the settings files.
# Claude Code merges the files. A later file wins, and the managed file is last.
# It ignores autoMemoryDirectory in the project file that the repository holds.
# Sets: setting_enabled, setting_enabled_file, setting_memory_dir
read_auto_memory_settings() {
  setting_enabled=""
  setting_enabled_file=""
  setting_memory_dir=""
  project_settings_file="$repo_root/.claude/settings.json"
  for settings_file in "$config_dir/settings.json" "$project_settings_file" "$repo_root/.claude/settings.local.json" "$managed_dir/managed-settings.json"; do
    [ -f "$settings_file" ] || continue
    # One JSON line can hold both keys, so put each key on its own line first.
    # shellcheck disable=SC2020 # three newlines for three characters, so no tr pads the set
    found_settings=$(tr '{},' '\n\n\n' < "$settings_file" | sed -n \
      -e 's/.*"autoMemoryEnabled"[[:space:]]*:[[:space:]]*\([a-z]*\).*/E \1/p' \
      -e 's/.*"autoMemoryDirectory"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/D \1/p')
    while IFS= read -r setting; do
      case "$setting" in
      "E "*)
        setting_enabled=${setting#E }
        setting_enabled_file=$settings_file
        ;;
      "D "*) [ "$settings_file" = "$project_settings_file" ] || setting_memory_dir=${setting#D } ;;
      esac
    done << EOF
$found_settings
EOF
  done
  case "$setting_memory_dir" in
  "$literal_tilde"/*) setting_memory_dir="$HOME/${setting_memory_dir#"$literal_tilde"/}" ;;
  esac
}

# Find why auto memory is off. Claude Code reads these environment values as true.
# Sets: auto_memory_off_reason
find_auto_memory_off_reason() {
  auto_memory_off_reason=""
  disable_flag=$(normalize_env_flag "${CLAUDE_CODE_DISABLE_AUTO_MEMORY:-}")
  simple_flag=$(normalize_env_flag "${CLAUDE_CODE_SIMPLE:-}")
  case "$disable_flag" in
  1 | true | yes | on) auto_memory_off_reason="env CLAUDE_CODE_DISABLE_AUTO_MEMORY=$CLAUDE_CODE_DISABLE_AUTO_MEMORY" ;;
  esac
  case "$simple_flag" in
  "" | 0 | false | no | off) ;;
  *) [ -n "$auto_memory_off_reason" ] || auto_memory_off_reason="env CLAUDE_CODE_SIMPLE=$CLAUDE_CODE_SIMPLE" ;;
  esac
  if [ -z "$auto_memory_off_reason" ]; then
    if [ "$setting_enabled" = "false" ]; then
      auto_memory_off_reason="autoMemoryEnabled=false in $setting_enabled_file"
    else
      auto_memory_off_reason="unknown"
    fi
  fi
}

# Describe the file that holds autoMemoryEnabled. Tell if it links into the Nix store, because Claude Code cannot write there.
# Sets: setting_file_line
describe_setting_file() {
  setting_file_line=""
  [ -n "$setting_enabled_file" ] || return 0
  points_into_nix_store="no"
  if [ -L "$setting_enabled_file" ]; then
    case "$(real_path "$setting_enabled_file")" in
    /nix/store/*) points_into_nix_store="yes" ;;
    esac
  fi
  setting_file_line="setting_file: $setting_enabled_file (autoMemoryEnabled=$setting_enabled, symlink_into_nix_store=$points_into_nix_store)"
}

# Tell if the memory directory holds memory files already.
# Sets: memory_dir_exists, memory_store
classify_memory_store() {
  memory_dir_exists=no
  memory_store="missing"
  [ -d "$memory_dir" ] || return 0
  memory_dir_exists=yes
  memory_store="empty"
  for memory_file in "$memory_dir"/*.md; do
    if [ -e "$memory_file" ]; then
      memory_store="existing"
      break
    fi
  done
}

# With a memory directory argument, auto memory is on and the caller names the directory.
# Without it, auto memory is off and the script finds the directory itself.
detect_auto_memory() {
  auto_memory_off_reason=""
  setting_file_line=""
  if [ -n "$memory_dir_argument" ]; then
    auto_memory_state="on"
    memory_dir="${memory_dir_argument%/}"
  else
    auto_memory_state="off"
    memory_dir="$project_dir/memory"
    read_auto_memory_settings
    if [ -n "$setting_memory_dir" ]; then
      memory_dir="${setting_memory_dir%/}"
    fi
    find_auto_memory_off_reason
    describe_setting_file
  fi
  classify_memory_store
}

print_state_section() {
  echo "== STATE =="
  echo "now: $now_text"
  echo "auto_memory: $auto_memory_state"
  if [ -n "$auto_memory_off_reason" ]; then echo "reason: $auto_memory_off_reason"; fi
  if [ "$memory_dir_exists" = yes ]; then
    echo "memory_dir: $memory_dir"
  else
    echo "memory_dir: $memory_dir (does not exist)"
  fi
  echo "memory_store: $memory_store"
  echo "config_dir: $config_dir"
  if [ -n "$setting_file_line" ]; then echo "$setting_file_line"; fi
}
