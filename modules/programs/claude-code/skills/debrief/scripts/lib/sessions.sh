#!/bin/sh
# shellcheck disable=SC2154,SC2034 # the files in lib read and set variables across files
# Claude Code keeps one registry file for each running session in "$config_dir/sessions".
# The start-time match prevents a false match on a reused pid.
# Without a matching registry file, the script guesses from the transcript age. The guess can
# include a closed session.
# Reads: project_dir, config_dir, requested_session_id, current_branch_slug.
# Sets: liveness, active_session_files, active_session_count, live_status_table,
#       session_id, session_id_note, transcript_file, other_session_count, other_session_lines,
#       active_slugs.
guessed_activity_minutes=30

read_registry_entry() {
  entry_pid=""
  entry_session_id=""
  entry_start_time=""
  entry_status=""
  # Put each key on its own line first, so that one pattern for each key is enough.
  # shellcheck disable=SC2020 # three newlines for three characters, so no tr pads the set
  registry_fields=$(tr '{},' '\n\n\n' < "$1" | sed -n \
    -e 's/.*"pid":\([0-9][0-9]*\).*/pid \1/p' \
    -e 's/.*"sessionId":"\([A-Za-z0-9_-]*\)".*/id \1/p' \
    -e 's/.*"procStart":"\([0-9]*\)".*/start \1/p' \
    -e 's/.*"status":"\([a-z]*\)".*/status \1/p')
  while IFS=' ' read -r field_name field_value; do
    case "$field_name" in
    pid) entry_pid=$field_value ;;
    id) entry_session_id=$field_value ;;
    start) entry_start_time=$field_value ;;
    status) entry_status=$field_value ;;
    esac
  done << EOF
$registry_fields
EOF
}

process_matches_registry() {
  kill -s 0 "$1" 2> /dev/null || return 1
  expected_start=$2
  [ -n "$expected_start" ] && [ -r "/proc/$1/stat" ] || return 0
  IFS= read -r stat_line 2> /dev/null < "/proc/$1/stat" || return 1
  # Field 22 of the stat file is the start time. The name field can hold spaces, so cut through ") "
  # first.
  # Then the start time is field 20.
  # shellcheck disable=SC2086 # split the text into fields on purpose
  set -- ${stat_line##*) }
  [ "${20:-}" = "$expected_start" ]
}

find_active_sessions() {
  liveness="guessed"
  live_status_table=""
  active_session_files=""
  active_session_count=0
  [ -d "$project_dir" ] || return 0
  running_transcripts=""
  for registry_file in "$config_dir"/sessions/*.json; do
    [ -f "$registry_file" ] || continue
    read_registry_entry "$registry_file"
    [ -n "$entry_pid" ] && [ -n "$entry_session_id" ] || continue
    process_matches_registry "$entry_pid" "$entry_start_time" || continue
    liveness="process"
    if [ -f "$project_dir/$entry_session_id.jsonl" ]; then
      running_transcripts="$running_transcripts$project_dir/$entry_session_id.jsonl
"
      live_status_table="$live_status_table$entry_session_id ${entry_status:-unknown}
"
    fi
  done
  if [ "$liveness" = "process" ]; then
    active_session_files=$(printf '%s' "$running_transcripts" | sort)
  else
    active_session_files=$(recent_files "$project_dir" "$guessed_activity_minutes" | sort || true)
  fi
  active_session_count=$(count_lines "$active_session_files")
}

pick_current_session() {
  session_id=""
  session_id_note="unknown"
  transcript_file=""
  # An unexpanded placeholder or a path is not a session id.
  case "$requested_session_id" in
  *[!A-Za-z0-9_-]*) requested_session_id="" ;;
  esac
  if [ -n "$requested_session_id" ] && [ -f "$project_dir/$requested_session_id.jsonl" ]; then
    session_id=$requested_session_id
    session_id_note="given"
  elif [ "$active_session_count" -ge 2 ]; then
    # With two active sessions or more, the newest transcript can belong to another session.
    session_id_note="$active_session_count active sessions, no guess"
  else
    # shellcheck disable=SC2012 # transcript names are UUIDs, so ls is safe
    newest_transcript=$(ls -t "$project_dir"/*.jsonl 2> /dev/null | head -n 1 || true)
    if [ -n "$newest_transcript" ]; then
      session_id=${newest_transcript##*/}
      session_id=${session_id%.jsonl}
      session_id_note="guessed from the newest transcript"
    fi
  fi
  if [ -n "$session_id" ]; then transcript_file="$project_dir/$session_id.jsonl"; fi
}

lookup_live_status() {
  while IFS=' ' read -r status_session_id status_text; do
    if [ "$status_session_id" = "$1" ]; then
      printf '%s\n' "$status_text"
      return 0
    fi
  done << EOF
$live_status_table
EOF
  return 0
}

lookup_file_age() {
  while IFS= read -r age_line; do
    if [ "${age_line#* }" = "$1" ]; then
      printf '%s\n' "${age_line%% *}"
      return 0
    fi
  done << EOF
$2
EOF
  return 0
}

read_transcript_branch_and_cwd() {
  other_branch=""
  other_cwd=""
  # The "h" and "g" commands restore the line, because each "s" command changes it.
  recent_facts=$(tail -n 20 "$1" | sed -n \
    -e 'h' \
    -e 's/.*"gitBranch":"\([^"]*\)".*/B \1/p' \
    -e 'g' \
    -e 's/.*"cwd":"\([^"]*\)".*/C \1/p')
  while IFS= read -r fact; do
    case "$fact" in
    "B "*) other_branch=${fact#B } ;;
    "C "*) other_cwd=${fact#C } ;;
    esac
  done << EOF
$recent_facts
EOF
}

# If the current session is unknown, the list can include it.
find_other_sessions() {
  other_session_count=0
  other_session_lines=""
  active_slugs=" "
  set --
  while IFS= read -r active_file; do
    if [ -n "$active_file" ]; then set -- "$@" "$active_file"; fi
  done << EOF
$active_session_files
EOF
  session_ages=$(file_ages "$@")
  for active_file in "$@"; do
    other_id=${active_file##*/}
    other_id=${other_id%.jsonl}
    [ "$other_id" != "$session_id" ] || continue
    other_session_count=$((other_session_count + 1))
    minutes=$(lookup_file_age "$active_file" "$session_ages")
    read_transcript_branch_and_cwd "$active_file"
    other_slug=""
    if [ -n "$other_branch" ]; then other_slug=$(branch_slug "$other_branch"); fi
    same_branch=no
    if [ -n "$other_slug" ] && [ "$other_slug" = "$current_branch_slug" ]; then same_branch=yes; fi
    if [ -n "$other_slug" ]; then active_slugs="$active_slugs$other_slug "; fi
    short_id=${other_id%"${other_id#????????}"}
    if [ -z "$short_id" ]; then short_id=$other_id; fi
    other_status=$(lookup_live_status "$other_id")
    other_session_lines="$other_session_lines  $short_id last_write=${minutes:-0} min branch=${other_branch:-unknown} cwd=${other_cwd:-unknown} same_branch=$same_branch${other_status:+ status=$other_status}
"
  done
}

print_sessions_section() {
  echo
  echo "== SESSIONS =="
  echo "current: ${session_id:-unknown} ($session_id_note)"
  echo "liveness: $liveness"
  echo "active: $other_session_count"
  if [ -n "$other_session_lines" ]; then printf '%s' "$other_session_lines"; fi
}
