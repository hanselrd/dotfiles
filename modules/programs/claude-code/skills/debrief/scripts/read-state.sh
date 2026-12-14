#!/bin/sh
# Read-only facts for /debrief. Usage: sh read-state.sh [--command COMMAND] [--session ID] [MEMORY-DIR]
#
# With a memory-dir argument, auto memory is on and the caller gives the directory.
# With no argument, auto memory is off and the script finds the directory.
# The script prints only the sections that the command uses.
# The script never writes a file. It never prints the value of a possible secret.
# It masks each possible secret in the memory bodies and in the transcript text.
#
# This file chooses the sections and prints them in order. The work is in these files:
#   lib/posix-compat.sh      POSIX replacements for tools that are not in POSIX.
#   lib/line-lists.sh        Count the lines of a list, and search a list.
#   lib/secret-mask.sh       Find and hide possible secrets.
#   lib/git-state.sh         The repository, the branches and the GIT section.
#   lib/auto-memory.sh       The state of auto memory, the memory directory and the STATE section.
#   lib/sessions.sh          The active sessions, the current session and the SESSIONS section.
#   lib/memory-files.sh      The memory files: INDEX, MEMORIES, HANDOFFS, INVENTORY, FLAGS and BODIES.
#   lib/transcript.sh        The TRANSCRIPT section.
#   lib/instruction-files.sh The INSTRUCTIONS section.
#   lib/other-projects.sh    The OTHER_PROJECTS section.
#   awk/*.awk and jq/*.jq    The programs that read the memory files and the transcript.
#
# The files in lib share their facts in shell variables, because POSIX sh has no other way
# to share them. The header of each file names the variables that it reads and sets.
set -eu

LC_ALL=C.UTF-8
export LC_ALL

scripts_dir=${0%/*}
case "$0" in
*/*) ;;
*) scripts_dir=. ;;
esac
# The next lines read the files in lib. Their variables come from this file and from each other.
# shellcheck disable=SC2154,SC2034
{
  # shellcheck source-path=SCRIPTDIR source=lib/posix-compat.sh
  . "$scripts_dir/lib/posix-compat.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/line-lists.sh
  . "$scripts_dir/lib/line-lists.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/secret-mask.sh
  . "$scripts_dir/lib/secret-mask.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/git-state.sh
  . "$scripts_dir/lib/git-state.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/auto-memory.sh
  . "$scripts_dir/lib/auto-memory.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/sessions.sh
  . "$scripts_dir/lib/sessions.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/memory-files.sh
  . "$scripts_dir/lib/memory-files.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/transcript.sh
  . "$scripts_dir/lib/transcript.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/instruction-files.sh
  . "$scripts_dir/lib/instruction-files.sh"
  # shellcheck source-path=SCRIPTDIR source=lib/other-projects.sh
  . "$scripts_dir/lib/other-projects.sh"
}

print_usage() {
  cat << 'EOF'
Usage: read-state.sh [OPTION]... [MEMORY-DIR]
Print read-only facts for /debrief

With MEMORY-DIR, auto memory is on and the script uses that directory.
Without it, auto memory is off and the script finds the directory itself.

  -c, --command COMMAND   debrief (default), handoff, pickup or audit
                          debrief is the full session review, handoff is handoff only,
                          and audit is the memory review.
  -s, --session ID        Id of the current session. It names the transcript file.
  -h, --help              Show this help
EOF
}

# Read the options.
# Sets: command_name, requested_session_id, memory_dir_argument
parse_options() {
  command_name=debrief
  requested_session_id=""
  while [ $# -gt 0 ]; do
    case "$1" in
    -h | --help)
      print_usage
      exit 0
      ;;
    -c | --command)
      [ $# -ge 2 ] || {
        print_usage >&2
        exit 2
      }
      command_name=$2
      shift
      ;;
    --command=*) command_name=${1#--command=} ;;
    -s | --session)
      [ $# -ge 2 ] || {
        print_usage >&2
        exit 2
      }
      requested_session_id=$2
      shift
      ;;
    --session=*) requested_session_id=${1#--session=} ;;
    -*)
      print_usage >&2
      exit 2
      ;;
    *) break ;;
    esac
    shift
  done
  case "$command_name" in
  debrief | handoff | pickup | audit) ;;
  *)
    print_usage >&2
    exit 2
    ;;
  esac
  if [ $# -gt 1 ]; then
    print_usage >&2
    exit 2
  fi
  memory_dir_argument=${1:-}
}

# Choose the sections that the command prints.
# Sets: want_index, want_memories, want_flags, want_instructions, want_bodies,
#       want_inventory, want_transcript, want_others (each yes | no)
choose_sections() {
  want_index=no
  want_memories=no
  want_flags=no
  want_instructions=no
  want_bodies=no
  want_inventory=no
  want_transcript=no
  want_others=no
  case "$command_name" in
  debrief)
    want_index=yes
    want_memories=yes
    want_instructions=yes
    want_transcript=yes
    ;;
  handoff)
    want_index=yes
    want_transcript=yes
    ;;
  audit)
    want_index=yes
    want_memories=yes
    want_flags=yes
    want_instructions=yes
    want_bodies=yes
    want_inventory=yes
    want_others=yes
    ;;
  esac
}

# Set the facts that every section uses.
# Sets: now_text, today, ages_now_text, config_dir, managed_dir, literal_tilde
read_environment() {
  now_text=$(date '+%Y-%m-%d %H:%M')
  today=${now_text%% *}
  ages_now_text=$now_text # posix-compat.sh reads it, to save one call of date
  config_dir="${CLAUDE_CONFIG_DIR:-$HOME/.claude}"
  # The directory of the managed (policy) files. DEBRIEF_MANAGED_DIR is a hook for the tests.
  managed_dir="${DEBRIEF_MANAGED_DIR:-/etc/claude-code}"
  literal_tilde='~' # to match a "~/" prefix
}

print_memory_sections() {
  scan_memory_files
  if [ "$want_index" = yes ]; then print_index_section; fi
  if [ "$want_memories" = yes ]; then print_memories_section; fi
  print_handoffs_section
  if [ "$want_inventory" = yes ]; then print_inventory_section; fi
  if [ "$want_flags" = yes ]; then print_flags_section; fi
  if [ "$want_bodies" = yes ]; then print_bodies_section; fi
}

main() {
  parse_options "$@"
  choose_sections
  read_environment
  detect_repository
  find_active_sessions
  detect_auto_memory
  pick_current_session
  read_git_facts
  find_other_sessions

  print_state_section
  print_git_section
  print_sessions_section
  if [ "$memory_dir_exists" = yes ]; then
    print_memory_sections
  else
    print_missing_memory_dir_note
  fi
  if [ "$want_transcript" = yes ]; then print_transcript_section; fi
  if [ "$want_instructions" = yes ]; then print_instructions_section; fi
  if [ "$want_others" = yes ]; then print_other_projects_section; fi
}

main "$@"
