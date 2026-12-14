#!/bin/sh
# The user messages from before the last compaction. Load this file with ".".
# After a compaction, the summary can miss early corrections. The transcript file keeps every
# message. The script reads the current session only.
#
# Reads: transcript_file, scripts_dir

# shellcheck disable=SC2154,SC2034 # the files in lib share their facts in variables: the header names them

max_messages_shown=120
max_message_characters=300

# Print the number of the last line that marks a compaction, or nothing.
find_compaction_line() { # transcript file -> line number
  last_marker=$(grep -n '"subtype":"compact_boundary"' "$1" | tail -n 1 || true)
  printf '%s\n' "${last_marker%%:*}"
}

# Print each user message from before a line, with each possible secret masked.
# The sed call keeps only the lines that can be user messages. This is a safe filter, because
# jq repeats the check. It saves most of the time, because most lines are replies of the assistant.
print_messages_before() { # transcript file, line number
  sed -n -e "$2 q" -e '/"type":"user"/p' "$1" |
    jq -rR -f "$scripts_dir/jq/user-messages.jq" 2> /dev/null |
    mask_secrets || true
}

print_transcript_section() {
  echo
  echo "== TRANSCRIPT =="
  if [ -z "$transcript_file" ] || [ ! -f "$transcript_file" ]; then
    echo "compacted: unknown (no transcript file)"
    return 0
  fi
  compaction_line=$(find_compaction_line "$transcript_file")
  if [ -z "$compaction_line" ]; then
    echo "compacted: no"
    return 0
  fi
  if ! command -v jq > /dev/null 2>&1; then
    echo "compacted: yes (jq is missing, so the script does not read the transcript)"
    return 0
  fi
  echo "compacted: yes"
  messages=$(print_messages_before "$transcript_file" "$compaction_line")
  if [ -z "$messages" ]; then
    echo "messages: none"
    return 0
  fi
  message_count=$(count_lines "$messages")
  shown_count=$message_count
  if [ "$shown_count" -gt "$max_messages_shown" ]; then shown_count=$max_messages_shown; fi
  echo "messages: $shown_count of $message_count, newest last, each cut at $max_message_characters characters"
  printf '%s\n' "$messages" | tail -n "$max_messages_shown" | awk -v limit="$max_message_characters" '{ print "U " substr($0, 1, limit) }'
}
