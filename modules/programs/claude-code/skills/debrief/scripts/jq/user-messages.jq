# Print the text of each message that the user typed, one message for each line.
# Input: one JSON line of a session transcript for each input line (use "jq -rR").
# The filter skips a line that is not valid JSON.
fromjson?
| select(.type == "user" and (.isCompactSummary | not) and (.isMeta | not))
| .message.content
# The content is a text, or a list of blocks. Keep the text blocks.
| if type == "string" then . else ([.[]? | select(.type == "text") | .text] | join(" ")) end
| gsub("\\s+"; " ") | sub("^ "; "")
| select(length > 0)
# Skip the messages that Claude Code writes: commands, reminders, notifications, interrupts.
| select(test("^<(command-|local-command|system-reminder|task-notification)") | not)
| select(startswith("[Request interrupted") or startswith("Another Claude session sent") | not)
