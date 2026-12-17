# Run with "jq -rR". The filter fromjson? skips a line that is not JSON.
fromjson?
| select(.type == "user" and (.isCompactSummary | not) and (.isMeta | not))
| .message.content
| if type == "string" then .
  else ([.[]? | select(.type == "text") | .text] | join(" "))
  end
| gsub("\\s+"; " ")
| sub("^ "; "")
| select(length > 0)
# Claude Code writes these messages, so they are not user input.
| select(test("^<(command-|local-command|system-reminder|task-notification)") | not)
| select(startswith("[Request interrupted") or startswith("Another Claude session sent") | not)
