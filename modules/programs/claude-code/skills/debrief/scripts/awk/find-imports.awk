# Print each "@path" import of a Markdown file, with the "@" removed.
# Imports inside fenced code blocks and code spans do not count.
# A token counts as an import when it holds a "/" or ends in ".md".

/^[[:space:]]*```/ {
  in_fence = !in_fence
  next
}

in_fence { next }

{
  rest = $0
  gsub(/`[^`]*`/, "", rest)
  while (match(rest, /@[^[:space:]`)>"]+/)) {
    token = substr(rest, RSTART + 1, RLENGTH - 1)
    rest = substr(rest, RSTART + RLENGTH)
    if (token ~ /\// || token ~ /\.md$/) print token
  }
}
