# The value of a frontmatter line, for example "type: user". Give the line and the length
# of the key with its colon. The result has no leading blanks and no outer double quotes.
# Other programs load this file with an extra "-f" option.
function frontmatter_value(line, key_length,   value) {
  value = substr(line, key_length + 1)
  sub(/^[ \t]+/, "", value)
  gsub(/^"|"$/, "", value)
  return value
}
