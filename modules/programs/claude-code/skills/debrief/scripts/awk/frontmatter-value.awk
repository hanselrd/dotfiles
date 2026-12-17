# The argument key_length counts the colon.
function frontmatter_value(line, key_length,   value) {
  value = substr(line, key_length + 1)
  sub(/^[ \t]+/, "", value)
  gsub(/^"|"$/, "", value)
  return value
}
