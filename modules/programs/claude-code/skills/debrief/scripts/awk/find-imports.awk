# A token is an import only when it holds a "/" or ends in ".md", so an @mention does not count.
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
