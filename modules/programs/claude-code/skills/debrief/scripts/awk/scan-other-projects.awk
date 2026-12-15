# Print the type and the description of each memory file of the other projects.
# The shell gives the files as arguments. Load frontmatter-value.awk before this file.
# Output: one line for each file, "project|file|type|description", with the description cut at 100 characters.
# A file path ends in "<project>/memory/<file>".

function print_file_entry() {
  if (current_file == "") return
  print current_project "|" current_file "|" (file_type == "" ? "?" : file_type) "|" substr(description, 1, 100)
}

FNR == 1 {
  print_file_entry()
  path_part_count = split(FILENAME, path_parts, "/")
  current_project = path_parts[path_part_count - 2]
  current_file = path_parts[path_part_count]
  file_type = ""
  description = ""
  frontmatter_state = ($0 == "---") ? 1 : 0 # 0: no block, 1: inside the block, 2: the block ended
  next
}

frontmatter_state == 1 && $0 == "---" {
  frontmatter_state = 2
  next
}

frontmatter_state == 1 {
  line = $0
  sub(/^[ \t]+/, "", line)
  if (description == "" && substr(line, 1, 12) == "description:") description = frontmatter_value(line, 12)
  else if (file_type == "" && substr(line, 1, 5) == "type:") file_type = frontmatter_value(line, 5)
}

END { print_file_entry() }
