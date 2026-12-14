#!/bin/sh
# Work with a list of lines held in a shell variable, with no call of another program.
# Load this file with ".".

# Print the number of lines in a text. An empty text has 0 lines.
count_lines() { # text -> number
  if [ -z "$1" ]; then
    echo 0
    return 0
  fi
  cl_count=0
  while IFS= read -r _; do
    cl_count=$((cl_count + 1))
  done << EOF
$1
EOF
  echo "$cl_count"
}

# Succeed when the list has a line that is equal to the item. Give a list with one item for each line.
list_has_line() { # list, item -> status
  case "
$1
" in
  *"
$2
"*) return 0 ;;
  *) return 1 ;;
  esac
}
