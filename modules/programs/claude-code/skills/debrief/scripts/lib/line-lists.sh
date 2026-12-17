#!/bin/sh
# These functions call no other program, so a check starts no process.
count_lines() {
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

list_has_line() {
  case "
$1
" in
  *"
$2
"*) return 0 ;;
  *) return 1 ;;
  esac
}
