#!/bin/sh
# POSIX replacements for tools that are not in POSIX: "readlink -f", "stat", "find -mmin"
# and "date -d". Load this file with ".".
# Each function uses only tools and options that POSIX.1-2017 names.
#
# Before you load this file, set scripts_dir to the directory that holds "awk".
# A function keeps its working names in variables with a prefix (rp_, al_, rf_),
# because POSIX sh has no local variables.

# shellcheck disable=SC2154 # the caller sets scripts_dir

link_target() { # symbolic link -> the text of its target, as written
  # shellcheck disable=SC2012 # POSIX has no other way to read a link target
  ls -ld -- "$1" | sed 's/^.* -> //'
}

# Print the absolute path of a file, with each symbolic link resolved.
# The file does not need to exist. The function resolves the directory part and keeps the name.
real_path() { # path -> absolute path
  rp_path=$1
  rp_hops=0
  while [ -L "$rp_path" ] && [ "$rp_hops" -lt 40 ]; do
    rp_next=$(link_target "$rp_path")
    case "$rp_next" in
    /*) rp_path=$rp_next ;;
    *)
      case "$rp_path" in
      */*) rp_path=${rp_path%/*}/$rp_next ;;
      *) rp_path=$rp_next ;;
      esac
      ;;
    esac
    rp_hops=$((rp_hops + 1))
  done
  case "$rp_path" in
  */*)
    rp_dir=${rp_path%/*}
    rp_base=${rp_path##*/}
    ;;
  *)
    rp_dir=.
    rp_base=$rp_path
    ;;
  esac
  [ -n "$rp_dir" ] || rp_dir=/
  if rp_abs=$(cd -P -- "$rp_dir" 2> /dev/null && pwd -P); then
    case "$rp_abs" in
    /) printf '/%s\n' "$rp_base" ;;
    *) printf '%s/%s\n' "$rp_abs" "$rp_base" ;;
    esac
  else
    printf '%s\n' "$rp_path"
  fi
}

# Print one line for each file that changed in the last MAX minutes (all files if MAX is empty).
# MODE "ages" prints "<minutes> <file>". MODE "names" prints only the file.
# "ls" prints the time of the last change with minute precision, in local time. The awk program
# compares it with the local time now. To save one call of date, the caller can set
# ages_now_text to the local time, "YYYY-MM-DD HH:MM".
list_file_ages() { # MAX, MODE, file... -> one line for each recent file
  al_max=$1
  al_mode=$2
  shift 2
  [ $# -gt 0 ] || return 0
  al_now=${ages_now_text:-$(date '+%Y-%m-%d %H:%M')}
  # shellcheck disable=SC2012 # POSIX has no other way to read a time of change
  LC_ALL=C ls -ln -- "$@" 2> /dev/null | awk -v now="$al_now" -v max_minutes="$al_max" -v mode="$al_mode" \
    -f "$scripts_dir/awk/days-since-epoch.awk" -f "$scripts_dir/awk/file-ages.awk"
}

file_ages() { # file... -> "<minutes since the last change> <file>", one line for each file
  list_file_ages "" ages "$@"
}

recent_files() { # directory, minutes -> each *.jsonl file there that changed in the last N minutes
  rf_minutes=$2
  set -- "$1"/*.jsonl
  [ -e "$1" ] || return 0
  list_file_ages "$rf_minutes" names "$@"
}

shift_date() { # YYYY-MM-DD, days (a negative number is earlier) -> the date that many days later
  awk -v start_date="$1" -v offset_days="$2" -f "$scripts_dir/awk/days-since-epoch.awk" -f "$scripts_dir/awk/shift-date.awk"
}
