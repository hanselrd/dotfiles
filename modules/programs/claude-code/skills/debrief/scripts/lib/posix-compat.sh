#!/bin/sh
# shellcheck disable=SC2154 # the caller sets scripts_dir
# The script must run where only POSIX tools exist, so these functions replace "readlink -f",
# "stat", "find -mmin" and "date -d".
# A function keeps its working names in prefixed variables (rp_, al_, rf_), because POSIX sh has no
# local variables.
# Reads: scripts_dir.
link_target() {
  # shellcheck disable=SC2012 # POSIX has no other way to read a link target
  ls -ld -- "$1" | sed 's/^.* -> //'
}

# The file can be missing. Then the function resolves only the directory part.
real_path() {
  rp_path=$1
  rp_hops=0
  # 40 is the Linux limit of symbolic links in one path lookup.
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

# MAX is a number of minutes, or empty for no limit. MODE "ages" prints "<minutes> <file>", and
# "names" prints the file.
# The caller can set ages_now_text to "YYYY-MM-DD HH:MM", to skip a call of date.
list_file_ages() {
  al_max=$1
  al_mode=$2
  shift 2
  [ $# -gt 0 ] || return 0
  al_now=${ages_now_text:-$(date '+%Y-%m-%d %H:%M')}
  # shellcheck disable=SC2012 # POSIX has no other way to read a time of change
  LC_ALL=C ls -ln -- "$@" 2> /dev/null | awk -v now="$al_now" -v max_minutes="$al_max" -v mode="$al_mode" \
    -f "$scripts_dir/awk/days-since-epoch.awk" -f "$scripts_dir/awk/file-ages.awk"
}

file_ages() {
  list_file_ages "" ages "$@"
}

recent_files() {
  rf_minutes=$2
  set -- "$1"/*.jsonl
  [ -e "$1" ] || return 0
  list_file_ages "$rf_minutes" names "$@"
}

# A negative offset gives an earlier date. Only the evals call this function.
shift_date() {
  awk -v start_date="$1" -v offset_days="$2" -f "$scripts_dir/awk/days-since-epoch.awk" -f "$scripts_dir/awk/shift-date.awk"
}
