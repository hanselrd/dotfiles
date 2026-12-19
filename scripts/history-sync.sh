#!/bin/sh
set -eu

LC_ALL=C
export LC_ALL

dry_run=false
verbose=false
mode=sync
backup=false
bash_file=${HOME}/.bash_history
zsh_file=${ZDOTDIR:-$HOME}/.zsh_history
zsh_format=auto

work=
staged=
lock=
locked=false

usage() {
  cat << 'EOF'
Usage: history-sync [OPTION]...
Sync shell history between bash and zsh

  -n, --dry-run          Perform a trial run without making changes
  -v, --verbose          Enable verbose logging
  -s, --status           Show sync status without making changes
  -b, --backup           Back up each changed file before writing
      --bash-file FILE   Set bash history file (default: $HOME/.bash_history)
      --zsh-file FILE    Set zsh history file
                         (default: ${ZDOTDIR:-$HOME}/.zsh_history)
      --zsh-format FMT   Set zsh write format (auto, extended, plain)
                         (default: auto)
  -h, --help             Show this help

Keeps the newest copy of each command. Entries without a timestamp get
epoch 0. Open shells keep their own history in memory until they exit.
Exit status of --status: 0 if in sync, 1 if out of sync.
EOF
}

run() {
  if [ "$verbose" = true ]; then
    printf '%s\n' "$*"
  fi
  if [ "$dry_run" != true ]; then
    "$@"
  fi
}

need_value() {
  if [ $# -lt 2 ]; then
    echo "option '$1' requires a value" >&2
    usage >&2
    exit 2
  fi
}

cleanup() {
  if [ -n "$staged" ]; then
    rm -f "$staged"
  fi
  if [ "$locked" = true ]; then
    rm -f "$lock"
  fi
  if [ -n "$work" ]; then
    rm -rf "$work"
  fi
}

while [ $# -gt 0 ]; do
  case "$1" in
  -n | --dry-run) dry_run=true ;;
  -v | --verbose) verbose=true ;;
  -h | --help)
    usage
    exit 0
    ;;
  -s | --status) mode=status ;;
  -b | --backup) backup=true ;;
  --bash-file)
    need_value "$@"
    bash_file=$2
    shift
    ;;
  --bash-file=*) bash_file=${1#--bash-file=} ;;
  --zsh-file)
    need_value "$@"
    zsh_file=$2
    shift
    ;;
  --zsh-file=*) zsh_file=${1#--zsh-file=} ;;
  --zsh-format)
    need_value "$@"
    zsh_format=$2
    shift
    ;;
  --zsh-format=*) zsh_format=${1#--zsh-format=} ;;
  *)
    usage >&2
    exit 2
    ;;
  esac
  shift
done

case "$zsh_format" in
auto | extended | plain) ;;
*)
  printf "failed to match on zsh format: '%s'\n" "$zsh_format" >&2
  exit 2
  ;;
esac

# Record: ts, source (0 bash, 1 zsh), line number, duration, escaped command.
# Escaping turns "\" into "\\" and a newline into "\n", so one record is one line.
awk_lib=$(cat << 'EOF'
function enc(s,   out, p) {
  out = ""
  while ((p = index(s, "\\")) > 0) {
    out = out substr(s, 1, p) "\\"
    s = substr(s, p + 1)
  }
  return out s
}
function dec(s, nl,   out, p, c) {
  if (index(s, "\\") == 0) return s
  out = ""
  while ((p = index(s, "\\")) > 0) {
    c = substr(s, p + 1, 1)
    out = out substr(s, 1, p - 1) (c == "n" ? nl : c)
    s = substr(s, p + 2)
  }
  return out s
}
function body(   n) {
  n = length($1 $2 $3 $4)
  return substr($0, n + 5)
}
function init_bytes(   i) {
  for (i = 1; i < 256; i++) {
    chr[i] = sprintf("%c", i)
    ord[chr[i]] = i
  }
  mark = chr[131]
}
function xor32(c) {
  return (int(c / 32) % 2) ? c - 32 : c + 32
}
function unmeta(s,   out, p) {
  out = ""
  while ((p = index(s, mark)) > 0) {
    if (p == length(s)) break
    out = out substr(s, 1, p - 1) chr[xor32(ord[substr(s, p + 1, 1)])]
    s = substr(s, p + 2)
  }
  return out s
}
function meta(s,   out, i, n, c, k) {
  if (s !~ "[\203-\242]") return s
  out = ""
  n = length(s)
  for (i = 1; i <= n; i++) {
    c = substr(s, i, 1)
    k = ord[c]
    out = out ((k >= 131 && k <= 162) ? mark chr[xor32(k)] : c)
  }
  return out
}
EOF
)

parse_bash() {
  awk "$awk_lib"'
  /^#[0-9]+$/ { ts = substr($0, 2) + 0; pending = 1; next }
  $0 == "" { pending = 0; next }
  {
    n++
    printf "%d\t0\t%d\t0\t%s\n", pending ? ts : 0, n, enc($0)
    pending = 0
  }
  ' "$1"
}

parse_zsh() {
  awk -v fmt="$2" "$awk_lib"'
  function emit() {
    if (cmd == "") return
    n++
    printf "%d\t1\t%d\t%d\t%s\n", ts, n, dur, cmd
  }
  BEGIN { init_bytes() }
  {
    line = unmeta($0)
    if (!cont) {
      cmd = ""
      if (match(line, /^: [0-9]+:[0-9]+;/)) {
        split(substr(line, 3, RLENGTH - 3), a, ":")
        ts = a[1] + 0
        dur = a[2] + 0
        text = substr(line, RLENGTH + 1)
        extended++
      } else {
        ts = 0
        dur = 0
        text = line
        plain++
      }
    } else {
      text = line
    }
    if (substr(text, length(text)) == "\\") {
      cmd = cmd enc(substr(text, 1, length(text) - 1)) "\\n"
      cont = 1
      next
    }
    cmd = cmd enc(text)
    cont = 0
    emit()
  }
  END {
    if (cont) emit()
    print extended + 0, plain + 0 > fmt
  }
  ' "$1"
}

merge() {
  sort -t "$tab" -k1,1n -k2,2n -k3,3n "$@" | awk -F '\t' "$awk_lib"'
  {
    rec[NR] = $0
    key[NR] = dec(body(), "; ")
    last[key[NR]] = NR
  }
  END {
    for (i = 1; i <= NR; i++) {
      if (last[key[i]] == i) print rec[i]
    }
  }
  '
}

# Bash stores one line per command, so newlines join as "; " like cmdhist does.
# Bash also rejects a "#0" timestamp, so epoch 0 entries get no timestamp line.
write_bash() {
  awk -F '\t' "$awk_lib"'
  {
    if ($1 > 0) printf "#%s\n", $1
    print dec(body(), "; ")
  }
  ' "$1"
}

write_zsh() {
  awk -F '\t' -v extended="$2" "$awk_lib"'
  BEGIN { init_bytes() }
  {
    text = meta(dec(body(), "\\\n"))
    if (extended) printf ": %s:%s;%s\n", $1, $4, text
    else print text
  }
  ' "$1"
}

compare() {
  awk -F '\t' -v bash_rec="$1" "$awk_lib"'
  {
    k = dec(body(), "; ")
    if (FILENAME == bash_rec) b[k] = 1
    else z[k] = 1
  }
  END {
    for (k in b) {
      nb++
      if (k in z) both++
    }
    for (k in z) nz++
    union = nb + nz - both
    printf "%d %d %d %d %d %d %.1f\n", nb, nz, both, nb - both, nz - both, union, union ? 100 * both / union : 100
  }
  ' "$1" "$2"
}

write_file() {
  if cmp -s "$1" "$2" 2> /dev/null; then
    printf '%s: unchanged\n' "$3"
    return
  fi
  if [ "$dry_run" = true ]; then
    printf '%s: would write %s entries\n' "$3" "$4"
    return
  fi
  if [ "$backup" = true ] && [ -e "$2" ]; then
    run cp -p "$2" "$2.bak.$stamp"
    printf '%s: backup %s\n' "$3" "$2.bak.$stamp"
  fi
  staged=$(mktemp "$2.XXXXXX")
  cat "$1" > "$staged"
  mv -f "$staged" "$2"
  staged=
  printf '%s: wrote %s entries\n' "$3" "$4"
}

tab=$(printf '\t')
stamp=$(date +%Y%m%d%H%M%S)

trap cleanup EXIT
trap 'exit 1' HUP INT TERM

if [ "$mode" = sync ] && [ "$dry_run" != true ]; then
  lock=$zsh_file.LOCK
  if ! (
    set -C
    : > "$lock"
  ) 2> /dev/null; then
    printf "zsh history is locked: '%s'\n" "$lock" >&2
    exit 1
  fi
  locked=true
fi

work=$(mktemp -d "${TMPDIR:-/tmp}/history-sync.XXXXXX")

bash_in=$bash_file
[ -e "$bash_in" ] || bash_in=/dev/null
zsh_in=$zsh_file
[ -e "$zsh_in" ] || zsh_in=/dev/null

parse_bash "$bash_in" > "$work/bash.rec"
parse_zsh "$zsh_in" "$work/zsh.fmt" > "$work/zsh.rec"
read -r ext plain < "$work/zsh.fmt"

if [ "$ext" -eq 0 ] && [ "$plain" -eq 0 ]; then
  found=empty
elif [ "$plain" -eq 0 ]; then
  found=extended
elif [ "$ext" -eq 0 ]; then
  found=plain
else
  found="mixed ($ext extended, $plain plain)"
fi

read -r nb nz both only_bash only_zsh _ sim << EOF
$(compare "$work/bash.rec" "$work/zsh.rec")
EOF

if [ "$mode" = status ] || [ "$verbose" = true ]; then
  printf 'bash file:     %s\n' "$bash_file"
  printf 'zsh file:      %s\n' "$zsh_file"
  printf 'zsh format:    %s\n' "$found"
  printf 'bash commands: %s\n' "$nb"
  printf 'zsh commands:  %s\n' "$nz"
  printf 'in both:       %s\n' "$both"
  printf 'only in bash:  %s\n' "$only_bash"
  printf 'only in zsh:   %s\n' "$only_zsh"
  printf 'similarity:    %s%%\n' "$sim"
  if [ "$only_bash" -eq 0 ] && [ "$only_zsh" -eq 0 ]; then
    echo 'state:         in sync'
  else
    echo 'state:         out of sync'
  fi
fi

if [ "$mode" = status ]; then
  if [ "$only_bash" -eq 0 ] && [ "$only_zsh" -eq 0 ]; then
    exit 0
  fi
  echo "run 'history-sync' to sync"
  exit 1
fi

merge "$work/bash.rec" "$work/zsh.rec" > "$work/merged.rec"
count=$(wc -l < "$work/merged.rec" | tr -d ' ')

if [ "$count" -eq 0 ]; then
  echo 'nothing to sync'
  exit 0
fi

case "$zsh_format" in
auto)
  if [ "$found" = plain ]; then
    use_extended=0
  else
    use_extended=1
  fi
  ;;
extended) use_extended=1 ;;
plain) use_extended=0 ;;
esac

if [ "$verbose" = true ]; then
  printf 'zsh write format: %s (%s)\n' \
    "$([ "$use_extended" -eq 1 ] && echo extended || echo plain)" "$zsh_format"
fi

write_bash "$work/merged.rec" > "$work/bash.out"
write_zsh "$work/merged.rec" "$use_extended" > "$work/zsh.out"

write_file "$work/bash.out" "$bash_file" bash "$count"
write_file "$work/zsh.out" "$zsh_file" zsh "$count"
