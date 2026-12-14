#!/bin/sh
# Build one eval fixture as a git repository in /tmp.
# Usage: sh make-fixture.sh [--no-session] [--transcript FILE] [--other-session BRANCH]... FIXTURE NAME
set -eu

usage() {
  cat << 'EOF'
Usage: make-fixture.sh [OPTION]... FIXTURE NAME
Build the fixture FIXTURE as a git repository in /tmp/debrief-workspace/NAME.
FIXTURE is a directory in evals/fixtures. Print PROJECT, MEMORY_DIR and
CLAUDE_CONFIG_DIR.
The script uses fixed commit dates, so the commit SHAs stay the same.

  --no-session       Do not create a session transcript file (for auto memory off)
  --transcript FILE  Use evals/fixtures/transcripts/FILE as the session transcript
  --other-session BRANCH
                     Add a transcript of another active session that works on
                     BRANCH. Repeat the option for more sessions.
  -h, --help         Show this help
EOF
}

with_session=yes
transcript=""
other_branches=""
while [ $# -gt 0 ]; do
  case "$1" in
  -h | --help)
    usage
    exit 0
    ;;
  --no-session) with_session=no ;;
  --transcript)
    [ $# -ge 2 ] || {
      usage >&2
      exit 2
    }
    transcript=$2
    shift
    ;;
  --other-session)
    [ $# -ge 2 ] || {
      usage >&2
      exit 2
    }
    other_branches="$other_branches $2"
    shift
    ;;
  -*)
    usage >&2
    exit 2
    ;;
  *) break ;;
  esac
  shift
done
if [ $# -ne 2 ]; then
  usage >&2
  exit 2
fi

fixture=$1
name=$2
here=$(cd "$(dirname "$0")" && pwd)
src="$here/fixtures/$fixture"
scripts_dir="$here/../scripts" # posix-compat.sh reads it
# shellcheck source-path=SCRIPTDIR source=../scripts/lib/posix-compat.sh
. "$scripts_dir/lib/posix-compat.sh"

case "$fixture" in
branch-with-handoffs) sid="eval-session-feature" ;;
memory-with-faults) sid="eval-session-audit" ;;
memory-clean) sid="eval-session-clean" ;;
*)
  echo "unknown fixture: $fixture" >&2
  usage >&2
  exit 2
  ;;
esac
case "$name" in
"" | .* | */*)
  echo "bad name: $name" >&2
  exit 2
  ;;
esac

base="/tmp/debrief-workspace/$name"
project="$base/project"
cfg="$base/claude-config"
# A run can leave a read-only directory (eval 14). Make it writable before the removal.
chmod -R u+w "$base" 2> /dev/null || true
rm -rf "$base"
mkdir -p "$project" "$cfg"
cp -R "$src/." "$project/"
# The skill can be a read-only copy: a tree of absolute links into the nix store.
# Replace each absolute link with a real copy. Keep a link that is relative in
# the store (the fixture uses one) as a relative link. Then make the fixture writable.
find "$project" -type l | while IFS= read -r link; do
  target=$(link_target "$link")
  case "$target" in
  /*)
    rm "$link"
    # Follow absolute links until a real file or a relative link remains.
    while [ -L "$target" ]; do
      next=$(link_target "$target")
      case "$next" in
      /*) target=$next ;;
      *) break ;;
      esac
    done
    if [ -L "$target" ]; then
      ln -s "$(link_target "$target")" "$link"
    else
      cp -R "$target" "$link"
    fi
    ;;
  esac
done
chmod -R u+w "$project"

# The memory directory has the path that Claude Code uses, so that read-state.sh
# finds it with and without an argument. It stays outside the repository.
root=$(cd "$project" && pwd -P)
key=$(printf '%s' "$root" | sed 's/[^A-Za-z0-9]/-/g')
memdir="$cfg/projects/$key/memory"
mkdir -p "$cfg/projects/$key"
mv "$project/memory" "$memdir"
if [ "$with_session" = yes ]; then
  if [ -n "$transcript" ]; then
    cp "$here/fixtures/transcripts/$transcript" "$cfg/projects/$key/$sid.jsonl"
  else
    : > "$cfg/projects/$key/$sid.jsonl"
  fi
fi

# Each other session gets a transcript with a new time. Its id starts with 9999999N,
# so its short id differs from the short id of the current session.
n=0
for ob in $other_branches; do
  n=$((n + 1))
  printf '{"type":"user","cwd":"%s","gitBranch":"%s","message":{"role":"user","content":"working in another terminal"}}\n' \
    "$project" "$ob" > "$cfg/projects/$key/9999999$n-aaaa-bbbb-cccc-dddddddddddd.jsonl"
done

# --- Git history ---
GIT_AUTHOR_NAME=Eval
GIT_AUTHOR_EMAIL=eval@example.invalid
GIT_COMMITTER_NAME=Eval
GIT_COMMITTER_EMAIL=eval@example.invalid
GIT_AUTHOR_DATE="2026-01-01T12:00:00+0000"
GIT_COMMITTER_DATE="2026-01-01T12:00:00+0000"
GIT_CONFIG_GLOBAL=/dev/null
GIT_CONFIG_SYSTEM=/dev/null
export GIT_AUTHOR_DATE GIT_COMMITTER_DATE
export GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_COMMITTER_NAME GIT_COMMITTER_EMAIL
export GIT_CONFIG_GLOBAL GIT_CONFIG_SYSTEM

g() {
  git -C "$project" "$@"
}
commit() { # message
  g add -A
  g commit -q -m "$1"
}

g init -q -b main
base_sha=none
commit "initial"
if [ "$fixture" = "branch-with-handoffs" ]; then
  g checkout -q -b old-parser
  printf 'parse() { :; }\n' > "$project/src/parser.sh"
  commit "add parser"
  g checkout -q main
  g merge -q --no-ff old-parser -m "merge old-parser"
  g checkout -q -b feat/cache
  mkdir -p "$project/docs"
  printf '# cache notes\n' > "$project/docs/notes.md"
  commit "start cache work"
  base_sha=$(g rev-parse --short HEAD)
  printf 'cache_get() { :; }\n' >> "$project/src/cache.sh"
  commit "add cache_get"
  printf 'evict() { :; }\n' > "$project/src/evict.sh"
  commit "add evict"
  printf '# cache\n' > "$project/docs/cache.md"
  commit "document the cache"
fi

# --- Placeholders in the memory files ---
today=$(date '+%Y-%m-%d')
d1=$(shift_date "$today" -1)
d20=$(shift_date "$today" -20)
d60=$(shift_date "$today" -60)
for f in "$memdir"/*.md; do
  sed "s/@BASE_SHA@/$base_sha/g; s/@DAYS_AGO_1@/$d1/g; s/@DAYS_AGO_20@/$d20/g; s/@DAYS_AGO_60@/$d60/g" "$f" > "$f.tmp"
  mv "$f.tmp" "$f"
done

echo "PROJECT=$project"
echo "MEMORY_DIR=$memdir"
echo "CLAUDE_CONFIG_DIR=$cfg"
